## Created by: Nick Bywater
## Created for: NPS, Central Alaska Network (CAKN)
## Created on: 2024-March
## License: The Unlicense (Public Domain)
## Version: 1.1

library(RODBC)
library(data.table)

get_access_conn <- function(access_file_path) {
    conn <- odbcConnectAccess2007(access_file_path)
    return(conn)
}

get_backend_conn <- function(backend_conn_str) {
    conn <- odbcDriverConnect(backend_conn_str)
    return(conn)
}

get_data_table <- function(conn, table_name) {
    return(as.data.table(sqlQuery(conn, paste0("SELECT * FROM ", table_name))))
}

get_water_chemistry_keys <- function(conn, year) {
    sql <- paste0("SELECT WaterChemistryID, PONDNAME AS site_id, CAST(SAMPLEDATE AS VARCHAR) AS SAMPLEDATE, SAMPLENUMBER AS site_sample_num, LAB_SAMPLE_NUMBER AS lab_sample_num, DUPLICATED_CHEM_ANALYSIS AS is_duplicate FROM tblWaterChemistry WHERE DATEPART(yyyy, SAMPLEDATE) = ", year)

    return(as.data.table(sqlQuery(conn, sql)))
}

site_id2sample_number <- function(site_ids) {

    get_site_sample_num <- function(id) {
        num_len <- nchar(id)
        if (num_len[1] == 9) {
            return(substring(id, num_len))
        } else {
            return("A")
        }
    }

    return(unlist(Map(get_site_sample_num, site_ids), use.names=FALSE))
}

site_id2pondname <- function(site_ids) {

    get_pondname <- function(id) {
        num_len <- nchar(id)
        if (num_len[1] == 9) {
            return(substr(id, 1, num_len - 1))
        } else {
            return(id)
        }
    }

    return(unlist(Map(get_pondname, site_ids), use.names=FALSE))
}

ccal_lab_number2lab_sample_numbers <- function(lab_number) {
    num <- gsub("CALL", "", lab_number)
    num <- gsub("D", "", num)
    return(as.numeric(num))
}

has_duplicates <- function(lab_numbers) {

    is_duplicate <- function(lab_number) {
        num_len <- nchar(lab_number)

        if ("D" %in% substring(lab_number, num_len)) {
            return(TRUE)
        } else {
            return(FALSE)
        }
    }

    return(as.integer(unlist(Map(is_duplicate, lab_numbers), use.names=FALSE)))
}

get_table_names <- function(conn) {
    return(sqlTables(conn, tableType="VIEW")[["TABLE_NAME"]])
}

create_sql_update_statements <- function(conn, table_name) {
    data_input <- get_data_table(conn, table_name)

    row_index <- data_input[, rownames]

    sql_update <- character()

    for (i in row_index) {
        row <- subset(data_input, rownames == i)
        sql_update <- paste0(sql_update, "UPDATE dbo.tblWaterChemistry \n",
                             "SET SUVA_254_AU = ", row[, suva_au], "\n",
                             "WHERE WaterChemistryID = '", row[, WaterChemistryID], "'\n",
                             "  AND PONDNAME = '", row[, site_id], "'\n",
                             "  AND SAMPLENUMBER = '", row[, site_sample_num], "'\n",
                             "  AND LAB_SAMPLE_NUMBER = ", row[, lab_sample_num], "\n",
                             "  AND SAMPLEDATE = '", row[, SAMPLEDATE], "'\n",
                             "  AND DUPLICATED_CHEM_ANALYSIS = ", row[, is_duplicate], "\n\n")

    }

    return(sql_update)
}

wrap_sql_in_transaction <- function(sql_statements) {
    sql <- paste0("BEGIN TRY\n")
    sql <- paste0(sql, "    BEGIN TRANSACTION\n\n")
    sql <- paste0(sql, sql_statements)
    sql <- paste0(sql, "    COMMIT TRANSACTION\n")
    sql <- paste0(sql, "    PRINT N'Successfully inserted ALL records and committed them.'\n")
    sql <- paste0(sql, "END TRY\n")
    sql <- paste0(sql, "BEGIN CATCH -- ROLLBACK\n")
    sql <- paste0(sql, "    IF @@TRANCOUNT > 0")
    sql <- paste0(sql, "    BEGIN\n")
    sql <- paste0(sql, "        DECLARE @error_msg NVARCHAR(MAX)\n")
    sql <- paste0(sql, "        SELECT @error_msg = ERROR_MESSAGE()\n")
    sql <- paste0(sql, "        PRINT N'Error: ' + @error_msg + char(13) + char(10) + char(13) + char(10)\n")
    sql <- paste0(sql, "        ROLLBACK TRANSACTION\n")
    sql <- paste0(sql, "        PRINT N'Rolling back transaction; NO records have been inserted.'\n")
    sql <- paste0(sql, "    END\n")
    sql <- paste0(sql, "END CATCH\n")

    return(sql)
}

process_suva <- function(source_db, db_backend_conn_str, lab_year, output_table_name) {
    source_conn <- get_access_conn(source_db)
    backend_conn <- get_backend_conn(db_backend_conn_str)

    data_table_names <- get_table_names(source_conn)

    suva_table_names <- data_table_names[grep("q_suva_", data_table_names)]

    for (i in seq(suva_table_names)) {
        if (i == 1) {
            data <- get_data_table(source_conn, suva_table_names[[i]])
        } else {
            data <- funion(data, get_data_table(source_conn, suva_table_names[[i]]), all=TRUE)
        }
    }

    ## Capitalize site_id strings.
    data <- data[, site_id := toupper(site_id)]

    data[, c("lab_sample_num", "is_duplicate", "site_sample_num") :=
            .(ccal_lab_number2lab_sample_numbers(sample_num),
              has_duplicates(sample_num),
              site_id2sample_number(site_id))]

    data[, site_id := site_id2pondname(site_id)]

    data_unique <- unique(data[, .(site_id, lab_sample_num, is_duplicate, site_sample_num)])

    water_chemistry_data <- get_water_chemistry_keys(backend_conn, lab_year)

    data_join <- data[water_chemistry_data, on = .(site_id, lab_sample_num, is_duplicate)]
    data_join <- subset(data_join, ! is.na(sample_num))

    df <- as.data.frame(data_join)
    df[, "SAMPLEDATE"] = as.Date(df[, "SAMPLEDATE"], "%b %d %Y")

    sqlSave(source_conn, df, output_table_name,
            varTypes=c("SAMPLEDATE" = "DATETIME"), verbose=TRUE, append=TRUE, safer=TRUE)

    odbcClose(source_conn)
    odbcClose(backend_conn)

    return(data_join)
}

write_suva_update_statements <- function(source_db, sql_update_output_dir, input_table_name) {
    file_name <- paste("update_suva_statements_",
                       format(Sys.time(), "%Y.%m.%dT%H.%M.%S"), ".sql", sep="")

    update_suva_file_path <- file.path(sql_update_output_dir, file_name)

    source_conn <- get_access_conn(SOURCE_DB)

    sql_statements <- create_sql_update_statements(source_conn, input_table_name)

    sql_statements <- wrap_sql_in_transaction(sql_statements)

    write(sql_statements, file = update_suva_file_path)

    odbcClose(source_conn)
}
