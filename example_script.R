## Created by: Nick Bywater
## Created for: NPS, Central Alaska Network (CAKN)
## License: The Unlicense (Public Domain)

source("suva_utility.R")

SQL_UPDATE_OUTPUT_DIR <- "M:/fake/directory_path"

## MS Access file name: the utility relies on the file name being
## 'suva_input.accdb'.
SOURCE_DB <- file.path(SQL_UPDATE_OUTPUT_DIR, "suva_input.accdb")

## SQL Server database back-end. In this utility, the processing code
## is unique to the the Shallow Lakes back-end. This utility relies on
## a SQL Server ODBC driver.
DB_BACKEND_CONN_STR <- 'Driver={ODBC Driver 17 for SQL Server};Server=myserver\\instance;Database=mydatabase;Trusted_Connection=Yes;'

## The year of the data being updated.
YEAR = 2022

## Step 1: create the MS Access table 'data_output'. The input to this
## table is one or more queries from this database that are prefix by
## 'q_suva_'. The 'data_output' table has columns of data from the
## Shallow Lakes water chemistry table added to the columns in one or
## more 'q_suva_' queries.
step1 <- function() {
    process_suva(SOURCE_DB, DB_BACKEND_CONN_STR, YEAR, "data_output")
}

## Step 2: take as input the table 'data_ouput' created in Step 1, and
## create a text file of SQL UPDDATE statements from it. These
## statements are to be then executed against the water chemistry
## table in the Shallow Lakes database. It only updates the column
## 'suva_254_au'.
step2 <- function() {
    write_suva_update_statements(SOURCE_DB, SQL_UPDATE_OUTPUT_DIR, "data_output")
}
