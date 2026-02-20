# ChangeLog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/).

This project adheres to the spirit of the major/minor versioning
scheme as implemented by the
[openSUSE project](https://en.opensuse.org/openSUSE:Versioning_scheme).

## [Unreleased]
### Added

- Add example script file `example_script.R` to version control.
- Add change log file `CHANGLOG.md`  to version control.
- Add "The Unlicense" `LICENSE` file.

### Changed
- Revise the data type of the column `SAMPLEDATE` to that of
  "datetime" data type in the created MS Access `data_output` table.
- Revise license to `The Unlicense (Public Domain)`.

## [1.1] - 2024-03-26

### Added

- Add function `site_id2sample_number`.
- Add function `site_id2pondname`.
- Add `SAMPLENUMBER` to SQL UPDATE statement.
- Add code in function `process_suva` to add column `site_sample_num`,
  and to revise `site_id` values (removing the `A`, `B`, and `C` sample
  numbers).
- Add parameter `output_table_name` to function `process_suva`.

### Changed
- Rename back-end columns `sample_num` to `site_sample_num` when returned
  from table `tblWaterChemistry`.
- Moved `is_duplicate` function into function `has_duplicates`.

## [1.0] - 2024-03-22
Initial commit. Version 1.0.
