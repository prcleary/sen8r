# Convert a legacy setup export to a sen8r workbook

Converts a setup export from an older Bika/SENAITE instance into the
workbook format used by
[`senaite_check_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_check_workbook.md)
and
[`senaite_import_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_import_workbook.md).
The input is either a directory of `.csv` files (one per object type) or
an `.xlsx` workbook with one sheet per type. Sheet names are matched to
workbook sheets, entity types (`analysisservice`) or portal types
(`AnalysisService`); columns are matched to each field's workbook
column, write key or read key, ignoring case and punctuation. Every
target column is present in the result, so it can be checked and edited
before import.

## Usage

``` r
senaite_convert_legacy_export(path, out = NULL, sheets = NULL, strict = FALSE)
```

## Arguments

- path:

  A directory of `.csv` files, or an `.xlsx` workbook.

- out:

  Optional path to write the converted workbook to. When `NULL`, the
  workbook list is returned.

- sheets:

  Optional character vector of target sheet names to keep.

- strict:

  If `TRUE`, an unknown sheet or column is an error instead of a
  warning.

## Value

A workbook list (invisibly when `out` is supplied).

## Details

References must be readable values (titles, keywords, email addresses),
not UIDs: the converter has no connection to the source instance.
Unmapped columns are reported in a warning and dropped; use
`strict = TRUE` to make them an error. Always run
[`senaite_check_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_check_workbook.md)
on the result and review the report before importing.

## See also

[`senaite_check_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_check_workbook.md),
[`senaite_import_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_import_workbook.md),
[`senaite_export_setup()`](https://prcleary.github.io/sen8r/reference/senaite_export_setup.md)

## Examples

``` r
if (FALSE) { # \dontrun{
wb <- senaite_convert_legacy_export("legacy-export/")
problems <- senaite_check_workbook(wb)
senaite_write_workbook(wb, "converted.xlsx")
} # }
```
