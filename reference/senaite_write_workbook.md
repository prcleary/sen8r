# Write a workbook to a file

Writes a named list of data frames (one per sheet) to an .xlsx file,
ready for
[`senaite_check_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_check_workbook.md)
and
[`senaite_import_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_import_workbook.md).
The internal `.row` column, when present, is not written.

## Usage

``` r
senaite_write_workbook(wb, path)
```

## Arguments

- wb:

  A workbook: a named list of data frames, as returned by
  [`senaite_read_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_read_workbook.md),
  [`senaite_export_setup()`](https://prcleary.github.io/sen8r/reference/senaite_export_setup.md)
  or
  [`senaite_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_example_workbook.md).

- path:

  File path to write.

## Value

Invisibly, the path.

## Details

The file is plain .xlsx: one sheet per metadata type, a header row, and
one row per object. The internal `.row` column, which
[`senaite_read_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_read_workbook.md)
adds for error messages, is not written. Values are written as text, so
a department code such as `"001"` keeps its leading zeros.

## See also

[`senaite_read_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_read_workbook.md),
[`senaite_write_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_write_example_workbook.md)

## Examples

``` r
wb <- list(Departments = data.frame(
  department_id = "MICRO", title = "Microbiology",
  stringsAsFactors = FALSE))
path <- tempfile(fileext = ".xlsx")
senaite_write_workbook(wb, path)
```
