# Check a setup workbook offline

Validates required values, unknown columns, duplicate natural keys and
cross-sheet references without contacting the instance.

## Usage

``` r
senaite_check_workbook(wb)
```

## Arguments

- wb:

  A workbook as returned by
  [`senaite_read_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_read_workbook.md),
  or a path.

## Value

A data.table of issues (sheet, row, column, issue). Zero rows means the
workbook is ready.

## Details

The check runs entirely offline: required values, unknown columns,
choice vocabularies, duplicate natural keys, cross-sheet references and
rows that need an add-on the instance lacks. Each issue names the sheet,
the Excel row and the column, so it can be fixed in place. An empty
result means the workbook is ready for a dry run.

## Examples

``` r
path <- system.file("extdata", "example-setup.xlsx", package = "sen8r")
senaite_check_workbook(path)  # zero rows = ready
#> Empty data.table (0 rows and 4 cols): sheet,row,column,issue
```
