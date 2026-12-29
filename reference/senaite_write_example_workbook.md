# Write the example workbook to a file

Writes
[`senaite_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_example_workbook.md)
to an .xlsx file. The result passes
[`senaite_check_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_check_workbook.md)
offline; edit a copy for a real laboratory.

## Usage

``` r
senaite_write_example_workbook(path = "example-setup.xlsx")
```

## Arguments

- path:

  File path to write.

## Value

Invisibly, the path.

## Details

The result passes
[`senaite_check_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_check_workbook.md)
offline. Edit a copy for a real laboratory rather than the shipped file,
and re-run `senaite_write_example_workbook()` only when the generator
changes.

## See also

[`senaite_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_example_workbook.md)

## Examples

``` r
path <- tempfile(fileext = ".xlsx")
senaite_write_example_workbook(path)
```
