# Compare an import workbook with an export

Checks that the values in an import workbook reached SENAITE: every
non-blank input cell must appear in the exported row with the same
value. Values are compared case-insensitively, numbers numerically, and
`;`-separated lists as sets. Blank input cells are not compared, because
a blank cell leaves the existing value unchanged. For registry fields,
an integer `0` matches the blank SENAITE stores for it, and a boolean
`FALSE` matches its blank read-back. Child-table sheets are checked row
by row under their parent key.

## Usage

``` r
senaite_compare_workbooks(input, exported, sheets = NULL)
```

## Arguments

- input:

  The import workbook: a path or a workbook list as returned by
  [`senaite_read_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_read_workbook.md).

- exported:

  The export workbook: a path or a workbook list as returned by
  [`senaite_export_setup()`](https://prcleary.github.io/sen8r/reference/senaite_export_setup.md)
  or
  [`senaite_read_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_read_workbook.md).

- sheets:

  Optional character vector of sheet names to compare. The default
  compares every sheet present in the input (except LabUsers and
  Settings, which are never exported by default).

## Value

A data frame with one row per problem (`sheet`, `row`, `issue`). Zero
rows means the export matches the workbook.

## Details

This is the verification step after
[`senaite_import_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_import_workbook.md):
import, export with
[`senaite_export_setup()`](https://prcleary.github.io/sen8r/reference/senaite_export_setup.md),
then compare.

## See also

[`senaite_import_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_import_workbook.md),
[`senaite_export_setup()`](https://prcleary.github.io/sen8r/reference/senaite_export_setup.md)

## Examples

``` r
if (FALSE) { # \dontrun{
exported <- senaite_export_setup(tempfile(fileext = ".xlsx"))
problems <- senaite_compare_workbooks("setup.xlsx", exported)
problems
} # }
```
