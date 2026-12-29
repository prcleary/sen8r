# Write the setup workbook template

Creates an Excel template with one sheet per metadata type, in creation
order, plus README and \_meta sheets. Required columns are marked.

## Usage

``` r
senaite_write_template(path)
```

## Arguments

- path:

  File path to write the .xlsx template to.

## Value

Invisibly, the path.

## Details

The template has a README sheet, one sheet per writable type in creation
order, the child-table sheets, and a `_meta` sheet recording the
template version. Required columns are marked with a comment. Fill in
only the sheets your laboratory needs; blank rows and blank cells are
ignored by the import.

## Examples

``` r
path <- tempfile(fileext = ".xlsx")
senaite_write_template(path)
```
