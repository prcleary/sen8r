# Flatten SENAITE records into a data.table

Convert a collection of parsed SENAITE records to one row per record.
Named nested objects become dotted columns. Arrays never create extra
rows. ISO 8601 date columns are converted to POSIXct in UTC.

## Usage

``` r
senaite_flatten(x, collapse = NULL, parse_dates = TRUE)
```

## Arguments

- x:

  A list of records, as returned by
  [`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md).
  Each record must be a named list. Supply a collection, not a single
  record.

- collapse:

  A single string used to join arrays of simple values. Defaults to
  `NULL` to keep arrays as list-columns.

- parse_dates:

  If `TRUE`, convert columns whose values are all ISO 8601 timestamps to
  POSIXct in UTC.

## Value

A `data.table` in input row order. Columns are ordered by first
appearance. Missing scalar values are `NA`; missing list-column values
are `NULL`. An empty collection returns a zero-row, zero-column
`data.table`.

## Details

Intended for JSON parsed with `simplifyVector = FALSE`. Unnamed lists
represent arrays; non-empty named lists represent objects. Arrays
containing objects, nested arrays, or nulls are kept intact rather than
converted to text. Literal dots in object field names are rejected to
prevent collisions with generated paths such as `location.latitude`.

## Examples

``` r
records <- list(
  list(uid = "a", title = "North", count = 2L,
       location = list(latitude = 51.5), tags = list("urgent", "repeat")),
  list(uid = "b", title = "South", count = NULL, tags = list())
)
senaite_flatten(records)
#>       uid  title count location.latitude      tags
#>    <char> <char> <int>             <num>    <list>
#> 1:      a  North     2              51.5 <list[2]>
#> 2:      b  South    NA                NA <list[0]>
```
