# Get the search indexes for a SENAITE catalog

Get the search indexes for a SENAITE catalog

## Usage

``` r
senaite_catalog_indexes(catalog_id, profile = senaite_default_profile())
```

## Arguments

- catalog_id:

  A single catalog ID, e.g. `"senaite_catalog_sample"`.

- profile:

  Connection profile.

## Value

A character vector of index names.

## Details

Use the result to check a planned filter before downloading, or to
discover which fields an instance indexes. Date-range filters use the
`<index>.query:record:date` syntax;
[`senaite_search()`](https://prcleary.github.io/sen8r/reference/senaite_search.md)
checks the base index.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_catalog_indexes("senaite_catalog_sample", profile = "lab")
} # }
```
