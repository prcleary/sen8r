# List the catalogs on a SENAITE instance

List the catalogs on a SENAITE instance

## Usage

``` r
senaite_catalogs(profile = senaite_default_profile())
```

## Arguments

- profile:

  Connection profile.

## Value

A list of catalog records (each with its id and portal types).

## Details

Catalog IDs and index names are instance-specific.
[`senaite_search()`](https://prcleary.github.io/sen8r/reference/senaite_search.md)
uses
[`senaite_catalog_indexes()`](https://prcleary.github.io/sen8r/reference/senaite_catalog_indexes.md)
to reject a filter on a missing index, which SENAITE would otherwise
silently ignore and return every record.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_catalogs(profile = "lab")
} # }
```
