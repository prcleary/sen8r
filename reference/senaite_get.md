# Retrieve records of one SENAITE type

Pages through a collection, sorting on a fixed index and de-duplicating
by UID so records that change mid-download are not skipped or
duplicated.

## Usage

``` r
senaite_get(
  type,
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)
```

## Arguments

- type:

  A SENAITE type/endpoint name, such as `"analysisrequest"` or
  `"client"`. Supply a name, not a URL.

- query:

  A named list of filters. A vector value becomes repeated keys
  (combined with OR). Do not include `limit` or `b_start`; paging is
  managed.

- complete:

  If `TRUE`, return every field (`complete=yes`), not just the catalog
  metadata columns.

- children:

  If `TRUE`, include child objects (`children=yes`).

- page_size:

  Positive whole number of records per page.

- flatten:

  If `TRUE`, return a
  [`senaite_flatten()`](https://prcleary.github.io/sen8r/reference/senaite_flatten.md)
  data.table instead of a list of records.

- profile:

  Connection profile. Defaults to the resolved default profile.

- verbose:

  If `TRUE`, report download progress.

## Value

A list of records (or a data.table when `flatten = TRUE`). An empty
collection returns an empty list. A non-collection response is an error.

## Details

The download uses a fixed `created` sort (unless you supply `sort_on`)
and keeps the first copy of each UID, so a record that changes during
the download cannot duplicate a row. Catalog metadata is the default;
use `complete = TRUE` when you need fields that are not indexed, and
`flatten = TRUE` for a data.table. A type whose add-on is missing raises
`sen8r_addon_missing` before any request.

## Examples

``` r
if (FALSE) { # \dontrun{
# Catalog metadata is fast; complete = TRUE reads full records.
samples <- senaite_get("analysisrequest",
                       query = list(review_state = "verified"))
# A flattened data.table, one row per record.
senaite_get("analysisrequest", query = list(review_state = "verified"),
            flatten = TRUE)
} # }
```
