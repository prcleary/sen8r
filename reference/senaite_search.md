# Search a SENAITE type with catalog index checks

Like
[`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md),
but first verifies that every filter index exists in the type's catalog.
SENAITE silently ignores a filter on a missing index and returns
everything, so this check prevents accidental full downloads. Date
ranges use the `<index>.query:record:date` syntax; the base index is
checked.

## Usage

``` r
senaite_search(type, query = list(), profile = senaite_default_profile(), ...)
```

## Arguments

- type:

  A SENAITE type/endpoint name.

- query:

  A named list of filters (see
  [`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md)).

- profile:

  Connection profile.

- ...:

  Passed to
  [`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md)
  (e.g. `complete`, `page_size`).

## Value

As
[`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md).

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_search("analysisrequest",
  query = list(review_state = "verified"), profile = "lab")
} # }
```
