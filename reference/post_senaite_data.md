# Create a SENAITE object from a prepared payload

Submits a named list to the SENAITE `create` endpoint using the
connection settings for the selected profile.

## Usage

``` r
post_senaite_data(body, profile = "default", encoding = c("json", "form"))
```

## Arguments

- body:

  A non-empty named list containing the create payload. Field names and
  nested values are passed to the API without flattening.

- profile:

  Name of the connection profile saved by
  [`senaite_set_profile()`](https://prcleary.github.io/sen8r/reference/senaite_set_profile.md).

- encoding:

  Request body encoding. Defaults to `"json"`; use `"form"` for a
  URL-encoded form.

## Value

The parsed, unflattened JSON response, or `NULL` for an empty successful
response. HTTP errors raise an error.

## Details

This always posts a new object: there is no natural-key matching, no
de-duplication and no read-back verification. Prefer
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
for repeatable work; if a post here fails, check SENAITE before
retrying, as the object may still have been created.

## See also

[`senaite_set_profile()`](https://prcleary.github.io/sen8r/reference/senaite_set_profile.md),
[`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md)
