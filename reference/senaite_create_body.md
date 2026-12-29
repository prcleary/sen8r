# Build a SENAITE object creation payload

Build a SENAITE object creation payload

## Usage

``` r
senaite_create_body(portal_type, parent_path, fields = list())
```

## Arguments

- portal_type:

  SENAITE object type, for example `"SamplePoint"`.

- parent_path:

  Absolute site path of the destination container, for example
  `"/senaite/setup/samplepoints"`.

- fields:

  Named list of fields for the new object. Field names and values are
  preserved; SENAITE validates type-specific requirements.

## Value

A named list suitable for
[`post_senaite_data()`](https://prcleary.github.io/sen8r/reference/post_senaite_data.md).
