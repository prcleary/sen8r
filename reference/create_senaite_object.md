# Create a SENAITE object

Builds a payload with
[`senaite_create_body()`](https://prcleary.github.io/sen8r/reference/senaite_create_body.md)
and submits it with
[`post_senaite_data()`](https://prcleary.github.io/sen8r/reference/post_senaite_data.md).
To inspect a payload without creating an object, use
[`senaite_create_body()`](https://prcleary.github.io/sen8r/reference/senaite_create_body.md)
on its own.

## Usage

``` r
create_senaite_object(
  portal_type,
  parent_path,
  fields = list(),
  profile = "default"
)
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

- profile:

  Name of the connection profile saved by
  [`senaite_set_profile()`](https://prcleary.github.io/sen8r/reference/senaite_set_profile.md).

## Value

The response from
[`post_senaite_data()`](https://prcleary.github.io/sen8r/reference/post_senaite_data.md),
returned unchanged.

## Examples

``` r
if (FALSE) { # \dontrun{
created <- create_senaite_object(
  portal_type = "SamplePoint",
  parent_path = "/senaite/setup/samplepoints",
  fields = list(title = "Training sample point"),
  profile = "default"
)
} # }
```
