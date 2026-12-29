# Get SENAITE version metadata

Get SENAITE version metadata

## Usage

``` r
senaite_version(profile = senaite_default_profile())
```

## Arguments

- profile:

  Connection profile.

## Value

The parsed version response (`url`, `date`, `version`).

## Details

This is the version reported by the `version` endpoint, not the version
of sen8r or of an add-on. Use
[`senaite_addons()`](https://prcleary.github.io/sen8r/reference/senaite_addons.md)
to see which optional add-ons are installed, and
[`senaite_check_connection()`](https://prcleary.github.io/sen8r/reference/senaite_check_connection.md)
to test the whole profile.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_version(profile = "lab")
} # }
```
