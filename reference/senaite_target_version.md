# The SENAITE version this sen8r release targets

Returns the SENAITE version this release of sen8r was built and verified
against, recorded in the package DESCRIPTION
(`Config/sen8r/senaite-version`). sen8r is developed against a specific
SENAITE release; SENAITE is a work in progress, so later sen8r releases
will target later SENAITE versions. Compare it with the instance's own
[`senaite_version()`](https://prcleary.github.io/sen8r/reference/senaite_version.md)
to see whether they match.

## Usage

``` r
senaite_target_version()
```

## Value

A version string (e.g. `"2.6.0"`), or `NA_character_` if unset.

## Details

This is a compatibility marker, not a hard gate: sen8r does not refuse
to talk to a different SENAITE version, but its write routes and field
coverage are verified against the target version.
[`senaite_check_connection()`](https://prcleary.github.io/sen8r/reference/senaite_check_connection.md)
reports both versions and whether they match.

## Examples

``` r
senaite_target_version()
#> [1] "2.6.0"
```
