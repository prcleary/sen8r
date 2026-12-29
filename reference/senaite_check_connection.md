# Check that a profile can reach its SENAITE instance

Reads the profile and requests the instance's version endpoint. Reports
the instance URL, account and SENAITE version. Raises a classed error if
the instance cannot be reached or the credentials are rejected.

## Usage

``` r
senaite_check_connection(profile = senaite_default_profile())
```

## Arguments

- profile:

  Name of the connection profile. Defaults to the resolved default
  profile: option `sen8r.profile`, then `SEN8R_PROFILE`, then
  `"default"`.

## Value

A named list with `base_url`, `username`, `version`, `url`,
`target_version` (the SENAITE version this sen8r release targets) and
`version_match` (whether the instance matches the target).

## Details

This is the quickest way to prove that a profile is usable: it reads the
version endpoint with the stored credentials and reports the instance
URL, account and SENAITE version. It does not test write permission; use
a `dry_run = TRUE` create for that.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_check_connection(profile = "lab")
} # }
```
