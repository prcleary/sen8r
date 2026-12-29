# Remove a SENAITE profile's local credentials

Deletes the profile's settings and its password entry from the local
credential store. It does not touch anything on the SENAITE instance.

## Usage

``` r
senaite_remove_profile(profile)
```

## Arguments

- profile:

  Name of the profile to remove.

## Value

Invisibly returns `TRUE` if a profile was removed, `FALSE` if it did not
exist.

## Details

Profiles that point at the same instance URL and username share one
password entry. Removing any of them deletes that shared password; the
other profiles remain but will ask for the password again. Nothing on
the SENAITE instance is changed.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_remove_profile("old-lab")
} # }
```
