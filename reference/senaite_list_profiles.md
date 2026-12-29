# List the SENAITE profiles stored on this computer

List the SENAITE profiles stored on this computer

## Usage

``` r
senaite_list_profiles()
```

## Value

A character vector of profile names, sorted. An empty store returns
`character(0)`.

## Details

This lists the profile names only; the URL, account and keyring entry
stay in the operating system's credential store. Use
[`senaite_check_connection()`](https://prcleary.github.io/sen8r/reference/senaite_check_connection.md)
to test one, and
[`senaite_remove_profile()`](https://prcleary.github.io/sen8r/reference/senaite_remove_profile.md)
to delete one.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_list_profiles()
} # }
```
