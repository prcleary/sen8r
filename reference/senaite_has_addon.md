# Whether a SENAITE add-on is installed

Whether a SENAITE add-on is installed

## Usage

``` r
senaite_has_addon(addon, profile = senaite_default_profile())
```

## Arguments

- addon:

  An add-on id, e.g. `"senaite.ast"`.

- profile:

  Connection profile.

## Value

`TRUE` or `FALSE`.

## Details

Shorthand for `"senaite.ast" %in% senaite_addons(...)`. Use it to guard
code that needs an add-on, for example
`if (senaite_has_addon("senaite.ast")) ...`. A getter for a missing
add-on raises `sen8r_addon_missing` rather than returning an empty
result.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_has_addon("senaite.ast", profile = "lab")
} # }
```
