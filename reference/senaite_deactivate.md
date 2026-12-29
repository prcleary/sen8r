# Deactivate a setup object

SENAITE setup objects are deactivated rather than deleted (the API
cannot delete content). This performs the `deactivate` workflow
transition on the object matched by its natural key. Deactivated objects
stay referenced by historical samples but are hidden from new selection.

## Usage

``` r
senaite_deactivate(
  type,
  key,
  profile = senaite_default_profile(),
  comment = ""
)
```

## Arguments

- type:

  A registry type, e.g. `"analysisservice"`.

- key:

  The natural-key value (e.g. a service keyword, a department code).

- profile:

  Connection profile.

- comment:

  Optional transition comment.

## Value

The resulting review state (e.g. `"inactive"`).

## Details

This is a one-shot transition, not a no-op repeat: once the object is
inactive, `deactivate` is no longer available and calling this again
errors. Check the object's state first if a script may run twice.

## See also

[`senaite_activate()`](https://prcleary.github.io/sen8r/reference/senaite_activate.md)

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_deactivate("analysisservice", "old_test", profile = "lab")
} # }
```
