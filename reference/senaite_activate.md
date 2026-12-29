# Reactivate a setup object

Performs the `activate` workflow transition on the object matched by its
natural key, returning it to service.

## Usage

``` r
senaite_activate(type, key, profile = senaite_default_profile(), comment = "")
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

The resulting review state (e.g. `"active"`).

## Details

If an active and a deactivated object share the natural key, this
reactivates the deactivated one; otherwise it falls back to the active
object so an unavailable transition is still reported clearly. The new
review state is returned. Like
[`senaite_deactivate()`](https://prcleary.github.io/sen8r/reference/senaite_deactivate.md),
a repeat call errors once the object is active again, because `activate`
is no longer available.

## See also

[`senaite_deactivate()`](https://prcleary.github.io/sen8r/reference/senaite_deactivate.md)

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_activate("analysisservice", "old_test", profile = "lab")
} # }
```
