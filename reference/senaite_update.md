# Update one SENAITE object from readable values

Like
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
but requires the object to exist (matched by natural key). Fields marked
not updatable are left unchanged.

## Usage

``` r
senaite_update(
  type,
  values,
  profile = senaite_default_profile(),
  dry_run = TRUE
)
```

## Arguments

- type:

  A registry type with write support, e.g. `"department"`. The portal
  type or plural getter name also works (`"Department"`,
  `"departments"`), as does a singular alias (`"clientcontact"`).

- values:

  A named list of workbook-column values.

- profile:

  Connection profile.

- dry_run:

  If `TRUE` (default), return the plan/payload without writing.

## Value

A list with `action`, `uid` and `payload` (dry run).

## Details

The object is matched by its natural key; if it does not exist the call
errors (use
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
to create it) — this is update-only, never a create. Only the values you
supply are compared and written, and fields marked not updatable are
left alone. A blank or omitted value leaves the field unchanged (it does
not clear it), and re-running the same values reports `unchanged`.

## See also

[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md),
[`senaite_deactivate()`](https://prcleary.github.io/sen8r/reference/senaite_deactivate.md),
[`senaite_activate()`](https://prcleary.github.io/sen8r/reference/senaite_activate.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Change a department's manager (matched by its natural key, department_id).
senaite_update("department", list(
  department_id = "MICRO", manager = "bob@example.org"),
  profile = "lab", dry_run = FALSE)
} # }
```
