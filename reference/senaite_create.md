# Create or update one SENAITE object from readable values

Driven by the type registry: resolves references, matches an existing
object by its natural key, then creates or updates and reads the result
back to verify every field. Never retries a POST.

## Usage

``` r
senaite_create(
  type,
  values,
  profile = senaite_default_profile(),
  dry_run = TRUE,
  if_exists = c("update", "skip", "error")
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

- if_exists:

  What to do when the natural key already exists: `"update"` (default),
  `"skip"` or `"error"`.

## Value

A list with `action`, `uid` (when written) and `payload` (dry run).

## Details

This is an **upsert**: with the default `if_exists = "update"`, an
absent natural key is created, an identical object reports `unchanged`,
and differing supplied fields update the same object in place — a re-run
never duplicates. Use `if_exists = "skip"` to leave an existing object
untouched or `"error"` to fail on one. If a create fails part-way
(SENAITE sometimes persists an object while reporting an error), check
the instance before re-running.

Values use the workbook column names; see
[`senaite_fields()`](https://prcleary.github.io/sen8r/reference/senaite_fields.md)
for every field of a type and
[`senaite_types()`](https://prcleary.github.io/sen8r/reference/senaite_types.md)
for the writable types in creation order. Pass R values — `TRUE`/`FALSE`
for booleans, plain numbers for numeric and integer fields (the
character forms `"FALSE"`, `"8.50"` are also accepted and converted, as
workbook cells are text). A blank or omitted value leaves an existing
field unchanged; it never clears it. Reference columns take a readable
value (a manager's email, an antibiotic abbreviation) which is resolved
to a UID; multi-valued references are one `;`-separated string. Child
tables (e.g. `result_options`, `breakpoints`) are lists of row lists;
when supplied they replace the parent's grid, so pass the complete list.
Duration fields (an analysis service's `max_time_allowed` /
`max_holding_time`) take `list(days = , hours = , minutes = )` or a bare
day count; in a workbook they are the `<field>_days`/`_hours`/`_minutes`
columns. Re-running with the same values reports `unchanged`.

The guide *Every type, with a realistic example*
([`vignette("type-examples")`](https://prcleary.github.io/sen8r/articles/type-examples.md))
has one call for every writable type, generated from
[`senaite_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_example_workbook.md),
and
[`senaite_import_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_import_workbook.md)
applies a whole workbook in dependency order.

## See also

[`senaite_update()`](https://prcleary.github.io/sen8r/reference/senaite_update.md),
[`senaite_import_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_import_workbook.md),
[`senaite_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_example_workbook.md),
[`senaite_fields()`](https://prcleary.github.io/sen8r/reference/senaite_fields.md),
[`senaite_types()`](https://prcleary.github.io/sen8r/reference/senaite_types.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Plan first (dry_run = TRUE is the default), then write.
senaite_create("department", list(
  title = "Microbiology", department_id = "MICRO",
  manager = "alice@example.org"), profile = "lab")
senaite_create("department", list(
  title = "Microbiology", department_id = "MICRO",
  manager = "alice@example.org"), profile = "lab", dry_run = FALSE)

# A client contact is created inside its client.
senaite_create("clientcontact", list(
  client = "EXH", firstname = "Paul", surname = "Cleary",
  email_address = "paul@example.org"), profile = "lab", dry_run = FALSE)

# An analysis service with result options (child sheet rows).
senaite_create("analysisservice", list(
  title = "Colony count", keyword = "colony_count",
  category = "Microbiology", result_type = "numeric",
  result_options = list(list(result_value = "0", result_text = "None"))),
  profile = "lab", dry_run = FALSE)

# Every field of a type, and the writable types in creation order:
senaite_fields("analysisservice")
senaite_types(writable_only = TRUE)
} # }
```
