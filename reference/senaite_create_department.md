# Create a SENAITE department

Creates a department using the URL-encoded form tested with SENAITE
2.6.0. The manager must already exist as a LabContact. After creation,
fetches the saved department and verifies its code and manager UID.

## Usage

``` r
senaite_create_department(
  title,
  department_id,
  manager_uid,
  profile = "default",
  parent_path = "/senaite/setup/departments"
)
```

## Arguments

- title:

  Department title, for example `"Haematology"`.

- department_id:

  Department code, for example `"Haem"`.

- manager_uid:

  UID of the existing LabContact who manages the department.

- profile:

  SENAITE connection profile.

- parent_path:

  Site path to the departments folder.

## Value

The original create response, after successful verification.

## Details

This is a convenience wrapper for one object. The registry-driven
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
covers the same type and supports `dry_run` and `if_exists`; use it for
a workbook or a repeatable script. Either route reads the saved object
back and compares it with what was sent.

Unlike
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md),
this is **not an upsert**: it first checks for a department with the
same title or code in `parent_path` and errors before posting if one
exists. A re-run therefore fails rather than duplicating or updating —
use
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
(matched by `department_id`) to update an existing department.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_create_department("Microbiology", "MICRO", manager_uid, profile = "lab")
} # }
```
