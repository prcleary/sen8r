# Import a setup workbook into an instance

Plans every row (dry run) or creates/updates objects in creation order,
verifying each by reading it back. If a row fails in a live run, the
rest of that sheet is skipped and the report contains an `error` row:
treat the run as incomplete, fix the cause, and re-run the same workbook
(rows already written report `unchanged`).

## Usage

``` r
senaite_import_workbook(
  wb,
  sheets = NULL,
  if_exists = c("update", "skip", "error"),
  dry_run = TRUE,
  profile = senaite_default_profile(),
  run_log = NULL
)
```

## Arguments

- wb:

  A workbook from
  [`senaite_read_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_read_workbook.md),
  or a path.

- sheets:

  Optional character vector of sheet names to import.

- if_exists:

  `"update"` (default), `"skip"` or `"error"`.

- dry_run:

  If `TRUE` (default), plan without writing.

- profile:

  Connection profile.

- run_log:

  Optional CSV path to write a per-row run log with UIDs.

## Value

A data.table with one row per input row: sheet, row, action, uid,
message. Generated lab-user passwords are attached as the `passwords`
attribute (named by username) and are never written to the run log.

## Details

Settings are applied first, then objects are created or updated in the
registry's dependency order; child-table rows are attached to their
parent by its natural key. The run log is written when `run_log` is
supplied, including for a partially completed run. In an interactive
session a live run asks you to confirm the instance URL before the first
write.

**Extent of idempotence.** Under the default `if_exists = "update"` each
metadata/setting row is an upsert by natural key: an absent key is
created, an identical row reports `unchanged` (nothing is written), and
differing supplied values `update` the same object in place. Re-running
the *same* workbook therefore creates no duplicates and converges the
fields the workbook supplies. That is the whole extent of the guarantee:

- It is not a transaction and not a mirror. Rows written before a
  failure stay written (re-running is the resume mechanism, not a
  rollback); objects absent from the workbook are never deleted or
  deactivated; changing a natural key creates a new object and leaves
  the old one.

- Blank cells never clear a stored value, and a parent with no child
  rows in the workbook keeps its existing child grid. When child rows
  *are* supplied for a parent they replace its grid as a complete set.

- Only supplied, non-blank, updatable fields converge; natural keys and
  fields not in the workbook are left as they are. Deactivated
  duplicates are ignored when matching (an active duplicate wins); two
  active objects with the same key are an `error` until resolved.

- `LabUsers` rows are the reporting exception: an existing account is
  reused (groups added, contact link re-applied, password left alone;
  stored name/email are not updated), but the live report still says
  `created` (`plan` in a dry run) rather than `unchanged`.

With `if_exists = "skip"`, existing objects are left untouched (`skip`);
with `"error"`, an existing key is an error, so a repeat run does not
succeed. Rows whose add-on is missing report `blocked` on every run
until the add-on is installed. A dry run writes nothing and may be
repeated.

## Examples

``` r
if (FALSE) { # \dontrun{
path <- system.file("extdata", "example-setup.xlsx", package = "sen8r")
senaite_import_workbook(path, dry_run = TRUE, profile = "lab")   # plan
senaite_import_workbook(path, dry_run = FALSE, profile = "lab")  # apply
} # }
```
