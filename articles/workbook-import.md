# Workbook import for implementers

The workbook engine turns one Excel file into a configured instance.
This guide is for people implementing or extending an import.

## The pieces

| Function | Purpose |
|----|----|
| `senaite_write_template(path)` | Write the blank template (sheets in creation order). |
| `senaite_read_workbook(path)` | Read every sheet as text, keeping Excel row numbers. |
| `senaite_check_workbook(wb)` | Offline validation; returns a data.table of issues. |
| `senaite_import_workbook(wb, dry_run, ...)` | Plan or apply, in dependency order. |
| `senaite_export_setup(path, complete)` | Read an instance back into the workbook format. |
| `senaite_compare_workbooks(input, exported)` | Check that every non-blank input cell reached the instance. |
| [`senaite_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_example_workbook.md) / `senaite_write_example_workbook(path)` | The shipped example laboratory, as a list or a file. |
| `senaite_write_workbook(wb, path)` | Write any workbook list to an .xlsx file. |
| `senaite_convert_legacy_export(path)` | Map an older Bika/SENAITE setup export to the workbook format. |

## Read and check

``` r

wb <- senaite_read_workbook("setup.xlsx")
issues <- senaite_check_workbook(wb)
issues  # zero rows means ready
```

Blank cells are read as `""` and rows with no values are dropped, so an
untouched template passes the check. The check validates required
values, unknown columns, duplicate natural keys, cross-sheet references
and child-table parent keys.

## Plan, then apply

``` r

plan <- senaite_import_workbook(wb, dry_run = TRUE, profile = "lab")
table(plan$sheet, plan$action)

res <- senaite_import_workbook(wb, dry_run = FALSE, profile = "lab",
                               run_log = "import-log.csv")
```

Each row gets an action: `create`, `update`, `unchanged`, `blocked` (its
add-on is absent) or `error`. The run log records each row’s UID.
Generated lab-user passwords are returned on `attr(res, "passwords")`,
never in the run log.

### Idempotence — and its limits

Under the default `if_exists = "update"` the import is an **upsert by
natural key**: absent key → `create`, identical row → `unchanged`
(nothing written), different supplied values → `update` in place.
Re-running the *same* workbook therefore creates no duplicates and
converges the fields the workbook supplies. A dry run (`dry_run = TRUE`)
writes nothing at all and can be repeated freely; use it to preview
exactly those actions.

That convergence is the extent of the guarantee — the import is **not**
a transaction and **not** a mirror of the workbook:

- **No rollback.** If a row fails, the rest of that sheet is skipped in
  a live run and the report contains an `error` row; treat the run as
  incomplete. Rows already written stay written — fix the cause and
  re-run the same workbook to resume (completed rows report
  `unchanged`). The run log is written either way, so a partial run is
  auditable.
- **Nothing is removed.** Objects absent from the workbook are never
  deleted or deactivated, and changing a natural key creates a *new*
  object, leaving the old one in place. Removing a row does not remove
  the object.
- **Blank never clears.** A blank cell leaves the stored value alone —
  it cannot be used to clear a field, unlink a reference, or empty a
  child grid (a parent with no child rows in the workbook keeps its
  existing rows). Fields not in the workbook, and non-updatable natural
  keys, are untouched.
- **Child grids replace as a set.** When child rows *are* supplied for a
  parent they replace that parent’s complete grid; deleting one child
  row from the sheet therefore removes it on the next import, while
  deleting them all leaves the grid unchanged.
- **Matching caveats.** Matching is by the registry natural key
  (trimmed, case-insensitive). Deactivated duplicates are ignored — an
  active object wins, and if only an inactive copy exists a new active
  object is created (use
  [`senaite_activate()`](https://prcleary.github.io/sen8r/reference/senaite_activate.md)
  to reuse the inactive one deliberately). Two *active* objects with the
  same key are an `error` on every run until you resolve them.
  References resolved by a readable value (a sample-type title, a
  category title) follow the same rule: an inactive title duplicate does
  not make the reference ambiguous, but two active ones do. Rows whose
  add-on is missing report `blocked` on every run until the add-on is
  installed.

Two modes change the repeat behaviour. `if_exists = "skip"` leaves
existing objects untouched (action `skip`) and only creates what is
missing — safe to repeat, but it never applies workbook edits to
existing objects. `if_exists = "error"` makes any existing key an error,
so it is suitable only for a first import into an empty instance.

`LabUsers` rows are the one reporting exception. An existing account is
reused — groups are added (never removed), the contact link is
re-applied, the password is left alone, and stored name/email are not
updated — but the live report still says `created` (and a dry run says
`plan`) rather than `unchanged`. Judge a re-run by the metadata/setting
rows, not by that label. Generated passwords appear only in
`attr(res, "passwords")` for genuinely new accounts.

Use `sheets = c("Departments", "AnalysisServices")` to import a subset.
The same upsert engine backs individual
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
calls, so a workbook row and the equivalent call behave identically —
see
[`vignette("microbiology-ast", package = "sen8r")`](https://prcleary.github.io/sen8r/articles/microbiology-ast.md)
for the breakpoints/panel version.

## Child tables

`ResultOptions`, `SpecRanges`, `TemplateServices`, `TemplatePartitions`
and `Breakpoints` are separate sheets keyed by the parent’s natural key.
The engine attaches the rows to their parent and writes them as a list
of dicts. When a child sheet supplies rows for a parent they replace
that parent’s grid (supply the complete list); a parent with no child
rows keeps its existing rows. An `AnalysisSpec` is keyed by its
**title**, so a sample type may have more than one spec; `SpecRanges`
uses that title too.

## Export and compare

``` r

senaite_export_setup("exported.xlsx", profile = "lab")
problems <- senaite_compare_workbooks("setup.xlsx", "exported.xlsx")
problems  # zero rows means every input value reached the instance
```

The comparison is deliberately forgiving about representation and strict
about meaning: case is ignored, numbers are compared numerically, and
`;`-separated lists as sets. Blank input cells are not compared, because
a blank cell leaves the existing value unchanged. Child rows are matched
under their parent key. A changed value is reported with both sides, for
example `price: workbook '8.50' vs export '9.00'`.

`complete = TRUE` exports all available fields, the current Settings
values and the lab user accounts (without passwords), plus a `_meta`
provenance sheet. The default export is round-trip-safe: re-importing it
changes nothing.

In a source checkout, a scripted end-to-end run (import → re-run must be
all `unchanged` → export and compare) is `dev/e2e-build.R`; the
fresh-instance walkthrough is `dev/e2e-walkthrough.md` (see
`CONTRIBUTING.md` for what lives in `dev/`).

## Start from the example

``` r

senaite_write_example_workbook("example.xlsx")
wb <- senaite_example_workbook()   # the same content, in memory
names(wb)
```

The example is a full teaching-hospital laboratory distilled from a real
SENAITE export (pseudonymised): 180 services across 86 categories and 7
departments, sample types/containers/specs/profiles/templates,
WHONET-coded antibiotics, all eight WHO GLASS surveillance pathogens
with CLSI M100 training-subset breakpoints and matching AST panels. Edit
a copy rather than building every sheet from scratch.
[`senaite_write_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_write_workbook.md)
writes a modified list back to disk. Note the workbook is text
throughout — booleans appear as `TRUE`/`FALSE` cells — while the
equivalent direct
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
calls in
[`vignette("type-examples")`](https://prcleary.github.io/sen8r/articles/type-examples.md)
and
[`vignette("microbiology-ast")`](https://prcleary.github.io/sen8r/articles/microbiology-ast.md)
use logicals and numbers.

Mapped services carry their LOINC code at the end of the description
(`... | LOINC: 2345-7`) — a documented convention, not a SENAITE field.
The mapping table ships as
`system.file("extdata", "loinc-mapping.csv", package = "sen8r")`
(keyword, LOINC code, long common name, canonical UCUM unit); it is a
partial training subset, so verify codes against the current LOINC
release before clinical use. The example data itself ships as one CSV
per sheet under `inst/extdata/example-lab/`;
`data-raw/build-example-lab.R` regenerates those CSVs from a legacy
export.

## Fill a sheet from a CSV

A sheet is a data frame, so a CSV export from your own system can fill
it directly. The columns are the sheet’s columns
([`senaite_fields()`](https://prcleary.github.io/sen8r/reference/senaite_fields.md)
/ the template header), references as readable values:

``` r

library(data.table)
wb <- senaite_read_workbook("setup.xlsx")      # the template, or your workbook
wb$AnalysisServices <- fread("services.csv")
# .row is the Excel row number used in reports; read_workbook() adds it, and a
# sheet you replace from a CSV needs it too.
wb$AnalysisServices$.row <- seq_len(nrow(wb$AnalysisServices)) + 1L

issues <- senaite_check_workbook(wb)           # fix everything offline first
stopifnot(nrow(issues) == 0L)

senaite_import_workbook(wb, dry_run = TRUE, profile = "lab")   # the plan
senaite_import_workbook(wb, dry_run = FALSE, profile = "lab")  # apply
```

The import is the same upsert as every other route: a re-run reports
`unchanged`, and a blank cell never clears a stored value. Child tables
(`ResultOptions`, `SpecRanges`, …) are filled the same way, keyed by the
parent’s natural key. For one-off rows rather than a whole sheet, the
[`fread()`](https://rdrr.io/pkg/data.table/man/fread.html) +
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
loop in
[`vignette("day-to-day", package = "sen8r")`](https://prcleary.github.io/sen8r/articles/day-to-day.md)
is the lighter tool.

## Settings beyond the curated list

The `Settings` sheet accepts the friendly names from
[`senaite_write_template()`](https://prcleary.github.io/sen8r/reference/senaite_write_template.md)
and any key addressed as `<target>:<key>`:

``` r

settings <- data.frame(
  setting = c("self_verification", "bika_setup:AutoLogOff",
              "registry:senaite.patient.gender_visible"),
  value = c("true", "60", "true")
)
```

Targets are `bika_setup`, `setup` and `registry`. An untyped value is
converted using the current value’s type (boolean, integer, number or
text), so a boolean key never receives the string `"true"`. Only
**scalar** settings can be set: list/dict values (workdays, e-mail
bodies, navigation types, …) must stay in the web UI (the sheet refuses
them with an error rather than corrupting them), and files, add-ons,
users/roles and ZODB operations are not settings. The [setup
guide](https://prcleary.github.io/sen8r/articles/setup-from-scratch.md)
has the target-by-target coverage table.

## Converting a legacy export

``` r

wb <- senaite_convert_legacy_export("legacy-export/")   # CSV files or .xlsx
senaite_check_workbook(wb)
senaite_write_workbook(wb, "converted.xlsx")
```

The converter matches sheets by workbook sheet name, entity type or
portal type, and columns by workbook column, write key or read key,
ignoring case and punctuation. It fills every target column, so the
result can be checked and edited. References must be readable values
(titles, keywords, emails), not UIDs; unmapped columns are reported and
dropped (`strict = TRUE` makes them an error).

A *raw API dump* (an older `senaite_get(complete = TRUE)` export with
`.uid`/`.url` reference expansions and `➕`-joined multi-values) needs
the references resolved first: `data-raw/build-example-lab.R` does
exactly that for the shipped example (UID → title/keyword/e-mail,
child-table expansion, rationalisation), and is the worked template for
converting your own dump.

## What stays manual

See the write-coverage evidence in
[`vignette("senaite-api", package = "sen8r")`](https://prcleary.github.io/sen8r/articles/senaite-api.md).
In short: calculations, the laboratory supervisor, sample-point
sample-types, editing add-on-created AST services, report templates and
dynamic specs.
