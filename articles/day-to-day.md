# Day-to-day administration

The initial import is rarely the end of the story. This guide covers the
everyday tasks: adding or changing metadata, managing users and
passwords, and looking things up. Every write is verified by reading the
object back.

## Write semantics: read this first

Not every “create” behaves the same way. The rule for the registry
engine
([`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)/[`senaite_update()`](https://prcleary.github.io/sen8r/reference/senaite_update.md)
and the workbook import) is **upsert by natural key**; the exceptions
are called out here and in their help pages.

| Command | Re-running with the same values | Notes |
|----|----|----|
| [`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md) (default `if_exists = "update"`) | `unchanged` — no duplicate | Absent → create; different supplied fields → update in place. `if_exists = "skip"`/`"error"` change existing-key behaviour. |
| [`senaite_update()`](https://prcleary.github.io/sen8r/reference/senaite_update.md) | `unchanged` | Update-only: errors if the natural key does not exist. |
| [`senaite_import_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_import_workbook.md) | metadata/setting rows `unchanged` | Same upsert per row (Settings included), so a repeat run creates no duplicates. Limits: not transactional (written rows stay; fix and re-run to resume), never deletes absent objects, blank cells never clear values; `LabUsers` rows are reused but still report `created`. See the workbook guide. |
| [`senaite_create_lab_user()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_user.md) | same account, link and groups | Existing password is left alone unless `reset_password = TRUE`; groups are *added*, never removed. |
| [`senaite_create_department()`](https://prcleary.github.io/sen8r/reference/senaite_create_department.md) | **errors** | Refuses if the title/code already exists; it never updates. Prefer [`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md). |
| [`senaite_create_lab_contact()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_contact.md) | **creates a duplicate** | Always posts a new contact. Prefer [`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md) (matched by email) in scripts. |
| [`senaite_deactivate()`](https://prcleary.github.io/sen8r/reference/senaite_deactivate.md) / [`senaite_activate()`](https://prcleary.github.io/sen8r/reference/senaite_activate.md) | errors once already in that state | Workflow transitions: the second call fails because the transition is no longer available. Check the state with [`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md) first if unsure. |
| [`senaite_set_password()`](https://prcleary.github.io/sen8r/reference/senaite_set_password.md) | sets the password again | With a generated password each live call changes it; the old one cannot be read back. |

Direct calls take R values (`TRUE`/`FALSE`, numbers); workbook cells
hold the same things as text. A field you omit or leave blank is left
unchanged — it never clears the stored value. Child tables (result
options, breakpoints, template services/partitions) are the exception in
one direction: when you supply them they replace the parent’s grid, so
supply the complete list.

## Profiles

``` r

library(sen8r)
senaite_set_profile("lab", base_url = "https://lims.example.org/senaite",
                    username = "admin")
senaite_list_profiles()
senaite_check_connection(profile = "lab")   # version, account, URL
senaite_remove_profile("old-lab")
```

The default profile resolves from option `sen8r.profile`, then
`SEN8R_PROFILE`, then `"default"`. A plain-HTTP URL needs
`allow_http = TRUE`; redirects are refused. Mark a disposable instance
with `test_instance = TRUE`.

## Find out what you can write

``` r

senaite_types(writable_only = TRUE)   # writable types, in creation order
senaite_fields("analysisservice")     # every field of a type
```

These are generated from the registry, so they always match the code.
The `column` is what you put in `values`; `kind`, `required`,
`updatable`, `to`/`match` (for references) and `choices` tell you what
is allowed.

## Add a new analysis service

A realistic addition: a new numeric test with a unit, priced, in a
category and department, with a default result. The references below
exist in the shipped example laboratory, so the call runs as-is against
an instance imported from it.

``` r

senaite_create("analysisservice", list(
  title       = "Cystatin C",
  keyword     = "cystatin_c",          # natural key; not updatable later
  category    = "Renal Function Tests", # resolved by title
  department  = "Chemical Pathology",   # resolved by title
  method      = "Default method",       # default method title — always set one
  result_type = "numeric",
  unit        = "mg/L",
  description = "Cystatin C by immunonephelometry.",
  price       = 8.50,
  precision   = 2L,
  max_time_allowed = list(days = 1, hours = 0, minutes = 0)  # turn-around limit
), profile = "lab", dry_run = FALSE)
```

Plan first by omitting `dry_run = FALSE` (the default is a dry run).
References take a readable value (a category/department title, a
manager’s email, a method title) and are resolved to UIDs.

Always specify `method` **and** include it in `methods` (the
`;`-separated list of available methods): SENAITE only offers the
available methods in the service’s default-method selector, so a method
that is not in `methods` is stored but shows as “None” in the Web UI
(and analyses inherit the service’s method). sen8r rejects a `method`
that is not among the supplied `methods`, and on create it defaults
`methods` to `method` when you omit `methods`. Methods are ordinary
`Method` objects - create them first (`senaite_create("method", ...)`)
or in the workbook’s `Methods` sheet.

### The rest of the service form

The registry covers the Web UI fields that the API can write, including
the ones that are easy to miss:

- **Turn-around and holding limits**: `max_time_allowed` (maximum
  turn-around time) and `max_holding_time` (maximum holding/stability
  time) take `list(days = , hours = , minutes = )` in a direct call, or
  a bare day count (`max_time_allowed = 5`). In the workbook they are
  the `max_time_allowed_days/_hours/_minutes` (and `max_holding_time_*`)
  columns. Supply the complete parts you care about: a part you omit is
  left unset, not preserved.
- **Quality settings**: `duplicate_variation` (alert threshold %),
  `self_verification` (`-1` system default, `0` no, `1` yes),
  `number_of_required_verifications`, `accredited`,
  `attachment_required`.
- **Limits**: `lower_detection_limit`/`upper_detection_limit` (set by a
  follow-up, like the boolean flags), `lower_limit_of_quantification` /
  `upper_limit_of_quantification` (LLOQ/ULOQ),
  `detection_limit_selector`, `allow_manual_detection_limit`,
  `allow_manual_uncertainty`, `precision_from_uncertainty`.
- **Instruments**: `instrument` (default instrument title) and
  `instruments` (`;`-separated available titles), like
  `method`/`methods`.
- **Child grids** (direct call: a list of rows; workbook: their own
  sheets keyed by service keyword): `result_options`, `unit_choices`,
  `uncertainties`, `interim_fields` (result variables; `choices` is a
  `;`-separated string or character vector) and `conditions`
  (registration questions). See the type guide for the subfields of
  each.

What sen8r still cannot do for a service: create or link a
**Calculation** (calculations cannot be created through the API at all —
see the manual-steps list in the setup guide — and the registry has no
calculation-reference field, so link an existing calculation in the Web
UI), and edit most fields of the **add-on-created AST services**
(SENAITE returns 401; services sen8r creates are fully writable).
Everything above is in `senaite_fields("analysisservice")`.

### With result options (a select test)

``` r

senaite_create("analysisservice", list(
  title       = "Blood culture",
  keyword     = "blood_culture",
  category    = "Microbiology",
  result_type = "select",
  result_options = list(
    list(result_value = "0", result_text = "No growth"),
    list(result_value = "1", result_text = "Growth")
  )
), profile = "lab", dry_run = FALSE)
```

`result_options` rows are the `ResultOptions` child sheet, attached to
the service by its keyword.

## Add many services from a CSV

The same call scales to a whole batch. Keep one row per service in a CSV
whose columns are the registry’s `column` names
(`senaite_fields("analysisservice")`), with references as readable
values. Plan first, then apply, collecting failures instead of stopping
on the first bad row:

``` r

library(data.table)
rows <- fread("new-services.csv")

# 1. Plan: the default dry run reports create / update / unchanged per row.
for (i in seq_len(nrow(rows))) {
  plan <- senaite_create("analysisservice", as.list(rows[i]), profile = "lab")
  cat(rows$keyword[i], "->", plan$action, "\n")
}

# 2. Apply. A bad row is reported and the loop continues.
for (i in seq_len(nrow(rows))) {
  tryCatch(
    senaite_create("analysisservice", as.list(rows[i]),
                   profile = "lab", dry_run = FALSE),
    error = function(e) {
      message("row ", i, " (", rows$keyword[i], "): ", conditionMessage(e))
    }
  )
}
```

The loop is idempotent:
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
is an upsert by natural key, so a re-run reports `unchanged` for every
row already applied and creates no duplicates. A blank cell leaves the
stored value unchanged. The same pattern works for every writable type;
for a whole instance, prefer the workbook — it orders the sheets, checks
everything offline and gives you a run log
([`vignette("workbook-import", package = "sen8r")`](https://prcleary.github.io/sen8r/articles/workbook-import.md)
shows the CSV-to-sheet equivalent).

## Change an existing object

Match by the natural key and supply only the fields to change. A blank
value leaves the existing value unchanged.

``` r

# Raise the price of an existing service (matched by keyword).
senaite_update("analysisservice", list(keyword = "crp", price = 9.00),
               profile = "lab", dry_run = FALSE)

# Reassign a department's manager (matched by department_id).
senaite_update("department", list(department_id = "micro",
                                  manager = "alice.microbe@example.org"),
               profile = "lab", dry_run = FALSE)
```

[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
with `if_exists = "update"` (the default) does the same create-or-update
in one call;
[`senaite_update()`](https://prcleary.github.io/sen8r/reference/senaite_update.md)
insists the object already exists. Natural keys (`keyword`,
`department_id`, `prefix`, …) cannot be changed - a row with a different
key is a new object.

## Link a profile to services, and a template to partitions

These are the high-volume links, and they are fully automatable:

``` r

senaite_create("analysisprofile", list(
  title = "Renal Function Tests", profile_key = "renal",
  services = "serum_creatinine;serum_urea;urate"
), profile = "lab", dry_run = FALSE)

senaite_create("sampletemplate", list(
  title = "Urine microscopy", auto_partition = FALSE,
  sampletype = "Urine",
  services = list(list(service = "urine-micro-wbc-pus", part_id = "1", hidden = FALSE)),
  partitions = list(list(part_id = "1", sampletype = "Urine",
                         container = "Urine Collection Cup", preservation = "None"))
), profile = "lab", dry_run = FALSE)
```

## Microbiology and AST metadata

Antibiotics, organisms, breakpoints tables and AST panels are ordinary
registry types, so the same upsert rules apply (keyed by title;
antibiotics are referred to by abbreviation in breakpoint rows and
panels, breakpoint rows refer to microorganism *categories*). Create
them in dependency order — classes → antibiotics → categories →
organisms → breakpoints table → panel. The dedicated guide works through
a complete CLSI-style example call by call:

- [`vignette("microbiology-ast", package = "sen8r")`](https://prcleary.github.io/sen8r/articles/microbiology-ast.md)
  — *Setting up microbiology and AST with individual commands*.

In short, a panel is one
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
whose `antibiotics` and `microorganisms` fields are `;`-separated
abbreviations/titles and whose `breakpoints_table` is the table title;
the table’s rows are nested under `breakpoints = list(...)`. No
spreadsheet is required, although the workbook holds the same objects if
you prefer to edit them in Excel.

## Users, groups and passwords

Roles come from group membership (`LabManagers`, `Analysts`,
`LabClerks`, `Verifiers`, `Publishers`, `Clients`, …). The contact can
be a lab or a client contact.

``` r

u <- senaite_create_lab_user("bob", "Bob Chemist", "bob.chemist@example.org",
                             groups = "Analysts", contact = "bob.chemist@example.org",
                             profile = "lab", dry_run = FALSE)
u$password   # generated once for a new account - store it now
```

`bob.chemist@example.org` is one of the contacts from the setup guide’s
example workbook; use an email that already exists as a lab or client
contact.

For an existing account the password is left alone (`password = NA`). To
reset it:

``` r

u <- senaite_create_lab_user("bob", "Bob Chemist", "bob.chemist@example.org",
                             reset_password = TRUE, profile = "lab",
                             dry_run = FALSE)
u$password   # the new password
```

## Lookups

``` r

dep <- senaite_lookup("department", profile = "lab")
dep(c("Microbiology", "Chemical Pathology"), from = "title", to = "uid")
```

[`senaite_lookup()`](https://prcleary.github.io/sen8r/reference/senaite_lookup.md)
downloads an endpoint once and translates between fields.
[`senaite_search()`](https://prcleary.github.io/sen8r/reference/senaite_search.md)
checks every filter index exists before querying, so a misspelled index
cannot silently return everything:

``` r

senaite_search("analysisrequest",
               query = list(review_state = "verified",
                            getDateReceived = "2026-01-01"),
               profile = "lab")
```

## Deactivating

SENAITE setup objects are deactivated rather than deleted (the API
cannot delete content as `admin`). These perform the workflow transition
on the object matched by its natural key and return the new review
state. They are not no-ops on a repeat call: once an object is inactive,
`deactivate` is no longer available and the call errors (and vice versa)
— check the state first if a script may run twice.

``` r

senaite_deactivate("analysisservice", "old_test", profile = "lab")
senaite_activate("analysisservice", "old_test", profile = "lab")
```

Deactivated objects stay referenced by historical samples but are hidden
from new selection, which is why deactivation is preferred over
deletion.

## What still needs the web UI

A short checklist (all low-volume): the laboratory supervisor,
sample-point sample-types, calculations, editing the add-on-created AST
services, report templates and dynamic specs. See
[`vignette("senaite-api", package = "sen8r")`](https://prcleary.github.io/sen8r/articles/senaite-api.md)
for the evidence behind each.
