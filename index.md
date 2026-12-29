# sen8r

sen8r connects R to the JSON API of [SENAITE
LIMS](https://www.senaite.com). Use it to read samples, results and
patients; to set up a new instance from a workbook of laboratory
metadata; or to look up records and catalog indexes in a pipeline.

The package is **agnostic to the metadata** it reads or writes: a type
registry and an Excel workbook drive everything, so the same code sets
up any laboratory. sen8r is in early development. **This release targets
SENAITE 2.6.0** — the version it is built and verified against, recorded
in the package DESCRIPTION and returned by
[`senaite_target_version()`](https://prcleary.github.io/sen8r/reference/senaite_target_version.md).
SENAITE is a work in progress, so later sen8r releases will target later
SENAITE versions;
[`senaite_check_connection()`](https://prcleary.github.io/sen8r/reference/senaite_check_connection.md)
reports the instance’s version and whether it matches the target. See
[NEWS.md](https://prcleary.github.io/sen8r/NEWS.md) and the [development
plan](https://prcleary.github.io/sen8r/PLAN.md).

## Installation

Install the development version from GitHub:

``` r

# install.packages("remotes")
remotes::install_github("prcleary/sen8r", ref = "dev")
```

## Five-minute start

Save a connection profile once on each computer. You are asked for the
password, which is kept in Windows Credential Manager on Windows, or in
an encrypted file keyring on Linux. It never appears in your R history.

``` r

library(sen8r)

senaite_set_profile(
  profile = "lab",
  base_url = "https://lims.example.org/senaite",
  username = "jsmith"
)

senaite_check_connection(profile = "lab")   # version, account, URL
```

Run
[`senaite_set_profile()`](https://prcleary.github.io/sen8r/reference/senaite_set_profile.md)
again with the same name to change the details. For an instance on a
local network without HTTPS, add `allow_http = TRUE`. Mark a disposable
instance with `test_instance = TRUE`.

Then read what you need:

``` r

# Verified samples with all their fields, as a data.table (dates parsed to UTC)
samples <- senaite_get(
  "analysisrequest",
  query = list(review_state = "verified"),
  complete = TRUE, flatten = TRUE, profile = "lab"
)

# The same, using the getter for that type
clients <- senaite_get_clients(profile = "lab")

# One record, by its UID
record <- senaite_get_record("0123456789abcdef0123456789abcdef", profile = "lab")
```

[`senaite_search()`](https://prcleary.github.io/sen8r/reference/senaite_search.md)
checks that every filter index exists before querying, so a misspelled
index cannot silently return everything.
[`senaite_lookup()`](https://prcleary.github.io/sen8r/reference/senaite_lookup.md)
downloads an endpoint once and translates between fields, for example
title to UID:

``` r

department <- senaite_lookup("department", profile = "lab")
department(c("Microbiology", "Haematology"), from = "title", to = "uid")
```

## Extracting data and the daily refresh

[`senaite_extract_samples()`](https://prcleary.github.io/sen8r/reference/senaite_extract_samples.md),
[`senaite_extract_results()`](https://prcleary.github.io/sen8r/reference/senaite_extract_results.md)
and
[`senaite_extract_patients()`](https://prcleary.github.io/sen8r/reference/senaite_extract_patients.md)
return typed data.tables with stable snake_case columns that join on
UID.
[`senaite_refresh()`](https://prcleary.github.io/sen8r/reference/senaite_refresh.md)
runs the daily full refresh and writes one file per table, each with an
`extracted_at` timestamp:

``` r

senaite_refresh(dir = "senaite-data", profile = "lab")
```

Files are Parquet when the nanoparquet package is installed (CSV
otherwise) and are written under a temporary name, then renamed, so a
failed run never leaves a half-written file. The Pipelines guide covers
running it from Windows Task Scheduler, cron or a systemd timer.

## AMR outputs

[`senaite_extract_ast()`](https://prcleary.github.io/sen8r/reference/senaite_extract_ast.md)
returns one row per sample, organism and antibiotic (S/I/R, MIC, zone
diameter, disk content, breakpoints table, reportable and extrapolated
flags).
[`senaite_extract_isolates()`](https://prcleary.github.io/sen8r/reference/senaite_extract_isolates.md)
pivots it into a WHONET/BacLink line list:

``` r

ast <- senaite_extract_ast(profile = "lab")

isolates <- senaite_extract_isolates(
  profile = "lab",
  admission_field = "DateOfHospitalisation",  # the senaite.starter field
  mapping = whonet_codes,              # optional abbreviation -> WHONET code
  origin = TRUE                       # GLASS hospital/community
)
```

To *set up* the AST metadata those extracts depend on (antibiotic
classes and antibiotics, microorganism categories and organisms, a
CLSI-style breakpoints table and an AST panel), use ordinary
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
calls — no spreadsheet required. The dedicated [microbiology/AST
guide](https://prcleary.github.io/sen8r/articles/microbiology-ast.html)
works through the complete sequence, including nested breakpoint rows;
the workbook holds the same objects if you prefer Excel.

## Creating and updating setup data

[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
and
[`senaite_update()`](https://prcleary.github.io/sen8r/reference/senaite_update.md)
work on any writable type. Values use the workbook column names,
references take a readable value (a title, a keyword, an email address),
and `dry_run = TRUE` is the default: you see the payload before anything
is sent.

``` r

senaite_create("analysisservice", list(
  title       = "Cystatin C",
  keyword     = "cystatin_c",          # natural key; not updatable later
  category    = "Renal Function Tests", # resolved by title
  department  = "Chemical Pathology",   # resolved by title
  method      = "Default method",       # default method (always set one)
  result_type = "numeric",
  unit        = "mg/L",
  price       = 8.50,
  precision   = 2L,
  max_time_allowed = list(days = 1, hours = 0, minutes = 0)
), profile = "lab", dry_run = FALSE)
```

These are **upserts by natural key**: run the same call again and every
supplied value is compared — identical reports `unchanged`, differences
update the same object in place, and nothing is duplicated
([`senaite_update()`](https://prcleary.github.io/sen8r/reference/senaite_update.md)
is the update-only variant and errors if the object is absent). Values
are R values: `TRUE`/`FALSE` and numbers unquoted, whereas workbook
cells hold the same values as text. Create functions read each object
back and stop with an error if it was not saved as sent. They never
retry a request: if one fails, check SENAITE before running it again, in
case the write landed. Two convenience creators are exceptions and are
*not* upserts:
[`senaite_create_lab_contact()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_contact.md)
always posts a new contact, and
[`senaite_create_department()`](https://prcleary.github.io/sen8r/reference/senaite_create_department.md)
errors if the title/code already exists — prefer
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
in repeatable scripts.

Deactivate instead of deleting when an object is no longer needed
([`senaite_deactivate()`](https://prcleary.github.io/sen8r/reference/senaite_deactivate.md)
and
[`senaite_activate()`](https://prcleary.github.io/sen8r/reference/senaite_activate.md));
the API cannot delete content.

## Setting up a new instance

The recommended path is a spreadsheet:

``` r

senaite_write_template("lab-setup.xlsx")       # one sheet per type, in order
# fill it in, then:
issues <- senaite_check_workbook("lab-setup.xlsx")   # offline; fix every row
plan   <- senaite_import_workbook("lab-setup.xlsx", dry_run = TRUE)
senaite_import_workbook("lab-setup.xlsx", dry_run = FALSE, profile = "lab")
```

A full teaching-hospital example ships with the package — 180 services,
GLASS organisms with CLSI breakpoints and AST panels, LOINC-mapped where
possible: `senaite_write_example_workbook("example.xlsx")` writes an
editable copy.

The import applies the `Settings` sheet first, then creates or updates
objects in dependency order, attaching child rows by their parent’s
natural key. Under the default `if_exists = "update"` it is an upsert by
natural key, so re-running the same workbook is safe: metadata and
setting rows that already match report `unchanged` and nothing is
duplicated. The limits matter, though: it is not transactional (rows
written before a failure stay written — fix the cause and re-run to
resume), it never deletes objects that are absent from the workbook, and
blank cells leave stored values alone rather than clearing them
(supplied child rows for a parent, by contrast, replace its complete
grid). The [workbook
guide](https://prcleary.github.io/sen8r/articles/workbook-import.html)
spells out the full extent, including the `skip`/`error` modes.
Individual
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
calls (the microbiology/AST guide is a worked example) use exactly the
same engine if you only need a small change. Lab users are created with
[`senaite_create_lab_user()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_user.md)
— an existing account is reused, its groups/link are re-applied and its
password left alone unless reset, although the import report still
labels such rows `created` — and initial passwords are shown once.

A few low-volume steps are not writable through the API: the laboratory
supervisor, sample-point sample types, calculations, report templates
and dynamic analysis specs, and editing the AST add-on’s own services.
The [setup
guide](https://prcleary.github.io/sen8r/articles/setup-from-scratch.html)
lists each one with the exact web-interface steps, and the [workbook
guide](https://prcleary.github.io/sen8r/articles/workbook-import.html)
covers the dry run, the run log, export and comparison.

[`senaite_export_setup()`](https://prcleary.github.io/sen8r/reference/senaite_export_setup.md)
writes an instance’s setup back to the workbook format for a backup or a
migration. Use `complete = TRUE` to include every available field, the
current settings and the lab user accounts.

## Test data on a disposable instance

Test-data functions write to an instance, so they refuse any profile not
marked as disposable (`test_instance = TRUE`):

``` r

senaite_create_patient("MRN-001", firstname = "Ada", surname = "Lovelace",
                       profile = "sandbox")

sample <- senaite_create_sample(
  client = "EXH", sample_type = "Whole blood",
  services = c("haemoglobin", "total_white_cell_count"),
  patient = "MRN-001", profile = "sandbox"
)

senaite_do_transition(sample, "receive", profile = "sandbox")
senaite_set_results(sample$uid,
                    list(haemoglobin = "13.5", total_white_cell_count = "6.2"),
                    submit = TRUE, profile = "sandbox")

# Patients, samples and results in bulk (deterministic for a seed)
generated <- senaite_generate_test_data(n = 10, seed = 1, profile = "sandbox")
```

Mind the exceptions in this section:
[`senaite_create_patient()`](https://prcleary.github.io/sen8r/reference/senaite_create_patient.md)
is find-or-create by MRN (an existing patient is returned unchanged,
never updated), but
[`senaite_create_sample()`](https://prcleary.github.io/sen8r/reference/senaite_create_sample.md)
and
[`senaite_generate_test_data()`](https://prcleary.github.io/sen8r/reference/senaite_generate_test_data.md)
create a **new sample on every call** — re-running them duplicates
samples by design.
[`senaite_do_transition()`](https://prcleary.github.io/sen8r/reference/senaite_do_transition.md)
performs the transition once (a repeat errors if it is no longer
available), and
[`senaite_set_results()`](https://prcleary.github.io/sen8r/reference/senaite_set_results.md)
overwrites the named results.

Applying an AST panel to a sample is still a browser step.

## Documentation

The package website is <https://prcleary.github.io/sen8r/>. Eight guides
ship with the package (also available offline with
`vignette(package = "sen8r")`):

- **Setting up a new instance from scratch** - the spreadsheet approach,
  the creation order, the full type reference and every manual step.
- **Day-to-day administration** - creating and updating metadata, users,
  passwords, profiles, lookups and deactivation.
- **Workbook import** (implementers) - template, check, dry run, import,
  re-run, export, compare and legacy conversion.
- **Every type, with a realistic example** - one generated example per
  writable type, in creation order, with the field reference and the
  child tables.
- **Setting up microbiology and AST** - antibiotic classes/antibiotics,
  microorganism categories/organisms, a CLSI breakpoints table and an
  AST panel built with individual
  [`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
  calls (no spreadsheet needed), with the workbook equivalent.
- **Extracting data for analysis** - samples, results, patients,
  decoding, the AST long table and the isolate line list.
- **Pipelines** - the daily refresh, service accounts, headless keyrings
  and scheduling (Windows Task Scheduler, cron, systemd).
- **The SENAITE API: what we learned** - the write-coverage evidence and
  durable API quirks.

Deep, phase-by-phase developer notes are in
`vignettes/articles/senaite-api-notes.Rmd`, and `CONTRIBUTING.md`
explains the development loop, the live tests and the generated files.

## Getting help

Please report bugs and suggest features at
<https://github.com/prcleary/sen8r/issues>.
