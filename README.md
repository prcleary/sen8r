<!-- README.md is generated from README.Rmd. Please edit that file -->


# sen8r

<!-- badges: start -->
[![R-CMD-check](https://github.com/prcleary/sen8r/actions/workflows/R-CMD-check.yaml/badge.svg?branch=dev)](https://github.com/prcleary/sen8r/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

sen8r connects R to the JSON API of [SENAITE LIMS](https://www.senaite.com).
Use it to read samples, results and patients; to set up a new instance from a
workbook of laboratory metadata; or to look up records and catalog indexes in
a pipeline.

The package is **agnostic to the metadata** it reads or writes: a type registry
and an Excel workbook drive everything, so the same code sets up any
laboratory. sen8r is in early development and is tested with SENAITE 2.6; see
[NEWS.md](NEWS.md) and the [development plan](PLAN.md).

## Installation

Install the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("prcleary/sen8r", ref = "dev")
```

## Five-minute start

Save a connection profile once on each computer. You are asked for the
password, which is kept in Windows Credential Manager on Windows, or in an
encrypted file keyring on Linux. It never appears in your R history.

```r
library(sen8r)

senaite_set_profile(
  profile = "lab",
  base_url = "https://lims.example.org/senaite",
  username = "jsmith"
)

senaite_check_connection(profile = "lab")   # version, account, URL
```

Run `senaite_set_profile()` again with the same name to change the details. For
an instance on a local network without HTTPS, add `allow_http = TRUE`. Mark a
disposable instance with `test_instance = TRUE`.

Then read what you need:

```r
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

`senaite_search()` checks that every filter index exists before querying, so a
misspelled index cannot silently return everything. `senaite_lookup()` downloads
an endpoint once and translates between fields, for example title to UID:

```r
department <- senaite_lookup("department", profile = "lab")
department(c("Microbiology", "Haematology"), from = "title", to = "uid")
```

## Extracting data and the daily refresh

`senaite_extract_samples()`, `senaite_extract_results()` and
`senaite_extract_patients()` return typed data.tables with stable snake_case
columns that join on UID. `senaite_refresh()` runs the daily full refresh and
writes one file per table, each with an `extracted_at` timestamp:

```r
senaite_refresh(dir = "senaite-data", profile = "lab")
```

Files are Parquet when the nanoparquet package is installed (CSV otherwise) and
are written under a temporary name, then renamed, so a failed run never leaves
a half-written file. The Pipelines guide covers running it from Windows Task
Scheduler, cron or a systemd timer.

## AMR outputs

`senaite_extract_ast()` returns one row per sample, organism and antibiotic
(S/I/R, MIC, zone diameter, disk content, breakpoints table, reportable and
extrapolated flags). `senaite_extract_isolates()` pivots it into a WHONET/BacLink
line list:

```r
ast <- senaite_extract_ast(profile = "lab")

isolates <- senaite_extract_isolates(
  profile = "lab",
  admission_field = "DateOfHospitalisation",  # the senaite.starter field
  mapping = whonet_codes,              # optional abbreviation -> WHONET code
  origin = TRUE                       # GLASS hospital/community
)
```

## Creating and updating setup data

`senaite_create()` and `senaite_update()` work on any writable type. Values use
the workbook column names, references take a readable value (a title, a
keyword, an email address), and `dry_run = TRUE` is the default: you see the
payload before anything is sent.

```r
senaite_create("analysisservice", list(
  title       = "C-reactive protein",
  keyword     = "crp",                 # natural key; not updatable later
  category    = "Chemistry",           # resolved by title
  department  = "Chemistry",           # resolved by title
  result_type = "numeric",
  unit        = "mg/L",
  price       = "8.50",
  precision   = 1L,
  default_result = "<0.5"
), profile = "lab", dry_run = FALSE)
```

Run the same call again: every value is compared, the object reports
`unchanged`, and only real differences are written. Create functions read each
new object back and stop with an error if it was not saved as sent. They never
retry a request: if one fails, check SENAITE before running it again, or you
may create a duplicate.

Deactivate instead of deleting when an object is no longer needed
(`senaite_deactivate()` and `senaite_activate()`); the API cannot delete content.

## Setting up a new instance

The recommended path is a spreadsheet:

```r
senaite_write_template("lab-setup.xlsx")       # one sheet per type, in order
# fill it in, then:
issues <- senaite_check_workbook("lab-setup.xlsx")   # offline; fix every row
plan   <- senaite_import_workbook("lab-setup.xlsx", dry_run = TRUE)
senaite_import_workbook("lab-setup.xlsx", dry_run = FALSE, profile = "lab")
```

The import applies the `Settings` sheet first, then creates or updates objects
in dependency order, attaching child rows by their parent's natural key. It is
idempotent: a second run reports `unchanged`. Lab users are created with
`senaite_create_lab_user()` and their initial passwords are shown once.

A few low-volume steps are not writable through the API: the laboratory
supervisor, sample-point sample types, calculations, report templates and
dynamic analysis specs, and editing the AST add-on's own services. The
[setup guide](https://prcleary.github.io/sen8r/articles/setup-from-scratch.html)
lists each one with the exact web-interface steps, and the
[workbook guide](https://prcleary.github.io/sen8r/articles/workbook-import.html)
covers the dry run, the run log, export and comparison.

`senaite_export_setup()` writes an instance's setup back to the workbook format
for a backup or a migration. Use `complete = TRUE` to include every available
field, the current settings and the lab user accounts.

## Test data on a disposable instance

Test-data functions write to an instance, so they refuse any profile not
marked as disposable (`test_instance = TRUE`):

```r
senaite_create_patient("MRN-001", firstname = "Ada", surname = "Lovelace",
                       profile = "sandbox")

sample <- senaite_create_sample(
  client = "EXH", sample_type = "Blood",
  services = c("colony_count", "gram_stain"),
  patient = "MRN-001", profile = "sandbox"
)

senaite_do_transition(sample, "receive", profile = "sandbox")
senaite_set_results(sample$uid, list(colony_count = "42", gram_stain = "positive"),
                    submit = TRUE, profile = "sandbox")

# Patients, samples and results in bulk (deterministic for a seed)
generated <- senaite_generate_test_data(n = 10, seed = 1, profile = "sandbox")
```

Applying an AST panel to a sample is still a browser step.

## Documentation

The package website is <https://prcleary.github.io/sen8r/>. Seven guides ship
with the package (also available offline with
`vignette(package = "sen8r")`):

- **Setting up a new instance from scratch** - the spreadsheet approach, the
  creation order, the full type reference and every manual step.
- **Day-to-day administration** - creating and updating metadata, users,
  passwords, profiles, lookups and deactivation.
- **Workbook import** (implementers) - template, check, dry run, import, re-run,
  export, compare and legacy conversion.
- **Every type, with a realistic example** - one generated example per writable
  type, in creation order, with the field reference and the child tables.
- **Extracting data for analysis** - samples, results, patients, decoding, the
  AST long table and the isolate line list.
- **Pipelines** - the daily refresh, service accounts, headless keyrings and
  scheduling (Windows Task Scheduler, cron, systemd).
- **The SENAITE API: what we learned** - the write-coverage evidence and durable
  API quirks.

Deep, phase-by-phase developer notes are in
`vignettes/articles/senaite-api-notes.Rmd`, and `CONTRIBUTING.md` explains the
development loop, the live tests and the generated files.

## Getting help

Please report bugs and suggest features at
<https://github.com/prcleary/sen8r/issues>.
