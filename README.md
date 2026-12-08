---
output: github_document
---

<!-- README.md is generated from README.Rmd. Please edit that file -->



# sen8r

<!-- badges: start -->
[![R-CMD-check](https://github.com/prcleary/sen8r/actions/workflows/R-CMD-check.yaml/badge.svg?branch=dev)](https://github.com/prcleary/sen8r/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

sen8r connects R to the JSON API of [SENAITE LIMS](https://www.senaite.com). Use it to:

- **read data** from any API endpoint, for example in a surveillance pipeline;
- **set up a new instance** from a workbook of laboratory metadata;
- **look up** records, field values and catalog indexes.

The package is **agnostic to the metadata** it reads or writes: a type registry
and (from Phase 3) an Excel workbook drive everything, so the same code sets up
any laboratory. sen8r is in early development and is tested with SENAITE 2.6;
see [NEWS.md](NEWS.md) and the [development plan](PLAN.md).

## Installation

Install the development version from GitHub:


``` r
# install.packages("remotes")
remotes::install_github("prcleary/sen8r", ref = "dev")
```

## Five-minute start

Save a connection profile once on each computer. You are asked for the
password, which is kept in Windows Credential Manager on Windows, or in an
encrypted file keyring on Linux. It never appears in your R history.


``` r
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

`senaite_search()` checks that every filter index exists before querying, so a
misspelled index cannot silently return everything. `senaite_lookup()` downloads
an endpoint once and translates between fields, for example title to UID:


``` r
department <- senaite_lookup("department", profile = "lab")
department(c("Microbiology", "Haematology"), from = "title", to = "uid")
```

## Extracting data and the daily refresh

`senaite_extract_samples()`, `senaite_extract_results()` and
`senaite_extract_patients()` return typed data.tables with stable snake_case
columns that join on UID. `senaite_refresh()` runs the daily full refresh and
writes one file per table, each with an `extracted_at` timestamp:

```{r}
senaite_refresh(dir = "senaite-data", profile = "lab")
```

Files are Parquet when the nanoparquet package is installed (CSV otherwise) and
are written under a temporary name, then renamed, so a failed run never leaves
a half-written file. See the scheduling article for running it from Windows Task
Scheduler, cron or a systemd timer.

## AMR outputs

`senaite_extract_ast()` returns one row per sample, organism and antibiotic
(S/I/R, MIC, zone diameter, disk content, breakpoints table, reportable and
extrapolated flags). `senaite_extract_isolates()` pivots it into a WHONET/BacLink
line list:

```{r}
ast <- senaite_extract_ast(profile = "lab")

isolates <- senaite_extract_isolates(
  profile = "lab",
  admission_field = "DateOfHospitalisation",  # the senaite.starter field
  mapping = whonet_codes,              # optional abbreviation -> WHONET code
  origin = TRUE                       # GLASS hospital/community
)
```

## Creating setup data

Create functions read each new object back and stop with an error if it was not
saved as sent. They never retry a request: if one fails, check SENAITE before
running it again, or you may create a duplicate.


``` r
manager <- senaite_create_lab_contact(
  "Alex", "Example",
  job_title = "Laboratory manager",
  profile = "lab"
)
manager_uid <- manager$items[[1]]$uid

senaite_create_department("Microbiology", "MICRO", manager_uid, profile = "lab")
```

To set up a whole instance from a spreadsheet, use the workbook engine: check
every row offline with `senaite_check_workbook()`, then plan with
`senaite_import_workbook(dry_run = TRUE)` before importing. Read the workbook
cells as text so phone numbers and postcodes keep leading zeros.

## Setting up a blank instance from scratch

This is the end-to-end path sen8r is building toward. Steps marked **manual**
cannot be done through the API. The workbook import (steps 3–5) is implemented;
the remaining end-to-end work is the Phase 6 build.

1. **Install SENAITE and the add-ons — manual.** Set up the instance (buildout /
   installer) and install the add-ons you need: `senaite.patient`, `senaite.ast`,
   `senaite.abx`, `senaite.microorganism`, `senaite.diagnosis`. Create the Zope
   admin account. sen8r detects which add-ons are present with
   `senaite_addons(profile)`; rows for an absent add-on are reported as
   `blocked` and the rest of the import continues.
2. **Connect.** `senaite_set_profile()` then `senaite_check_connection()`.
3. **Fill the workbook.** `senaite_write_template()` produces an Excel template
   with a `Settings` sheet, one sheet per metadata type in creation order, and
   the child-table sheets (`ResultOptions`, `SpecRanges`, `TemplateServices`,
   `TemplatePartitions`, `Breakpoints`). Fill in the sheets your lab needs;
   reference columns take a readable value (e.g. a manager's email, an
   antibiotic abbreviation) and are resolved to UIDs on import.
4. **Check and dry-run.** `senaite_check_workbook()` validates offline;
   `senaite_import_workbook(dry_run = TRUE)` shows what would be created or
   changed.
5. **Import.** `senaite_import_workbook(dry_run = FALSE)` applies the `Settings`
   sheet first, then creates/updates objects in dependency order, verifying each
   by reading it back. Child-table rows are attached to their parent by natural
   key. Re-running is idempotent: unchanged rows report `unchanged`. Lab users
   are created with `senaite_create_lab_user()` and initial passwords shown once.
6. **Manual steps.** A few things are not writable through the API: Laboratory
   and Client address records and the Laboratory Supervisor; Calculations
   (a SENAITE `setFormula` bug); an analysis profile's analyses; an analysis
   service's Department; populated SampleTemplate partition references;
   report templates; dynamic analysis specs (file upload). Set these in the web
   interface. Applying an AST panel to a sample uses a browser view (automated
   in Phase 7).
7. **Verify.** `senaite_export_setup()` writes the instance's setup back to the
   workbook format so you can compare or back it up. Use
   `senaite_export_setup(path, complete = TRUE)` to export all available
   metadata for moving to a new instance: every field, the current Settings
   values and the lab user accounts (the import generates new passwords).

The metadata creation order (laboratory → contacts → users → departments →
clients → sample types → services → AMR types → profiles/templates) is handled
for you by the import; see the plan for the full order.

### Testing a fresh instance end to end

The complete acceptance run - snapshot, profile, offline check, dry run,
import, idempotency re-run, export comparison - is scripted in
`dev/e2e-build.R` and described step by step in
[`dev/e2e-walkthrough.md`](dev/e2e-walkthrough.md). The example laboratory
workbook is `inst/extdata/example-setup.xlsx`.

## Test data on a disposable instance

Test-data functions write to an instance, so they refuse any profile not
marked as disposable (`test_instance = TRUE`):

```{r}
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

- **Setting up a new instance from scratch** - the blank-instance walkthrough,
  with every manual step marked.
- **Day-to-day administration** - creating/updating metadata, users, passwords,
  profiles and lookups.
- **Workbook import** (implementers) - template, check, dry run, import, re-run,
  export and compare.
- **Every type, with a realistic example** - one generated example per writable
  type, in creation order, with the field reference and the child tables.
- **Extracting data for analysis** - samples, results, patients, decoding, the
  AST long table and the isolate line list.
- **Pipelines** - the daily refresh, service accounts, headless keyrings and
  scheduling (Windows Task Scheduler, cron, systemd).
- **The SENAITE API: what we learned** - the write-coverage evidence and durable
  API quirks.

Deep, phase-by-phase developer notes are in
`vignettes/articles/senaite-api-notes.Rmd`.

## Getting help

Please report bugs and suggest features at <https://github.com/prcleary/sen8r/issues>.
