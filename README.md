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

To create lab contacts from a spreadsheet, check every row with a dry run first.
Name the columns after the arguments of `senaite_create_lab_contact()`, such as
`firstname`, `surname` and `email_address`. Read the cells as text so phone
numbers and postcodes keep their leading zeros.


``` r
contacts <- readxl::read_excel("contacts.xlsx", col_types = "text")

plan <- create_from_rows(contacts, senaite_create_lab_contact, labcontact_row_args,
                         profile = "lab")
plan$report   # every row should be "ready"

result <- create_from_rows(contacts, senaite_create_lab_contact, labcontact_row_args,
                           profile = "lab", dry_run = FALSE)
result$report # one row per contact, with its UID
```

## Setting up a blank instance from scratch

This is the end-to-end path sen8r is building toward. Steps marked **manual**
cannot be done through the API. The workbook-driven import (steps 3–5) arrives
in Phase 3; today you can connect, read, and create individual objects as above.

1. **Install SENAITE and the add-ons — manual.** Set up the instance (buildout /
   installer) and install the add-ons you need: `senaite.patient`, `senaite.ast`,
   `senaite.abx`, `senaite.microorganism`, `senaite.diagnosis`. Create the Zope
   admin account. sen8r detects which add-ons are present with
   `senaite_addons(profile)`.
2. **Connect.** `senaite_set_profile()` then `senaite_check_connection()`.
3. **Fill the workbook.** `senaite_write_template()` produces an Excel template
   with one sheet per metadata type, in creation order. Fill it in (the bundled
   example workbook describes a fictional laboratory). *(Phase 3.)*
4. **Check and dry-run.** `senaite_check_workbook()` validates offline;
   `senaite_import_workbook(dry_run = TRUE)` shows what would be created or
   changed. *(Phase 3.)*
5. **Import.** `senaite_import_workbook(dry_run = FALSE)` creates/updates objects
   in dependency order, verifying each by reading it back. Re-running resumes
   where it stopped. Lab users are created with `senaite_create_lab_user()` and
   initial passwords shown once. *(Phase 3.)*
6. **Manual settings.** Some site settings, dynamic analysis specs (file
   upload) and report templates are not writable through the API; set these in
   the web interface. Applying an AST panel to a sample uses a browser view
   (automated in Phase 7).
7. **Verify.** `senaite_export_setup()` writes the instance's setup back to the
   workbook format so you can compare or back it up. *(Phase 3.)*

The metadata creation order (laboratory → contacts → users → departments →
clients → sample types → services → AMR types → profiles/templates) is handled
for you by the import; see the plan for the full order.

## Getting help

Please report bugs and suggest features at <https://github.com/prcleary/sen8r/issues>.
