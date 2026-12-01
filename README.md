
<!-- README.md is generated from README.Rmd. Please edit that file -->

# sen8r

<!-- badges: start -->

[![R-CMD-check](https://github.com/prcleary/sen8r/actions/workflows/R-CMD-check.yaml/badge.svg?branch=dev)](https://github.com/prcleary/sen8r/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

sen8r connects R to the JSON API of [SENAITE
LIMS](https://www.senaite.com). Use it to:

- **read data** from any API endpoint, for example in a surveillance
  pipeline;
- **set up a new instance**, by creating laboratory departments and
  contacts from a spreadsheet;
- **look up** records, field values and catalog indexes.

sen8r is in early development and is tested with SENAITE 2.6. Function
names will change before the first release: see [NEWS.md](NEWS.md).

## Installation

Install the development version from GitHub:

``` r
# install.packages("remotes")
remotes::install_github("prcleary/sen8r", ref = "dev")
```

## Connect to an instance

Save a connection profile once on each computer. You are asked for the
password, which is kept in Windows Credential Manager on Windows, or in
an encrypted file keyring on Linux. It never appears in your R history.

``` r
library(sen8r)

senaite_setup(
  profile = "lab",
  base_url = "https://lims.example.org/senaite",
  username = "jsmith"
)
```

Run `senaite_setup()` again with the same profile name to change the
details. For an instance on a local network without HTTPS, add
`allow_http = TRUE`.

## Read data

Every function that talks to SENAITE takes a `profile` argument.

``` r
# All clients, as a list of records
clients <- get_senaite_data("client", profile = "lab")

# The same, using the function for that endpoint
clients <- get_client(profile = "lab")

# Verified samples with all their fields, as a data.table
samples <- get_senaite_data(
  "analysisrequest",
  params = list(review_state = "verified", complete = "yes"),
  profile = "lab"
)
samples_table <- flatten_senaite_output(samples)

# One record, by its UID
record <- get_senaite_record("0123456789abcdef0123456789abcdef", profile = "lab")
```

`senaite_lookup()` downloads an endpoint once and translates between
fields, for example from title to UID:

``` r
department <- senaite_lookup("department", profile = "lab")
department(c("Microbiology", "Haematology"), from = "title", to = "uid")
```

## Create setup data

Create functions read each new object back, and stop with an error if it
was not saved as sent. They never retry a request: if one fails, check
SENAITE before running it again, or you may create a duplicate.

``` r
manager <- create_labcontact(
  "Alex", "Example",
  job_title = "Laboratory manager",
  profile = "lab"
)
manager_uid <- manager$items[[1]]$uid

create_department("Microbiology", "MICRO", manager_uid, profile = "lab")
```

To create lab contacts from a spreadsheet, check every row with a dry
run first. Name the columns after the arguments of
`create_labcontact()`, such as `firstname`, `surname` and
`email_address`, with address parts as `physical_city`, `postal_zip` and
so on. Read the cells as text, so that phone numbers and postcodes keep
their leading zeros.

``` r
contacts <- readxl::read_excel("contacts.xlsx", col_types = "text")

plan <- create_from_rows(contacts, create_labcontact, labcontact_row_args,
                         profile = "lab")
plan$report   # every row should be "ready"

result <- create_from_rows(contacts, create_labcontact, labcontact_row_args,
                           profile = "lab", dry_run = FALSE)
result$report # one row per contact, with its UID
```

## Getting help

Please report bugs and suggest features at
<https://github.com/prcleary/sen8r/issues>.
