# Extract an isolate line list

Returns one row per sample and organism, in a layout for WHONET's
BacLink import: patient (laboratory, id, sex, birthdate, age), admission
and location, specimen (number, date, type), organism, and one S/I/R
column per antibiotic (plus MIC and zone diameter columns when
recorded). Built from
[`senaite_extract_ast()`](https://prcleary.github.io/sen8r/reference/senaite_extract_ast.md).

## Usage

``` r
senaite_extract_isolates(
  profile = senaite_default_profile(),
  admission_field = NULL,
  mapping = NULL,
  pseudonymise = FALSE,
  hash_key = NULL,
  origin = FALSE,
  page_size = 100
)
```

## Arguments

- profile:

  Connection profile.

- admission_field:

  Optional name of a sample field holding the admission date (the
  planned senaite.starter field is `DateOfHospitalisation`). The name is
  matched case-insensitively. When given, its value is exported as
  `admission_date`.

- mapping:

  Optional data.frame with `abbreviation` and `code` columns (e.g.
  WHONET codes) to name the antibiotic columns; a `disk_content` column
  overrides the recorded disk content in the column name.

- pseudonymise:

  If `TRUE`, replace the patient id with a keyed hash.

- hash_key:

  Secret key for the hash (required when `pseudonymise`).

- origin:

  If `TRUE`, add a GLASS-style `origin` column (hospital, community or
  unknown) from the admission date.

- page_size:

  Page size for paging requests.

## Value

A data.table in isolate order.

## Details

The isolate table is built from
[`senaite_extract_ast()`](https://prcleary.github.io/sen8r/reference/senaite_extract_ast.md):
one row per sample and organism, with the patient, specimen and organism
fields and one S/I/R column per antibiotic. Column names come from the
antibiotic abbreviation, or from `mapping` when supplied; a MIC and zone
column follow when recorded. `origin` classifies the admission date
against the specimen date as hospital, community or unknown.
`pseudonymise` replaces the patient id with a keyed hash, so the same
key links records without exposing the MRN.

## Examples

``` r
if (FALSE) { # \dontrun{
library(data.table)
isolates <- senaite_extract_isolates(
  profile = "lab",
  admission_field = "DateOfHospitalisation",  # senaite.starter field
  origin = TRUE                               # GLASS hospital/community
)
isolates[, .(sample_id, organism, origin)]
# The per-antibiotic S/I/R columns.
names(isolates)[grepl("_ND|_NM", names(isolates))]
# A keyed pseudonym instead of the patient id, for sharing.
senaite_extract_isolates(profile = "lab", pseudonymise = TRUE,
                         hash_key = Sys.getenv("SEN8R_HASH_KEY"))
} # }
```
