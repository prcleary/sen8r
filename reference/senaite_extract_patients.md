# Extract patients

Returns one row per patient from full records (the patient table is
small): MRN, names, sex, gender, birthdate, contact details and review
state. Grid fields (address, identifiers, race) become JSON text.

## Usage

``` r
senaite_extract_patients(profile = senaite_default_profile(), page_size = 100)
```

## Arguments

- profile:

  Connection profile.

- page_size:

  Page size for paging requests.

## Value

A data.table with `patient_uid` first.

## Examples

``` r
if (FALSE) { # \dontrun{
library(data.table)
patients <- senaite_extract_patients(profile = "lab")
patients[, .(mrn, full_name, sex, birthdate, review_state)]
patients[sex == "f", .N]
} # }
```
