# Extract results

Returns one row per analysis, joined to its sample and patient fields by
UID (sample) and MRN (patient). Coded results are decoded with the
analysis's result options. Columns are renamed to stable snake_case
names.

## Usage

``` r
senaite_extract_results(
  profile = senaite_default_profile(),
  since = NULL,
  join = TRUE,
  page_size = 100
)
```

## Arguments

- profile:

  Connection profile.

- since:

  Optional lower bound; only analyses with a result capture date at or
  after this time are returned (an optional, less tested mode: the
  analysis catalog has no `modified` index).

- join:

  If `TRUE` (default), add the sample's type, point and patient fields,
  and the patient's sex, gender and birthdate.

- page_size:

  Page size for paging requests.

## Value

A data.table with `analysis_uid` and `sample_uid` first.

## Examples

``` r
if (FALSE) { # \dontrun{
library(data.table)
results <- senaite_extract_results(profile = "lab")
# Decoded positive results by service and sample type.
results[result_text == "Positive", .N, by = .(keyword, sample_type_title)]
# Analyses only, without the sample and patient join.
senaite_extract_results(profile = "lab", join = FALSE)
} # }
```
