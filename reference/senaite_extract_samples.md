# Extract samples

Returns one row per sample (AnalysisRequest) from catalog metadata: ids,
client, sample type, patient, dates, review state, plus any custom
metadata column the instance has. Columns are renamed to stable
snake_case names; array values become JSON text.

## Usage

``` r
senaite_extract_samples(
  profile = senaite_default_profile(),
  since = NULL,
  complete = FALSE,
  page_size = 100
)
```

## Arguments

- profile:

  Connection profile.

- since:

  Optional lower bound; only samples modified at or after this time are
  returned (uses the sample `modified` index).

- complete:

  If `TRUE`, read full records instead of catalog metadata (slower;
  includes fields that are not indexed).

- page_size:

  Page size for paging requests.

## Value

A data.table with `sample_uid` first.

## Examples

``` r
if (FALSE) { # \dontrun{
library(data.table)
samples <- senaite_extract_samples(profile = "lab")
samples[, .(sample_id, client_title, sample_type_title, date_received)]
# Only verified samples received this year.
samples[review_state == "verified" &
          date_received >= as.Date("2026-01-01")]
# Custom metadata fields become columns automatically.
names(samples)
} # }
```
