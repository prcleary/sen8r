# Extracting data for analysis

sen8r returns analysis-ready `data.table`s with stable snake_case
columns that join on UID. Catalog metadata is read by default (fast);
full records only where needed.

## Samples, results, patients

``` r

library(sen8r)
samples  <- senaite_extract_samples(profile = "lab")
results  <- senaite_extract_results(profile = "lab")   # joined to sample + patient
patients <- senaite_extract_patients(profile = "lab")
```

- [`senaite_extract_samples()`](https://prcleary.github.io/sen8r/reference/senaite_extract_samples.md) -
  one row per sample: ids, client, sample type and point, patient,
  workflow dates, review state, plus any custom metadata column.
- [`senaite_extract_results()`](https://prcleary.github.io/sen8r/reference/senaite_extract_results.md) -
  one row per analysis, joined to its sample (by sample UID) and patient
  (by MRN). Coded results are decoded from each analysis’s result
  options into `result_text`.
- [`senaite_extract_patients()`](https://prcleary.github.io/sen8r/reference/senaite_extract_patients.md) -
  one row per patient: MRN, names, sex, gender, birthdate, contacts.
  Grid fields become JSON text.

Array values become JSON text so a table stays Parquet-friendly; API
dates become POSIXct in UTC.

## Incremental windows

``` r

recent <- senaite_extract_samples(since = Sys.time() - 7 * 86400, profile = "lab")
```

`since` uses the sample `modified` index for samples and the
result-capture date for analyses. It is optional: entering a result does
not change a sample’s `modified` timestamp, so the default pipeline is a
daily full refresh.

## Decoding results

``` r

senaite_decode_results('["1"]', list(list(ResultValue = 1, ResultText = "Positive")))
```

[`senaite_extract_results()`](https://prcleary.github.io/sen8r/reference/senaite_extract_results.md)
already decodes; use
[`senaite_decode_results()`](https://prcleary.github.io/sen8r/reference/senaite_decode_results.md)
for ad-hoc decoding. Plain text and bare numbers are left as-is.

## AST and the isolate line list

``` r

ast <- senaite_extract_ast(profile = "lab")
isolates <- senaite_extract_isolates(
  profile = "lab",
  admission_field = "DateOfHospitalisation",  # the senaite.starter field
  origin = TRUE                               # GLASS hospital/community
)
```

- [`senaite_extract_ast()`](https://prcleary.github.io/sen8r/reference/senaite_extract_ast.md) -
  one row per sample, organism and antibiotic: S/I/R (decoded from the
  stored choice index), MIC, zone diameter, disk content, breakpoints
  table, reportable and extrapolated flags.
- [`senaite_extract_isolates()`](https://prcleary.github.io/sen8r/reference/senaite_extract_isolates.md) -
  one row per sample and organism in a WHONET/BacLink layout: patient,
  admission, location, specimen, organism, and one S/I/R column per
  antibiotic (`AMP_ND10`, `AMK_NM`, …), plus MIC/zone columns. A
  `mapping` data.frame can rename codes to WHONET ones; `pseudonymise`
  with a `hash_key` replaces the patient id with a keyed hash.

The admission field name is matched case-insensitively, so the exact
spelling of `DateOfHospitalisation` does not matter yet.

## Worked example: resistance in one organism

``` r

library(data.table)
ecoli <- ast[organism == "Escherichia coli" & !is.na(category)]
ecoli[, .N, by = .(antibiotic, category)][order(antibiotic, -N)]

# Add the sample's client and receipt date (the tables join on sample_uid).
ecoli[samples[, .(sample_uid, client_title, date_received)],
      on = "sample_uid", nomatch = NULL]
```

`category` is the decoded S/I/R value; `mic` and `zone` keep the raw
measurements. Filter on `reportable` to reproduce what the laboratory
actually reported.

See
[`vignette("pipelines", package = "sen8r")`](https://prcleary.github.io/sen8r/articles/pipelines.md)
for writing these to files on a schedule.
