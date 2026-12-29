# Generate test data (test instances only)

Creates `n` patients and samples with random analyses and results, and a
microbiology subset. Deterministic for a given seed (object values, not
object ids). Refuses a profile that is not marked
`test_instance = TRUE`.

## Usage

``` r
senaite_generate_test_data(
  n = 10L,
  seed = 1L,
  prefix = "SEN8R",
  profile = senaite_default_profile()
)
```

## Arguments

- n:

  Number of samples to create.

- seed:

  Random seed.

- prefix:

  Name prefix for patients and medical record numbers.

- profile:

  Connection profile.

## Value

A data.table summarising the created samples.

## Details

The generator uses the instance's own metadata: the first client, its
sample types, and its services. Every fifth sample is
microbiology-themed and uses `gram_stain`/`colony_count` when those
services exist, otherwise the instance's microbiology/culture services.
Values are deterministic for a seed, but UIDs and object ids are
assigned by SENAITE, so they differ between runs. It creates patients,
samples, a `receive` transition and results, and refuses a profile that
is not a test instance.

**Not idempotent**: every run creates new samples (patients are reused
by their deterministic MRN when the same `seed`/`prefix` is used). Bump
the prefix or roll the instance back between runs if you need isolation.

## Examples

``` r
if (FALSE) { # \dontrun{
# Deterministic: the same seed and instance metadata give the same values.
run <- senaite_generate_test_data(n = 50, seed = 42, profile = "sandbox")
run[, .(samples = .N, patients = uniqueN(patient_mrn))]
} # }
```
