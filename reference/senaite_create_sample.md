# Create a sample (test instances only)

Creates an analysis request for a client with the given analyses, and
optionally links or creates a patient. Refuses a profile that is not
marked `test_instance = TRUE`.

## Usage

``` r
senaite_create_sample(
  client,
  sample_type,
  services,
  contact = NULL,
  date_sampled = format(Sys.Date(), "%Y-%m-%d"),
  priority = 3L,
  patient = NULL,
  profile = senaite_default_profile()
)
```

## Arguments

- client:

  Client title, client ID or UID.

- sample_type:

  Sample type title, prefix or UID.

- services:

  Analysis service keywords, titles or UIDs (a character vector).

- contact:

  Client contact email or UID, or `NULL` for the client's first contact.

- date_sampled:

  Sampling date (`"YYYY-MM-DD"`).

- priority:

  Integer priority, `1` (highest) to `5`.

- patient:

  Optional patient: a medical record number, or a list with `mrn`,
  `fullname`, `birthdate`, `sex` and `gender` (the patient is linked by
  MRN and created from the details if it does not exist).

- profile:

  Connection profile.

## Value

The created sample record (a list with `uid`, `getId`, `url` and
`review_state`).

## Details

**Not idempotent**: every call creates a new sample. Re-running with the
same arguments creates another sample (the linked patient is reused by
MRN). Store the returned UID/`getId` if you need to refer to this
sample.

## Examples

``` r
if (FALSE) { # \dontrun{
# A complete disposable workflow: patient, sample, results, verify.
senaite_create_patient("MRN-001", firstname = "Ada", surname = "Lovelace",
                       profile = "sandbox")
s <- senaite_create_sample(
  client = "EXH", sample_type = "Whole blood",
  services = c("haemoglobin", "total_white_cell_count"),
  patient = "MRN-001", priority = 1L, profile = "sandbox"
)
senaite_do_transition(s, "receive", profile = "sandbox")
senaite_set_results(s, list(haemoglobin = "13.5", total_white_cell_count = "6.2"),
                    submit = TRUE, profile = "sandbox")
} # }
```
