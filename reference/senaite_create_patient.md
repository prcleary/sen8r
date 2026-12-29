# Create a patient (test instances only)

Creates a patient in the `patients` folder, or returns the existing
patient with the same medical record number. Refuses a profile that is
not marked `test_instance = TRUE`.

## Usage

``` r
senaite_create_patient(
  mrn,
  firstname = "Test",
  surname = "Patient",
  sex = "f",
  gender = "f",
  birthdate = NULL,
  marital_status = "UNK",
  email = NULL,
  phone = NULL,
  profile = senaite_default_profile()
)
```

## Arguments

- mrn:

  Medical record number (the natural key).

- firstname, surname:

  Patient names.

- sex, gender:

  One of `"m"`, `"f"` or `""` (not specified).

- birthdate:

  Date of birth (`"YYYY-MM-DD"`), or `NULL`.

- marital_status:

  One of `"S"`, `"M"`, `"D"`, `"W"` or `"UNK"`.

- email, phone:

  Contact details.

- profile:

  Connection profile.

## Value

A list with `uid`, `id`, `mrn` and `action` (`"create"` or
`"unchanged"`).

## Details

This is find-or-create by MRN and is safe to re-run: an existing patient
is returned with `action = "unchanged"` and its stored fields are
**not** updated, even if the arguments differ.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_create_patient("MRN-001", firstname = "Ada", surname = "Lovelace",
  profile = "sandbox")
} # }
```
