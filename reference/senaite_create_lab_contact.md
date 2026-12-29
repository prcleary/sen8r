# Create a SENAITE laboratory contact

Creates one LabContact and reads it back by UID to verify every supplied
contact field. Optional fields set to NULL are omitted from the POST.
Names are not unique; calling this function again can create a
duplicate.

## Usage

``` r
senaite_create_lab_contact(
  firstname,
  surname,
  profile = "default",
  parent_path = "/senaite/bika_setup/bika_labcontacts",
  salutation = NULL,
  job_title = NULL,
  email_address = NULL,
  business_phone = NULL,
  business_fax = NULL,
  home_phone = NULL,
  mobile_phone = NULL,
  middle_initial = NULL,
  middle_name = NULL,
  physical_address = NULL,
  postal_address = NULL
)
```

## Arguments

- firstname:

  Contact's first name.

- surname:

  Contact's surname.

- profile:

  SENAITE connection profile.

- parent_path:

  Site path to the laboratory contacts folder.

- salutation:

  Optional greeting title, as entered in the web UI.

- job_title:

  Optional job title.

- email_address:

  Optional email address.

- business_phone, business_fax, home_phone, mobile_phone:

  Optional telephone or fax numbers. Supply as character strings.

- middle_initial:

  Optional middle initial, as entered in the web UI.

- middle_name:

  Optional middle name, as entered in the web UI.

- physical_address, postal_address:

  Optional named lists of address components. Allowed names are
  `address`, `city`, `district`, `state`, `zip`, and `country`. Supply
  values as non-empty strings; omit unused components. Use a string for
  `zip` to preserve leading zeros.

## Value

The original create response. The new contact's UID is in
`result$items[[1L]]$uid`.

## Details

This is a convenience wrapper for one object. The registry-driven
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
covers the same type and supports `dry_run` and `if_exists`; use it for
a workbook or a repeatable script. Either route reads the saved object
back and compares it with what was sent.

Unlike
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md),
this is **not idempotent**: every call posts a new contact. Names are
not unique and no existing contact is matched or updated, so re-running
duplicates the contact. In a repeatable script use
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
with the contact's `email_address` as the natural key.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_create_lab_contact("Ada", "Lovelace", email_address = "ada@example.org",
  profile = "lab")
} # }
```
