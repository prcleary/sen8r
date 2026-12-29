# Create a lab user account and link it to a contact

Creates the account with `POST @users`, adds it to the given SENAITE
groups with `PATCH @groups`, and (optionally) links a lab or client
contact by setting its `Username`. A strong initial password is
generated and returned once in the result; it is never logged.

## Usage

``` r
senaite_create_lab_user(
  username,
  fullname,
  email,
  groups = "LabClerks",
  contact = NULL,
  reset_password = FALSE,
  profile = senaite_default_profile(),
  dry_run = TRUE
)
```

## Arguments

- username:

  Login name for the new account.

- fullname:

  Display name.

- email:

  Email address.

- groups:

  Character vector of SENAITE group ids (e.g. `"LabClerks"`).

- contact:

  Optional lab-contact or client-contact email (or UID) to link; the
  contact's `Username` is set to `username`.

- reset_password:

  If the account already exists, set its password to a newly generated
  one. By default an existing password is left alone and the returned
  `password` is `NA` (it cannot be read back).

- profile:

  Connection profile.

- dry_run:

  If `TRUE` (default), return the plan without creating.

## Value

A list with `username`, `password`, `groups`, `contact_uid` and
`created` (`TRUE` for a new account, `FALSE` for an existing one).

## Details

This is an account **upsert** and is safe to re-run: if the account
already exists it is reused (`created = FALSE`), its groups and contact
link are re-applied, and its password is left alone (the returned
`password` is `NA`, since passwords cannot be read back) unless
`reset_password = TRUE`. Groups are added; membership of other groups is
never removed.

## Examples

``` r
if (FALSE) { # \dontrun{
u <- senaite_create_lab_user("jdoe", "Jane Doe", "jdoe@example.org",
  groups = "Analysts", contact = "jdoe@example.org", profile = "lab", dry_run = FALSE)
u$password  # shown once
} # }
```
