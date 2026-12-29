# Set a user's password

Sets the password of an existing account with `PATCH @users/<username>`.
Passwords cannot be read back from the API, so the returned value is the
password that was sent (generated when `password` is `NULL`) and the
only confirmation is that the request succeeded. Use
[`senaite_create_lab_user()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_user.md)
to create an account.

## Usage

``` r
senaite_set_password(
  username,
  password = NULL,
  profile = senaite_default_profile(),
  dry_run = TRUE
)
```

## Arguments

- username:

  Login name of an existing account.

- password:

  The new password, or `NULL` to generate a strong one.

- profile:

  Connection profile.

- dry_run:

  If `TRUE` (default), return the plan without changing anything.

## Value

A list with `username`, `password`, `changed` and `dry_run`. `password`
is the value that was (or would be) set.

## Details

Not idempotent when `password` is `NULL`: every live call generates and
sets a new password, invalidating the previous one. Passing the same
password twice sets the same password twice. A dry run changes nothing.

## See also

[`senaite_create_lab_user()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_user.md)

## Examples

``` r
if (FALSE) { # \dontrun{
r <- senaite_set_password("jdoe", profile = "lab", dry_run = FALSE)
r$password  # shown once
} # }
```
