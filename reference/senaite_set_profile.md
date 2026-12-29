# Configure credentials for a named SENAITE instance

Stores connection settings and a password for a SENAITE instance.
Windows uses Windows Credential Store. Linux uses an encrypted file
keyring, which may prompt for its own passphrase when created or
unlocked. The keyring passphrase is separate from the SENAITE account
password.

## Usage

``` r
senaite_set_profile(
  profile = "default",
  base_url = NULL,
  username = NULL,
  allow_http = FALSE,
  test_instance = FALSE
)
```

## Arguments

- profile:

  Local profile name, such as `"default"`, `"lab-lan"`, or
  `"production"`. Run setup again with the same name to update it.

- base_url:

  Full SENAITE instance URL, including its port and instance path if
  applicable. If `NULL`, prompts interactively.

- username:

  SENAITE account name. If `NULL`, prompts interactively.

- allow_http:

  Whether to accept an unencrypted HTTP URL for this profile. Defaults
  to `FALSE`. Only enable this deliberately.

- test_instance:

  Whether this profile points at a disposable test instance. Test-data
  functions refuse any profile not marked as a test instance. Defaults
  to `FALSE`.

## Value

Invisibly returns `NULL`.

## Details

Profiles using the same instance URL and username share a password
entry. Updating that password updates it for both profiles. Setup stores
credentials; it does not test a login to SENAITE.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_set_profile(
  profile = "sandbox",
  base_url = "https://lims.example.org/senaite",
  test_instance = TRUE
)
} # }
```
