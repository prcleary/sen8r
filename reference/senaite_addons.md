# List the SENAITE add-ons installed on an instance

Detects the supported add-ons (senaite.patient, senaite.ast,
senaite.abx, senaite.microorganism, senaite.diagnosis) by probing a
representative type endpoint for each. The result is cached per instance
for the session.

## Usage

``` r
senaite_addons(profile = senaite_default_profile(), refresh = FALSE)
```

## Arguments

- profile:

  Connection profile.

- refresh:

  If `TRUE`, re-detect instead of using the cached result.

## Value

A character vector of installed add-on ids.

## Details

Detection probes one representative type per add-on, so it also works
for a low-privilege pipeline account that cannot read `@addons`. The
result is cached per instance URL for the session; pass `refresh = TRUE`
after an add-on is installed. Getter calls check the relevant add-on
automatically.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_addons(profile = "lab")
} # }
```
