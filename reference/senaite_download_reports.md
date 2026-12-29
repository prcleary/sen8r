# Download SENAITE report files

Downloads one or more report files (for example PDFs) using the
connection profile. Only URLs under the profile's base URL are accepted,
so credentials are never sent to an unrelated host. Redirects are
refused.

## Usage

``` r
senaite_download_reports(
  records_or_urls,
  dir,
  overwrite = FALSE,
  profile = senaite_default_profile()
)
```

## Arguments

- records_or_urls:

  A character vector of report download URLs, or a list of report
  records each holding a download URL in `url`.

- dir:

  Directory to save the files into. Created if missing.

- overwrite:

  If `FALSE` (default), skip a file that already exists.

- profile:

  Connection profile.

## Value

Invisibly, a character vector of the files written.

## Details

Existing files are skipped unless `overwrite = TRUE`, so re-running is
safe and only downloads what is missing.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_download_reports(report_urls, dir = "reports")
} # }
```
