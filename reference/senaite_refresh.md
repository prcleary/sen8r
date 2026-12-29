# Run the daily full refresh

Extracts the selected tables and writes one Parquet file per table (CSV
when nanoparquet is not installed), each with an `extracted_at`
timestamp. Files are written under a temporary name and renamed. Counts
and timings are logged, and returned as a data.table.

## Usage

``` r
senaite_refresh(
  dir,
  profile = senaite_default_profile(),
  tables = c("samples", "results", "patients"),
  format = NULL,
  since = NULL,
  page_size = 1000,
  verbose = getOption("sen8r.verbose", interactive())
)
```

## Arguments

- dir:

  Output directory (created if needed).

- profile:

  Connection profile.

- tables:

  Tables to write: any of `"samples"`, `"results"`, `"patients"`.

- format:

  `"parquet"` (default when nanoparquet is installed), `"csv"`, or
  `NULL` to choose automatically.

- since:

  Optional lower bound passed to the extract functions.

- page_size:

  Page size for paging requests. The default (1000) keeps a full refresh
  to a few thousand requests at the largest expected volume.

- verbose:

  If `TRUE`, log each table's count and timing.

## Value

A data.table with `table`, `rows`, `seconds`, `path` and `format`.

## Details

Safe to re-run and overwrite: each run replaces that table's file
atomically (a failed extract leaves the previous file in place) and
never writes to the instance.

## Examples

``` r
if (FALSE) { # \dontrun{
# Everything, choosing Parquet or CSV from what is installed.
senaite_refresh(dir = "senaite-data", profile = "lab")
# A CSV-only subset for a quick look.
senaite_refresh(dir = "senaite-data", profile = "lab",
                tables = c("samples", "results"), format = "csv")
} # }
```
