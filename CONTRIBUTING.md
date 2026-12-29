# Contributing to sen8r

Thanks for helping. This guide covers the development loop, the live
tests and the generated files. The package is in early development;
`main` is the stable branch and `dev` is where work lands.

## Set up

``` r

# install.packages(c("devtools", "roxygen2", "testthat", "pkgload"))
devtools::load_all()
```

The package uses R 4.1 or later. `R CMD check` is the contract: it must
finish with `Status: OK` on a machine with all suggested packages
installed.

## The offline test suite

``` r

devtools::test()
```

The tests do not need a SENAITE instance. HTTP is replaced with fixtures
and with the request helpers in `tests/testthat/helper-http.R`. Run one
file while working:

``` r

testthat::test_file("tests/testthat/test-write.R")
```

Add a test for every bug fix and every new write path. A test that only
checks the R code is not enough for a new field: record the create, the
read-back and the idempotent re-run in the pull request.

## Live tests

A few tests and all verification of new write paths need a disposable
SENAITE 2.6 instance. Save a profile marked as a test instance, then opt
in:

``` r

senaite_set_profile(
  profile = "sandbox",
  base_url = "https://lims.example.org/senaite",
  username = "admin",
  test_instance = TRUE
)

Sys.setenv(SEN8R_TEST_PROFILE = "sandbox")
devtools::test()
```

Test-data functions refuse a profile that is not marked
`test_instance = TRUE`. Do not point a live test at an instance that
holds real data: the write tests create and update objects, and the API
cannot delete content. Roll back to a snapshot when a run leaves probe
objects behind.

Useful environment variables:

- `SEN8R_TEST_PROFILE` – profile for the live read tests.
- `SEN8R_KEYRING_PASSPHRASE_FILE` – headless keyring passphrase file.
- `KEYRING_PASSPHRASE` – unlock the file keyring in the current process.

The **Live SENAITE tests** workflow is manual (`workflow_dispatch`) and
runs the same suite on GitHub. It needs these repository secrets:
`SEN8R_TEST_URL`, `SEN8R_TEST_USERNAME`, `SEN8R_TEST_PASSWORD` and
`SEN8R_KEYRING_PASSPHRASE`. The instance must be disposable
(`test_instance = TRUE` is set for you) and use HTTPS;
`dev/ci-live-profile.R` stores the profile in the CI file keyring.

## Acceptance run on a fresh instance

`dev/e2e-build.R` imports the example workbook, checks that a second
import changes nothing, exports the setup and compares it with the
input:

``` sh
KEYRING_PASSPHRASE=... Rscript dev/e2e-build.R --profile sandbox
```

Use `--workbook` to test another file, `--write-workbook` to write the
example first, and `--sheets`/`--skip` to narrow a run. The script is
resumable and writes its export and run log under
[`tempdir()`](https://rdrr.io/r/base/tempfile.html) unless you pass
`--export` and `--run-log`. `dev/e2e-walkthrough.md` has the
step-by-step acceptance checklist.

`dev/probe-write-coverage.R` is the live write-coverage probe. It
creates `zz-probe-*` objects and a probe user, so run it only on a
disposable instance. `dev/capture-test-fixtures.R` refreshes the JSON
fixtures.

`dev/` is development tooling only (excluded from the built package):
the acceptance runner above, the CI profile helper, historical Phase 1
spikes and probes, and raw spike outputs (git-ignored).
[`dev/README.md`](https://prcleary.github.io/sen8r/dev/README.md)
inventories every script, says which are maintained and which are
historical evidence, and explains the difference from `data-raw/` (the
generators for files that ship). Do not add user-facing features there;
the spikes use `httr` directly, which is a dev-only dependency and
deliberately not in `DESCRIPTION` imports.

## Generated files

Do not edit generated files by hand:

| File | Generator |
|----|----|
| `R/getters.R` | `Rscript data-raw/generate-getters.R` |
| `inst/extdata/sen8r-setup-template.xlsx` | `Rscript data-raw/build-template.R` |
| `inst/extdata/example-lab/*.csv`, `inst/extdata/loinc-mapping.csv` | `Rscript data-raw/build-example-lab.R <legacy-export.xlsx>` |
| `inst/extdata/example-setup.xlsx` | `Rscript dev/regenerate-example-workbook.R` |
| `man/*.Rd`, `NAMESPACE` | `devtools::document()` |
| `README.md` | knit `README.Rmd` |
| `vignettes/type-examples.Rmd` | its code runs at knit time from the example workbook and the registry; edit those |

The registry in `R/registry.R` drives the getters, the template, the
workbook sheets and the type guide. Change the registry first, then
regenerate.

## Documentation

Every exported function needs a description, every argument documented,
a `@returns`, and an example. Live examples use `\dontrun{}` or
`@examplesIf` because the package cannot assume a configured profile.
Prefer realistic laboratory data (sample types, antibiotics,
departments) over `foo`/`bar`.

Document write semantics for every writing function: state whether a
re-run creates a duplicate, updates in place (upsert by natural key), or
errors, and say what a blank/omitted field means. Direct-call examples
use R values (`TRUE`/`FALSE`, numbers unquoted); quoted
`"FALSE"`/`"8.50"` belong in workbook-cell examples, where cells are
text. All writing functions must read their write back and verify it
(see R/write.R `verify_field()`).

The guides are vignettes:

- `setup-from-scratch` – the spreadsheet setup and the manual checklist;
- `day-to-day` – the common administration tasks;
- `workbook-import` – template, check, dry run, import, export, compare;
- `type-examples` – one example per writable type, generated from the
  registry;
- `microbiology-ast` – antibiotics, organisms, a CLSI breakpoints table
  and an AST panel built with individual
  [`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
  calls (the non-spreadsheet path);
- `extracting-data` – samples, results, patients, AST and isolates;
- `pipelines` – the refresh, service accounts and scheduling;
- `senaite-api` – the API behaviour the package relies on.

Vignettes use `eval = FALSE` for calls that need an instance, so they
build without a server. Build them with `devtools::build_vignettes()`;
the pkgdown site is built by the workflow on `main`.

## Code style

- The workbook import and export must reuse the same pieces as the
  individual functions: import rows go through
  `write_entity()`/`senaite_apply_setting()`/
  [`senaite_create_lab_user()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_user.md),
  and export values go through the shared `cell_text()` converter. Do
  not grow a second implementation of a field kind in `R/workbook.R`;
  extend the registry or the shared helper instead, so a field behaves
  identically whichever route the user takes.

- One R file per topic; small shared helpers live in `R/utils.R`.

- Functions and arguments use `snake_case`; exported functions start
  with `senaite_`.

- Return data.tables with stable snake_case columns from extractors.
  Setup objects and write reports keep the API’s field names.

- Errors are classed (`sen8r_error` and its subclasses) and say what to
  do next.

- Never retry a create. Read every write back and compare it with the
  input.

## Pull requests and releases

1.  Branch from `dev`, keep the change focused, and update tests, NEWS
    and the relevant vignette.
2.  Run `devtools::test()` and `R CMD check` (with vignettes where
    possible).
3.  Add a bullet to the development section of `NEWS.md`.
4.  Merge into `main` only when the check is clean; tag releases as
    `v0.1.0` style. The pkgdown workflow publishes the site from `main`.
