# Developer scripts (`dev/`)

Everything in this folder is **development tooling, not package code**. It is
excluded from the built package (`.Rbuildignore: ^dev$`), is not needed to use
sen8r, and must never be called from `R/`. It stays in the repository because
the package's write paths were proven against a live SENAITE instance and
those proofs need to remain reproducible. User-facing documentation should
link here only as "in a source checkout"; installed-package users do not have
these files.

## Maintained tools

| Script | Purpose | Writes to an instance? |
|---|---|---|
| `e2e-build.R` + `e2e-walkthrough.md` | Acceptance run: import the example workbook into a fresh instance, re-run (must be all `unchanged`), export and compare. Run before releases. | Yes — point it only at a disposable instance; roll back to a snapshot between runs. |
| `ci-live-profile.R` | Stores the CI test profile/secrets in a file keyring for the manual *Live SENAITE tests* workflow. | No (local keyring only). |
| `regenerate-example-workbook.R` | Thin wrapper that rewrites `inst/extdata/example-setup.xlsx` from `senaite_example_workbook()` in `R/example.R`. Run after editing the example data. | No (writes the shipped `.xlsx`). |
| `capture-test-fixtures.R` | Refreshes the JSON fixtures in `tests/testthat/fixtures/` from a test instance. Read-only; review fixtures for real personal data before committing. Uses `httr` (dev-only, not a package import). | No. |
| `audit-field-coverage.R` | Compares every writable type's Web UI edit form with `senaite_fields()` and writes `dev/spikes/results/field-coverage.csv`. Read-only; the Phase 19 coverage audit. | No. |

## Evidence and probes (historical, kept for reproducibility)

| Script | Purpose |
|---|---|
| `spikes/01-*.R` … `06-*.R` (+ `spike-helpers.R`, `README.md`) | Phase 1 spikes that established the write route for every field kind. They use raw `httr` calls against a disposable instance and create `zz-…` objects. Read them to understand *why* the registry uses form/restapi/JSON per field; do not extend them. |
| `spikes/results/` | Raw outputs of the spikes. **Git-ignored** (`dev/spikes/results/` in `.gitignore`): present on the author's machine, absent from a clone. The durable conclusions are in `vignettes/articles/senaite-api-notes.Rmd`. |
| `populate-example-lab.R` | The pre-workbook script that built the example laboratory with raw spike helpers. Superseded by `senaite_example_workbook()` + `senaite_import_workbook()`; kept because the API-notes article discusses its findings (ASTPanel `:list`, float handling). Prefer the workbook/`dev/e2e-build.R` for anything new. |
| `probe-write-coverage.R` | Phase 11 probe that re-tried every "manual" item. Its headline verdict is already folded into the registry and `vignette("senaite-api")`; re-run only to re-verify a claim, on a disposable instance (it creates `zz-probe-*` objects). |

## `data-raw/` is different

`data-raw/` holds the generators for files that *ship* with the package
(`generate-getters.R` → `R/getters.R`; `build-template.R` →
`inst/extdata/sen8r-setup-template.xlsx`; `build-example-lab.R` →
`inst/extdata/example-lab/*.csv` + `inst/extdata/loinc-mapping.csv`, from a
legacy SENAITE API dump passed as the script's one argument), following the
usual R convention. Run the first two when the registry changes; run
`build-example-lab.R` only when the example laboratory's source or curation
changes, then `dev/regenerate-example-workbook.R`. `dev/` holds everything else.

## Local artefacts that are not source

- `senaite-data/` — output of `senaite_refresh()` on the author's machine.
  Git-ignored; never commit it.
- `dev/spikes/results/` — see above.

## Verdict

`dev/` earns its place: without it the acceptance run, the fixture capture and
the write-path evidence could not be reproduced. But new user-facing features
belong in `R/` (with `vignettes/` documentation), not here. If a script here
stops being the way something is verified, mark it historical in this file
(as with `populate-example-lab.R`) rather than silently deleting the evidence
the API-notes article cites.
