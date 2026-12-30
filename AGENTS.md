# AGENTS.md

Guidance for AI coding agents working on this R package, which wraps a
REST API. Replace the `<PLACEHOLDERS>` (package name, API name, prefix) when
reusing this file. The principles were distilled from developing `sen8r`
(an R client for the SENAITE LIMS JSON API).

## 1. Project goal

A clean, pipe-friendly, well-documented R interface to `<API>`. Users should
focus on analysis, not HTTP. Prioritise: correctness and safety of writes,
tidy tabular output, offline-testable code, and a small dependency footprint.

## 2. Principles

1. **Verify against the real API, not assumptions.** Probe a live instance
   (keep probes in `dev/`) and capture JSON fixtures
   (`dev/capture-test-fixtures.R`) before coding to a response shape. API
   behaviour is often surprising: endpoints may return a record rather than a
   collection, filters on non-indexed fields may be silently ignored, enum
   keys may differ from display labels. Record such findings in a plan/notes
   file and as comments only where non-obvious.
2. **Registry-driven design.** Describe each API resource type once in a
   registry (`R/registry.R`: endpoint, fields, create/read options, types).
   Generate repetitive code (getters) from it with a script in `data-raw/`.
   Never hand-edit generated files; edit the registry or generator, then
   regenerate and commit both.
3. **Layered functions.** Low-level request helpers (URL construction, auth,
   retries for reads) -> flatten/decode helpers -> typed getters -> high-level
   workflows. Keep each layer separately testable.
4. **Writes are dangerous; be conservative.**
   - Create/update functions POST **once and never retry**.
   - After a write, read the object back (by its ID/UID) and verify fields.
   - On any failure, stop with an informative error that says not to repost,
     so users do not create duplicates.
   - Offer dry-run/validation before destructive or bulk operations.
5. **Check the server capabilities before relying on them** (version, catalog
   indexes, permissions). Pin the tested API version in DESCRIPTION
   (`Config/<pkg>/<api>-version`) and expose a version check.
6. **Credentials never touch code or disk in plain text.** Use `keyring` for
   secrets and named connection profiles (`<prefix>_set_profile()`); never log
   or print passwords/tokens, and never commit them.
7. **Return tidy tables.** Flatten nested JSON into `data.table`s with
   predictable column names; decode types (dates, numerics, results) in one
   place.

## 3. Conventions

- **Data handling: `data.table` for all returned tables and internal work.**
  Do not add tidyverse dependencies (dplyr, tidyr, tibble, purrr, readxl).
  Use `openxlsx2` for Excel, `httr2` for HTTP, `jsonlite` for JSON, `cli` for
  messages.
- **Naming:** every exported function starts with `<prefix>_` followed by
  verb_object (`<prefix>_get_samples`, `<prefix>_create_widget`). Internal
  helpers are unexported and undocumented-by-Rd (`@noRd`/`@keywords internal`).
  If the package is unreleased, renames need no deprecation shims.
- **Style:** base pipe `|>` (R >= 4.1), snake_case, explicit `::` for
  non-imported packages, `cli::cli_abort()` / `cli_warn()` / `cli_inform()`
  for conditions. Comment only code that needs clarification.
- **Docs:** roxygen2 with markdown. After changing roxygen comments run
  `devtools::document()`; commit regenerated `man/` and `NAMESPACE`.
  Update README (`README.Rmd` -> `README.md`), vignettes and `_pkgdown.yml`
  when the public API changes.
- **NEWS.md:** top heading must contain a version, e.g.
  `# <pkg> 0.0.0.9000 (development version)`, otherwise `R CMD check` notes
  "No news entries found". Add an entry for every user-visible change.
- **Dependencies:** minimal. Add to `Imports` only if genuinely needed;
  optional features go in `Suggests` with `requireNamespace()` guards.

## 4. Repository layout

```
R/            package code (registry.R, request.R, getters.R [generated], ...)
data-raw/     generators (e.g. generate-getters.R) - run from package root
dev/          live probes, fixture capture, e2e walkthroughs (not shipped)
inst/         shipped extras (templates, example data)
tests/testthat/
  fixtures/   captured API JSON
  helper-*.R  fakes for HTTP, keyring, live-test gating
vignettes/    long-form docs
PLAN.md       living design notes, API quirks, phased roadmap
```

Add `dev/`, `data-raw/`, `PLAN.md`, etc. to `.Rbuildignore`.

## 5. Testing

- **Offline by default.** Unit tests must never touch the network or the
  system keyring. Use helper fakes (`local_fake_<api>()` to mock the request
  functions, `local_fake_keyring()`), and fixtures captured from the real
  API.
- **Live tests are opt-in.** Gate with a `skip_if_no_live_<api>()` helper that
  reads env vars (e.g. `<PKG>_TEST_PROFILE`); they must skip cleanly in CI and
  on CRAN. Live tests that write must clean up after themselves.
- Add focused tests for new behaviour: a few cases that fail without the
  change, including edge cases (empty results, pagination, error responses,
  write-verification failure). Don't test constants, re-exports or
  framework behaviour. Prefer extending existing test files.
- Use snapshots (`tests/testthat/_snaps`) for stable error/message text.

## 6. Commands

Run the smallest check that covers your change, then widen.

```r
devtools::load_all()
devtools::test(filter = "name")   # targeted tests
devtools::test()                  # full offline suite
devtools::document()              # after roxygen changes
devtools::check()                 # before finishing larger changes
```

```
Rscript data-raw/generate-getters.R   # regenerate generated code (from package root)
```

Windows note: use `Rscript`/`R -e` with PowerShell-compatible quoting.

## 7. Workflow for adding a resource type or endpoint

1. Probe the live API; save a fixture of the response.
2. Add/extend the registry entry.
3. Regenerate generated code; never hand-edit it.
4. Implement read path (flatten/decode) then write path (single POST +
   read-back verify).
5. Add offline tests using the fixture; add a gated live test if useful.
6. Document (roxygen, README/vignette, `_pkgdown.yml`), update `NEWS.md`.
7. Run targeted tests, then the full suite and `devtools::check()`.

## 8. Known-pitfall checklist (adapt to your API)

- Responses that look like collections but are single records (and vice
  versa) - inspect the actual shape.
- Filters on fields missing from the server-side index are silently ignored;
  verify a filter actually narrows results.
- Enum/option keys may be lowercase identifiers distinct from display labels.
- Bulk/setup spreadsheets: blank cells read as `NA` and can pass naive
  `nzchar()` checks; write only rows that have values, and build workbooks
  programmatically rather than from blank templates.
- Pagination limits: always page through results; never assume one page.
- Keep PLAN.md updated with discovered quirks so they are not rediscovered.

## 9. Agent behaviour

- Make surgical changes; don't fix unrelated issues, but fix bugs tightly
  coupled to your change.
- Prefer existing tooling; don't add new tools or dependencies without need.
- Never commit secrets, real credentials, or data from a real instance
  (scrub fixtures of personal/identifying data).
- Don't claim something works until you've run the relevant tests.
- Ask the user when a design decision (naming, scope, write semantics) is
  genuinely ambiguous.
