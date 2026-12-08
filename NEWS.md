# sen8r 0.1.0.9000 (development version)

## New features

* `senaite_deactivate()` and `senaite_activate()` perform the workflow
  transitions on a setup object matched by its natural key. Deactivation is the
  supported alternative to deletion (the API cannot delete content).
* `senaite_set_password()` sets a password on an existing account, generating a
  strong one by default. Passwords cannot be read back; the returned value is
  what was sent.
* `senaite_compare_workbooks()` checks an import workbook against an export:
  every non-blank input cell must match (case-insensitively, numerically, and
  `;` lists as sets). It returns a data frame of differences, with both values.
* `senaite_convert_legacy_export()` maps an older Bika/SENAITE setup export
  (CSV files or an .xlsx workbook) to the workbook format, matching sheets and
  columns against the registry. Unmapped columns are reported.
* `senaite_example_workbook()` returns the shipped example laboratory as a
  workbook list; `senaite_write_example_workbook()` writes it to a file.
  `senaite_write_workbook()` writes any workbook list to an .xlsx file.
* The `Settings` sheet accepts any key as `<target>:<key>` (`bika_setup`,
  `setup` or `registry`) in addition to the curated names. An untyped value is
  converted using the current value's type.
* `senaite_check_workbook()` reports missing required columns and a child sheet
  without its parent key instead of failing.

## Changes

* `AnalysisSpec` is keyed by its **title**, so one sample type can have more
  than one spec. `SpecRanges` is keyed by that title too. The JSON create sets
  the title; the AT form ignores it.
* Analysis services gain the Phase-11-proven fields: short title, default
  result, precision, sort key, price, bulk price, VAT, commercial and protocol
  ids, detection limits, exponential precision, required verifications, the
  accreditation/attachment/hidden/scientific-name flags, manual/instrument
  entry, uncertainty and detection-limit flags, and remarks. `default_result`,
  the booleans and the detection limits are set by a JSON follow-up: the AT
  form create drops the first two and errors after creating the object when a
  detection limit is in the create body. Price, bulk price and VAT are written
  as numbers, so `20` and `20.00` are the same value.
* Documentation: the setup guide now renders the full type-registry reference
  from `senaite_types()`/`senaite_fields()` at build time; the workbook guide
  covers comparison, the example workbook, qualified settings and the legacy
  converter; the extraction guide gains a worked AMR example. A new guide,
  *Every type, with a realistic example*, generates one `senaite_create()` call
  per workbook sheet and writable type, in creation order, from the example
  workbook, with the registry field table and the child-table sheets.

## Bug fixes

* `senaite_read_workbook()` reads a blank cell as `""` and drops rows with no
  values. Previously a blank cell was `NA`, so every blank Settings value
  failed the import, an untouched template failed `senaite_check_workbook()`,
  and a blank LabUsers group or contact failed.
* An analysis service's `result_type` must be one of SENAITE's keys
  (`numeric`, `string`, `text`, `select`, `multiselect`, ...). Case is
  normalised on import, and `senaite_check_workbook()` reports other values.
* `senaite_search()` examples used a catalog id instead of a type; corrected to
  `"analysisrequest"`.
* A create that returns no UID (some SENAITE types report a spurious error yet
  still make the object) now adopts the object found by its natural key and
  applies the skipped follow-ups, instead of failing and leaving an orphan.
* An integer field that SENAITE stores as `NULL` when the value is `0`
  (`Precision` is the common case) is verified as `0`, matching what the API can
  represent.
* The example workbook no longer edits the AST add-on's identification service;
  the add-on creates it, and editing add-on services stays a documented manual
  step.

# sen8r 0.1.0

sen8r is in early development and is tested with SENAITE 2.6. Every exported
function starts with `senaite_`. See `PLAN.md` for the development plan.

## Connection profiles

* `senaite_set_profile()` saves named connection profiles (URL, username, and a
  password kept in Windows Credential Manager or an encrypted Linux file
  keyring — never in R history). A profile can be marked `test_instance = TRUE`.
* `senaite_list_profiles()`, `senaite_remove_profile()` and
  `senaite_check_connection()` manage and verify profiles.
* The default profile resolves from option `sen8r.profile`, then `SEN8R_PROFILE`,
  then `"default"`. A Linux scheduled job can unlock the keyring from
  `SEN8R_KEYRING_PASSPHRASE_FILE`.
* A plain HTTP URL needs `allow_http = TRUE`. Redirects are refused.

## Reading data

* `senaite_get(type, query, complete, children, page_size, flatten)` pages
  through a collection with a stable sort and de-duplication by UID. A vector
  query value becomes repeated keys (OR).
* 67 `senaite_get_<plural>()` getters (e.g. `senaite_get_samples()`,
  `senaite_get_antibiotics()`) are generated from the type registry by
  `data-raw/generate-getters.R`.
* `senaite_get_record()` fetches one record by UID; `senaite_version()` returns
  the instance version; `senaite_catalogs()` and `senaite_catalog_indexes()`
  list catalogs and their indexes.
* `senaite_search()` checks that every filter index exists before querying, so
  a missing index cannot silently return everything.
* `senaite_flatten()` returns a `data.table` (one row per record, dotted columns
  for nested objects, arrays kept as list-columns) and parses ISO 8601 dates to
  POSIXct in UTC.
* `senaite_lookup()` downloads an endpoint once and translates between fields.
* `senaite_decode_results()` translates coded results to labels (vectorised).
* `senaite_addons()` / `senaite_has_addon()` detect installed add-ons; a getter
  for a type whose add-on is absent raises `sen8r_addon_missing`.

## Creating setup data

* `senaite_create_department()` and `senaite_create_lab_contact()` create one
  object each and read it back to verify it was saved as sent.
* `senaite_create()` / `senaite_update()` create or update any registry type by
  natural key, resolve readable references to UIDs, verify every field by
  read-back, and plan with `dry_run`. Repeated runs report `unchanged`.
* `senaite_write_template()`, `senaite_read_workbook()`,
  `senaite_check_workbook()`, `senaite_import_workbook()` and
  `senaite_export_setup()` provide the workbook round trip: ordered, resumable
  and idempotent imports, offline validation, add-on gating and child-table
  sheets (ResultOptions, SpecRanges, TemplateServices, TemplatePartitions,
  Breakpoints).
* `senaite_download_reports()` downloads report files using the profile; it only
  accepts URLs under the profile's base URL and does not overwrite silently.

## Bug fixes

* Creating a lab contact or department now clears the per-session reference
  cache, and `resolve_ref()` retries once against a fresh collection (and
  accepts an existing UID). A lab user's contact could otherwise not be found
  straight after the contact was created.

## Renames (clean break, no deprecation shims)

* `senaite_setup()` → `senaite_set_profile()`
* `get_senaite_data()` → `senaite_get()`; `get_senaite_record()` →
  `senaite_get_record()`; `get_version()` → `senaite_version()`
* `get_<endpoint>()` → `senaite_get_<plural>()`
* `get_catalogs()` → `senaite_catalogs()`; `senaite_get_catalog_indexes()` →
  `senaite_catalog_indexes()`; `get_search()` → `senaite_search()`
* `flatten_senaite_output()` → `senaite_flatten()`;
  `lookup_senaite_resultoptions()` → `senaite_decode_results()`
* `download_senaite_report()` → `senaite_download_reports()`
* `create_department()` → `senaite_create_department()`; `create_labcontact()`
  → `senaite_create_lab_contact()`
* `construct_senaite_url()` and `senaite_create_body()` are now internal.

## Removed

* `get_senaite_fields()` and `view_senaite_output()` (use `senaite_get()` with
  `senaite_flatten()`).
* The `httr` dependency: the request layer, URL parsing and report downloads use
  `httr2`. Requests retry GET only (never a POST), refuse redirects, recognise
  an HTML login page, and raise classed errors carrying SENAITE's message.

## Testing

* testthat (3rd edition) suite covering every export, run offline with a fake
  keyring and mocked requests; the request layer is tested with
  `httr2::local_mocked_responses()`. Optional live tests run when
  `SEN8R_TEST_PROFILE` names a profile.
* GitHub Actions runs `R CMD check` on Windows and Linux and reports coverage.

## Development

* Phase 1 write-path spikes are complete (`dev/spikes/`); findings are in the
  developer article `vignettes/articles/senaite-api-notes.Rmd` and drive the
  write engine's per-field strategy.
* Phase 2 (Foundation) is complete: httr2 request layer, profiles, site/add-on
  discovery, agnostic readers, the type registry and generated getters,
  transform, and reports. The write engine and workbook import are Phase 3.
* `dev/populate-example-lab.R` idempotently populates a plausible, GLASS/CLSI-ready
  example metadata set (WHONET antibiotic codes, GLASS priority organisms, CLSI
  M100 breakpoints with disk content, AST panels linked to breakpoints tables,
  and core setup). It is example data, not package logic.
* Phase 4 (core metadata) is complete: registry entries and workbook sheets for
  clients/contacts, containers, sample types/points, suppliers, methods,
  instruments, analysis categories/services/specs/profiles, sample templates,
  the simple lists and the senaite.diagnosis types, with child-table support
  (ResultOptions, SpecRanges, TemplatePartitions, TemplateServices). Calculation
  is UI-only (a SENAITE `setFormula` API bug). Findings are in the developer
  article.
* Phase 5 (microbiology and AMR metadata) is complete: antibiotic classes and
  antibiotics (WHONET abbreviations, extrapolated links), microorganism
  categories and microorganisms, breakpoints tables with a Breakpoints child
  sheet, AST panels, add-on gating, and the Settings sheet (site settings via
  restapi `PATCH` on `bika_setup`/`setup`/`@registry`). Verified live through
  the workbook: first import creates, re-run reports every row unchanged.* Phase 6 (end-to-end build) is complete for the package: the example
  laboratory workbook (`inst/extdata/example-setup.xlsx`, generated by
  `dev/example-lab.R`) imports, re-runs as all `unchanged`, and matches an
  export. `dev/e2e-build.R` runs the acceptance path and
  `dev/e2e-walkthrough.md` describes a full run on a fresh instance. Engine
  fixes from the build: AT references and address records are re-sent by form
  after a write; DX boolean fields that ignore a restapi `FALSE` use a jsonapi
  follow-up; the planned-row fallback is cleared between runs; the Containers
  sheet gained its preservation reference. Remaining manual steps (analysis
  profile analyses, an analysis service's department, calculations, some
  address/supervisor fields) are listed in the walkthrough.
* Phase 7 (test data) is complete: `senaite_create_patient()`,
  `senaite_create_sample()`, `senaite_do_transition()`,
  `senaite_set_results()` and `senaite_generate_test_data()` create patients,
  samples, workflow transitions and results on disposable instances. All of
  them refuse a profile that is not marked `test_instance = TRUE`. Findings are
  in the developer article: samples are created through the jsonapi create
  adapter; workflow transitions through plone.restapi `@workflow`; a
  multi-valued result is set with a form `Result:list`; and an AST panel still
  has to be applied in the browser.
* Phase 8 (extraction and the daily refresh) is complete:
  `senaite_extract_samples()`, `senaite_extract_results()` and
  `senaite_extract_patients()` return analysis-ready data.tables with stable
  snake_case columns that join on UID, decoded results, and the sample/patient
  fields; `senaite_refresh()` writes one file per table with an `extracted_at`
  timestamp, atomically (Parquet through nanoparquet, CSV otherwise), and logs
  counts and timings. `since` windows use the `modified` index for samples and
  the result-capture date for analyses. The scheduling article covers Windows
  Task Scheduler, cron and systemd.
* Phase 9 (AMR outputs) is complete: `senaite_extract_ast()` returns one row
  per sample, organism and antibiotic (S/I/R decoded from the choice index,
  MIC, zone, disk content, breakpoints table, reportable and extrapolated
  flags), and `senaite_extract_isolates()` pivots it into a WHONET/BacLink line
  list with optional WHONET code mapping, a configurable admission date field,
  a GLASS hospital/community origin and optional MRN pseudonymisation.
* Phase 10 (documentation and release) is complete for the package: README
  walkthrough finalised, `_pkgdown.yml` reference grouped by family, a pkgdown
  GitHub Actions workflow, version 0.1.0, and the legacy creators
  `create_senaite_object()`/`post_senaite_data()` made internal. Merging `dev`
  into `main` and tagging the release are the remaining user steps.
* `senaite_export_setup(complete = TRUE)` exports an instance for migration:
  every sheet with all available fields, the current Settings values, the lab
  user accounts (the import generates new passwords and returns them on the
  report's `passwords` attribute) and a `_meta` sheet with provenance.
* The admission date field for the isolate line list is `DateOfHospitalisation`
  (Q6, spelling to be confirmed); `senaite_extract_isolates()` matches it
  case-insensitively.

## Documentation

* New `senaite_types()` and `senaite_fields()` expose the type registry as
  data.tables (writable types in creation order; every field of a type,
  including child-table fields and choices), so help pages and vignettes can
  generate field tables from the code.
* Six package vignettes: setting up a new instance from scratch, day-to-day
  administration, workbook import, extracting data for analysis, pipelines and
  scheduling, and the SENAITE API findings. Their code is not run during
  `R CMD check` (`eval = FALSE`).
* Examples added to ~30 exported help pages that had none; `senaite_create()` /
  `senaite_update()` gain a details section and examples.
* Phase 11 write-coverage evidence: a from-scratch import is largely
  automatable; the narrow remaining gaps (add-on AST service edits, calculation
  formulas, laboratory supervisor, some DX reference fields) are documented in
  the API-notes vignette.
