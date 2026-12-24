# sen8r 0.1.0.9000 (development version)

## New features

* Phase 20 comprehensive export: `senaite_export_setup(complete = TRUE)` now
  exports every scalar site setting across `bika_setup`, `setup` and the Plone
  registry (curated friendly name where one exists, qualified `target:key`
  otherwise), not just the curated nine. A robust registry lister pages
  `GET @registry` and bisects around records whose value is not JSON-serializable
  (the volatile `plone.bundles/*.last_compilation` datetimes), so every other key
  is still returned. Per-instance/volatile keys (including the ID server's
  `IDServerValues` counters), object metadata and Plone system/generated
  namespaces are excluded; list/dict settings are skipped and recorded in `_meta`
  as web-UI steps; deactivated objects are not exported. **Verified live on a
  blank second instance: source export → import → re-run all `unchanged` →
  target export → compare reports 0 differences.**
* sen8r now records the SENAITE version it targets: `DESCRIPTION`
  (`Config/sen8r/senaite-version`, this release 2.6.0), exposed by
  `senaite_target_version()`. `senaite_check_connection()` reports the instance
  version, the target version and whether they match. Later sen8r releases will
  target later SENAITE versions.
* Every manual step is now messaged to the R user, not just documented (a
  cross-cutting rule): `manual_step_notes()` covers every documented manual field
  per type, and the individual write, workbook import, complete export and the
  lab-contact convenience creator all announce them. A complete export also lists
  the list/dict settings it could not carry and the deployment steps (report
  templates, dynamic specs, add-ons).
* Setting round-trip fixes: a numeric-looking text setting (a discount, VAT, a
  notation flag stored as a string) stays text instead of being coerced to a
  number and planning a spurious update; a text setting differing only in
  leading/trailing whitespace (the workbook trims cells) compares as `unchanged`.
* The workbook import respects a sheet's `drop` list, so a complete export's
  extra fields (e.g. LabContacts' `departments`, which LabContactDepartments sets
  after Departments exist) no longer resolve references out of order.
* The offline check accepts every registry field of a sheet, including ones the
  sheet normally drops, so a complete export (which carries them) passes cleanly.
* Phase 19 field coverage is complete and live-verified on SENAITE 2.6.0: the
  laboratory gains its accreditation block and bank/billing fields; sample
  templates gain their sample point/type, composite and sampling-required
  flags; analysis profiles gain commercial ID, profile price/VAT and sample
  types; worksheet templates gain restrict-to-method and preferred instrument;
  reference definitions gain their flags and reference-results grid; lab
  contacts gain a default department; sample types gain a default container
  type; symptoms gain gender and severity-levels; and containers, specs and
  AST panels gain descriptions. Every remaining Web-UI field is documented as
  a manual step with its evidence (API notes), including the sample-type
  sticker-template datagrid, which the API cannot save. `calculation` is no
  longer listed as writable (a calculation cannot be created through the API)
  but still resolves by title as a reference target. The field-coverage audit
  re-run leaves 37 manual fields of 321, all explained; the example workbook
  imports, re-runs all `unchanged`, and matches its export.
* The write engine gains a `decimal` field kind and a `read_via_restapi` flag.
  An analysis profile's price/VAT are zope `Decimal` fields: SENAITE rejects a
  JSON number but accepts a numeric string, and the jsonapi serializer cannot
  read them (or the profile's sample-type references) back, so sen8r sends them
  as text and reads them via restapi to diff, verify and export.
* The Settings sheet refuses a setting whose value is a list or dict (for
  example `bika_setup:Workdays` or `registry:plone.allowed_types`) with a
  message pointing to the web UI, instead of writing text that SENAITE stores
  as a one-element list. Nothing is changed.
* A successful live `senaite_create()`/`senaite_update()`/import announces the
  manual steps the API cannot do for the type it wrote (the Laboratory
  Supervisor, SamplePoint sample types, applying an AST panel to a sample), and
  a value name that no field reads is reported as ignored instead of being
  dropped silently. Creating or resetting a user password reminds you it is
  shown once.

* Analysis-profile services now link from the workbook as well as from
  `senaite_create()`: a refgrid field (e.g. `services`, `;`-separated service
  keywords) is a normal sheet column and exports back to readable values. This
  also fixed a bug where the refgrid UID list was named, so it serialized as a
  JSON object and SENAITE stored a single malformed row (the example profile
  had the field blank, which hid it).
* Client and laboratory address record fields are in the registry again
  (`physical_address`/`postal_address` and their parts). Client addresses
  save fully; the Laboratory address saves via restapi PATCH except the
  `country` part, which SENAITE rejects with HTTP 500.
* Documentation: the setup guide now classifies every settings surface
  (`bika_setup`, `setup`, the Plone registry and the control panels): any
  scalar key can be set as `<target>:<key>`, while list/dict values, files,
  add-ons, users/groups and ZODB operations cannot, with the observed failure
  modes (a list setting stored as a one-element list, choice validation).

* Analysis services gain the remaining Web-UI fields the API can write,
  verified live on SENAITE 2.6.0: `description`, `method`/`methods`
  (default/available methods — set at least `method`), `instrument`/
  `instruments`, the turn-around and holding-time limits
  (`max_time_allowed`/`max_holding_time` as day/hour/minute durations, with
  matching workbook columns), `duplicate_variation`, `self_verification`,
  limits of quantification, `detection_limit_selector`,
  `result_options_sorting`, and the `UnitChoices`, `Uncertainties`,
  `InterimFields` and `Conditions` child grids (workbook sheets keyed by
  service keyword). Still not supported: creating a calculation or linking
  one to a service (Web UI), and editing most fields of the add-on-created
  AST services (SENAITE 401) — both now stated in the service documentation.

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
  workbook, with the registry field table and the child-table sheets. The
  getter help page now maps every getter to its endpoint, and the main help
  pages explain the behaviour that is easy to get wrong (paging, complete
  records, keyring scope, import order and dry runs).
* Documentation review: a new guide, *Setting up microbiology and AST with
  individual commands*, works through a complete CLSI-style setup (antibiotic
  classes/antibiotics, microorganism categories/organisms, a breakpoints table
  with nested rows, and an AST panel) using `senaite_create()`, and makes
  explicit that the spreadsheet is a bulk front-end to the same engine, not a
  requirement. The per-type guide now nests child rows (e.g. `breakpoints`)
  inside the generated calls and renders booleans/numbers as R values.
  Write semantics are now stated in the README, the guides and the help pages:
  which commands upsert/`unchanged`, which error on a re-run
  (`senaite_create_department()`, the deactivate/activate transitions,
  `senaite_update()` on a missing key), and which always create new objects
  (`senaite_create_lab_contact()`, `senaite_create_sample()`,
  `senaite_generate_test_data()`). Examples use `FALSE`/numbers rather than
  `"FALSE"`/`"8.50"` outside workbook-cell contexts. `dev/README.md`
  inventories the developer scripts: maintained tools vs historical spike
  evidence vs shipped-file generators in `data-raw/`. The workbook import's
  idempotence is now defined precisely (Help page and workbook guide): under
  `if_exists = "update"` a repeat run reports metadata/setting rows
  `unchanged` and converges supplied fields, but it is not transactional,
  never deletes absent objects, and blank cells never clear values.

## Bug fixes

* AnalysisService `method` must be one of the supplied `methods`: SENAITE's
  default-method selector only lists available methods, so a default method
  outside that picklist was stored but displayed as "None". The engine now
  rejects the mismatch and the guides say to include the method in `methods`.

* `senaite_read_workbook()` reads a blank cell as `""` and drops rows with no
  values. Previously a blank cell was `NA`, so every blank Settings value
  failed the import, an untouched template failed `senaite_check_workbook()`,
  and a blank LabUsers group or contact failed.
* An analysis service's `result_type` must be one of SENAITE's keys
  (`numeric`, `string`, `text`, `select`, `multiselect`, ...). Case is
  normalised on import, and `senaite_check_workbook()` reports other values.
* `senaite_search()` examples used a catalog id instead of a type; corrected to
  `"analysisrequest"`.
* Multi-valued reference fields flagged `via_form` (e.g. a service's
  `methods`) are excluded from the form-create body and sent as a `:list`
  follow-up; including them broke the delegated AnalysisService create
  adapter (the object was made but no UID returned). Plain `via_form` fields
  (duplicate variation, limits of quantification, result-options sorting)
  likewise follow up by form instead of riding the create body or a JSON
  update, where SENAITE silently drops them.
* A create that returns no UID (some SENAITE types report a spurious error yet
  still make the object) now adopts the object found by its natural key and
  applies the skipped follow-ups, instead of failing and leaving an orphan.
* An integer field that SENAITE stores as `NULL` when the value is `0`
  (`Precision` is the common case) is verified as `0`, matching what the API can
  represent.
* The example workbook no longer edits the AST add-on's identification service;
  the add-on creates it, and editing add-on services stays a documented manual
  step.
* A deactivated object is ignored when matching a natural key. The API cannot
  delete content, so an old inactive duplicate used to make a key ambiguous;
  now the active object is updated (or a new one is created), and
  `senaite_activate()` reactivates the inactive duplicate when one exists.
* `senaite_compare_workbooks()` treats an integer `0` and a boolean `FALSE` as
  equal to SENAITE's blank read-back for those fields, so a verified import no
  longer reports a false difference for `Precision` or a false flag.
* A dry run of the `Settings` sheet reports `unchanged` when the instance
  already has the workbook value. Previously it always planned an update, so a
  dry run on a configured instance disagreed with the live import.
* The setup and day-to-day guides now create users from contacts that exist in
  the example workbook, so the documented commands run after the example setup.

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

## Exporting and migration

* `senaite_export_setup(complete = TRUE)` exports an instance for migration:
  every sheet with all available fields, the current Settings values, the lab
  user accounts (the import generates new passwords and returns them on the
  report's `passwords` attribute) and a `_meta` sheet with provenance.
* The admission date field for the isolate line list is `DateOfHospitalisation`
  (Q6, spelling to be confirmed); `senaite_extract_isolates()` matches it
  case-insensitively.

## Development

* The phase-by-phase history and the API evidence are in `PLAN.md` and the
  developer article `vignettes/articles/senaite-api-notes.Rmd`; the raw probe is
  `dev/probe-write-coverage.R`.
* The example laboratory workbook (`inst/extdata/example-setup.xlsx`) imports,
  re-runs as all `unchanged`, and matches an export. `dev/e2e-build.R` runs the
  acceptance path and `dev/e2e-walkthrough.md` describes a full run.
* `CONTRIBUTING.md` covers the offline and live tests, the generated files and
  the release steps.

## Documentation

* New `senaite_types()` and `senaite_fields()` expose the type registry as
  data.tables (writable types in creation order; every field of a type,
  including child-table fields and choices), so help pages and vignettes can
  generate field tables from the code.
* Seven package vignettes: setting up a new instance from scratch, day-to-day
  administration, workbook import, every type with a realistic example,
  extracting data for analysis, pipelines and scheduling, and the SENAITE API
  findings. Their code is not run during `R CMD check` (`eval = FALSE`).
* Examples added to ~30 exported help pages that had none; `senaite_create()` /
  `senaite_update()` gain a details section and examples.
* Phase 11 write-coverage evidence: a from-scratch import is largely
  automatable; the narrow remaining gaps (add-on AST service edits, calculation
  formulas, laboratory supervisor, some DX reference fields) are documented in
  the API-notes vignette.
