# sen8r: development plan

## Tidy-up plan (Phases 11–17), drafted 7 December 2026

**Aim.** Make sen8r able to set up a *working* SENAITE 2.6 instance with as few manual steps as possible. Every manual step that remains must have proven evidence. The package structure, development process and documentation also need tidying: the README goes back to basics, and six vignettes walk users through every function. The history below this section (Phases 0–10) is kept until Phase 14 moves its durable content into the documentation.

### Where things stand

- **Fixed now:**
  - Blank workbook cells. A blank cell was read as `NA`, so every blank Settings value failed at import. An untouched template also failed the offline check with 76 issues on 47 sheets, and a blank LabUsers group or contact failed too. `senaite_read_workbook()` now reads blank cells as `""` and drops rows with no values. `senaite_apply_setting()` and the LabUsers path are NA-safe.
  - Result types. Analysis-service `result_type` is now checked against SENAITE's lowercase keys (`numeric`, `string`, `text`, `select`, `multiselect`, `multiselect_duplicates`, `multichoice`, `date`, `datetime`). Values are normalised on import and invalid ones are reported by `senaite_check_workbook()`. The example lab and its workbook are corrected.
  - Field specs take an optional `choices` list for this.
- **The new instance** (`http://192.168.1.183:8080/senaite`, SENAITE 2.6.0) is reachable and was used for Phase 11 (add-ons patient/ast/abx/microorganism/diagnosis; no senaite.starter). It now holds `zz-probe-*` objects from the probe; roll it back to its snapshot before the acceptance run (Phase 17).
- **Documentation progress (7 December).** Added `senaite_types()`/`senaite_fields()` (registry reference as data.tables), examples on ~30 help pages, and six package vignettes (`setup-from-scratch`, `day-to-day`, `workbook-import`, `extracting-data`, `pipelines`, `senaite-api`) with `eval=FALSE` so their code is not run during check. They build on CI (pandoc + rmarkdown). Remaining: Phase 14 structure tidy, the full per-type example blocks, and the README back-to-basics pass.
- **The "hundreds of manual steps" were mostly not API limits.** Of the 880 values the legacy AIMS-AJK conversion could not import, about 850 are fields the registry simply does not cover (service precision, sort keys, methods, units, prices, verification settings, sample-type matrices, containers and retention, profile prices, method IDs, and 50 site settings). They use field kinds that sen8r already writes elsewhere.

### What the evidence says about each "manual" step

Phase 11 ran `dev/probe-write-coverage.R` against the fresh instance
(`http://192.168.1.183:8080/senaite`, SENAITE 2.6.0, add-ons patient/ast/abx/
microorganism/diagnosis; no senaite.starter). Full table and messages: the
"Write-coverage evidence (Phase 11)" section of the API-notes vignette and
`dev/spikes/results/write-coverage.csv`.

| Item | Evidence (Phase 11) | Outcome |
|---|---|---|
| Fields missing from the registry (most of the 880) | A batch of service fields saves on create and update | **Automatable** (Phase 13) |
| Site settings beyond the 9 curated ones | `bika_setup`/`setup`/`@registry` PATCH proven | **Automatable**: generic `target.Key` settings |
| Laboratory/Client addresses | Client: jsonapi JSON + form `:record`. Laboratory: restapi PATCH | **Automatable** |
| Laboratory Supervisor | restapi PATCH accepted but not saved | **Manual**: one field on one object (low volume) |
| SampleType matrix | restapi POST with `process_time` as integer seconds saves it | **Automatable** |
| SamplePoint sample types | dropped by restapi POST/PATCH and jsonapi form/JSON | **Manual**: optional filtering field (low volume) |
| Dynamic analysis specs, report-template choice | Not yet probed | **Probably automatable** (restapi upload / `@registry`) |
| More than one spec per sample type | sen8r design (natural key = sample type), not an API limit | **Automatable**: key by title |
| Analysis service Department | Works on sen8r-created services (create + update); **401 on add-on-created AST services** for Manager and LabManager | **Automatable** for new services; AST-service edits blocked (8 fixed, rarely edited) |
| Analysis profile analyses | jsonapi JSON update `services=[{uid,hidden}]` works | **Automatable** - old "uniqueness" error was duplicate data |
| Calculations | jsonapi `setFormula()` duplicate-kwarg; restapi validator reads interims from `request.form` (empty for JSON) | **Blocked**: advanced/optional feature; senaite.starter if needed |
| Sample-template partition references | restapi create empty, then jsonapi JSON update saves them (spurious 400; recover by re-read) | **Automatable** |
| Installing add-ons, report templates as server files, schema additions (`glass_specimen`) | Server-side by nature | **Manual / senaite.starter** (deployment step, documented) |

**Phase 11 go/no-go: a fully automated spreadsheet import is TENABLE.** Every
high-volume operation is automatable - linking profiles to services, services to
departments, service fields and result options, sample-type matrix, template
partitions, addresses and settings. What remains manual is low-volume or
optional: the laboratory supervisor (one field), sample-point sample-types (an
optional filter), editing the eight add-on-created AST services (rarely needed),
and calculations (an advanced feature the AMR workflow does not require). These
are a short, clearly-marked checklist in the instructions, not a barrier to the
spreadsheet approach. The focus stays on automation plus excellent documentation
of the few manual steps.

### Decisions taken (you were unavailable; change any of these before work starts)

1. **Fallback route.** Where both JSON APIs fail, fix it server-side in **senaite.starter** (a small adapter or `@@API` route, version-guarded and detected by sen8r). Scripted web-form posts are a stopgap only.
2. **Probe objects.** Phase 11 may create clearly named `zz-probe-*` objects on the new instance. Take a snapshot first and roll back before the from-scratch acceptance run (Phase 17).
3. **Legacy converter.** The AIMS-AJK export converter becomes an exported function, `senaite_convert_legacy_export()`.
4. **Documentation format.** Real package vignettes (available offline with `vignette()`) whose code is not run during `R CMD check`, also published on the pkgdown site.
5. **Legacy creators.** `senaite_create_lab_contact()` and `senaite_create_department()` are removed; `senaite_create()` covers both (no shims).
6. **Confirmed direction (7 December, user).** The remaining manual steps are acceptable (calculations are low-volume). **Keep the focus on automation.** A spreadsheet-based setup is tenable: one vignette covers setup-from-a-spreadsheet with the short checklist of manual steps. Because the initial import is rarely the end of the story, the emphasis for the rest of the documentation is **comprehensive coverage of every function, richly illustrated with realistic examples** (day-to-day administration, extraction, pipelines).

### Phases

**Phase 11 – Live write-coverage check (gate).** ✅ **Complete (7 December 2026).** Ran on the fresh instance; see the evidence table above and the API-notes vignette. Go/no-go: a from-scratch import is largely automatable; the narrow gaps go to Phase 12/13.
- Turn `dev/spikes/` into one repeatable probe script that tries every route for each row of the table above: jsonapi JSON/form with snake_case and CamelCase keys, restapi PATCH, and the browser form as a last resort. Run it as Manager and as LabManager, and record status, message and read-back. → `dev/probe-write-coverage.R`.
- Confirm on 2.6.0 the result-type keys, the point-of-capture vocabulary, and which add-ons are installed. → add-ons patient/ast/abx/microorganism/diagnosis present; no senaite.starter.
- Output: an evidence table in the API-notes vignette, and a go/no-go for "one-shot import with no manual steps". → done.
- **Done when** every manual item is proven automatable, fixable in senaite.starter, or genuinely manual. → met.

**Phase 12 – senaite.starter support (optional; low priority).** Phase 11 showed the only blocked items are low-volume/optional (calculations, add-on AST-service edits, laboratory supervisor, sample-point sample-types). The user accepts these as a short manual checklist, so a server-side fix is **not required** for the spreadsheet approach. Revisit only if a lab needs many custom calculations.
- If pursued: the smallest server-side fixes (a route for a calculation's formula, an AST service's Department) with the right permission and validators; sen8r detects it with `senaite_has_addon("senaite.starter")` and falls back to clear instructions otherwise.
- Document the purely server-side steps (add-ons, report-template files, schema additions such as `glass_specimen`) as deployment steps.

**Phase 13 – Registry and engine completion.** (In progress.)
- ✅ **Done:** `senaite_types()` / `senaite_fields()` (registry reference as data.tables). SampleType `sample_matrix` wired via a `via_restapi` follow-up; SampleTemplate partition references + services wired via restapi create-empty → jsonapi JSON update (tolerant of the spurious validation 400). Both verified live (create + idempotent re-run) and exercised in the example workbook.
- ✅ **Service fields:** the Phase-11-proven set is wired (short title, default result, precision, sort key, price, bulk price, VAT, commercial/protocol ids, detection limits, exponential precision, verifications, accreditation/attachment/hidden/scientific-name flags, entry and uncertainty flags, remarks). `default_result` and the booleans use a `via_json` follow-up; verified live (create, idempotent re-run, price update).
- ✅ **Settings:** the sheet accepts any `bika_setup`, `setup` or `registry` key as `<target>:<key>`; the value kind is inferred from the current value. Verified live.
- ✅ **AnalysisSpecs:** keyed by title, so one sample type can have several specs; `SpecRanges` is keyed by the title. Verified live (create, re-run, range update).
- ✅ **Choices:** every `choice` field in the registry has a fixed vocabulary.
- ✅ **Helpers added and tested:** `senaite_deactivate()`/`senaite_activate()` (live-verified), `senaite_set_password()` (live-verified; the API cannot read passwords back), `senaite_compare_workbooks()` (live-verified), `senaite_convert_legacy_export()` (generic Bika/SENAITE CSV/xlsx converter; confirm against the AIMS-AJK file when it is available), `senaite_example_workbook()`/`senaite_write_example_workbook()`, `senaite_write_workbook()`.
- Cover the remaining fields needed for a working instance (dynamic specs). Calculations stay a documented manual step (low volume).
- Remove the two legacy creators in Phase 14 (with the rest of the structure tidy).

**Phase 14 – Structure and process.**
- One R file per topic (a `utils.R` for `%||%` and `is_blank_value()`).
- Delete the obsolete `data-raw/generate-endpoint-wrappers.R`.
- `dev/` keeps only developer tools: the probe script, fixture capture and the e2e runner (with no `/tmp/opencode` defaults). Its knowledge moves to the vignettes.
- Replace the private IP in the `senaite_set_profile()` example.
- Condense NEWS.
- Reduce PLAN.md to a short roadmap, with the Phase 0–10 history and decisions moved to NEWS and the API-notes vignette.
- Add a CONTRIBUTING guide: tests, live tests via `SEN8R_TEST_PROFILE`, the e2e run, regenerating getters and examples, and releases.
- Keep CI green with `R CMD check` plus a manually triggered live-test workflow.

**Phase 15 – Help files.** (In progress.) Examples added to ~30 exported help pages that had none; `senaite_create()`/`senaite_update()` gained a details section and examples pointing at `senaite_fields()`/`senaite_types()`.
- Every exported function gets:
  - a description and details;
  - every argument documented;
  - `@returns`;
  - runnable examples guarded with `@examplesIf` for a configured profile.
- **Emphasis (user, 7 December):** comprehensive coverage of every function, richly illustrated with **realistic examples** - the initial import is rarely the end of the story, so day-to-day use matters as much as setup.
- ✅ `senaite_create()`/`senaite_update()` now point at the generated guide *Every type, with a realistic example*, which has one example per workbook sheet and writable type, in creation order, showing every registry field and the example values, plus the child-table sheets and day-to-day updates. The guide is built from `senaite_example_workbook()` + `senaite_fields()` at vignette build time, so it cannot drift from the code.
- The 67 getters get one family page with examples.

**Phase 16 – README and vignettes.** (In progress.) Six package vignettes created (`eval=FALSE`, build on CI), wired into the pkgdown navbar and README. The workbook-import vignette is written as "everything in one go" with the short manual checklist, per the Phase 11 verdict.
- The README covers installation, a profile, a five-minute read example, and links to the guides.
- Seven vignettes:
  1. **Setting up a new instance from scratch** – the spreadsheet approach: creation order, a full type-registry reference generated from `senaite_fields()`, and the short checklist of manual steps (numbered web-UI instructions). ✅ created.
  2. **Day-to-day administration** – adding or updating metadata, deactivating, users, groups and passwords, profiles, lookups. Rich realistic examples. ✅ created (to be enriched).
  3. **Workbook import** (implementers) – template, offline check, dry run, import, re-run, export and compare, legacy conversion. Written as "everything in one go" with the manual steps listed. ✅ created.
  4. **Extracting data for analysis** (analysts) – samples, results, patients, decoding, AST long table, isolate line list. ✅ created.
  5. **Pipelines** (data engineers) – service accounts, headless keyrings, `senaite_refresh()`, incremental extracts, scheduling, logging and failure handling (absorbs the scheduling article). ✅ created.
  6. **The SENAITE API: what we learned** (data engineers) – the API notes reorganised by topic, with the Phase 11 evidence table and the resolved contradictions. ✅ created.
  7. **Every type, with a realistic example** – one generated example per workbook sheet and writable type, in creation order, with the registry field table and the child tables; generated from `senaite_example_workbook()`/`senaite_fields()` so it cannot drift. ✅ created.

**Phase 17 – Acceptance.**
- Roll the instance back to its snapshot and follow vignette 1 exactly, then vignette 3 on a second rollback.
- Re-run the import (it must report everything unchanged), then export and compare.
- Run `R CMD check` and the full test suite, and have a reader review the docs.

### Open questions (please answer before Phase 11)

- Can the sandbox be allowed to reach `192.168.1.183`, and is there a snapshot of the fresh instance?
- Which add-ons are installed on it (senaite.patient, .ast, .abx, .microorganism, .diagnosis, .starter)?
- Are there other older SENAITE instances to migrate? This decides how general `senaite_convert_legacy_export()` should be.
- Is senaite.starter deployed on the new instance, and may we add API routes to it?

## Plan of record before the tidy-up (Phases 0–10)

Redrafted 1 December 2026 to reflect your decisions on the first draft. It is based on:

- a review of every file on the `dev` branch (commit `21bedeb`);
- read-only probing of the SENAITE 2.6.0 test instance (nothing was created or changed);
- the SENAITE, plone.restapi, WHO GLASS and WHONET sources in [Appendix B](#appendix-b-sources).

Your answers to the open questions are recorded in [section 12](#12-open-questions). All are answered; the admission date field is `DateOfHospitalisation` (Q6), matched case-insensitively until its spelling is fixed.

## Progress

Each phase is finished completely (code, tests, documentation and NEWS) before the next one starts, so work can stop safely between phases.

| Phase | Status | Notes |
|---|---|---|
| 0. Safety net | Complete | CI passed on Windows and Linux. See [Phase 0 results](#phase-0-results). |
| 1. Write-path spikes | Complete | All six spikes run on the test instance; results in the developer article. See [Phase 1 results](#phase-1-results). |
| 2. Foundation | Complete | httr2 request layer, profiles, readers, registry + getters, transform, reports, add-on discovery. See [Phase 2 results](#phase-2-results). Write-engine exports/folder paths finalised in Phase 3. |
| 3. Write engine and workbook | Complete | Registry field specs, create-or-update engine, lab users, openxlsx2 workbook (template/check/import/export). See [Phase 3 results](#phase-3-results). |
| 4. Core metadata | Complete | Clients/contacts, containers, sample types/points, suppliers, methods, instruments, categories, services, specs, profiles, templates, simple lists, diagnosis types. Child-table support. See [Phase 4 results](#phase-4-results). Calculation is UI-only. |
| 5. Microbiology and AMR metadata | Complete | Antibiotic classes/antibiotics, microorganism categories/microorganisms, breakpoints tables, AST panels, add-on gating, and the Settings sheet. See [Phase 5 results](#phase-5-results). |
| 6. End-to-end build | Complete | Example workbook + `dev/e2e-build.R`: import, idempotent re-run, export comparison. See [Phase 6 results](#phase-6-results). |
| 7. Test data | Complete | Patients, samples, workflow transitions, results and a seeded generator, all refusing non-test profiles. See [Phase 7 results](#phase-7-results). |
| 8. Extraction and the daily refresh | Complete | Catalog-metadata extraction, the joined results table, the refresh with atomic Parquet/CSV writes, `since` windows and a scheduling article. See [Phase 8 results](#phase-8-results). |
| 9. AMR outputs | Complete | `senaite_extract_ast()` (sample x organism x antibiotic) and `senaite_extract_isolates()` (WHONET/BacLink line list, optional mapping, origin and pseudonymisation). See [Phase 9 results](#phase-9-results). |
| 10. Documentation and release | Complete | README walkthrough finalised, pkgdown site config + workflow, version 0.1.0. Merging `dev` into `main` and tagging are the remaining user steps. See [Phase 10 results](#phase-10-results). |

### Phase 0 results

- **Baseline `R CMD check --as-cran`** of commit `21bedeb` (R 4.5.2, Windows 11): no problems in the package. The only WARNING ("moving package to final location failed") and NOTE ("unable to verify current time") came from the sandbox the check ran in.
- **Tests.** 19 test files with 538 expectations, covering every export, run offline. One read-only live test passed against the test instance. The final `R CMD check` gave the same result as the baseline, with all tests passing.
- **CI.** The first GitHub Actions runs on `dev` (1 December 2026) passed with no warnings or annotations: `R CMD check` on Windows (R release) and Ubuntu (R devel, release and oldrel-1), and the test-coverage workflow. The coverage figure is in that workflow's job summary, which needs a GitHub sign-in to view.
- **Fixtures.** `dev/capture-test-fixtures.R` captured four responses from the test instance into `tests/testthat/fixtures/`, with the address replaced.
- **Deviation.** `helper-http.R` replaces sen8r's two internal request functions rather than using `httr2::local_mocked_responses()`, because the code still uses httr. Phase 2 moves the request layer, and these helpers, to httr2.
- **Findings.**
  - `GET <uid>` returns the record itself, not a collection.
  - `catalogs/<id>` also lists the catalog's metadata columns (`schema`).
  - A suspected empty-body bug in `senaite_post_json()` turned out not to exist: httr returns `""` for an empty body. Tests now cover both cases.
- **Also done:** NEWS.md, a short README, URL and BugReports in DESCRIPTION, removal of the stale `utils` imports, GitHub Actions workflows (`R-CMD-check.yaml`, `test-coverage.yaml`) and the developer article `vignettes/articles/senaite-api-notes.Rmd`.

### Phase 1 results

All six spikes ran against the SENAITE 2.6.0 test instance on 5 December 2026. Scripts are in `dev/spikes/`; the full findings are in the developer article's "Write-path spike results" section. The headline results:

- **A verified create method exists for every field kind.** plone.restapi `POST <folder>` with `@type` and snake_case keys works for all Dexterity kinds; jsonapi JSON works for text, boolean, number and data grids, and jsonapi form (CamelCase setter keys) works for single references.
- **Dexterity references are not set by JSON** (the field manager silently skips them); use form CamelCase or restapi. Data grid rows must carry every column. DX `Float` fields reject integer-valued JSON numbers. A stored boolean `false` reads back as `null`.
- **AnalysisService needs form encoding** (its create adapter reads `request.form`); JSON create fails. LabContact addresses and AnalysisSpec `ResultsRange` work as JSON.
- **False "must be unique" errors** on jsonapi create for Antibiotic, Microorganism, Disease and Symptom, and on Antibiotic update — but the update still persists. restapi avoids them. Department updates do not raise the error.
- **Laboratory, bika_setup and setup are writable through restapi `PATCH`**, not jsonapi update (401). Registry settings through `PATCH @registry`.
- **Lab users: both routes confirmed** (restapi `@users`/`@groups`, and the Login details form). Spike users were deleted afterwards.
- **Pipeline account:** any authenticated user can read samples, analyses and patients; `@addons` is Manager-only, so detect add-ons by probing their type endpoints.

**Done-when met:** every field kind has a verified create and update method, and lab users are confirmed (both routes). The write strategy per field goes into the registry in Phase 3.

### Phase 2 results

Phase 2 (Foundation) is complete. The package is now agnostic to the metadata and
built on httr2:

- **Request layer** (`R/request.R`): one httr2 function, Basic auth + timeout +
  `sen8r/<version>` user agent, GET-only retry with backoff (never a POST),
  redirect refusal, HTML login-page detection, and classed errors
  (`sen8r_http_error`, `sen8r_auth_error`, `sen8r_not_found`, `sen8r_addon_missing`)
  carrying SENAITE's JSON message. Repeated query keys for vector values.
- **Profiles** (`R/profiles.R`): `senaite_set_profile()` (+`test_instance`),
  `senaite_list_profiles()`, `senaite_remove_profile()`, `senaite_check_connection()`;
  default resolution (option → env → `"default"`); OS wrapper; scheduled-job
  keyring unlock via `SEN8R_KEYRING_PASSPHRASE_FILE`.
- **Readers** (`R/read.R`): `senaite_get()` (sorted paging, UID dedup,
  complete/children/flatten), `senaite_get_record()`, `senaite_version()`,
  `senaite_catalogs()`, `senaite_catalog_indexes()`, and `senaite_search()` with
  mandatory index checks.
- **Registry + getters** (`R/registry.R`, `R/getters.R`): one entry per entity
  (type, portal_type, plural, catalog, addon) driving 67 generated
  `senaite_get_<plural>()` getters.
- **Transform** (`R/transform.R`): `senaite_flatten()` (UTC date parsing) and
  vectorised `senaite_decode_results()`.
- **Reports** (`R/reports.R`): `senaite_download_reports()` (profile-based,
  base-URL-restricted, no silent overwrite).
- **Add-on discovery** (`R/site.R`): `senaite_addons()` / `senaite_has_addon()`
  probe representative type endpoints (works for low-privilege accounts), cached
  per instance; getters raise `sen8r_addon_missing` when an add-on is absent.
- **Renames:** clean break to `senaite_*` for the read path, profiles, transform,
  reports and the two concrete creators; `construct_senaite_url()` and
  `senaite_create_body()` are now internal; `httr` dropped. NEWS lists the renames;
  README rewritten with a five-minute start and a from-scratch setup walkthrough.

**Carried into Phase 3 (write path):** the write-engine exports
(`post_senaite_data()`, `create_senaite_object()`, `create_from_rows()`,
`labcontact_row_args()`) become `senaite_create()`/`senaite_update()` and the
internal workbook engine; the creators' hard-coded `parent_path` defaults are
replaced by site folder-path discovery. The read path has no hard-coded site paths.

### Phase 3 results

Phase 3 (write engine + workbook) is complete and proven on the workbook steps:

- **Registry field specs** (`field()` in `R/registry.R`): per-field column, write/read keys, kind, required, updatable, reference target/match. Entities carry sheet, folder, framework, natural key, dependencies and the Phase 1 write method.
- **Write engine** (`R/write.R`): `senaite_create()`/`senaite_update()` resolve references (cached, case-insensitive, ambiguous = error), match by natural key, create or update with one request, read back and verify (`sen8r_verify_error` carries the uid), and plan with `dry_run`/`if_exists`. Partial-update rows (e.g. LabContactDepartments) update named fields only.
- **Lab users** (`R/users.R`): `senaite_create_lab_user()` uses restapi `@users`/`@groups`, links the contact, is idempotent, and returns a generated password once.
- **Workbook** (`R/workbook.R`, openxlsx2): `senaite_write_template()`, `senaite_read_workbook()`, `senaite_check_workbook()` (offline), `senaite_import_workbook()` (dry-run planning with same-workbook reference fallback, ordered live run, resume, run log) and `senaite_export_setup()`.
- **Clean-up:** `create_from_rows()` and `labcontact_row_args()` are folded into the workbook engine and removed.

**Verified** live on the test instance: the example workbook imports, and a re-run reports every row unchanged (idempotent). Additional API findings (recorded in the developer article): AT multi-valued references need form `:list`; the Laboratory `Supervisor` reference and `PhysicalAddress` record field cannot be saved through the API (set in the web UI).

**Not fully closed:** a full end-to-end run of every metadata type waits for Phases 4–5, which add the remaining registry entities.

### Phase 4 results

Phase 4 (core metadata) is complete for the metadata types. The registry now
covers, with workbook sheets: Clients, ClientContacts, ContainerTypes,
Preservations, Containers, SampleMatrices, SampleTypes, SamplePoints,
Manufacturers, Suppliers, Methods, InstrumentTypes, InstrumentLocations,
Instruments, AnalysisCategories, AnalysisServices, AnalysisSpecs,
AnalysisProfiles, SampleTemplates, SubGroups, SampleConditions,
SamplingDeviations, AttachmentTypes, BatchLabels, Labels, StorageLocations,
LabProducts, InterpretationTemplates, WorksheetTemplates, ReferenceDefinitions,
and the senaite.diagnosis types (EtiologicAgents, Diseases, Symptoms).

- **Child-table support:** `ResultOptions`, `SpecRanges`, `TemplatePartitions`
  and `TemplateServices` are separate sheets keyed by the parent's natural key;
  the engine attaches the rows and writes them as a list of dicts.
- **Verified live** (create → re-run `unchanged`): clients, client contacts,
  container types, preservations, sample matrices/types, manufacturers, methods,
  instrument types/locations, analysis categories/services (with ResultOptions),
  analysis specs (with SpecRanges), sample templates, instruments, subgroups,
  sample conditions, interpretation/reference definitions, worksheet templates,
  and the diagnosis types.
- **API limits (documented in the developer article):** Calculation cannot be
  created through the API (`setFormula` kwarg bug) — UI-only; SampleTemplate
  partition references accept only empty collections; AnalysisProfile create
  reports a spurious uniqueness error (the engine recovers by natural key) and
  its grid-setting is the least reliable core type; Laboratory/Client address
  record fields and the Laboratory Supervisor are UI-only.

**Deferred from Phase 4:** the optional **Settings sheet** was delivered in
Phase 5.

### Phase 5 results

Phase 5 (microbiology and AMR metadata) is complete for the package. New
registry entries and workbook sheets: AntibioticClasses, Antibiotics,
MicroorganismCategories, Microorganisms, BreakpointsTables (with the
**Breakpoints** child sheet) and ASTPanels, plus the optional **Settings** sheet.

- **Settings sheet** (delivered here): curated site settings applied first via
  restapi `PATCH` to `bika_setup`, `setup` and `@registry`. A blank value leaves
  a setting unchanged; the engine reads the current value first, so a re-run
  reports `unchanged`.
- **Verified live through the workbook** (first run `create`, second
  `unchanged` for every row): antibiotic class → antibiotic → microorganism
  category → microorganism → breakpoints table with child rows → AST panel,
  plus the Settings sheet. An antibiotic's `extrapolated_antibiotics` update was
  also verified.
- **Engine:** add-on gating (import rows are `blocked` with a message when the
  add-on is absent; direct calls raise `sen8r_addon_missing`); empty collections
  for blank multi-valued restapi references; flat UID lists for restapi
  multi-reference updates (a named list fails with `unhashable type: 'dict'`);
  the record cache is refreshed after updates; ASTPanel choice lists use a form
  `:list` follow-up; Float decimals are restored inside nested child rows.
- **Workbook:** the template pre-fills the curated setting names; Settings is
  imported before metadata and is not exported (so an export can be re-imported
  without changing site settings). Child-table fields are omitted from the
  parent sheet (their sheet is the only place for them), and the export writes
  child references as readable values (abbreviation, category title), so an
  export can be re-imported. Dry-run actions distinguish `create` from `update`
  for new rows.

**Example-lab content, not package work:** the culture/Gram/resistance services,
`senaite_ast_identification` in microbiology profiles/templates, `glass_specimen`
on sample types, and department links belong in the Phase 6 example workbook.
`glass_specimen` is not present in this instance's SampleType schema, so adding
it is a manual schema step. Applying an AST panel to a sample is a browser step
(Phase 7).

### Phase 6 results

Phase 6 (end-to-end build) is complete for the package. The example laboratory
workbook is `inst/extdata/example-setup.xlsx`, generated by `dev/example-lab.R`
from the template's own column sets. `dev/e2e-build.R` runs the acceptance
path: offline check → dry run → live import (resumable) → re-run that must
change nothing → export and compare every imported cell.

- **Verified live** on the existing test instance (not a fresh snapshot - the
  instance is dirty, so this proves the engine and the export, not the
  from-scratch path): all 107 rows across 50 sheets import, the second import
  reports every row `unchanged`, and every imported row matches the export.
  The walkthrough for a fresh instance is `dev/e2e-walkthrough.md`.
- **Engine fixes found by the build:** the planned-row fallback is cleared at
  the start of every import (a live run after a dry run otherwise resolved
  `planned:<n>` pseudo-UIDs and every reference looked ambiguous); AT
  references are re-sent by form after a write (a JSON update drops them);
  AT record fields (addresses) are re-sent as `Field.subfield:record` form keys
  (a JSON update drops them too); `NA` address parts count as blank; DX
  boolean fields that ignore a restapi `FALSE` are marked `via_json` and set by
  a jsonapi follow-up; the Containers sheet gained its `preservation`
  reference; a sheet-only row (LabContactDepartments) plans correctly in a dry
  run when its contact is only planned earlier in the same workbook.
- **Export round trip:** a FALSE boolean stored as absent is written as
  `FALSE`; a child sheet's parent key is written as the readable value when it
  is a reference (a spec's sample type); a nested entity's parent (a client
  contact's client) is written from `parent_uid`; a reference whose target is
  not in the cached collection keeps its UID instead of being dropped.
- **Still manual (see the walkthrough table):** Laboratory/Client addresses
  and the Laboratory Supervisor, calculations, an analysis profile's
  analyses, an analysis service's Department, populated sample-template
  partition references, report templates, dynamic analysis specs, and applying
  an AST panel to a sample (Phase 7).
- **Lab users:** account creation, group assignment, contact linking and
  deletion were verified live. The workbook import cannot show the generated
  password, so the example workbook leaves LabUsers empty and the walkthrough
  creates users with `senaite_create_lab_user()` when the password matters.

### Phase 7 results

Phase 7 (test data) is complete for the package. `R/test-data.R` adds
`senaite_create_patient()`, `senaite_create_sample()`,
`senaite_do_transition()`, `senaite_set_results()` and
`senaite_generate_test_data(n, seed)`. Every function refuses a profile that is
not marked `test_instance = TRUE`.

- **Verified live** on the test instance through the `p7test` profile (a copy
  of `default` marked as a test instance): a patient is created and then
  matched by MRN; a sample is created with two services and linked to the
  patient; `receive` moves it to `sample_received`; results are written and
  submitted, moving the sample to `to_be_verified`; and
  `senaite_generate_test_data(n = 6, seed = 42)` creates patients, samples and
  results.
- **Creation routes:** patient = restapi `POST /patients` (the body needs
  `description = ""`); sample = jsonapi `create` (AnalysisRequest inside its
  client, `Analyses` = unnamed UID list); transition = plone.restapi
  `POST <object>/@workflow/<action>`; result = jsonapi update of the analysis,
  with a form `Result:list` for multi-valued results.
- **Documented limits:** MRN uniqueness is not enforced on API create, so sen8r
  matches first; an analysis result is only writable before the analysis is
  submitted; a sample's `modified` changes when an analysis is submitted, not
  when a result is entered; and applying an AST panel stays a browser step
  because identification `ResultOptions` are empty on new analyses and cannot
  be written through the API.
- **Volumes:** the generator takes `n`. This round ran n = 6; the 10,000-sample
  benchmark for Phase 8 is a long scripted run (each sample makes several
  requests) and was not executed here. Small synthetic extracts in
  `inst/extdata/` are part of Phase 8's extraction work.

### Phase 8 results

Phase 8 (extraction and the daily refresh) is complete for the package.
`R/extract.R` adds `senaite_extract_samples()`, `senaite_extract_results()`,
`senaite_extract_patients()` and `senaite_refresh()`; the scheduling article is
`vignettes/articles/scheduling-refresh.Rmd` and small synthetic extracts are in
`inst/extdata/example-extract-*.csv`.

- **Extraction:** catalog metadata is read by default and renamed to stable
  snake_case columns; unknown/custom metadata columns are kept after them; array
  values become JSON text so a table stays Parquet-friendly; API dates become
  POSIXct in UTC. Results are one row per analysis, joined to sample fields by
  sample UID and to patient fields by MRN, with coded results decoded from each
  analysis's result options (plain text and bare numbers are left alone).
- **Full records only where needed:** patients (a small table), or when the
  caller asks for `complete = TRUE`.
- **Incremental option:** `since` on samples uses the `modified` index; on
  results it uses the documented
  `getResultCaptureDate.query:record:date` + `range:record=min` form. Both were
  verified live. It stays optional because entering a result does not change
  the sample's `modified` (Phase 7).
- **Refresh:** one file per table with an `extracted_at` column, written under
  a temporary name and renamed; rows and seconds are logged and returned as a
  summary. Parquet through nanoparquet when installed, CSV otherwise -
  nanoparquet is a compiled package that could not be installed in this
  sandbox, so the Parquet path is covered by a skipped test that runs where it
  is installed.
- **Benchmark** (test instance, metadata mode): one request of 30 samples takes
  0.076 s (page 100) or 0.059 s (page 1000); 48 analyses 0.081/0.087 s; 12 full
  patients 0.207 s. Extrapolated to the largest expected instance (500,000
  samples, several million analyses), a page size of 1000 - the refresh's
  default - keeps a full refresh to a few thousand requests, well inside the
  one-hour target; at page 100 the analyses alone would approach that target.
  This is an estimate from a small instance, to confirm on a production-sized
  one. Sequential requests stay the default: the measured gain from larger
  pages is already small, and parallelism would burden the server.

### Phase 9 results

Phase 9 (AMR outputs) is complete for the package. `R/ast.R` adds
`senaite_extract_ast()` and `senaite_extract_isolates()`; the optional
`senaite_to_glass()` is not implemented (the plan lists it as later and
experimental).

- **AST long table:** one row per sample, organism and antibiotic, combining
  the per-antibiotic interim fields of the AST analyses: S/I/R (decoded from
  the choice index), MIC, zone diameter, disk content, breakpoints table,
  reportable and extrapolated flags (with the representative antibiotic).
  Sample fields are joined by sample UID.
- **Isolate line list:** one row per sample and organism with laboratory,
  patient id (optionally a keyed hash), sex, birthdate, age, admission date
  (from a configurable sample field, Q6), location, specimen number/date/type,
  organism, and antibiotic columns (`<code>_ND<disk>`, `<code>_NM` or the plain
  code, plus `<code>_MIC`/`<code>_ZD`). A mapping table can rename codes to
  WHONET ones and override disk content; `origin` applies the GLASS
  hospital/community rule.
- **Verified live** on the test instance (`p7test` profile): the long table and
  the line list each run in about one second; BLD-0001 yields one isolate
  (Acinetobacter baumannii, amikacin S, zone 5). Mapping, origin, admission
  lookup, pseudonymisation and the empty-collection case were exercised.
- **AST analyses are read complete:** `InterimFields` is not catalog metadata.
  The collection is filtered with the `getPointOfCapture` index; the query key
  `point_of_capture` is silently ignored.
- **Pending:** validation of the line list in WHONET with BacLink needs a
  WHONET install, and the admission field name is still open (Q6). Both are
  part of the full testing on the fresh instance.

### Phase 10 results

Phase 10 (documentation and release) is complete for the package.

- **Documentation pass:** the README now carries the finalised from-scratch
  walkthrough (with every manual step marked), the extraction/refresh,
  AMR-output and test-data sections, and links to the articles. The developer
  article records the API findings of every phase; the scheduling article is
  `vignettes/articles/scheduling-refresh.Rmd`.
- **pkgdown:** `_pkgdown.yml` groups the reference by family (profiles,
  reading, extracting, AMR outputs, creating/updating, workbook, test data,
  utilities), and `.github/workflows/pkgdown.yaml` builds and deploys the site
  to GitHub Pages on a release or a push to `main`.
- **Public API:** the two legacy creators (`create_senaite_object()`,
  `post_senaite_data()`) are internal now, as the rename plan intended; 104
  exports remain, all starting with `senaite_`.
- **Version:** 0.1.0 (`DESCRIPTION`, `NEWS.md`).
- **Checks:** `R CMD check` passes (`Status: OK`) and the full offline suite is
  green. Coverage, spelling and URL checks need covr, spelling and urlchecker,
  which are not installed in the sandbox; they run where those packages are
  available.
- **Remaining release steps (user):** merge `dev` into `main`, tag the release,
  and let the pkgdown workflow publish the site.
- **Follow-up from testing on the fresh instance:** the legacy lab-contact and
  department creators did not clear the per-session reference cache, so a
  lab-user contact lookup could miss a contact created moments earlier.
  `resolve_ref()` now retries once against a fresh collection and accepts a
  UID; the creators clear the cache. Deleting content through the API (a
  patient, a lab contact) answers 401 for `admin`, so test objects are removed
  in the UI or by rolling back the instance.
- **Complete export:** `senaite_export_setup(path, complete = TRUE)` exports
  every metadata sheet with all available fields, the current Settings values,
  the lab user accounts (without passwords - the import generates new ones and
  returns them as the report's `passwords` attribute) and a `_meta` sheet with
  provenance. The default export keeps the old, round-trip-safe behaviour.

### Picking up the work

**Where things stand (6 December 2026)**

- All work is on the `dev` branch, which has not been merged into `main`; the README installs from `dev`. Merging is part of the Phase 10 release.
- Phases 0–10 are complete. The spike scripts are in `dev/spikes/`; findings are in the developer article. The test instance holds `zz-sen8r-test-*`, `zz-p4-*`, `zz-p5-*`, the example-lab objects and the generated test patients/samples; roll it back to its template before a from-scratch acceptance run.
- `dev/populate-example-lab.R` populates a plausible GLASS/CLSI example set directly through the API. It is a **dev/example tool, not package logic**: the package stays **agnostic to the metadata** (the registry + workbook drive everything, [section 5.2](#52-the-type-registry)).
- **README deliverable:** the from-scratch walkthrough is final (Phases 3–10 and the manual steps).
- **Release is the remaining step (user):** merge `dev` into `main`, tag 0.1.0, and let the pkgdown workflow publish the site. Optionally publish on r-universe for Windows binaries.
- **Testing:** the example workbook and `dev/e2e-build.R` are the setup acceptance run (`dev/e2e-walkthrough.md`); test data uses a profile marked `test_instance = TRUE` (the `p7test` profile on the dev machine). A **fresh SENAITE instance on a new URL (same credentials)** will be provided; add a profile for it and run the walkthrough there.
- The admission date field is `DateOfHospitalisation` (Q6, spelling to be confirmed); `senaite_extract_isolates()` takes it as `admission_field` and matches the name case-insensitively.

**Full testing on the fresh instance (after the phases)**

1. Run the full walkthrough on the fresh instance (setup workbook, test data, extraction) and validate a line list in WHONET/BacLink.
2. Confirm the exact spelling of the admission date field (`DateOfHospitalisation`, Q6); the extraction matches it case-insensitively.
3. Run `devtools::test()` and `R CMD check`; the offline suite must stay green. Live tests run only when `SEN8R_TEST_PROFILE` names a profile.

**How each phase is finished**

- Code, tests, documentation and a NEWS entry, then this progress table.
- Offline tests use `local_fake_senaite()` and `local_fake_keyring()`. Live tests call `skip_if_no_live_senaite()`. Never commit credentials.
- `R CMD check` passes on CI on Windows and Linux.

## Contents

1. [Summary](#1-summary)
2. [Decisions](#2-decisions)
3. [Review of the current code](#3-review-of-the-current-code)
4. [What the test instance showed](#4-what-the-test-instance-showed)
5. [Target architecture](#5-target-architecture)
6. [Naming conventions and function map](#6-naming-conventions-and-function-map)
7. [Metadata creation order](#7-metadata-creation-order)
8. [Phased plan](#8-phased-plan)
9. [Data extraction and the daily refresh](#9-data-extraction-and-the-daily-refresh)
10. [AMR outputs](#10-amr-outputs)
11. [Testing and documentation](#11-testing-and-documentation)
12. [Open questions](#12-open-questions)
13. [Risks](#13-risks)
14. [Appendix A: SENAITE 2.6 API notes](#appendix-a-senaite-26-api-notes)
15. [Appendix B: Sources](#appendix-b-sources)

## 1. Summary

sen8r will become a consistent toolkit that knows which SENAITE add-ons are installed. It has three jobs:

1. **Set up an instance from a workbook.** A lab fills in one Excel workbook. sen8r checks it offline and shows what it would create or change. It then creates and updates objects in the right order, verifying each one. Re-running is safe: unchanged objects are skipped, so a stopped import resumes where it left off.
2. **Generate test data** on test instances: patients, samples, results and AST results.
3. **Extract data for pipelines.** A daily full refresh produces analysis-ready data.tables of samples, results, patients and AST results, saved as Parquet files. It also produces an isolate line list for WHONET/BacLink.

The existing foundations stay:

- credential profiles;
- careful input validation;
- read-back verification;
- never retrying a POST;
- validating every row before writing.

**What changed since the first draft**

- All exported functions start with `senaite_`. `senaite_setup()` becomes `senaite_set_profile()`. There are no deprecation shims.
- HTTP moves from httr to httr2.
- When the workbook differs from an existing object, that object is **updated**; the first draft only linked objects ([section 5.4](#54-create-or-update-semantics)).
- Lab user accounts and roles are in scope. The test instance shows this is feasible, and a spike will confirm the method ([section 4.3](#43-users-and-roles-new)).
- senaite.patient, senaite.ast, senaite.abx and senaite.microorganism are fully supported. If one is not installed, only the functions that need it stop, with a clear message ([section 5.3](#53-add-ons-and-graceful-failure)).
- Scheduled jobs read the password from the keyring profile. The environment-variable profile is dropped.
- Extraction assumes a **daily full refresh**. It is kept fast by reading catalog metadata instead of full records ([section 9](#9-data-extraction-and-the-daily-refresh)).
- A new `senaite_extract_isolates()` produces an isolate line list. It will include the admission date field you plan to add to senaite.starter.
- Tables are data.table throughout, with no tidyverse dependencies. Workbooks are read and written with openxlsx2 instead of readxl.
- CRAN is not a goal; the package is installed from GitHub.
- The write-path spikes move to the start (Phase 1), so the risky unknowns are settled before the write engine is built.
- New since the first draft:
  - `senaite_export_setup()` writes an instance's current setup to the workbook format;
  - an optional Settings sheet covers site settings;
  - senaite.diagnosis is supported;
  - the daily refresh writes Parquet files.

## 2. Decisions

| # | Decision | Outcome |
|---|---|---|
| D1 | Naming | Every exported function starts with `senaite_` ([section 6](#6-naming-conventions-and-function-map)) |
| D2 | Profile function | `senaite_setup()` becomes `senaite_set_profile()` |
| D3 | Renames | Clean break, no deprecation shims; renames listed in NEWS.md |
| D4 | HTTP library | httr2 |
| D5 | Type registry | One table describing every SENAITE type drives the getters, creators, workbook, validation and creation order |
| D6 | Existing objects | Updated to match the workbook; blank cells leave values unchanged (Q1) |
| D7 | Lab users and roles | In scope if the Phase 1 spike succeeds. sen8r generates initial passwords (Q3). senaite.starter does not change users or logins (Q12). |
| D8 | Add-ons | senaite.patient, senaite.ast, senaite.abx, senaite.microorganism and senaite.diagnosis supported, with graceful failure when absent (Q4) |
| D9 | Scheduled jobs | Read the password from the keyring profile. On Linux, the keyring passphrase comes from a file only the job's account can read, or a systemd credential (Q2). |
| D10 | Tables | data.table throughout; no tidyverse dependencies |
| D11 | Getters | About 45 curated `senaite_get_<plural>()` functions, plus `senaite_get(type)` |
| D12 | AMR codes | WHONET and GLASS codes held in workbook columns that are not uploaded |
| D13 | Refresh | Daily full refresh of results by default |
| D14 | Isolate line list | `senaite_extract_isolates()`. The admission date field (to be added to senaite.starter) is `DateOfHospitalisation`, passed as `admission_field` and matched case-insensitively (Q6). |
| D15 | CRAN | Not a goal: install from GitHub; `R CMD check` still runs in CI |
| D16 | Excel | openxlsx2 for reading and writing workbooks (avoids readxl and tibble) |
| D17 | Setup export | `senaite_export_setup()` (Q11) |
| D18 | Refresh output | Parquet files written with nanoparquet (Q7) |
| D19 | SENAITE versions | 2.6 now; registry ready for 2.7 (Q5) |
| D20 | Site settings | Optional Settings sheet, applied before any metadata (Q10) |
| D21 | Volumes | Largest lab 10,000–100,000 samples a year; sets the refresh performance target (Q8) |
| D22 | Example workbook | A fictional laboratory (Q9) |

## 3. Review of the current code

### 3.1 What works well

- **Profiles** ([credentials.R](R/credentials.R)):
  - Connection settings and passwords are stored per profile: Windows Credential Manager on Windows, an encrypted file keyring on Linux.
  - Passwords never appear in R history.
  - HTTP needs an explicit opt-in, and redirects are refused.
- **Requests** ([construct_senaite_url.R](R/construct_senaite_url.R), [senaite_get_json.R](R/senaite_get_json.R), [post_senaite_data.R](R/post_senaite_data.R)): every query component is URL-encoded, and paths cannot escape the API.
- **Reading** ([get_senaite_data.R](R/get_senaite_data.R), [flatten_senaite_output.R](R/flatten_senaite_output.R)): paging is handled, column types are kept, and arrays never multiply rows.
- **Writing** ([create_department.R](R/create_department.R), [create_labcontact.R](R/create_labcontact.R), [create_from_rows.R](R/create_from_rows.R)):
  - Each create is read back and verified.
  - A POST is never retried.
  - A batch validates every row before writing anything.
  - This becomes the contract for the new write engine.
- **Code generation** ([data-raw/generate-endpoint-wrappers.R](data-raw/generate-endpoint-wrappers.R)) replaces hand-written wrappers.

**Checks run in this review**

- The documentation checks were clean: `tools::undoc()`, `codoc()`, `checkDocFiles()` and `checkRd()`.
- A live smoke test passed against the test instance for the getters, flatten, lookup, record and catalog functions.
- A full `R CMD check` could not run in my sandbox. Run it locally in Phase 0.

### 3.2 Issues found

| # | Where | Issue | Action (phase) |
|---|---|---|---|
| 1 | Whole package | Three naming styles, e.g. `get_senaite_data()`, `senaite_lookup()`, `create_department()`, plus 115 `get_<endpoint>()` functions. Generic names such as `get_version()` may clash with other packages. | Naming scheme in [section 6](#6-naming-conventions-and-function-map) (2) |
| 2 | [senaite-endpoints.R](R/senaite-endpoints.R) | 12 endpoints return 404 on 2.6. About 40 return a folder instead of its contents. 2.6 types such as samplepreservation, sampletemplate and label are missing. | Curated getters generated from the registry (2) |
| 3 | [get_senaite_data.R:37](R/get_senaite_data.R#L37) | `endpoint` defaults to `"analysis"`. `limit` is really a page size. There is no stable sort, so records that change mid-download can be skipped or duplicated. | `senaite_get()` with sorted paging, de-duplicated by UID (2) |
| 4 | [construct_senaite_url.R:90](R/construct_senaite_url.R#L90) | Each query parameter takes one value only, which blocks multi-value filters and date ranges | Repeated query keys (2) |
| 5 | [create_department.R:16](R/create_department.R#L16), [create_labcontact.R:26](R/create_labcontact.R#L26) | Site paths hard-coded under `/senaite` | Find folder paths from the instance at run time (2) |
| 6 | [credentials.R](R/credentials.R) | Profiles cannot be listed, removed or tested. On Linux the file keyring prompts for its passphrase, which blocks scheduled jobs. | Profile helpers; keyring unlocking (2, Q2) |
| 7 | [senaite_get_json.R](R/senaite_get_json.R), [post_senaite_data.R:34](R/post_senaite_data.R#L34) | Duplicated HTTP code with no timeout or retry. SENAITE's JSON error message is not parsed. An HTML login page fails as a JSON parse error. | One httr2 request function with classed errors (2) |
| 8 | [download_senaite_report.R:76](R/download_senaite_report.R#L76) | Uses the old keyring keys and sends credentials to any URL. Follows redirects and overwrites files silently. | `senaite_download_reports()` using the profile (2) |
| 9 | [lookup_senaite_resultoptions.R](R/lookup_senaite_resultoptions.R) | Decodes one value at a time. Cannot decode AST results, which are stored as choice indices in interim fields. | `senaite_decode_results()` (2); AST parser (9) |
| 10 | [sen8r-package.R:5](R/sen8r-package.R#L5) | Leftover imports of `utils::View` and `install.packages` | Remove (0) |
| 11 | [create_from_rows.R:114](R/create_from_rows.R#L114) | Expects a `uid` on error conditions, but no creator supplies one | Classed verification error carrying `uid` (3) |
| 12 | [create_labcontact.R](R/create_labcontact.R), [create_department.R](R/create_department.R) | Not idempotent: re-running duplicates lab contacts, and a duplicate department raises an error | Find the existing object, then create or update (3) |
| 13 | [labcontact_row_args.R](R/labcontact_row_args.R) and the creators | Written by hand for each type; about 35 more types would mean about 70 more exports | Registry-driven engine (3) |
| 14 | [create_department.R](R/create_department.R), [create_labcontact.R](R/create_labcontact.R) | Encoding chosen case by case, because jsonapi 2.6 can silently skip Dexterity reference fields sent as JSON | Spike (1); write strategy per field in the registry (3) |
| 15 | [senaite_create_body.R](R/senaite_create_body.R), [post_senaite_data.R](R/post_senaite_data.R), [create_senaite_object.R](R/create_senaite_object.R) | Three layers for one create, and `create_senaite_object()` cannot choose the encoding | `senaite_create()` (3) |
| 16 | [README.Rmd](README.Rmd) | Documents removed functions and the old credential scheme. Uses site-specific paths and promises tibbles. | Rewrite (2, 10) |
| 17 | Package | No tests, CI, vignettes or NEWS.md | (0, 10) |

## 4. What the test instance showed

All checks were read-only requests to `http://192.168.1.193:8080/senaite`.

### 4.1 Software and content

| Component | Version |
|---|---|
| SENAITE (core, lims, impress, app.listing, app.spotlight) | 2.6.0 |
| senaite.patient | 1.5.0 |
| senaite.ast, senaite.abx, senaite.microorganism | 1.2.0, 1.3.0, 1.2.0 |
| senaite.diagnosis (Disease, EtiologicAgent, Symptom) | 1.1.0 |
| senaite.starter (your custom add-on; no changes to users or logins) | 1.0.0 |
| Plone, plone.restapi, Zope, Python | 5.2.15, 7.9.0, 4.8.10, 2.7.18 |

**Content on the instance**

- Created by hand: 10 lab contacts, 2 departments, 2 sample points and 1 patient.
- Created by the add-ons: one AST analysis category, eight AST services, one calculation, 30 antibiotics and 9 antibiotic classes.
- Not present: clients, sample types, samples, microorganisms, AST panels and breakpoint tables.

The sample catalog and patients have custom fields (`cnic`, district, province), so extraction must allow extra fields.

### 4.2 Where things live

| Kind | Location (relative to the site root, here `/senaite`) |
|---|---|
| Dexterity (DX) setup types | `setup/<folder>`, e.g. `setup/departments` |
| Archetypes (AT) setup types | `bika_setup/bika_<folder>`, plus `methods` and `clients` |
| Add-on folders | `bika_setup/antibiotics`, `antibiotic_classes`, `microorganisms`, `microorganism_categories`, `astpanels`, `astbreakpoints`, `diseases`, `symptoms` |
| Patients | `patients` |

The add-on folders are not in any catalog, so they cannot be looked up by UID. Create objects inside them using `parent_path`.

### 4.3 Users and roles (new)

- **No Plone users exist yet.** `admin` is a Zope root account, and none of the 10 lab contacts is linked to a user.
- **Roles come from group membership.** SENAITE's groups are LabManagers, Analysts, LabClerks, Verifiers, Publishers, Samplers, SamplingCoordinators, Preservers, RegulatoryInspectors, Clients and Reviewers.
- **There are two ways to create users.**
  - plone.restapi 7.9.0 can create users (`POST @users`) and change group membership (`PATCH @groups/<group>`).
  - Each lab contact has a SENAITE **Login details** form (`<contact>/login_details`). It creates a user with full name, username, email, password and groups, and links the user to the contact, in one step. Automating it means reading the form's CSRF token (`_authenticator`) first.
- **Linking.** SENAITE finds a user's contact through the contact's `Username` field, which the contacts catalog indexes.
- **Login settings.** Email is not used as the login name, and users cannot choose a password at registration.

### 4.4 Schemas and vocabularies

- For most DX types, plone.restapi `@types/<portal_type>` gives field names, types, required flags and vocabulary names. `@vocabularies/<name>` gives the allowed values. Examples:
  - Microorganism `gram_stain` (`gram+`, `gram-`) and `shape` (13 values);
  - ASTPanel `method` (`diffusion_disk`, `mic`);
  - SamplePreservation `category` (`field`, `lab`).
- It returns nothing for SampleType, SamplePoint, Supplier and Patient. AT field names can only be seen on existing records.

### 4.5 Querying

- **Paging.** `limit` values up to at least 5000 work. Paging uses `b_start`; `page` is ignored.
- **Filters.** Repeating a key gives OR. `sort_on` works for catalog indexes.
- **Dates.** `created_since` and `modified_since` give a lower bound. `<index>.query:record:date=<date>&<index>.range:record=min` (or `max`) also works.
- **A filter on an index the catalog lacks is silently ignored, and everything is returned.** sen8r must check the index first.

| Catalog | Date indexes |
|---|---|
| `senaite_catalog_sample` | `created`, **`modified`**, `getDateSampled`, `getDateReceived`, `getDateVerified`, `getDatePublished`, `getDueDate`, `getSamplingDate` |
| `senaite_catalog_analysis` | `created`, `getResultCaptureDate`, `getDateReceived`, `getDueDate` (**no `modified`**) |
| `senaite_catalog_patient` | `created`, `patient_birthdate` (no `modified`) |
| Setup, contact, client and report catalogs | `created` only |
| `senaite_catalog_auditlog` | Empty: the global audit log appears to be disabled |

### 4.6 Catalog metadata (new)

Each catalog stores metadata columns. The API returns them without loading the full object, which is fast. They cover most of a results line list:

- **Analyses:** `getResult`, `getResultOptions`, `getUnit`, `getKeyword`, `getMethodTitle`, `getServiceUID`, `getRequestID`, `getSampleTypeUID`, `getDateSampled`, `getDateReceived`, `getResultCaptureDate`, `getSubmittedBy`, `getVerificators`, `getRetestOfUID`, `getRemarks`, `review_state`.
- **Samples:** `getId`, `getClientTitle`, `getSampleTypeTitle`, `getSamplePointTitle`, `getMedicalRecordNumberValue`, `getPatientFullName`, `getDistrict`, `getProvince`, `getCNIC`, the sampled, received, verified and published dates, profile and template titles, and `review_state`.

Some fields are not in the metadata and need full records:

- AST values for each antibiotic (stored in interim fields);
- patient sex and date of birth on the sample;
- custom fields, such as the planned admission date.

### 4.7 AST data model

- **Services.** Installing senaite.ast creates eight services with `senaite_ast_*` keywords. Identification (`senaite_ast_identification`) is captured in the lab; the others have point of capture `ast`.
- **Identification.** The result is a JSON list of microorganisms, matched by title.
- **Panels.** A panel is applied to a sample through the `add_ast_panel` browser view, not the JSON API. This creates analyses for each identified organism.
- **Antibiotic results.** Each antibiotic is an interim field: `keyword` holds the abbreviation, alongside `uid` and `value`. S, I and R are stored as choice indices 1, 2 and 3.

## 5. Target architecture

### 5.1 Layers and files

```
profiles -> request (httr2) -> site and add-on discovery -> read: get, search -> transform -> extract -> AMR outputs
                                                          \-> write engine (create, update, verify) -> creators, users -> workbook import/export
                  type registry: the single source of truth for getters, creators, workbook, validation and order
```

| File | Purpose |
|---|---|
| `R/profiles.R` | Credential profiles (renamed from credentials.R): set, list, remove, check the connection, unlock the keyring for scheduled jobs |
| `R/request.R` | The only code that does HTTP (httr2): auth, timeouts, GET-only retry, redirect guard, JSON check, classed errors |
| `R/site.R` | Cache, per profile, of the site root, installed add-ons, catalogs, indexes and folder paths |
| `R/registry.R` | Type registry: one entry per entity, with field specs |
| `R/read.R`, `R/getters.R` | `senaite_get()`, `senaite_get_record()` and `senaite_search()`; generated `senaite_get_<plural>()` |
| `R/write.R`, `R/creators.R` | Write engine; generated `senaite_create_<entity>()` |
| `R/users.R` | Lab user accounts, group membership and links to lab contacts |
| `R/workbook.R` | Template, read, check, import, export |
| `R/transform.R` | Flatten, lookup, decode results, parse dates |
| `R/extract.R`, `R/ast.R` | Analysis-ready tables, daily refresh, AST parsing, isolate line list |
| `R/test-data.R` | Dummy patients, samples and results for test instances |
| `inst/extdata/` | Workbook template, example workbook, small example extracts |
| `data-raw/` | Generators for the getters, creators and template |
| `dev/spikes/` | Spike scripts, kept for reproducibility and excluded from the build |

### 5.2 The type registry

There is one R entry per SENAITE type. This one matches the current, tested `create_department()`:

```r
department = entity(
  portal_type = "Department", plural = "departments", sheet = "Departments",
  folder = "setup/departments", framework = "DX", addon = NULL,
  key = "department_id", depends_on = "lab_contact", encoding = "form",
  fields = list(
    field("title",         write = "title",        kind = "text", required = TRUE),
    field("department_id", write = "DepartmentID", read = "department_id",
          kind = "text", required = TRUE, updatable = FALSE),
    field("manager",       write = "Manager",      read = "manager",
          kind = "ref", to = "lab_contact", match = "email", required = TRUE)
  )
)
```

The registry drives:

- the getters and creators, both generated;
- the workbook template: sheets, columns, dropdowns and help text;
- offline validation;
- turning readable references into UIDs;
- dependency order;
- read-back verification;
- updates and export.

An entry can override its settings for a particular SENAITE version. SENAITE 2.7 moves Calculation, Method, client Contact, SupplierContact and Laboratory to Dexterity.

### 5.3 Add-ons and graceful failure

- **Registry.** Each registry entry names the add-on it needs: `senaite.patient`, `senaite.ast`, `senaite.abx`, `senaite.microorganism`, `senaite.diagnosis`, or none for core.
- **Detection.** The first time a profile is used, sen8r reads the installed add-ons from `@addons`. If the account lacks the rights for that, it probes each add-on's API resource instead; an unknown type returns 404.
- **If an add-on is missing:**
  - getters and creators for its types stop with a clear `sen8r_addon_missing` error naming the add-on and the profile;
  - its workbook sheets are skipped if empty. If they contain rows, those rows are reported as `blocked`, and the rest of the import carries on;
  - extraction leaves out that add-on's columns and says so once. For example, there is no patient sex or date of birth without senaite.patient;
  - `senaite_extract_ast()` and `senaite_extract_isolates()` stop with a clear error.

### 5.4 Create-or-update semantics

These rules were agreed in Q1.

- **Matching.** Each workbook row is matched to an existing object by its natural key, for example a department code, an analysis service keyword or an antibiotic abbreviation.
- **Planning.** The import plan gives every row one action: `create`, `unchanged`, `update`, `invalid` or `blocked`. An `update` lists each changed field with its old and new value.
- **Updating.** With `if_exists = "update"` (the default), fields that differ are updated.
  - A **blank cell leaves the existing value unchanged**; it never clears it.
  - A multi-value cell, such as a contact's departments or a profile's services, replaces the whole set.
  - Natural keys cannot be changed through the workbook; a row with a different key is a new object.
  - Fields marked `updatable = FALSE` are reported, not updated. Service keywords are an example: SENAITE says they must not change.
- **Verification.** Updates are read back and verified exactly like creates, and are never retried.
- **Other modes.** `if_exists = "skip"` and `"error"` remain available.

### 5.5 Conventions and dependencies

- **Tables.** All tables are data.tables built with data.table idioms; no tidyverse packages.
- **Imports:** cli, data.table, httr2, jsonlite, keyring, nanoparquet and openxlsx2. httr is dropped.
  - nanoparquet writes the daily refresh's Parquet files. It is small and has no dependencies.
  - Its files can be read by arrow, DuckDB, Python and Power BI.
- **Suggests:**
  - testthat (3rd edition) and withr;
  - AMR, only for optional organism and antibiotic standardisation;
  - knitr and rmarkdown for the articles.
- **Logging.** `verbose` defaults to `getOption("sen8r.verbose", interactive())`, so scheduled jobs log quietly.
- **Errors** are classed conditions so pipelines can handle them: `sen8r_http_error`, `sen8r_auth_error`, `sen8r_not_found`, `sen8r_validation_error`, `sen8r_verify_error` and `sen8r_addon_missing`.

## 6. Naming conventions and function map

**Rules**

1. Every exported function starts with `senaite_`. Typing `senaite_` then Tab lists everything, and names cannot clash with other packages.
2. After the prefix comes a verb, then the object:

   | Verb | Use |
   |---|---|
   | `get` | Raw API records |
   | `search` | Catalog queries |
   | `extract` | Analysis-ready data.tables |
   | `refresh` | Run the daily refresh and write its outputs |
   | `create`, `update` | One object |
   | `write`, `read`, `check`, `import`, `export` | Workbooks |
   | `set`, `list`, `remove`, `check` | Profiles |
   | `download`, `decode` | Reports and coded results |

3. Objects use the names shown in the SENAITE interface, in snake_case. Getters use the plural (`senaite_get_sample_types()`); creators use the singular (`senaite_create_sample_type()`).
4. Arguments have the same names everywhere: `query`, `page_size`, `complete`, `flatten`, `dry_run`, `if_exists` and `verbose`, with `profile` last.
5. A few single-purpose utilities keep short names: `senaite_flatten()`, `senaite_lookup()`, `senaite_version()` and `senaite_catalogs()`.

**Function map**

| Current | New | Notes |
|---|---|---|
| `senaite_setup()` | `senaite_set_profile()` | Adds `test_instance = FALSE`. Test-data functions refuse any profile not marked as a test instance. |
| — | `senaite_list_profiles()`, `senaite_remove_profile()`, `senaite_check_connection()` | The connection check reports the SENAITE version, user, groups and installed add-ons |
| `get_version()` | `senaite_version()` | |
| `get_senaite_data()` | `senaite_get()` | `type` is required, `limit` becomes `page_size`, and `complete` and `flatten` are added |
| `get_senaite_record()` | `senaite_get_record()` | |
| `get_search()`, `get_catalogs()`, `senaite_get_catalog_indexes()` | `senaite_search()`, `senaite_catalogs()`, `senaite_catalog_indexes()` | Search adds date ranges, multi-value filters and index checks |
| 115 `get_<endpoint>()` | About 45 `senaite_get_<plural>()` | Item types only, e.g. `senaite_get_samples()`, `senaite_get_client_contacts()`, `senaite_get_antibiotics()` |
| `flatten_senaite_output()` | `senaite_flatten()` | Adds date parsing |
| `senaite_lookup()` | `senaite_lookup()` | Unchanged |
| `lookup_senaite_resultoptions()` | `senaite_decode_results()` | Vectorised |
| `download_senaite_report()` | `senaite_download_reports()` | Uses the profile; only accepts URLs under the profile's base URL |
| `post_senaite_data()`, `create_senaite_object()` | `senaite_create()`, `senaite_update()` | `dry_run = TRUE` returns the payload without sending it |
| `senaite_create_body()`, `construct_senaite_url()` | Internal | |
| `create_department()`, `create_labcontact()` | `senaite_create_department()`, `senaite_create_lab_contact()` | Generated from the registry |
| `create_from_rows()`, `labcontact_row_args()` | Internal engine | Users call `senaite_import_workbook()` |

**New function families**

| Family | Functions |
|---|---|
| Workbook | `senaite_write_template()`, `senaite_read_workbook()`, `senaite_check_workbook()`, `senaite_import_workbook()`, `senaite_export_setup()` |
| Creators | `senaite_create_<entity>()` for every registry entity |
| Users | `senaite_create_lab_user()`, which creates the account, sets its groups and links it to a lab contact; `senaite_get_lab_users()` |
| Extraction | `senaite_extract_samples()`, `senaite_extract_results()`, `senaite_extract_patients()`, `senaite_extract_ast()`, `senaite_extract_isolates()`, `senaite_refresh()` |
| Test data | `senaite_create_patient()`, `senaite_create_sample()`, `senaite_do_transition()`, `senaite_set_results()`, `senaite_generate_test_data()` |

## 7. Metadata creation order

The order follows point 12 onwards of the post-installation checklist, with microbiology and AMR added. In the Step column, **U** marks steps that update existing objects and **A** marks steps that need an add-on. Paths are relative to the site root.

| Step | Workbook sheet | Portal type (framework) | Container | Needs | Matched by |
|---|---|---|---|---|---|
| 0 U | Settings (optional) | Site settings in `bika_setup`, `setup` and the Plone registry | — | — | Setting name |
| 1 U | Laboratory | Laboratory (AT, single object) | `bika_setup/laboratory` | — | Only one exists |
| 2 | LabContacts | LabContact (AT) | `bika_setup/bika_labcontacts` | — | Email, else full name |
| 3 | LabUsers | Plone user and groups, linked to a contact | Login details form or plone.restapi | 2 | Username |
| 4 | Departments | Department (DX) | `setup/departments` | 2 (manager required) | Department code |
| 5 U | LabContactDepartments | LabContact | — | 2, 4 | — |
| 6 | Clients | Client (AT) | `clients` | — | Client ID |
| 7 | ClientContacts | Contact (AT) | `clients/<client>` | 6 | Client and email |
| 8 | ContainerTypes | ContainerType (DX) | `setup/containertypes` | — | Title |
| 9 | Preservations | SamplePreservation (DX) | `setup/samplepreservations` | — | Title |
| 10 | Containers | SampleContainer (DX) | `setup/samplecontainers` | 8, 9 | Title |
| 11 | SampleMatrices | SampleMatrix (DX) | `setup/samplematrices` | — | Title |
| 12 | SampleTypes | SampleType (DX) | `setup/sampletypes` | 11 (whether it also needs 8 is unconfirmed) | Title |
| 13 | SamplePoints | SamplePoint (DX) | `setup/samplepoints` | 12 | Title |
| 14 | Manufacturers, Suppliers | Manufacturer, Supplier (DX) | `setup/manufacturers`, `setup/suppliers` | — | Title |
| 15 | Methods | Method (AT) | `methods` | — | Title |
| 16 | InstrumentTypes, InstrumentLocations, Instruments (optional) | DX, DX, AT | `setup/instrumenttypes`, `setup/instrumentlocations`, `bika_setup/bika_instruments` | 14, 15 | Title |
| 17 | AnalysisCategories | AnalysisCategory (DX) | `setup/analysiscategories` | 4 | Title |
| 18 | AnalysisServices and ResultOptions | AnalysisService (AT) | `bika_setup/bika_analysisservices` | 4, 15, 17 | Keyword |
| 19 | Calculations | Calculation (AT) | `bika_setup/bika_calculations` | 18 | Title |
| 20 | Calculated services | AnalysisService (AT) | As step 18 | 19 | Keyword |
| 21 A | AntibioticClasses | AntibioticClass (DX, senaite.abx) | `bika_setup/antibiotic_classes` | — | Title |
| 22 A | Antibiotics | Antibiotic (DX, senaite.abx) | `bika_setup/antibiotics` | 21 | Abbreviation |
| 23 U A | ExtrapolatedAntibiotics | Antibiotic | — | 22 | — |
| 24 A | MicroorganismCategories | MicroorganismCategory (DX, senaite.microorganism) | `bika_setup/microorganism_categories` | — | Title |
| 25 A | Microorganisms | Microorganism (DX, senaite.microorganism) | `bika_setup/microorganisms` | 24 | Title |
| 26 A | BreakpointsTables and Breakpoints | BreakpointsTable (DX, senaite.ast) | `bika_setup/astbreakpoints` | 22, 24 or 25 | Title |
| 27 A | ASTPanels | ASTPanel (DX, senaite.ast) | `bika_setup/astpanels` | 22, 25, 26 | Title |
| 28 U A | AST category and services to department | AnalysisCategory, AnalysisService | — | 4 | — |
| 29 | AnalysisSpecs and SpecRanges | AnalysisSpec (AT) | `bika_setup/bika_analysisspecs` | 12, 18 or 20 | Title |
| 30 | AnalysisProfiles | AnalysisProfile (DX) | `setup/analysisprofiles` | 18 or 20 | Title |
| 31 | SampleTemplates and TemplatePartitions | SampleTemplate (DX) | `setup/sampletemplates` | 9, 10, 12, 13, 18 or 20 | Title |
| 32 | Simple lists (optional) | See below | `setup/...` or `bika_setup/...` | Varies | Title or code |

Step 32 covers SampleCondition, SamplingDeviation, StorageLocation, AttachmentType, BatchLabel, Label, SubGroup, LabProduct, InterpretationTemplate, WorksheetTemplate and ReferenceDefinition. It also covers the senaite.diagnosis types: Disease, EtiologicAgent and Symptom.

**Differences from the checklist**

- **Lab contacts before departments.** A department requires a manager, so contacts come first and are assigned to departments in step 5.
- **Preservations before containers,** because containers reference them.
- **Calculations in the middle of the services.** They come after the plain services they use and before the services they calculate.
- **The AMR block before profiles and templates.** It depends only on departments, so it can come earlier, and microbiology profiles can then include AST services.

**Not covered**

- Dynamic analysis specs, which need a file upload, and report templates stay manual.
- Site settings that are not on the Settings sheet (step 0) stay manual.
- Patients are data, not setup. They are created by the test-data functions (Phase 7), not from the workbook.

## 8. Phased plan

Each phase ends with:

- CI passing on Windows and Linux;
- updated documentation;
- a NEWS entry.

Live tests run locally against the test instance.

### Phase 0 — Safety net

1. Run `devtools::check()` locally on Windows and record the result as a baseline.
2. Set up testthat (3rd edition) with these helpers:

   | Helper | Contents |
   |---|---|
   | `helper-keyring.R` | A fake keyring backend placed in the package's backend cache |
   | `helper-http.R` | Canned responses via `httr2::local_mocked_responses()`, using JSON captured from the test instance with the host name removed |
   | `helper-live.R` | `skip_if_no_live_senaite()`, keyed on `SEN8R_TEST_PROFILE`; `test_prefix()`, which returns names such as `zz-sen8r-test-<timestamp>` |

3. Write characterisation tests for behaviour that carries over:
   - URL and query building;
   - every flatten case;
   - result decoding;
   - profile name and URL validation;
   - pagination;
   - the batch runner that validates every row before writing;
   - mapping a spreadsheet row to lab contact fields.
4. Set up GitHub Actions to run `R CMD check` on windows-latest and ubuntu-latest and report test coverage.
5. Quick fixes:
   - remove the stale `utils` imports;
   - add URL and BugReports to DESCRIPTION;
   - start NEWS.md;
   - replace the README body with a short, accurate version.
6. Start the developer article `vignettes/articles/senaite-api-notes.Rmd` from [Appendix A](#appendix-a-senaite-26-api-notes).

**Done when:** CI passes on both systems and every current export has tests.

### Phase 1 — Write-path spikes on the test instance

**Complete (5 December 2026).** All six spikes ran; the findings are in the developer article's "Write-path spike results" section and summarised in [Phase 1 results](#phase-1-results). The scripts are kept in `dev/spikes/` for reproducibility.

Settle every write question before building the write engine. Spike scripts go in `dev/spikes/`. Results go into the developer article and later into the registry. Test objects use `test_prefix()` names.

1. **Dexterity write matrix.** Pick one DX type for each field kind: text, boolean, number, single reference, multiple references and data grid. For each, try:
   - jsonapi JSON with snake_case keys;
   - JSON with CamelCase setter keys;
   - form encoding;
   - form encoding with `:list` and `:records` keys;
   - plone.restapi `POST <folder>` with `@type`.
2. **Archetypes writes.** JSON with CamelCase keys, including references and record fields: addresses, ResultOptions and ResultsRange.
3. **Updates.**
   - Test jsonapi `POST update/<uid>` for DX and AT types.
   - Check for the reported false "must be unique" errors on Department, Antibiotic and Microorganism.
   - Test plone.restapi `PATCH` as the fallback for DX types.
   - Update the single Laboratory object.
   - Update site settings: `bika_setup` (AT) and `setup` (DX) fields through jsonapi, and Plone registry settings (such as senaite.patient's) through plone.restapi `PATCH @registry`.
4. **Add-on folders.** Create objects by `parent_path` in `bika_setup/antibiotics` and the other add-on folders.
5. **Users.** Compare two routes:
   - **Route A:** plone.restapi `POST @users` and `PATCH @groups/<group>`, then link the contact. Linking is done either by updating `Username` through jsonapi or with the link button on the Login details form.
   - **Route B:** SENAITE's Login details form, which creates the user, assigns groups and links the contact in one step.

   Verify with `GET @users/<username>` and the contact's `Username` field. Afterwards, delete the spike users with `DELETE @users/<username>`.
6. **Pipeline account.** Find the group with the fewest privileges that can still read samples, analyses and patients through the API. Check whether add-on detection works for that account.

**Done when:** every field kind has a verified create and update method, and lab users are either confirmed (with a chosen route) or dropped from scope.

### Phase 2 — Foundation

1. **Request layer** (`R/request.R`, internal). One function built on httr2. It:
   - sets Basic auth from the profile, a timeout and a `sen8r/<version>` user agent;
   - retries GET requests only, after 5xx errors or timeouts, with backoff (it never retries a POST);
   - refuses redirects;
   - recognises an HTML login page instead of failing on it;
   - turns SENAITE's JSON error messages into classed conditions;
   - sends a vector query value as repeated keys.
2. **Profiles.**
   - Functions: `senaite_set_profile()` (adds `test_instance`), `senaite_list_profiles()`, `senaite_remove_profile()` (local credentials only) and `senaite_check_connection()`.
   - The default profile comes from `getOption("sen8r.profile")`, then `SEN8R_PROFILE`, then `"default"`.
   - On Linux, scheduled jobs unlock the file keyring with its passphrase, read from a file that only the job's account can read or from a systemd credential. The file's path is set with `SEN8R_KEYRING_PASSPHRASE_FILE`.
   - OS detection is wrapped in a function so tests can cover both Windows and Linux.
3. **Site and add-on discovery** (`R/site.R`, cached per profile per session). Finds the site root, installed add-ons, catalogs and indexes, and folder paths. This removes every hard-coded `/senaite`.
4. **Readers.**
   - `senaite_get(type, query, complete, children, page_size, flatten)`, with sorted paging and de-duplication by UID.
   - `senaite_get_record()`.
   - `senaite_search()`, with date ranges and mandatory index checks.
   - `senaite_catalogs()`, `senaite_catalog_indexes()` and `senaite_version()`.
5. **Registry v1** (entities, folders, add-ons, keys, dependencies) and the generated getters. Update the generator in `data-raw/`.
6. **Transform.**
   - `senaite_flatten()` converts ISO 8601 dates to POSIXct in UTC.
   - `senaite_lookup()` is unchanged.
   - `senaite_decode_results()` is vectorised.
7. **Reports.** `senaite_download_reports(records_or_urls, dir, overwrite = FALSE)`.
8. **Renames** as set out in [section 6](#6-naming-conventions-and-function-map). NEWS lists them, and the README is rewritten.

**Tests:**

- Mocked tests for the retry rules, redirects, the HTML login page, JSON error messages, repeated keys, paging edge cases, a missing index and a missing add-on.
- Live read tests, which only run when switched on.

**Done when:**

- no hard-coded site paths remain;
- every export follows [section 6](#6-naming-conventions-and-function-map);
- the live read tests pass.

### Phase 3 — Write engine and workbook

This phase is proven on steps 1–5 of [section 7](#7-metadata-creation-order): the laboratory details, lab contacts, lab users, departments and each contact's departments.

1. **Field specs in the registry.** Each field records:
   - its workbook column name;
   - the API keys used to write and to read it;
   - its kind: text, boolean, integer, number, date, choice (with its vocabulary), one or more references (with the target type and the field to match on), address, or child table;
   - whether it is required and whether it can be updated;
   - help text;
   - the write method chosen in Phase 1.
2. **Engine** (internal). For each row it:
   - turns readable references into UIDs. Lookups are cached and case-insensitive; an ambiguous match is an error.
   - finds the existing object by its natural key;
   - decides the action and lists the field differences;
   - creates or updates with one request;
   - reads the object back and compares each field according to its kind;
   - raises `sen8r_verify_error`, carrying the `uid`, on any mismatch.

   The engine works through entities in dependency order.
3. **Public functions:** `senaite_create()`, `senaite_update()`, `senaite_create_lab_contact()`, `senaite_create_department()` and `senaite_create_lab_user()`. All support `dry_run` and verify their writes; the creators also take `if_exists`. `senaite_create_lab_user()` generates a strong random password for each new user and returns it once in the result. The password is never written to the run log.
4. **Workbook** (openxlsx2):
   - `data-raw/build-template.R` generates `inst/extdata/sen8r-setup-template.xlsx` from the registry. It has:
     - one sheet per entity, in creation order;
     - a README sheet;
     - required columns marked;
     - dropdowns built from vocabularies;
     - help comments;
     - a `_meta` sheet recording the template version.
   - `senaite_write_template(path)` copies the template.
   - `senaite_read_workbook(path)` reads every column as text and keeps Excel row numbers.
   - `senaite_check_workbook()` checks the workbook offline and returns a data.table of issues. It checks:
     - required values, types and vocabularies;
     - duplicates and unknown columns;
     - references between sheets;
     - rows that need an add-on the instance lacks.
   - `senaite_import_workbook(wb, sheets, if_exists = "update", dry_run = TRUE)`:
     - plans every row and shows the creates and the field-by-field updates;
     - with `dry_run = FALSE`, applies them in order and stops at the first failure;
     - writes a CSV run log with UIDs;
     - in interactive sessions, asks you to confirm the target URL.

     Re-running resumes where it stopped.
   - `senaite_export_setup(path)` reads an instance's setup into the same workbook format. A configuration can then be backed up, or copied from a test instance to production.
5. **Clean-up.** Fold `create_from_rows()` and `labcontact_row_args()` into the engine, and start the example workbook.

**Tests:**

- payload snapshots for each entity;
- mocked imports covering the plan, updates, a re-run that changes nothing, stop and resume, and a verification failure that carries a UID;
- importing steps 1–5 live twice, where the second run must change nothing;
- exporting and then re-importing, which must report every row as unchanged.

**Done when:** steps 1–5 of the example workbook import, update and re-run cleanly on the test instance.

### Phase 4 — Core metadata

Each group goes through the same routine:

1. confirm its fields on the instance;
2. add the registry entry;
3. generate the creator;
4. add the template sheet and example rows;
5. write unit, mocked and live tests;
6. add a roxygen example;
7. update the developer notes.

The groups are:

1. Clients and client contacts. Each contact is created inside the client named on its row.
2. Container types, preservations, containers.
3. Sample matrices, sample types, sample points, including your geography fields.
4. Manufacturers and suppliers.
5. Methods, then the optional instrument types, instrument locations and instruments.
6. Analysis categories and analysis services, with a ResultOptions child sheet. Calculations go in the middle: plain services first, then calculations, then calculated services.
7. Analysis specifications, with a SpecRanges child sheet.
8. Analysis profiles, and sample templates with a TemplatePartitions child sheet.
9. The optional simple lists (step 32) and the senaite.diagnosis types.
10. The Settings sheet (step 0): a curated list of site settings from checklist steps 9–10, such as self-verification, automatic log-off, ID formats and senaite.patient options.
    - Each setting has a name, a value and a description.
    - A blank value leaves the setting unchanged.

**Done when:** every core sheet imports, updates and re-runs cleanly on the test instance.

### Phase 5 — Microbiology and AMR metadata

Every step checks that its add-on is installed. If it is not, the step is skipped, or blocked with a clear message.

1. **Antibiotic classes and antibiotics.**
   - The 9 classes and 30 antibiotics installed by senaite.abx are matched and left alone unless the workbook changes them.
   - `whonet_code` and `glass_code` columns stay in the workbook only.
   - The default abbreviations are not WHONET codes; penicillin is `P`, not `PEN`. The template recommends WHONET codes for new antibiotics.
2. **Extrapolated antibiotics** (update step 23).
3. **Microorganism categories and microorganisms.** Columns: gram stain and shape (from vocabularies), the GLASS and multi-resistant flags, MRO phenotype, and the mapping columns. An optional helper standardises names with `AMR::as.mo()`.
4. **Breakpoints tables**, with a Breakpoints child sheet. An optional helper drafts rows from `AMR::clinical_breakpoints` for a chosen guideline and year. No breakpoint data is bundled.
5. **AST panels:** method, flags and breakpoints table.
6. **Microbiology services and templates.**
   - Add services for culture, Gram stain and resistance mechanisms, with ResultOptions.
   - Add `senaite_ast_identification` to microbiology profiles and templates.
   - Add a `glass_specimen` column to sample types.
7. **Department links.** Link the AST category and services to the microbiology department (update step 28).

**Done when:** the microbiology section imports cleanly and an AST panel can be applied to a sample in the web interface.

### Phase 6 — End-to-end build

1. Snapshot the test instance in Proxmox after checklist steps 1–11 and installing the add-ons. The API cannot delete objects, so roll back to this snapshot before each full run.
2. Write `dev/e2e-build.R`. It:
   - imports the full example workbook;
   - checks counts and references;
   - re-runs the import, which must change nothing;
   - exports the setup and compares it with the workbook.
3. Document what stays manual.

**Done when:** one function call configures a fresh instance from the example workbook, and the export matches the workbook.

### Phase 7 — Test data

1. **Spikes.**
   - **Patients.** senaite.patient 1.5.0 may not allow creating patients through jsonapi. The fallback is senaite.patient's automatic creation of a patient from a sample with a non-temporary MRN.
   - **Samples.** Create samples with client, contact, sample type, dates, services or templates, and patient fields (`MedicalRecordNumber`, `PatientFullName`, `DateOfBirth`, `Sex`, `Gender`).
   - **Workflow.** Receive, submit and verify. Verifying needs either self-verification switched on or a second user.
   - **Results.** Enter results.
   - **AST.** Set identification results, apply an AST panel through `add_ast_panel` (this needs the CSRF token), then set antibiotic values.
   - **Change dates.** Check whether entering or verifying a result changes the sample's `modified` date.
2. **Functions.**
   - `senaite_create_patient()`, `senaite_create_sample()`, `senaite_do_transition()` and `senaite_set_results()`.
   - `senaite_generate_test_data(n, seed)` creates patients, samples, normal and abnormal results, and microbiology samples with organisms and AST.
   - All refuse any profile not marked `test_instance = TRUE`.
3. **Volumes.**
   - Generate 10,000 samples for the Phase 8 benchmarks: about 100,000 analyses, including a microbiology subset.
   - Extrapolate the timings to the largest expected lab: 100,000 samples a year over five years.
   - Save small synthetic extracts in `inst/extdata/`.

### Phase 8 — Extraction and the daily refresh

See [section 9](#9-data-extraction-and-the-daily-refresh).

1. **Extract functions:**
   - `senaite_extract_samples()`;
   - `senaite_extract_results()`, one row per analysis, joined to sample and patient fields;
   - `senaite_extract_patients()`.

   Each returns a typed data.table with stable column names that joins on UID. They include review states, retests, decoded results and custom fields when present.
2. **Speed.** Read catalog metadata by default and full records only where needed. Benchmarks set the page size and decide whether parallel page requests help.
3. **`senaite_refresh(dir, profile)`** runs the daily full refresh.
   - It writes one Parquet file per table (with nanoparquet), including an extraction timestamp.
   - Each file is written under a temporary name and then renamed.
   - It logs counts and timings.
4. **Scheduling article** for Windows Task Scheduler and Linux cron or systemd, using the keyring profile.

### Phase 9 — AMR outputs

See [section 10](#10-amr-outputs).

1. `senaite_extract_ast()`: one row per sample, organism and antibiotic.
2. `senaite_extract_isolates()`: an isolate line list ready for WHONET/BacLink, including the admission date field (Q6).
3. Validate by importing a line list built from the generated test data into WHONET with BacLink.
4. Later and optional: an experimental `senaite_to_glass()` producing RIS and SAMPLE tables, and the ECDC EARS-Net long format.

### Phase 10 — Documentation and release

1. Final documentation pass ([section 11](#11-testing-and-documentation)), with a pkgdown site deployed by GitHub Actions.
2. Final checks:
   - `R CMD check` passes cleanly on Windows and Linux;
   - test coverage meets a target, for example 80% of the code that does not do HTTP;
   - spelling and URL checks pass.
3. Release:
   - bump the version to 0.1.0 and update NEWS;
   - merge `dev` into `main` and tag the release;
   - optionally publish on r-universe, which provides ready-built Windows binaries.

## 9. Data extraction and the daily refresh

**Decision.** Results matter most, and analyses have no reliable "last modified" index. The default pipeline is therefore a **daily full refresh**.

**Making a full refresh fast**

- **Catalog metadata first.** Samples and analyses are read without `complete=yes`, using the metadata columns listed in [section 4.6](#46-catalog-metadata-new). The server does not have to load each object, so this should be much faster; Phase 8 benchmarks will confirm it.
- **Full records only where needed:**
  - AST analyses, selected with the `getPointOfCapture = "ast"` index, for the values of each antibiotic;
  - patients (a small table), for sex, date of birth and identifiers;
  - sample fields missing from the metadata, such as the planned admission date.
- **Recommendation for senaite.starter.** When you add the admission date field, also add it to `senaite_catalog_sample` as a metadata column and an index. Extraction then stays fast, and you can filter on admission date.
- **Bounded requests.** Large tables are read in windows by `created` date, for example a month at a time. Each request stays small, and a failed run can resume.
- **Tuning.** Benchmarks set the page size and decide whether parallel requests (httr2) help. Parallelism stays low by default to protect the server.

**Performance target**

- **Expected size.** The largest lab registers 10,000–100,000 samples a year. After five years an instance may hold about 500,000 samples and several million analyses.
- **Target.** The nightly refresh should finish within an hour at that size.
- **Fallback.** If the Phase 8 benchmarks show that catalog-metadata mode cannot meet the target, refresh a rolling window every day and rebuild everything weekly. An example window is samples received in the last 12 months.

**Correctness**

- Sorting on a fixed index, and removing duplicate UIDs, guard against records that change during the download.
- Times are converted to UTC, and every table records when it was extracted.
- Cancelled, invalid and retracted records are kept, with their `review_state`. A helper picks the latest valid result for each sample and keyword.
- Outputs are Parquet files, written under a temporary name and then renamed. A failed run never leaves a half-written file.

**Incremental option.** On very large instances, `senaite_extract_samples(since = ...)` can use the sample `modified` index. Analyses can only be filtered by `getResultCaptureDate`. Phase 7 checks whether changing a result updates the sample's `modified` date. This mode stays optional.

**Scheduled jobs**

- **Windows.** Use Task Scheduler, running as the user who saved the profile. Leave "Do not store password" unticked, so the job can read Credential Manager.
- **Linux.** Use cron or a systemd timer. The job unlocks the file keyring with its passphrase. The passphrase is read from a file that only the job's account can read (for example with `chmod 600`), or from a systemd credential.
- **Account.** Use a dedicated SENAITE account with the fewest privileges that can still read the data. Phase 1 finds which group that is.

## 10. AMR outputs

**Isolate line list.** `senaite_extract_isolates()` returns one row per isolate. This is the layout WHONET's BacLink imports; BacLink has had a SENAITE import structure since v22.11.8. The columns are:

- **Patient:** laboratory, patient ID (optionally pseudonymised with a keyed hash), sex, and date of birth or age.
- **Admission and location:** admission date from senaite.starter (`DateOfHospitalisation`), and location (client or sample point). The field name is an argument matched case-insensitively, so the function also works before the field exists (Q6).
- **Specimen:** number, date and type.
- **Organism.**
- **Antibiotics:** for each antibiotic, S/I/R, plus MIC and zone diameter when recorded.
  - If the workbook's mapping columns are supplied, columns are named with WHONET codes, for example `AMP_ND10` for ampicillin (CLSI, disk, 10 µg).
  - Otherwise they are named with the SENAITE abbreviation.

**AST long table.** `senaite_extract_ast()` returns one row per sample, organism and antibiotic. Columns:

- S/I/R, decoded from the stored choice index;
- MIC, zone diameter and disk content;
- breakpoints table;
- reportable and extrapolated flags.

The isolate line list is built from this table.

**Origin.** GLASS counts an isolate as hospital-onset when the patient had been admitted more than two calendar days before the specimen was taken. Once admission dates are recorded, sen8r can add an optional origin column: hospital, community or unknown.

**GLASS directly (later, experimental).** WHO recommends the WHONET/BacLink route, and the current GLASS upload templates are not public. Once the line list is validated in WHONET, a `senaite_to_glass()` can follow. It would produce RIS and SAMPLE tables and apply GLASS de-duplication, age bands and validation.

**Tools and licensing**

- The `AMR` package (GPL-2) is only a suggested dependency, used for optional name and code standardisation.
- None of its code or data is copied into sen8r (MIT).
- Its default `first_isolate()` is not used for GLASS, because its de-duplication rules differ.

## 11. Testing and documentation

**Testing**

| Layer | Runs where | What it covers |
|---|---|---|
| Unit (offline) | CI | Validators, query building, flatten, decode, registry consistency, workbook checks, payloads, update diffs, AST parsing, line list layout |
| Mocked HTTP (offline) | CI | Paging; retry rules (never retry a POST); redirects; HTML login page; 400, 401 and 404 responses; missing index; missing add-on; read-back mismatch carrying a UID; re-runs that change nothing; stop and resume |
| Live (opt-in) | Local, on the LAN | Reads on any instance. Writes use `test_prefix()` names and run only when `SEN8R_TEST_PROFILE` names a profile marked as a test instance. |
| End-to-end | Local, on the test VM | The full example workbook on a fresh snapshot, a re-run, and the export comparison (Phase 6) |

Registry consistency means: specs are well formed, dependencies have no cycles, and the order matches [section 7](#7-metadata-creation-order).

**Testing rules**

- Every bug fix gets a test.
- Every entity gets:
  - a payload snapshot;
  - an update-diff test;
  - a verification-mismatch test;
  - a test that a re-run changes nothing.
- Credential tests use the fake keyring, with the operating system mocked so the Windows and Linux paths both run on every CI runner.

**Documentation**

- **README:** what sen8r does, how to install it from GitHub, a five-minute start (set a profile, check the connection, get data, flatten), and links to the articles.
- **README from-scratch walkthrough (explicit deliverable):** a complete, ordered walkthrough of setting up a **blank** SENAITE instance with the package, from installation to a verified, populated instance. It must mark every **manual step** (things the API cannot do). Built up as the capability lands (Phase 3), finalised in Phase 10. Outline:
  1. *Prerequisites (manual):* install SENAITE + the add-ons (senaite.patient, ast, abx, microorganism, diagnosis) and create the Zope admin account — instance/buildout setup, not API.
  2. *Connect:* `senaite_set_profile()`, `senaite_check_connection()` (version, user, add-ons).
  3. *Template:* `senaite_write_template()`; fill the workbook (the example workbook is the fictional lab, D22).
  4. *Check & dry run:* `senaite_check_workbook()`, `senaite_import_workbook(dry_run = TRUE)`.
  5. *Import:* `senaite_import_workbook(dry_run = FALSE)` in dependency order, with read-back verification; re-run to resume.
  6. *Users:* `senaite_create_lab_user()` (initial passwords shown once).
  7. *Manual steps to flag:* site settings not writable via the API; dynamic analysis specs (file upload) and report templates; AST panel application to samples (`add_ast_panel` browser view, Phase 7); anything the Phase 1 spikes found unwritable.
  8. *Verify:* `senaite_export_setup()` and compare with the workbook.
- **Articles.** Code is shown but not run, so the site builds without a server.
  1. *Get started:* profiles on Windows and Linux, checking the connection, first queries.
  2. *Daily extraction pipelines:* extract functions, filters, the daily refresh to Parquet files, scheduling.
  3. *Setting up a laboratory from a workbook:* template, check, dry run, import, updates, resume, export, creation order.
  4. *Microbiology and AMR:* AST setup, AST extraction, the isolate line list and WHONET.
  5. *Test data on a test instance.*
  6. *Developer notes:* the registry, adding an entity, API quirks and spike results.
- **Reference.** A pkgdown site grouped by family: profiles; reading; extracting; creating and updating; workbook; users; AMR outputs; test data; utilities.
  - Every export has examples.
  - Offline functions run on the bundled example files.
  - Calls to a server are wrapped in `\dontrun{}`.

## 12. Open questions

Every question has been answered.

| # | Question | Your answer |
|---|---|---|
| Q1 | When a workbook row differs from the existing object, what should the import do? | Update the object to match the workbook; blank cells leave existing values unchanged |
| Q2 | How should scheduled jobs on Linux unlock the encrypted file keyring? | Read the keyring passphrase from a file that only the job's account can read, or from a systemd credential |
| Q3 | How should initial passwords for new lab users be set? | Generate a strong random password for each user, shown once in the import result |
| Q4 | Should sen8r also support senaite.diagnosis (Disease, Etiologic agent, Symptom)? | Yes, as optional sheets |
| Q5 | Which SENAITE versions must be supported? | 2.6 now, with the registry ready for 2.7 |
| Q6 | What will the admission date field be called, and is there an inpatient/outpatient or ward field? | **`DateOfHospitalisation`** (case to be confirmed; the extraction matches it case-insensitively). Also add the field to `senaite_catalog_sample` as a metadata column. An inpatient/outpatient or ward field is not decided; the line list uses the sample point as the location. |
| Q7 | Where should the daily refresh write its output? | Parquet files (written with nanoparquet) |
| Q8 | Roughly how many samples per year will the largest lab register? | 10,000 to 100,000 |
| Q9 | Should the example workbook describe a fictional lab or an anonymised real one? | Fictional |
| Q10 | Should there be an optional Settings sheet for site settings (checklist steps 9–10)? | Yes |
| Q11 | Should `senaite_export_setup()` be added? | Yes |
| Q12 | What does senaite.starter change about users or logins? | Nothing |

## 13. Risks

| Risk | Mitigation |
|---|---|
| jsonapi 2.6 can silently skip Dexterity field writes | The Phase 1 write matrix; verify every write; use plone.restapi for DX types if needed |
| Updates may raise false "must be unique" errors for Department, Antibiotic, Microorganism and Patient | Tested in Phase 1, with plone.restapi `PATCH` as the fallback |
| The Login details form and `add_ast_panel` are browser views. They need CSRF tokens and may change between versions. | Keep them in one module and cover them with live tests. Fall back to plone.restapi for users, or to AST results entered by hand. |
| senaite.patient 1.5.0 may not allow creating patients through jsonapi | Phase 7 spike; fall back to automatic creation from samples |
| The daily full refresh may not finish overnight at 100,000 samples a year | Read catalog metadata and request in date windows. Benchmark against a one-hour target, falling back to a daily rolling window plus a weekly full rebuild. |
| SENAITE 2.7 moves more types to Dexterity | Version-specific registry overrides; the version is detected at run time |
| The API cannot delete, so tests leave objects behind | Prefixed test names; Proxmox snapshots for end-to-end runs |
| GLASS upload templates are not public | WHONET/BacLink line list first; GLASS output later and experimental |
| Licensing | AMR only as a suggested package; check CLSI and EUCAST terms before shipping breakpoints |
| Some site settings may not be writable through the API | Phase 1 spike; any that cannot be written are documented as manual steps |

## Appendix A: SENAITE 2.6 API notes

These notes moved into the developer article [`vignettes/articles/senaite-api-notes.Rmd`](vignettes/articles/senaite-api-notes.Rmd) in Phase 0. The article is now the maintained copy, and Phase 1 adds the spike results to it.

## Appendix B: Sources

- Post-installation checklist: <https://prcleary.github.io/notes/senaite/post-installation-checklist-for-senaite>
- SENAITE source (<https://github.com/senaite>) at the tags matching 2.6.0:
  - senaite.core v2.6.0
  - senaite.jsonapi 2.6.0
  - senaite.ast v1.2.0
  - senaite.abx v1.3.0
  - senaite.microorganism v1.2.0
  - senaite.patient v1.5.0
- senaite.jsonapi documentation: <https://senaitejsonapi.readthedocs.io/>
- plone.restapi documentation: <https://plonerestapi.readthedocs.io/>
- WHO GLASS manual (2023): <https://www.who.int/publications/i/item/9789240076600>
- WHO GLASS report (2025): <https://www.who.int/publications/i/item/9789240116337>
- WHONET release notes: <https://whonet.org/WHONET-ReleaseNotes.html>
- BacLink guide to exporting from a LIS: <https://whonet.org/WebDocs/BacLink.4_Data_exports_Exporting_data_from_Laboratory_information_systems.pdf>
- AMR for R: <https://cran.r-project.org/package=AMR>
- httr2: <https://httr2.r-lib.org/>
- nanoparquet: <https://nanoparquet.r-lib.org/>
- openxlsx2: <https://janmarvin.github.io/openxlsx2/>
- rOpenSci package guide (naming): <https://devguide.ropensci.org/pkg_building.html>

