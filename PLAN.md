# sen8r: development plan

**Aim.** Make sen8r able to set up a *working* SENAITE 2.6 instance with
as few manual steps as possible. Every manual step that remains must
have proven evidence. The package structure, development process and
documentation also need to stay tidy: the README goes back to basics,
and eight vignettes walk users through every function and every manual
step.

This is the working roadmap. The phase-by-phase history and the raw API
evidence are in [NEWS.md](https://prcleary.github.io/sen8r/NEWS.md) and
the developer article
[`vignettes/articles/senaite-api-notes.Rmd`](https://prcleary.github.io/sen8r/vignettes/articles/senaite-api-notes.Rmd).
The development loop, live tests and generated files are in
[CONTRIBUTING.md](https://prcleary.github.io/sen8r/CONTRIBUTING.md).

## Status

Version 0.1.0 (first release, tagged `v0.1.0`), tested with SENAITE
2.6.0. Phases 0–22 are complete.

| Phase | Status | Notes |
|----|----|----|
| 0\. Safety net | Complete | CI on Windows and Linux; fixtures; baseline check. |
| 1\. Write-path spikes | Complete | Every field kind has a verified create and update route. |
| 2\. Foundation | Complete | httr2 request layer, profiles, readers, registry, getters. |
| 3\. Write engine and workbook | Complete | Create-or-update engine, verification, workbook round trip. |
| 4\. Core metadata | Complete | Core setup types and child tables. Calculation is UI-only. |
| 5\. Microbiology and AMR metadata | Complete | Antibiotics, organisms, breakpoints, AST panels, settings. |
| 6\. End-to-end build | Complete | Example workbook imports, re-runs unchanged, exports equal. |
| 7\. Test data | Complete | Patients, samples, transitions, results, seeded generator. |
| 8\. Extraction and refresh | Complete | Samples, results, patients, atomic Parquet/CSV refresh. |
| 9\. AMR outputs | Complete | AST long table and WHONET/BacLink isolate line list. |
| 10\. Documentation and release | Complete | README, pkgdown, version 0.1.0, legacy helpers internal. |
| 11\. Write-coverage check | Complete | From-scratch import is largely automatable; gaps documented. |
| 12\. senaite.starter | Optional | Not required; only low-volume items remain. |
| 13\. Registry and engine | Complete | Proven service fields, qualified settings, title-keyed specs. Dynamic specs stay manual. |
| 14\. Structure and process | Complete | One file per topic, `utils.R`, CONTRIBUTING, README and NEWS tidy. |
| 15\. Help files | Complete | Every export documented; the generated type guide is done. |
| 16\. README and vignettes | Complete | Eight guides built; README back to basics. |
| 17\. Acceptance | Complete | Clean-instance import, idempotent re-run, export compare and round trip pass. |
| 18\. Safety guards and messages | Complete | List settings refused; manual-step notices; ignored-field warnings. |
| 19\. Complete metadata coverage | Complete | Every Web-UI metadata field writable or documented manual with evidence. Live-verified on 2.6.0: audit re-run (321 fields, 37 manual, all explained), example import → re-run all `unchanged` → export compare passes. New engine: `decimal` kind and `read_via_restapi` read-back. |
| 20\. Comprehensive export | Complete | Every scalar setting exported (qualified name); robust registry lister; denylist; list/dict to \_meta; manual steps messaged on write/import/export. Blank-target migration verified live: source → blank import → re-run all unchanged → target export → compare 0 differences. |
| 21\. Rich training workbook | Complete | Shipped example enriched from the AIMS-AJK legacy export: full active lab, GLASS-8 + CLSI breakpoints + AST panels, WHONET codes, LOINC mapping file + embedded codes. Live-verified: import → re-run all 744 rows unchanged → export compare 0 differences. |
| 22\. Documentation completion | Complete | Every guide/help page reviewed; generator code hidden; worked data.table bulk examples added; examples aligned with the shipped lab; article records Phase 21. Check clean. |

## Next roadmap (Phases 18–22)

The four steps are sequential in intent (each depends on the one
before), but 19 and 20 can run partly in parallel. Each phase keeps the
package’s rule: a manual remainder is acceptable only with live
evidence, and every write is read back.

**Cross-cutting rule (all phases): every manual step is messaged, not
just documented.** Whatever route the user takes — an individual
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
/
[`senaite_update()`](https://prcleary.github.io/sen8r/reference/senaite_update.md)
/ convenience creator, a workbook import, or an export for migration —
the manual steps that remain for what they just did must be spelled out
in a message to the R user at that moment, as well as living in the
guides. The single source of truth is `manual_step_notes()` in
`R/utils.R`; the write, import and export paths all read from it so the
messages and the documentation cannot drift. A manual step that is only
in a vignette, with no runtime message, is a gap.

### Phase 18 – Safety guards and manual-step messages. Complete.

- The Settings sheet refuses a list/dict-valued setting before writing
  (a text cell has no list form; SENAITE used to store it as a
  one-element list). Verified live on 2.6.0: `bika_setup:Workdays` is
  refused and keeps its seven values. Tests cover the refusal in a dry
  run and a live run.
- A successful live write announces the manual steps that remain for its
  type (Laboratory Supervisor, SamplePoint sample types, applying an AST
  panel to a sample), once per type per import. Unknown value names are
  reported as ignored instead of being dropped silently. Generated
  passwords are flagged as shown once.

### Phase 19 – Complete metadata coverage (step i)

**Goal:** every field the SENAITE Web UI exposes for metadata creation
is either writable by sen8r (and documented) or explicitly documented as
not writable, with evidence.

1.  **Audit, automated.** `dev/audit-field-coverage.R` (done) reads each
    writable type’s edit form from a test instance, extracts its
    field/widget names, and compares them with
    [`senaite_fields()`](https://prcleary.github.io/sen8r/reference/senaite_fields.md)
    plus the expanded address/duration/child columns. Output:
    `dev/spikes/results/field-coverage.csv` (git-ignored), one row per
    form field with `covered`, `covered (subfield)` or `MISSING`. First
    run on SENAITE 2.6.0: 42 types audited, 354 form fields, 159 not
    covered. The meaningful gaps, grouped for triage:
    - accounting and addresses: `client` (bank/account fields, billing
      address, discounts, decimal marks), `contact` (salutation, middle
      names, department, phones, addresses), `laboratory` (tax, fax,
      billing, bank, accreditation block), `supplier` (tax, bank,
      IBAN/SWIFT), `labproduct` (volume, unit, VAT);
    - methods and instruments: `method` (method ID, accredited,
      instructions, document, instruments, calculations), `instrument`
      (asset/serial/model, data interfaces, procedures, installation),
      `worksheettemplate` (restrict-to-method, instrument, layout,
      services);
    - sample metadata: `sampletype` (description, retention period,
      admitted sticker templates), `samplepoint` (description, location,
      elevation, sampling frequency), `sampletemplate` (sample
      point/type, composite, sampling required, partitions),
      `storagelocation` (site/location/shelf);
    - profiles and lists: `analysisprofile` (price/VAT fields, sample
      types), `interpretationtemplate` (analysis templates, sample
      types), `referencedefinition`,
      `astpanel`/`analysisspec`/`analysiscategory` descriptions,
      `labcontact` default department. The audit polish is done:
      grid-cell names (`0`…, `AA`, `TT`, `count`) and `:record:<type>`
      subfield inputs are dropped as noise (321 form fields remain of
      the original 354), a client’s `Name` counts as its covered `title`
      getter, and `calculation` is no longer listed as writable (it has
      no write spec - see below).
2.  **Triage and batches.** Probe each meaningful gap for create and
    update, then implement in reviewable batches (accounting/identity,
    methods and instruments, sample metadata) with live read-back proof,
    or record the exact error as a manual step.
    - ✅ Batch 1 (identity): `client` accounting/bank fields, billing
      address, discounts and decimal marks; `contact` salutation, middle
      names, department, fax/home/mobile phones and both addresses;
      `analysiscategory` comments. Verified live by creating probe
      objects (every field read back) and deactivating them.
      `client.name` was removed: it is a getter that returns the title,
      so writing it had no effect (the title names a client).
    - ✅ Batches (live-verified read-backs, December 2026): `method`
      metadata, `labproduct` fields, the `supplier` fields that persist,
      `storagelocation` hierarchy, `samplepoint`/`sampletype`
      descriptions, `instrument` descriptive fields, and
      `interpretationtemplate`/`ARTemplate` documented as manual (see
      below).
    - ✅ Final batches (live-verified on 2.6.0, December 2026):
      `laboratory` accreditation/accounting block (tax, fax, billing
      address, bank details, confidence, accredited flag, accreditation
      body/standard/reference/page header); `sampletemplate` sample
      point/type, composite and sampling-required; `analysisprofile`
      commercial ID, profile price/VAT and sample types;
      `worksheettemplate` restrict-to-method and preferred instrument
      (via restapi, like a sample type’s matrix); `referencedefinition`
      blank/hazardous flags and the `ReferenceResults` grid;
      `labcontact` default department (must be among its departments; on
      the LabContactDepartments sheet); `sampletype` container type;
      `samplecontainer`/`analysisspec`/`astpanel` descriptions;
      `symptom` gender and severity-levels flag. Template, example
      workbook and type guide regenerated. The live run drove three
      engine additions:
      - a `decimal` field kind: an analysis profile’s price/VAT are zope
        `Decimal` fields that reject a JSON number (“Object is of wrong
        type”) but accept a numeric string;
      - a `read_via_restapi` flag: those Decimal fields and the
        profile’s `sample_types` reference are invisible to the jsonapi
        serializer (read back as NULL), so the engine merges their
        restapi values before diffing and verifying (and the export
        merges them too). Without this the fields would look eternally
        unsaved — or, worse, already-correct;
      - `uid_to_readable()` now resolves a spec-less reference target
        (e.g. `calculation`) on its match column, so exporting a
        method’s calculation links no longer errors.
    - The sample-type **sticker-template defaults**
      (`admitted_sticker_templates`, a one-row datagrid with a Set
      subfield) do **not** save through the API (probed live: jsonapi
      create/update silently drop it; restapi PATCH answers 400 “Object
      is of wrong type” for list, string and set-object encodings).
      Removed from the registry; a documented web-UI step.
    - `calculation` writability resolved: the write spec is removed (a
      calculation cannot be created through the API - `setFormula()`
      duplicate-kwarg), so `senaite_types(writable_only = TRUE)` and the
      audit no longer list it as writable. It stays resolvable as a
      reference target by title (`resolve_ref()` matches spec-less
      targets on the match column), so a method’s `calculations` column
      still links existing calculations.
    - `ARTemplate` (referenced by an interpretation template): its
      endpoint is empty and there is no container for it on 2.6.0
      (probed), so it is a legacy type sen8r does not model; the
      reference stays a web-UI step.
    - Remaining manual fields (37 of the polished audit’s 321 rows; each
      has evidence in the registry comment and the API notes):
      Laboratory Supervisor + accreditation logo; Supplier’s 12
      tax/phone/e-mail/bank/ address fields (probed: do not persist);
      SamplePoint sample-types, elevation, sampling frequency, GPS
      location, attachment file; SampleType retention period (DX
      timedelta with a setup default; the same dict form was refused for
      a sample point), `process_time` (absent from the 2.6.0 core schema
      — an add-on field on the audited instance) and the
      sticker-template datagrid (probed: dropped by jsonapi, 400 from
      restapi); WorksheetTemplate layout grid + services; Method
      instruments picklist + document file; Instrument methods/data
      interfaces/result-files grid/photo/certificate; AnalysisService
      Calculation link; InterpretationTemplate links; LabContact
      signature image.
3.  **Wire the automatable ones.** For each: registry spec (kind,
    transport flags, help), workbook column or child sheet, example row
    in `R/example.R`, a fake-server test plus a live read-back proof,
    regenerated template and example, and the generated type guide.
    Manual items go into the setup guide’s checklist and the API notes.
4.  **Acceptance:** the audit table has no unexplained row; every
    *manual* row cites evidence and a UI instruction; the full import →
    re-run → export compare passes on a snapshot instance; suite and
    check are clean. **Status: passed live on 2.6.0 (December 2026).**
    `dev/audit-field-coverage.R` re-run: 42 types, 321 form fields, 37
    not covered — exactly the documented manual fields above.
    `dev/e2e-build.R`: offline check OK (54 sheets, 116 rows), live
    import applied the new fields, the re-run reported all 98 rows
    `unchanged`, and the export compare reported zero differences. Suite
    and `R CMD check` clean. One operational note: fetching an object’s
    `/edit` form (as the audit does) makes Plone lock it, and a locked
    object refuses API writes with HTTP 403 “Resource is locked”; unlock
    with `DELETE <object-url>/@lock` (locks also expire on their own).

### Phase 20 – Comprehensive export for a blank instance (step ii). Complete.

**Goal:** one call exports everything accessible from an existing
instance in a workbook that can populate a blank instance.

**Live inventory (2.6.0, December 2026).** `GET @registry` pages 25 at a
time over 1904 records; a page 500s if it contains a record whose value
is not JSON serializable (the `plone.bundles/*.last_compilation`
datetimes, 14 such keys). Read one key at a time (`b_size=1`) to isolate
and skip a bad key. Of the 1890 readable records: 756 non-null scalars,
262 lists, 6 dicts, 866 null (unset). Most scalars are Plone
system/resource-registry noise; the meaningful config is the 29
`senaite.*` scalars plus a handful of `plone.*` site settings.
`bika_setup` has ~63 scalar settings and `setup` ~20 (each also carries
object metadata — UID/created/modified/id — that is not a setting).

1.  **Inventory the sources.** Registry types and child tables (already
    exported), curated Settings (already), `bika_setup`/`setup` scalars,
    and registry scalars. ✅ Done live (above).
2.  **Extend `senaite_export_setup(complete = TRUE)`** (keep the current
    default): export every scalar setting with its qualified name, plus
    a documented denylist of per-instance/volatile keys (IDs,
    timestamps, installation keys) and Plone system/generated namespaces
    in `_meta`. A *list/dict*-valued setting cannot be re-imported: skip
    it from the sheet and record it in `_meta` (and message it), never
    write it as text. ✅ Done (`enumerate_settings()`); the export also
    drops deactivated objects so an inactive duplicate cannot collide
    with the active natural key.
3.  **Robust registry listing.** `GET @registry` fails on a page
    containing a non-serializable value; the lister pages, and on a
    failed page bisects down to single keys, skipping the bad ones and
    still yielding every other key. ✅ Done
    (`plone_registry_records()`): 1890 of 1904 records in ~4s, 14
    skipped.
4.  **Round-trip acceptance:** export A → check → import into a
    snapshot-blank B → export B → compare A with B after normalisation
    (ignore `_meta`, UIDs, server-assigned ids). Add a migration section
    to the setup guide. ✅ **Passed live on a real blank second instance
    (2.6.0).** Single-instance round-trip: the complete export passes
    the offline check (0 issues), its settings re-import all
    `unchanged`, and a re-export matches it exactly. Blank-target
    migration: source complete export → import into the blank instance →
    re-run all 325 rows `unchanged` → target complete export →
    [`senaite_compare_workbooks()`](https://prcleary.github.io/sen8r/reference/senaite_compare_workbooks.md)
    reports **0 differences**. Migration section added to the setup
    guide. Four round-trip bugs found and fixed: a numeric-looking text
    setting is no longer coerced to a number; trimmed text compares
    equal; the import respects a sheet’s `drop` list (a complete
    export’s LabContacts `departments` no longer resolves before
    Departments exist); and the ID server’s volatile counters
    (`IDServerValues`) are denylisted.
5.  **Manual-step messages (cross-cutting rule).** Expand
    `manual_step_notes()` to every documented manual field per type, and
    message them on individual writes, on import (once per type written)
    and on a complete export (what will not transfer and must be set by
    hand on the target). List/dict settings are messaged as web-UI steps
    on export. ✅ Done.

### Phase 21 – Rich training workbook (step iii). Complete.

**Decisions (24 December, user).** Enrich the **shipped example itself**
(not a separate training workbook); keep **all active services** (the
full lab); LOINC via a **mapping file plus the code embedded in a text
field**. Source: the AIMS-AJK legacy export (`~/Inbox/metadata.xlsx`, an
older `senaite_get(complete = TRUE)` API dump: raw field names,
`.uid`/`.url` reference expansions, `➕` multi-values; Nextcloud sync
moved the original to Trash — the intact copy is
`/tmp/opencode/metadata-uploaded.xlsx`).

1.  **Rationalise.** ✅ `data-raw/build-example-lab.R` converts the dump
    to the readable workbook format: UID → title/keyword/e-mail, `➕` →
    `;`, child tables expanded from the parallel arrays (ResultOptions,
    UnitChoices, SpecRanges, profile services, template
    services/partitions). Kept: 180 active lab services, 86 categories,
    7 departments, 16 sample types, 30 methods (25 + 5 curated AST
    methods), 19 specs, 56 profiles (7 missing profile keys derived from
    titles; client links dropped — the export carries no clients), 69
    templates, 30 antibiotics. Dropped: 16 inactive services, the 8
    `senaite_ast_*` add-on services (the add-on creates them on the
    target), inactive profiles/specs/templates, volatile/site-specific
    settings (ID server, workdays, stickers, layout, country/currency).
    People and the institution are pseudonymised deterministically
    (roles and department assignments kept); the “Imienem” typo is
    corrected; antibiotic abbreviations become WHONET codes.
2.  **AMR depth.** ✅ All eight WHO GLASS surveillance pathogens (glass
    = TRUE) plus P. aeruginosa and the two enterococci (BPPL, glass =
    FALSE); separate Pseudomonas/Acinetobacter categories so each group
    carries its own CLSI M100 training-subset breakpoints (84 rows, 7
    tables; S/R only, edition and verify-before-clinical-use noted) and
    a matching AST panel per group.
3.  **LOINC.** ✅ `inst/extdata/loinc-mapping.csv` (74 mappings: keyword
    → LOINC code, long common name, canonical UCUM unit; partial
    training subset, verify-before-clinical-use documented). Mapped
    services carry `... | LOINC: <code>` at the end of the description —
    a documented convention, not a SENAITE field.
4.  **Ship and test.** ✅ The example data ships as one CSV per sheet
    under `inst/extdata/example-lab/` (55 sheets);
    [`senaite_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_example_workbook.md)
    reads them; `dev/regenerate-example-workbook.R` writes the shipped
    `example-setup.xlsx`. New `tests/testthat/test-example-lab.R` pins
    the invariants (example ↔︎ shipped file equality, full active lab,
    GLASS-8, WHONET codes, breakpoint/panel resolution, LOINC
    convention, pseudonymisation). The type guide shows the first two
    rows per sheet (child tables: six) and generates its nested-call
    example from the data. The test-data generator falls back to the
    instance’s microbiology/culture services when
    `gram_stain`/`colony_count` are absent. Offline check: 0 issues;
    suite and `R CMD check` (with vignettes) clean. **Acceptance: passed
    live on `blank69` (2.6.0).** Import applied the full example (744
    parent rows), the re-run reported all 744 `unchanged`, and the
    export compare reported 0 differences. The instance already held the
    Phase 20 migration content, so the run exercised upsert over
    existing objects; the old example’s `Stool/STL` sample type was
    deactivated first (it shared the title of the AIMS `Stool/STOOL`,
    and sample types are keyed by prefix). Three engine/data findings
    came out of the live run: reference resolution now prefers the
    active object over an inactive title duplicate; the laboratory
    address `country` part is omitted from writes (HTTP 500, a
    documented web-UI step); and the breakpoints datagrid requires every
    subfield — MIC-only agents carry `0` in the disk fields, and the
    oxacillin disk screen for S. pneumoniae is documented in the table
    description rather than as a row with empty MICs.

### Phase 22 – Documentation completion (step iv). Complete.

1.  **Sweep for artefacts.** ✅ The setup guide’s two registry-reference
    chunks were rendering their generator code (`vapply` loops) to the
    reader — now `echo = FALSE`. The type guide’s internals live only in
    hidden knit-time generator chunks (the documented mechanism); no
    `sen8r:::` call appears in any rendered guide or help example
    (verified on the built HTML).
2.  **Worked data.table examples.** ✅ The day-to-day guide gained “Add
    many services from a CSV”: `fread()` → per-row dry-run plan → apply
    with [`tryCatch()`](https://rdrr.io/r/base/conditions.html)
    collecting failures, and the idempotence note. The workbook guide
    gained “Fill a sheet from a CSV” (replace a sheet, add `.row`,
    check, dry-run, import). Both cross-reference each other.
3.  **Review every guide.** ✅ README, all eight guides and the
    API-notes article reviewed against behaviour. Examples now use the
    shipped example laboratory’s real entities (Cystatin C in Renal
    Function Tests / Chemical Pathology; `micro` department; renal
    profile; urine-microscopy template; Whole blood + haematology
    test-data workflow), so they run as-is against an instance imported
    from the example. The API-notes vignette gained the
    breakpoints-datagrid and laboratory-country quirks; the workbook
    guide’s matching caveats cover reference resolution’s active
    preference; the article’s stale `senaite_setup()`/“live tests only
    read” details are corrected and its generated-code inventory
    includes the example generator.
4.  **Acceptance.** ✅ No internal-only call in user-facing
    documentation; all guides re-build under `R CMD check` (Status OK);
    suite 1431 expectations, 0 failures. A final reader pass by the
    maintainer is the remaining human step.

**Inputs received (24 December).** The instance to export for the
training workbook: the AIMS-AJK legacy upload (Phase 21); the blank
acceptance instance: `http://192.168.1.69:8080/senaite` (profile
`blank69`). LOINC lives in the mapping file **and** as an embedded code
in the service description; the rich lab **replaces** the small
example’s content (one shipped example).

## What the evidence says about the remaining manual steps

Phase 11 ran `dev/probe-write-coverage.R` against a fresh instance
(SENAITE 2.6.0; add-ons patient/ast/abx/microorganism/diagnosis; no
senaite.starter). The full table and messages are in the “Write-coverage
evidence (Phase 11)” section of the API-notes vignette.

| Item | Evidence | Outcome |
|----|----|----|
| Fields missing from the registry | A batch of service fields saves on create and update | **Automatable** (done in Phase 13) |
| Site settings beyond the curated ones | `bika_setup`/`setup`/`@registry` PATCH | **Automatable**: `<target>:<key>` settings |
| Laboratory and Client addresses | Client JSON + form `:record`; Laboratory restapi PATCH | **Automatable** |
| Laboratory Supervisor | restapi PATCH accepted but not saved | **Manual**: one field, one object |
| SampleType matrix | restapi POST with `process_time` as integer seconds | **Automatable** |
| SamplePoint sample types | Dropped by every route tried | **Manual**: optional filter |
| Dynamic analysis specs, report-template choice | Not writable through the API | **Manual**: file upload / UI |
| More than one spec per sample type | sen8r keyed specs by sample type | **Automatable**: keyed by title (done) |
| Analysis service Department | Works on sen8r-created services; 401 on add-on AST services | **Automatable** for new services; AST edit is manual |
| Analysis profile analyses | jsonapi JSON update `services=[{uid,hidden}]` | **Automatable** |
| Calculations | jsonapi `setFormula()` duplicate kwarg; restapi validator reads form | **Manual**: advanced/optional; senaite.starter if needed |
| Sample-template partition references | restapi create empty, then jsonapi JSON update | **Automatable** (done) |
| Add-ons, report templates, schema additions | Server-side by nature | **Manual deployment step** |

**Verdict: a fully automated spreadsheet import is tenable.** Every
high-volume operation is automatable. What remains is low volume or
optional: the laboratory supervisor, sample-point sample types, editing
the eight add-on-created AST services, and calculations/report
templates/dynamic specs. These are a short, clearly marked checklist in
the setup guide, not a barrier to the spreadsheet approach.

## Decisions

1.  **Fallback route.** Where both JSON APIs fail, fix it server-side in
    **senaite.starter** (a small adapter or `@@API` route,
    version-guarded and detected by sen8r). Scripted web-form posts are
    a stopgap only.
2.  **Probe objects.** Probe runs may create clearly named `zz-probe-*`
    objects on a disposable instance. Take a snapshot first and roll
    back before the from-scratch acceptance run (Phase 17).
3.  **Legacy converter.** The AIMS-AJK export converter is the exported,
    generic
    [`senaite_convert_legacy_export()`](https://prcleary.github.io/sen8r/reference/senaite_convert_legacy_export.md).
4.  **Documentation format.** Real package vignettes (available offline
    with [`vignette()`](https://rdrr.io/r/utils/vignette.html)), code
    not run during `R CMD check`, also published on pkgdown.
5.  **Convenience creators.**
    [`senaite_create_lab_contact()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_contact.md)
    and
    [`senaite_create_department()`](https://prcleary.github.io/sen8r/reference/senaite_create_department.md)
    are kept: they are tested, documented and convenient for a
    one-object task, while
    [`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
    covers the same types from the registry. The two low-level legacy
    helpers
    ([`create_senaite_object()`](https://prcleary.github.io/sen8r/reference/create_senaite_object.md),
    [`post_senaite_data()`](https://prcleary.github.io/sen8r/reference/post_senaite_data.md))
    are internal.
6.  **Confirmed direction (7 December, user).** The remaining manual
    steps are acceptable (calculations are low-volume). **Keep the focus
    on automation.** A spreadsheet-based setup is tenable: one vignette
    covers setup from a spreadsheet with the short checklist. Because
    the initial import is rarely the end of the story, the emphasis for
    the rest of the documentation is **comprehensive coverage of every
    function, richly illustrated with realistic examples**.
7.  **SENAITE version targeting (24 December, user).** Each sen8r
    release targets a specific SENAITE version and is tagged to show it.
    This release targets **SENAITE 2.6.0**, recorded in `DESCRIPTION`
    (`Config/sen8r/senaite-version`) and exposed by
    [`senaite_target_version()`](https://prcleary.github.io/sen8r/reference/senaite_target_version.md);
    [`senaite_check_connection()`](https://prcleary.github.io/sen8r/reference/senaite_check_connection.md)
    reports the instance version and whether it matches. SENAITE is a
    work in progress, so later sen8r releases will target later SENAITE
    versions — the marker is bumped and the write routes / field
    coverage re-verified per release. The release tag (a user step, like
    merging to `main`) should name the sen8r version and note the
    SENAITE version it targets.

## Phases 11–17

### Phase 11 – Live write-coverage check (gate). Complete.

Ran on the fresh instance; evidence is in the API-notes vignette and
`dev/probe-write-coverage.R`. Go/no-go: a from-scratch import is largely
automatable; the narrow gaps are documented above and in the setup
guide.

### Phase 12 – senaite.starter support (optional, low priority)

Phase 11 showed the only blocked items are low-volume or optional. The
user accepts the short manual checklist, so a server-side fix is **not
required**. Revisit only if a lab needs many custom calculations. If
pursued, add the smallest server-side fixes (a calculation’s formula, an
AST service’s Department) with the right permission and validators;
sen8r detects the add-on with `senaite_has_addon("senaite.starter")` and
falls back to instructions. Purely server-side steps (add-ons,
report-template files, schema additions such as `glass_specimen`) stay
deployment steps.

### Phase 13 – Registry and engine completion. Complete.

- [`senaite_types()`](https://prcleary.github.io/sen8r/reference/senaite_types.md)/[`senaite_fields()`](https://prcleary.github.io/sen8r/reference/senaite_fields.md)
  expose the registry as data.tables.
- SampleType `sample_matrix` is written through a `via_restapi`
  follow-up.
- SampleTemplate partition references and services use restapi
  create-empty then jsonapi JSON update (tolerant of the spurious
  validation 400). Both verified live and exercised in the example
  workbook.
- The Phase-11-proven service fields are wired: short title, default
  result, precision, sort key, price, bulk price, VAT,
  commercial/protocol ids, detection limits, exponential precision,
  verifications, the accreditation/attachment/hidden/scientific-name
  flags, entry and uncertainty flags, and remarks. `default_result`, the
  booleans and detection limits use a JSON follow-up; verified live
  (create, idempotent re-run, price update).
- The `Settings` sheet accepts any `bika_setup`, `setup` or `registry`
  key as `<target>:<key>`; the value kind is inferred from the current
  value.
- `AnalysisSpec` is keyed by title, so one sample type can have several
  specs; `SpecRanges` is keyed by the title.
- Every `choice` field in the registry has a fixed vocabulary.
- Helpers:
  [`senaite_deactivate()`](https://prcleary.github.io/sen8r/reference/senaite_deactivate.md)/[`senaite_activate()`](https://prcleary.github.io/sen8r/reference/senaite_activate.md)
  (live-verified),
  [`senaite_set_password()`](https://prcleary.github.io/sen8r/reference/senaite_set_password.md)
  (live-verified; passwords cannot be read back),
  [`senaite_compare_workbooks()`](https://prcleary.github.io/sen8r/reference/senaite_compare_workbooks.md)
  (live-verified),
  [`senaite_convert_legacy_export()`](https://prcleary.github.io/sen8r/reference/senaite_convert_legacy_export.md)
  (generic Bika/SENAITE CSV/xlsx converter; confirm against the AIMS-AJK
  file when available),
  [`senaite_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_example_workbook.md)/[`senaite_write_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_write_example_workbook.md)
  and
  [`senaite_write_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_write_workbook.md).
- A deactivated duplicate no longer makes a natural key ambiguous; the
  active object is matched, and
  [`senaite_activate()`](https://prcleary.github.io/sen8r/reference/senaite_activate.md)
  restores an inactive one.
  [`senaite_compare_workbooks()`](https://prcleary.github.io/sen8r/reference/senaite_compare_workbooks.md)
  mirrors the two lossy API representations: integer `0`/`NULL` and
  boolean `FALSE`/`null`.
- Dynamic analysis specs and calculations stay documented manual steps.

### Phase 14 – Structure and process. Complete.

- One R file per topic; shared helpers in `R/utils.R` (`%||%`,
  `is_blank_value()`); the request layer is one file; the legacy create
  helpers and the convenience creators are grouped by topic.
- Delete the obsolete `data-raw/generate-endpoint-wrappers.R`; the API
  notes now point at `generate-getters.R` and `build-template.R`.
- `dev/` keeps developer tools: the probe, fixture capture, the e2e
  runner (defaults under
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html), no private
  paths), the example workbook regenerator and the example-lab
  population script.
- Replace the private IP in the
  [`senaite_set_profile()`](https://prcleary.github.io/sen8r/reference/senaite_set_profile.md)
  example.
- Condense NEWS and PLAN; keep the durable evidence in the API notes and
  the guides.
- Add `CONTRIBUTING.md`: offline and live tests, e2e run, generated
  files, documentation, style and releases.
- Keep CI green with `R CMD check` plus a manually triggered live-test
  workflow.

### Phase 15 – Help files. Complete.

- Every exported function has a description, every argument documented,
  `@returns`, and examples; live examples are guarded with `\dontrun{}`
  or `@examplesIf`.
- Examples are added to ~30 exported help pages that had none;
  [`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)/[`senaite_update()`](https://prcleary.github.io/sen8r/reference/senaite_update.md)
  gained details and examples.
- ✅ The generated guide *Every type, with a realistic example*
  ([`vignette("type-examples")`](https://prcleary.github.io/sen8r/articles/type-examples.md))
  has one
  [`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
  call per workbook sheet and writable type, in creation order, showing
  the registry field table, the example values, the child tables and
  day-to-day updates. It is built from
  [`senaite_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_example_workbook.md) +
  [`senaite_fields()`](https://prcleary.github.io/sen8r/reference/senaite_fields.md)
  at vignette build time, so it cannot drift from the code.
- The help pages now carry descriptions, arguments, returns, examples
  and details for the non-obvious behaviour; the type guide is the
  reference for every field. A final reader review is part of Phase 17.

### Phase 16 – README and vignettes. Complete.

The README covers installation, a profile, a five-minute read example
and links to the guides. Seven vignettes:

1.  **Setting up a new instance from scratch** – the spreadsheet
    approach, the creation order, a full type-registry reference
    generated from
    [`senaite_fields()`](https://prcleary.github.io/sen8r/reference/senaite_fields.md),
    and the short manual checklist.
2.  **Day-to-day administration** – adding or updating metadata,
    deactivating, users, groups and passwords, profiles and lookups.
3.  **Workbook import** (implementers) – template, offline check, dry
    run, import, re-run, export, compare and legacy conversion.
4.  **Extracting data for analysis** (analysts) – samples, results,
    patients, decoding, the AST long table and the isolate line list.
5.  **Pipelines** (data engineers) – service accounts, headless
    keyrings,
    [`senaite_refresh()`](https://prcleary.github.io/sen8r/reference/senaite_refresh.md),
    incremental extracts, scheduling, logging and failure handling.
6.  **The SENAITE API: what we learned** (data engineers) – the API
    notes by topic, the Phase 11 evidence table and the resolved
    contradictions.
7.  **Every type, with a realistic example** – the generated per-type
    guide.

The README no longer duplicates the setup walkthrough: it covers the
five-minute start, the main workflows and links to each guide. A final
read of every guide is part of Phase 17.

### Phase 17 – Acceptance. Complete.

- ✅ A clean SENAITE 2.6.0 instance
  (`http://192.168.1.246:8080/senaite`, add-ons
  patient/ast/abx/microorganism/diagnosis and starter) followed vignette
  1: the example workbook passed the offline check, the dry run had no
  impossible rows, the live import created 71 objects and updated the
  instance’s defaults, and the second import reported all 95 rows
  `unchanged`.
- ✅ Export and
  [`senaite_compare_workbooks()`](https://prcleary.github.io/sen8r/reference/senaite_compare_workbooks.md)
  reported zero differences. The default export re-read and dry-ran with
  all 123 rows `unchanged`, so it is round-trip safe. A complete export
  wrote 50 sheets (including Settings and the linked lab user).
- ✅
  [`senaite_create_lab_user()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_user.md)
  created and linked a user from an example contact. Vignette 3’s
  read/check/plan/apply/export/compare sequence passed on the configured
  instance.
- ✅ The dry run now agrees with the live import for an unchanged
  setting. Full test suite and `R CMD check` pass locally; CI builds the
  vignettes.

## History (Phases 0–10)

| Phase | Result |
|----|----|
| 0\. Safety net | CI passed on Windows and Linux; 538 expectations; four fixtures captured; `R CMD check` clean. |
| 1\. Write-path spikes | Six spikes on SENAITE 2.6.0: a verified create method for every field kind; references need form/restapi; AnalysisService needs form; several false uniqueness errors; read every write back. |
| 2\. Foundation | httr2 request layer with classed errors, profiles/keyring, registry-driven getters, flattening, add-on discovery. |
| 3\. Write engine and workbook | Registry field specs, create-or-update by natural key, read-back verification, openxlsx2 template/check/import/export, lab users. |
| 4\. Core metadata | Clients/contacts, containers, sample types/points, suppliers, methods, instruments, categories, services, specs, profiles, templates, simple lists, diagnosis types, child tables. Choice vocabularies. |
| 5\. Microbiology and AMR | Antibiotic classes/antibiotics, microorganism categories/organisms, breakpoints tables, AST panels, add-on gating, the Settings sheet. |
| 6\. End-to-end build | Example workbook imports, re-runs as `unchanged`, exports equal; engine fixes for references, booleans, planned rows, containers. |
| 7\. Test data | Patients, samples, transitions, results and a seeded generator; all refuse a non-test profile; AST panel application stays a browser step. |
| 8\. Extraction and refresh | Catalog-metadata extraction, joined results, atomic Parquet/CSV refresh, `since` windows, scheduling article. |
| 9\. AMR outputs | AST long table (S/I/R, MIC, zone, disk, breakpoints) and WHONET/BacLink isolate line list with mapping, origin and pseudonymisation. |
| 10\. Documentation and release | README walkthrough, pkgdown config and workflow, version 0.1.0; the low-level legacy creators made internal. Merging `dev` into `main` and tagging are user steps. |

The detailed results of each phase are in NEWS.md and the API-notes
vignette.

## Sources

- SENAITE source (<https://github.com/senaite>) at the tags matching
  2.6.0: senaite.core v2.6.0, senaite.jsonapi 2.6.0, senaite.ast v1.2.0,
  senaite.abx v1.3.0, senaite.microorganism v1.2.0, senaite.patient
  v1.5.0.
- senaite.jsonapi: <https://senaitejsonapi.readthedocs.io/>
- plone.restapi: <https://plonerestapi.readthedocs.io/>
- WHO GLASS manual (2023):
  <https://www.who.int/publications/i/item/9789240076600>
- WHONET release notes: <https://whonet.org/WHONET-ReleaseNotes.html>
- AMR for R: <https://cran.r-project.org/package=AMR>
- httr2: <https://httr2.r-lib.org/>; nanoparquet:
  <https://nanoparquet.r-lib.org/>; openxlsx2:
  <https://janmarvin.github.io/openxlsx2/>
