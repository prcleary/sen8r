# Developer notes: the SENAITE API

These notes record how the SENAITE API behaves. They come from the
senaite.jsonapi source, its documentation and testing against a SENAITE
2.6.0 test instance. Some behaviour was found only by trial and error,
so check here before writing code for a new part of the API, and add
what you learn.

## Versions tested

| Component | Version |
|----|----|
| SENAITE (core, lims, impress, app.listing, app.spotlight) and senaite.jsonapi | 2.6.0 |
| senaite.patient | 1.5.0 |
| senaite.ast, senaite.abx, senaite.microorganism | 1.2.0, 1.3.0, 1.2.0 |
| senaite.diagnosis | 1.1.0 |
| Plone, plone.restapi | 5.2.15, 7.9.0 |

## Two APIs

- **senaite.jsonapi**, under `<site>/@@API/senaite/v1/`, reads, creates
  and updates SENAITE content. All of sen8r’s requests use it so far.
- **plone.restapi**, under `<site>/@<service>` (for example `@users`),
  manages users, groups and registry settings, and describes content
  types.

Both accept HTTP basic authentication.

## Where things live

| Kind | Location, relative to the site root (for example `/senaite`) |
|----|----|
| Dexterity (DX) setup types | `setup/<folder>`, for example `setup/departments` |
| Archetypes (AT) setup types | `bika_setup/bika_<folder>`, for example `bika_setup/bika_labcontacts`; also `methods` and `clients` |
| Add-on folders | `bika_setup/antibiotics`, `antibiotic_classes`, `microorganisms`, `microorganism_categories`, `astpanels`, `astbreakpoints`, `diseases`, `symptoms` |
| Patients | `patients` |

The add-on folders are not in any catalog, so they cannot be looked up
by UID. Create objects in them with `parent_path`.

## Reading

**Responses**

- A collection response has `count`, `pagesize`, `items`, `page`,
  `pages`, [`next`](https://rdrr.io/r/base/Control.html) and `previous`.
- `GET <uid>` returns the record itself, not a collection.
- The `version` resource returns `url`, `date` and `version`, and has no
  `pages` field.
- `catalogs/<catalog_id>` returns the catalog’s `indexes` (names you can
  filter and sort on), its `schema` (the metadata columns) and its
  `portal_types`.

**Parameters**

- `complete=yes` returns every field. Without it, only the catalog
  metadata columns are returned. `children=yes` adds child objects.
- `limit` and `b_start` page the results; `page` is ignored. A `limit`
  of at least 5000 works.
- Repeating a query key combines the values with OR.
- `sort_on` needs a catalog index.
- Date filters: `created_since` and `modified_since` set a lower bound.
  `<index>.query:record:date=<date>` with `<index>.range:record=min` (or
  `max`) works for any date index.
- **A filter on an index that the catalog lacks is silently ignored, and
  everything is returned.** Check the index first with
  `senaite_get_catalog_indexes()`.

**Pitfalls**

- Folder resources such as `departments` and `sampletypes` return the
  folder object, not its contents. Use the type name: `department`,
  `sampletype`.
- Field names often differ between reading and writing. A Department is
  written with `DepartmentID` and `Manager`, but read back as
  `department_id` and `manager$uid`.

**Date indexes**

| Catalog | Date indexes |
|----|----|
| `senaite_catalog_sample` | `created`, `modified`, `getDateSampled`, `getDateReceived`, `getDateVerified`, `getDatePublished`, `getDueDate`, `getSamplingDate` |
| `senaite_catalog_analysis` | `created`, `getResultCaptureDate`, `getDateReceived`, `getDueDate` (no `modified`) |
| `senaite_catalog_patient` | `created`, `patient_birthdate` (no `modified`) |
| Setup, contact, client and report catalogs | `created` only |

The global audit log (`senaite_catalog_auditlog`) is empty on the test
instance, so it cannot be used to find changes.

## Creating and updating

**Create.** `POST create` with `portal_type` and either `parent_path` or
`parent_uid` (`parent_uid` wins).

- All records in one request share one type and one container.
- Any `id` sent is ignored.
- The new UID is in `items[[1]]$uid`.
- Creating directly in the site root, `bika_setup` or `setup`
  returns 401. Use their subfolders.

**Update.** `POST update/<uid>`. It re-runs validation, which may raise
false “must be unique” errors. Phase 1 tests this.

**Validation.** A failed validation returns HTTP 400 with a body such as
`{"field": "required field"}`, and the object is removed.

**Silent skips.** Unknown keys are skipped, and validation errors on
Dexterity fields are swallowed. Always read the object back after
writing it.

**Encodings found so far**

| Type | What works |
|----|----|
| Department (DX) | A URL-encoded form with `title`, `DepartmentID` and `Manager` (a lab contact UID) |
| LabContact (AT) | CamelCase keys such as `Firstname`, `Surname`, `EmailAddress` and `Middleinitial`, read back with the same names. The nested `PhysicalAddress` and `PostalAddress` need JSON. |
| AnalysisSpec (AT) | JSON, with `ResultsRange` as a list of `{keyword, min, max}` |
| DX references | Sent as JSON they may be skipped. CamelCase setter keys (`Manager`, `Category`, `AntibioticClass`) or form encoding work. `ASTPanel.breakpoints_table` has no setter. |

## Users, groups and schemas

These use plone.restapi.

- **Users.** `POST @users`; `GET` and `DELETE @users/<username>`.
- **Groups.** `PATCH @groups/<group>` with
  `{"users": {"<username>": true}}`. SENAITE’s roles come from its
  groups: LabManagers, Analysts, LabClerks, Verifiers, Publishers,
  Samplers, SamplingCoordinators, Preservers, RegulatoryInspectors,
  Clients and Reviewers.
- **Lab contact logins.** Each lab contact has a Login details form at
  `<contact>/login_details`. It needs the form’s CSRF token
  (`_authenticator`).
  - To create a user, it takes `fullname`, `username`, `password`,
    `confirm`, `email`, `groups` and `save_button`.
  - To link an existing user, it takes `searchstring` and `link_button`.
  - SENAITE finds a user’s contact through the contact’s `Username`
    field.
- **Registry settings.** `GET @registry/<key>`, and `PATCH @registry`
  with `{"<key>": <value>}`.
- **Schemas.** `@types/<portal_type>` gives field names, types, required
  flags and vocabulary names for most Dexterity types;
  `@vocabularies/<name>` gives the allowed values. It returns nothing
  for SampleType, SamplePoint, Supplier and Patient, whose field names
  can only be seen on existing records.
- **Other services.** `@addons` (may need Manager rights) and `@system`.

## senaite.ast

- Installing senaite.ast creates eight services with `senaite_ast_*`
  keywords. Identification (`senaite_ast_identification`) is captured in
  the lab; the others have point of capture `ast`.
- The identification result is a JSON list of microorganisms, matched by
  title.
- A panel is applied to a sample with `POST <sample>/add_ast_panel`
  (form field `panel_uid`). This is a browser view, not part of the JSON
  API. It creates analyses for each identified organism, which hold the
  organism’s title in `ShortTitle`.
- Each antibiotic is an interim field of those analyses, with `keyword`
  (the abbreviation), `uid` and `value`. S, I and R are stored as choice
  indices 1, 2 and 3.

## Write-path spike results

Phase 1 tested each way of writing each kind of field on the SENAITE
2.6.0 test instance. The scripts are in `dev/spikes/` (run them against
a test instance only); the raw results are saved under
`dev/spikes/results/`. Every object was named with `test_prefix()`.
**Always read a write back: several methods report an error yet still
persist the change, and several persist nothing yet report success.**

### Summary

| Question | Result |
|----|----|
| Dexterity fields: which encoding and key style saves each kind? | See the matrix below. **plone.restapi `POST <folder>` with `@type` and snake_case keys works for every kind.** jsonapi works for text/boolean/number/grid as JSON, and for single references as a form. |
| Archetypes fields, including references, addresses, `ResultOptions`, `ResultsRange` | JSON with CamelCase keys works for LabContact addresses and AnalysisSpec `ResultsRange`. **AnalysisService needs form encoding** (its create adapter reads `request.form`); `ResultOptions` uses `:records`. |
| Updates with `update/<uid>`, false “must be unique”, and `PATCH` fallback | jsonapi `update/<uid>` works for Department, LabContact, Microorganism. **Antibiotic raises a false uniqueness error but still saves.** Laboratory and `bika_setup` reject jsonapi update (401); **use restapi `PATCH`**. |
| The Laboratory object and site settings | Laboratory, `bika_setup` (AT) and `setup` (DX) are all writable through **restapi `PATCH`**; registry settings through `PATCH @registry`. jsonapi update is blocked for Laboratory/bika_setup. |
| Creating objects in the add-on folders | Works with `parent_path` (jsonapi) or `POST <folder>` (restapi). **Antibiotic, Microorganism, Disease and Symptom raise false uniqueness on jsonapi create; use restapi.** |
| Creating lab users: plone.restapi or the Login details form | **Both work.** Route A: `POST @users` + `PATCH @groups` + set the contact’s `Username`. Route B: the Login details form creates, groups and links in one step. |
| The least-privileged group for a pipeline account | **Any authenticated user can read** samples, analyses and patients. `@addons` is Manager-only; detect add-ons by probing their type endpoints instead. |

### Dexterity write matrix

One type per field kind. ✓ = the field read back as sent; ✗ = it did
not.

| Kind | Type tested | jsonapi JSON snake | jsonapi JSON Camel | jsonapi form Camel | form `:list`/`:records` | restapi `POST @type` |
|----|----|----|----|----|----|----|
| text | ContainerType | ✓ | ✓ | ✓ | n/a | ✓ |
| boolean | SampleContainer | ✓ | ✓ | ✗ | n/a | ✓ |
| number (Float) | SubGroup | ✓ | ✓ | ✗ | n/a | ✓ |
| single reference | Department | ✗ | ✗ | ✓ | n/a | ✓ |
| multiple references | Antibiotic | ✗ | ✗ | ✗ | ✗ | ✓ |
| data grid | WorksheetTemplate | ✓ | ✓ | ✗ | ✗ | ✓ |

**Why the key style matters.** `DexterityDataManager.set` prioritises
setters: key `X` calls `setX` if it exists, else falls back to the
schema field. SENAITE’s explicit setters are CamelCase (`setManager`,
`setDepartmentID`, `setAntibioticClass`). A single-word lowercase key
(`manager`) happens to match `setManager`; a multi-word snake_case key
(`department_id`) looks for `setDepartment_id`, misses, and the field
manager then **silently swallows** the reference (a `WrongType` is
logged, not raised). Form encoding with the CamelCase setter key is the
reliable jsonapi route for references; JSON does not set them.

**Field-kind notes**

- **Boolean:** JSON `true`/`false` save. A stored `false` reads back as
  `null`, so verification must treat `null` as `false`. Form encoding
  sends the string `"TRUE"`/`"FALSE"`, which fails boolean validation.
- **Number:** DX `Float` fields reject integer-valued JSON numbers.
  `jsonlite::toJSON(7.0)` emits `7`, which Python parses as `int`, and
  `Float.validate` raises `WrongType` (silently skipped). Send a
  non-integer float (e.g. `7.5`) or force a decimal point. Form strings
  fail too.
- **Data grid:** a row must carry **every** column of its row schema;
  optional columns are sent as `null` or an empty list. A partial row
  fails validation silently (jsonapi) or with “Wrong contained type”
  (restapi). Send a JSON list of full row dicts.
  `WorksheetTemplate.template_layout` and `BreakpointsTable.breakpoints`
  both work this way; the latter’s `Float` columns need non-integer
  floats. Form `:records` marshalling is impractical for grids.
- **restapi create:** supply `description = ""` explicitly; omitting it
  triggers a description validation error on some types.

### Archetypes writes

- **LabContact:** JSON CamelCase (`Firstname`, `Surname`,
  `EmailAddress`) with nested `PhysicalAddress`/`PostalAddress` dicts
  (`address`, `city`, `zip`, `country`, …). Plain fields also work as a
  form.
- **AnalysisService:** has a delegated create adapter that reads
  `request.form`. A **JSON create still creates the object**, then
  errors with `'NoneType' object has no attribute 'form'` in a
  post-create step and returns no UID — leaving an **orphan** that the
  caller cannot see. The AT title field is lowercase `title`; sending
  CamelCase `Title` leaves the title empty (the listing then shows the
  object URL). **Use form encoding** (lowercase `title`, the rest
  CamelCase: `Keyword`, `Category`, `Department`); it is the only clean
  route. `ResultOptions` is a record field sent with `:records`
  marshalling (`ResultOptions.ResultValue:records`,
  `ResultOptions.ResultText:records`). A JSON *update* persists the
  change but reports the same spurious `NoneType` error — read back to
  confirm. **Never JSON-create an AnalysisService: it leaves an orphan
  that the API cannot delete.**
- **AnalysisSpec:** JSON CamelCase with a `SampleType` reference and
  `ResultsRange` as a list of `{keyword, min, max}`. SENAITE adds `uid`,
  `warn_min`, `warn_max`, `min_operator`, `max_operator` on read-back.
- **SampleType** (Dexterity, but `@types` returns 500): JSON snake_case
  with `title`, `prefix` (no whitespace), `min_volume`;
  `retention_period` defaults.

### Updates

The same per-field encodings from the create matrix apply to updates
through the same transport. Verified per kind: boolean and number via
jsonapi `update/<uid>` JSON; single reference, multiple references and
data grid via restapi `PATCH` (a grid update sends the full replacement
list of rows).

- **Department (DX):** jsonapi `update/<uid>` as form or JSON
  snake_case, and restapi `PATCH`, all work. Re-sending the same
  `DepartmentID` does **not** raise a false uniqueness error on update.
- **LabContact (AT):** jsonapi `update/<uid>` JSON CamelCase works.
- **Antibiotic (DX):** jsonapi update raises a false
  `"Abbreviation must be unique"` **but the change persists**. restapi
  `PATCH` is clean.
- **Microorganism (DX):** jsonapi update and restapi `PATCH` both work.
- **Laboratory, bika_setup (AT):** jsonapi `update/<uid>` returns **401
  “Update … not allowed”**. Use restapi `PATCH`.
- **setup (DX):** jsonapi `?complete=yes` hits a RichText serialization
  bug (`'unicode' object has no attribute 'output'`); read and write it
  through restapi.
- **Registry:** `PATCH @registry` with `{"<key>": <value>}` works
  (tested `senaite.patient.gender_visible`). `GET @registry` is batched
  and some pages 500 on non-serializable values; read a single key with
  `GET @registry/<key>`.

### Add-on folders

| Type | jsonapi create | restapi create |
|----|----|----|
| AntibioticClass, MicroorganismCategory, EtiologicAgent | ✓ | ✓ |
| Disease, Symptom | ✗ false “Code must be unique” | ✓ |
| Antibiotic, Microorganism | ✗ false “Title must be unique” | ✓ |
| ASTPanel | ✓ JSON (not form) | ✓ |
| BreakpointsTable | ✓ JSON (full rows) | ✓ |

Add-on folder objects are not cataloged: `GET <uid>` may fail, so read
them back through their type endpoint. ASTPanel
`antibiotics`/`microorganisms` are choice lists of UID tokens; form
encoding cannot set them.

### Lab users

- **Route A (restapi):** `POST @users`
  `{username, fullname, email, password}` → 201; `PATCH @groups/<group>`
  `{"users": {"<username>": true}}` → 204; link the contact by setting
  its `Username` through jsonapi `update/<uid>`. Group membership
  appears as **roles** in `GET @users/<username>` (LabClerks →
  `LabClerk`, Analysts → `Analyst`), and in `GET @groups/<group>`
  `items`.
- **Route B (Login details form):** `GET <contact>/login_details`,
  extract `_authenticator` from the `contact_edit_form` (the page has
  two forms with different tokens), then POST the form with `fullname`,
  `username`, `password`, `confirm`, `email`, `groups`, `save_button`,
  `submitted=1` and the token, reusing the cookie handle. A 302 means
  success; the user is created, grouped and linked to the contact in one
  step.
- **Cleanup:** `DELETE @users/<username>` → 204 removes the user. Both
  routes are confirmed; Phase 3 chooses one. Content objects (patients,
  lab contacts) cannot be deleted through the API as `admin`
  (`401 You are not authorized`); remove them in the UI or roll back the
  instance.
- **Changing a password:** `PATCH @users/<userid>` with
  `{"password": ...}` sets a new password (it needs the “Users and
  Groups” permission). A password cannot be read back, so
  [`senaite_create_lab_user()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_user.md)
  returns one only for a new account (or for an existing one with
  `reset_password = TRUE`); a re-run leaves the old password alone.
- **Linking a contact:** `senaite_create_lab_user(contact = ...)`
  resolves the value against lab contacts first and then client contacts
  (by email, or a UID directly), because both types have a `Username`
  field and both get a login from the GUI’s Login details form. The
  `Username` update is verified by reading the contact back. A client
  contact usually belongs to a client group (e.g. `Clients`), which the
  caller passes as `groups`.
- **Stale reference cache:**
  [`senaite_create_lab_contact()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_contact.md)
  writes through the legacy creator, which did not clear the per-session
  reference cache. A `senaite_create_lab_user(contact = "<email>")`
  after it could report `No 'labcontact' with email_address = ...` for a
  contact that exists. The creators now clear the cache, and
  `resolve_ref()` retries once against a fresh collection when a
  readable value is not found (and accepts an existing UID directly).

### Pipeline account

Every authenticated user (the default `Member` role, even in no group)
can read samples, analyses, patients and departments (HTTP 200).
`@addons` returns 401 for non-Managers, so **detect add-ons by probing
their type endpoints** (`antibiotic`, `microorganism`, `astpanel`,
`patient` → 200 when installed), which works read-only for a
low-privilege account. Use a dedicated account; no special group is
needed for reading.

## Example-lab population notes

`dev/populate-example-lab.R` adds a plausible, GLASS/CLSI-ready metadata
set (WHONET antibiotic codes, GLASS priority organisms, CLSI M100
breakpoints, linked AST panels, and core setup). It is idempotent and
re-runnable. Building it surfaced more API behaviour:

- **ASTPanel multi-value fields:** restapi’s deserializer for the
  panel’s `antibiotics`/`microorganisms` (List-of-Choice) raises
  `unhashable type: 'dict'` for **two or more** items (one item is
  fine). The reliable route is a minimal restapi create, then a
  **jsonapi FORM update with `:list`** (`antibiotics:list`,
  `microorganisms:list`). Set `breakpoints_table` (a single reference)
  with a restapi `PATCH`.
- **BreakpointsTable `microorganism` column:** the *species* vocabulary
  lists microorganism **categories**, not individual species — CLSI
  breakpoints apply to a group (e.g. Enterobacterales). Send the
  **category UID**. The *microorganisms* vocabulary (used by ASTPanel)
  lists individual species UIDs.
- **DX Float fields and whole numbers:** `jsonlite::toJSON(8)` emits
  `8`, which Python parses as `int` and the DX `Float` field rejects.
  Force a decimal (e.g. regex `"mic_s":([0-9]+)(?=[,}])` → `\1.0`)
  before sending. Real CLSI MIC breakpoints are whole numbers (8, 32, 1,
  4…), so this matters.
- **AnalysisProfile:** jsonapi create raises a false
  `"Profile keyword must be unique"`; use restapi. Its `services` grid
  is a list of `{uid, hidden}` rows, set via jsonapi JSON.
- **AnalysisSpec:** its `title` is **computed from the SampleType**, so
  match specs by `SampleType`, not title. `ResultsRange` rows are
  `{keyword, min, max}` (SENAITE adds `uid`, operators and warn limits).
- **AnalysisService `ResultOptions`:** form `:records` at create is
  unreliable for multiple rows, but a **jsonapi JSON update** with a
  list of `{ResultValue, ResultText}` dicts saves any number of rows.
  The engine creates the service by form, then sets `ResultOptions` by
  JSON update (the child-table route).
- **Antibiotic defaults:** the senaite.abx defaults use non-WHONET
  abbreviations (Penicillin=`P`, Ampicillin=`Am`) and no class; the
  script updates them to WHONET codes (PEN, AMP…) and assigns classes
  via restapi `PATCH`, and fixes the `Imienem`→`Imipenem` typo.

## Writing metadata through the API

The setup workbook
([`senaite_import_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_import_workbook.md))
writes metadata through the engine in `R/write.R`. Verified behaviour
and limits (probed against the test instance):

- **References are the hard part.** jsonapi JSON silently drops
  Dexterity references. The reliable route is a jsonapi **form** update
  with `:list` for multi-valued fields (`field:list=uid`) and the plain
  field key for single values. The engine creates the plain fields
  first, then sets references in a follow-up form update. restapi `POST`
  saves single references sent in the body, so a required reference is
  included at create.
- **DX Float fields reject whole-number JSON.** `jsonlite::toJSON(5)`
  emits `5`, which Python reads as an int. The request layer adds a
  decimal (`5.0`) for double values that are whole numbers, including
  inside nested child-grid rows (MIC values).
- **AT record fields cannot be written:**
  `PhysicalAddress`/`PostalAddress` on the Laboratory and Client give
  HTTP 500, and the Laboratory `Supervisor` (a user reference) does not
  save. Set these in the web UI. LabContact addresses, by contrast, do
  save as nested JSON.
- **Nested entities:** a client contact is created inside its client
  (`parent_path` from the client’s path); the `Client` field is not
  stored on the contact (it is implied by the parent folder), so it is
  marked transient.
- **Multi-valued references:** AT `Departments` on a LabContact saves
  through form `:list`. SamplePoint `sample_types` (a DX
  UIDReferenceField) did not persist in testing.
- **Idempotency:** re-running an import reports every row `unchanged`,
  because each row is matched by its natural key and compared field by
  field.
- **Type-specific quirks:** Supplier `description` does not persist;
  SampleType `sample_matrix` is unreliable; the Laboratory singleton
  updates through restapi `PATCH`.

### Child tables and the remaining core types (Phase 4)

- **Child tables** (`ResultOptions`, `SpecRanges`, `TemplatePartitions`,
  `TemplateServices`) are separate workbook sheets keyed by the parent’s
  natural-key value. The engine attaches the rows to the parent and
  writes them as a list of dicts. AT record fields (`ResultOptions`,
  `ResultsRange`) save via a jsonapi **JSON update**; DX grids save in
  the JSON create body.
- **AnalysisService** must be created by **form** (a JSON create leaves
  an orphan). `Category` is required; `Keyword` is the natural key and
  is not updatable.
- **AnalysisSpec** is keyed by its `SampleType` (its title is computed
  from it). `ResultsRange` rows are `{keyword, min, max}`; SENAITE adds
  `uid`, operators and warn limits on read-back.
- **Calculation cannot be created through the API.** `Formula` is
  required, but jsonapi’s `dm.set(k, v, **record)` passes `Formula` to
  `setFormula()` twice (“got multiple values for keyword argument”), and
  restapi has no converter for the AT type. Create calculations in the
  web UI.
- **SampleTemplate** `partitions` reference columns
  (`sampletype`/`container`/`preservation`) only accept an **empty**
  collection through the API; a populated reference is rejected. The
  engine creates partitions with `part_id` and empty references; set the
  references in the web UI. `services` rows need `part_id`.
- **AnalysisProfile** create reports a spurious “Profile keyword must be
  unique” yet still creates the object; the engine re-checks by natural
  key and applies the `services` grid afterwards. Setting the grid can
  still hit the uniqueness validator, so profiles are the least reliable
  core type.
- **Instrument** requires `Supplier`, `InstrumentType` and
  `Manufacturer` references at create.
- **restapi grids:** a populated grid in a restapi create body is
  rejected (“Wrong contained type”); send it empty at create, then fill
  it with a jsonapi JSON update.

### Microbiology, AMR and settings (Phase 5)

- **senaite.abx `Antibiotic`:** `Abbreviation` is required (use the
  WHONET code, e.g. `MEM`); `antibiotic_class` is optional.
  `extrapolated_antibiotics` is a multi-valued reference field that
  SENAITE treats as required even when empty, so a restapi create must
  include it as an empty collection. The engine now sends `[]` for every
  blank multi-valued reference field in a restapi body.
- **restapi updates and multi-valued references:** a named list of UIDs
  is serialised as a JSON object and SENAITE fails with
  `unhashable type: 'dict'`. On create and update the engine flattens
  reference values to an unnamed list of UID strings. After a successful
  update it also clears the per-type record cache, so the next row (or
  re-run) compares against the saved values, not the pre-update
  snapshot.
- **senaite.microorganism `Microorganism`:** keyed by `title`;
  `category` is a reference, `gram_stain`/`shape` are choices, and
  `glass`/`multi_resistant` are booleans. All save through restapi.
- **ASTPanel choice lists:** `antibiotics` and `microorganisms` are
  multi-valued reference fields that restapi rejects in the create body.
  They must be sent by a jsonapi **form** update with `:list`, even
  though the entity otherwise uses restapi. The registry marks such
  fields `via_form = TRUE`; the engine sends them as a form follow-up.
- **BreakpointsTable:** the `breakpoints` child sheet has one row per
  antibiotic/organism-category. `antibiotic` is matched by abbreviation,
  and `microorganism` takes a **microorganism category** title (not an
  individual organism). MIC values are Float fields (the nested-decimal
  fix applies); `disk_content`, `diameter_s` and `diameter_r` are
  integers. The grid saves by a jsonapi JSON update after an empty-grid
  restapi create.
- **Add-on gating:** the import checks each sheet’s add-on
  (`senaite.abx`, `senaite.ast`, `senaite.microorganism`). If the add-on
  is absent, its rows are reported `blocked` with a message and the rest
  of the import continues; a direct
  [`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
  raises a `sen8r_addon_missing` error.
- **Settings sheet:** applied first, before any metadata. It writes
  three targets via restapi `PATCH`: `bika_setup` (AT site settings),
  `setup` (DX site settings) and the Plone registry (`@registry`). A
  blank value is a no-op. The engine reads the current value first and
  reports `unchanged` when it already matches, so a re-run is
  idempotent. `GET @registry/<key>` returns the bare JSON value (not an
  object).
- **Dry-run actions:** a row planned earlier in the same workbook is no
  longer treated as an existing object when deciding the action; a new
  row now reports `create` in a dry run, and an existing one reports
  `update`/`unchanged`.
- **Export:** child-table fields are omitted from the parent sheet
  (their own sheet is the only place for them); the child sheet is
  rebuilt from each parent’s complete record and writes references as
  readable values, so an export can be re-imported.
- **Verified live through the workbook:** antibiotic class → antibiotic
  (including an `extrapolated_antibiotics` update) → microorganism
  category → microorganism → breakpoints table (with child rows) → AST
  panel, plus the Settings sheet; the first import reports `create` and
  the second reports `unchanged` for every row.

### End-to-end build and the remaining manual steps (Phase 6)

The full example workbook (`inst/extdata/example-setup.xlsx`, generated
from
[`senaite_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_example_workbook.md)
in `R/example.R` via `dev/regenerate-example-workbook.R`) imports with
`dev/e2e-build.R`, re-runs as all `unchanged`, and matches an export.
Findings from that build:

- **Lab users:** `POST @users` with
  `{username, fullname, email, password}` works, `PATCH @groups/<group>`
  adds the user, and the contact is linked by setting its `Username`.
  `GET @groups/<group>` returns `users` as a paged collection
  (`{@id, items, items_total}`), and `GET @users/<username>` shows the
  group’s roles. `DELETE @users/<username>` cleans up. The workbook
  import does not surface the generated password, so create users with
  [`senaite_create_lab_user()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_user.md)
  when the password must be shown once.
- **Analysis category → department:** a restapi `PATCH` with a **bare
  UID string** saves it (`{"department": "<uid>"}`). A jsonapi update
  fails (`{"department": ""}`), and a dict (`{uid: ...}` or
  `{uid, title}`) fails with `Object is of wrong type`.
- **Analysis service `Department`:** not writable through the API. Both
  jsonapi and restapi answer
  `401 Not allowed to set the field 'Department'`, even for a user in
  `LabManagers`. Set it in the web UI; the category’s department is the
  API-accessible link.
- **Analysis profile analyses:** the field behind the Analyses tab is
  `Service` (references) plus the `AnalysisServicesSettings` records
  field (`uid`, `hidden`). Any write to `Service` hits the spurious
  `Profile keyword must be unique` validator (even when every key is
  unique), and `AnalysisServicesSettings` sent as `[{uid, hidden}]` is
  read as a dict and rejected (`UID is missing in setting ...`). A
  restapi create without analyses works; add the analyses in the web UI.
- **AT record fields (addresses):** they save on create (nested JSON)
  but are dropped by a JSON update. A form update with
  `Field.subfield:record` keys saves them. Blank workbook cells arrive
  as `NA`; an `NA` address part must be treated as blank or the record
  is written with nulls and verification fails.
- **AT references on update:** a JSON update drops them. Re-send every
  AT reference by form after the write (`Field=<uid>` for one, repeated
  `Field:list=<uid>` for many). Multi-valued references such as a
  LabContact’s `Departments` only save this way.
- **DX booleans set to FALSE:** for some fields (the ASTPanel flags
  `disk_content`, `zone_size`, `mic_value`, `selective_reporting`) a
  restapi `PATCH` of `false` is ignored, while a jsonapi JSON update
  stores it (read back as absent). The registry marks these
  `via_json = TRUE` and the engine sends them in a jsonapi follow-up.
- **Planned-row fallback:** a dry run populates a fallback of planned
  records so references to rows created earlier in the same workbook can
  be resolved. It must be cleared at the start of every import:
  otherwise a live run after a dry run resolves references to
  `planned:<n>` pseudo-UIDs and every reference looks ambiguous.
- **Export round trip:** a FALSE boolean stored as absent must be
  exported as `FALSE`; a child sheet’s parent key that is itself a
  reference must be exported as the readable value (e.g. a spec’s sample
  type title); a nested entity’s parent (a client contact’s client) is
  not stored on the record and is exported from `parent_uid`.
- **Verified live:** the example workbook imports, re-runs unchanged,
  and exports with every imported row matching.

**Still manual on a fresh instance:** laboratory and client address
record fields, the Laboratory Supervisor, calculations, an analysis
profile’s analyses, an analysis service’s department, populated
sample-template partition references, report templates and dynamic
analysis specs. Applying an AST panel to a sample is a browser step
(Phase 7).

## Test data (Phase 7)

`R/test-data.R` writes disposable data to an instance. Every function
refuses a profile that is not marked `test_instance = TRUE`.

- **Patients:** `POST <site>/patients` through restapi with
  `@type: Patient` works only when the body includes `description = ""`;
  without it SENAITE fails with `Object is of wrong type` on
  `description`. The jsonapi `create` route also works, but its response
  carries no UID. The MRN uniqueness invariant is **not** enforced on
  API create (two patients with the same MRN were created), so sen8r
  matches by MRN before creating.
- **Samples:** jsonapi `create` with `portal_type: AnalysisRequest`,
  `parent_path: <site>/clients/<client-id>`, `Client`, `Contact`,
  `SampleType` UIDs, `DateSampled`, `Priority` and `Analyses` = a list
  of AnalysisService UIDs. A named list is serialised as a JSON object,
  so send it unnamed. The create response’s item has no `getId`; read
  the record back.
- **Patient on a sample:** sending `MedicalRecordNumber`,
  `PatientFullName`, `DateOfBirth`, `Sex` and `Gender` links an existing
  patient (or creates one). If the MRN matches more than one patient,
  the create fails with `Found 2 Patients for MRN ...`.
- **Workflow:** plone.restapi `GET <object>/@workflow` lists the
  available transitions as `{@id, title}` (the id is the last URL
  segment); `POST <object>/@workflow/<transition>` with
  `{"comment": ...}` performs one and returns the workflow record,
  including `review_state`. On a sample, `receive` moves it to
  `sample_received`; submitting every analysis moves the sample to
  `to_be_verified` by itself. The `verify` transition is not offered to
  `admin` (it is permission-gated, e.g. for the Verifiers group);
  `prepublish` is available but leaves the sample in `to_be_verified`.
- **Results:** set `Result` on an analysis while it is editable
  (e.g. `registered`) with a jsonapi `update/<analysis uid>`. After the
  analysis is submitted, SENAITE answers
  `401 Not allowed to set the field 'Result'`. A multi-valued result
  (e.g. microorganism identification) is set with a form update
  repeating `Result:list=<value>`; JSON `Result` stores an empty list.
- **Sample `modified`:** setting an analysis result does **not** change
  the sample’s `modified` timestamp; submitting the analysis does. This
  matters for the incremental refresh in Phase 8.
- **AST panels:** the `add_ast_panel` browser view reads `panel_uid`
  from the request form and returns plain text (not JSON), so the
  request layer needs a text mode. It creates analyses only for
  microorganisms identified on the sample: the identification analysis’s
  `ResultOptions` (which map result values to microorganism names) are
  empty on newly created analyses and cannot be written through the API
  (`401 Not allowed to set the field 'ResultOptions'`, on the analysis
  or the service). Applying the panel and entering antibiotic values
  therefore stays a browser step.

## Extraction (Phase 8)

- **Catalog metadata is enough for the analysis-ready tables.** Without
  `complete=yes`, a sample record already carries ids, client, sample
  type, sample point, patient name/MRN/CNIC, district/province, all
  workflow dates, progress, hazardous flag, template/profile titles, and
  any custom metadata column. An analysis record carries `getResult`,
  **`getResultOptions`** (the full option list), unit, capture date,
  submitter, verificators, retest reference, remarks, review state,
  sample UID, sample type, sampled/received/due dates and method title.
- **Patient metadata is thin:** only id, title, MRN and review state.
  Sex, gender, birthdate and the grids need full records; the patient
  table is small, so extraction reads it complete.
- **Joins:** analysis `parent_uid` is the sample UID. The sample has the
  patient MRN (`getMedicalRecordNumberValue`) but no patient UID, so the
  patient join is by MRN. Deduplicate patients by MRN first: API-created
  patients can share one.
- **Decoding:** `getResultOptions` is a list of
  `{ResultValue, ResultText}` per analysis. Only JSON-coded values (a
  quoted string or an array) are decoded; plain results such as
  `positive` or a bare number are kept as-is. Unknown codes stay as the
  code, with a warning.
- **data.table method dispatch:** a package that uses `dt[, x := ...]`
  must `import(data.table)` (NAMESPACE), or `[.data.table` refuses with
  *“not data.table-aware”* even when every call is qualified with
  `data.table::`.
- **Parquet:** nanoparquet is a compiled package; it could not be
  installed in this sandbox (no compiler), so the refresh writes CSV
  here. The Parquet branch is exercised by a test that skips when
  nanoparquet is absent.
- **Page size:** on the test instance one metadata request takes 0.076 s
  at page 100 and 0.059 s at page 1000 (30 samples), 0.081/0.087 s for
  48 analyses, and 0.207 s for 12 complete patients. The fixed request
  cost dominates at this size; the refresh defaults to page 1000 so a
  production-sized full refresh stays at a few thousand requests.

## AMR outputs (Phase 9)

- **Selecting AST analyses:** the analysis catalog index is
  `getPointOfCapture` (the query key `point_of_capture` is silently
  ignored and returns everything). AST analyses must be read with
  `complete=yes`: `InterimFields` is not in catalog metadata.
- **Interim fields:** each AST analysis (`senaite_ast_resistance`,
  `_zone`, `_mic`, `_potency`, `_breakpoint`, `_report`,
  `_report_extrapolated`) holds one interim per antibiotic with `uid`,
  `keyword` (the abbreviation), `full_title`, `value`, `choices`,
  `hidden` and `primary`. The organism is the analysis’s short title.
- **Category:** the resistance interim stores a choice index (`1` with
  `choices = "0:|1:S|2:I|3:R"`), so it is decoded with its own choices.
- **Breakpoints table:** the breakpoint analysis’s interim value is the
  table UID (`0` = none), resolved to the table title.
- **Selective reporting and extrapolation:** `report` stores `1`/`2` for
  Y/N; `report_extrapolated` rows set `primary` to the representative
  antibiotic’s UID.
- **Reshape:** the analyses are long by antibiotic, so rows are keyed by
  sample + organism + antibiotic and reshaped to one row each.
- **MIC and zone values keep their operators** (`<=2`, `>=20`); disk
  content is numeric.
- **Isolate columns:** one S/I/R column per antibiotic, named
  `<code>_ND<disk>` for disk diffusion (e.g. `AMK_ND10`), `<code>_NM`
  when only an MIC is recorded, or the plain code. `<code>_MIC` and
  `<code>_ZD` columns carry the MIC and zone when recorded. A mapping
  table can rename the codes (WHONET) and override the disk content.
- **Patient join:** the sample has the MRN but no patient UID, so sex
  and birthdate are joined by MRN (deduplicated). Age is computed from
  the birthdate at the specimen date.
- **Origin:** with an admission field, the GLASS rule is applied:
  admitted more than two calendar days before the specimen is
  “hospital”, otherwise “community” (unknown when the admission date is
  missing).
- **Admission field:** the planned senaite.starter field is
  `DateOfHospitalisation` (Q6); the spelling is not settled, so the
  lookup matches the requested name case-insensitively against the
  sample metadata or the complete record.
- **Pseudonymisation:** an optional keyed hash of the MRN (digest, first
  12 hex characters of SHA-256 over key + MRN).
- **Laboratory name:** the Laboratory singleton’s `Name` is only present
  on a complete read.

## Exporting an instance (Phase 10)

`senaite_export_setup(path, complete = TRUE)` writes everything
available for migrating to a new instance; the default
(`complete = FALSE`) keeps the round-trip-safe metadata export.

- **Settings:** each curated setting’s current value is read
  (`GET bika_setup`, `GET setup`, `GET @registry/<key>`) and written in
  the same text form the import reads (`true`/`false` for booleans).
- **Lab users:** `GET @users` and `GET @groups` return bare lists (not
  `{items, items_total}` wrappers); group membership comes from each
  `GET @groups/<group>`’s `users` collection (`items`), and the contact
  link from the LabContact whose `Username` matches.
  `AuthenticatedUsers` is virtual and is left out. Passwords cannot be
  read back: an import generates new ones and returns them once on the
  `passwords` attribute of the report (never in the run log).
- **Every field:** a complete export ignores a sheet’s `drop` list, so
  e.g. LabContacts includes `departments`.
- **Provenance:** a `_meta` sheet records the template version, export
  time, base URL and sen8r version;
  [`senaite_read_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_read_workbook.md)
  skips it.
- **Re-import caveat:** the export mirrors the source instance, so
  duplicate natural keys or blank keys there are reported as ambiguous
  or unmatched on import. A fresh instance is the intended target.

## Write-coverage evidence (Phase 11)

`dev/probe-write-coverage.R` re-runs every route for each item
previously called “manual” against a disposable SENAITE 2.6.0 instance
and records status, message and read-back
(`dev/spikes/results/write-coverage.csv`). The headline: **a
from-scratch import is largely automatable.** Most “manual” items were
either fields the registry did not cover, or duplicate data on the old
test instance - not API limits. What remains is listed at the end.

| Item | Route that works | Verdict |
|----|----|----|
| Service fields (precision, sort key, unit, price, VAT, bulk price, commercial ID, verifications, accreditation, detection limits, short title, entry flags) | jsonapi JSON update on a sen8r-created service | **Automatable** (create and update) |
| Service `ResultOptions` | jsonapi JSON update | **Automatable** |
| Service `Department` | set at create (form); jsonapi JSON update on a sen8r-created service | **Automatable** for sen8r-created services |
| Client address | jsonapi JSON, or form `PhysicalAddress.<part>:record` | **Automatable** |
| Laboratory name and address | restapi `PATCH` (`Name`, `PhysicalAddress` dict) | **Automatable** (jsonapi update of the Laboratory object is blocked) |
| Analysis profile analyses | jsonapi JSON update `services = [{uid, hidden}]` | **Automatable** - the old “Profile keyword must be unique” was duplicate data, not an API limit |
| Site settings beyond the curated nine | restapi `PATCH` on `bika_setup` / `setup` / `@registry` | **Automatable** (generic `target.Key`) |
| Analysis service `Department` on **add-on-created AST services** | none tried (jsonapi JSON/form, restapi PATCH) | **Blocked**: 401 for Manager and LabManager alike |
| Calculation formula | jsonapi create hits `setFormula()` duplicate-kwarg; restapi validator reads `InterimFields` from `request.form` (empty for JSON) | **Blocked** for interim-based formulas; service-keyword formulas pass validation but the response 500s serializing `DependentServices` |
| Laboratory `Supervisor` | restapi PATCH accepted but not saved | **Unclear**: needs the right user-reference format |
| SampleType `sample_matrix`, SamplePoint `sample_types`, SampleTemplate `partitions` | DX reference dropped / 400 with the formats tried | **Unclear**: needs the right DX relation payload |
| Add-on install, report-template files, schema additions (`glass_specimen`) | server-side by nature | **Manual / deployment** |

Notes on the blocked items:

- **AST services.** The eight services installed by `senaite.ast` reject
  updates to default-permission fields (`Department`, `Precision`,
  `title`, …) with `401 Not allowed to set the field`, for both a
  Manager and a LabManager account. Only the fields with an explicit
  SENAITE write permission (`Unit`, `Hidden`, `Remarks`) update. A
  service **created by sen8r** updates fully. The two have identical
  `creators`, `review_state` and `allowedRolesAndUsers`, so the cause is
  not yet pinned down; it only matters if those add-on services must be
  edited. A fresh import creates its own services, which are writable.
- **Calculations.** `FormulaValidator` reads `InterimFields` from
  `request.form`, so a JSON body’s interims are invisible to it and
  `[a]` is “invalid” unless a *service* keyword `a` exists. A formula
  referencing an existing service keyword passes validation, but restapi
  then fails to serialize the created calculation’s `DependentServices`
  (HTTP 500) - the object may still be created. Both routes need a
  server-side fix (senaite.starter) or a form post that puts
  `InterimFields` in `request.form`.
- **Value formats.** A few service fields need specific formats to read
  back: `SelfVerification` (integer: -1 system default, 0 no — reads
  back as null — 1 yes), `DuplicateVariation` (fixed-point; form-sent, a
  JSON update is silently dropped), `MaxTimeAllowed`/`MaxHoldingTime`
  (day/hour/minute records; a JSON dict or form `:record` subfields
  save, sen8r sends the form record and models them as composite
  `duration` fields). The same JSON-dropped plain fields include the
  limits of quantification and `ResultOptionsSorting`; they also poison
  the delegated form create if put in its body (object made, no UID
  returned), so they follow up by form. Verified live through
  [`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
  and the workbook on 2.6.0: `Method`/`Methods`,
  `Instrument`/`Instruments`, `description`, `DetectionLimitSelector`,
  and the `UnitChoices`, `Uncertainties`, `InterimFields` and
  `Conditions` record grids (all JSON-updateable). Linking an existing
  `Calculation` to a service saves by UID, but sen8r does not expose it:
  the registry has no calculation-reference field on services — set it
  in the Web UI together with the calculation itself. (A method’s
  `calculations` references do resolve by title: `calculation` has no
  write spec, but `resolve_ref()` matches it on its readable title.)
  FALSE booleans read back as absent.

## Field coverage (Phase 19)

`dev/audit-field-coverage.R` reads each writable type’s Web-UI edit form
on a test instance, extracts its field ids, and compares them with the
registry
([`senaite_fields()`](https://prcleary.github.io/sen8r/reference/senaite_fields.md)
plus expanded address/duration/child columns). The first run (2.6.0)
found 354 form fields across 42 types, 159 not covered; the audit now
drops grid-cell noise (`0`…`12`, `AA`, `TT`, `count`, and
`<part>:record:<type>` subfield inputs, whose parent field is listed
separately) and treats a client’s `Name` as its covered `title` getter.

The meaningful gaps were closed in batches — client/contact/category
accounting, method, product, supplier (the fields that persist),
storage, sample point/type descriptions, instrument descriptive fields,
then the laboratory’s accreditation/accounting block (`TaxNumber`, bank
fields, `Confidence`, `LaboratoryAccredited`, accreditation
body/standard/reference, page header, billing address), a sample
template’s sample point/type and flags, an analysis profile’s price
fields and sample types, a worksheet template’s method/instrument, a
reference definition’s flags and reference-results grid, a lab contact’s
default department, a sample type’s container type, symptom
gender/severity, and the remaining `description` fields. All are
live-verified on 2.6.0 (December 2026): the audit re-run leaves 37
manual fields of 321, all explained below, and the example workbook
imports, re-runs all `unchanged`, and matches its export.

The live run surfaced three behaviours the engine now handles:

- **Decimal fields.** An analysis profile’s `analysis_profile_price` /
  `analysis_profile_vat` are zope `Decimal` fields. restapi rejects a
  JSON number (`400 Object is of wrong type`) but accepts a numeric
  string, and reads it back as a string. sen8r models them with a
  `decimal` kind that sends trimmed text.
- **jsonapi-invisible fields.** Those Decimal fields and the profile’s
  `sample_types` reference are stored by restapi but the jsonapi
  serializer returns them as `NULL`. A field flagged `read_via_restapi`
  is merged from a restapi `GET` before diffing and verification (and on
  export), so it is neither reported as eternally unsaved nor silently
  skipped as already-correct.
- **Edit-form locks.** Fetching an object’s `/edit` form (as the
  coverage audit does) makes Plone lock it, and a locked object then
  refuses API writes with `403 Resource is locked`. Unlock with
  `DELETE <object-url>/@lock`; locks also expire on their own.

What stays manual, with the evidence in the registry comments:

| Fields | Why |
|----|----|
| Laboratory `Supervisor`, `AccreditationBodyLogo` | reference accepted but not saved; image upload |
| Supplier tax/phone/fax/e-mail/account/bank/address/`nib` (12 fields) | probed live: do not persist through the API (only website, remarks, IBAN, SWIFT do) |
| SamplePoint `sample_types`, `elevation`, `sampling_frequency`, `location` (nested GPS record), `attachment_file` | reference dropped by every route; elevation rejected; timedelta refused as a dict; GPS record is nested DMS parts sen8r’s flat records cannot express; file upload |
| SampleType `retention_period`, `process_time`, `admitted_sticker_templates` | DX `DurationField` with a setup default and no proven write route (the same timedelta dict was refused for a sample point); `process_time` is absent from the 2.6.0 core schema — an add-on field on the audited instance; the sticker datagrid (a Set subfield) is dropped by jsonapi and 400s from restapi in every encoding (probed live) |
| WorksheetTemplate `template_layout`, `services` | layout is a DX grid needing every column (position type, blank/control refs, duplicates); services derives from it in the UI |
| Method `Instruments`, `MethodDocument`; Instrument `Methods`, data interfaces, `ResultFilesFolder`, `Photo`, `InstallationCertificate` | picklists/grids/files that do not save through the API (probed live where noted in the registry) |
| AnalysisService `Calculation`; creating a `Calculation` | `setFormula()` duplicate-kwarg bug (Phase 11); `calculation` therefore has no write spec and is read-only — existing calculations still resolve by title |
| InterpretationTemplate `analysis_templates`, `sample_types` | only accepts legacy `ARTemplate` objects, which have no container on 2.6.0 (endpoint empty, candidate folders 404 — probed) |
| LabContact `Signature` | image upload |

## Comprehensive export (Phase 20)

`GET @registry` pages 25 records at a time over ~1900 records. A page
returns HTTP 500 if any record on it holds a value that is not
JSON-serializable — on 2.6.0 these are the
`plone.bundles/*.last_compilation` datetimes (14 keys). The lister
(`plone_registry_records()`) pages, and on a failed page bisects down to
single keys, skipping the bad ones and returning every other record
(1890 of 1904, in a few seconds). Reading one key at a time (`b_size=1`)
isolates a bad key because the failure is per-record, not per-page-size.

Of the readable records, 756 are non-null scalars, but ~640 are Plone
system/generated noise (`plone.app.querystring` 249, `plone.resources`
238, `plone.bundles` 123, plus discussion/theming/Products). The
portable configuration is the 29 `senaite.*` scalars and ~70 `plone.*`
site settings. `bika_setup` carries ~48 scalar settings and `setup` ~11,
each alongside object metadata (UID/id/created/modified/…) that is not a
setting.

`export_settings_sheet()` enumerates every scalar setting across the
three targets, using the curated friendly name where one exists and
`target:key` otherwise, minus a denylist (object metadata + the system
namespaces above). List/dict settings are skipped and recorded in
`_meta` (and messaged) as web-UI steps. The export also drops
deactivated objects (an inactive duplicate would collide with the active
natural key on re-import).

Two setting behaviours the round-trip exposed and the engine now
handles:

- **A text field stays text.** `infer_setting_kind()` previously coerced
  a numeric-looking value to a number even when the stored value was a
  string (e.g. `MemberDiscount = "33.33"`, `VAT = "19.00"`, a notation
  flag `"1"`), so the write never compared equal and planned a spurious
  update. A character current value now infers `text`.
- **Trimmed text compares equal.** The workbook reads every cell as
  trimmed text, so a multi-line setting (e.g. `plone.robots_txt`)
  differing only in a trailing newline is treated as `unchanged` rather
  than rewritten.

Verified live on 2.6.0: a complete export passes the offline check (0
issues), its settings re-import all `unchanged`, and a re-export matches
it exactly. The full blank-target migration also passed on a second,
blank 2.6.0 instance: source complete export → import → re-run all 325
rows `unchanged` → target complete export →
[`senaite_compare_workbooks()`](https://prcleary.github.io/sen8r/reference/senaite_compare_workbooks.md)
reports 0 differences. Two more round-trip bugs surfaced and were fixed
there: the import now respects a sheet’s `drop` list (a complete
export’s LabContacts `departments` was resolving before Departments
existed), and the ID server’s volatile per-instance counters
(`bika_setup:IDServerValues`) are denylisted.

**Version targeting.** Each sen8r release targets a specific SENAITE
version, recorded in `DESCRIPTION` (`Config/sen8r/senaite-version`) and
returned by
[`senaite_target_version()`](https://prcleary.github.io/sen8r/reference/senaite_target_version.md);
[`senaite_check_connection()`](https://prcleary.github.io/sen8r/reference/senaite_check_connection.md)
reports the instance version and whether it matches. This release
targets 2.6.0; later releases will target later SENAITE versions and
re-verify the write routes and field coverage.

## The training laboratory (Phase 21)

The shipped example is a full teaching-hospital laboratory distilled
from a real legacy export (the AIMS-AJK metadata dump, an older
`senaite_get(complete = TRUE)` workbook: raw API field names,
`.uid`/`.url` reference expansions, `➕`-joined multi-values).
`data-raw/build-example-lab.R` converts it: UIDs resolve to
titles/keywords/e-mails, parallel arrays expand into the child sheets,
inactive objects and the add-on’s own `senaite_ast_*` services are
dropped, people and the institution are pseudonymised, antibiotic
abbreviations become WHONET codes, and the GLASS-8 organisms, per-group
CLSI M100 training-subset breakpoints and matching AST panels are added.
The result ships as one CSV per sheet under `inst/extdata/example-lab/`;
[`senaite_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_example_workbook.md)
reads them. LOINC codes ship in `inst/extdata/loinc-mapping.csv` and
travel in the service description (`... | LOINC: <code>`, a convention,
not a SENAITE field).

Three findings from the live acceptance on 2.6.0 (import → re-run all
744 parent rows `unchanged` → export compare 0 differences):

- **The breakpoints datagrid requires every subfield.** A row with blank
  disk fields (or empty MIC thresholds) makes the *whole* grid fail to
  save — the create/update answers success, and the read-back
  verification is what catches it. Bisecting cumulative prefixes
  isolated the first blank-disk row. MIC-only agents now carry `0` (“not
  applicable”) in the disk fields; the S. pneumoniae oxacillin disk
  screen is documented in the table description rather than as a row
  with empty MICs.
- **The laboratory address `country` part returns HTTP 500** via restapi
  PATCH in every format tried
  (`'NoneType' object has no attribute 'get'`); the other address parts
  save. The engine now omits it from the write and the read-back
  expectation and messages it as a web-UI step.
- **References prefer the active object.** An inactive sample type
  sharing a title with an active one made title references ambiguous
  (sample types are keyed by *prefix*, so two labs’ “Stool” types
  coexist). `resolve_ref()` now applies the natural-key rule: a single
  active candidate wins; two active candidates still error.

## Testing sen8r

### Offline tests

Run the tests with:

``` r

devtools::test()
```

They need no SENAITE instance and no network:

- Every request goes through two internal functions,
  `senaite_get_json()` and `senaite_post_json()`. `local_fake_senaite()`
  in `tests/testthat/helper-http.R` replaces both, records each request,
  and answers it with responder functions written in the test.
- `local_fake_keyring()` in `helper-keyring.R` replaces the credential
  store with an in-memory one, so tests never touch Windows Credential
  Manager or a Linux keyring.
- `read_fixture()` reads responses captured from the test instance, so
  the tests use the shapes that SENAITE really returns.
- The tests of the two request functions themselves replace
  `httr::GET()` and `httr::POST()`.

Every bug fix should come with a test that fails without the fix.

### Live tests

Live tests talk to a real instance. They are skipped unless the
`SEN8R_TEST_PROFILE` environment variable names a profile saved with
[`senaite_set_profile()`](https://prcleary.github.io/sen8r/reference/senaite_set_profile.md)
and marked `test_instance = TRUE`. Add it to your `.Renviron` file (open
it with `usethis::edit_r_environ()`):

    SEN8R_TEST_PROFILE=lab-lan

Then run `devtools::test()`. Point this only at a disposable instance:
the live tests create and update objects, and the API cannot delete
content. Objects created by tests get names from `test_prefix()`, such
as `zz-sen8r-test-20261201120000`; roll the instance back to a snapshot
when a run leaves probe objects behind.

### Refreshing the fixtures

The JSON files in `tests/testthat/fixtures/` were captured by
`dev/capture-test-fixtures.R`. Refresh them when the supported SENAITE
version changes:

``` r

pkgload::load_all()
Sys.setenv(SEN8R_FIXTURE_PROFILE = "lab-lan")
source("dev/capture-test-fixtures.R")
```

The script only reads, and replaces the instance’s address with
`https://lims.example.org`. Review the files before committing them:
they must not contain real personal data. Then run the tests, because a
changed response may need a code change.

### Generated code

The getters in `R/getters.R` are generated by
`data-raw/generate-getters.R` from the type registry,
`inst/extdata/sen8r-setup-template.xlsx` by `data-raw/build-template.R`,
and the example laboratory (`inst/extdata/example-lab/*.csv`,
`inst/extdata/loinc-mapping.csv`) by
`data-raw/build-example-lab.R <legacy-export.xlsx>`. Edit the generator
or the registry, not the output, then regenerate the documentation with
`devtools::document()` and the shipped example workbook with
`dev/regenerate-example-workbook.R`.

### Continuous integration

GitHub Actions runs `R CMD check` for every push to `main` or `dev` and
for every pull request. It runs on Windows (current R) and Ubuntu
(development, current and previous R). The test-coverage workflow
reports coverage in its job summary. Live tests do not run on CI.
