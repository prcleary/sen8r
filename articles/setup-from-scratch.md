# Setting up a new SENAITE instance from scratch

This guide takes a **blank** SENAITE 2.6 instance to a working
laboratory using sen8r. Steps the API cannot do are marked **manual**.
The recommended route is a workbook, but it is not the only one:
individual
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
calls use exactly the same registry and write engine (see
[`vignette("microbiology-ast", package = "sen8r")`](https://prcleary.github.io/sen8r/articles/microbiology-ast.md)
for a complete command-by-command example, and
[`vignette("day-to-day", package = "sen8r")`](https://prcleary.github.io/sen8r/articles/day-to-day.md)
for one-off changes). sen8r is agnostic to the metadata — the type
registry plus your workbook or calls drive everything.

For the full field reference of every writable type, use
[`senaite_types()`](https://prcleary.github.io/sen8r/reference/senaite_types.md)
and `senaite_fields(type)`; they are generated from the registry, so
they never drift from the code.

## 1. Prerequisites (manual)

Install SENAITE and the add-ons you need, and create the Zope admin
account. This is instance/buildout setup, not something the API does:

- SENAITE 2.6 (core).
- Add-ons: `senaite.patient`, `senaite.ast`, `senaite.abx`,
  `senaite.microorganism`, `senaite.diagnosis` (as required).
- A Zope `admin` account.

Schema additions that are not part of an add-on (for example a
`glass_specimen` field on sample types) are also server-side steps.

## 2. Connect

``` r

library(sen8r)
senaite_set_profile(
  profile = "lab",
  base_url = "https://lims.example.org/senaite",
  username = "admin"
)
senaite_check_connection(profile = "lab")  # version, account, URL
senaite_addons(profile = "lab")            # which add-ons are installed
```

For a plain-HTTP instance on a local network add `allow_http = TRUE`;
mark a disposable instance with `test_instance = TRUE`.

## 3. Fill the workbook

``` r

senaite_write_template("setup.xlsx")
```

The template has a `Settings` sheet, one sheet per metadata type in
creation order, and the child-table sheets (`ResultOptions`,
`SpecRanges`, `TemplateServices`, `TemplatePartitions`, `Breakpoints`).
Fill the sheets your lab needs. Reference columns take a readable value
(a manager’s email, an antibiotic abbreviation) and are resolved to UIDs
on import. A bundled example — a full teaching-hospital laboratory (180
services, 7 departments, GLASS organisms with CLSI breakpoints and AST
panels), pseudonymised from a real export — is at
`system.file("extdata", "example-setup.xlsx", package = "sen8r")`; write
a fresh copy with `senaite_write_example_workbook("example.xlsx")`.

Services whose tests map to LOINC carry the code at the end of their
description (`... | LOINC: 2345-7`). That is a sen8r convention, not a
SENAITE field: the keyword-to-code table ships as
`system.file("extdata", "loinc-mapping.csv", package = "sen8r")` (LOINC
code, long common name, canonical UCUM unit). The mapping is a partial
training subset — verify codes against the current LOINC release before
clinical use.

The creation order is handled for you: laboratory → contacts → users →
departments → clients → sample types → services → AMR types →
profiles/templates. See `senaite_types(writable_only = TRUE)`.

### Settings: what the sheet can configure

The `Settings` sheet has one row per setting. A name is either a curated
name (`self_verification`, `auto_log_off`, `immediate_results_entry`,
`auto_verify_samples`, `show_lab_name_in_login`,
`categorize_sample_analyses`, `patient_gender_visible`,
`patient_require_mrn`, `patient_future_birthdate`) or a qualified
`<target>:<key>`:

| Target | What it is | Where to see the keys |
|----|----|----|
| `bika_setup` | The classic SENAITE setup object: sample/workflow defaults, ID formatting, e-mail bodies, sticker templates, locale | `/senaite/bika_setup` as JSON (`senaite_get("bikasetup", complete = TRUE)`) |
| `setup` | The Dexterity setup object: lab-name display, audit log, analysis defaults, site logo | `/senaite/setup` |
| `registry` | The Plone registry: the control panels (Mail, Date and Time, Language, Navigation, Markup, Security, HTML filtering), SENAITE’s own panels (SENAITE Registry, Patient, Impress) and every add-on setting | `GET /senaite/@registry/<key>`, or the paged `/senaite/@registry` (about 1900 keys on a stock instance) |

The value’s kind is inferred from the current value, so `true` is sent
as a real boolean and `60` as an integer. A blank value is a no-op, and
Settings are applied before any metadata.

**What works: any scalar setting** (boolean, integer, number or string)
on those three targets. Examples: `bika_setup:Currency`,
`bika_setup:DefaultNumberOfARsToAdd`, `setup:show_lab_name_in_login`,
`registry:plone.portal_timezone` (`Europe/London`),
`registry:plone.smtp_host`, `registry:plone.navigation_depth`,
`registry:plone.enable_self_reg`,
`registry:senaite.patient.gender_visible`,
`registry:senaite.impress.default_template`.

**What cannot be set from the sheet** (use the web UI or a deployment
step):

| Setting | Examples | Why |
|----|----|----|
| List or dict values | `bika_setup`: `Workdays`, `RejectionReasons`, `IDFormatting`, `DefaultSampleLifetime`, `DefaultTurnaroundTime`, `EmailBodySample*` (rich text). `registry`: `plone.markdown_extensions`, `plone.allowed_types`, navigation `displayed_types`, language `available_languages`, date/time `available_timezones`. | One text value per row has no list form. The sheet **refuses these with an error before writing** (nothing is changed), so set them in the web UI. |
| Server-validated choice values | Some registry keys reject a value outside their vocabulary (a bad date format returns HTTP 500). | The value must be one SENAITE accepts; the error is reported and nothing changes. |
| Password-like values | `registry:plone.smtp_pass` | Can be written, but not read back to compare. |
| Files | Site logo, control panel logo, skins/themes | Uploads, not text settings. |
| Non-settings | Add-ons installation, users/groups/roles, portal actions, content rules, ZODB maintenance/database/undo | These are objects or server operations, not key/value settings. |

The `Settings` sheet is for key/value settings only; the *objects* those
settings refer to (departments, services, templates, …) are on their own
sheets. `senaite_export_setup(complete = TRUE)` exports every scalar
setting across the three targets (qualified names), plus a `_meta`
record of the list/dict settings it cannot carry; the default export
keeps the curated names only.

### The type registry reference

The tables below are generated from the registry when this guide is
built, so they always match the code.
[`senaite_types()`](https://prcleary.github.io/sen8r/reference/senaite_types.md)
lists every writable type in creation order; `senaite_fields(type)`
lists its columns, the API key each is written to, whether it is
required or updatable, reference targets and fixed choices.

| type | sheet | key | framework | write_method |
|:---|:---|:---|:---|:---|
| laboratory | Laboratory | NA | AT | restapi |
| labcontact | LabContacts | email_address | AT | jsonapi |
| client | Clients | client_id | AT | jsonapi |
| containertype | ContainerTypes | title | DX | restapi |
| samplepreservation | Preservations | title | DX | restapi |
| samplematrix | SampleMatrices | title | DX | restapi |
| manufacturer | Manufacturers | title | DX | restapi |
| supplier | Suppliers | title | DX | restapi |
| instrumenttype | InstrumentTypes | title | DX | restapi |
| instrumentlocation | InstrumentLocations | title | DX | restapi |
| subgroup | SubGroups | title | DX | restapi |
| samplecondition | SampleConditions | title | DX | restapi |
| samplingdeviation | SamplingDeviations | title | DX | restapi |
| attachmenttype | AttachmentTypes | title | DX | restapi |
| batchlabel | BatchLabels | title | DX | restapi |
| label | Labels | title | DX | restapi |
| storagelocation | StorageLocations | title | DX | restapi |
| labproduct | LabProducts | title | DX | restapi |
| etiologicagent | EtiologicAgents | title | DX | restapi |
| disease | Diseases | code | DX | restapi |
| symptom | Symptoms | code | DX | restapi |
| interpretationtemplate | InterpretationTemplates | title | DX | restapi |
| antibioticclass | AntibioticClasses | title | DX | restapi |
| microorganismcategory | MicroorganismCategories | title | DX | restapi |
| department | Departments | department_id | DX | restapi |
| contact | ClientContacts | email_address | AT | jsonapi |
| samplecontainer | Containers | title | DX | restapi |
| sampletype | SampleTypes | prefix | DX | jsonapi |
| instrument | Instruments | title | AT | jsonapi |
| antibiotic | Antibiotics | title | DX | restapi |
| microorganism | Microorganisms | title | DX | restapi |
| samplepoint | SamplePoints | title | DX | restapi |
| method | Methods | title | AT | jsonapi |
| analysiscategory | AnalysisCategories | title | DX | restapi |
| analysisspec | AnalysisSpecs | title | AT | jsonapi |
| breakpointstable | BreakpointsTables | title | DX | restapi |
| analysisservice | AnalysisServices | keyword | AT | form |
| worksheettemplate | WorksheetTemplates | title | DX | jsonapi |
| astpanel | ASTPanels | title | DX | restapi |
| analysisprofile | AnalysisProfiles | profile_key | DX | restapi |
| sampletemplate | SampleTemplates | title | DX | restapi |
| referencedefinition | ReferenceDefinitions | title | AT | jsonapi |

Writable types, in creation order {.table}

#### laboratory

| column | kind | required | updatable | choices | help |
|:---|:---|:---|:---|:---|:---|
| name | text | FALSE | TRUE | NA | Laboratory name |
| email_address | text | FALSE | TRUE | NA |  |
| phone | text | FALSE | TRUE | NA |  |
| lab_url | text | FALSE | TRUE | NA |  |
| physical | address | FALSE | TRUE | NA | Via restapi PATCH; supply complete parts (a PATCH replaces the record) |
| postal | address | FALSE | TRUE | NA | Via restapi PATCH; supply complete parts (a PATCH replaces the record) |
| billing | address | FALSE | TRUE | NA | Invoicing address; via restapi PATCH like the other addresses |
| tax_number | text | FALSE | TRUE | NA | VAT number |
| fax | text | FALSE | TRUE | NA |  |
| account_type | text | FALSE | TRUE | NA |  |
| account_name | text | FALSE | TRUE | NA |  |
| account_number | text | FALSE | TRUE | NA |  |
| bank_name | text | FALSE | TRUE | NA |  |
| bank_branch | text | FALSE | TRUE | NA |  |
| confidence | integer | FALSE | TRUE | NA | Confidence level % reported with published results |
| laboratory_accredited | boolean | FALSE | TRUE | NA |  |
| accreditation_body | text | FALSE | TRUE | NA | Accreditation body abbreviation, e.g. SANAS |
| accreditation_body_url | text | FALSE | TRUE | NA |  |
| accreditation | text | FALSE | TRUE | NA | Accreditation standard, e.g. ISO 17025 |
| accreditation_reference | text | FALSE | TRUE | NA |  |
| accreditation_page_header | text | FALSE | TRUE | NA | Text shown on the accreditation page of reports |

#### labcontact

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| firstname | text | TRUE | TRUE | NA | NA | NA |  |
| surname | text | TRUE | TRUE | NA | NA | NA |  |
| email_address | text | FALSE | TRUE | NA | NA | NA |  |
| salutation | text | FALSE | TRUE | NA | NA | NA |  |
| middle_initial | text | FALSE | TRUE | NA | NA | NA |  |
| middle_name | text | FALSE | TRUE | NA | NA | NA |  |
| job_title | text | FALSE | TRUE | NA | NA | NA |  |
| business_phone | text | FALSE | TRUE | NA | NA | NA |  |
| business_fax | text | FALSE | TRUE | NA | NA | NA |  |
| home_phone | text | FALSE | TRUE | NA | NA | NA |  |
| mobile_phone | text | FALSE | TRUE | NA | NA | NA |  |
| physical | address | FALSE | TRUE | NA | NA | NA |  |
| postal | address | FALSE | TRUE | NA | NA | NA |  |
| departments | refs | FALSE | TRUE | department | title | NA | Department titles, separated by ‘;’ |
| default_department | ref | FALSE | TRUE | department | title | NA | Default department title; must be one of `departments` |
| username | text | FALSE | TRUE | NA | NA | NA | Linked login (set by LabUsers) |

#### client

| column | kind | required | updatable | choices | help |
|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA |  |
| client_id | text | TRUE | FALSE | NA | Unique client code (natural key) |
| email_address | text | FALSE | TRUE | NA |  |
| phone | text | FALSE | TRUE | NA |  |
| fax | text | FALSE | TRUE | NA |  |
| physical | address | FALSE | TRUE | NA |  |
| postal | address | FALSE | TRUE | NA |  |
| billing | address | FALSE | TRUE | NA | Invoicing address |
| tax_number | text | FALSE | TRUE | NA |  |
| bulk_discount | boolean | FALSE | TRUE | NA |  |
| member_discount_applies | boolean | FALSE | TRUE | NA |  |
| account_type | text | FALSE | TRUE | NA |  |
| account_name | text | FALSE | TRUE | NA |  |
| account_number | text | FALSE | TRUE | NA |  |
| bank_name | text | FALSE | TRUE | NA |  |
| bank_branch | text | FALSE | TRUE | NA |  |
| cc_emails | text | FALSE | TRUE | NA | Report e-mail CC addresses |
| default_decimal_mark | boolean | FALSE | TRUE | NA |  |
| decimal_mark | choice | FALSE | TRUE | NA |  |

#### containertype

| column      | kind | required | updatable | choices |
|:------------|:-----|:---------|:----------|:--------|
| title       | text | TRUE     | TRUE      | NA      |
| description | text | FALSE    | TRUE      | NA      |

#### samplepreservation

| column      | kind   | required | updatable | choices | help         |
|:------------|:-------|:---------|:----------|:--------|:-------------|
| title       | text   | TRUE     | TRUE      | NA      |              |
| category    | choice | TRUE     | TRUE      | NA      | field or lab |
| description | text   | FALSE    | TRUE      | NA      |              |

#### samplematrix

| column      | kind | required | updatable | choices |
|:------------|:-----|:---------|:----------|:--------|
| title       | text | TRUE     | TRUE      | NA      |
| description | text | FALSE    | TRUE      | NA      |

#### manufacturer

| column      | kind | required | updatable | choices |
|:------------|:-----|:---------|:----------|:--------|
| title       | text | TRUE     | TRUE      | NA      |
| description | text | FALSE    | TRUE      | NA      |

#### supplier

| column     | kind | required | updatable | choices |
|:-----------|:-----|:---------|:----------|:--------|
| title      | text | TRUE     | TRUE      | NA      |
| website    | text | FALSE    | TRUE      | NA      |
| remarks    | text | FALSE    | TRUE      | NA      |
| iban       | text | FALSE    | TRUE      | NA      |
| swift_code | text | FALSE    | TRUE      | NA      |

#### instrumenttype

| column      | kind | required | updatable | choices |
|:------------|:-----|:---------|:----------|:--------|
| title       | text | TRUE     | TRUE      | NA      |
| description | text | FALSE    | TRUE      | NA      |

#### instrumentlocation

| column      | kind | required | updatable | choices |
|:------------|:-----|:---------|:----------|:--------|
| title       | text | TRUE     | TRUE      | NA      |
| description | text | FALSE    | TRUE      | NA      |

#### subgroup

| column      | kind   | required | updatable | choices |
|:------------|:-------|:---------|:----------|:--------|
| title       | text   | TRUE     | TRUE      | NA      |
| sort_key    | number | FALSE    | TRUE      | NA      |
| description | text   | FALSE    | TRUE      | NA      |

#### samplecondition

| column      | kind | required | updatable | choices |
|:------------|:-----|:---------|:----------|:--------|
| title       | text | TRUE     | TRUE      | NA      |
| description | text | FALSE    | TRUE      | NA      |

#### samplingdeviation

| column      | kind | required | updatable | choices |
|:------------|:-----|:---------|:----------|:--------|
| title       | text | TRUE     | TRUE      | NA      |
| description | text | FALSE    | TRUE      | NA      |

#### attachmenttype

| column      | kind | required | updatable | choices |
|:------------|:-----|:---------|:----------|:--------|
| title       | text | TRUE     | TRUE      | NA      |
| description | text | FALSE    | TRUE      | NA      |

#### batchlabel

| column | kind | required | updatable | choices |
|:-------|:-----|:---------|:----------|:--------|
| title  | text | TRUE     | TRUE      | NA      |

#### label

| column      | kind | required | updatable | choices |
|:------------|:-----|:---------|:----------|:--------|
| title       | text | TRUE     | TRUE      | NA      |
| description | text | FALSE    | TRUE      | NA      |

#### storagelocation

| column               | kind | required | updatable | choices |
|:---------------------|:-----|:---------|:----------|:--------|
| title                | text | TRUE     | TRUE      | NA      |
| description          | text | FALSE    | TRUE      | NA      |
| site_title           | text | FALSE    | TRUE      | NA      |
| site_code            | text | FALSE    | TRUE      | NA      |
| site_description     | text | FALSE    | TRUE      | NA      |
| location_title       | text | FALSE    | TRUE      | NA      |
| location_code        | text | FALSE    | TRUE      | NA      |
| location_description | text | FALSE    | TRUE      | NA      |
| location_type        | text | FALSE    | TRUE      | NA      |
| shelf_title          | text | FALSE    | TRUE      | NA      |
| shelf_code           | text | FALSE    | TRUE      | NA      |
| shelf_description    | text | FALSE    | TRUE      | NA      |

#### labproduct

| column            | kind | required | updatable | choices | help          |
|:------------------|:-----|:---------|:----------|:--------|:--------------|
| title             | text | TRUE     | TRUE      | NA      |               |
| description       | text | FALSE    | TRUE      | NA      |               |
| labproduct_price  | text | FALSE    | TRUE      | NA      |               |
| labproduct_volume | text | FALSE    | TRUE      | NA      |               |
| labproduct_unit   | text | FALSE    | TRUE      | NA      |               |
| labproduct_vat    | text | FALSE    | TRUE      | NA      | VAT % as text |

#### etiologicagent

| column      | kind | required | updatable | choices |
|:------------|:-----|:---------|:----------|:--------|
| title       | text | TRUE     | TRUE      | NA      |
| description | text | FALSE    | TRUE      | NA      |

#### disease

| column      | kind | required | updatable | choices | help                              |
|:------------|:-----|:---------|:----------|:--------|:----------------------------------|
| code        | text | TRUE     | FALSE     | NA      | Unique disease code (natural key) |
| title       | text | TRUE     | TRUE      | NA      |                                   |
| description | text | FALSE    | TRUE      | NA      |                                   |

#### symptom

| column | kind | required | updatable | choices | help |
|:---|:---|:---|:---|:---|:---|
| code | text | TRUE | FALSE | NA | Unique symptom code (natural key) |
| title | text | TRUE | TRUE | NA |  |
| description | text | FALSE | TRUE | NA |  |
| gender | choice | FALSE | TRUE | m\|f\|t\|d | m man, f woman, t transgender, d diverse (blank = not specified) |
| severity_levels | boolean | FALSE | TRUE | NA | Permit severity levels (none/mild/moderate/severe) |

#### interpretationtemplate

| column      | kind | required | updatable | choices |
|:------------|:-----|:---------|:----------|:--------|
| title       | text | TRUE     | TRUE      | NA      |
| description | text | FALSE    | TRUE      | NA      |
| text        | text | FALSE    | TRUE      | NA      |

#### antibioticclass

| column      | kind | required | updatable | choices |
|:------------|:-----|:---------|:----------|:--------|
| title       | text | TRUE     | TRUE      | NA      |
| description | text | FALSE    | TRUE      | NA      |

#### microorganismcategory

| column      | kind | required | updatable | choices |
|:------------|:-----|:---------|:----------|:--------|
| title       | text | TRUE     | TRUE      | NA      |
| description | text | FALSE    | TRUE      | NA      |

#### department

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |  |
| department_id | text | TRUE | FALSE | NA | NA | NA | Unique department code (natural key) |
| manager | ref | TRUE | TRUE | labcontact | email_address | NA | Manager’s lab-contact email |
| description | text | FALSE | TRUE | NA | NA | NA |  |

#### contact

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| client | ref | TRUE | TRUE | client | client_id | NA | Client code (the contact is created inside it) |
| firstname | text | TRUE | TRUE | NA | NA | NA |  |
| surname | text | TRUE | TRUE | NA | NA | NA |  |
| email_address | text | FALSE | TRUE | NA | NA | NA |  |
| job_title | text | FALSE | TRUE | NA | NA | NA |  |
| business_phone | text | FALSE | TRUE | NA | NA | NA |  |
| salutation | text | FALSE | TRUE | NA | NA | NA |  |
| middle_initial | text | FALSE | TRUE | NA | NA | NA |  |
| middle_name | text | FALSE | TRUE | NA | NA | NA |  |
| department | text | FALSE | TRUE | NA | NA | NA |  |
| business_fax | text | FALSE | TRUE | NA | NA | NA |  |
| home_phone | text | FALSE | TRUE | NA | NA | NA |  |
| mobile_phone | text | FALSE | TRUE | NA | NA | NA |  |
| physical | address | FALSE | TRUE | NA | NA | NA |  |
| postal | address | FALSE | TRUE | NA | NA | NA |  |

#### samplecontainer

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |  |
| description | text | FALSE | TRUE | NA | NA | NA |  |
| containertype | ref | FALSE | TRUE | containertype | title | NA |  |
| preservation | ref | FALSE | TRUE | samplepreservation | title | NA | Required when the container is pre-preserved |
| capacity | text | FALSE | TRUE | NA | NA | NA |  |
| pre_preserved | boolean | FALSE | TRUE | NA | NA | NA |  |
| security_seal_intact | boolean | FALSE | TRUE | NA | NA | NA |  |

#### sampletype

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |  |
| description | text | FALSE | TRUE | NA | NA | NA |  |
| prefix | text | TRUE | FALSE | NA | NA | NA | Unique sample-type prefix (natural key) |
| min_volume | text | TRUE | TRUE | NA | NA | NA |  |
| hazardous | boolean | FALSE | TRUE | NA | NA | NA |  |
| sample_matrix | ref | FALSE | TRUE | samplematrix | title | NA | Sample matrix title; set via restapi (a DX reference) |
| container_type | ref | FALSE | TRUE | containertype | title | NA | Default container type title; set via restapi (a DX reference) |

#### instrument

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |  |
| supplier | ref | TRUE | TRUE | supplier | title | NA |  |
| instrumenttype | ref | TRUE | TRUE | instrumenttype | title | NA |  |
| manufacturer | ref | TRUE | TRUE | manufacturer | title | NA |  |
| instrumentlocation | ref | FALSE | TRUE | instrumentlocation | title | NA |  |
| method | ref | FALSE | TRUE | method | title | NA |  |
| asset_number | text | FALSE | TRUE | NA | NA | NA |  |
| description | text | FALSE | TRUE | NA | NA | NA |  |
| model | text | FALSE | TRUE | NA | NA | NA |  |
| serial_no | text | FALSE | TRUE | NA | NA | NA |  |
| installation_date | text | FALSE | TRUE | NA | NA | NA | ISO 8601 with offset, e.g. 2026-01-31T09:00:00+00:00 |
| dispose_until_next_calibration | boolean | FALSE | TRUE | NA | NA | NA |  |
| inlab_calibration_procedure | text | FALSE | TRUE | NA | NA | NA |  |
| preventive_maintenance_procedure | text | FALSE | TRUE | NA | NA | NA |  |

#### antibiotic

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |  |
| abbreviation | text | TRUE | TRUE | NA | NA | NA | WHONET code recommended, e.g. AMP, GEN, CIP |
| antibiotic_class | ref | FALSE | TRUE | antibioticclass | title | NA |  |
| extrapolated_antibiotics | refs | FALSE | TRUE | antibiotic | abbreviation | NA | Antibiotic abbreviations, separated by ‘;’ |
| description | text | FALSE | TRUE | NA | NA | NA |  |

#### microorganism

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |  |
| category | ref | FALSE | TRUE | microorganismcategory | title | NA |  |
| gram_stain | choice | FALSE | TRUE | NA | NA | NA | gram+ or gram- |
| shape | choice | FALSE | TRUE | NA | NA | NA | coccus, rod, … |
| glass | boolean | FALSE | TRUE | NA | NA | NA |  |
| multi_resistant | boolean | FALSE | TRUE | NA | NA | NA |  |
| mro_phenotype | text | FALSE | TRUE | NA | NA | NA |  |
| description | text | FALSE | TRUE | NA | NA | NA |  |

#### samplepoint

| column       | kind    | required | updatable | to         | match | choices |
|:-------------|:--------|:---------|:----------|:-----------|:------|:--------|
| title        | text    | TRUE     | TRUE      | NA         | NA    | NA      |
| description  | text    | FALSE    | TRUE      | NA         | NA    | NA      |
| sample_types | refs    | FALSE    | TRUE      | sampletype | title | NA      |
| composite    | boolean | FALSE    | TRUE      | NA         | NA    | NA      |

#### method

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |  |
| description | text | FALSE | TRUE | NA | NA | NA |  |
| method_id | text | FALSE | TRUE | NA | NA | NA | Short method identifier |
| accredited | boolean | FALSE | TRUE | NA | NA | NA |  |
| instructions | text | FALSE | TRUE | NA | NA | NA | Rich text as HTML, as shown in the web UI |
| calculations | refs | FALSE | TRUE | calculation | title | NA | Calculation titles, separated by ‘;’ |

#### analysiscategory

| column      | kind   | required | updatable | to         | match | choices |
|:------------|:-------|:---------|:----------|:-----------|:------|:--------|
| title       | text   | TRUE     | TRUE      | NA         | NA    | NA      |
| department  | ref    | TRUE     | TRUE      | department | title | NA      |
| description | text   | FALSE    | TRUE      | NA         | NA    | NA      |
| comments    | text   | FALSE    | TRUE      | NA         | NA    | NA      |
| sort_key    | number | FALSE    | TRUE      | NA         | NA    | NA      |

#### analysisspec

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA | Spec title (natural key); may differ from the sample type |
| description | text | FALSE | TRUE | NA | NA | NA |  |
| sampletype | ref | TRUE | TRUE | sampletype | title | NA | Sample type title the spec applies to |
| spec_ranges | child | FALSE | TRUE | NA | NA | NA |  |
| keyword | text | TRUE | TRUE | NA | NA | NA |  |
| min | text | FALSE | TRUE | NA | NA | NA |  |
| max | text | FALSE | TRUE | NA | NA | NA |  |

#### breakpointstable

| column | kind | required | updatable | to | match | choices |
|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |
| description | text | FALSE | TRUE | NA | NA | NA |
| breakpoints | child | FALSE | TRUE | NA | NA | NA |
| antibiotic | ref | TRUE | TRUE | antibiotic | abbreviation | NA |
| microorganism | ref | TRUE | TRUE | microorganismcategory | title | NA |
| mic_s | number | FALSE | TRUE | NA | NA | NA |
| mic_r | number | FALSE | TRUE | NA | NA | NA |
| disk_content | integer | FALSE | TRUE | NA | NA | NA |
| diameter_s | integer | FALSE | TRUE | NA | NA | NA |
| diameter_r | integer | FALSE | TRUE | NA | NA | NA |

#### analysisservice

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |  |
| keyword | text | TRUE | FALSE | NA | NA | NA | Unique service keyword (natural key) |
| category | ref | TRUE | TRUE | analysiscategory | title | NA |  |
| department | ref | FALSE | TRUE | department | title | NA |  |
| point_of_capture | choice | FALSE | TRUE | NA | NA | NA | lab or ast |
| result_type | choice | FALSE | TRUE | NA | NA | numeric\|string\|text\|select\|multiselect\|multiselect_duplicates\|multichoice\|date\|datetime | numeric, string, text, select, multiselect, … |
| unit | text | FALSE | TRUE | NA | NA | NA |  |
| short_title | text | FALSE | TRUE | NA | NA | NA |  |
| default_result | text | FALSE | TRUE | NA | NA | NA | Set after create (the create-time validator rejects it) |
| precision | integer | FALSE | TRUE | NA | NA | NA |  |
| sort_key | number | FALSE | TRUE | NA | NA | NA |  |
| price | number | FALSE | TRUE | NA | NA | NA | e.g. 8.50 |
| bulk_price | number | FALSE | TRUE | NA | NA | NA |  |
| vat | number | FALSE | TRUE | NA | NA | NA | VAT % e.g. 20.00 |
| commercial_id | text | FALSE | TRUE | NA | NA | NA |  |
| protocol_id | text | FALSE | TRUE | NA | NA | NA |  |
| lower_detection_limit | text | FALSE | TRUE | NA | NA | NA |  |
| upper_detection_limit | text | FALSE | TRUE | NA | NA | NA |  |
| exponential_format_precision | integer | FALSE | TRUE | NA | NA | NA |  |
| number_of_required_verifications | integer | FALSE | TRUE | NA | NA | NA |  |
| accredited | boolean | FALSE | TRUE | NA | NA | NA |  |
| attachment_required | boolean | FALSE | TRUE | NA | NA | NA |  |
| hidden | boolean | FALSE | TRUE | NA | NA | NA |  |
| scientific_name | boolean | FALSE | TRUE | NA | NA | NA |  |
| manual_entry_of_results | boolean | FALSE | TRUE | NA | NA | NA |  |
| instrument_entry_of_results | boolean | FALSE | TRUE | NA | NA | NA |  |
| allow_manual_detection_limit | boolean | FALSE | TRUE | NA | NA | NA |  |
| allow_manual_uncertainty | boolean | FALSE | TRUE | NA | NA | NA |  |
| precision_from_uncertainty | boolean | FALSE | TRUE | NA | NA | NA |  |
| remarks | text | FALSE | TRUE | NA | NA | NA |  |
| description | text | FALSE | TRUE | NA | NA | NA | Description shown in listings and search results |
| duplicate_variation | number | FALSE | TRUE | NA | NA | NA | Duplicate variation alert threshold (%) |
| self_verification | integer | FALSE | TRUE | NA | NA | NA | -1 = system default, 0 = no, 1 = yes |
| lower_limit_of_quantification | number | FALSE | TRUE | NA | NA | NA | LLOQ |
| upper_limit_of_quantification | number | FALSE | TRUE | NA | NA | NA | ULOQ |
| detection_limit_selector | boolean | FALSE | TRUE | NA | NA | NA | Display a detection-limit selector at result entry |
| result_options_sorting | choice | FALSE | TRUE | NA | NA | ResultValue-asc\|ResultValue-desc\|ResultText-asc\|ResultText-desc | Order of predefined results at result entry |
| method | ref | FALSE | TRUE | method | title | NA | Default method title; include it in the available methods |
| methods | refs | FALSE | TRUE | method | title | NA | Available method titles, separated by ‘;’ |
| instrument | ref | FALSE | TRUE | instrument | title | NA | Default instrument title |
| instruments | refs | FALSE | TRUE | instrument | title | NA | Available instrument titles, separated by ‘;’ |
| max_time_allowed | duration | FALSE | TRUE | NA | NA | NA | Maximum turn-around time: list(days, hours, minutes) or a bare day count; workbook columns max_time_allowed_days/\_hours/\_minutes |
| max_holding_time | duration | FALSE | TRUE | NA | NA | NA | Maximum holding (stability) time: list(days, hours, minutes) or a bare day count; workbook columns max_holding_time_days/\_hours/\_minutes |
| unit_choices | child | FALSE | TRUE | NA | NA | NA |  |
| value | text | TRUE | TRUE | NA | NA | NA |  |
| uncertainties | child | FALSE | TRUE | NA | NA | NA |  |
| intercept_min | text | TRUE | TRUE | NA | NA | NA |  |
| intercept_max | text | TRUE | TRUE | NA | NA | NA |  |
| errorvalue | text | TRUE | TRUE | NA | NA | NA | Uncertainty value, optionally with ‘%’ |
| interim_fields | child | FALSE | TRUE | NA | NA | NA |  |
| keyword | text | TRUE | TRUE | NA | NA | NA |  |
| title | text | TRUE | TRUE | NA | NA | NA |  |
| value | text | FALSE | TRUE | NA | NA | NA |  |
| choices | list | FALSE | TRUE | NA | NA | NA | Choice labels, separated by ‘;’ |
| result_type | text | FALSE | TRUE | NA | NA | NA |  |
| hidden | boolean | FALSE | TRUE | NA | NA | NA |  |
| allow_empty | boolean | FALSE | TRUE | NA | NA | NA |  |
| unit | text | FALSE | TRUE | NA | NA | NA |  |
| report | boolean | FALSE | TRUE | NA | NA | NA |  |
| wide | boolean | FALSE | TRUE | NA | NA | NA |  |
| conditions | child | FALSE | TRUE | NA | NA | NA |  |
| title | text | TRUE | TRUE | NA | NA | NA |  |
| description | text | FALSE | TRUE | NA | NA | NA |  |
| required | boolean | FALSE | TRUE | NA | NA | NA |  |
| type | text | FALSE | TRUE | NA | NA | NA | boolean, string, … as in the web UI |
| choices | list | FALSE | TRUE | NA | NA | NA | Choice labels, separated by ‘;’ |
| default | text | FALSE | TRUE | NA | NA | NA |  |
| result_options | child | FALSE | TRUE | NA | NA | NA |  |
| result_value | text | TRUE | TRUE | NA | NA | NA |  |
| result_text | text | TRUE | TRUE | NA | NA | NA |  |

#### worksheettemplate

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |  |
| description | text | FALSE | TRUE | NA | NA | NA |  |
| restrict_to_method | ref | FALSE | TRUE | method | title | NA | Method title to restrict services/instruments to; set via restapi (a DX reference) |
| instrument | ref | FALSE | TRUE | instrument | title | NA | Preferred instrument title; set via restapi (a DX reference) |
| num_of_positions | integer | FALSE | TRUE | NA | NA | NA |  |

#### astpanel

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |  |
| description | text | FALSE | TRUE | NA | NA | NA |  |
| method | choice | TRUE | TRUE | NA | NA | NA | diffusion_disk or mic |
| antibiotics | refs | FALSE | TRUE | antibiotic | abbreviation | NA | Antibiotic abbreviations, separated by ‘;’ |
| microorganisms | refs | FALSE | TRUE | microorganism | title | NA | Microorganism titles, separated by ‘;’ |
| breakpoints_table | ref | FALSE | TRUE | breakpointstable | title | NA |  |
| disk_content | boolean | FALSE | TRUE | NA | NA | NA |  |
| zone_size | boolean | FALSE | TRUE | NA | NA | NA |  |
| mic_value | boolean | FALSE | TRUE | NA | NA | NA |  |
| selective_reporting | boolean | FALSE | TRUE | NA | NA | NA |  |

#### analysisprofile

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |  |
| profile_key | text | TRUE | FALSE | NA | NA | NA | Unique profile key (natural key) |
| description | text | FALSE | TRUE | NA | NA | NA |  |
| commercial_id | text | FALSE | TRUE | NA | NA | NA | Commercial ID used for accounting |
| use_analysis_profile_price | boolean | FALSE | TRUE | NA | NA | NA | Use the profile price instead of the analyses’ prices |
| analysis_profile_price | decimal | FALSE | TRUE | NA | NA | NA | Profile price excluding VAT (a Decimal: sent as text, SENAITE rejects JSON numbers) |
| analysis_profile_vat | decimal | FALSE | TRUE | NA | NA | NA | VAT % added to the profile price (a Decimal: sent as text) |
| sample_types | refs | FALSE | TRUE | sampletype | title | NA | Sample type titles the profile supports, separated by ‘;’ (blank = all; read back via restapi - the JSON API omits this field) |
| services | refgrid | FALSE | TRUE | analysisservice | keyword | NA | Service keywords, separated by ‘;’ |

#### sampletemplate

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |  |
| description | text | FALSE | TRUE | NA | NA | NA |  |
| samplepoint | ref | FALSE | TRUE | samplepoint | title | NA | Sample point the template is for |
| sampletype | ref | FALSE | TRUE | sampletype | title | NA | Sample type the template is for |
| composite | boolean | FALSE | TRUE | NA | NA | NA |  |
| sampling_required | boolean | FALSE | TRUE | NA | NA | NA | Sample collected by the laboratory (sampling workflow) |
| auto_partition | boolean | FALSE | TRUE | NA | NA | NA |  |
| services | child | FALSE | TRUE | NA | NA | NA |  |
| service | ref | TRUE | TRUE | analysisservice | keyword | NA |  |
| part_id | text | FALSE | TRUE | NA | NA | NA |  |
| hidden | boolean | FALSE | TRUE | NA | NA | NA |  |
| partitions | child | FALSE | TRUE | NA | NA | NA |  |
| part_id | text | TRUE | TRUE | NA | NA | NA |  |
| sampletype | ref | FALSE | TRUE | sampletype | title | NA |  |
| container | ref | FALSE | TRUE | samplecontainer | title | NA |  |
| preservation | ref | FALSE | TRUE | samplepreservation | title | NA |  |

#### referencedefinition

| column | kind | required | updatable | to | match | choices | help |
|:---|:---|:---|:---|:---|:---|:---|:---|
| title | text | TRUE | TRUE | NA | NA | NA |  |
| description | text | FALSE | TRUE | NA | NA | NA |  |
| blank | boolean | FALSE | TRUE | NA | NA | NA | Reference values are zero or ‘blank’ |
| hazardous | boolean | FALSE | TRUE | NA | NA | NA |  |
| reference_results | child | FALSE | TRUE | NA | NA | NA | Expected result range per analysis service |
| service | ref | TRUE | TRUE | analysisservice | keyword | NA |  |
| result | text | FALSE | TRUE | NA | NA | NA | Expected result |
| min | text | FALSE | TRUE | NA | NA | NA |  |
| max | text | FALSE | TRUE | NA | NA | NA |  |
| error | text | FALSE | TRUE | NA | NA | NA | Permitted error % |

## 4. Check and dry-run

``` r

senaite_check_workbook("setup.xlsx")                    # offline; zero rows = ready
senaite_import_workbook("setup.xlsx", dry_run = TRUE, profile = "lab")  # the plan
```

The offline check validates required values, unknown columns, duplicate
natural keys and cross-sheet references without contacting the instance.
The dry run shows what would be created or changed.

## 5. Import

``` r

senaite_import_workbook("setup.xlsx", dry_run = FALSE, profile = "lab")
```

Objects are created/updated in dependency order and each is read back to
verify it was saved as sent. Under the default `if_exists = "update"`
this is an upsert by natural key: re-running the same workbook is safe,
matching metadata/setting rows report `unchanged`, and nothing is
duplicated. The extent of that guarantee is narrower than “the instance
now equals the workbook”: the import is not transactional (rows written
before a failure stay written, so fix the cause and re-run to resume),
it never deletes objects absent from the workbook, and blank cells leave
stored values alone instead of clearing them. See
[`vignette("workbook-import", package = "sen8r")`](https://prcleary.github.io/sen8r/articles/workbook-import.md)
for the full idempotence account, including child-grid replacement and
the `skip`/`error` modes.

## 6. Lab users

``` r

u <- senaite_create_lab_user(
  username = "carol", fullname = "Carol Analyst",
  email = "carol.analyst@example.org",
  groups = "Analysts", contact = "carol.analyst@example.org",
  profile = "lab", dry_run = FALSE
)
u$password  # generated once; store it now
```

`carol.analyst@example.org` is one of the contacts in the example
workbook; use an email that already exists as a lab or client contact on
your instance.

A contact can be a lab contact or a client contact (both get a login).
For an existing account this is still safe to re-run: the account is
reused, its groups and contact link are re-applied, and the password is
left alone unless `reset_password = TRUE` (stored name/email are not
updated).

## 7. Manual steps (the API cannot do these)

Set these in the web interface (all low-volume or optional):

- The Laboratory **Supervisor** reference (one field), the `country`
  part of the Laboratory address (the API rejects it; the other parts
  save), and the accreditation **logo** (an image upload).
- **Supplier** tax number, phones, e-mail, account/bank details and
  address: probed on 2.6.0 — they do not persist through the API
  (website, remarks, IBAN and SWIFT code do).
- **Sample-point** sample-types (an optional filter; a point without it
  still works), **location/elevation/sampling frequency** and its
  attachment file.
- The sample-type **retention period** (it defaults from the
  `DefaultSampleLifetime` setup value and is edited in the web UI) and
  its **sticker-template defaults** (a datagrid the API cannot save).
- **Worksheet-template layout and services** (a position grid; set it in
  the web UI), **interpretation-template links**, and image/file fields
  generally (a lab contact’s signature, an instrument’s photo and
  certificate, a method’s document).
- **Calculations** and linking a calculation to a service (a SENAITE
  `setFormula` bug; an advanced feature the AMR workflow does not
  require).
- Editing the **Department of the add-on-created AST services** (rarely
  needed; services sen8r creates are fully writable).
- **Report templates** and **dynamic analysis specs** (file uploads).
- Applying an **AST panel to a sample** uses a browser view.

Everything else - including linking profiles to services, services to
departments, service fields and result options, sample-type matrix,
template partitions, addresses and settings - is automatable. The
write-coverage evidence for each item is in
[`vignette("senaite-api", package = "sen8r")`](https://prcleary.github.io/sen8r/articles/senaite-api.md).

## 8. Verify

``` r

senaite_export_setup("exported.xlsx", profile = "lab")
senaite_compare_workbooks("setup.xlsx", "exported.xlsx")  # zero rows = match
```

The export writes the instance’s setup back to the workbook format so
you can compare or back it up.
[`senaite_compare_workbooks()`](https://prcleary.github.io/sen8r/reference/senaite_compare_workbooks.md)
checks every non-blank input cell against the export
(case-insensitively, numerically, and `;` lists as sets) and reports any
difference with both values. `complete = TRUE` exports everything
available for moving to a new instance (all fields, every scalar
setting, lab user accounts).

## 9. Migrating an existing instance to a blank one

A complete export is a migration package: it carries the metadata, every
scalar site setting and the user accounts, in the same workbook format
the import reads.

``` r

# On the source instance: export everything.
senaite_export_setup("migration.xlsx", profile = "source", complete = TRUE)
senaite_check_workbook("migration.xlsx")          # zero rows = ready

# On the blank target: dry-run first, then import.
senaite_import_workbook("migration.xlsx", profile = "target", dry_run = TRUE)
senaite_import_workbook("migration.xlsx", profile = "target", dry_run = FALSE)
```

What the complete export does with settings:

- Every **scalar** setting across `bika_setup`, `setup` and the Plone
  registry is exported under its qualified `target:key` name (or its
  curated friendly name). Re-importing into the source reports each one
  `unchanged`.
- **List/dict** settings (e.g. `Workdays`, `IDFormatting`, the e-mail
  bodies) cannot be held in one text cell, so they are **not** exported;
  they are listed in the `_meta` sheet and announced as web-UI steps.
  Set them on the target by hand.
- **Volatile / per-instance** keys (UIDs, timestamps, ids) and Plone
  system/generated namespaces (resource registry, bundles, querystring
  definitions) are excluded: they are not portable configuration.
- **Deactivated objects** are not exported (they are not part of the
  working configuration, and an inactive duplicate would collide with
  the active key).

The export **messages the manual steps** that remain for every type it
exported, so nothing is a surprise: the laboratory supervisor,
sample-point/sample-type web-UI fields, supplier bank details,
image/file fields, calculations, and the report-template / dynamic-spec
/ add-on deployment steps. The same notes appear on individual writes
and on import. After importing, walk the announced checklist on the
target, then verify with a fresh export and
[`senaite_compare_workbooks()`](https://prcleary.github.io/sen8r/reference/senaite_compare_workbooks.md).

See also
[`vignette("workbook-import", package = "sen8r")`](https://prcleary.github.io/sen8r/articles/workbook-import.md)
for the implementer’s view,
[`vignette("microbiology-ast", package = "sen8r")`](https://prcleary.github.io/sen8r/articles/microbiology-ast.md)
for the same setup with individual commands, and (in a source checkout)
`dev/e2e-walkthrough.md` for the scripted acceptance run.
