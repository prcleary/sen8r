# Every type, with a realistic example

This guide gives one realistic example for every type the workbook and
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
can write, in creation order. The values come from the shipped example
laboratory (\[senaite_example_workbook()\]) — a full teaching-hospital
lab — and the field lists come from the type registry
(\[senaite_fields()\]), so both always match the code. Where a sheet
carries many rows, the guide shows the first two (child tables: the
first six); the workbook carries them all. Use
\[senaite_write_example_workbook()\] to save an editable copy.

### How to read the examples

Each section shows the workbook sheet, the registry’s natural key and
dependencies, the fields the sheet accepts, and the values from the
example workbook as a
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
call. These rules apply throughout:

- **References are readable values**, not UIDs: a service’s category is
  `"Microbiology"`, a department’s manager is an email address, an
  antibiotic class is a title. `;` separates multiple references.
- **A blank field leaves the existing value unchanged.** The snippets
  show only the fields the example fills. Omitting a field never clears
  it.
- **These are upserts, not blind inserts.**
  [`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
  with the default `if_exists = "update"` matches the natural key:
  absent → `create`, identical → `unchanged`, different supplied values
  → `update` in place. Re-running a snippet is safe. (The two
  convenience creators
  [`senaite_create_department()`](https://prcleary.github.io/sen8r/reference/senaite_create_department.md)/[`senaite_create_lab_contact()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_contact.md)
  are exceptions: see below.)
- **Direct calls use R types.** Booleans are `TRUE`/`FALSE` and numbers
  are unquoted, as in the AST/microbiology calls below. Workbook cells
  hold the same values as text; the importer converts them.
- **Order matters.** Tables are in creation order; a reference target
  must exist first.
  [`senaite_import_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_import_workbook.md)
  handles the order for you.

### Workbook sheets, in creation order

#### Settings

Site settings. Friendly names and `<target>:<key>` names are both
accepted; a blank value leaves the setting unchanged. See the
workbook-import guide for the qualified form.

| row | field   | value                                        |
|----:|:--------|:---------------------------------------------|
|   1 | setting | self_verification                            |
|   1 | value   | true                                         |
|   2 | setting | auto_log_off                                 |
|   2 | value   | 99                                           |
|   3 | setting | show_lab_name_in_login                       |
|   3 | value   | true                                         |
|   4 | setting | patient_gender_visible                       |
|   4 | value   | true                                         |
|   5 | setting | patient_require_mrn                          |
|   5 | value   | true                                         |
|   6 | setting | patient_future_birthdate                     |
|   6 | value   | false                                        |
|   7 | setting | bika_setup:SampleAnalysesRequired            |
|   7 | value   | true                                         |
|   8 | setting | bika_setup:DashboardByDefault                |
|   8 | value   | true                                         |
|   9 | setting | bika_setup:CategoriseAnalysisServices        |
|   9 | value   | true                                         |
|  10 | setting | bika_setup:NumberOfRequiredVerifications     |
|  10 | value   | 1                                            |
|  11 | setting | bika_setup:RestrictWorksheetManagement       |
|  11 | value   | true                                         |
|  12 | setting | bika_setup:AutoPrintStickers                 |
|  12 | value   | receive                                      |
|  13 | setting | bika_setup:ScientificNotationReport          |
|  13 | value   | 1                                            |
|  14 | setting | bika_setup:PrintingWorkflowEnabled           |
|  14 | value   | true                                         |
|  15 | setting | bika_setup:DefaultNumberOfARsToAdd           |
|  15 | value   | 1                                            |
|  16 | setting | bika_setup:ScientificNotationResults         |
|  16 | value   | 1                                            |
|  17 | setting | bika_setup:ShowPrices                        |
|  17 | value   | true                                         |
|  18 | setting | bika_setup:ResultsDecimalMark                |
|  18 | value   | .                                            |
|  19 | setting | bika_setup:AllowToSubmitNotAssigned          |
|  19 | value   | true                                         |
|  20 | setting | bika_setup:AlwaysCCResponsiblesInReportEmail |
|  20 | value   | true                                         |
|  21 | setting | bika_setup:MaxNumberOfSamplesAdd             |
|  21 | value   | 10                                           |
|  22 | setting | bika_setup:MinimumResults                    |
|  22 | value   | 5                                            |
|  23 | setting | bika_setup:AutoreceiveSamples                |
|  23 | value   | true                                         |
|  24 | setting | bika_setup:ShowPartitions                    |
|  24 | value   | true                                         |
|  25 | setting | bika_setup:EnableAnalysisRemarks             |
|  25 | value   | true                                         |
|  26 | setting | bika_setup:ExponentialFormatThreshold        |
|  26 | value   | 7                                            |
|  27 | setting | bika_setup:TypeOfmultiVerification           |
|  27 | value   | self_multi_enabled                           |
|  28 | setting | bika_setup:AutoVerifySamples                 |
|  28 | value   | true                                         |
|  29 | setting | bika_setup:DefaultNumberOfCopies             |
|  29 | value   | 2                                            |
|  30 | setting | bika_setup:DecimalMark                       |
|  30 | value   | .                                            |

#### Laboratory

Portal type `Laboratory`; natural key none (singleton); depends on
nothing; write method `restapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| name | text |  |  |  | Laboratory name |
| email_address | text |  |  |  |  |
| phone | text |  |  |  |  |
| lab_url | text |  |  |  |  |
| physical | address |  |  |  | Via restapi PATCH; supply complete parts (a PATCH replaces the record) |
| postal | address |  |  |  | Via restapi PATCH; supply complete parts (a PATCH replaces the record) |
| billing | address |  |  |  | Invoicing address; via restapi PATCH like the other addresses |
| tax_number | text |  |  |  | VAT number |
| fax | text |  |  |  |  |
| account_type | text |  |  |  |  |
| account_name | text |  |  |  |  |
| account_number | text |  |  |  |  |
| bank_name | text |  |  |  |  |
| bank_branch | text |  |  |  |  |
| confidence | integer |  |  |  | Confidence level % reported with published results |
| laboratory_accredited | boolean |  |  |  |  |
| accreditation_body | text |  |  |  | Accreditation body abbreviation, e.g. SANAS |
| accreditation_body_url | text |  |  |  |  |
| accreditation | text |  |  |  | Accreditation standard, e.g. ISO 17025 |
| accreditation_reference | text |  |  |  |  |
| accreditation_page_header | text |  |  |  | Text shown on the accreditation page of reports |

## Laboratory (singleton)

``` r

senaite_create("laboratory", list(
  name = "Example Teaching Laboratory",
  email_address = "lab@example.org",
  phone = "+44 20 7946 0000",
  lab_url = "https://lims.example.org",
  physical_address = "1 Example Road",
  physical_city = "London",
  physical_zip = "SW1A 1AA",
  postal_address = "1 Example Road",
  postal_city = "London",
  postal_zip = "SW1A 1AA",
  billing_address = "Accounts Office, 1 Example Road",
  billing_city = "London",
  billing_zip = "SW1A 1AA",
  tax_number = "GB 123 4567 89",
  fax = "+44 20 7946 0001",
  account_type = "Business current",
  account_name = "Example Teaching Laboratory Ltd",
  account_number = "12345678",
  bank_name = "Example Bank",
  bank_branch = "London Main",
  confidence = 95,
  laboratory_accredited = TRUE,
  accreditation_body = "UKAS",
  accreditation_body_url = "https://www.ukas.com",
  accreditation = "ISO 15189",
  accreditation_reference = "1234",
  accreditation_page_header = "Example Teaching Laboratory is accredited to ISO 15189 by UKAS."
), profile = "lab", dry_run = FALSE)
```

#### LabContacts

Portal type `LabContact`; natural key `email_address`; depends on
nothing; write method `jsonapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| firstname | text | yes |  |  |  |
| surname | text | yes |  |  |  |
| email_address | text |  |  |  |  |
| salutation | text |  |  |  |  |
| middle_initial | text |  |  |  |  |
| middle_name | text |  |  |  |  |
| job_title | text |  |  |  |  |
| business_phone | text |  |  |  |  |
| business_fax | text |  |  |  |  |
| home_phone | text |  |  |  |  |
| mobile_phone | text |  |  |  |  |
| physical | address |  |  |  |  |
| postal | address |  |  |  |  |
| username | text |  |  |  | Linked login (set by LabUsers) |

Not on this sheet: `departments` (refs), `default_department` (ref). See
the other sheets and the manual steps below.

Showing 2 of 16 example rows; the workbook carries the full laboratory.

## <alice.microbe@example.org>

``` r

senaite_create("labcontact", list(
  firstname = "Alice",
  surname = "Microbe",
  email_address = "alice.microbe@example.org",
  job_title = "Consultant Microbiologist",
  username = "alice_microbe"
), profile = "lab", dry_run = FALSE)
```

## <bob.chemist@example.org>

``` r

senaite_create("labcontact", list(
  firstname = "Bob",
  surname = "Chemist",
  email_address = "bob.chemist@example.org",
  job_title = "Head of Pathology Department",
  username = "bob_chemist"
), profile = "lab", dry_run = FALSE)
```

#### LabUsers

Laboratory user accounts. Each row creates the account and adds it to
the named groups; new passwords are generated and returned once. The
example leaves this sheet empty so no accounts are created.

| column   | kind | required | updatable | reference | help                             |
|:---------|:-----|:---------|:----------|:----------|:---------------------------------|
| username | text | yes      |           |           | Login name (natural key)         |
| fullname | text | yes      |           |           | Display name                     |
| email    | text |          |           |           | Email address                    |
| groups   | text |          |           |           | Group titles, ‘;’-separated      |
| contact  | text |          |           |           | Contact email address (optional) |

``` r

senaite_create_lab_user("analyst1", fullname = "Laboratory Analyst",
  email = "analyst1@example.org",
  groups = c("LabManager", "Analyst"), profile = "lab")
```

#### Departments

Portal type `Department`; natural key `department_id`; depends on
`labcontact`; write method `restapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| department_id | text | yes | no |  | Unique department code (natural key) |
| manager | ref | yes |  | labcontact (email_address) | Manager’s lab-contact email |
| description | text |  |  |  |  |

Showing 2 of 7 example rows; the workbook carries the full laboratory.

## clinical_pathology

``` r

senaite_create("department", list(
  title = "Clinical Pathology",
  department_id = "clinical_pathology",
  manager = "farah.incharge@example.org"
), profile = "lab", dry_run = FALSE)
```

## virology

``` r

senaite_create("department", list(
  title = "Virology",
  department_id = "virology",
  manager = "carol.analyst@example.org"
), profile = "lab", dry_run = FALSE)
```

#### LabContactDepartments

Portal type `LabContact`; natural key `email_address`; depends on
nothing; write method `jsonapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| email_address | text |  |  |  |  |
| departments | refs |  |  | department (title) | Department titles, separated by ‘;’ |
| default_department | ref |  |  | department (title) | Default department title; must be one of `departments` |

Showing 2 of 16 example rows; the workbook carries the full laboratory.

## <alice.microbe@example.org>

``` r

senaite_update("labcontact", list(
  email_address = "alice.microbe@example.org",
  departments = "Chemical Pathology;Microbiology;Serology;Haematology;Molecular Biology",
  default_department = "Microbiology"
), profile = "lab", dry_run = FALSE)
```

## <bob.chemist@example.org>

``` r

senaite_update("labcontact", list(
  email_address = "bob.chemist@example.org",
  departments = "Microbiology;Chemical Pathology;Serology",
  default_department = "Microbiology"
), profile = "lab", dry_run = FALSE)
```

#### Clients

Portal type `Client`; natural key `client_id`; depends on nothing; write
method `jsonapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| client_id | text | yes | no |  | Unique client code (natural key) |
| email_address | text |  |  |  |  |
| phone | text |  |  |  |  |
| fax | text |  |  |  |  |
| physical | address |  |  |  |  |
| postal | address |  |  |  |  |
| billing | address |  |  |  | Invoicing address |
| tax_number | text |  |  |  |  |
| bulk_discount | boolean |  |  |  |  |
| member_discount_applies | boolean |  |  |  |  |
| account_type | text |  |  |  |  |
| account_name | text |  |  |  |  |
| account_number | text |  |  |  |  |
| bank_name | text |  |  |  |  |
| bank_branch | text |  |  |  |  |
| cc_emails | text |  |  |  | Report e-mail CC addresses |
| default_decimal_mark | boolean |  |  |  |  |
| decimal_mark | choice |  |  |  |  |

## EXH

``` r

senaite_create("client", list(
  title = "Example Hospital",
  client_id = "EXH",
  email_address = "hospital@example.org",
  phone = "+44 20 7946 1000",
  physical_address = "2 Hospital Way",
  physical_city = "London",
  physical_zip = "SW1A 2BB",
  physical_country = "United Kingdom"
), profile = "lab", dry_run = FALSE)
```

## EXC

``` r

senaite_create("client", list(
  title = "Example Clinic",
  client_id = "EXC",
  email_address = "clinic@example.org",
  phone = "+44 20 7946 2000"
), profile = "lab", dry_run = FALSE)
```

#### ClientContacts

Portal type `Contact`; natural key `email_address`; depends on `client`;
write method `jsonapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| client | ref | yes |  | client (client_id) | Client code (the contact is created inside it) |
| firstname | text | yes |  |  |  |
| surname | text | yes |  |  |  |
| email_address | text |  |  |  |  |
| job_title | text |  |  |  |  |
| business_phone | text |  |  |  |  |
| salutation | text |  |  |  |  |
| middle_initial | text |  |  |  |  |
| middle_name | text |  |  |  |  |
| department | text |  |  |  |  |
| business_fax | text |  |  |  |  |
| home_phone | text |  |  |  |  |
| mobile_phone | text |  |  |  |  |
| physical | address |  |  |  |  |
| postal | address |  |  |  |  |

## <jane.doe@example.org>

``` r

senaite_create("contact", list(
  client = "EXH",
  firstname = "Jane",
  surname = "Doe",
  email_address = "jane.doe@example.org",
  job_title = "Laboratory liaison",
  business_phone = "+44 20 7946 1001"
), profile = "lab", dry_run = FALSE)
```

## <john.smith@example.org>

``` r

senaite_create("contact", list(
  client = "EXC",
  firstname = "John",
  surname = "Smith",
  email_address = "john.smith@example.org",
  job_title = "Clinic manager"
), profile = "lab", dry_run = FALSE)
```

#### ContainerTypes

Portal type `ContainerType`; natural key `title`; depends on nothing;
write method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |

Showing 2 of 18 example rows; the workbook carries the full laboratory.

## Biopsy Collection Containers

``` r

senaite_create("containertype", list(
  title = "Biopsy Collection Containers"
), profile = "lab", dry_run = FALSE)
```

## Blood Collection Containers

``` r

senaite_create("containertype", list(
  title = "Blood Collection Containers"
), profile = "lab", dry_run = FALSE)
```

#### Preservations

Portal type `SamplePreservation`; natural key `title`; depends on
nothing; write method `restapi`.

| column      | kind   | required | updatable | reference | help         |
|:------------|:-------|:---------|:----------|:----------|:-------------|
| title       | text   | yes      |           |           |              |
| category    | choice | yes      |           |           | field or lab |
| description | text   |          |           |           |              |

Showing 2 of 35 example rows; the workbook carries the full laboratory.

## None

``` r

senaite_create("samplepreservation", list(
  title = "None",
  category = "lab"
), profile = "lab", dry_run = FALSE)
```

## Acetone Preservation

``` r

senaite_create("samplepreservation", list(
  title = "Acetone Preservation",
  category = "lab"
), profile = "lab", dry_run = FALSE)
```

#### Containers

Portal type `SampleContainer`; natural key `title`; depends on
`containertype`, `samplepreservation`; write method `restapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| description | text |  |  |  |  |
| containertype | ref |  |  | containertype (title) |  |
| preservation | ref |  |  | samplepreservation (title) | Required when the container is pre-preserved |
| capacity | text |  |  |  |  |
| pre_preserved | boolean |  |  |  |  |
| security_seal_intact | boolean |  |  |  |  |

Showing 2 of 39 example rows; the workbook carries the full laboratory.

## Acetone-Filled Container

``` r

senaite_create("samplecontainer", list(
  title = "Acetone-Filled Container",
  containertype = "Transport Containers",
  preservation = "Acetone Preservation",
  capacity = "0 ml",
  pre_preserved = TRUE
), profile = "lab", dry_run = FALSE)
```

## Antibiotic Preservation Solution Tube

``` r

senaite_create("samplecontainer", list(
  title = "Antibiotic Preservation Solution Tube",
  containertype = "Transport Containers",
  preservation = "Antibiotic Preservation Solutions",
  capacity = "0 ml",
  pre_preserved = TRUE
), profile = "lab", dry_run = FALSE)
```

#### SampleMatrices

Portal type `SampleMatrix`; natural key `title`; depends on nothing;
write method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |

Showing 2 of 14 example rows; the workbook carries the full laboratory.

## Multiple

``` r

senaite_create("samplematrix", list(
  title = "Multiple"
), profile = "lab", dry_run = FALSE)
```

## Biopsy

``` r

senaite_create("samplematrix", list(
  title = "Biopsy"
), profile = "lab", dry_run = FALSE)
```

#### SampleTypes

Portal type `SampleType`; natural key `prefix`; depends on
`samplematrix`, `containertype`; write method `jsonapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| description | text |  |  |  |  |
| prefix | text | yes | no |  | Unique sample-type prefix (natural key) |
| min_volume | text | yes |  |  |  |
| hazardous | boolean |  |  |  |  |
| sample_matrix | ref |  |  | samplematrix (title) | Sample matrix title; set via restapi (a DX reference) |
| container_type | ref |  |  | containertype (title) | Default container type title; set via restapi (a DX reference) |

Showing 2 of 16 example rows; the workbook carries the full laboratory.

## MULTI

``` r

senaite_create("sampletype", list(
  title = "Multiple",
  prefix = "MULTI",
  min_volume = "0",
  sample_matrix = "Multiple"
), profile = "lab", dry_run = FALSE)
```

## ASCITIC

``` r

senaite_create("sampletype", list(
  title = "Ascitic fluid",
  prefix = "ASCITIC",
  min_volume = "0",
  sample_matrix = "Peritoneal fluid",
  container_type = "Peritoneal Fluid Collection Containers"
), profile = "lab", dry_run = FALSE)
```

#### SamplePoints

Portal type `SamplePoint`; natural key `title`; depends on `sampletype`;
write method `restapi`.

| column       | kind    | required | updatable | reference          | help |
|:-------------|:--------|:---------|:----------|:-------------------|:-----|
| title        | text    | yes      |           |                    |      |
| description  | text    |          |           |                    |      |
| sample_types | refs    |          |           | sampletype (title) |      |
| composite    | boolean |          |           |                    |      |

## Emergency department

``` r

senaite_create("samplepoint", list(
  title = "Emergency department",
  composite = FALSE
), profile = "lab", dry_run = FALSE)
```

## Ward A

``` r

senaite_create("samplepoint", list(
  title = "Ward A",
  composite = TRUE
), profile = "lab", dry_run = FALSE)
```

#### Manufacturers

Portal type `Manufacturer`; natural key `title`; depends on nothing;
write method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |

## Oxoid

``` r

senaite_create("manufacturer", list(
  title = "Oxoid",
  description = "Culture media"
), profile = "lab", dry_run = FALSE)
```

## bioMerieux

``` r

senaite_create("manufacturer", list(
  title = "bioMerieux",
  description = "AST instruments"
), profile = "lab", dry_run = FALSE)
```

#### Suppliers

Portal type `Supplier`; natural key `title`; depends on nothing; write
method `restapi`.

| column     | kind | required | updatable | reference | help |
|:-----------|:-----|:---------|:----------|:----------|:-----|
| title      | text | yes      |           |           |      |
| website    | text |          |           |           |      |
| remarks    | text |          |           |           |      |
| iban       | text |          |           |           |      |
| swift_code | text |          |           |           |      |

## Example Supplies Ltd

``` r

senaite_create("supplier", list(
  title = "Example Supplies Ltd"
), profile = "lab", dry_run = FALSE)
```

#### Methods

Portal type `Method`; natural key `title`; depends on `instrument`;
write method `jsonapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| description | text |  |  |  |  |
| method_id | text |  |  |  | Short method identifier |
| accredited | boolean |  |  |  |  |
| instructions | text |  |  |  | Rich text as HTML, as shown in the web UI |
| calculations | refs |  |  | calculation (title) | Calculation titles, separated by ‘;’ |

Showing 2 of 30 example rows; the workbook carries the full laboratory.

## -

``` r

senaite_create("method", list(
  title = "-",
  method_id = "dash"
), profile = "lab", dry_run = FALSE)
```

## Real-time PCR

``` r

senaite_create("method", list(
  title = "Real-time PCR",
  description = "Quantifies DNA/RNA in real-time during amplification, used in viral load testing and gene expression analysis.",
  method_id = "real-time-pcr"
), profile = "lab", dry_run = FALSE)
```

#### InstrumentTypes

Portal type `InstrumentType`; natural key `title`; depends on nothing;
write method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |

Showing 2 of 3 example rows; the workbook carries the full laboratory.

## Automated AST reader

``` r

senaite_create("instrumenttype", list(
  title = "Automated AST reader",
  description = "Reads disk zones"
), profile = "lab", dry_run = FALSE)
```

## Haematology analyser

``` r

senaite_create("instrumenttype", list(
  title = "Haematology analyser",
  description = "Automated CBC"
), profile = "lab", dry_run = FALSE)
```

#### InstrumentLocations

Portal type `InstrumentLocation`; natural key `title`; depends on
nothing; write method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |

## Microbiology bench

``` r

senaite_create("instrumentlocation", list(
  title = "Microbiology bench",
  description = "Main lab bench"
), profile = "lab", dry_run = FALSE)
```

#### AnalysisCategories

Portal type `AnalysisCategory`; natural key `title`; depends on
`department`; write method `restapi`.

| column      | kind   | required | updatable | reference          | help |
|:------------|:-------|:---------|:----------|:-------------------|:-----|
| title       | text   | yes      |           |                    |      |
| department  | ref    | yes      |           | department (title) |      |
| description | text   |          |           |                    |      |
| comments    | text   |          |           |                    |      |
| sort_key    | number |          |           |                    |      |

Showing 2 of 86 example rows; the workbook carries the full laboratory.

## Bone Marrow Aspiration

``` r

senaite_create("analysiscategory", list(
  title = "Bone Marrow Aspiration",
  department = "Haematology"
), profile = "lab", dry_run = FALSE)
```

## Pleural Fluid Analysis

``` r

senaite_create("analysiscategory", list(
  title = "Pleural Fluid Analysis",
  department = "Haematology"
), profile = "lab", dry_run = FALSE)
```

#### Instruments

Portal type `Instrument`; natural key `title`; depends on `supplier`,
`instrumenttype`, `manufacturer`; write method `jsonapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| supplier | ref | yes |  | supplier (title) |  |
| instrumenttype | ref | yes |  | instrumenttype (title) |  |
| manufacturer | ref | yes |  | manufacturer (title) |  |
| instrumentlocation | ref |  |  | instrumentlocation (title) |  |
| method | ref |  |  | method (title) |  |
| asset_number | text |  |  |  |  |
| description | text |  |  |  |  |
| model | text |  |  |  |  |
| serial_no | text |  |  |  |  |
| installation_date | text |  |  |  | ISO 8601 with offset, e.g. 2026-01-31T09:00:00+00:00 |
| dispose_until_next_calibration | boolean |  |  |  |  |
| inlab_calibration_procedure | text |  |  |  |  |
| preventive_maintenance_procedure | text |  |  |  |  |

## Example AST reader

``` r

senaite_create("instrument", list(
  title = "Example AST reader",
  supplier = "Example Supplies Ltd",
  instrumenttype = "Automated AST reader",
  manufacturer = "bioMerieux",
  instrumentlocation = "Microbiology bench",
  method = "Disk diffusion (CLSI)"
), profile = "lab", dry_run = FALSE)
```

#### AnalysisServices

Portal type `AnalysisService`; natural key `keyword`; depends on
`analysiscategory`, `method`, `instrument`; write method `form`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| keyword | text | yes | no |  | Unique service keyword (natural key) |
| category | ref | yes |  | analysiscategory (title) |  |
| department | ref |  |  | department (title) |  |
| point_of_capture | choice |  |  |  | lab or ast |
| result_type | choice |  |  | numeric\|string\|text\|select\|multiselect\|multiselect_duplicates\|multichoice\|date\|datetime | numeric, string, text, select, multiselect, … |
| unit | text |  |  |  |  |
| short_title | text |  |  |  |  |
| default_result | text |  |  |  | Set after create (the create-time validator rejects it) |
| precision | integer |  |  |  |  |
| sort_key | number |  |  |  |  |
| price | number |  |  |  | e.g. 8.50 |
| bulk_price | number |  |  |  |  |
| vat | number |  |  |  | VAT % e.g. 20.00 |
| commercial_id | text |  |  |  |  |
| protocol_id | text |  |  |  |  |
| lower_detection_limit | text |  |  |  |  |
| upper_detection_limit | text |  |  |  |  |
| exponential_format_precision | integer |  |  |  |  |
| number_of_required_verifications | integer |  |  |  |  |
| accredited | boolean |  |  |  |  |
| attachment_required | boolean |  |  |  |  |
| hidden | boolean |  |  |  |  |
| scientific_name | boolean |  |  |  |  |
| manual_entry_of_results | boolean |  |  |  |  |
| instrument_entry_of_results | boolean |  |  |  |  |
| allow_manual_detection_limit | boolean |  |  |  |  |
| allow_manual_uncertainty | boolean |  |  |  |  |
| precision_from_uncertainty | boolean |  |  |  |  |
| remarks | text |  |  |  |  |
| description | text |  |  |  | Description shown in listings and search results |
| duplicate_variation | number |  |  |  | Duplicate variation alert threshold (%) |
| self_verification | integer |  |  |  | -1 = system default, 0 = no, 1 = yes |
| lower_limit_of_quantification | number |  |  |  | LLOQ |
| upper_limit_of_quantification | number |  |  |  | ULOQ |
| detection_limit_selector | boolean |  |  |  | Display a detection-limit selector at result entry |
| result_options_sorting | choice |  |  | ResultValue-asc\|ResultValue-desc\|ResultText-asc\|ResultText-desc | Order of predefined results at result entry |
| method | ref |  |  | method (title) | Default method title; include it in the available methods |
| methods | refs |  |  | method (title) | Available method titles, separated by ‘;’ |
| instrument | ref |  |  | instrument (title) | Default instrument title |
| instruments | refs |  |  | instrument (title) | Available instrument titles, separated by ‘;’ |
| keyword | text | yes |  |  |  |
| title | text | yes |  |  |  |
| result_type | text |  |  |  |  |
| hidden | boolean |  |  |  |  |
| unit | text |  |  |  |  |
| title | text | yes |  |  |  |
| description | text |  |  |  |  |

Not on this sheet: `max_time_allowed` (duration), `max_holding_time`
(duration). See the other sheets and the manual steps below.

Showing 2 of 180 example rows; the workbook carries the full laboratory.

## bm-cellularity

``` r

senaite_create("analysisservice", list(
  title = "Cellularity",
  keyword = "bm-cellularity",
  category = "Bone Marrow Aspiration",
  department = "Haematology",
  point_of_capture = "lab",
  result_type = "select",
  sort_key = 5,
  price = 0,
  bulk_price = 0,
  vat = 0,
  lower_detection_limit = "0",
  upper_detection_limit = "1000000000",
  exponential_format_precision = 7,
  number_of_required_verifications = 1,
  manual_entry_of_results = TRUE,
  instrument_entry_of_results = TRUE,
  duplicate_variation = 0,
  self_verification = 1,
  result_options_sorting = "ResultText-asc",
  method = "-",
  methods = "Standard Method;-",
  max_time_allowed_days = "5",
  max_time_allowed_hours = "0",
  max_time_allowed_minutes = "0",
  result_options = list(
    list(result_value = "1", result_text = "Normocellular"),
    list(result_value = "2", result_text = "Hypercellular"),
    list(result_value = "3", result_text = "Hypocellular")
  )
), profile = "lab", dry_run = FALSE)
```

## bm-myelopoiesis

``` r

senaite_create("analysisservice", list(
  title = "Myelopoiesis",
  keyword = "bm-myelopoiesis",
  category = "Bone Marrow Aspiration",
  department = "Haematology",
  point_of_capture = "lab",
  result_type = "select",
  sort_key = 10,
  price = 0,
  bulk_price = 0,
  vat = 0,
  lower_detection_limit = "0",
  upper_detection_limit = "1000000000",
  exponential_format_precision = 7,
  number_of_required_verifications = 1,
  manual_entry_of_results = TRUE,
  instrument_entry_of_results = TRUE,
  duplicate_variation = 0,
  self_verification = 1,
  result_options_sorting = "ResultText-asc",
  method = "-",
  methods = "Standard Method;-",
  max_time_allowed_days = "5",
  max_time_allowed_hours = "0",
  max_time_allowed_minutes = "0",
  result_options = list(
    list(result_value = "1", result_text = "Active with normal maturation"),
    list(result_value = "2", result_text = "Active with normal maturation and prominent eosinophilic precursors"),
    list(result_value = "3", result_text = "Depressed"),
    list(result_value = "4", result_text = "Hyperplastic with bimodal peak"),
    list(result_value = "5", result_text = "Maturation arrest")
  )
), profile = "lab", dry_run = FALSE)
```

#### AnalysisSpecs

Portal type `AnalysisSpec`; natural key `title`; depends on
`sampletype`; write method `jsonapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  | Spec title (natural key); may differ from the sample type |
| description | text |  |  |  |  |
| sampletype | ref | yes |  | sampletype (title) | Sample type title the spec applies to |

Showing 2 of 19 example rows; the workbook carries the full laboratory.

## Liver Function Tests

``` r

senaite_create("analysisspec", list(
  title = "Liver Function Tests",
  sampletype = "Serum",
  spec_ranges = list(
    list(keyword = "alkaline_phosphatase", min = "64", max = "280"),
    list(keyword = "direct_bilirubin", max = "0.3"),
    list(keyword = "total_bilirubin", min = "0.1", max = "1.0")
  )
), profile = "lab", dry_run = FALSE)
```

## Renal Function Tests

``` r

senaite_create("analysisspec", list(
  title = "Renal Function Tests",
  sampletype = "Serum",
  spec_ranges = list(
    list(keyword = "serum_urea", min = "10", max = "50"),
    list(keyword = "serum_creatinine", min = ".7", max = "1.2")
  )
), profile = "lab", dry_run = FALSE)
```

#### AnalysisProfiles

Portal type `AnalysisProfile`; natural key `profile_key`; depends on
`analysisservice`, `sampletype`; write method `restapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| profile_key | text | yes | no |  | Unique profile key (natural key) |
| description | text |  |  |  |  |
| commercial_id | text |  |  |  | Commercial ID used for accounting |
| use_analysis_profile_price | boolean |  |  |  | Use the profile price instead of the analyses’ prices |
| analysis_profile_price | decimal |  |  |  | Profile price excluding VAT (a Decimal: sent as text, SENAITE rejects JSON numbers) |
| analysis_profile_vat | decimal |  |  |  | VAT % added to the profile price (a Decimal: sent as text) |
| sample_types | refs |  |  | sampletype (title) | Sample type titles the profile supports, separated by ‘;’ (blank = all; read back via restapi - the JSON API omits this field) |
| services | refgrid |  |  | analysisservice (keyword) | Service keywords, separated by ‘;’ |

Showing 2 of 56 example rows; the workbook carries the full laboratory.

## hiv

``` r

senaite_create("analysisprofile", list(
  title = "HIV",
  profile_key = "hiv",
  analysis_profile_price = "0.00",
  analysis_profile_vat = "14.00",
  services = "hiv"
), profile = "lab", dry_run = FALSE)
```

## bm-aspiration

``` r

senaite_create("analysisprofile", list(
  title = "Bone Marrow Aspiration",
  profile_key = "bm-aspiration",
  analysis_profile_price = "0.00",
  analysis_profile_vat = "14.00",
  services = "bm-parasites;bm-cellularity;bm-megakaryocytes;bm-lymphocytes;bm-myelopoiesis;bm-plasma-cells;bm-cytochemistry-sudan-black-stain;bm-histiocytes;bm-hemophagocytosis;bm-abnormal-cells-blasts;bm-cytochemistry-iron-stain;bm-erythropoiesis"
), profile = "lab", dry_run = FALSE)
```

#### SampleTemplates

Portal type `SampleTemplate`; natural key `title`; depends on
`analysisservice`, `samplepoint`, `sampletype`; write method `restapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| description | text |  |  |  |  |
| samplepoint | ref |  |  | samplepoint (title) | Sample point the template is for |
| sampletype | ref |  |  | sampletype (title) | Sample type the template is for |
| composite | boolean |  |  |  |  |
| sampling_required | boolean |  |  |  | Sample collected by the laboratory (sampling workflow) |
| auto_partition | boolean |  |  |  |  |
| sampletype | ref |  |  | sampletype (title) |  |

Showing 2 of 69 example rows; the workbook carries the full laboratory.

## HIV

``` r

senaite_create("sampletemplate", list(
  title = "HIV",
  sampletype = "Serum",
  auto_partition = TRUE,
  services = list(
    list(service = "hiv", part_id = "part-1", hidden = FALSE)
  ),
  partitions = list(
    list(part_id = "part-1", sampletype = "Serum")
  )
), profile = "lab", dry_run = FALSE)
```

## Serum Albumin and Total Protein

``` r

senaite_create("sampletemplate", list(
  title = "Serum Albumin and Total Protein",
  sampletype = "Serum",
  auto_partition = TRUE,
  services = list(
    list(service = "serum_total_protein", part_id = "part-1", hidden = FALSE),
    list(service = "serum_albumin", part_id = "part-1", hidden = FALSE)
  ),
  partitions = list(
    list(part_id = "part-1", sampletype = "Serum")
  )
), profile = "lab", dry_run = FALSE)
```

#### SubGroups

Portal type `SubGroup`; natural key `title`; depends on nothing; write
method `restapi`.

| column      | kind   | required | updatable | reference | help |
|:------------|:-------|:---------|:----------|:----------|:-----|
| title       | text   | yes      |           |           |      |
| sort_key    | number |          |           |           |      |
| description | text   |          |           |           |      |

## Example subgroup

``` r

senaite_create("subgroup", list(
  title = "Example subgroup",
  sort_key = 10,
  description = "A subgroup"
), profile = "lab", dry_run = FALSE)
```

#### SampleConditions

Portal type `SampleCondition`; natural key `title`; depends on nothing;
write method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |

## Haemolysed

``` r

senaite_create("samplecondition", list(
  title = "Haemolysed",
  description = "Haemolysed sample"
), profile = "lab", dry_run = FALSE)
```

#### SamplingDeviations

Portal type `SamplingDeviation`; natural key `title`; depends on
nothing; write method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |

## Wrong container

``` r

senaite_create("samplingdeviation", list(
  title = "Wrong container",
  description = "Sample in the wrong container"
), profile = "lab", dry_run = FALSE)
```

#### AttachmentTypes

Portal type `AttachmentType`; natural key `title`; depends on nothing;
write method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |

## Request form

``` r

senaite_create("attachmenttype", list(
  title = "Request form",
  description = "Scanned request form"
), profile = "lab", dry_run = FALSE)
```

#### BatchLabels

Portal type `BatchLabel`; natural key `title`; depends on nothing; write
method `restapi`.

| column | kind | required | updatable | reference | help |
|:-------|:-----|:---------|:----------|:----------|:-----|
| title  | text | yes      |           |           |      |

## Example batch label

``` r

senaite_create("batchlabel", list(

), profile = "lab", dry_run = FALSE)
```

#### Labels

Portal type `Label`; natural key `title`; depends on nothing; write
method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |

## Example label

``` r

senaite_create("label", list(
  title = "Example label",
  description = "A label"
), profile = "lab", dry_run = FALSE)
```

#### StorageLocations

Portal type `StorageLocation`; natural key `title`; depends on nothing;
write method `restapi`.

| column               | kind | required | updatable | reference | help |
|:---------------------|:-----|:---------|:----------|:----------|:-----|
| title                | text | yes      |           |           |      |
| description          | text |          |           |           |      |
| site_title           | text |          |           |           |      |
| site_code            | text |          |           |           |      |
| site_description     | text |          |           |           |      |
| location_title       | text |          |           |           |      |
| location_code        | text |          |           |           |      |
| location_description | text |          |           |           |      |
| location_type        | text |          |           |           |      |
| shelf_title          | text |          |           |           |      |
| shelf_code           | text |          |           |           |      |
| shelf_description    | text |          |           |           |      |

## Fridge 2-8 C

``` r

senaite_create("storagelocation", list(
  title = "Fridge 2-8 C",
  description = "Cold storage"
), profile = "lab", dry_run = FALSE)
```

#### LabProducts

Portal type `LabProduct`; natural key `title`; depends on nothing; write
method `restapi`.

| column            | kind | required | updatable | reference | help          |
|:------------------|:-----|:---------|:----------|:----------|:--------------|
| title             | text | yes      |           |           |               |
| description       | text |          |           |           |               |
| labproduct_price  | text |          |           |           |               |
| labproduct_volume | text |          |           |           |               |
| labproduct_unit   | text |          |           |           |               |
| labproduct_vat    | text |          |           |           | VAT % as text |

## Example reagent

``` r

senaite_create("labproduct", list(
  title = "Example reagent",
  labproduct_price = "12.50"
), profile = "lab", dry_run = FALSE)
```

#### EtiologicAgents

Portal type `EtiologicAgent`; natural key `title`; depends on nothing;
write method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |

## Example agent

``` r

senaite_create("etiologicagent", list(
  title = "Example agent",
  description = "An etiologic agent"
), profile = "lab", dry_run = FALSE)
```

#### Diseases

Portal type `Disease`; natural key `code`; depends on nothing; write
method `restapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| code | text | yes | no |  | Unique disease code (natural key) |
| title | text | yes |  |  |  |
| description | text |  |  |  |  |

## EXD1

``` r

senaite_create("disease", list(
  code = "EXD1",
  title = "Example disease",
  description = "A disease"
), profile = "lab", dry_run = FALSE)
```

#### Symptoms

Portal type `Symptom`; natural key `code`; depends on nothing; write
method `restapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| code | text | yes | no |  | Unique symptom code (natural key) |
| title | text | yes |  |  |  |
| description | text |  |  |  |  |
| gender | choice |  |  | m\|f\|t\|d | m man, f woman, t transgender, d diverse (blank = not specified) |
| severity_levels | boolean |  |  |  | Permit severity levels (none/mild/moderate/severe) |

## EXS1

``` r

senaite_create("symptom", list(
  code = "EXS1",
  title = "Example symptom",
  description = "A symptom",
  gender = "f",
  severity_levels = TRUE
), profile = "lab", dry_run = FALSE)
```

#### InterpretationTemplates

Portal type `InterpretationTemplate`; natural key `title`; depends on
nothing; write method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |
| text        | text |          |           |           |      |

Showing 2 of 14 example rows; the workbook carries the full laboratory.

## Reticulocyte count

``` r

senaite_create("interpretationtemplate", list(
  title = "Reticulocyte count",
  text = "<p>Please correlate clinically. Increased reticulocyte count: consider hemolysis, hemorrhage and response to haematinic therapy. Reticulocytopenia: consider nutritional deficiency, Diamond-Blackfan anemia, red cell aplasia and aplastic anemia. </p>"
), profile = "lab", dry_run = FALSE)
```

## Possible Iron Deficiency Anemia (Microcytic, Hypochromic)

``` r

senaite_create("interpretationtemplate", list(
  title = "Possible Iron Deficiency Anemia (Microcytic, Hypochromic)",
  text = "<p>Peripheral smear shows microcytic, hypochromic red cell morphology, suggestive of iron deficiency anemia. Recommend correlation with serum iron studies including Serum Iron, Total Iron Binding Capacity (TIBC), and Serum Ferritin. Please correlate clinically.</p>"
), profile = "lab", dry_run = FALSE)
```

#### WorksheetTemplates

Portal type `WorksheetTemplate`; natural key `title`; depends on
`method`, `instrument`; write method `jsonapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| description | text |  |  |  |  |
| restrict_to_method | ref |  |  | method (title) | Method title to restrict services/instruments to; set via restapi (a DX reference) |
| instrument | ref |  |  | instrument (title) | Preferred instrument title; set via restapi (a DX reference) |
| num_of_positions | integer |  |  |  |  |

## Example worksheet

``` r

senaite_create("worksheettemplate", list(
  title = "Example worksheet",
  description = "A worksheet",
  restrict_to_method = "Disk diffusion (CLSI)",
  instrument = "Example AST reader",
  num_of_positions = 1
), profile = "lab", dry_run = FALSE)
```

#### ReferenceDefinitions

Portal type `ReferenceDefinition`; natural key `title`; depends on
`analysisservice`; write method `jsonapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| description | text |  |  |  |  |
| blank | boolean |  |  |  | Reference values are zero or ‘blank’ |
| hazardous | boolean |  |  |  |  |

## Example reference

``` r

senaite_create("referencedefinition", list(
  title = "Example reference",
  description = "A reference definition",
  blank = FALSE,
  hazardous = FALSE,
  reference_results = list(
    list(service = "serum_creatinine", result = "1.0", min = "0.6", max = "1.2", error = "10")
  )
), profile = "lab", dry_run = FALSE)
```

#### AntibioticClasses

Portal type `AntibioticClass`; natural key `title`; depends on nothing;
write method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |

Showing 2 of 9 example rows; the workbook carries the full laboratory.

## Aminoglycosides

``` r

senaite_create("antibioticclass", list(
  title = "Aminoglycosides"
), profile = "lab", dry_run = FALSE)
```

## Carbapenems

``` r

senaite_create("antibioticclass", list(
  title = "Carbapenems"
), profile = "lab", dry_run = FALSE)
```

#### Antibiotics

Portal type `Antibiotic`; natural key `title`; depends on
`antibioticclass`; write method `restapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| abbreviation | text | yes |  |  | WHONET code recommended, e.g. AMP, GEN, CIP |
| antibiotic_class | ref |  |  | antibioticclass (title) |  |
| extrapolated_antibiotics | refs |  |  | antibiotic (abbreviation) | Antibiotic abbreviations, separated by ‘;’ |
| description | text |  |  |  |  |

Showing 2 of 30 example rows; the workbook carries the full laboratory.

## Penicillin

``` r

senaite_create("antibiotic", list(
  title = "Penicillin",
  abbreviation = "PEN",
  antibiotic_class = "Penicillins"
), profile = "lab", dry_run = FALSE)
```

## Oxacillin

``` r

senaite_create("antibiotic", list(
  title = "Oxacillin",
  abbreviation = "OXA",
  antibiotic_class = "Penicillins"
), profile = "lab", dry_run = FALSE)
```

#### MicroorganismCategories

Portal type `MicroorganismCategory`; natural key `title`; depends on
nothing; write method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |

Showing 2 of 7 example rows; the workbook carries the full laboratory.

## Enterobacterales

``` r

senaite_create("microorganismcategory", list(
  title = "Enterobacterales",
  description = "Gram-negative enteric rods (E. coli, Klebsiella, Salmonella, Shigella)"
), profile = "lab", dry_run = FALSE)
```

## Staphylococci

``` r

senaite_create("microorganismcategory", list(
  title = "Staphylococci",
  description = "Gram-positive cocci in clusters"
), profile = "lab", dry_run = FALSE)
```

#### Microorganisms

Portal type `Microorganism`; natural key `title`; depends on
`microorganismcategory`; write method `restapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| category | ref |  |  | microorganismcategory (title) |  |
| gram_stain | choice |  |  |  | gram+ or gram- |
| shape | choice |  |  |  | coccus, rod, … |
| glass | boolean |  |  |  |  |
| multi_resistant | boolean |  |  |  |  |
| mro_phenotype | text |  |  |  |  |
| description | text |  |  |  |  |

Showing 2 of 11 example rows; the workbook carries the full laboratory.

## Acinetobacter spp.

``` r

senaite_create("microorganism", list(
  title = "Acinetobacter spp.",
  category = "Acinetobacter",
  gram_stain = "gram-",
  shape = "rod.coccobacilli",
  glass = TRUE,
  multi_resistant = FALSE,
  description = "WHO GLASS priority pathogen (non-fermenter)."
), profile = "lab", dry_run = FALSE)
```

## Escherichia coli

``` r

senaite_create("microorganism", list(
  title = "Escherichia coli",
  category = "Enterobacterales",
  gram_stain = "gram-",
  shape = "rod",
  glass = TRUE,
  multi_resistant = FALSE,
  description = "WHO GLASS priority pathogen."
), profile = "lab", dry_run = FALSE)
```

#### BreakpointsTables

Portal type `BreakpointsTable`; natural key `title`; depends on
`antibiotic`, `microorganismcategory`; write method `restapi`.

| column      | kind | required | updatable | reference | help |
|:------------|:-----|:---------|:----------|:----------|:-----|
| title       | text | yes      |           |           |      |
| description | text |          |           |           |      |

Showing 2 of 7 example rows; the workbook carries the full laboratory.

## CLSI Enterobacterales

``` r

senaite_create("breakpointstable", list(
  title = "CLSI Enterobacterales",
  description = "CLSI M100 training subset (34th ed., 2024 values); S/R only, intermediate/SDD ranges omitted. Verify against the current licensed edition before clinical use. SAM disks are 10/10 ug ampicillin/sulbactam; disk_content records the ampicillin component (10).",
  breakpoints = list(
    list(antibiotic = "AMP", microorganism = "Enterobacterales", mic_s = 8, mic_r = 32, disk_content = 10, diameter_s = 17, diameter_r = 13),
    list(antibiotic = "SAM", microorganism = "Enterobacterales", mic_s = 8, mic_r = 32, disk_content = 10, diameter_s = 15, diameter_r = 11),
    list(antibiotic = "CZO", microorganism = "Enterobacterales", mic_s = 2, mic_r = 8, disk_content = 0, diameter_s = 0, diameter_r = 0),
    list(antibiotic = "CXM", microorganism = "Enterobacterales", mic_s = 8, mic_r = 32, disk_content = 30, diameter_s = 18, diameter_r = 14),
    list(antibiotic = "CTX", microorganism = "Enterobacterales", mic_s = 1, mic_r = 4, disk_content = 30, diameter_s = 23, diameter_r = 19),
    list(antibiotic = "CRO", microorganism = "Enterobacterales", mic_s = 1, mic_r = 4, disk_content = 30, diameter_s = 23, diameter_r = 19),
    list(antibiotic = "CAZ", microorganism = "Enterobacterales", mic_s = 4, mic_r = 16, disk_content = 30, diameter_s = 18, diameter_r = 14),
    list(antibiotic = "FEP", microorganism = "Enterobacterales", mic_s = 2, mic_r = 16, disk_content = 30, diameter_s = 25, diameter_r = 18),
    list(antibiotic = "AZT", microorganism = "Enterobacterales", mic_s = 4, mic_r = 16, disk_content = 30, diameter_s = 22, diameter_r = 15),
    list(antibiotic = "ETP", microorganism = "Enterobacterales", mic_s = 0.5, mic_r = 2, disk_content = 10, diameter_s = 22, diameter_r = 18),
    list(antibiotic = "IPM", microorganism = "Enterobacterales", mic_s = 1, mic_r = 4, disk_content = 10, diameter_s = 23, diameter_r = 19),
    list(antibiotic = "MEM", microorganism = "Enterobacterales", mic_s = 1, mic_r = 4, disk_content = 10, diameter_s = 23, diameter_r = 19),
    list(antibiotic = "AMK", microorganism = "Enterobacterales", mic_s = 16, mic_r = 64, disk_content = 30, diameter_s = 17, diameter_r = 14),
    list(antibiotic = "GEN", microorganism = "Enterobacterales", mic_s = 4, mic_r = 16, disk_content = 10, diameter_s = 15, diameter_r = 12),
    list(antibiotic = "TOB", microorganism = "Enterobacterales", mic_s = 4, mic_r = 16, disk_content = 10, diameter_s = 15, diameter_r = 12),
    list(antibiotic = "CIP", microorganism = "Enterobacterales", mic_s = 0.25, mic_r = 1, disk_content = 5, diameter_s = 26, diameter_r = 19),
    list(antibiotic = "LVX", microorganism = "Enterobacterales", mic_s = 0.5, mic_r = 2, disk_content = 0, diameter_s = 0, diameter_r = 0),
    list(antibiotic = "TET", microorganism = "Enterobacterales", mic_s = 4, mic_r = 16, disk_content = 30, diameter_s = 19, diameter_r = 14),
    list(antibiotic = "TMP", microorganism = "Enterobacterales", mic_s = 2, mic_r = 8, disk_content = 5, diameter_s = 16, diameter_r = 10)
  )
), profile = "lab", dry_run = FALSE)
```

## CLSI Staphylococci

``` r

senaite_create("breakpointstable", list(
  title = "CLSI Staphylococci",
  description = "CLSI M100 training subset (34th ed., 2024 values); S/R only, intermediate/SDD ranges omitted. Verify against the current licensed edition before clinical use.",
  breakpoints = list(
    list(antibiotic = "PEN", microorganism = "Staphylococci", mic_s = 0.12, mic_r = 0.25, disk_content = 10, diameter_s = 29, diameter_r = 28),
    list(antibiotic = "OXA", microorganism = "Staphylococci", mic_s = 2, mic_r = 4, disk_content = 1, diameter_s = 13, diameter_r = 10),
    list(antibiotic = "GEN", microorganism = "Staphylococci", mic_s = 4, mic_r = 16, disk_content = 10, diameter_s = 15, diameter_r = 12),
    list(antibiotic = "AMK", microorganism = "Staphylococci", mic_s = 16, mic_r = 64, disk_content = 30, diameter_s = 17, diameter_r = 14),
    list(antibiotic = "TOB", microorganism = "Staphylococci", mic_s = 4, mic_r = 16, disk_content = 10, diameter_s = 15, diameter_r = 12),
    list(antibiotic = "CIP", microorganism = "Staphylococci", mic_s = 1, mic_r = 4, disk_content = 5, diameter_s = 21, diameter_r = 15),
    list(antibiotic = "LVX", microorganism = "Staphylococci", mic_s = 1, mic_r = 4, disk_content = 0, diameter_s = 0, diameter_r = 0),
    list(antibiotic = "MXF", microorganism = "Staphylococci", mic_s = 0.5, mic_r = 2, disk_content = 0, diameter_s = 0, diameter_r = 0),
    list(antibiotic = "ERY", microorganism = "Staphylococci", mic_s = 0.5, mic_r = 8, disk_content = 15, diameter_s = 23, diameter_r = 13),
    list(antibiotic = "AZM", microorganism = "Staphylococci", mic_s = 2, mic_r = 8, disk_content = 15, diameter_s = 18, diameter_r = 13),
    list(antibiotic = "CLR", microorganism = "Staphylococci", mic_s = 2, mic_r = 8, disk_content = 15, diameter_s = 18, diameter_r = 13),
    list(antibiotic = "CLI", microorganism = "Staphylococci", mic_s = 0.5, mic_r = 4, disk_content = 2, diameter_s = 21, diameter_r = 14),
    list(antibiotic = "VAN", microorganism = "Staphylococci", mic_s = 2, mic_r = 16, disk_content = 30, diameter_s = 0, diameter_r = 0),
    list(antibiotic = "TET", microorganism = "Staphylococci", mic_s = 4, mic_r = 16, disk_content = 30, diameter_s = 19, diameter_r = 14),
    list(antibiotic = "TMP", microorganism = "Staphylococci", mic_s = 2, mic_r = 8, disk_content = 5, diameter_s = 16, diameter_r = 10),
    list(antibiotic = "RIF", microorganism = "Staphylococci", mic_s = 1, mic_r = 4, disk_content = 5, diameter_s = 20, diameter_r = 16),
    list(antibiotic = "LZD", microorganism = "Staphylococci", mic_s = 4, mic_r = 8, disk_content = 30, diameter_s = 21, diameter_r = 20)
  )
), profile = "lab", dry_run = FALSE)
```

#### ASTPanels

Portal type `ASTPanel`; natural key `title`; depends on `antibiotic`,
`microorganism`, `breakpointstable`; write method `restapi`.

| column | kind | required | updatable | reference | help |
|:---|:---|:---|:---|:---|:---|
| title | text | yes |  |  |  |
| description | text |  |  |  |  |
| method | choice | yes |  |  | diffusion_disk or mic |
| antibiotics | refs |  |  | antibiotic (abbreviation) | Antibiotic abbreviations, separated by ‘;’ |
| microorganisms | refs |  |  | microorganism (title) | Microorganism titles, separated by ‘;’ |
| breakpoints_table | ref |  |  | breakpointstable (title) |  |
| disk_content | boolean |  |  |  |  |
| zone_size | boolean |  |  |  |  |
| mic_value | boolean |  |  |  |  |
| selective_reporting | boolean |  |  |  |  |

Showing 2 of 7 example rows; the workbook carries the full laboratory.

## Enterobacterales AST panel

``` r

senaite_create("astpanel", list(
  title = "Enterobacterales AST panel",
  description = "Disk diffusion and MIC panel for the GLASS Enterobacterales.",
  method = "diffusion_disk",
  antibiotics = "AMP;SAM;CZO;CXM;CTX;CRO;CAZ;FEP;AZT;ETP;IPM;MEM;AMK;GEN;TOB;CIP;LVX;TET;TMP",
  microorganisms = "Escherichia coli;Klebsiella pneumoniae;Salmonella spp.;Shigella spp.",
  breakpoints_table = "CLSI Enterobacterales",
  disk_content = TRUE,
  zone_size = TRUE,
  mic_value = TRUE,
  selective_reporting = FALSE
), profile = "lab", dry_run = FALSE)
```

## Staphylococci AST panel

``` r

senaite_create("astpanel", list(
  title = "Staphylococci AST panel",
  description = "Disk diffusion and MIC panel for S. aureus.",
  method = "diffusion_disk",
  antibiotics = "PEN;OXA;GEN;AMK;TOB;CIP;LVX;MXF;ERY;AZM;CLR;CLI;VAN;TET;TMP;RIF;LZD",
  microorganisms = "Staphylococcus aureus",
  breakpoints_table = "CLSI Staphylococci",
  disk_content = TRUE,
  zone_size = TRUE,
  mic_value = TRUE,
  selective_reporting = FALSE
), profile = "lab", dry_run = FALSE)
```

### Child tables

Child rows live on their own sheet, keyed by the parent’s natural key.
The engine attaches them to the parent and writes them as a list. In
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
the same rows are passed as a list under the child field — the parent
calls above already nest them this way (for example the `breakpoints`
rows inside the breakpoints-table call; omitting a child field leaves
the existing rows alone, supplying it replaces the grid with the
complete list you gave).

#### UnitChoices

Keyed by `service` on the parent sheet (`unit_choices`).

| column | kind | required | reference | help |
|:-------|:-----|:---------|:----------|:-----|
| value  | text | yes      |           |      |

Example rows (first 6 of 116):

| row | field   | value                    |
|----:|:--------|:-------------------------|
|   1 | service | bm-abnormal-cells-blasts |
|   1 | value   | %                        |
|   2 | service | bm-plasma-cells          |
|   2 | value   | %                        |
|   3 | service | bm-lymphocytes           |
|   3 | value   | %                        |
|   4 | service | pleural-fluid-quantity   |
|   4 | value   | ml                       |
|   5 | service | pleural-fliud-protein    |
|   5 | value   | g/dL                     |
|   6 | service | pleural-fluid-ldh        |
|   6 | value   | U/L                      |

#### Uncertainties

Keyed by `service` on the parent sheet (`uncertainties`).

| column        | kind | required | reference | help                                   |
|:--------------|:-----|:---------|:----------|:---------------------------------------|
| intercept_min | text | yes      |           |                                        |
| intercept_max | text | yes      |           |                                        |
| errorvalue    | text | yes      |           | Uncertainty value, optionally with ‘%’ |

Example rows:

| field         | value            |
|:--------------|:-----------------|
| service       | serum_creatinine |
| intercept_min | 0                |
| intercept_max | 1000             |
| errorvalue    | 10%              |

#### InterimFields

Keyed by `service` on the parent sheet (`interim_fields`).

| column      | kind    | required | reference | help                            |
|:------------|:--------|:---------|:----------|:--------------------------------|
| keyword     | text    | yes      |           |                                 |
| title       | text    | yes      |           |                                 |
| value       | text    |          |           |                                 |
| choices     | list    |          |           | Choice labels, separated by ‘;’ |
| result_type | text    |          |           |                                 |
| hidden      | boolean |          |           |                                 |
| allow_empty | boolean |          |           |                                 |
| unit        | text    |          |           |                                 |
| report      | boolean |          |           |                                 |
| wide        | boolean |          |           |                                 |

Example rows:

| field       | value                  |
|:------------|:-----------------------|
| service     | urine_protein_24_hours |
| keyword     | dilution               |
| title       | Dilution factor        |
| value       | 1                      |
| result_type | numeric                |
| hidden      | FALSE                  |
| allow_empty | TRUE                   |
| report      | TRUE                   |
| wide        | FALSE                  |

#### Conditions

Keyed by `service` on the parent sheet (`conditions`).

| column      | kind    | required | reference | help                                |
|:------------|:--------|:---------|:----------|:------------------------------------|
| title       | text    | yes      |           |                                     |
| description | text    |          |           |                                     |
| required    | boolean |          |           |                                     |
| type        | text    |          |           | boolean, string, … as in the web UI |
| choices     | list    |          |           | Choice labels, separated by ‘;’     |
| default     | text    |          |           |                                     |

#### ResultOptions

Keyed by `service` on the parent sheet (`result_options`).

| column       | kind | required | reference | help |
|:-------------|:-----|:---------|:----------|:-----|
| result_value | text | yes      |           |      |
| result_text  | text | yes      |           |      |

Example rows (first 6 of 266):

| row | field | value |
|---:|:---|:---|
| 1 | service | bm-cellularity |
| 1 | result_value | 1 |
| 1 | result_text | Normocellular |
| 2 | service | bm-cellularity |
| 2 | result_value | 2 |
| 2 | result_text | Hypercellular |
| 3 | service | bm-cellularity |
| 3 | result_value | 3 |
| 3 | result_text | Hypocellular |
| 4 | service | bm-myelopoiesis |
| 4 | result_value | 1 |
| 4 | result_text | Active with normal maturation |
| 5 | service | bm-myelopoiesis |
| 5 | result_value | 2 |
| 5 | result_text | Active with normal maturation and prominent eosinophilic precursors |
| 6 | service | bm-myelopoiesis |
| 6 | result_value | 3 |
| 6 | result_text | Depressed |

#### SpecRanges

Keyed by `title` on the parent sheet (`spec_ranges`).

| column  | kind | required | reference | help |
|:--------|:-----|:---------|:----------|:-----|
| keyword | text | yes      |           |      |
| min     | text |          |           |      |
| max     | text |          |           |      |

Example rows (first 6 of 87):

| row | field   | value                   |
|----:|:--------|:------------------------|
|   1 | title   | Liver Function Tests    |
|   1 | keyword | alkaline_phosphatase    |
|   1 | min     | 64                      |
|   1 | max     | 280                     |
|   2 | title   | Liver Function Tests    |
|   2 | keyword | direct_bilirubin        |
|   2 | max     | 0.3                     |
|   3 | title   | Liver Function Tests    |
|   3 | keyword | total_bilirubin         |
|   3 | min     | 0.1                     |
|   3 | max     | 1.0                     |
|   4 | title   | Renal Function Tests    |
|   4 | keyword | serum_urea              |
|   4 | min     | 10                      |
|   4 | max     | 50                      |
|   5 | title   | Renal Function Tests    |
|   5 | keyword | serum_creatinine        |
|   5 | min     | .7                      |
|   5 | max     | 1.2                     |
|   6 | title   | Plasma Glucose (Random) |
|   6 | keyword | plasma-glucose-random   |
|   6 | max     | 180                     |

#### TemplateServices

Keyed by `template` on the parent sheet (`services`).

| column  | kind    | required | reference                 | help |
|:--------|:--------|:---------|:--------------------------|:-----|
| service | ref     | yes      | analysisservice (keyword) |      |
| part_id | text    |          |                           |      |
| hidden  | boolean |          |                           |      |

Example rows (first 6 of 328):

| row | field    | value                           |
|----:|:---------|:--------------------------------|
|   1 | template | HIV                             |
|   1 | service  | hiv                             |
|   1 | part_id  | part-1                          |
|   1 | hidden   | FALSE                           |
|   2 | template | Serum Albumin and Total Protein |
|   2 | service  | serum_total_protein             |
|   2 | part_id  | part-1                          |
|   2 | hidden   | FALSE                           |
|   3 | template | Serum Albumin and Total Protein |
|   3 | service  | serum_albumin                   |
|   3 | part_id  | part-1                          |
|   3 | hidden   | FALSE                           |
|   4 | template | CRP                             |
|   4 | service  | crp                             |
|   4 | part_id  | part-1                          |
|   4 | hidden   | FALSE                           |
|   5 | template | Bone Marrow Aspiration          |
|   5 | service  | bm-parasites                    |
|   5 | part_id  | part-1                          |
|   5 | hidden   | FALSE                           |
|   6 | template | Bone Marrow Aspiration          |
|   6 | service  | bm-cellularity                  |
|   6 | part_id  | part-1                          |
|   6 | hidden   | FALSE                           |

#### TemplatePartitions

Keyed by `template` on the parent sheet (`partitions`).

| column       | kind | required | reference                  | help |
|:-------------|:-----|:---------|:---------------------------|:-----|
| part_id      | text | yes      |                            |      |
| sampletype   | ref  |          | sampletype (title)         |      |
| container    | ref  |          | samplecontainer (title)    |      |
| preservation | ref  |          | samplepreservation (title) |      |

Example rows (first 6 of 69):

| row | field      | value                                |
|----:|:-----------|:-------------------------------------|
|   1 | template   | HIV                                  |
|   1 | part_id    | part-1                               |
|   1 | sampletype | Serum                                |
|   2 | template   | Serum Albumin and Total Protein      |
|   2 | part_id    | part-1                               |
|   2 | sampletype | Serum                                |
|   3 | template   | CRP                                  |
|   3 | part_id    | part-1                               |
|   3 | sampletype | Serum                                |
|   4 | template   | Bone Marrow Aspiration               |
|   4 | part_id    | part-1                               |
|   4 | sampletype | Bone marrow aspirate                 |
|   5 | template   | Pleural Fluid Analysis               |
|   5 | part_id    | part-1                               |
|   5 | sampletype | Pleural fluid                        |
|   6 | template   | CBC and Differential Leucocyte Count |
|   6 | part_id    | part-1                               |
|   6 | sampletype | Whole blood                          |

#### ReferenceResults

Keyed by `reference_definition` on the parent sheet
(`reference_results`).

| column  | kind | required | reference                 | help              |
|:--------|:-----|:---------|:--------------------------|:------------------|
| service | ref  | yes      | analysisservice (keyword) |                   |
| result  | text |          |                           | Expected result   |
| min     | text |          |                           |                   |
| max     | text |          |                           |                   |
| error   | text |          |                           | Permitted error % |

Example rows:

| field                | value             |
|:---------------------|:------------------|
| reference_definition | Example reference |
| service              | serum_creatinine  |
| result               | 1.0               |
| min                  | 0.6               |
| max                  | 1.2               |
| error                | 10                |

#### Breakpoints

Keyed by `table` on the parent sheet (`breakpoints`).

| column        | kind    | required | reference                     | help |
|:--------------|:--------|:---------|:------------------------------|:-----|
| antibiotic    | ref     | yes      | antibiotic (abbreviation)     |      |
| microorganism | ref     | yes      | microorganismcategory (title) |      |
| mic_s         | number  |          |                               |      |
| mic_r         | number  |          |                               |      |
| disk_content  | integer |          |                               |      |
| diameter_s    | integer |          |                               |      |
| diameter_r    | integer |          |                               |      |

Example rows (first 6 of 83):

| row | field         | value                 |
|----:|:--------------|:----------------------|
|   1 | table         | CLSI Enterobacterales |
|   1 | antibiotic    | AMP                   |
|   1 | microorganism | Enterobacterales      |
|   1 | mic_s         | 8                     |
|   1 | mic_r         | 32                    |
|   1 | disk_content  | 10                    |
|   1 | diameter_s    | 17                    |
|   1 | diameter_r    | 13                    |
|   2 | table         | CLSI Enterobacterales |
|   2 | antibiotic    | SAM                   |
|   2 | microorganism | Enterobacterales      |
|   2 | mic_s         | 8                     |
|   2 | mic_r         | 32                    |
|   2 | disk_content  | 10                    |
|   2 | diameter_s    | 15                    |
|   2 | diameter_r    | 11                    |
|   3 | table         | CLSI Enterobacterales |
|   3 | antibiotic    | CZO                   |
|   3 | microorganism | Enterobacterales      |
|   3 | mic_s         | 2                     |
|   3 | mic_r         | 8                     |
|   3 | disk_content  | 0                     |
|   3 | diameter_s    | 0                     |
|   3 | diameter_r    | 0                     |
|   4 | table         | CLSI Enterobacterales |
|   4 | antibiotic    | CXM                   |
|   4 | microorganism | Enterobacterales      |
|   4 | mic_s         | 8                     |
|   4 | mic_r         | 32                    |
|   4 | disk_content  | 30                    |
|   4 | diameter_s    | 18                    |
|   4 | diameter_r    | 14                    |
|   5 | table         | CLSI Enterobacterales |
|   5 | antibiotic    | CTX                   |
|   5 | microorganism | Enterobacterales      |
|   5 | mic_s         | 1                     |
|   5 | mic_r         | 4                     |
|   5 | disk_content  | 30                    |
|   5 | diameter_s    | 23                    |
|   5 | diameter_r    | 19                    |
|   6 | table         | CLSI Enterobacterales |
|   6 | antibiotic    | CRO                   |
|   6 | microorganism | Enterobacterales      |
|   6 | mic_s         | 1                     |
|   6 | mic_r         | 4                     |
|   6 | disk_content  | 30                    |
|   6 | diameter_s    | 23                    |
|   6 | diameter_r    | 19                    |

The equivalent nested call, for a service with several result options
(the first such service in the example workbook):

``` r

senaite_create("analysisservice", list(
  title = "Anti Nuclear Antibody fluorescence pattern",
  keyword = "ana_fluorescence_pattern",
  category = "Anti Nuclear Antibody (ANA)",
  department = "Serology",
  point_of_capture = "lab",
  result_type = "select",
  sort_key = 15,
  price = 0,
  bulk_price = 0,
  vat = 0,
  lower_detection_limit = "0",
  upper_detection_limit = "1000000000",
  exponential_format_precision = 7,
  number_of_required_verifications = 1,
  manual_entry_of_results = TRUE,
  instrument_entry_of_results = TRUE,
  duplicate_variation = 0,
  self_verification = -1,
  method = "-",
  methods = "Default method;-",
  max_time_allowed_days = "5",
  max_time_allowed_hours = "0",
  max_time_allowed_minutes = "0",
  result_options = list(
    list(result_value = "1", result_text = "Homogeneous"),
    list(result_value = "2", result_text = "Speckled"),
    list(result_value = "3", result_text = "Nucleolar"),
    list(result_value = "4", result_text = "Centromere"),
    list(result_value = "5", result_text = "Peripheral (Rim)")
  )
), profile = "lab", dry_run = FALSE)
```

### Day-to-day updates

Updates match the object by its natural key and change only the fields
you name. These are the calls you will write most often after setup.

``` r

# Change a price and a department's manager.
senaite_update("analysisservice", list(keyword = "serum_creatinine", price = 7.50),
               profile = "lab", dry_run = FALSE)
senaite_update("department", list(department_id = "micro",
                                  manager = "alice.microbe@example.org"),
               profile = "lab", dry_run = FALSE)

# Retire an object (the API cannot delete content) and bring it back.
senaite_deactivate("analysisservice", "serum_creatinine", profile = "lab")
senaite_activate("analysisservice", "serum_creatinine", profile = "lab")

# User accounts: create once, then reset the password when needed.
senaite_create_lab_user("analyst1", fullname = "Laboratory Analyst",
                        email = "analyst1@example.org",
                        groups = c("LabManager", "Analyst"), profile = "lab")
senaite_set_password("analyst1", profile = "lab")
```

Each call reads the saved object back and verifies the change. A re-run
with the same values reports `unchanged`, so these examples are safe to
put in a script. The exceptions are the legacy convenience creators:
[`senaite_create_lab_contact()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_contact.md)
always posts a new contact (a re-run can duplicate it), and
[`senaite_create_department()`](https://prcleary.github.io/sen8r/reference/senaite_create_department.md)
errors if the title/code already exists rather than updating it. Prefer
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
for repeatable scripts.

### What is not in the workbook

- **Calculations** (`calculation`) and the service-to-calculation link.
  SENAITE ships calculation formulas as Python code; the API does not
  expose a safe write/expose route, so `calculation` is read-only in
  sen8r (it appears in no sheet and
  `senaite_types(writable_only = TRUE)` omits it), although existing
  calculations still resolve by title — a method’s `calculations` column
  links them. Create calculations and link them to services in the web
  UI (low volume).
- **AnalysisService fields not in the registry.** Everything else on the
  service form is covered (method(s), instrument(s), turn-around/holding
  durations, limits of quantification, duplicate variation,
  self-verification, unit choices, uncertainties, interim fields,
  conditions); the remaining record keys are not Web-UI fields.
- **AnalysisProfile services** are a normal sheet column (`services`,
  `;`-separated service keywords) and are linked on import; the example
  profile links its services.
- **SamplePoint sample types.** The link is a reference list the API
  does not persist; set it in the web UI. The point’s location (GPS),
  elevation, sampling frequency and attachment file are web-UI steps
  too.
- **The laboratory supervisor**, the accreditation logo, and the
  `country` part of the laboratory address (the other address parts, and
  the accreditation/accounting fields, save).
- **Supplier bank/tax fields.** A supplier’s tax number, phones, e-mail,
  account/bank details and address do not persist through the API; its
  website, remarks, IBAN and SWIFT code do.
- **SampleType retention period and sticker defaults.** The retention
  period defaults from the setup value; the sticker-template datagrid
  cannot be saved through the API. Edit both in the web UI.
- **WorksheetTemplate layout and services**, and
  **InterpretationTemplate links** (to legacy analysis templates and
  sample types): web-UI steps.
- **Image and file fields** generally: a lab contact’s signature, an
  instrument’s photo and installation certificate, a method’s document.
- **Editing the AST add-on’s services.** `senaite.ast` creates its own
  services (identification, zone, MIC, breakpoints, report); edit them
  in the web UI if you must. The workbook does not list them.
- **Report templates and dynamic analysis specs.** These are
  instance-specific and are better created in the web UI.

Everything else in this guide is covered by the workbook engine. See the
[setting up a new
instance](https://prcleary.github.io/sen8r/articles/setup-from-scratch.md)
guide for the full walkthrough and the manual-steps checklist, and the
[workbook
import](https://prcleary.github.io/sen8r/articles/workbook-import.md)
guide for dry runs, re-runs, export and comparison.
