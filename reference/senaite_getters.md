# Retrieve records of one SENAITE type

Each wrapper calls
[`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md)
with a fixed type. For example, `senaite_get_samples()` queries the
`analysisrequest` endpoint. The selected profile supplies the instance
URL and credentials.

## Usage

``` r
senaite_get_samples(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_analyses(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_duplicate_analyses(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_reject_analyses(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_reference_analyses(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_clients(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_client_contacts(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_lab_contacts(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_supplier_contacts(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_patients(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_ar_reports(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_worksheets(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_batches(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_attachments(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_reference_samples(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_invoices(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_autoimport_logs(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_audit_logs(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_laboratory(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_bika_setup(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_departments(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_analysis_categories(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_analysis_services(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_analysis_specs(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_dynamic_analysis_specs(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_analysis_profiles(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_calculations(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_methods(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_sample_types(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_sample_points(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_sample_containers(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_container_types(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_sample_preservations(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_sample_matrices(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_sample_conditions(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_sampling_deviations(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_sample_templates(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_instruments(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_instrument_types(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_instrument_locations(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_instrument_calibrations(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_instrument_certifications(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_instrument_validations(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_instrument_maintenance_tasks(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_instrument_scheduled_tasks(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_suppliers(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_manufacturers(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_lab_products(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_storage_locations(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_subgroups(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_batch_labels(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_labels(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_attachment_types(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_interpretation_templates(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_worksheet_templates(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_reference_definitions(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_pricelists(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_multifiles(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_antibiotic_classes(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_antibiotics(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_microorganism_categories(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_microorganisms(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_ast_panels(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_breakpoints_tables(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_diseases(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_etiologic_agents(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)

senaite_get_symptoms(
  query = list(),
  complete = FALSE,
  children = FALSE,
  page_size = 100,
  flatten = FALSE,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)
```

## Arguments

- query:

  A named list of filters. A vector value becomes repeated keys
  (combined with OR). Do not include `limit` or `b_start`; paging is
  managed.

- complete:

  If `TRUE`, return every field (`complete=yes`), not just the catalog
  metadata columns.

- children:

  If `TRUE`, include child objects (`children=yes`).

- page_size:

  Positive whole number of records per page.

- flatten:

  If `TRUE`, return a
  [`senaite_flatten()`](https://prcleary.github.io/sen8r/reference/senaite_flatten.md)
  data.table instead of a list of records.

- profile:

  Connection profile. Defaults to the resolved default profile.

- verbose:

  If `TRUE`, report download progress.

## Value

A list of records, or a data.table when `flatten = TRUE`. An empty
collection returns an empty list.

## Details

The wrappers map to these SENAITE endpoints:

|                                              |                             |
|----------------------------------------------|-----------------------------|
| Getter                                       | Endpoint                    |
| `senaite_get_samples()`                      | `analysisrequest`           |
| `senaite_get_analyses()`                     | `analysis`                  |
| `senaite_get_duplicate_analyses()`           | `duplicateanalysis`         |
| `senaite_get_reject_analyses()`              | `rejectanalysis`            |
| `senaite_get_reference_analyses()`           | `referenceanalysis`         |
| `senaite_get_clients()`                      | `client`                    |
| `senaite_get_client_contacts()`              | `contact`                   |
| `senaite_get_lab_contacts()`                 | `labcontact`                |
| `senaite_get_supplier_contacts()`            | `suppliercontact`           |
| `senaite_get_patients()`                     | `patient`                   |
| `senaite_get_ar_reports()`                   | `arreport`                  |
| `senaite_get_worksheets()`                   | `worksheet`                 |
| `senaite_get_batches()`                      | `batch`                     |
| `senaite_get_attachments()`                  | `attachment`                |
| `senaite_get_reference_samples()`            | `referencesample`           |
| `senaite_get_invoices()`                     | `invoice`                   |
| `senaite_get_autoimport_logs()`              | `autoimportlog`             |
| `senaite_get_audit_logs()`                   | `auditlog`                  |
| `senaite_get_laboratory()`                   | `laboratory`                |
| `senaite_get_bika_setup()`                   | `bikasetup`                 |
| `senaite_get_departments()`                  | `department`                |
| `senaite_get_analysis_categories()`          | `analysiscategory`          |
| `senaite_get_analysis_services()`            | `analysisservice`           |
| `senaite_get_analysis_specs()`               | `analysisspec`              |
| `senaite_get_dynamic_analysis_specs()`       | `dynamicanalysisspec`       |
| `senaite_get_analysis_profiles()`            | `analysisprofile`           |
| `senaite_get_calculations()`                 | `calculation`               |
| `senaite_get_methods()`                      | `method`                    |
| `senaite_get_sample_types()`                 | `sampletype`                |
| `senaite_get_sample_points()`                | `samplepoint`               |
| `senaite_get_sample_containers()`            | `samplecontainer`           |
| `senaite_get_container_types()`              | `containertype`             |
| `senaite_get_sample_preservations()`         | `samplepreservation`        |
| `senaite_get_sample_matrices()`              | `samplematrix`              |
| `senaite_get_sample_conditions()`            | `samplecondition`           |
| `senaite_get_sampling_deviations()`          | `samplingdeviation`         |
| `senaite_get_sample_templates()`             | `sampletemplate`            |
| `senaite_get_instruments()`                  | `instrument`                |
| `senaite_get_instrument_types()`             | `instrumenttype`            |
| `senaite_get_instrument_locations()`         | `instrumentlocation`        |
| `senaite_get_instrument_calibrations()`      | `instrumentcalibration`     |
| `senaite_get_instrument_certifications()`    | `instrumentcertification`   |
| `senaite_get_instrument_validations()`       | `instrumentvalidation`      |
| `senaite_get_instrument_maintenance_tasks()` | `instrumentmaintenancetask` |
| `senaite_get_instrument_scheduled_tasks()`   | `instrumentscheduledtask`   |
| `senaite_get_suppliers()`                    | `supplier`                  |
| `senaite_get_manufacturers()`                | `manufacturer`              |
| `senaite_get_lab_products()`                 | `labproduct`                |
| `senaite_get_storage_locations()`            | `storagelocation`           |
| `senaite_get_subgroups()`                    | `subgroup`                  |
| `senaite_get_batch_labels()`                 | `batchlabel`                |
| `senaite_get_labels()`                       | `label`                     |
| `senaite_get_attachment_types()`             | `attachmenttype`            |
| `senaite_get_interpretation_templates()`     | `interpretationtemplate`    |
| `senaite_get_worksheet_templates()`          | `worksheettemplate`         |
| `senaite_get_reference_definitions()`        | `referencedefinition`       |
| `senaite_get_pricelists()`                   | `pricelist`                 |
| `senaite_get_multifiles()`                   | `multifile`                 |
| `senaite_get_antibiotic_classes()`           | `antibioticclass`           |
| `senaite_get_antibiotics()`                  | `antibiotic`                |
| `senaite_get_microorganism_categories()`     | `microorganismcategory`     |
| `senaite_get_microorganisms()`               | `microorganism`             |
| `senaite_get_ast_panels()`                   | `astpanel`                  |
| `senaite_get_breakpoints_tables()`           | `breakpointstable`          |
| `senaite_get_diseases()`                     | `disease`                   |
| `senaite_get_etiologic_agents()`             | `etiologicagent`            |
| `senaite_get_symptoms()`                     | `symptom`                   |

Use `complete = TRUE` for every field (catalog metadata is the default),
`children = TRUE` for child objects, and `flatten = TRUE` for a
one-row-per-record data.table.
[`senaite_search()`](https://prcleary.github.io/sen8r/reference/senaite_search.md)
is the checked alternative when a filter must match a catalog index.

## See also

[`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md),
[`senaite_set_profile()`](https://prcleary.github.io/sen8r/reference/senaite_set_profile.md)

## Examples

``` r
if (FALSE) { # \dontrun{
clients <- senaite_get_clients()
verified <- senaite_get_samples(query = list(review_state = "verified"))
antibiotics <- senaite_get_antibiotics(flatten = TRUE)
results <- senaite_get_analyses(complete = TRUE, flatten = TRUE)
} # }
```
