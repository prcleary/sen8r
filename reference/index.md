# Package index

## Connection profiles

Save and manage instance connections.

- [`senaite_set_profile()`](https://prcleary.github.io/sen8r/reference/senaite_set_profile.md)
  : Configure credentials for a named SENAITE instance
- [`senaite_list_profiles()`](https://prcleary.github.io/sen8r/reference/senaite_list_profiles.md)
  : List the SENAITE profiles stored on this computer
- [`senaite_remove_profile()`](https://prcleary.github.io/sen8r/reference/senaite_remove_profile.md)
  : Remove a SENAITE profile's local credentials
- [`senaite_check_connection()`](https://prcleary.github.io/sen8r/reference/senaite_check_connection.md)
  : Check that a profile can reach its SENAITE instance
- [`senaite_target_version()`](https://prcleary.github.io/sen8r/reference/senaite_target_version.md)
  : The SENAITE version this sen8r release targets

## Type registry

The types and fields sen8r can write, generated from the registry.

- [`senaite_types()`](https://prcleary.github.io/sen8r/reference/senaite_types.md)
  : List the SENAITE types sen8r knows about
- [`senaite_fields()`](https://prcleary.github.io/sen8r/reference/senaite_fields.md)
  : Describe the writable fields of a SENAITE type

## Reading data

Query the API and catalog, and discover the instance.

- [`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md)
  : Retrieve records of one SENAITE type
- [`senaite_get_record()`](https://prcleary.github.io/sen8r/reference/senaite_get_record.md)
  : Fetch one SENAITE record by UID
- [`senaite_search()`](https://prcleary.github.io/sen8r/reference/senaite_search.md)
  : Search a SENAITE type with catalog index checks
- [`senaite_catalogs()`](https://prcleary.github.io/sen8r/reference/senaite_catalogs.md)
  : List the catalogs on a SENAITE instance
- [`senaite_catalog_indexes()`](https://prcleary.github.io/sen8r/reference/senaite_catalog_indexes.md)
  : Get the search indexes for a SENAITE catalog
- [`senaite_version()`](https://prcleary.github.io/sen8r/reference/senaite_version.md)
  : Get SENAITE version metadata
- [`senaite_addons()`](https://prcleary.github.io/sen8r/reference/senaite_addons.md)
  : List the SENAITE add-ons installed on an instance
- [`senaite_has_addon()`](https://prcleary.github.io/sen8r/reference/senaite_has_addon.md)
  : Whether a SENAITE add-on is installed
- [`senaite_get_samples()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_analyses()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_duplicate_analyses()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_reject_analyses()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_reference_analyses()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_clients()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_client_contacts()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_lab_contacts()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_supplier_contacts()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_patients()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_ar_reports()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_worksheets()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_batches()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_attachments()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_reference_samples()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_invoices()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_autoimport_logs()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_audit_logs()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_laboratory()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_bika_setup()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_departments()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_analysis_categories()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_analysis_services()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_analysis_specs()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_dynamic_analysis_specs()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_analysis_profiles()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_calculations()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_methods()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_sample_types()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_sample_points()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_sample_containers()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_container_types()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_sample_preservations()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_sample_matrices()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_sample_conditions()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_sampling_deviations()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_sample_templates()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_instruments()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_instrument_types()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_instrument_locations()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_instrument_calibrations()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_instrument_certifications()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_instrument_validations()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_instrument_maintenance_tasks()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_instrument_scheduled_tasks()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_suppliers()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_manufacturers()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_lab_products()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_storage_locations()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_subgroups()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_batch_labels()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_labels()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_attachment_types()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_interpretation_templates()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_worksheet_templates()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_reference_definitions()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_pricelists()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_multifiles()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_antibiotic_classes()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_antibiotics()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_microorganism_categories()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_microorganisms()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_ast_panels()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_breakpoints_tables()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_diseases()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_etiologic_agents()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  [`senaite_get_symptoms()`](https://prcleary.github.io/sen8r/reference/senaite_getters.md)
  : Retrieve records of one SENAITE type

## Extracting and refreshing

Analysis-ready tables and the daily refresh.

- [`senaite_extract_samples()`](https://prcleary.github.io/sen8r/reference/senaite_extract_samples.md)
  : Extract samples
- [`senaite_extract_results()`](https://prcleary.github.io/sen8r/reference/senaite_extract_results.md)
  : Extract results
- [`senaite_extract_patients()`](https://prcleary.github.io/sen8r/reference/senaite_extract_patients.md)
  : Extract patients
- [`senaite_flatten()`](https://prcleary.github.io/sen8r/reference/senaite_flatten.md)
  : Flatten SENAITE records into a data.table
- [`senaite_decode_results()`](https://prcleary.github.io/sen8r/reference/senaite_decode_results.md)
  : Translate SENAITE result codes to labels (vectorised)
- [`senaite_refresh()`](https://prcleary.github.io/sen8r/reference/senaite_refresh.md)
  : Run the daily full refresh

## AMR outputs

Antibiograms and the isolate line list.

- [`senaite_extract_ast()`](https://prcleary.github.io/sen8r/reference/senaite_extract_ast.md)
  : Extract AST results
- [`senaite_extract_isolates()`](https://prcleary.github.io/sen8r/reference/senaite_extract_isolates.md)
  : Extract an isolate line list

## Creating and updating

- [`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
  : Create or update one SENAITE object from readable values
- [`senaite_update()`](https://prcleary.github.io/sen8r/reference/senaite_update.md)
  : Update one SENAITE object from readable values
- [`senaite_create_lab_contact()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_contact.md)
  : Create a SENAITE laboratory contact
- [`senaite_create_department()`](https://prcleary.github.io/sen8r/reference/senaite_create_department.md)
  : Create a SENAITE department
- [`senaite_deactivate()`](https://prcleary.github.io/sen8r/reference/senaite_deactivate.md)
  : Deactivate a setup object
- [`senaite_activate()`](https://prcleary.github.io/sen8r/reference/senaite_activate.md)
  : Reactivate a setup object
- [`senaite_create_lab_user()`](https://prcleary.github.io/sen8r/reference/senaite_create_lab_user.md)
  : Create a lab user account and link it to a contact
- [`senaite_set_password()`](https://prcleary.github.io/sen8r/reference/senaite_set_password.md)
  : Set a user's password

## Workbook setup

Template, validation, import, export and comparison.

- [`senaite_write_template()`](https://prcleary.github.io/sen8r/reference/senaite_write_template.md)
  : Write the setup workbook template
- [`senaite_read_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_read_workbook.md)
  : Read a setup workbook, keeping every column as text
- [`senaite_check_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_check_workbook.md)
  : Check a setup workbook offline
- [`senaite_import_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_import_workbook.md)
  : Import a setup workbook into an instance
- [`senaite_export_setup()`](https://prcleary.github.io/sen8r/reference/senaite_export_setup.md)
  : Export an instance's setup to the workbook format
- [`senaite_compare_workbooks()`](https://prcleary.github.io/sen8r/reference/senaite_compare_workbooks.md)
  : Compare an import workbook with an export
- [`senaite_convert_legacy_export()`](https://prcleary.github.io/sen8r/reference/senaite_convert_legacy_export.md)
  : Convert a legacy setup export to a sen8r workbook
- [`senaite_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_example_workbook.md)
  : An example laboratory workbook
- [`senaite_write_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_write_example_workbook.md)
  : Write the example workbook to a file
- [`senaite_write_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_write_workbook.md)
  : Write a workbook to a file

## Test data

Disposable patients, samples, workflow and results.

- [`senaite_create_patient()`](https://prcleary.github.io/sen8r/reference/senaite_create_patient.md)
  : Create a patient (test instances only)
- [`senaite_create_sample()`](https://prcleary.github.io/sen8r/reference/senaite_create_sample.md)
  : Create a sample (test instances only)
- [`senaite_do_transition()`](https://prcleary.github.io/sen8r/reference/senaite_do_transition.md)
  : Perform a workflow transition (test instances only)
- [`senaite_set_results()`](https://prcleary.github.io/sen8r/reference/senaite_set_results.md)
  : Set results on a sample's analyses (test instances only)
- [`senaite_generate_test_data()`](https://prcleary.github.io/sen8r/reference/senaite_generate_test_data.md)
  : Generate test data (test instances only)

## Utilities

- [`senaite_lookup()`](https://prcleary.github.io/sen8r/reference/senaite_lookup.md)
  : Create a cached lookup for a SENAITE endpoint
- [`senaite_download_reports()`](https://prcleary.github.io/sen8r/reference/senaite_download_reports.md)
  : Download SENAITE report files
