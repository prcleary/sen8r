# The type registry: one entry per SENAITE entity. In Phase 2 it drives the
# generated getters and the catalog/index checks. Phase 3 extends each entry
# with field specs, the natural key, dependencies and the per-field write
# method. The package is agnostic to the metadata: everything is data here, not
# hard-coded in the getters or (later) the write engine.
#
# Columns:
#   type        the jsonapi resource / endpoint name (singular)
#   portal_type the SENAITE portal type
#   plural      snake_case plural used for senaite_get_<plural>()
#   catalog     the catalog that indexes the type (NA for uncatalogued add-ons)
#   addon       the add-on that provides the type (NULL for core)

senaite_registry <- function() {
  reg <- data.frame(
    type = character(), portal_type = character(), plural = character(),
    catalog = character(), addon = character(), stringsAsFactors = FALSE
  )
  add <- function(type, portal_type, plural, catalog = NA_character_, addon = NA_character_) {
    reg[nrow(reg) + 1L, ] <<- list(type, portal_type, plural, catalog, addon)
  }

  # Samples and analyses
  add("analysisrequest", "AnalysisRequest", "samples", "senaite_catalog_sample")
  add("analysis", "Analysis", "analyses", "senaite_catalog_analysis")
  add("duplicateanalysis", "DuplicateAnalysis", "duplicate_analyses", "senaite_catalog_analysis")
  add("rejectanalysis", "RejectAnalysis", "reject_analyses", "senaite_catalog_analysis")
  add("referenceanalysis", "ReferenceAnalysis", "reference_analyses", "senaite_catalog_analysis")

  # Clients and contacts
  add("client", "Client", "clients", "senaite_catalog_client")
  add("contact", "Contact", "client_contacts", "senaite_catalog_contact")
  add("labcontact", "LabContact", "lab_contacts", "senaite_catalog_contact")
  add("suppliercontact", "SupplierContact", "supplier_contacts", "senaite_catalog_contact")
  add("patient", "Patient", "patients", "senaite_catalog_patient", "senaite.patient")

  # Reports, worksheets, batches, attachments
  add("arreport", "ARReport", "ar_reports", "senaite_catalog_report")
  add("worksheet", "Worksheet", "worksheets", "senaite_catalog_worksheet")
  add("batch", "Batch", "batches", "senaite_catalog")
  add("attachment", "Attachment", "attachments", "senaite_catalog")
  add("referencesample", "ReferenceSample", "reference_samples", "senaite_catalog")
  add("invoice", "Invoice", "invoices", "senaite_catalog")
  add("autoimportlog", "AutoImportLog", "autoimport_logs", "senaite_catalog_autoimportlog")
  add("auditlog", "AuditLog", "audit_logs", "senaite_catalog_auditlog")

  # Setup: laboratory and global settings
  add("laboratory", "Laboratory", "laboratory", "senaite_catalog_setup")
  add("bikasetup", "BikaSetup", "bika_setup", "senaite_catalog_setup")

  # Setup: departments, categories, services, specs, profiles, calculations
  add("department", "Department", "departments", "senaite_catalog_setup")
  add("analysiscategory", "AnalysisCategory", "analysis_categories", "senaite_catalog_setup")
  add("analysisservice", "AnalysisService", "analysis_services", "senaite_catalog_setup")
  add("analysisspec", "AnalysisSpec", "analysis_specs", "senaite_catalog_setup")
  add("dynamicanalysisspec", "DynamicAnalysisSpec", "dynamic_analysis_specs", "senaite_catalog_setup")
  add("analysisprofile", "AnalysisProfile", "analysis_profiles", "senaite_catalog_setup")
  add("calculation", "Calculation", "calculations", "senaite_catalog_setup")
  add("method", "Method", "methods", "senaite_catalog_setup")

  # Setup: sample types, points, containers, preservations, matrices, conditions
  add("sampletype", "SampleType", "sample_types", "senaite_catalog_setup")
  add("samplepoint", "SamplePoint", "sample_points", "senaite_catalog_setup")
  add("samplecontainer", "SampleContainer", "sample_containers", "senaite_catalog_setup")
  add("containertype", "ContainerType", "container_types", "senaite_catalog_setup")
  add("samplepreservation", "SamplePreservation", "sample_preservations", "senaite_catalog_setup")
  add("samplematrix", "SampleMatrix", "sample_matrices", "senaite_catalog_setup")
  add("samplecondition", "SampleCondition", "sample_conditions", "senaite_catalog_setup")
  add("samplingdeviation", "SamplingDeviation", "sampling_deviations", "senaite_catalog_setup")
  add("sampletemplate", "SampleTemplate", "sample_templates", "senaite_catalog_setup")

  # Setup: instruments
  add("instrument", "Instrument", "instruments", "senaite_catalog_setup")
  add("instrumenttype", "InstrumentType", "instrument_types", "senaite_catalog_setup")
  add("instrumentlocation", "InstrumentLocation", "instrument_locations", "senaite_catalog_setup")
  add("instrumentcalibration", "InstrumentCalibration", "instrument_calibrations", "senaite_catalog_setup")
  add("instrumentcertification", "InstrumentCertification", "instrument_certifications", "senaite_catalog_setup")
  add("instrumentvalidation", "InstrumentValidation", "instrument_validations", "senaite_catalog_setup")
  add("instrumentmaintenancetask", "InstrumentMaintenanceTask", "instrument_maintenance_tasks", "senaite_catalog_setup")
  add("instrumentscheduledtask", "InstrumentScheduledTask", "instrument_scheduled_tasks", "senaite_catalog_setup")

  # Setup: suppliers, manufacturers, products, storage, labels, misc
  add("supplier", "Supplier", "suppliers", "senaite_catalog_setup")
  add("manufacturer", "Manufacturer", "manufacturers", "senaite_catalog_setup")
  add("labproduct", "LabProduct", "lab_products", "senaite_catalog_setup")
  add("storagelocation", "StorageLocation", "storage_locations", "senaite_catalog_setup")
  add("subgroup", "SubGroup", "subgroups", "senaite_catalog_setup")
  add("batchlabel", "BatchLabel", "batch_labels", "senaite_catalog_setup")
  add("label", "Label", "labels", "senaite_catalog_setup")
  add("attachmenttype", "AttachmentType", "attachment_types", "senaite_catalog_setup")
  add("interpretationtemplate", "InterpretationTemplate", "interpretation_templates", "senaite_catalog_setup")
  add("worksheettemplate", "WorksheetTemplate", "worksheet_templates", "senaite_catalog_setup")
  add("referencedefinition", "ReferenceDefinition", "reference_definitions", "senaite_catalog_setup")
  add("pricelist", "Pricelist", "pricelists", "senaite_catalog_setup")
  add("multifile", "Multifile", "multifiles", "senaite_catalog_setup")

  # Add-on types (not catalogued; read through their type endpoint)
  add("antibioticclass", "AntibioticClass", "antibiotic_classes", NA, "senaite.abx")
  add("antibiotic", "Antibiotic", "antibiotics", NA, "senaite.abx")
  add("microorganismcategory", "MicroorganismCategory", "microorganism_categories", NA, "senaite.microorganism")
  add("microorganism", "Microorganism", "microorganisms", NA, "senaite.microorganism")
  add("astpanel", "ASTPanel", "ast_panels", NA, "senaite.ast")
  add("breakpointstable", "BreakpointsTable", "breakpoints_tables", NA, "senaite.ast")
  add("disease", "Disease", "diseases", NA, "senaite.diagnosis")
  add("etiologicagent", "EtiologicAgent", "etiologic_agents", NA, "senaite.diagnosis")
  add("symptom", "Symptom", "symptoms", NA, "senaite.diagnosis")

  reg
}

# Look up one registry entry by type (endpoint) or portal_type.
senaite_registry_entry <- function(type) {
  reg <- senaite_registry()
  hit <- reg[reg$type == type | reg$portal_type == type, ]
  if (!nrow(hit)) return(NULL)
  hit[1L, ]
}