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


# Write specs --------------------------------------------------------------
#
# Phase 3 extends the registry with per-entity write metadata and per-field
# specs. These drive the write engine and the workbook; the package stays
# agnostic because everything is data here. Field write methods come from the
# Phase 1 spikes (see the developer article).

# One field spec. `column` is the workbook column; `write`/`read` are the API
# keys; `kind` governs validation and read-back comparison; `to`/`match` define
# a reference (target entity and the field to match on).
field <- function(column, write, read = NULL, kind = "text", required = FALSE,
                  updatable = TRUE, to = NULL, match = NULL, help = "",
                  transient = FALSE) {
  list(column = column, write = write, read = read %||% write, kind = kind,
       required = required, updatable = updatable, to = to, match = match,
       help = help, transient = transient)
}

# Write metadata + field specs per entity, keyed by type. `folder` is relative
# to the site root (resolved at run time, never hard-coded with /senaite).
# `key` is the natural-key column (NA for a singleton). `write_method` is the
# transport proven in Phase 1: "restapi", "jsonapi" or "user".
senaite_write_specs <- function() {
  list(
    laboratory = list(
      sheet = "Laboratory", folder = "bika_setup/laboratory", framework = "AT",
      key = NA_character_, depends_on = character(), write_method = "restapi",
      singleton = TRUE,
      fields = list(
        field("name", "Name", kind = "text", help = "Laboratory name"),
        field("email_address", "EmailAddress", kind = "text"),
        field("phone", "Phone", kind = "text"),
        field("lab_url", "LabURL", kind = "text")
        # Supervisor (a user reference) and PhysicalAddress (a record field)
        # cannot be saved through the API yet; set them in the web UI.
      )
    ),
    labcontact = list(
      sheet = "LabContacts", folder = "bika_setup/bika_labcontacts",
      framework = "AT", key = "email_address", depends_on = character(),
      write_method = "jsonapi", singleton = FALSE,
      fields = list(
        field("firstname", "Firstname", kind = "text", required = TRUE),
        field("surname", "Surname", kind = "text", required = TRUE),
        field("email_address", "EmailAddress", kind = "text"),
        field("salutation", "Salutation", kind = "text"),
        field("middle_initial", "Middleinitial", kind = "text"),
        field("middle_name", "Middlename", kind = "text"),
        field("job_title", "JobTitle", kind = "text"),
        field("business_phone", "BusinessPhone", kind = "text"),
        field("business_fax", "BusinessFax", kind = "text"),
        field("home_phone", "HomePhone", kind = "text"),
        field("mobile_phone", "MobilePhone", kind = "text"),
        field("physical", "PhysicalAddress", kind = "address"),
        field("postal", "PostalAddress", kind = "address"),
        field("departments", "Departments", kind = "refs", to = "department",
              match = "title", help = "Department titles, separated by ';'"),
        field("username", "Username", kind = "text",
              help = "Linked login (set by LabUsers)")
      )
    ),
    department = list(
      sheet = "Departments", folder = "setup/departments", framework = "DX",
      key = "department_id", depends_on = "labcontact", write_method = "restapi",
      singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("department_id", "department_id", kind = "text", required = TRUE,
              updatable = FALSE, help = "Unique department code (natural key)"),
        field("manager", "manager", kind = "ref", to = "labcontact",
              match = "email_address", required = TRUE,
              help = "Manager's lab-contact email"),
        field("description", "description", kind = "text")
      )
    ),
    client = list(
      sheet = "Clients", folder = "clients", framework = "AT",
      key = "client_id", depends_on = character(), write_method = "jsonapi",
      singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("client_id", "ClientID", kind = "text", required = TRUE,
              updatable = FALSE, help = "Unique client code (natural key)"),
        field("name", "Name", kind = "text"),
        field("email_address", "EmailAddress", kind = "text"),
        field("phone", "Phone", kind = "text"),
        field("fax", "Fax", kind = "text")
        # PhysicalAddress/PostalAddress record fields cannot be saved through
        # the API yet (HTTP 500); set them in the web UI.
      )
    ),
    contact = list(
      sheet = "ClientContacts", folder = "clients", framework = "AT",
      key = "email_address", depends_on = "client", write_method = "jsonapi",
      parent_field = "client", singleton = FALSE,
      fields = list(
        field("client", "Client", kind = "ref", to = "client", match = "client_id",
              required = TRUE, transient = TRUE,
              help = "Client code (the contact is created inside it)"),
        field("firstname", "Firstname", kind = "text", required = TRUE),
        field("surname", "Surname", kind = "text", required = TRUE),
        field("email_address", "EmailAddress", kind = "text"),
        field("job_title", "JobTitle", kind = "text"),
        field("business_phone", "BusinessPhone", kind = "text")
      )
    ),
    containertype = list(
      sheet = "ContainerTypes", folder = "setup/containertypes", framework = "DX",
      key = "title", depends_on = character(), write_method = "restapi",
      singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text")
      )
    ),
    samplepreservation = list(
      sheet = "Preservations", folder = "setup/samplepreservations",
      framework = "DX", key = "title", depends_on = character(),
      write_method = "restapi", singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("category", "category", kind = "choice", required = TRUE,
              help = "field or lab"),
        field("description", "description", kind = "text")
      )
    ),
    samplecontainer = list(
      sheet = "Containers", folder = "setup/samplecontainers", framework = "DX",
      key = "title", depends_on = "containertype", write_method = "restapi",
      singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("containertype", "containertype", kind = "ref",
              to = "containertype", match = "title"),
        field("capacity", "capacity", kind = "text"),
        field("pre_preserved", "pre_preserved", kind = "boolean"),
        field("security_seal_intact", "security_seal_intact", kind = "boolean")
      )
    ),
    samplematrix = list(
      sheet = "SampleMatrices", folder = "setup/samplematrices", framework = "DX",
      key = "title", depends_on = character(), write_method = "restapi",
      singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text")
      )
    ),
    sampletype = list(
      sheet = "SampleTypes", folder = "setup/sampletypes", framework = "DX",
      key = "prefix", depends_on = "samplematrix", write_method = "jsonapi",
      singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("prefix", "prefix", kind = "text", required = TRUE,
              updatable = FALSE, help = "Unique sample-type prefix (natural key)"),
        field("min_volume", "min_volume", kind = "text", required = TRUE),
        field("hazardous", "hazardous", kind = "boolean")
        # sample_matrix: a DX reference that neither JSON nor restapi saves
        # cleanly (JSON skips it; restapi fails on a Duration default). Set it
        # in the web UI.
      )
    ),
    samplepoint = list(
      sheet = "SamplePoints", folder = "setup/samplepoints", framework = "DX",
      key = "title", depends_on = "sampletype", write_method = "restapi",
      singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("sample_types", "sample_types", kind = "refs",
              to = "sampletype", match = "title"),
        field("composite", "composite", kind = "boolean")
      )
    ),
    manufacturer = list(
      sheet = "Manufacturers", folder = "setup/manufacturers", framework = "DX",
      key = "title", depends_on = character(), write_method = "restapi",
      singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text")
      )
    ),
    supplier = list(
      sheet = "Suppliers", folder = "setup/suppliers", framework = "DX",
      key = "title", depends_on = character(), write_method = "restapi",
      singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE)
        # description does not persist through the API for this type.
      )
    ),
    method = list(
      sheet = "Methods", folder = "methods", framework = "AT",
      key = "title", depends_on = character(), write_method = "jsonapi",
      singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text")
      )
    ),
    instrumenttype = list(
      sheet = "InstrumentTypes", folder = "setup/instrumenttypes", framework = "DX",
      key = "title", depends_on = character(), write_method = "restapi",
      singleton = FALSE,
      fields = list(field("title", "title", kind = "text", required = TRUE),
                    field("description", "description", kind = "text"))
    ),
    instrumentlocation = list(
      sheet = "InstrumentLocations", folder = "setup/instrumentlocations",
      framework = "DX", key = "title", depends_on = character(),
      write_method = "restapi", singleton = FALSE,
      fields = list(field("title", "title", kind = "text", required = TRUE),
                    field("description", "description", kind = "text"))
    ),
    analysiscategory = list(
      sheet = "AnalysisCategories", folder = "setup/analysiscategories",
      framework = "DX", key = "title", depends_on = "department",
      write_method = "restapi", singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("department", "department", kind = "ref", to = "department",
              match = "title", required = TRUE),
        field("description", "description", kind = "text"),
        field("sort_key", "sort_key", kind = "number")
      )
    ),
    calculation = list(
      sheet = "Calculations", folder = "bika_setup/bika_calculations",
      framework = "AT", key = "title", depends_on = "analysisservice",
      write_method = "jsonapi", singleton = FALSE,
      fields = list(field("title", "title", kind = "text", required = TRUE),
                    field("description", "description", kind = "text"))
    ),
    subgroup = list(
      sheet = "SubGroups", folder = "setup/subgroups", framework = "DX",
      key = "title", depends_on = character(), write_method = "restapi",
      singleton = FALSE,
      fields = list(field("title", "title", kind = "text", required = TRUE),
                    field("sort_key", "sort_key", kind = "number"),
                    field("description", "description", kind = "text"))
    ),
    samplecondition = list(
      sheet = "SampleConditions", folder = "setup/sampleconditions",
      framework = "DX", key = "title", depends_on = character(),
      write_method = "restapi", singleton = FALSE,
      fields = list(field("title", "title", kind = "text", required = TRUE),
                    field("description", "description", kind = "text"))
    ),
    samplingdeviation = list(
      sheet = "SamplingDeviations", folder = "setup/samplingdeviations",
      framework = "DX", key = "title", depends_on = character(),
      write_method = "restapi", singleton = FALSE,
      fields = list(field("title", "title", kind = "text", required = TRUE),
                    field("description", "description", kind = "text"))
    ),
    attachmenttype = list(
      sheet = "AttachmentTypes", folder = "setup/attachmenttypes",
      framework = "DX", key = "title", depends_on = character(),
      write_method = "restapi", singleton = FALSE,
      fields = list(field("title", "title", kind = "text", required = TRUE),
                    field("description", "description", kind = "text"))
    ),
    batchlabel = list(
      sheet = "BatchLabels", folder = "setup/batchlabels", framework = "DX",
      key = "title", depends_on = character(), write_method = "restapi",
      singleton = FALSE,
      fields = list(field("title", "title", kind = "text", required = TRUE))
    ),
    label = list(
      sheet = "Labels", folder = "setup/labels", framework = "DX",
      key = "title", depends_on = character(), write_method = "restapi",
      singleton = FALSE,
      fields = list(field("title", "title", kind = "text", required = TRUE),
                    field("description", "description", kind = "text"))
    ),
    storagelocation = list(
      sheet = "StorageLocations", folder = "setup/storagelocations",
      framework = "DX", key = "title", depends_on = character(),
      write_method = "restapi", singleton = FALSE,
      fields = list(field("title", "title", kind = "text", required = TRUE),
                    field("description", "description", kind = "text"))
    ),
    labproduct = list(
      sheet = "LabProducts", folder = "setup/labproducts", framework = "DX",
      key = "title", depends_on = character(), write_method = "restapi",
      singleton = FALSE,
      fields = list(field("title", "title", kind = "text", required = TRUE),
                    field("labproduct_price", "labproduct_price", kind = "text"))
    ),
    etiologicagent = list(
      sheet = "EtiologicAgents", folder = "bika_setup/etiologic_agents",
      framework = "DX", key = "title", depends_on = character(),
      write_method = "restapi", singleton = FALSE, addon = "senaite.diagnosis",
      fields = list(field("title", "title", kind = "text", required = TRUE),
                    field("description", "description", kind = "text"))
    ),
    disease = list(
      sheet = "Diseases", folder = "bika_setup/diseases", framework = "DX",
      key = "code", depends_on = character(), write_method = "restapi",
      singleton = FALSE, addon = "senaite.diagnosis",
      fields = list(field("code", "code", kind = "text", required = TRUE,
                          updatable = FALSE, help = "Unique disease code (natural key)"),
                    field("title", "title", kind = "text", required = TRUE),
                    field("description", "description", kind = "text"))
    ),
    symptom = list(
      sheet = "Symptoms", folder = "bika_setup/symptoms", framework = "DX",
      key = "code", depends_on = character(), write_method = "restapi",
      singleton = FALSE, addon = "senaite.diagnosis",
      fields = list(field("code", "code", kind = "text", required = TRUE,
                          updatable = FALSE, help = "Unique symptom code (natural key)"),
                    field("title", "title", kind = "text", required = TRUE),
                    field("description", "description", kind = "text"))
    )
  )
}

# Full entity spec: registry row + write metadata. NULL if no write support yet.
senaite_entity <- function(type) {
  entry <- senaite_registry_entry(type)
  if (is.null(entry)) return(NULL)
  spec <- senaite_write_specs()[[type]]
  if (is.null(spec)) return(NULL)
  c(list(type = entry$type, portal_type = entry$portal_type,
         plural = entry$plural, catalog = entry$catalog, addon = entry$addon),
    spec)
}

# Entity types that have write support, in dependency (creation) order.
senaite_creation_order <- function() {
  specs <- senaite_write_specs()
  ordered <- character()
  remaining <- names(specs)
  while (length(remaining)) {
    ready <- remaining[vapply(remaining, function(t) {
      deps <- specs[[t]]$depends_on
      deps <- deps[deps %in% names(specs)]   # ignore not-yet-registered deps
      all(deps %in% ordered)
    }, logical(1))]
    if (!length(ready)) {
      stop("Dependency cycle among: ", paste(remaining, collapse = ", "),
           call. = FALSE)
    }
    ordered <- c(ordered, ready)
    remaining <- setdiff(remaining, ready)
  }
  ordered
}