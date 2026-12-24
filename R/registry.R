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

# Normalise a type name for matching: lower case, without separators.
registry_key <- function(x) gsub("[_[:space:]-]+", "", tolower(as.character(x)))

# Look up one registry entry by type (endpoint), portal type, plural getter
# name or its singular. So "contact", "Contact", "client_contacts" and
# "clientcontact" all name the client-contact entity.
senaite_registry_entry <- function(type) {
  reg <- senaite_registry()
  if (!is.character(type) || length(type) != 1L || is.na(type)) return(NULL)
  hit <- reg[reg$type == type | reg$portal_type == type, ]
  if (nrow(hit)) return(hit[1L, ])
  key <- registry_key(type)
  variants <- function(row) {
    c(row$type, row$portal_type, row$plural, sub("s$", "", row$plural))
  }
  matched <- vapply(seq_len(nrow(reg)), function(i)
    key %in% registry_key(variants(reg[i, ])), logical(1))
  if (!any(matched)) return(NULL)
  reg[which(matched)[1L], ]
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
                  transient = FALSE, child_sheet = NULL, child_key = NULL,
                  child_fields = NULL, via_form = FALSE, via_json = FALSE,
                  via_restapi = FALSE, choices = NULL, requires_in = NULL,
                  read_via_restapi = FALSE) {
  list(column = column, write = write, read = read %||% write, kind = kind,
       required = required, updatable = updatable, to = to, match = match,
       help = help, transient = transient, child_sheet = child_sheet,
       child_key = child_key, child_fields = child_fields, via_form = via_form,
       via_json = via_json, via_restapi = via_restapi, choices = choices,
       requires_in = requires_in, read_via_restapi = read_via_restapi)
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
        field("lab_url", "LabURL", kind = "text"),
        field("physical", "PhysicalAddress", kind = "address",
              help = "Via restapi PATCH; supply complete parts (a PATCH replaces the record)"),
        field("postal", "PostalAddress", kind = "address",
              help = "Via restapi PATCH; supply complete parts (a PATCH replaces the record)"),
        field("billing", "BillingAddress", kind = "address",
              help = "Invoicing address; via restapi PATCH like the other addresses"),
        field("tax_number", "TaxNumber", kind = "text", help = "VAT number"),
        field("fax", "Fax", kind = "text"),
        field("account_type", "AccountType", kind = "text"),
        field("account_name", "AccountName", kind = "text"),
        field("account_number", "AccountNumber", kind = "text"),
        field("bank_name", "BankName", kind = "text"),
        field("bank_branch", "BankBranch", kind = "text"),
        field("confidence", "Confidence", kind = "integer",
              help = "Confidence level % reported with published results"),
        field("laboratory_accredited", "LaboratoryAccredited", kind = "boolean"),
        field("accreditation_body", "AccreditationBody", kind = "text",
              help = "Accreditation body abbreviation, e.g. SANAS"),
        field("accreditation_body_url", "AccreditationBodyURL", kind = "text"),
        field("accreditation", "Accreditation", kind = "text",
              help = "Accreditation standard, e.g. ISO 17025"),
        field("accreditation_reference", "AccreditationReference", kind = "text"),
        field("accreditation_page_header", "AccreditationPageHeader", kind = "text",
              help = "Text shown on the accreditation page of reports")
        # Supervisor (a user reference) is accepted by the API but not saved;
        # set it in the web UI. The Laboratory address `country` part returns
        # HTTP 500 via restapi PATCH in every format tried (2.6.0); omit it.
        # AccreditationBodyLogo is an image upload: set it in the web UI.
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
        field("default_department", "DefaultDepartment", kind = "ref",
              to = "department", match = "title", requires_in = "departments",
              help = "Default department title; must be one of `departments`"),
        field("username", "Username", kind = "text",
              help = "Linked login (set by LabUsers)")
        # Signature is an image upload: set it in the web UI.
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
        # `Name` is a getter returning the title: the client is named by title.
        field("email_address", "EmailAddress", kind = "text"),
        field("phone", "Phone", kind = "text"),
        field("fax", "Fax", kind = "text"),
        field("physical", "PhysicalAddress", kind = "address"),
        field("postal", "PostalAddress", kind = "address"),
        field("billing", "BillingAddress", kind = "address",
              help = "Invoicing address"),
        field("tax_number", "TaxNumber", kind = "text"),
        field("bulk_discount", "BulkDiscount", kind = "boolean"),
        field("member_discount_applies", "MemberDiscountApplies", kind = "boolean"),
        field("account_type", "AccountType", kind = "text"),
        field("account_name", "AccountName", kind = "text"),
        field("account_number", "AccountNumber", kind = "text"),
        field("bank_name", "BankName", kind = "text"),
        field("bank_branch", "BankBranch", kind = "text"),
        field("cc_emails", "CCEmails", kind = "text",
              help = "Report e-mail CC addresses"),
        field("default_decimal_mark", "DefaultDecimalMark", kind = "boolean"),
        field("decimal_mark", "DecimalMark", kind = "choice")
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
        field("business_phone", "BusinessPhone", kind = "text"),
        field("salutation", "Salutation", kind = "text"),
        field("middle_initial", "Middleinitial", kind = "text"),
        field("middle_name", "Middlename", kind = "text"),
        field("department", "Department", kind = "text"),
        field("business_fax", "BusinessFax", kind = "text"),
        field("home_phone", "HomePhone", kind = "text"),
        field("mobile_phone", "MobilePhone", kind = "text"),
        field("physical", "PhysicalAddress", kind = "address"),
        field("postal", "PostalAddress", kind = "address")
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
      key = "title", depends_on = c("containertype", "samplepreservation"),
      write_method = "restapi", singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text"),
        field("containertype", "containertype", kind = "ref",
              to = "containertype", match = "title"),
        field("preservation", "preservation", kind = "ref",
              to = "samplepreservation", match = "title",
              help = "Required when the container is pre-preserved"),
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
      key = "prefix", depends_on = c("samplematrix", "containertype"),
      write_method = "jsonapi",
      singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text"),
        field("prefix", "prefix", kind = "text", required = TRUE,
              updatable = FALSE, help = "Unique sample-type prefix (natural key)"),
        field("min_volume", "min_volume", kind = "text", required = TRUE),
        field("hazardous", "hazardous", kind = "boolean"),
        field("sample_matrix", "sample_matrix", kind = "ref",
              to = "samplematrix", match = "title", via_restapi = TRUE,
              help = "Sample matrix title; set via restapi (a DX reference)"),
        field("container_type", "container_type", kind = "ref",
              to = "containertype", match = "title", via_restapi = TRUE,
              help = "Default container type title; set via restapi (a DX reference)")
        # retention_period (a DX DurationField, required with a setup
        # default) has no proven write route: the API refused the same
        # timedelta dict for a sample point's sampling_frequency, so set it
        # in the web UI. `process_time` appears in no SENAITE 2.6.0 core
        # schema (the audit saw it on an instance with add-ons), so sen8r
        # does not model it. admitted_sticker_templates (a one-row datagrid
        # with a Set subfield) does not save through the API either (probed
        # live on 2.6.0: jsonapi create/update silently drop it; restapi
        # PATCH answers 400 "Object is of wrong type" for list, string and
        # set-object encodings) - set the sticker defaults in the web UI.
      )
    ),
    samplepoint = list(
      sheet = "SamplePoints", folder = "setup/samplepoints", framework = "DX",
      key = "title", depends_on = "sampletype", write_method = "restapi",
      singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text"),
        field("sample_types", "sample_types", kind = "refs",
              to = "sampletype", match = "title"),
        field("composite", "composite", kind = "boolean")
        # elevation (rejected in every form tried), sampling_frequency (a
        # timedelta the API refuses as a dict), attachment_file (a file) and
        # location (a nested GPS record of latitude/longitude degree-minute-
        # second parts, which sen8r's flat record fields cannot express)
        # stay web-UI steps.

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
        field("title", "title", kind = "text", required = TRUE),
        field("website", "website", kind = "text"),
        field("remarks", "remarks", kind = "text"),
        field("iban", "iban", kind = "text"),
        field("swift_code", "swift_code", kind = "text")
        # The remaining form fields (tax number, phones, e-mail, account/bank
        # details, address, nib, description) do not persist through the API
        # for this type (verified 2.6.0): set them in the web UI.
      )
    ),
    method = list(
      sheet = "Methods", folder = "methods", framework = "AT",
      key = "title", depends_on = "instrument", write_method = "jsonapi",
      singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text"),
        field("method_id", "MethodID", kind = "text",
              help = "Short method identifier"),
        field("accredited", "Accredited", kind = "boolean"),
        field("instructions", "Instructions", kind = "text",
              help = "Rich text as HTML, as shown in the web UI"),
        field("calculations", "Calculations", kind = "refs", to = "calculation",
              match = "title", via_form = TRUE,
              help = "Calculation titles, separated by ';'")
        # The Instruments picklist and MethodDocument (a file) do not save
        # through the API: set them in the web UI.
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
        field("comments", "comments", kind = "text"),
        field("sort_key", "sort_key", kind = "number")
      )
    ),
    # No `calculation` spec: a calculation cannot be created through the API
    # (see the note above `analysisspec`), so it is read-only here. It stays
    # resolvable as a reference target (a method's `calculations`) by title.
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
                    field("description", "description", kind = "text"),
                    field("site_title", "site_title", kind = "text"),
                    field("site_code", "site_code", kind = "text"),
                    field("site_description", "site_description", kind = "text"),
                    field("location_title", "location_title", kind = "text"),
                    field("location_code", "location_code", kind = "text"),
                    field("location_description", "location_description", kind = "text"),
                    field("location_type", "location_type", kind = "text"),
                    field("shelf_title", "shelf_title", kind = "text"),
                    field("shelf_code", "shelf_code", kind = "text"),
                    field("shelf_description", "shelf_description", kind = "text"))
    ),
    labproduct = list(
      sheet = "LabProducts", folder = "setup/labproducts", framework = "DX",
      key = "title", depends_on = character(), write_method = "restapi",
      singleton = FALSE,
      fields = list(field("title", "title", kind = "text", required = TRUE),
                    field("description", "description", kind = "text"),
                    field("labproduct_price", "labproduct_price", kind = "text"),
                    field("labproduct_volume", "labproduct_volume", kind = "text"),
                    field("labproduct_unit", "labproduct_unit", kind = "text"),
                    field("labproduct_vat", "labproduct_vat", kind = "text",
                          help = "VAT % as text"))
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
                    field("description", "description", kind = "text"),
                    field("gender", "gender", kind = "choice",
                          choices = c("m", "f", "t", "d"),
                          help = "m man, f woman, t transgender, d diverse (blank = not specified)"),
                    field("severity_levels", "severity_levels", kind = "boolean",
                          help = "Permit severity levels (none/mild/moderate/severe)"))
    ),
    analysisservice = list(
      sheet = "AnalysisServices", folder = "bika_setup/bika_analysisservices",
      framework = "AT", key = "keyword",
      depends_on = c("analysiscategory", "method", "instrument"),
      write_method = "form", singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("keyword", "Keyword", kind = "text", required = TRUE,
              updatable = FALSE, help = "Unique service keyword (natural key)"),
        field("category", "Category", kind = "ref", to = "analysiscategory",
              match = "title", required = TRUE),
        field("department", "Department", kind = "ref", to = "department",
              match = "title"),
        field("point_of_capture", "PointOfCapture", kind = "choice",
              help = "lab or ast"),
        field("result_type", "ResultType", kind = "choice",
              choices = c("numeric", "string", "text", "select", "multiselect",
                          "multiselect_duplicates", "multichoice", "date",
                          "datetime"),
              help = "numeric, string, text, select, multiselect, ..."),
        field("unit", "Unit", kind = "text"),
        field("short_title", "ShortTitle", kind = "text"),
        field("default_result", "DefaultResult", kind = "text", via_json = TRUE,
              help = "Set after create (the create-time validator rejects it)"),
        field("precision", "Precision", kind = "integer"),
        field("sort_key", "SortKey", kind = "number"),
        field("price", "Price", kind = "number", help = "e.g. 8.50"),
        field("bulk_price", "BulkPrice", kind = "number"),
        field("vat", "VAT", kind = "number", help = "VAT % e.g. 20.00"),
        field("commercial_id", "CommercialID", kind = "text"),
        field("protocol_id", "ProtocolID", kind = "text"),
        # The create adapter errors after making the object when these are in
        # the create body; set them by JSON update, like the boolean flags.
        field("lower_detection_limit", "LowerDetectionLimit", kind = "text",
              via_json = TRUE),
        field("upper_detection_limit", "UpperDetectionLimit", kind = "text",
              via_json = TRUE),
        field("exponential_format_precision", "ExponentialFormatPrecision",
              kind = "integer"),
        field("number_of_required_verifications", "NumberOfRequiredVerifications",
              kind = "integer"),
        field("accredited", "Accredited", kind = "boolean", via_json = TRUE),
        field("attachment_required", "AttachmentRequired", kind = "boolean", via_json = TRUE),
        field("hidden", "Hidden", kind = "boolean", via_json = TRUE),
        field("scientific_name", "ScientificName", kind = "boolean", via_json = TRUE),
        field("manual_entry_of_results", "ManualEntryOfResults", kind = "boolean", via_json = TRUE),
        field("instrument_entry_of_results", "InstrumentEntryOfResults",
              kind = "boolean", via_json = TRUE),
        field("allow_manual_detection_limit", "AllowManualDetectionLimit",
              kind = "boolean", via_json = TRUE),
        field("allow_manual_uncertainty", "AllowManualUncertainty", kind = "boolean", via_json = TRUE),
        field("precision_from_uncertainty", "PrecisionFromUncertainty",
              kind = "boolean", via_json = TRUE),
        field("remarks", "Remarks", kind = "text"),
        field("description", "description", kind = "text",
              help = "Description shown in listings and search results"),
        # The fields below were verified against the SENAITE 2.6.0 edit form
        # (see the developer article). Some plain AT fields are silently
        # dropped by a JSON update, so they are re-sent by form (`via_form`):
        # DuplicateVariation, the limits of quantification and the
        # result-options sorting. Durations are composite day/hour/minute
        # records sent as form `:record` subfields, like addresses.
        field("duplicate_variation", "DuplicateVariation", kind = "number",
              via_form = TRUE,
              help = "Duplicate variation alert threshold (%)"),
        field("self_verification", "SelfVerification", kind = "integer",
              help = "-1 = system default, 0 = no, 1 = yes"),
        field("lower_limit_of_quantification", "LowerLimitOfQuantification",
              kind = "number", via_form = TRUE, help = "LLOQ"),
        field("upper_limit_of_quantification", "UpperLimitOfQuantification",
              kind = "number", via_form = TRUE, help = "ULOQ"),
        field("detection_limit_selector", "DetectionLimitSelector",
              kind = "boolean", via_json = TRUE,
              help = "Display a detection-limit selector at result entry"),
        field("result_options_sorting", "ResultOptionsSorting", kind = "choice",
              via_form = TRUE,
              choices = c("ResultValue-asc", "ResultValue-desc",
                          "ResultText-asc", "ResultText-desc"),
              help = "Order of predefined results at result entry"),
        field("method", "Method", kind = "ref", to = "method", match = "title",
              requires_in = "methods",
              help = "Default method title; include it in the available methods"),
        field("methods", "Methods", kind = "refs", to = "method", match = "title",
              via_form = TRUE,
              help = "Available method titles, separated by ';'"),
        field("instrument", "Instrument", kind = "ref", to = "instrument",
              match = "title", help = "Default instrument title"),
        field("instruments", "Instruments", kind = "refs", to = "instrument",
              match = "title", via_form = TRUE,
              help = "Available instrument titles, separated by ';'"),
        field("max_time_allowed", "MaxTimeAllowed", kind = "duration",
              help = "Maximum turn-around time: list(days, hours, minutes) or a bare day count; workbook columns max_time_allowed_days/_hours/_minutes",
              child_fields = list(
                field("days", "days", kind = "integer"),
                field("hours", "hours", kind = "integer"),
                field("minutes", "minutes", kind = "integer"))),
        field("max_holding_time", "MaxHoldingTime", kind = "duration",
              help = "Maximum holding (stability) time: list(days, hours, minutes) or a bare day count; workbook columns max_holding_time_days/_hours/_minutes",
              child_fields = list(
                field("days", "days", kind = "integer"),
                field("hours", "hours", kind = "integer"),
                field("minutes", "minutes", kind = "integer"))),
        field("unit_choices", "UnitChoices", kind = "child",
              child_sheet = "UnitChoices", child_key = "service",
              child_fields = list(
                field("value", "value", kind = "text", required = TRUE))),
        field("uncertainties", "Uncertainties", kind = "child",
              child_sheet = "Uncertainties", child_key = "service",
              child_fields = list(
                field("intercept_min", "intercept_min", kind = "text", required = TRUE),
                field("intercept_max", "intercept_max", kind = "text", required = TRUE),
                field("errorvalue", "errorvalue", kind = "text", required = TRUE,
                      help = "Uncertainty value, optionally with '%'"))),
        field("interim_fields", "InterimFields", kind = "child",
              child_sheet = "InterimFields", child_key = "service",
              child_fields = list(
                field("keyword", "keyword", kind = "text", required = TRUE),
                field("title", "title", kind = "text", required = TRUE),
                field("value", "value", kind = "text"),
                field("choices", "choices", kind = "list",
                      help = "Choice labels, separated by ';'"),
                field("result_type", "result_type", kind = "text"),
                field("hidden", "hidden", kind = "boolean"),
                field("allow_empty", "allow_empty", kind = "boolean"),
                field("unit", "unit", kind = "text"),
                field("report", "report", kind = "boolean"),
                field("wide", "wide", kind = "boolean"))),
        field("conditions", "Conditions", kind = "child",
              child_sheet = "Conditions", child_key = "service",
              child_fields = list(
                field("title", "title", kind = "text", required = TRUE),
                field("description", "description", kind = "text"),
                field("required", "required", kind = "boolean"),
                field("type", "type", kind = "text",
                      help = "boolean, string, ... as in the web UI"),
                field("choices", "choices", kind = "list",
                      help = "Choice labels, separated by ';'"),
                field("default", "default", kind = "text"))),
        field("result_options", "ResultOptions", kind = "child",
              child_sheet = "ResultOptions", child_key = "service",
              child_fields = list(
                field("result_value", "ResultValue", kind = "text", required = TRUE),
                field("result_text", "ResultText", kind = "text", required = TRUE)))
      )
    ),
    # Calculation is NOT writable through the API: Formula is required, but
    # jsonapi's dm.set(k, v, **record) passes Formula to setFormula() twice
    # ("got multiple values for keyword argument 'Formula'"), and restapi has no
    # converter for the AT type. Create calculations in the web UI. See the
    # developer article.
    analysisspec = list(
      sheet = "AnalysisSpecs", folder = "bika_setup/bika_analysisspecs",
      framework = "AT", key = "title", depends_on = "sampletype",
      write_method = "jsonapi", singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE,
              help = "Spec title (natural key); may differ from the sample type"),
        field("description", "description", kind = "text"),
        field("sampletype", "SampleType", kind = "ref", to = "sampletype",
              match = "title", required = TRUE,
              help = "Sample type title the spec applies to"),
        field("spec_ranges", "ResultsRange", kind = "child",
              child_sheet = "SpecRanges", child_key = "title",
              child_fields = list(
                field("keyword", "keyword", kind = "text", required = TRUE),
                field("min", "min", kind = "text"),
                field("max", "max", kind = "text")))
      )
    ),
    analysisprofile = list(
      sheet = "AnalysisProfiles", folder = "setup/analysisprofiles",
      framework = "DX", key = "profile_key",
      depends_on = c("analysisservice", "sampletype"),
      write_method = "restapi", singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("profile_key", "profile_key", kind = "text", required = TRUE,
              updatable = FALSE, help = "Unique profile key (natural key)"),
        field("description", "description", kind = "text"),
        field("commercial_id", "commercial_id", kind = "text",
              help = "Commercial ID used for accounting"),
        field("use_analysis_profile_price", "use_analysis_profile_price",
              kind = "boolean",
              help = "Use the profile price instead of the analyses' prices"),
        field("analysis_profile_price", "analysis_profile_price", kind = "decimal",
              read_via_restapi = TRUE,
              help = "Profile price excluding VAT (a Decimal: sent as text, SENAITE rejects JSON numbers)"),
        field("analysis_profile_vat", "analysis_profile_vat", kind = "decimal",
              read_via_restapi = TRUE,
              help = "VAT % added to the profile price (a Decimal: sent as text)"),
        field("sample_types", "sample_types", kind = "refs", to = "sampletype",
              match = "title", read_via_restapi = TRUE,
              help = "Sample type titles the profile supports, separated by ';' (blank = all; read back via restapi - the JSON API omits this field)"),
        field("services", "services", kind = "refgrid", to = "analysisservice",
              match = "keyword", help = "Service keywords, separated by ';'")
      )
    ),
    sampletemplate = list(
      sheet = "SampleTemplates", folder = "setup/sampletemplates",
      framework = "DX", key = "title",
      depends_on = c("analysisservice", "samplepoint", "sampletype"),
      write_method = "restapi", singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text"),
        field("samplepoint", "samplepoint", kind = "ref", to = "samplepoint",
              match = "title", help = "Sample point the template is for"),
        field("sampletype", "sampletype", kind = "ref", to = "sampletype",
              match = "title", help = "Sample type the template is for"),
        field("composite", "composite", kind = "boolean"),
        field("sampling_required", "sampling_required", kind = "boolean",
              help = "Sample collected by the laboratory (sampling workflow)"),
        field("auto_partition", "auto_partition", kind = "boolean"),
        field("services", "services", kind = "child",
              child_sheet = "TemplateServices", child_key = "template",
              child_fields = list(
                field("service", "uid", kind = "ref", to = "analysisservice",
                      match = "keyword", required = TRUE),
                field("part_id", "part_id", kind = "text"),
                field("hidden", "hidden", kind = "boolean"))),
        field("partitions", "partitions", kind = "child",
              child_sheet = "TemplatePartitions", child_key = "template",
              child_fields = list(
                field("part_id", "part_id", kind = "text", required = TRUE),
                field("sampletype", "sampletype", kind = "ref",
                      to = "sampletype", match = "title"),
                field("container", "container", kind = "ref",
                      to = "samplecontainer", match = "title"),
                field("preservation", "preservation", kind = "ref",
                      to = "samplepreservation", match = "title")))
      )
    ),
    instrument = list(
      sheet = "Instruments", folder = "bika_setup/bika_instruments",
      framework = "AT", key = "title", depends_on = c("supplier", "instrumenttype", "manufacturer"),
      write_method = "jsonapi", singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("supplier", "Supplier", kind = "ref", to = "supplier",
              match = "title", required = TRUE),
        field("instrumenttype", "InstrumentType", kind = "ref",
              to = "instrumenttype", match = "title", required = TRUE),
        field("manufacturer", "Manufacturer", kind = "ref",
              to = "manufacturer", match = "title", required = TRUE),
        field("instrumentlocation", "InstrumentLocation", kind = "ref",
              to = "instrumentlocation", match = "title"),
        field("method", "Method", kind = "ref", to = "method", match = "title"),
        field("asset_number", "AssetNumber", kind = "text"),
        field("description", "description", kind = "text"),
        field("model", "Model", kind = "text"),
        field("serial_no", "SerialNo", kind = "text"),
        field("installation_date", "InstallationDate", kind = "text",
              help = "ISO 8601 with offset, e.g. 2026-01-31T09:00:00+00:00"),
        field("dispose_until_next_calibration", "DisposeUntilNextCalibrationTest",
              kind = "boolean"),
        field("inlab_calibration_procedure", "InlabCalibrationProcedure", kind = "text"),
        field("preventive_maintenance_procedure", "PreventiveMaintenanceProcedure",
              kind = "text")
        # The Methods picklist, data interfaces, result-files grid, photo and
        # installation certificate do not save through the API: web UI.
      )
    ),
    interpretationtemplate = list(
      sheet = "InterpretationTemplates", folder = "setup/interpretationtemplates",
      framework = "DX", key = "title", depends_on = character(),
      write_method = "restapi", singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text"),
        field("text", "text", kind = "text")
        # sample_types does not save through the API (verified 2.6.0), and
        # analysis_templates only accepts ARTemplate objects: a legacy type
        # with no container on 2.6.0 (its endpoint is empty and every candidate
        # folder 404s), so sen8r does not model it. Set both in the web UI.
      )
    ),
    worksheettemplate = list(
      sheet = "WorksheetTemplates", folder = "setup/worksheettemplates",
      framework = "DX", key = "title",
      depends_on = c("method", "instrument"),
      write_method = "jsonapi", singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text"),
        field("restrict_to_method", "restrict_to_method", kind = "ref",
              to = "method", match = "title", via_restapi = TRUE,
              help = "Method title to restrict services/instruments to; set via restapi (a DX reference)"),
        field("instrument", "instrument", kind = "ref", to = "instrument",
              match = "title", via_restapi = TRUE,
              help = "Preferred instrument title; set via restapi (a DX reference)"),
        field("num_of_positions", "num_of_positions", kind = "integer")
        # template_layout is a DX grid needing every column (position, type,
        # blank/control references, duplicates), and services is the grid
        # derived from it in the web UI: set both there.
      )
    ),
    referencedefinition = list(
      sheet = "ReferenceDefinitions", folder = "bika_setup/bika_referencedefinitions",
      framework = "AT", key = "title", depends_on = "analysisservice",
      write_method = "jsonapi", singleton = FALSE,
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text"),
        field("blank", "Blank", kind = "boolean",
              help = "Reference values are zero or 'blank'"),
        field("hazardous", "Hazardous", kind = "boolean"),
        field("reference_results", "ReferenceResults", kind = "child",
              child_sheet = "ReferenceResults", child_key = "reference_definition",
              help = "Expected result range per analysis service",
              child_fields = list(
                field("service", "uid", kind = "ref", to = "analysisservice",
                      match = "keyword", required = TRUE),
                field("result", "result", kind = "text",
                      help = "Expected result"),
                field("min", "min", kind = "text"),
                field("max", "max", kind = "text"),
                field("error", "error", kind = "text",
                      help = "Permitted error %")))
      )
    ),
    antibioticclass = list(
      sheet = "AntibioticClasses", folder = "bika_setup/antibiotic_classes",
      framework = "DX", key = "title", depends_on = character(),
      write_method = "restapi", singleton = FALSE, addon = "senaite.abx",
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text")
      )
    ),
    antibiotic = list(
      sheet = "Antibiotics", folder = "bika_setup/antibiotics", framework = "DX",
      key = "title", depends_on = "antibioticclass", write_method = "restapi",
      singleton = FALSE, addon = "senaite.abx",
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("abbreviation", "abbreviation", kind = "text", required = TRUE,
              help = "WHONET code recommended, e.g. AMP, GEN, CIP"),
        field("antibiotic_class", "antibiotic_class", kind = "ref",
              to = "antibioticclass", match = "title"),
        field("extrapolated_antibiotics", "extrapolated_antibiotics", kind = "refs",
              to = "antibiotic", match = "abbreviation",
              help = "Antibiotic abbreviations, separated by ';'"),
        field("description", "description", kind = "text")
      )
    ),
    microorganismcategory = list(
      sheet = "MicroorganismCategories", folder = "bika_setup/microorganism_categories",
      framework = "DX", key = "title", depends_on = character(),
      write_method = "restapi", singleton = FALSE, addon = "senaite.microorganism",
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text")
      )
    ),
    microorganism = list(
      sheet = "Microorganisms", folder = "bika_setup/microorganisms", framework = "DX",
      key = "title", depends_on = "microorganismcategory", write_method = "restapi",
      singleton = FALSE, addon = "senaite.microorganism",
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("category", "category", kind = "ref", to = "microorganismcategory",
              match = "title"),
        field("gram_stain", "gram_stain", kind = "choice", help = "gram+ or gram-"),
        field("shape", "shape", kind = "choice", help = "coccus, rod, ..."),
        field("glass", "glass", kind = "boolean"),
        field("multi_resistant", "multi_resistant", kind = "boolean"),
        field("mro_phenotype", "mro_phenotype", kind = "text"),
        field("description", "description", kind = "text")
      )
    ),
    breakpointstable = list(
      sheet = "BreakpointsTables", folder = "bika_setup/astbreakpoints", framework = "DX",
      key = "title", depends_on = c("antibiotic", "microorganismcategory"),
      write_method = "restapi", singleton = FALSE, addon = "senaite.ast",
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text"),
        field("breakpoints", "breakpoints", kind = "child",
              child_sheet = "Breakpoints", child_key = "table",
              child_fields = list(
                field("antibiotic", "antibiotic", kind = "ref", to = "antibiotic",
                      match = "abbreviation", required = TRUE),
                field("microorganism", "microorganism", kind = "ref",
                      to = "microorganismcategory", match = "title", required = TRUE),
                field("mic_s", "mic_s", kind = "number"),
                field("mic_r", "mic_r", kind = "number"),
                field("disk_content", "disk_content", kind = "integer"),
                field("diameter_s", "diameter_s", kind = "integer"),
                field("diameter_r", "diameter_r", kind = "integer")))
      )
    ),
    astpanel = list(
      sheet = "ASTPanels", folder = "bika_setup/astpanels", framework = "DX",
      key = "title", depends_on = c("antibiotic", "microorganism", "breakpointstable"),
      write_method = "restapi", singleton = FALSE, addon = "senaite.ast",
      fields = list(
        field("title", "title", kind = "text", required = TRUE),
        field("description", "description", kind = "text"),
        field("method", "method", kind = "choice", required = TRUE,
              help = "diffusion_disk or mic"),
        field("antibiotics", "antibiotics", kind = "refs", to = "antibiotic",
              match = "abbreviation", via_form = TRUE,
              help = "Antibiotic abbreviations, separated by ';'"),
        field("microorganisms", "microorganisms", kind = "refs", to = "microorganism",
              match = "title", via_form = TRUE,
              help = "Microorganism titles, separated by ';'"),
        field("breakpoints_table", "breakpoints_table", kind = "ref",
              to = "breakpointstable", match = "title"),
        field("disk_content", "disk_content", kind = "boolean", via_json = TRUE),
        field("zone_size", "zone_size", kind = "boolean", via_json = TRUE),
        field("mic_value", "mic_value", kind = "boolean", via_json = TRUE),
        field("selective_reporting", "selective_reporting", kind = "boolean",
              via_json = TRUE)
      )
    )
  )
}

# Full entity spec: registry row + write metadata. NULL if no write support yet.
senaite_entity <- function(type) {
  entry <- senaite_registry_entry(type)
  if (is.null(entry)) return(NULL)
  spec <- senaite_write_specs()[[entry$type]]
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
# Registry reference ---------------------------------------------------------
# These expose the registry as data.tables so documentation (help pages and
# vignettes) can generate field tables from the code instead of drifting.

#' List the SENAITE types sen8r knows about
#'
#' Returns one row per registry entity: its endpoint name, portal type, plural
#' getter name, catalog, add-on, and whether sen8r can write it. Writable types
#' also show their workbook sheet, natural key and framework.
#'
#' @details
#' The order is the workbook creation order, with writable types first; the
#' import uses the same order. A read-only type has no workbook sheet, but its
#' getter is still generated. Use [senaite_fields()] for the columns of one
#' writable type.
#'
#' @param writable_only If `TRUE`, return only types sen8r can create/update.
#' @returns A data.table ordered by the metadata creation order (writable types
#'   first), then the read-only types.
#' @export
#' @examples
#' senaite_types()
#' senaite_types(writable_only = TRUE)
senaite_types <- function(writable_only = FALSE) {
  reg <- senaite_registry()
  specs <- senaite_write_specs()
  order <- senaite_creation_order()
  rows <- lapply(seq_len(nrow(reg)), function(i) {
    type <- reg$type[i]
    spec <- specs[[type]]
    data.frame(
      type = type, portal_type = reg$portal_type[i], plural = reg$plural[i],
      catalog = reg$catalog[i], addon = reg$addon[i],
      writable = !is.null(spec),
      sheet = if (!is.null(spec)) spec$sheet %||% NA_character_ else NA_character_,
      key = if (!is.null(spec)) spec$key %||% NA_character_ else NA_character_,
      framework = if (!is.null(spec)) spec$framework %||% NA_character_ else NA_character_,
      write_method = if (!is.null(spec)) spec$write_method %||% NA_character_ else NA_character_,
      stringsAsFactors = FALSE)
  })
  dt <- data.table::as.data.table(do.call(rbind, rows))
  if (isTRUE(writable_only)) dt <- dt[dt$writable == TRUE, ]
  # Creation order first, then the rest alphabetically.
  dt[, .order := match(type, order)]
  dt[is.na(.order), .order := length(order) + seq_len(.N)]
  data.table::setorder(dt, .order, type)
  dt[, .order := NULL]
  dt[]
}

#' Describe the writable fields of a SENAITE type
#'
#' Returns one row per workbook field of a writable type, in sheet order: the
#' column name, the API write/read keys, the field kind, whether it is required
#' or updatable, its reference target and match field, allowed choices, and help
#' text. Child-table fields are included with their child sheet. This is the
#' source of the field tables in the help pages and vignettes.
#'
#' @details
#' Rows are in workbook-sheet order. `kind` is the write method family (`text`,
#' `number`, `boolean`, `date`, `choice`, `ref`, `refs`, `address`, `child`,
#' ...); `to`/`match` describe a reference target; `choices` is the allowed
#' vocabulary; and `child_sheet` names the separate sheet for a child table.
#' Use these columns to build a workbook or to check a column name before an
#' import.
#'
#' @param type A registry type (endpoint, portal type or plural name).
#' @returns A data.table, or a zero-row table if the type is not writable.
#' @export
#' @examples
#' senaite_fields("department")
#' senaite_fields("analysisservice")
senaite_fields <- function(type) {
  entity <- senaite_entity(type)
  cols <- c("column", "write", "read", "kind", "required", "updatable",
            "to", "match", "choices", "child_sheet", "help")
  if (is.null(entity)) {
    return(data.table::as.data.table(setNames(
      replicate(length(cols), character(), simplify = FALSE), cols)))
  }
  flat <- function(f, child_sheet = NA_character_) {
    data.frame(
      column = f$column, write = f$write, read = f$read, kind = f$kind,
      required = isTRUE(f$required), updatable = isTRUE(f$updatable),
      to = f$to %||% NA_character_, match = f$match %||% NA_character_,
      choices = if (length(f$choices)) paste(f$choices, collapse = "|") else NA_character_,
      child_sheet = child_sheet %||% f$child_sheet %||% NA_character_,
      help = f$help %||% "", stringsAsFactors = FALSE)
  }
  rows <- list()
  for (f in entity$fields) {
    rows[[length(rows) + 1L]] <- flat(f)
    if (identical(f$kind, "child") && length(f$child_fields)) {
      for (cf in f$child_fields) rows[[length(rows) + 1L]] <- flat(cf, f$child_sheet)
    }
  }
  data.table::as.data.table(do.call(rbind, rows))
}
