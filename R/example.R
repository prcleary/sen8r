# The example laboratory: a plausible, GLASS/CLSI-ready metadata set as a
# workbook. This is package content (not dev-only) so users can generate a
# realistic starting workbook. Rows are built with every template column
# present (empty cells are blank), so the result is a drop-in for
# senaite_read_workbook() output.

# One sheet: a list of named rows, expanded to the sheet's full column set.
example_sheet <- function(columns, rows = list()) {
  df <- data.frame(matrix("", nrow = length(rows), ncol = length(columns)),
                   stringsAsFactors = FALSE, check.names = FALSE)
  names(df) <- columns
  for (i in seq_along(rows)) {
    for (k in names(rows[[i]])) {
      if (!(k %in% columns)) stop("Unknown column '", k, "' in example sheet.", call. = FALSE)
      df[i, k] <- as.character(rows[[i]][[k]])
    }
  }
  df$.row <- seq_len(nrow(df)) + 1L
  df
}

# Fill a sheet from the current template's columns for `sheet`.
example_fill <- function(sheet, rows = list(), wb = NULL) {
  spec <- Filter(function(s) identical(s$sheet, sheet), workbook_sheets())[[1]]
  example_sheet(sheet_columns(spec), rows)
}

# Fill a child-table sheet (ResultOptions, Breakpoints, ...).
example_child <- function(sheet, rows = list()) {
  cs <- Filter(function(c) identical(c$sheet, sheet), child_sheet_specs())[[1]]
  example_sheet(cs$columns, rows)
}

#' An example laboratory workbook
#'
#' A plausible, GLASS/CLSI-ready metadata set as a workbook: a named list of
#' data frames, one per sheet, with realistic values. It exercises the registry
#' and the workbook engine and is the basis of the shipped example file. Use
#' [senaite_write_example_workbook()] to save it, then edit the copy.
#'
#' @details
#' The example covers a small clinical microbiology laboratory: departments and
#' contacts, blood and urine sample types with their services, a colony-count
#' and Gram-stain service, WHONET-coded antibiotics, CLSI breakpoints, an AST
#' panel, analysis profiles, templates and the settings an import needs. It is
#' deliberately realistic rather than minimal; a real laboratory edits a copy
#' of the workbook and keeps the rows it needs.
#'
#' @returns A named list of data frames (the workbook).
#' @seealso [senaite_write_example_workbook()], [senaite_check_workbook()]
#' @export
#' @examples
#' wb <- senaite_example_workbook()
#' names(wb)
senaite_example_workbook <- function() {
  list(
    Settings = example_fill("Settings", list(
      list(setting = "self_verification", value = "true"),
      list(setting = "auto_log_off", value = "99"),
      list(setting = "show_lab_name_in_login", value = "true"),
      list(setting = "patient_gender_visible", value = "true"),
      list(setting = "patient_require_mrn", value = "true"),
      list(setting = "patient_future_birthdate", value = "false")
    )),
    Laboratory = example_fill("Laboratory", list(
      list(name = "Example Laboratory", email_address = "lab@example.org",
           phone = "+44 20 7946 0000", lab_url = "https://lims.example.org",
           physical_address = "1 Example Road", physical_city = "London",
           physical_zip = "SW1A 1AA",
           billing_address = "Accounts Office, 1 Example Road",
           billing_city = "London", billing_zip = "SW1A 1AA",
           tax_number = "GB 123 4567 89", fax = "+44 20 7946 0001",
           account_type = "Business current", account_name = "Example Laboratory Ltd",
           account_number = "12345678", bank_name = "Example Bank",
           bank_branch = "London Main", confidence = "95",
           laboratory_accredited = "TRUE", accreditation_body = "UKAS",
           accreditation_body_url = "https://www.ukas.com",
           accreditation = "ISO 15189", accreditation_reference = "1234",
           accreditation_page_header =
             "Example Laboratory is accredited to ISO 15189 by UKAS.")
    )),
    LabContacts = example_fill("LabContacts", list(
      list(firstname = "Alice", surname = "Microbe",
           email_address = "alice.microbe@example.org",
           job_title = "Microbiology manager",
           physical_address = "1 Example Road", physical_city = "London",
           physical_zip = "SW1A 1AA", physical_country = "United Kingdom"),
      list(firstname = "Bob", surname = "Chemist",
           email_address = "bob.chemist@example.org",
           job_title = "Chemistry manager"),
      list(firstname = "Carol", surname = "Analyst",
           email_address = "carol.analyst@example.org",
           job_title = "Laboratory analyst")
    )),
    LabUsers = example_fill("LabUsers"),
    Departments = example_fill("Departments", list(
      list(title = "Microbiology", department_id = "MICRO",
           manager = "alice.microbe@example.org",
           description = "Microbiology department"),
      list(title = "Chemistry", department_id = "CHEM",
           manager = "bob.chemist@example.org",
           description = "Chemistry department")
    )),
    LabContactDepartments = example_fill("LabContactDepartments", list(
      list(email_address = "alice.microbe@example.org", departments = "Microbiology",
           default_department = "Microbiology"),
      list(email_address = "bob.chemist@example.org", departments = "Chemistry",
           default_department = "Chemistry"),
      list(email_address = "carol.analyst@example.org", departments = "Microbiology;Chemistry")
    )),
    Clients = example_fill("Clients", list(
      list(title = "Example Hospital", client_id = "EXH",
           email_address = "hospital@example.org", phone = "+44 20 7946 1000",
           physical_address = "2 Hospital Way", physical_city = "London",
           physical_zip = "SW1A 2BB", physical_country = "United Kingdom"),
      list(title = "Example Clinic", client_id = "EXC",
           email_address = "clinic@example.org", phone = "+44 20 7946 2000")
    )),
    ClientContacts = example_fill("ClientContacts", list(
      list(client = "EXH", firstname = "Jane", surname = "Doe",
           email_address = "jane.doe@example.org", job_title = "Laboratory liaison",
           business_phone = "+44 20 7946 1001"),
      list(client = "EXC", firstname = "John", surname = "Smith",
           email_address = "john.smith@example.org", job_title = "Clinic manager")
    )),
    ContainerTypes = example_fill("ContainerTypes", list(
      list(title = "Vacutainer", description = "Closed blood tube"),
      list(title = "Urine cup", description = "Sterile urine cup"),
      list(title = "Blood culture bottle", description = "Aerobic/anaerobic bottle")
    )),
    Preservations = example_fill("Preservations", list(
      list(title = "EDTA", category = "field", description = "Haematology anticoagulant"),
      list(title = "Boric acid", category = "lab", description = "Urine preservation"),
      list(title = "None", category = "field", description = "No preservative")
    )),
    Containers = example_fill("Containers", list(
      list(title = "EDTA 4 mL", description = "4 mL EDTA blood tube",
           containertype = "Vacutainer", preservation = "EDTA",
           capacity = "4 ml", pre_preserved = "TRUE", security_seal_intact = "TRUE"),
      list(title = "Urine 50 mL", description = "50 mL sterile urine pot",
           containertype = "Urine cup", preservation = "None",
           capacity = "50 ml", pre_preserved = "FALSE", security_seal_intact = "TRUE")
    )),
    SampleMatrices = example_fill("SampleMatrices", list(
      list(title = "Whole blood", description = "EDTA whole blood"),
      list(title = "Urine", description = "Midstream urine"),
      list(title = "Sputum", description = "Expectorated sputum"),
      list(title = "Stool", description = "Faecal sample"),
      list(title = "Swab", description = "Wound / surface swab")
    )),
    SampleTypes = example_fill("SampleTypes", list(
      list(title = "Stool", prefix = "STL", min_volume = "5 ml", hazardous = "FALSE",
           sample_matrix = "Stool", container_type = "Urine cup"),
      list(title = "Wound swab", prefix = "WND", min_volume = "1 ml", hazardous = "FALSE",
           sample_matrix = "Swab")
    )),
    SamplePoints = example_fill("SamplePoints", list(
      list(title = "Emergency department", composite = "FALSE"),
      list(title = "Ward A", composite = "TRUE")
    )),
    Manufacturers = example_fill("Manufacturers", list(
      list(title = "Oxoid", description = "Culture media"),
      list(title = "bioMerieux", description = "AST instruments")
    )),
    Suppliers = example_fill("Suppliers", list(
      list(title = "Example Supplies Ltd")
    )),
    Methods = example_fill("Methods", list(
      list(title = "Disk diffusion (CLSI)", description = "Kirby-Bauer, CLSI M02"),
      list(title = "MIC broth dilution", description = "CLSI M07"),
      list(title = "Blood culture incubation", description = "Automated bottle incubation"),
      list(title = "Manual microscopy", description = "Gram stain by light microscopy"),
      list(title = "Plate culture", description = "Semi-quantitative plate culture")
    )),
    InstrumentTypes = example_fill("InstrumentTypes", list(
      list(title = "Automated AST reader", description = "Reads disk zones")
    )),
    InstrumentLocations = example_fill("InstrumentLocations", list(
      list(title = "Microbiology bench", description = "Main lab bench")
    )),
    AnalysisCategories = example_fill("AnalysisCategories", list(
      list(title = "Microbiology", department = "Microbiology",
           description = "Microbiology tests", sort_key = "10"),
      list(title = "Chemistry", department = "Chemistry",
           description = "Chemistry tests", sort_key = "20"),
      list(title = "Antibiotic Sensitivity Testing (AST)", department = "Microbiology",
           description = "AST tests", sort_key = "30")
    )),
    AnalysisServices = example_fill("AnalysisServices", list(
      list(title = "Blood culture", keyword = "blood_culture",
           category = "Microbiology", department = "Microbiology",
           point_of_capture = "lab", result_type = "select",
           short_title = "Blood Cx", default_result = "negative",
           sort_key = "10", price = "12.00", bulk_price = "10.00",
           vat = "20", commercial_id = "MICRO-BC", protocol_id = "BC-01",
           number_of_required_verifications = "1",
           accredited = "TRUE", attachment_required = "FALSE",
           hidden = "FALSE", scientific_name = "FALSE",
           manual_entry_of_results = "FALSE",
           instrument_entry_of_results = "TRUE",
           allow_manual_detection_limit = "FALSE",
           allow_manual_uncertainty = "FALSE",
           precision_from_uncertainty = "FALSE",
           remarks = "Incubate for 5 days.",
           description = "Aerobic and anaerobic blood culture bottles, incubated and examined for growth.",
           self_verification = "1",
           detection_limit_selector = "FALSE",
           result_options_sorting = "ResultValue-asc",
           method = "Blood culture incubation",
           methods = "Blood culture incubation;Disk diffusion (CLSI)",
           max_time_allowed_days = "5", max_time_allowed_hours = "0"),
      list(title = "Gram stain", keyword = "gram_stain",
           category = "Microbiology", department = "Microbiology",
           point_of_capture = "lab", result_type = "select",
           short_title = "Gram", default_result = "negative",
           sort_key = "20", price = "4.00", bulk_price = "3.50",
           vat = "20", commercial_id = "MICRO-GS", protocol_id = "GS-01",
           number_of_required_verifications = "1",
           accredited = "TRUE", attachment_required = "FALSE",
           hidden = "FALSE", scientific_name = "FALSE",
           manual_entry_of_results = "TRUE",
           instrument_entry_of_results = "FALSE",
           allow_manual_detection_limit = "FALSE",
           allow_manual_uncertainty = "FALSE",
           precision_from_uncertainty = "FALSE",
           remarks = "Report morphology and arrangement.",
           description = "Gram stain of the clinical specimen, reported by morphology and arrangement.",
           self_verification = "0",
           detection_limit_selector = "FALSE",
           result_options_sorting = "ResultValue-asc",
           method = "Manual microscopy",
           methods = "Manual microscopy",
           max_time_allowed_days = "1", max_time_allowed_hours = "0"),
      list(title = "Colony count", keyword = "colony_count",
           category = "Microbiology", department = "Microbiology",
           point_of_capture = "lab", result_type = "numeric",
           unit = "CFU/mL", short_title = "Colony count", precision = "0",
           sort_key = "30", price = "6.50", bulk_price = "5.50",
           vat = "20", commercial_id = "MICRO-CC", protocol_id = "CC-01",
           lower_detection_limit = "10",
           upper_detection_limit = "1000000",
           exponential_format_precision = "2",
           number_of_required_verifications = "1",
           accredited = "TRUE", attachment_required = "FALSE",
           hidden = "FALSE", scientific_name = "FALSE",
           manual_entry_of_results = "TRUE",
           instrument_entry_of_results = "FALSE",
           allow_manual_detection_limit = "TRUE",
           allow_manual_uncertainty = "FALSE",
           precision_from_uncertainty = "FALSE",
           remarks = "Report as CFU/mL after 24 h.",
           description = "Semi-quantitative colony count from cultured urine or wound specimens.",
           duplicate_variation = "10",
           self_verification = "-1",
           lower_limit_of_quantification = "10",
           upper_limit_of_quantification = "1000000",
           detection_limit_selector = "TRUE",
           method = "Plate culture",
           methods = "Plate culture;MIC broth dilution",
           instrument = "Example AST reader",
           instruments = "Example AST reader",
           max_time_allowed_days = "2", max_time_allowed_hours = "0",
           max_holding_time_days = "1", max_holding_time_hours = "0")
    )),
    AnalysisSpecs = example_fill("AnalysisSpecs", list(
      list(title = "Stool", sampletype = "Stool",
           description = "Acceptance range for stool colony counts")
    )),
    AnalysisProfiles = example_fill("AnalysisProfiles", list(
      list(title = "Example Microbiology profile", profile_key = "EXMICRO",
           description = "Microbiology profile for the example lab",
           commercial_id = "EXMICRO", use_analysis_profile_price = "TRUE",
           analysis_profile_price = "25.00", analysis_profile_vat = "20",
           sample_types = "Stool",
           services = "blood_culture;gram_stain;colony_count")
    )),
    SampleTemplates = example_fill("SampleTemplates", list(
      list(title = "Example Stool template", description = "Stool culture template",
           samplepoint = "Ward A", sampletype = "Stool",
           composite = "FALSE", sampling_required = "TRUE",
           auto_partition = "FALSE")
    )),
    Instruments = example_fill("Instruments", list(
      list(title = "Example AST reader", supplier = "Example Supplies Ltd",
           instrumenttype = "Automated AST reader", manufacturer = "bioMerieux",
           instrumentlocation = "Microbiology bench", method = "Disk diffusion (CLSI)")
    )),
    SubGroups = example_fill("SubGroups", list(
      list(title = "Example subgroup", sort_key = "10", description = "A subgroup")
    )),
    SampleConditions = example_fill("SampleConditions", list(
      list(title = "Haemolysed", description = "Haemolysed sample")
    )),
    SamplingDeviations = example_fill("SamplingDeviations", list(
      list(title = "Wrong container", description = "Sample in the wrong container")
    )),
    AttachmentTypes = example_fill("AttachmentTypes", list(
      list(title = "Request form", description = "Scanned request form")
    )),
    BatchLabels = example_fill("BatchLabels", list(
      list(title = "Example batch label")
    )),
    Labels = example_fill("Labels", list(
      list(title = "Example label", description = "A label")
    )),
    StorageLocations = example_fill("StorageLocations", list(
      list(title = "Fridge 2-8 C", description = "Cold storage")
    )),
    LabProducts = example_fill("LabProducts", list(
      list(title = "Example reagent", labproduct_price = "12.50")
    )),
    EtiologicAgents = example_fill("EtiologicAgents", list(
      list(title = "Example agent", description = "An etiologic agent")
    )),
    Diseases = example_fill("Diseases", list(
      list(code = "EXD1", title = "Example disease", description = "A disease")
    )),
    Symptoms = example_fill("Symptoms", list(
      list(code = "EXS1", title = "Example symptom", description = "A symptom",
           gender = "f", severity_levels = "TRUE")
    )),
    InterpretationTemplates = example_fill("InterpretationTemplates", list(
      list(title = "Example interpretation", description = "Interpretation",
           text = "Interpretation text.")
    )),
    WorksheetTemplates = example_fill("WorksheetTemplates", list(
      list(title = "Example worksheet", description = "A worksheet",
           restrict_to_method = "Disk diffusion (CLSI)",
           instrument = "Example AST reader",
           num_of_positions = "1")
    )),
    ReferenceDefinitions = example_fill("ReferenceDefinitions", list(
      list(title = "Example reference", description = "A reference definition",
           blank = "FALSE", hazardous = "FALSE")
    )),
    AntibioticClasses = example_fill("AntibioticClasses", list(
      list(title = "Penicillins"), list(title = "Cephalosporins"),
      list(title = "Carbapenems"), list(title = "Aminoglycosides"),
      list(title = "Fluoroquinolones"), list(title = "Glycopeptides")
    )),
    Antibiotics = example_fill("Antibiotics", list(
      list(title = "Ampicillin", abbreviation = "AMP", antibiotic_class = "Penicillins"),
      list(title = "Oxacillin", abbreviation = "OXA", antibiotic_class = "Penicillins"),
      list(title = "Ceftriaxone", abbreviation = "CRO", antibiotic_class = "Cephalosporins"),
      list(title = "Cefotaxime", abbreviation = "CTX", antibiotic_class = "Cephalosporins",
           extrapolated_antibiotics = "CRO"),
      list(title = "Meropenem", abbreviation = "MEM", antibiotic_class = "Carbapenems"),
      list(title = "Imipenem", abbreviation = "IPM", antibiotic_class = "Carbapenems"),
      list(title = "Gentamicin", abbreviation = "GEN", antibiotic_class = "Aminoglycosides"),
      list(title = "Ciprofloxacin", abbreviation = "CIP", antibiotic_class = "Fluoroquinolones"),
      list(title = "Vancomycin", abbreviation = "VAN", antibiotic_class = "Glycopeptides")
    )),
    MicroorganismCategories = example_fill("MicroorganismCategories", list(
      list(title = "Enterobacterales"), list(title = "Staphylococci"),
      list(title = "Non-fermenters"), list(title = "Streptococci"),
      list(title = "Enterococci")
    )),
    Microorganisms = example_fill("Microorganisms", list(
      list(title = "Escherichia coli", category = "Enterobacterales",
           gram_stain = "gram-", shape = "rod", glass = "TRUE",
           multi_resistant = "FALSE", mro_phenotype = ""),
      list(title = "Klebsiella pneumoniae", category = "Enterobacterales",
           gram_stain = "gram-", shape = "rod", glass = "TRUE",
           multi_resistant = "FALSE"),
      list(title = "Staphylococcus aureus", category = "Staphylococci",
           gram_stain = "gram+", shape = "coccus.staphylococci", glass = "TRUE",
           multi_resistant = "FALSE"),
      list(title = "Pseudomonas aeruginosa", category = "Non-fermenters",
           gram_stain = "gram-", shape = "rod", glass = "TRUE",
           multi_resistant = "FALSE"),
      list(title = "Streptococcus pneumoniae", category = "Streptococci",
           gram_stain = "gram+", shape = "coccus.diplococci", glass = "TRUE",
           multi_resistant = "FALSE")
    )),
    BreakpointsTables = example_fill("BreakpointsTables", list(
      list(title = "Example CLSI Enterobacterales", description = "CLSI M100"),
      list(title = "Example CLSI Staphylococci", description = "CLSI M100")
    )),
    ASTPanels = example_fill("ASTPanels", list(
      list(title = "Example Enterobacterales panel", method = "diffusion_disk",
           description = "Disk diffusion panel for Enterobacterales",
           antibiotics = "AMP;GEN;MEM;CIP",
           microorganisms = "Escherichia coli;Klebsiella pneumoniae",
           breakpoints_table = "Example CLSI Enterobacterales",
           disk_content = "TRUE", zone_size = "TRUE", mic_value = "FALSE",
           selective_reporting = "FALSE")
    )),
    ResultOptions = example_child("ResultOptions", list(
      list(service = "blood_culture", result_value = "positive", result_text = "Positive growth"),
      list(service = "blood_culture", result_value = "negative", result_text = "No growth"),
      list(service = "gram_stain", result_value = "positive", result_text = "Gram positive"),
      list(service = "gram_stain", result_value = "negative", result_text = "Gram negative")
    )),
    UnitChoices = example_child("UnitChoices", list(
      list(service = "colony_count", value = "CFU/mL"),
      list(service = "colony_count", value = "10^3 CFU/mL")
    )),
    Uncertainties = example_child("Uncertainties", list(
      list(service = "colony_count", intercept_min = "0",
           intercept_max = "1000", errorvalue = "10%")
    )),
    InterimFields = example_child("InterimFields", list(
      # Result variable recorded with the colony count (the dilution plated).
      list(service = "colony_count", keyword = "dilution",
           title = "Dilution factor", value = "1", choices = "",
           result_type = "numeric", hidden = "FALSE",
           allow_empty = "TRUE", unit = "", report = "TRUE", wide = "FALSE")
    )),
    SpecRanges = example_child("SpecRanges", list(
      list(title = "Stool", keyword = "colony_count", min = "0", max = "100")
    )),
    ReferenceResults = example_child("ReferenceResults", list(
      list(reference_definition = "Example reference", service = "colony_count",
           result = "10", min = "0", max = "100", error = "10")
    )),
    TemplateServices = example_child("TemplateServices", list(
      list(template = "Example Stool template", service = "blood_culture",
           part_id = "1", hidden = "FALSE")
    )),
    TemplatePartitions = example_child("TemplatePartitions", list(
      list(template = "Example Stool template", part_id = "1",
           sampletype = "Stool", container = "Urine 50 mL", preservation = "None")
    )),
    Breakpoints = example_child("Breakpoints", list(
      list(table = "Example CLSI Enterobacterales", antibiotic = "AMP",
           microorganism = "Enterobacterales", mic_s = "8", mic_r = "32",
           disk_content = "10", diameter_s = "17", diameter_r = "13"),
      list(table = "Example CLSI Enterobacterales", antibiotic = "GEN",
           microorganism = "Enterobacterales", mic_s = "4", mic_r = "16",
           disk_content = "10", diameter_s = "15", diameter_r = "12"),
      list(table = "Example CLSI Enterobacterales", antibiotic = "MEM",
           microorganism = "Enterobacterales", mic_s = "1", mic_r = "4",
           disk_content = "10", diameter_s = "23", diameter_r = "19"),
      list(table = "Example CLSI Enterobacterales", antibiotic = "CIP",
           microorganism = "Enterobacterales", mic_s = "0.25", mic_r = "1",
           disk_content = "5", diameter_s = "26", diameter_r = "19"),
      list(table = "Example CLSI Staphylococci", antibiotic = "OXA",
           microorganism = "Staphylococci", mic_s = "2", mic_r = "4",
           disk_content = "1", diameter_s = "13", diameter_r = "10"),
      list(table = "Example CLSI Staphylococci", antibiotic = "VAN",
           microorganism = "Staphylococci", mic_s = "2", mic_r = "16",
           disk_content = "30", diameter_s = "0", diameter_r = "0")
    ))
  )
}


#' Write the example workbook to a file
#'
#' Writes [senaite_example_workbook()] to an .xlsx file. The result passes
#' [senaite_check_workbook()] offline; edit a copy for a real laboratory.
#'
#' @details
#' The result passes [senaite_check_workbook()] offline. Edit a copy for a real
#' laboratory rather than the shipped file, and re-run
#' `senaite_write_example_workbook()` only when the generator changes.
#'
#' @param path File path to write.
#' @returns Invisibly, the path.
#' @seealso [senaite_example_workbook()]
#' @export
#' @examples
#' path <- tempfile(fileext = ".xlsx")
#' senaite_write_example_workbook(path)
senaite_write_example_workbook <- function(path = "example-setup.xlsx") {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`path` must be a non-empty file path.", call. = FALSE)
  }
  senaite_write_workbook(senaite_example_workbook(), path)
}
