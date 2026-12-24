test_that("the template has one sheet per entity plus README and _meta", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  senaite_write_template(path)
  wb <- senaite_read_workbook(path)
  expect_identical(names(wb), c("Settings", "Laboratory", "LabContacts",
                                "LabUsers", "Departments",
                                "LabContactDepartments", "Clients",
                                "ClientContacts", "ContainerTypes",
                                "Preservations", "Containers", "SampleMatrices",
                                "SampleTypes", "SamplePoints", "Manufacturers",
                                "Suppliers", "Methods", "InstrumentTypes",
                                "InstrumentLocations", "AnalysisCategories",
                                "Instruments", "AnalysisServices", "AnalysisSpecs",
                                "AnalysisProfiles", "SampleTemplates",
                                "SubGroups", "SampleConditions",
                                "SamplingDeviations", "AttachmentTypes",
                                "BatchLabels", "Labels", "StorageLocations",
                                "LabProducts", "EtiologicAgents", "Diseases",
                                "Symptoms", "InterpretationTemplates",
                                "WorksheetTemplates", "ReferenceDefinitions",
                                "AntibioticClasses", "Antibiotics",
                                "MicroorganismCategories", "Microorganisms",
                                "BreakpointsTables", "ASTPanels", "UnitChoices",
                                "Uncertainties", "InterimFields", "Conditions",
                                "ResultOptions",
                                "SpecRanges", "TemplateServices",
                                "TemplatePartitions", "ReferenceResults",
                                "Breakpoints"))
  # The settings sheet lists the curated settings, ready to fill.
  expect_true("self_verification" %in% wb$Settings$setting)
  expect_true("value" %in% names(wb$Settings))
  # Child grids live on their own sheets, not as a parent column.
  expect_false("result_options" %in% names(wb$AnalysisServices))
  expect_false("breakpoints" %in% names(wb$BreakpointsTables))
  expect_true("antibiotic" %in% names(wb$Breakpoints))
  # Duration fields expand into day/hour/minute parts, and the service
  # sheet carries method/instrument references.
  expect_true(all(c("max_time_allowed_days", "max_time_allowed_hours",
                    "max_holding_time_minutes", "method", "methods",
                    "instrument", "duplicate_variation",
                    "self_verification") %in% names(wb$AnalysisServices)))
  # Address fields expand into their parts.
  expect_true(all(c("physical_address", "physical_city", "postal_zip") %in%
                    names(wb$LabContacts)))
  expect_true("manager" %in% names(wb$Departments))
  # Phase 19 fields: laboratory accreditation/accounting, profile pricing,
  # template/worksheet references, and the lab contact's default department
  # (on the linking sheet, not the contacts sheet).
  expect_true(all(c("tax_number", "billing_city", "confidence",
                    "laboratory_accredited", "accreditation_body",
                    "accreditation_page_header") %in% names(wb$Laboratory)))
  expect_true(all(c("commercial_id", "use_analysis_profile_price",
                    "analysis_profile_price", "analysis_profile_vat",
                    "sample_types") %in% names(wb$AnalysisProfiles)))
  expect_true(all(c("samplepoint", "sampletype", "composite",
                    "sampling_required") %in% names(wb$SampleTemplates)))
  expect_true(all(c("restrict_to_method", "instrument") %in%
                    names(wb$WorksheetTemplates)))
  expect_true(all(c("gender", "severity_levels") %in% names(wb$Symptoms)))
  expect_true("default_department" %in% names(wb$LabContactDepartments))
  expect_false("default_department" %in% names(wb$LabContacts))
})

test_that("every column is read as text and keeps its Excel row number", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  wb <- openxlsx2::wb_workbook()
  wb$add_worksheet("Departments")
  wb$add_data("Departments", data.frame(
    title = "Micro", department_id = "0012", manager = "a@example.org",
    stringsAsFactors = FALSE))
  openxlsx2::wb_save(wb, path)

  df <- senaite_read_workbook(path)$Departments
  expect_type(df$department_id, "character")   # leading zeros kept
  expect_identical(df$department_id, "0012")
  expect_identical(df$.row, 2L)
})

test_that("the offline check finds missing, unknown and duplicate values", {
  wb <- list(
    LabContacts = data.frame(firstname = c("A", "A"), surname = c("B", "B"),
                             email_address = c("x@example.org", "x@example.org"),
                             .row = c(2L, 3L), stringsAsFactors = FALSE),
    Departments = data.frame(title = c("Micro", ""), department_id = c("MIC", "MIC2"),
                             manager = c("nobody@example.org", "x@example.org"),
                             .row = c(2L, 3L), stringsAsFactors = FALSE)
  )
  issues <- senaite_check_workbook(wb)
  expect_true(any(issues$issue == "Duplicate natural key"))
  expect_true(any(issues$issue == "Manager email not found in LabContacts"))
})

test_that("a valid workbook has no check issues", {
  wb <- list(LabContacts = data.frame(
    firstname = "A", surname = "B", email_address = "x@example.org",
    .row = 2L, stringsAsFactors = FALSE))
  expect_identical(nrow(senaite_check_workbook(wb)), 0L)
})
test_that("a dry run plans a sheet-only update for an object created earlier", {
  local_fake_senaite(get = function(path, query) {
    if (path == "department") {
      return(collection_response(list(list(uid = "d1", title = "Microbiology"))))
    }
    collection_response(list())
  })
  wb <- list(
    LabContacts = data.frame(
      firstname = "Alice", surname = "Microbe",
      email_address = "alice@example.org",
      .row = 2L, stringsAsFactors = FALSE),
    LabContactDepartments = data.frame(
      email_address = "alice@example.org", departments = "Microbiology",
      .row = 2L, stringsAsFactors = FALSE)
  )
  res <- senaite_import_workbook(
    wb, sheets = c("LabContacts", "LabContactDepartments"), dry_run = TRUE)
  # The contact is planned, so the departments row must plan as an update
  # rather than failing on the contact's required firstname/surname.
  expect_identical(res$action, c("create", "update"))
})

test_that("the export maps records back to readable workbook values", {
  local_fake_senaite(get = function(path, query) {
    if (path == "labcontact") {
      return(collection_response(list(list(
        uid = "c1", Firstname = "Alice", Surname = "Microbe",
        EmailAddress = "alice@example.org",
        PhysicalAddress = list(address = "1 Road", city = "London"),
        Departments = list("d1")))))
    }
    if (path == "department") {
      return(collection_response(list(list(uid = "d1", title = "Microbiology"))))
    }
    if (path == "sampletype") {
      return(collection_response(list(list(uid = "st1", title = "Stool",
                                             prefix = "STL", min_volume = "5 ml"))))
    }
    if (path == "analysisspec") {
      return(collection_response(list(list(
        uid = "sp1", title = "Stool", SampleType = "st1",
        ResultsRange = list(list(keyword = "colony_count", min = "0", max = "100"))))))
    }
    collection_response(list())
  })
  path <- withr::local_tempfile(fileext = ".xlsx")
  senaite_export_setup(path)
  wb <- senaite_read_workbook(path)
  expect_identical(wb$LabContacts$email_address, "alice@example.org")
  expect_identical(wb$LabContacts$physical_address, "1 Road")
  # LabContactDepartments carries the contact's department list.
  expect_identical(wb$LabContactDepartments$departments, "Microbiology")
  # A FALSE boolean stored as absent is exported explicitly.
  expect_identical(wb$SampleTypes$hazardous, "FALSE")
  # A child sheet's reference parent key is exported as the readable value.
  expect_identical(wb$SpecRanges$title, "Stool")
})

test_that("the check rejects a result type outside SENAITE's list", {
  wb <- list(AnalysisServices = data.frame(
    title = c("A", "B"), keyword = c("a", "b"), category = c("C", "C"),
    result_type = c("String", "Free text"), .row = 2:3,
    stringsAsFactors = FALSE))
  issues <- senaite_check_workbook(wb)
  bad <- issues[issues$column == "result_type", ]
  expect_identical(bad$row, 3L)
  expect_match(bad$issue, "Must be one of: numeric, string")
})

test_that("a result type is normalised to SENAITE's lowercase key", {
  f <- field_by_column(senaite_entity("analysisservice"), "result_type")
  expect_identical(convert_value(f, " Select "), "select")
  expect_error(convert_value(f, "Free text"), "must be one of")
})

test_that("the shipped example workbook passes the offline check", {
  path <- system.file("extdata", "example-setup.xlsx", package = "sen8r")
  skip_if(!nzchar(path), "example workbook not installed")
  wb <- senaite_read_workbook(path)
  expect_gt(length(wb), 40L)
  expect_identical(nrow(senaite_check_workbook(wb)), 0L)
})

test_that("the default export leaves out settings and users", {
  local_fake_senaite(get = function(path, query) collection_response(list()))
  path <- withr::local_tempfile(fileext = ".xlsx")
  senaite_export_setup(path)
  wb <- senaite_read_workbook(path)
  expect_false("Settings" %in% names(wb))
  expect_false("LabUsers" %in% names(wb))
})

test_that("a complete export includes settings, users and dropped fields", {
  local_fake_senaite(
    get = function(path, query) {
      if (path == "labcontact") {
        return(collection_response(list(list(
          uid = "c1", Firstname = "Alice", Surname = "Microbe",
          EmailAddress = "alice@example.org", Username = "alice",
          Departments = list("d1")))))
      }
      if (path == "department") {
        return(collection_response(list(list(uid = "d1", title = "Microbiology"))))
      }
      collection_response(list())
    },
    rest = function(method, url, body, encoding) {
      if (grepl("/@users$", url)) {
        return(list(list(username = "alice", fullname = "Alice Microbe",
                         email = "alice@example.org")))
      }
      if (grepl("/@groups$", url)) {
        return(list(list(id = "Analysts", groupname = "Analysts")))
      }
      if (grepl("/@groups/Analysts$", url)) {
        return(list(users = list(items = list("alice"), items_total = 1L)))
      }
      if (grepl("/bika_setup$", url)) {
        return(list(SelfVerificationEnabled = TRUE, AutoLogOff = 99L,
                    UID = "not-a-setting", Workdays = list("Mon", "Tue")))
      }
      if (grepl("/setup$", url)) return(list(show_lab_name_in_login = TRUE))
      # The registry lister pages @registry?b_start=...; serve a small list
      # with a scalar, a denied system key and a list-valued key.
      if (grepl("/@registry\\?", url)) {
        return(list(items_total = 3L, items = list(
          list(name = "senaite.patient.gender_visible", value = TRUE),
          list(name = "plone.bundles/plone-base.compile", value = FALSE),
          list(name = "senaite.patient.identifiers", value = list("patient_id")))))
      }
      if (grepl("/@registry/", url)) return(TRUE)
      NULL
    })
  path <- withr::local_tempfile(fileext = ".xlsx")
  senaite_export_setup(path, complete = TRUE)
  wb <- senaite_read_workbook(path)
  expect_true("Settings" %in% names(wb))
  expect_identical(wb$Settings$value[wb$Settings$setting == "self_verification"], "true")
  expect_identical(wb$Settings$value[wb$Settings$setting == "auto_log_off"], "99")
  # Comprehensive settings: a registry scalar is exported under its curated
  # name; a denied system key, object metadata and list/dict values are not.
  expect_true("patient_gender_visible" %in% wb$Settings$setting)
  expect_false(any(grepl("plone.bundles", wb$Settings$setting)))
  expect_false("bika_setup:UID" %in% wb$Settings$setting)
  expect_false("bika_setup:Workdays" %in% wb$Settings$setting)
  expect_false("registry:senaite.patient.identifiers" %in% wb$Settings$setting)
  # The list/dict settings are recorded in _meta as web-UI steps.
  meta <- openxlsx2::read_xlsx(path, sheet = "_meta")
  expect_true(any(meta$key == "setting_not_exported" &
                  grepl("bika_setup:Workdays", meta$value)))
  expect_true(any(meta$key == "setting_not_exported" &
                  grepl("senaite.patient.identifiers", meta$value)))
  expect_identical(wb$LabUsers$username, "alice")
  expect_identical(wb$LabUsers$groups, "Analysts")
  expect_identical(wb$LabUsers$contact, "alice@example.org")
  # A sheet's dropped field is included in a complete export.
  expect_true("departments" %in% names(wb$LabContacts))
  expect_identical(wb$LabContacts$departments, "Microbiology")
})

test_that("import respects a sheet's drop list (complete-export extra fields)", {
  # A complete export carries LabContacts' departments, but that field belongs
  # to LabContactDepartments (set after Departments exist). Importing LabContacts
  # must ignore it, not try to resolve a department that does not exist yet.
  created <- list(uid = "abababababababababababababababab",
                  Firstname = "Alice", Surname = "Microbe",
                  EmailAddress = "alice@example.org", review_state = "active")
  bodies <- list()
  local_fake_senaite(
    get = function(path, query) {
      if (identical(path, "labcontact")) return(collection_response(list()))
      if (identical(path, created$uid)) return(created)
      collection_response(list())
    },
    post = function(path, body, encoding) {
      if (identical(path, "create")) {
        bodies[[length(bodies) + 1L]] <<- body
        return(create_response(created$uid))
      }
      NULL
    })
  wb <- list(LabContacts = data.frame(
    firstname = "Alice", surname = "Microbe", email_address = "alice@example.org",
    departments = "Microbiology", default_department = "Microbiology",
    .row = 2L, stringsAsFactors = FALSE))
  res <- senaite_import_workbook(wb, sheets = "LabContacts", dry_run = FALSE)
  expect_identical(res$action, "create")
  expect_length(bodies, 1L)
  expect_false("Departments" %in% names(bodies[[1L]]))
  expect_false("DefaultDepartment" %in% names(bodies[[1L]]))
})

test_that("an untouched template reads back empty and plans no changes", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  senaite_write_template(path)
  wb <- senaite_read_workbook(path)
  # The template's empty first row is not data; blank settings are "".
  expect_identical(nrow(wb$AnalysisServices), 0L)
  expect_true(nrow(wb$Settings) > 0L && all(wb$Settings$value == ""))
  expect_identical(nrow(senaite_check_workbook(wb)), 0L)
  res <- senaite_import_workbook(wb, sheets = "Settings", dry_run = TRUE)
  expect_true(all(res$action == "unchanged"))
})

test_that("rows with no values are dropped but keep later row numbers", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  wb <- openxlsx2::wb_workbook()
  wb$add_worksheet("Settings")
  wb$add_data("Settings", data.frame(
    setting = c("self_verification", "", "auto_log_off"),
    value = c("true", "", ""), stringsAsFactors = FALSE))
  openxlsx2::wb_save(wb, path)

  df <- senaite_read_workbook(path)$Settings
  expect_identical(df$setting, c("self_verification", "auto_log_off"))
  expect_identical(df$value, c("true", ""))
  expect_identical(df$.row, c(2L, 4L))
})

test_that("a blank LabUsers group defaults to LabClerks", {
  log <- local_fake_senaite(
    rest = function(method, url, body, encoding) {
      if (identical(method, "GET") && grepl("/@users/", url)) {
        senaite_abort("sen8r_not_found", "no user", 404L)
      }
      NULL
    })
  wb <- list(LabUsers = data.frame(
    username = "newuser", fullname = "New User", email = "new@example.org",
    groups = NA_character_, contact = NA_character_, .row = 2L,
    stringsAsFactors = FALSE))
  res <- senaite_import_workbook(wb, sheets = "LabUsers", dry_run = FALSE)
  expect_identical(res$action, "created")
  urls <- vapply(log$rest, function(r) r$url, character(1))
  expect_true(any(grepl("/@groups/LabClerks$", urls)))
})

test_that("a workbook import returns generated user passwords once", {
  local_fake_senaite(
    rest = function(method, url, body, encoding) {
      if (identical(method, "GET") && grepl("/@users/", url)) {
        senaite_abort("sen8r_not_found", "no user", 404L)
      }
      NULL
    })
  wb <- list(LabUsers = data.frame(
    username = "newuser", fullname = "New User", email = "new@example.org",
    groups = "Analysts", contact = "", .row = 2L, stringsAsFactors = FALSE))
  res <- senaite_import_workbook(wb, sheets = "LabUsers", dry_run = FALSE)
  pw <- attr(res, "passwords")
  expect_named(pw, "newuser")
  expect_identical(nchar(pw[["newuser"]]), 16L)
})

test_that("the check reports missing required columns instead of failing", {
  wb <- list(Departments = data.frame(
    title = "Microbiology", department_id = "MICRO",
    stringsAsFactors = FALSE))
  wb$Departments$.row <- 2L
  issues <- senaite_check_workbook(wb)
  expect_true(any(issues$issue == "Missing required column" &
                    issues$column == "manager"))
})

test_that("the check reports a child sheet without its parent key", {
  wb <- list(ResultOptions = data.frame(
    result_value = "0", result_text = "Negative",
    stringsAsFactors = FALSE))
  wb$ResultOptions$.row <- 2L
  issues <- senaite_check_workbook(wb)
  expect_true(any(issues$issue == "Missing parent key column" &
                    issues$column == "service"))
})

test_that("a dry run resolves a reference an earlier row will update", {
  real <- list(
    list(uid = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", title = "Ceftriaxone",
         abbreviation = "Cax", review_state = "active"),
    list(uid = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", title = "Cefotaxime",
         abbreviation = "Cft", review_state = "active"))
  get <- function(path, query) {
    if (path == "antibiotic") return(collection_response(real))
    stop("Unexpected GET: ", path, call. = FALSE)
  }
  local_fake_senaite(get = get)
  local_mocked_bindings(senaite_has_addon = function(...) TRUE, .package = "sen8r")

  wb <- list(Antibiotics = data.frame(
    title = c("Ceftriaxone", "Cefotaxime"),
    abbreviation = c("CRO", "CTX"),
    extrapolated_antibiotics = c("", "CRO"),
    .row = 2:3, stringsAsFactors = FALSE))
  res <- senaite_import_workbook(wb, sheets = "Antibiotics", dry_run = TRUE)
  expect_identical(res$action, c("update", "update"))
})

test_that("exported cell text round-trips through the import converters", {
  bool <- list(kind = "boolean", column = "flag")
  expect_true(convert_value(bool, cell_text(bool, TRUE, "default")))
  expect_false(convert_value(bool, cell_text(bool, NULL, "default")))

  # A string-list child field exports ';'-joined and imports as a list.
  lst <- list(kind = "list", column = "choices")
  expect_identical(prepare_child_row(
    list(kind = "child", child_sheet = "X",
         child_fields = list(list(column = "choices", write = "choices", kind = "list",
                                  required = FALSE))),
    list(choices = cell_text(lst, list("a", "b"), "default")), "default")$choices,
    list("a", "b"))

  # References export readable values, and multi-valued ones ';'-separated.
  local_fake_senaite(
    get = function(path, query) {
      if (path == "labcontact") {
        return(collection_response(list(list(
          uid = "abc", EmailAddress = "mgr@example.org", review_state = "active"))))
      }
      if (path == "department") {
        return(collection_response(list(
          list(uid = "u1", title = "Micro", review_state = "active"),
          list(uid = "u2", title = "Chem", review_state = "active"))))
      }
      collection_response(list())
    })
  ref <- list(kind = "ref", column = "manager", read = "manager", to = "labcontact",
              match = "email_address")
  expect_identical(cell_text(ref, list(uid = "abc"), "default"), "mgr@example.org")
  refs <- list(kind = "refs", column = "depts", read = "depts", to = "department",
               match = "title")
  expect_identical(cell_text(refs, list("u1", "u2"), "default"), "Micro;Chem")
})
