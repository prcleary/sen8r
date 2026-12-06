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
                                "AnalysisServices", "AnalysisSpecs",
                                "AnalysisProfiles", "SampleTemplates",
                                "Instruments", "SubGroups", "SampleConditions",
                                "SamplingDeviations", "AttachmentTypes",
                                "BatchLabels", "Labels", "StorageLocations",
                                "LabProducts", "EtiologicAgents", "Diseases",
                                "Symptoms", "InterpretationTemplates",
                                "WorksheetTemplates", "ReferenceDefinitions",
                                "AntibioticClasses", "Antibiotics",
                                "MicroorganismCategories", "Microorganisms",
                                "BreakpointsTables", "ASTPanels", "ResultOptions",
                                "SpecRanges", "TemplateServices",
                                "TemplatePartitions", "Breakpoints"))
  # The settings sheet lists the curated settings, ready to fill.
  expect_true("self_verification" %in% wb$Settings$setting)
  expect_true("value" %in% names(wb$Settings))
  # Child grids live on their own sheets, not as a parent column.
  expect_false("result_options" %in% names(wb$AnalysisServices))
  expect_false("breakpoints" %in% names(wb$BreakpointsTables))
  expect_true("antibiotic" %in% names(wb$Breakpoints))
  # Address fields expand into their parts.
  expect_true(all(c("physical_address", "physical_city", "postal_zip") %in%
                    names(wb$LabContacts)))
  expect_true("manager" %in% names(wb$Departments))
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
        uid = "sp1", SampleType = "st1",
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
  expect_identical(wb$SpecRanges$sampletype, "Stool")
})

test_that("the shipped example workbook passes the offline check", {
  path <- system.file("extdata", "example-setup.xlsx", package = "sen8r")
  skip_if(!nzchar(path), "example workbook not installed")
  wb <- senaite_read_workbook(path)
  expect_gt(length(wb), 40L)
  expect_identical(nrow(senaite_check_workbook(wb)), 0L)
})
