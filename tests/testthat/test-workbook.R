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