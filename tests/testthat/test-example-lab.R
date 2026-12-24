# The enriched example laboratory (Phase 21): the shipped CSVs, the generated
# workbook and the curated GLASS/CLSI/LOINC content must stay coherent.

test_that("the in-memory example matches the shipped workbook", {
  wb <- senaite_example_workbook()
  path <- system.file("extdata", "example-setup.xlsx", package = "sen8r")
  skip_if(!nzchar(path), "example workbook not installed")
  disk <- senaite_read_workbook(path)
  expect_identical(names(wb), names(disk))
  for (nm in names(wb)) {
    expect_identical(nrow(wb[[nm]]), nrow(disk[[nm]]), info = nm)
    expect_identical(wb[[nm]], disk[[nm]], info = nm)
  }
})

test_that("the example carries the full active lab, not the add-on services", {
  wb <- senaite_example_workbook()
  svc <- wb$AnalysisServices
  expect_gte(nrow(svc), 150L)
  expect_false(any(grepl("^senaite_ast_", svc$keyword)))
  expect_false(any(duplicated(svc$keyword)))
  expect_gte(nrow(wb$AnalysisCategories), 80L)
  expect_gte(nrow(wb$Departments), 7L)
  expect_gte(nrow(wb$AnalysisProfiles), 50L)
  expect_true(all(nzchar(wb$AnalysisProfiles$profile_key)))
})

test_that("all eight GLASS surveillance pathogens are present and flagged", {
  wb <- senaite_example_workbook()
  glass <- c("Acinetobacter spp.", "Escherichia coli", "Klebsiella pneumoniae",
             "Salmonella spp.", "Shigella spp.", "Staphylococcus aureus",
             "Streptococcus pneumoniae", "Neisseria gonorrhoeae")
  org <- wb$Microorganisms
  expect_true(all(glass %in% org$title))
  expect_true(all(org$glass[org$title %in% glass] == "TRUE"))
  expect_true(all(org$category %in% wb$MicroorganismCategories$title))
})

test_that("antibiotics use WHONET codes and the corrected Imipenem title", {
  wb <- senaite_example_workbook()
  ab <- wb$Antibiotics
  expect_true(all(grepl("^[A-Z]{2,3}$", ab$abbreviation)))
  expect_true("Imipenem" %in% ab$title)
  expect_false("Imienem" %in% ab$title)
  expect_true(all(ab$antibiotic_class %in% wb$AntibioticClasses$title))
})

test_that("breakpoints and panels resolve to shipped tables, antibiotics, organisms", {
  wb <- senaite_example_workbook()
  bp <- wb$Breakpoints
  expect_gt(nrow(bp), 50L)
  expect_true(all(bp$table %in% wb$BreakpointsTables$title))
  expect_true(all(bp$antibiotic %in% wb$Antibiotics$abbreviation))
  expect_true(all(bp$microorganism %in% wb$MicroorganismCategories$title))
  panels <- wb$ASTPanels
  expect_gte(nrow(panels), 7L)
  for (i in seq_len(nrow(panels))) {
    expect_true(panels$breakpoints_table[i] %in% wb$BreakpointsTables$title)
    abx <- strsplit(panels$antibiotics[i], ";", fixed = TRUE)[[1L]]
    orgs <- strsplit(panels$microorganisms[i], ";", fixed = TRUE)[[1L]]
    expect_true(all(abx %in% wb$Antibiotics$abbreviation))
    expect_true(all(orgs %in% wb$Microorganisms$title))
  }
})

test_that("the LOINC mapping ships and its codes travel in the descriptions", {
  path <- system.file("extdata", "loinc-mapping.csv", package = "sen8r")
  skip_if(!nzchar(path), "LOINC mapping not installed")
  map <- utils::read.csv(path, colClasses = "character")
  expect_true(all(c("keyword", "loinc_code", "loinc_name", "ucum_unit") %in% names(map)))
  expect_gt(nrow(map), 40L)
  expect_false(any(duplicated(map$keyword)))
  svc <- senaite_example_workbook()$AnalysisServices
  expect_true(all(map$keyword %in% svc$keyword))
  for (i in seq_len(nrow(map))) {
    desc <- svc$description[svc$keyword == map$keyword[i]]
    expect_match(desc, paste0("LOINC: ", map$loinc_code[i], "$"), info = map$keyword[i])
  }
})

test_that("the example's people are pseudonymised", {
  wb <- senaite_example_workbook()
  expect_true(all(grepl("@example\\.org$", wb$LabContacts$email_address)))
  expect_true(all(grepl("@example\\.org$", wb$Departments$manager[
    nzchar(wb$Departments$manager)])))
  expect_true(all(wb$LabContactDepartments$email_address %in%
                    wb$LabContacts$email_address))
})
