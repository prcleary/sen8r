test_that("a matching export has no problems", {
  input <- list(
    Laboratory = data.frame(name = "Example Lab", email_address = "lab@example.org",
                            .row = 2L, stringsAsFactors = FALSE),
    AnalysisServices = data.frame(keyword = "crp", title = "C-reactive protein",
                                  price = "8.50", .row = 2L, stringsAsFactors = FALSE))
  exported <- list(
    Laboratory = data.frame(name = "Example Lab", email_address = "lab@example.org",
                            phone = "", .row = 2L, stringsAsFactors = FALSE),
    AnalysisServices = data.frame(keyword = "crp", title = "C-reactive protein",
                                  price = "8.5", .row = 2L, stringsAsFactors = FALSE))
  expect_equal(nrow(senaite_compare_workbooks(input, exported)), 0L)
})

test_that("a changed value is reported with both sides", {
  input <- list(AnalysisServices = data.frame(
    keyword = "crp", title = "C-reactive protein", price = "8.50",
    .row = 2L, stringsAsFactors = FALSE))
  exported <- list(AnalysisServices = data.frame(
    keyword = "crp", title = "C-reactive protein", price = "9.00",
    .row = 2L, stringsAsFactors = FALSE))
  issues <- senaite_compare_workbooks(input, exported)
  expect_equal(nrow(issues), 1L)
  expect_identical(issues$sheet, "AnalysisServices")
  expect_match(issues$issue, "price: workbook '8.50' vs export '9.00'")
})

test_that("a row missing from the export is reported", {
  input <- list(Departments = data.frame(
    department_id = "MICRO", title = "Microbiology",
    .row = 2L, stringsAsFactors = FALSE))
  exported <- list(Departments = data.frame(
    department_id = "CHEM", title = "Chemistry",
    .row = 2L, stringsAsFactors = FALSE))
  issues <- senaite_compare_workbooks(input, exported)
  expect_match(issues$issue, "row not found in export")
})

test_that("a sheet missing from the export is reported once", {
  input <- list(Departments = data.frame(
    department_id = "MICRO", title = "Microbiology",
    .row = 2L, stringsAsFactors = FALSE))
  issues <- senaite_compare_workbooks(input, list())
  expect_equal(nrow(issues), 1L)
  expect_identical(issues$issue, "Sheet missing from export")
})

test_that("blank input cells are not compared", {
  input <- list(AnalysisServices = data.frame(
    keyword = "crp", title = "", price = "",
    .row = 2L, stringsAsFactors = FALSE))
  exported <- list(AnalysisServices = data.frame(
    keyword = "crp", title = "C-reactive protein", price = "8.50",
    .row = 2L, stringsAsFactors = FALSE))
  expect_equal(nrow(senaite_compare_workbooks(input, exported)), 0L)
})

test_that("semicolon lists are compared as sets and case-insensitively", {
  input <- list(AnalysisProfiles = data.frame(
    profile_key = "MICRO", services = "b; a",
    .row = 2L, stringsAsFactors = FALSE))
  exported <- list(AnalysisProfiles = data.frame(
    profile_key = "MICRO", services = "A; B",
    .row = 2L, stringsAsFactors = FALSE))
  expect_equal(nrow(senaite_compare_workbooks(input, exported)), 0L)
})

test_that("child rows are matched under their parent", {
  input <- list(
    AnalysisServices = data.frame(keyword = "crp", title = "CRP",
                                  .row = 2L, stringsAsFactors = FALSE),
    ResultOptions = data.frame(service = "crp", result_value = "0",
                               result_text = "Negative",
                               .row = 2L, stringsAsFactors = FALSE))
  exported <- list(
    AnalysisServices = data.frame(keyword = "crp", title = "CRP",
                                  .row = 2L, stringsAsFactors = FALSE),
    ResultOptions = data.frame(service = "crp", result_value = "0",
                               result_text = "Negative",
                               .row = 2L, stringsAsFactors = FALSE))
  expect_equal(nrow(senaite_compare_workbooks(input, exported)), 0L)

  exported$ResultOptions$result_text <- "Positive"
  issues <- senaite_compare_workbooks(input, exported)
  expect_equal(nrow(issues), 1L)
  expect_match(issues$issue, "row not found under 'crp'")
})

test_that("integer zero and boolean FALSE match SENAITE's blank read-back", {
  input <- list(AnalysisServices = data.frame(
    keyword = "crp", title = "CRP", precision = "0", accredited = "FALSE",
    .row = 2L, stringsAsFactors = FALSE))
  exported <- list(AnalysisServices = data.frame(
    keyword = "crp", title = "CRP", precision = "", accredited = "",
    .row = 2L, stringsAsFactors = FALSE))
  expect_equal(nrow(senaite_compare_workbooks(input, exported)), 0L)
})

test_that("a non-zero integer or TRUE boolean is still a mismatch", {
  input <- list(AnalysisServices = data.frame(
    keyword = "crp", title = "CRP", precision = "1", accredited = "TRUE",
    .row = 2L, stringsAsFactors = FALSE))
  exported <- list(AnalysisServices = data.frame(
    keyword = "crp", title = "CRP", precision = "", accredited = "",
    .row = 2L, stringsAsFactors = FALSE))
  issues <- senaite_compare_workbooks(input, exported)
  expect_equal(nrow(issues), 1L)
  expect_match(issues$issue, "precision: workbook '1' vs export ''")
})

test_that("workbook paths are accepted", {
  skip_if_not_installed("openxlsx2")
  path <- withr::local_tempfile(fileext = ".xlsx")
  openxlsx2::write_xlsx(list(Departments = data.frame(
    department_id = "MICRO", title = "Microbiology",
    stringsAsFactors = FALSE)), path)
  issues <- senaite_compare_workbooks(path, path)
  expect_equal(nrow(issues), 0L)
})
