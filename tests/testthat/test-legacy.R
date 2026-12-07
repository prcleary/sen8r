test_that("a legacy xlsx export is mapped by type and field name", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  openxlsx2::write_xlsx(list(
    AnalysisService = data.frame(
      Title = "C-reactive protein", Keyword = "crp", Category = "Chemistry",
      ResultType = "numeric", Price = "8.50", stringsAsFactors = FALSE),
    Department = data.frame(
      Title = "Microbiology", DepartmentID = "MICRO",
      Manager = "alice@example.org", stringsAsFactors = FALSE),
    ResultOption = data.frame(
      Service = "blood_culture", ResultValue = "0", ResultText = "No growth",
      stringsAsFactors = FALSE)
  ), path)

  wb <- senaite_convert_legacy_export(path)
  expect_true(all(c("AnalysisServices", "Departments", "ResultOptions") %in% names(wb)))
  expect_identical(wb$AnalysisServices$title, "C-reactive protein")
  expect_identical(wb$AnalysisServices$keyword, "crp")
  expect_identical(wb$AnalysisServices$result_type, "numeric")
  expect_identical(wb$AnalysisServices$price, "8.50")
  expect_identical(wb$Departments$department_id, "MICRO")
  expect_identical(wb$ResultOptions$service, "blood_culture")
  expect_identical(wb$ResultOptions$result_text, "No growth")
  # Every target column is present, so the result is a drop-in workbook.
  expect_true(all(c("title", "keyword", "category", "result_type", "price") %in%
                    names(wb$AnalysisServices)))
})

test_that("a directory of csv files is accepted", {
  dir <- withr::local_tempdir()
  utils::write.csv(data.frame(Title = "Stool", Prefix = "STL",
                              stringsAsFactors = FALSE),
                   file.path(dir, "SampleType.csv"), row.names = FALSE)
  wb <- senaite_convert_legacy_export(dir)
  expect_identical(wb$SampleTypes$title, "Stool")
  expect_identical(wb$SampleTypes$prefix, "STL")
})

test_that("an unknown sheet warns, or fails in strict mode", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  openxlsx2::write_xlsx(list(
    Mystery = data.frame(title = "X", stringsAsFactors = FALSE),
    Department = data.frame(Title = "Microbiology", DepartmentID = "MICRO",
                            Manager = "a@example.org", stringsAsFactors = FALSE)
  ), path)
  expect_warning(senaite_convert_legacy_export(path),
                 "no matching workbook sheet")
  expect_error(senaite_convert_legacy_export(path, strict = TRUE),
               "no matching workbook sheet")
})

test_that("an unmapped column warns and is dropped", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  openxlsx2::write_xlsx(list(
    Department = data.frame(Title = "Microbiology", DepartmentID = "MICRO",
                            Manager = "a@example.org", LegacyCode = "L1",
                            stringsAsFactors = FALSE)
  ), path)
  wb <- suppressWarnings(senaite_convert_legacy_export(path))
  expect_true("Departments" %in% names(wb))
  expect_false("LegacyCode" %in% names(wb$Departments))
  expect_warning(senaite_convert_legacy_export(path), "Unmapped columns")
  expect_error(senaite_convert_legacy_export(path, strict = TRUE),
               "Unmapped columns")
})

test_that("the converted workbook can be written and re-read", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  openxlsx2::write_xlsx(list(
    ContainerType = data.frame(Title = "Urine 50 mL",
                               Description = "Sterile urine container",
                               stringsAsFactors = FALSE)
  ), path)
  out <- withr::local_tempfile(fileext = ".xlsx")
  expect_identical(senaite_convert_legacy_export(path, out = out), out)
  wb <- senaite_read_workbook(out)
  expect_identical(wb$ContainerTypes$title, "Urine 50 mL")
})
