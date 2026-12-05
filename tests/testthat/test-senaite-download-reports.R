report_url <- paste0(
  "https://lims.example.org/senaite/clients/client-1/SAMPLE-001/",
  "arreport-1/at_download/Pdf"
)

local_report_profile <- function(.env = parent.frame()) {
  backend <- local_fake_keyring(.env = .env)
  store_fake_profile(backend, "default", base_url = "https://lims.example.org/senaite")
}

test_that("a report is saved under the sample ID taken from its URL", {
  local_report_profile()
  dir <- withr::local_tempdir()
  httr2::local_mocked_responses(function(req) httr2::response(
    status_code = 200, body = charToRaw("%PDF-1.4 fake"),
    headers = list(`Content-Type` = "application/pdf")))

  out <- senaite_download_reports(report_url, dir = dir)
  expect_identical(out, file.path(dir, "SAMPLE-001.pdf"))
  expect_identical(readBin(file.path(dir, "SAMPLE-001.pdf"), "raw", 100),
                   charToRaw("%PDF-1.4 fake"))
})

test_that("a list of records with urls is accepted", {
  local_report_profile()
  dir <- withr::local_tempdir()
  httr2::local_mocked_responses(function(req) httr2::response(
    status_code = 200, body = charToRaw("pdf")))
  out <- senaite_download_reports(list(list(url = report_url)), dir = dir)
  expect_length(out, 1)
})

test_that("URLs outside the profile's base URL are rejected", {
  local_report_profile()
  expect_error(
    senaite_download_reports("https://evil.example.org/x.pdf",
                             dir = withr::local_tempdir()),
    "not under the profile"
  )
})

test_that("a failed download writes nothing", {
  local_report_profile()
  dir <- withr::local_tempdir()
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 404))
  out <- senaite_download_reports(report_url, dir = dir)
  expect_length(out, 0)
  expect_length(list.files(dir), 0)
})

test_that("existing files are skipped unless overwrite is TRUE", {
  local_report_profile()
  dir <- withr::local_tempdir()
  writeLines("old", file.path(dir, "SAMPLE-001.pdf"))
  httr2::local_mocked_responses(function(req) httr2::response(
    status_code = 200, body = charToRaw("new")))

  out <- senaite_download_reports(report_url, dir = dir)
  expect_length(out, 0)
  expect_identical(readLines(file.path(dir, "SAMPLE-001.pdf")), "old")

  out <- senaite_download_reports(report_url, dir = dir, overwrite = TRUE)
  expect_length(out, 1)
  expect_identical(readBin(file.path(dir, "SAMPLE-001.pdf"), "raw", 3),
                   charToRaw("new"))
})

test_that("redirects are refused", {
  local_report_profile()
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 302))
  expect_error(senaite_download_reports(report_url, dir = withr::local_tempdir()),
               "redirect")
})