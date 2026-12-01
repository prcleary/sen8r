report_url <- paste0(
  "https://lims.example.org/senaite/clients/client-1/SAMPLE-001/",
  "arreport-1/at_download/Pdf"
)

test_that("a report is saved under the sample ID taken from its URL", {
  withr::local_dir(withr::local_tempdir())
  seen <- NULL
  local_mocked_bindings(
    GET = function(url, ...) {
      seen <<- url
      fake_httr_response(200, "%PDF-1.4 fake", url = url, content_type = "application/pdf")
    },
    .package = "httr"
  )

  expect_message(
    ok <- download_senaite_report(report_url, username = "u", password = "p"),
    "Download successful: SAMPLE-001.pdf"
  )
  expect_true(ok)
  expect_identical(seen, report_url)
  expect_identical(readBin("SAMPLE-001.pdf", "raw", 100), charToRaw("%PDF-1.4 fake"))
})

test_that("a failed download returns FALSE and writes nothing", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(
    GET = function(url, ...) fake_httr_response(404, "Not Found"),
    .package = "httr"
  )
  out_file <- file.path(dir, "report.pdf")

  expect_message(
    ok <- download_senaite_report(report_url, output_file = out_file,
                                  username = "u", password = "p"),
    "Failed to download file"
  )
  expect_false(ok)
  expect_false(file.exists(out_file))
})

test_that("a URL without a sample ID needs an explicit file name", {
  local_mocked_bindings(
    GET = function(url, ...) stop("no request expected"),
    .package = "httr"
  )
  expect_error(
    download_senaite_report("https://lims.example.org/report.pdf", username = "u", password = "p"),
    "Could not extract sample ID"
  )
})
