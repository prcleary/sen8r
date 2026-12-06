# A fake sample record as the catalog metadata returns it.
fake_sample <- function(uid = "11111111111111111111111111111111", id = "BLD-0001") {
  list(uid = uid, id = id, title = id, review_state = "to_be_verified",
       getClientUID = "cccccccccccccccccccccccccccccccc",
       getClientTitle = "Example Hospital", getClientID = "EXH",
       getContactUID = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
       getSampleTypeUID = "ssssssssssssssssssssssssssssssss",
       getSampleTypeTitle = "Blood",
       getSamplePointTitle = "Ward A",
       getPatientFullName = "Ada Lovelace",
       getMedicalRecordNumberValue = "MRN-1",
       getCNIC = "", getDistrict = "North", getProvince = "West",
       getDateSampled = "2026-01-02T00:00:00+00:00",
       getDateReceived = "2026-01-03T08:00:00+00:00",
       getDateVerified = NULL, getDatePublished = NULL,
       getDueDate = "2026-01-08T08:00:00+00:00",
       getSamplingDate = NULL, getTemplateTitle = "",
       getProfilesTitleStr = "", getBatchID = "",
       getClientSampleID = "", getProgress = 50L,
       getHazardous = FALSE, isMedicalRecordTemporary = FALSE,
       getCustomField = "custom value",
       allowedRolesAndUsers = list("Manager"), tags = list(),
       created = "2026-01-03T08:00:00+00:00",
       modified = "2026-01-03T09:00:00+00:00")
}

fake_analysis <- function(uid = "22222222222222222222222222222222") {
  list(uid = uid, parent_uid = "11111111111111111111111111111111",
       getRequestID = "BLD-0001", getKeyword = "gram_stain",
       getServiceUID = "vvvvvvvvvvvvvvvvvvvvvvvvvvvvvvvv",
       getResult = '["1"]',
       getResultOptions = list(
         list(ResultValue = 0L, ResultText = "negative"),
         list(ResultValue = 1L, ResultText = "positive")),
       getUnit = "", getResultCaptureDate = "2026-01-03T10:00:00+00:00",
       getSubmittedBy = "tester", getVerificators = "",
       getRetestOfUID = "", getRemarks = "", review_state = "to_be_verified",
       title = "Gram stain", getClientTitle = "Example Hospital",
       getSampleTypeUID = "ssssssssssssssssssssssssssssssss",
       getDateSampled = "2026-01-02T00:00:00+00:00",
       getDateReceived = "2026-01-03T08:00:00+00:00",
       getDueDate = "2026-01-08T08:00:00+00:00", getMethodTitle = "",
       created = "2026-01-03T08:00:00+00:00",
       modified = "2026-01-03T10:00:00+00:00")
}

fake_patient <- function() {
  list(uid = "pppppppppppppppppppppppppppppppp", id = "P000001",
       mrn = "MRN-1", title = "Ada Lovelace", firstname = "Ada",
       middlename = "", lastname = "Lovelace", sex = "f", gender = "f",
       birthdate = "1990-01-01T00:00:00+00:00", marital_status = "UNK",
       email = "ada@example.org", phone = "123",
       address = list(list(type = "physical", city = "London")),
       identifiers = list(), races = list(), ethnicities = list(),
       review_state = "active", created = "2026-01-01T00:00:00+00:00",
       modified = "2026-01-01T00:00:00+00:00")
}

test_that("samples are extracted with stable names and custom columns", {
  local_fake_senaite(get = function(path, query) {
    if (path == "analysisrequest") return(collection_response(list(fake_sample())))
    collection_response(list())
  })
  dt <- senaite_extract_samples()
  expect_s3_class(dt, "data.table")
  expect_identical(dt$sample_uid, "11111111111111111111111111111111")
  expect_identical(dt$sample_id, "BLD-0001")
  expect_identical(dt$patient_mrn, "MRN-1")
  expect_s3_class(dt$date_received, "POSIXct")
  # A custom metadata column survives, after the curated ones.
  expect_identical(dt$getCustomField, "custom value")
  expect_false("allowedRolesAndUsers" %in% names(dt))
})

test_that("extract functions ask for the documented since indexes", {
  log <- local_fake_senaite(get = function(path, query) {
    if (path == "analysisrequest") return(collection_response(list(fake_sample())))
    if (path == "analysis") return(collection_response(list(fake_analysis())))
    collection_response(list())
  })
  senaite_extract_samples(since = "2026-01-01T00:00:00")
  q <- Filter(function(g) g$path == "analysisrequest", log$get)[[1]]$query
  expect_identical(q$modified_since, "2026-01-01T00:00:00")
  senaite_extract_results(join = FALSE, since = "2026-01-02T00:00:00")
  q <- Filter(function(g) g$path == "analysis", log$get)[[1]]$query
  expect_identical(q[["getResultCaptureDate.query:record:date"]], "2026-01-02T00:00:00")
  expect_identical(q[["getResultCaptureDate.range:record"]], "min")
})

test_that("results are decoded and joined to sample and patient fields", {
  local_fake_senaite(get = function(path, query) {
    switch(path,
      analysis = collection_response(list(fake_analysis())),
      analysisrequest = collection_response(list(fake_sample())),
      patient = collection_response(list(fake_patient())),
      collection_response(list()))
  })
  dt <- senaite_extract_results()
  expect_identical(dt$analysis_uid, "22222222222222222222222222222222")
  expect_identical(dt$sample_uid, "11111111111111111111111111111111")
  expect_identical(dt$result_text, "positive")
  expect_identical(dt$sample_type_title, "Blood")
  expect_identical(dt$patient_sex, "f")
})

test_that("plain results are not decoded as option codes", {
  an <- fake_analysis()
  an$getResult <- "positive"
  an$getResultOptions <- list()
  local_fake_senaite(get = function(path, query) {
    switch(path,
      analysis = collection_response(list(an)),
      analysisrequest = collection_response(list(fake_sample())),
      collection_response(list()))
  })
  dt <- senaite_extract_results(join = FALSE)
  expect_identical(dt$result_text, "positive")
})

test_that("patients are extracted from full records with JSON grid fields", {
  local_fake_senaite(get = function(path, query) {
    if (path == "patient") return(collection_response(list(fake_patient())))
    collection_response(list())
  })
  dt <- senaite_extract_patients()
  expect_identical(dt$patient_uid, "pppppppppppppppppppppppppppppppp")
  expect_identical(dt$full_name, "Ada Lovelace")
  expect_s3_class(dt$birthdate, "POSIXct")
  expect_identical(format(dt$birthdate, "%Y-%m-%d", tz = "UTC"), "1990-01-01")
  expect_match(dt$address, "London")
})

test_that("the refresh writes one file per table and reports counts", {
  local_fake_senaite(get = function(path, query) {
    switch(path,
      analysisrequest = collection_response(list(fake_sample())),
      analysis = collection_response(list(fake_analysis())),
      patient = collection_response(list(fake_patient())),
      collection_response(list()))
  })
  dir <- withr::local_tempdir()
  out <- senaite_refresh(dir, tables = c("samples", "patients"), format = "csv",
                         verbose = FALSE)
  expect_identical(out$table, c("samples", "patients"))
  expect_identical(out$rows, c(1L, 1L))
  expect_true(all(file.exists(out$path)))
  back <- data.table::fread(out$path[1])
  expect_true("extracted_at" %in% names(back))
  expect_identical(back$sample_id, "BLD-0001")
})

test_that("the refresh refuses parquet without nanoparquet", {
  skip_if(requireNamespace("nanoparquet", quietly = TRUE))
  dir <- withr::local_tempdir()
  expect_error(senaite_refresh(dir, tables = "samples", format = "parquet",
                               verbose = FALSE),
               "nanoparquet")
})

test_that("the refresh writes parquet when nanoparquet is available", {
  skip_if_not_installed("nanoparquet")
  local_fake_senaite(get = function(path, query) {
    if (path == "analysisrequest") return(collection_response(list(fake_sample())))
    collection_response(list())
  })
  dir <- withr::local_tempdir()
  out <- senaite_refresh(dir, tables = "samples", format = "parquet",
                         verbose = FALSE)
  expect_true(file.exists(out$path))
})
