# Fake AST analyses as SENAITE stores them: one interim per antibiotic.
fake_ast_analysis <- function(keyword, organism = "Escherichia coli",
                              interims, sample_uid = "11111111111111111111111111111111",
                              sample_id = "BLD-0001") {
  list(uid = paste0("an-", keyword), parent_uid = sample_uid,
       getRequestID = sample_id, getKeyword = keyword,
       getShortTitle = organism, InterimFields = interims,
       review_state = "to_be_verified")
}

fake_interim <- function(ab_uid = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
                         abbreviation = "AMK", title = "Amikacin",
                         value = "", choices = "", primary = "") {
  list(uid = ab_uid, keyword = abbreviation, full_title = title,
       value = value, choices = choices, primary = primary)
}

fake_ast_analyses <- function() {
  list(
    fake_ast_analysis("senaite_ast_identification", interims = list()),
    fake_ast_analysis("senaite_ast_resistance", interims = list(
      fake_interim(value = "1", choices = "0:|1:S|2:I|3:R"))),
    fake_ast_analysis("senaite_ast_zone", interims = list(fake_interim(value = "22"))),
    fake_ast_analysis("senaite_ast_mic", interims = list(fake_interim(value = "<=2"))),
    fake_ast_analysis("senaite_ast_potency", interims = list(fake_interim(value = "10"))),
    fake_ast_analysis("senaite_ast_breakpoint", interims = list(
      fake_interim(value = "bt1"))),
    fake_ast_analysis("senaite_ast_report", interims = list(fake_interim(value = "1"))),
    fake_ast_analysis("senaite_ast_report_extrapolated", interims = list(
      fake_interim(ab_uid = "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", abbreviation = "GEN",
                   title = "Gentamicin", value = "GEN",
                   primary = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")))
  )
}

fake_ast_site <- function(extra_get = NULL) {
  # .env: keep the mock alive for the calling test, not this helper's frame.
  local_fake_senaite(.env = parent.frame(), get = function(path, query) {
    if (!is.null(extra_get)) {
      hit <- extra_get(path, query)
      if (!is.null(hit)) return(hit)
    }
    switch(path,
      analysis = collection_response(fake_ast_analyses()),
      analysisrequest = collection_response(list(fake_sample())),
      patient = collection_response(list(fake_patient())),
      breakpointstable = collection_response(list(
        list(uid = "bt1", title = "CLSI M100 Enterobacterales"))),
      laboratory = collection_response(list(list(
        uid = "lab1", Name = "Example Laboratory", title = "Example Laboratory"))),
      collection_response(list()))
  })
}

test_that("the AST long table combines the per-antibiotic analyses", {
  fake_ast_site()
  dt <- senaite_extract_ast(join = FALSE)
  expect_identical(nrow(dt), 2L)
  amk <- dt[antibiotic == "AMK"]
  expect_identical(amk$organism, "Escherichia coli")
  expect_identical(amk$category, "S")
  expect_identical(amk$zone, "22")
  expect_identical(amk$mic, "<=2")
  expect_identical(amk$disk_content, 10)
  expect_identical(amk$breakpoints_table, "CLSI M100 Enterobacterales")
  expect_true(amk$reportable)
  gen <- dt[antibiotic == "GEN"]
  expect_true(gen$extrapolated)
  expect_identical(gen$primary_antibiotic_uid, "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
})

test_that("the AST long table joins sample fields", {
  fake_ast_site()
  dt <- senaite_extract_ast()
  expect_true(all(c("sample_id", "sample_type_title", "patient_mrn") %in% names(dt)))
  expect_identical(dt$sample_type_title[1], "Blood")
})

test_that("isolates pivot antibiotics into named columns", {
  fake_ast_site()
  iso <- senaite_extract_isolates()
  expect_identical(nrow(iso), 1L)
  expect_identical(iso$laboratory, "Example Laboratory")
  expect_identical(iso$patient_id, "MRN-1")
  expect_identical(iso$specimen_number, "BLD-0001")
  expect_identical(iso$organism, "Escherichia coli")
  # Disk content 10 names the S/I/R column; MIC and zone get their own columns.
  expect_true("AMK_ND10" %in% names(iso))
  expect_identical(iso$AMK_ND10, "S")
  expect_identical(iso$AMK_MIC, "<=2")
  expect_identical(iso$AMK_ZD, "22")
})

test_that("isolates accept a WHONET mapping and compute the origin", {
  fake_ast_site(extra_get = function(path, query) {
    if (path != "analysisrequest") return(NULL)
    s <- fake_sample()
    s$AdmissionDate <- "2026-01-01T00:00:00+00:00"
    collection_response(list(s))
  })
  mapping <- data.frame(abbreviation = "AMK", code = "AMK", disk_content = 30,
                        stringsAsFactors = FALSE)
  iso <- senaite_extract_isolates(mapping = mapping,
                                  admission_field = "AdmissionDate", origin = TRUE)
  expect_true("AMK_ND30" %in% names(iso))
  expect_identical(iso$AMK_ND30, "S")
  # Sampled 2026-01-02, admitted 2026-01-01: not more than two days -> community.
  expect_identical(iso$origin, "community")
})

test_that("isolates read the admission field from sample metadata", {
  fake_ast_site(extra_get = function(path, query) {
    if (path != "analysisrequest") return(NULL)
    s <- fake_sample()
    s$AdmissionDate <- "2025-12-01T00:00:00+00:00"
    collection_response(list(s))
  })
  iso <- senaite_extract_isolates(admission_field = "AdmissionDate", origin = TRUE)
  expect_s3_class(iso$admission_date, "POSIXct")
  expect_identical(format(iso$admission_date, "%Y-%m-%d", tz = "UTC"), "2025-12-01")
  expect_identical(iso$origin, "hospital")
})

test_that("an isolate id can be pseudonymised", {
  fake_ast_site()
  iso <- senaite_extract_isolates(pseudonymise = TRUE, hash_key = "secret")
  expect_false(identical(iso$patient_id, "MRN-1"))
  expect_identical(nchar(iso$patient_id), 12L)
  expect_identical(iso$patient_mrn, "MRN-1")
  expect_error(senaite_extract_isolates(pseudonymise = TRUE), "hash_key")
})

test_that("an empty AST collection yields an empty, named table", {
  local_fake_senaite(get = function(path, query) {
    switch(path,
      analysis = collection_response(list()),
      analysisrequest = collection_response(list(fake_sample())),
      patient = collection_response(list(fake_patient())),
      collection_response(list()))
  })
  ast <- senaite_extract_ast()
  expect_identical(nrow(ast), 0L)
  expect_true("sample_uid" %in% names(ast))
  iso <- senaite_extract_isolates()
  expect_identical(nrow(iso), 0L)
  expect_true("laboratory" %in% names(iso))
})

test_that("the admission field is matched case-insensitively", {
  # The GLASS field's spelling is not settled: DateOfHospitalisation.
  fake_ast_site(extra_get = function(path, query) {
    if (path != "analysisrequest") return(NULL)
    s <- fake_sample()
    s$dateofhospitalisation <- "2025-12-01T00:00:00+00:00"
    collection_response(list(s))
  })
  iso <- senaite_extract_isolates(admission_field = "DateOfHospitalisation",
                                  origin = TRUE)
  expect_s3_class(iso$admission_date, "POSIXct")
  expect_identical(format(iso$admission_date, "%Y-%m-%d", tz = "UTC"), "2025-12-01")
  expect_identical(iso$origin, "hospital")
})
