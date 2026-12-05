# Phase 1, spike 2: Archetypes writes.
#
# AT types use CamelCase field names. Record fields (addresses, ResultOptions,
# ResultsRange) and references need JSON; plain fields also work as a form.
#   LabContact      -> PhysicalAddress / PostalAddress (nested address dicts)
#   AnalysisService -> Category / Department references + ResultOptions records
#   AnalysisSpec    -> SampleType reference + ResultsRange records
#
# Run from the package root:
#   KEYRING_PASSPHRASE=... SEN8R_SPIKE_CONFIRM=1 Rscript dev/spikes/02-at-writes.R

source(file.path("dev", "spikes", "spike-helpers.R"))
auth <- spike_confirm_target(spike_auth())
SPIKE <- "02-at-writes"
records <- list()

# Prerequisites: a category, a department and a sample type ------------------

cat_uid <- spike_http("GET", api_url("analysiscategory", auth, list(limit = 1)), auth)$json$items[[1]]$uid
dep_uid <- spike_http("GET", api_url("department", auth, list(limit = 1)), auth)$json$items[[1]]$uid

# SampleType is Dexterity; @types does not describe it. Required: title, prefix
# (no whitespace), min_volume; retention_period defaults. Try JSON snake_case.
st <- spike_create(auth, "SampleType", "setup/sampletypes",
  list(title = spike_name("st"), prefix = spike_code(1), min_volume = "10 ml"), "json")
st_uid <- spike_uid(st)
if (is.null(st_uid)) {
  # fall back to form
  st <- spike_create(auth, "SampleType", "setup/sampletypes",
    list(title = spike_name("st"), prefix = spike_code(2), min_volume = "10 ml"), "form")
  st_uid <- spike_uid(st)
}
spike_record(SPIKE, "sampletype-prereq", "json-snake", "SampleType", st_uid,
             st$status, !is.null(st_uid), if (is.null(st_uid)) substr(st$text, 1, 120) else "created")
if (is.null(st_uid)) stop("Could not create a SampleType prerequisite.", call. = FALSE)

# Helper to run one AT create attempt and verify ----------------------------

at_attempt <- function(question, method, portal_type, folder, endpoint,
                       fields, encoding, expected, custom = NULL) {
  res <- spike_create(auth, portal_type, folder, fields, encoding)
  uid <- spike_uid(res)
  if (res$status %in% c(200, 201) && !is.null(uid)) {
    saved <- spike_read(auth, uid, endpoint)
    records[[paste0(question, "-", method)]] <<- saved
    v <- if (!is.null(custom)) custom(saved) else spike_verify(saved, expected)
    spike_record(SPIKE, question, method, portal_type, uid, res$status, v$ok, v$detail)
  } else {
    spike_record(SPIKE, question, method, portal_type, NA, res$status, FALSE,
                 substr(trimws(res$text), 1, 150))
  }
}

# 1. LabContact addresses ----------------------------------------------------

addr <- list(address = "1 Spike Street", city = "Testville", zip = "01234", country = "GB")
at_attempt("labcontact-address", "json-camel", "LabContact",
  "/senaite/bika_setup/bika_labcontacts", "labcontact",
  list(Firstname = "Spike", Surname = spike_name("addr"),
       EmailAddress = paste0(spike_name("addr"), "@example.org"),
       PhysicalAddress = addr, PostalAddress = addr), "json",
  list(Firstname = "Spike"),
  custom = function(saved) {
    pa <- saved$PhysicalAddress
    ok <- is.list(pa) && identical(pa$city, "Testville") && identical(pa$zip, "01234")
    list(ok = ok, detail = if (ok) "address verified" else paste("PhysicalAddress=",
      substr(jsonlite::toJSON(pa, auto_unbox = TRUE, null = "null"), 1, 100)))
  })

# Plain lab contact as a form (no addresses) for comparison.
at_attempt("labcontact-plain", "form-camel", "LabContact",
  "/senaite/bika_setup/bika_labcontacts", "labcontact",
  list(Firstname = "Spike", Surname = spike_name("plain")), "form",
  list(Firstname = "Spike"))

# 2. AnalysisService with ResultOptions --------------------------------------
#
# AnalysisService has a delegated create adapter that reads request.form, so
# JSON create fails ("'NoneType' object has no attribute 'form'") and no object
# is made. Form encoding works; record fields use :records marshalling. The AT
# title field is lowercase `title`; the rest are CamelCase.

svc_base <- list(title = spike_name("svc"), Keyword = spike_code(3),
                 Category = cat_uid, Department = dep_uid,
                 PointOfCapture = "lab", ResultType = "String")

# NOTE: do NOT JSON-create an AnalysisService. The delegated create adapter
# creates the object, then errors ('NoneType' object has no attribute 'form')
# and returns no UID, leaving an orphan the API cannot delete. With CamelCase
# `Title` the orphan's title is empty (the listing shows its URL). This was
# observed in the Phase 1 review; form encoding below is the only clean route.

# Form create with ResultOptions :records: the clean method.
svc_form <- c(svc_base, list(`ResultOptions.ResultValue:records` = "1",
                             `ResultOptions.ResultText:records` = "One"))
at_attempt("service-resultoptions", "form-records", "AnalysisService",
  "/senaite/bika_setup/bika_analysisservices", "analysisservice",
  svc_form, "form", list(Keyword = svc_base$Keyword),
  custom = function(saved) {
    ro <- saved$ResultOptions
    ok <- is.list(ro) && length(ro) >= 1 &&
      identical(ro[[1]]$ResultValue, "1") && identical(ro[[1]]$ResultText, "One")
    list(ok = ok, detail = paste0("ResultOptions=",
      substr(jsonlite::toJSON(ro, auto_unbox = TRUE, null = "null"), 1, 100),
      " Category=", if (is.list(saved$Category)) saved$Category$uid else "none"))
  })

# 3. AnalysisSpec with ResultsRange ------------------------------------------

spec_fields <- list(
  Title = spike_name("spec"), SampleType = st_uid,
  ResultsRange = list(list(keyword = svc_base$Keyword, min = "0", max = "10")))
at_attempt("spec-resultsrange", "json-camel", "AnalysisSpec",
  "/senaite/bika_setup/bika_analysisspecs", "analysisspec",
  spec_fields, "json", list(title = spec_fields$Title),
  custom = function(saved) {
    rr <- saved$ResultsRange
    ok <- is.list(rr) && length(rr) >= 1
    list(ok = ok, detail = paste0("ResultsRange=",
      substr(jsonlite::toJSON(rr, auto_unbox = TRUE, null = "null"), 1, 140)))
  })

spike_save(SPIKE)
spike_save_records(SPIKE, records)
message("\nDone. Inspect dev/spikes/results/", SPIKE, ".csv and -records.json")