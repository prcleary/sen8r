# Phase 20: comprehensive settings export, the robust Plone-registry lister,
# and the setting kind/comparison fixes. All offline against a fake server.

# A fake @registry that pages and 500s on any page containing record index 1
# (a non-serializable datetime value, like plone.bundles/*.last_compilation).
fake_registry_rest <- function() {
  items <- list(
    list(name = "senaite.good.one", value = 1L),
    list(name = "plone.bundles/bad.last_compilation", value = "DATETIME"),
    list(name = "senaite.good.two", value = "x"))
  total <- length(items)
  function(method, url, body, encoding) {
    if (!grepl("/@registry\\?", url)) return(NULL)
    qs <- sub("^[^?]*\\?", "", url)
    parts <- strsplit(qs, "&", fixed = TRUE)[[1L]]
    kv <- setNames(
      lapply(strsplit(parts, "=", fixed = TRUE), function(x) x[[2L]]),
      vapply(strsplit(parts, "=", fixed = TRUE), function(x) x[[1L]], character(1)))
    start <- as.integer(kv[["b_start"]]); size <- as.integer(kv[["b_size"]])
    idx <- (start:(start + size - 1L))
    idx <- idx[idx < total]
    if (1L %in% idx) stop("HTTP 500: datetime is not JSON serializable")
    list(items_total = total, items = items[idx + 1L])
  }
}

test_that("the registry lister pages, bisects a failing page and skips the bad key", {
  local_fake_senaite(rest = fake_registry_rest())
  recs <- plone_registry_records()
  nms <- vapply(recs, function(r) r$name, character(1))
  expect_identical(sort(nms), c("senaite.good.one", "senaite.good.two"))
  expect_identical(attr(recs, "skipped"), 1L)
})

test_that("a numeric-looking text setting stays text and re-runs unchanged", {
  # MemberDiscount is a string "33.33" in SENAITE; it must not be coerced to a
  # number (which would never compare equal and would plan a spurious update).
  expect_identical(infer_setting_kind("33.33", current = "33.33"), "text")
  expect_identical(infer_setting_kind("1", current = "1"), "text")
  # With no current value the sheet text still infers a number.
  expect_identical(infer_setting_kind("33.33", current = NULL), "number")
  expect_true(same_setting_value("33.33", "33.33"))
  # Text differing only in trailing whitespace is equal (the cell is trimmed).
  expect_true(same_setting_value("robots\n", "robots"))
  # Numbers compare across integer/double storage.
  expect_true(same_setting_value(99, 99L))
  expect_false(same_setting_value("a", "b"))
})

test_that("a qualified text setting round-trips unchanged through apply", {
  local_fake_senaite(
    get = function(path, query) collection_response(list()),
    rest = function(method, url, body, encoding) {
      if (grepl("/bika_setup$", url) && method == "GET") {
        return(list(MemberDiscount = "33.33"))
      }
      NULL
    })
  r <- senaite_apply_setting("bika_setup:MemberDiscount", "33.33", dry_run = TRUE)
  expect_identical(r$action, "unchanged")
})

test_that("enumerate_settings exports scalars, denies system keys and records list/dict", {
  local_fake_senaite(
    get = function(path, query) collection_response(list()),
    rest = function(method, url, body, encoding) {
      if (grepl("/bika_setup$", url)) {
        return(list(SelfVerificationEnabled = TRUE, MemberDiscount = "33.33",
                    UID = "meta", Workdays = list("Mon"),
                    IDServerValues = "client-client: 6"))
      }
      if (grepl("/setup$", url)) return(list(show_lab_name_in_login = TRUE))
      if (grepl("/@registry\\?", url)) {
        return(list(items_total = 3L, items = list(
          list(name = "senaite.patient.gender_visible", value = TRUE),
          list(name = "plone.bundles/plone-base.compile", value = FALSE),
          list(name = "senaite.patient.identifiers", value = list("patient_id")))))
      }
      NULL
    })
  enum <- enumerate_settings()
  nms <- vapply(enum$rows, function(r) r$name, character(1))
  # Curated friendly names are used where they exist.
  expect_true("self_verification" %in% nms)
  expect_true("patient_gender_visible" %in% nms)
  # A non-curated scalar is exported under its qualified name.
  expect_true("bika_setup:MemberDiscount" %in% nms)
  # System namespace, object metadata and list/dict values are not rows.
  expect_false(any(grepl("plone.bundles", nms)))
  expect_false("bika_setup:UID" %in% nms)
  expect_false("bika_setup:Workdays" %in% nms)
  # The ID server's per-instance counters are volatile, not configuration.
  expect_false("bika_setup:IDServerValues" %in% nms)
  # List/dict settings are recorded for _meta / messaging.
  expect_true("bika_setup:Workdays" %in% enum$list_dict)
  expect_true("registry:senaite.patient.identifiers" %in% enum$list_dict)
})

test_that("manual_step_notes covers every documented manual type", {
  for (type in c("laboratory", "samplepoint", "sampletype", "supplier", "method",
                 "instrument", "analysisservice", "calculation",
                 "worksheettemplate", "interpretationtemplate", "labcontact",
                 "astpanel")) {
    notes <- manual_step_notes(type)
    expect_true(length(notes) > 0L, info = type)
    expect_true(all(grepl("web UI|browser|web-UI", notes)), info = type)
  }
  # A type with no manual steps returns nothing.
  expect_identical(manual_step_notes("department"), character())
  expect_true(length(manual_global_notes()) > 0L)
})
