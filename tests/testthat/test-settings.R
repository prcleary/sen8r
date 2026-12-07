test_that("a blank setting is a no-op", {
  for (v in list("", "  ", NA, NA_character_, NULL)) {
    r <- senaite_apply_setting("self_verification", v, dry_run = TRUE)
    expect_identical(r$action, "unchanged")
  }
})

test_that("a dry run plans the converted value", {
  r <- senaite_apply_setting("self_verification", "false", dry_run = TRUE)
  expect_identical(r$action, "update")
  expect_false(r$value)
})

test_that("an unknown setting is an error", {
  expect_error(senaite_apply_setting("not_a_setting", "1", dry_run = TRUE),
               "Unknown setting")
})

test_that("the check validates setting names and value kinds", {
  wb <- list(Settings = data.frame(
    setting = c("self_verification", "not_a_setting", "auto_log_off"),
    value = c("maybe", "1", "ten"),
    .row = 2:4, stringsAsFactors = FALSE))
  issues <- senaite_check_workbook(wb)
  expect_true(any(issues$issue == "Unknown setting"))
  expect_equal(sum(issues$issue == "Must be a boolean value"), 1L)
  expect_equal(sum(issues$issue == "Must be an integer value"), 1L)
})

test_that("the settings sheet imports in a dry run", {
  wb <- list(Settings = data.frame(
    setting = c("self_verification", "auto_log_off"),
    value = c("true", ""), .row = 2:3, stringsAsFactors = FALSE))
  res <- senaite_import_workbook(wb, sheets = "Settings", dry_run = TRUE)
  expect_identical(res$action, c("update", "unchanged"))
})

test_that("an import blocks rows whose add-on is absent", {
  local_fake_senaite(get = function(path, query)
    senaite_abort("sen8r_not_found", "not found", 404L))
  wb <- list(Antibiotics = data.frame(title = "X", abbreviation = "X",
                                      .row = 2L, stringsAsFactors = FALSE))
  res <- senaite_import_workbook(wb, sheets = "Antibiotics", dry_run = TRUE)
  expect_identical(res$action, "blocked")
  expect_match(res$message, "senaite.abx")
})

test_that("an unchanged setting is reported and not written", {
  log <- local_fake_senaite(
    rest = function(method, url, body, encoding) {
      if (method == "GET") return(list(SelfVerificationEnabled = TRUE))
      NULL
    })
  r <- senaite_apply_setting("self_verification", "true", dry_run = FALSE)
  expect_identical(r$action, "unchanged")
  expect_length(log$rest, 1L)   # the read only
})

test_that("a changed setting is patched", {
  log <- local_fake_senaite(
    rest = function(method, url, body, encoding) {
      if (method == "GET") return(list(SelfVerificationEnabled = TRUE))
      NULL
    })
  r <- senaite_apply_setting("self_verification", "false", dry_run = FALSE)
  expect_identical(r$action, "update")
  expect_identical(log$rest[[2]]$method, "PATCH")
  expect_false(log$rest[[2]]$body$SelfVerificationEnabled)
})

test_that("a registry setting is patched through @registry", {
  log <- local_fake_senaite(
    rest = function(method, url, body, encoding) {
      if (method == "GET") return(FALSE)
      NULL
    })
  r <- senaite_apply_setting("patient_gender_visible", "true", dry_run = FALSE)
  expect_identical(r$action, "update")
  expect_identical(log$rest[[2]]$url,
                   "https://lims.example.org/senaite/@registry")
  expect_true(log$rest[[2]]$body$"senaite.patient.gender_visible")
})
