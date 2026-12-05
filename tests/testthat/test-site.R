test_that("add-ons are detected by probing representative type endpoints", {
  local_fake_senaite(get = function(path, query) {
    if (path %in% c("antibiotic", "microorganism")) {
      collection_response(list())
    } else {
      senaite_abort("sen8r_not_found", "not found", 404L)
    }
  })
  expect_identical(senaite_addons("default"),
                   c("senaite.abx", "senaite.microorganism"))
  expect_true(senaite_has_addon("senaite.abx", "default"))
  expect_false(senaite_has_addon("senaite.ast", "default"))
})

test_that("no add-ons are reported when every probe is a 404", {
  local_fake_senaite(get = function(path, query)
    senaite_abort("sen8r_not_found", "not found", 404L))
  expect_identical(senaite_addons("default"), character())
})

test_that("detection is cached per instance for the session", {
  calls <- 0L
  local_fake_senaite(get = function(path, query) {
    calls <<- calls + 1L
    collection_response(list())
  })
  senaite_addons("default")
  n <- calls
  senaite_addons("default")
  expect_identical(calls, n)
  senaite_addons("default", refresh = TRUE)
  expect_true(calls > n)
})

test_that("a type whose add-on is missing raises sen8r_addon_missing", {
  local_fake_senaite(get = function(path, query)
    senaite_abort("sen8r_not_found", "not found", 404L))
  expect_error(senaite_get("antibiotic", verbose = FALSE),
               "senaite.abx", class = "sen8r_addon_missing")
})

test_that("core types do not require add-on detection", {
  log <- local_fake_senaite(get = function(path, query)
    collection_response(list(list(uid = "a"))))
  out <- senaite_get("department", verbose = FALSE)
  expect_length(out, 1)
  expect_identical(log$get[[1]]$path, "department")   # no probe requests
})