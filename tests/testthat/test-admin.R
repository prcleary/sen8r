# Deactivating and reactivating setup objects (R/admin.R). The workflow routes
# are the same ones the web UI uses; only the object lookup is registry-driven.

fake_service_record <- function(state = "active") {
  list(uid = "0123456789abcdef0123456789abcdef",
       url = "https://lims.example.org/senaite/bika_setup/bika_analysisservices/service-1",
       title = "Old test", Keyword = "old_test", review_state = state)
}

test_that("deactivate performs the workflow transition on the matched object", {
  log <- local_fake_senaite(
    get = function(path, query) {
      if (path == "analysisservice") {
        return(collection_response(list(fake_service_record())))
      }
      collection_response(list())
    },
    rest = function(method, url, body, encoding) {
      if (method == "GET" && grepl("/@workflow$", url)) {
        return(list(transitions = list(
          list(`@id` = "https://lims.example.org/senaite/@@workflow/deactivate"))))
      }
      if (method == "POST" && grepl("/@workflow/deactivate$", url)) {
        return(list(review_state = "inactive"))
      }
      NULL
    })
  expect_identical(senaite_deactivate("analysisservice", "old_test"),
                   "inactive")
  posts <- Filter(function(x) identical(x$method, "POST"), log$rest)
  expect_length(posts, 1L)
  expect_match(posts[[1L]]$url, "/@workflow/deactivate$")
  expect_identical(posts[[1L]]$body$comment, "")
})

test_that("activate performs the activate transition", {
  local_fake_senaite(
    get = function(path, query) {
      if (path == "analysisservice") {
        return(collection_response(list(fake_service_record("inactive"))))
      }
      collection_response(list())
    },
    rest = function(method, url, body, encoding) {
      if (method == "GET" && grepl("/@workflow$", url)) {
        return(list(transitions = list(
          list(`@id` = "https://lims.example.org/senaite/@@workflow/activate"))))
      }
      if (method == "POST") return(list(review_state = "active"))
      NULL
    })
  expect_identical(senaite_activate("analysisservice", "old_test"),
                   "active")
})

test_that("activate prefers the inactive duplicate when both exist", {
  active <- fake_service_record("active")
  inactive <- fake_service_record("inactive")
  inactive$uid <- "fedcba9876543210fedcba9876543210"
  inactive$url <- sub("service-1$", "service-2", inactive$url)
  log <- local_fake_senaite(
    get = function(path, query) {
      if (path == "analysisservice") {
        return(collection_response(list(active, inactive)))
      }
      collection_response(list())
    },
    rest = function(method, url, body, encoding) {
      if (method == "GET" && grepl("/@workflow$", url)) {
        return(list(transitions = list(
          list(`@id` = "https://lims.example.org/senaite/@@workflow/activate"))))
      }
      if (method == "POST") return(list(review_state = "active"))
      NULL
    })
  expect_identical(senaite_activate("analysisservice", "old_test"), "active")
  posts <- Filter(function(x) identical(x$method, "POST"), log$rest)
  expect_length(posts, 1L)
  expect_match(posts[[1L]]$url, "service-2/@workflow/activate$")
})

test_that("an unavailable transition is reported with the alternatives", {
  local_fake_senaite(
    get = function(path, query) {
      if (path == "analysisservice") {
        return(collection_response(list(fake_service_record())))
      }
      collection_response(list())
    },
    rest = function(method, url, body, encoding) {
      if (method == "GET" && grepl("/@workflow$", url)) {
        return(list(transitions = list(
          list(`@id` = "https://lims.example.org/senaite/@@workflow/deactivate"))))
      }
      NULL
    })
  expect_error(senaite_activate("analysisservice", "old_test"),
               "not available; available: deactivate")
})

test_that("an unknown key is reported", {
  local_fake_senaite(
    get = function(path, query) collection_response(list()),
    rest = function(method, url, body, encoding) NULL)
  expect_error(senaite_deactivate("analysisservice", "missing"),
               "No 'analysisservice' matches keyword = 'missing'")
})

test_that("an unsupported type is refused before any request", {
  local_fake_senaite()
  expect_error(senaite_deactivate("sample", "X-1"), "no write support")
})
