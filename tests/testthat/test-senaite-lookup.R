departments <- list(
  list(uid = "u1", title = "Haematology", department_id = "HAEM", manager = list(uid = "m1")),
  list(uid = "u2", title = "Chemistry", department_id = "CHEM", manager = list(uid = "m2"))
)

test_that("a lookup downloads once, then translates between fields", {
  seen <- list()
  local_mocked_bindings(senaite_get = function(type, query = list(), complete = FALSE,
                                               children = FALSE, page_size = 100,
                                               flatten = FALSE, profile = "default",
                                               verbose = TRUE) {
    seen[[length(seen) + 1L]] <<- list(type = type, complete = complete,
                                       children = children, profile = profile)
    departments
  })

  lookup <- senaite_lookup("department", profile = "lab", verbose = FALSE)
  expect_identical(
    lookup(c("CHEM", "HAEM", "NONE", NA), from = "department_id", to = "title"),
    c("Chemistry", "Haematology", NA, NA)
  )
  expect_identical(lookup("m2", "manager.uid", "uid"), "u2")
  expect_length(seen, 1)
  expect_identical(
    seen[[1]],
    list(type = "department", complete = TRUE, children = TRUE, profile = "lab")
  )
})

test_that("the first matching record wins", {
  local_mocked_bindings(senaite_get = function(...) {
    c(departments, list(list(uid = "u3", title = "Chemistry", department_id = "CHEM2",
                             manager = list(uid = "m3"))))
  })
  lookup <- senaite_lookup("department", verbose = FALSE)
  expect_identical(lookup("Chemistry", "title", "uid"), "u2")
})

test_that("field names are checked when the lookup is used", {
  local_mocked_bindings(senaite_get = function(...) departments)
  lookup <- senaite_lookup("department", verbose = FALSE)
  expect_error(lookup("x", from = "Title", to = "uid"), "`from` must be one of: uid, title")
  expect_error(lookup("x", from = "title", to = c("uid", "title")), "`to` must be one of")
})

test_that("the available fields are listed when verbose", {
  local_mocked_bindings(senaite_get = function(...) departments)
  expect_message(senaite_lookup("department", verbose = TRUE), "Lookup fields: uid, title")
})

test_that("endpoints without records cannot be used for lookups", {
  response <- NULL
  local_mocked_bindings(senaite_get = function(...) response)
  expect_error(senaite_lookup("version", verbose = FALSE), "did not return a collection")
  response <- list()
  expect_error(senaite_lookup("client", verbose = FALSE), "No records available")
})