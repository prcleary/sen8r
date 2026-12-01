endpoint_wrappers <- function() {
  exports <- getNamespaceExports("sen8r")
  sort(setdiff(grep("^get_", exports, value = TRUE),
               c("get_senaite_data", "get_senaite_record", "get_version")))
}

test_that("each endpoint wrapper queries its own endpoint", {
  seen <- NULL
  local_mocked_bindings(get_senaite_data = function(endpoint, params, limit, verbose, profile) {
    seen <<- list(endpoint = endpoint, params = params, limit = limit,
                  verbose = verbose, profile = profile)
    list()
  })

  wrappers <- endpoint_wrappers()
  expect_length(wrappers, 115)
  for (name in wrappers) {
    fn <- get(name, envir = asNamespace("sen8r"))
    fn(params = list(a = "b"), limit = 7, verbose = FALSE, profile = "lab")
    expect_identical(
      seen,
      list(endpoint = sub("^get_", "", name), params = list(a = "b"), limit = 7,
           verbose = FALSE, profile = "lab"),
      info = name
    )
  }
})

test_that("endpoint wrappers share the defaults of get_senaite_data()", {
  expected <- formals(function(params = list(), limit = 100, verbose = TRUE,
                               profile = "default") NULL)
  for (name in endpoint_wrappers()) {
    expect_identical(formals(get(name, envir = asNamespace("sen8r"))), expected, info = name)
  }
})
