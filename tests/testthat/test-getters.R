test_that("each generated getter queries its own registry type", {
  seen <- NULL
  local_mocked_bindings(senaite_get = function(type, query, complete, children,
                                               page_size, flatten, profile, verbose) {
    seen <<- list(type = type, query = query, page_size = page_size, profile = profile)
    list()
  })

  reg <- senaite_registry()
  exports <- getNamespaceExports("sen8r")
  getters <- sort(grep("^senaite_get_", exports, value = TRUE))
  getters <- setdiff(getters, "senaite_get_record")
  expect_length(getters, nrow(reg))

  for (i in seq_len(nrow(reg))) {
    name <- paste0("senaite_get_", reg$plural[i])
    expect_true(name %in% getters, info = name)
    fn <- get(name, envir = asNamespace("sen8r"))
    fn(query = list(a = "b"), page_size = 7, verbose = FALSE, profile = "lab")
    expect_identical(seen$type, reg$type[i], info = name)
    expect_identical(seen$query, list(a = "b"), info = name)
    expect_identical(seen$page_size, 7, info = name)
    expect_identical(seen$profile, "lab", info = name)
  }
})

test_that("getters share the defaults of senaite_get()", {
  expected <- formals(senaite_get)[c("query", "complete", "children", "page_size",
                                     "flatten", "profile", "verbose")]
  reg <- senaite_registry()
  for (i in seq_len(nrow(reg))) {
    name <- paste0("senaite_get_", reg$plural[i])
    f <- formals(get(name, envir = asNamespace("sen8r")))
    expect_identical(f[names(expected)], expected, info = name)
  }
})