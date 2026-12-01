test_that("arguments are checked before any request", {
  local_fake_senaite()
  expect_error(get_senaite_data("https://lims.example.org/x"), "not a URL")
  expect_error(get_senaite_data(c("a", "b")), "single endpoint name")
  expect_error(get_senaite_data("client", params = "x"), "named list")
  expect_error(get_senaite_data("client", params = list("x")), "unique, non-empty name")
  expect_error(get_senaite_data("client", params = list(limit = 5)), "Use the `limit` argument")
  expect_error(get_senaite_data("client", params = list(b_start = 5)), "Use the `limit` argument")
  for (limit in list(0, 1.5, NA, "10", c(1, 2), Inf)) {
    expect_error(get_senaite_data("client", limit = limit), "positive whole number")
  }
  expect_error(get_senaite_data("client", verbose = NA), "`verbose`")
})

test_that("an empty collection returns an empty list", {
  local_fake_senaite(get = function(path, query) collection_response(list(), pages = 0L))
  expect_identical(get_senaite_data("client", verbose = FALSE), list())
})

test_that("every page is fetched in order and joined", {
  pages <- list(
    list(list(uid = "a"), list(uid = "b")),
    list(list(uid = "c"), list(uid = "d")),
    list(list(uid = "e"))
  )
  log <- local_fake_senaite(get = function(path, query) {
    start <- if (is.null(query$b_start)) 0 else query$b_start
    page <- start / query$limit + 1
    collection_response(pages[[page]], page = page, pages = 3L, count = 5L)
  })

  out <- get_senaite_data("client", params = list(review_state = "active"),
                          limit = 2, verbose = FALSE, profile = "lab")
  expect_identical(vapply(out, `[[`, "", "uid"), c("a", "b", "c", "d", "e"))
  expect_identical(log$profiles, "lab")
  expect_length(log$get, 3)
  expect_identical(
    log$get[[1]],
    list(path = "client", query = list(review_state = "active", limit = 2))
  )
  expect_identical(log$get[[2]]$query$b_start, 2)
  expect_identical(log$get[[3]]$query$b_start, 4)
})

test_that("records keep their nested structure", {
  record <- list(uid = "a", manager = list(uid = "m"), tags = list("x", "y"))
  local_fake_senaite(get = function(path, query) collection_response(list(record)))
  expect_identical(get_senaite_data("department", verbose = FALSE), list(record))
})

test_that("a response without a pages field returns NULL", {
  local_fake_senaite(get = function(path, query) list(version = "2.6.0"))
  expect_null(get_senaite_data("version", verbose = FALSE))
})

test_that("malformed collection responses are errors", {
  pages <- "x"
  local_fake_senaite(get = function(path, query) {
    list(pages = pages, items = list())
  })
  for (pages in list("x", -1, 1.5, c(1, 2))) {
    expect_error(get_senaite_data("client", verbose = FALSE), "invalid 'pages'")
  }

  pages <- 1
  local_fake_senaite(get = function(path, query) list(pages = 1, items = "x"))
  expect_error(get_senaite_data("client", verbose = FALSE), "did not contain an 'items' list")
})

test_that("progress is reported when verbose", {
  local_fake_senaite(get = function(path, query) collection_response(list(list(uid = "a"))))
  expect_message(get_senaite_data("client", verbose = TRUE), "Downloading client: page 1")
})
