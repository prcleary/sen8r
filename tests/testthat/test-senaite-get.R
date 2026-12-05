test_that("arguments are checked before any request", {
  local_fake_senaite()
  expect_error(senaite_get("https://lims.example.org/x"), "not a URL")
  expect_error(senaite_get(c("a", "b")), "single endpoint name")
  expect_error(senaite_get("client", query = "x"), "named list")
  expect_error(senaite_get("client", query = list("x")), "unique, non-empty name")
  expect_error(senaite_get("client", query = list(limit = 5)), "Use `page_size`")
  expect_error(senaite_get("client", query = list(b_start = 5)), "Use `page_size`")
  for (ps in list(0, 1.5, NA, "10", c(1, 2), Inf)) {
    expect_error(senaite_get("client", page_size = ps), "positive whole number")
  }
  expect_error(senaite_get("client", verbose = NA), "must be TRUE or FALSE")
  expect_error(senaite_get("client", complete = NA), "must be TRUE or FALSE")
})

test_that("an empty collection returns an empty list", {
  local_fake_senaite(get = function(path, query) collection_response(list(), pages = 0L))
  expect_identical(senaite_get("client", verbose = FALSE), list())
})

test_that("every page is fetched in order, sorted, and joined", {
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

  out <- senaite_get("client", query = list(review_state = "active"),
                     page_size = 2, verbose = FALSE, profile = "lab")
  expect_identical(vapply(out, `[[`, "", "uid"), c("a", "b", "c", "d", "e"))
  expect_identical(log$profiles, "lab")
  expect_length(log$get, 3)
  expect_identical(
    log$get[[1]]$query,
    list(review_state = "active", sort_on = "created", limit = 2)
  )
  expect_identical(log$get[[2]]$query$b_start, 2)
  expect_identical(log$get[[3]]$query$b_start, 4)
})

test_that("duplicate UIDs across pages are removed", {
  log <- local_fake_senaite(get = function(path, query) {
    if (is.null(query$b_start)) {
      collection_response(list(list(uid = "a"), list(uid = "b")), pages = 2L, count = 3L)
    } else {
      collection_response(list(list(uid = "b"), list(uid = "c")), page = 2L, pages = 2L, count = 3L)
    }
  })
  out <- senaite_get("client", page_size = 2, verbose = FALSE)
  expect_identical(vapply(out, `[[`, "", "uid"), c("a", "b", "c"))
})

test_that("records keep their nested structure", {
  record <- list(uid = "a", manager = list(uid = "m"), tags = list("x", "y"))
  local_fake_senaite(get = function(path, query) collection_response(list(record)))
  expect_identical(senaite_get("department", verbose = FALSE), list(record))
})

test_that("complete and children are passed as query flags", {
  log <- local_fake_senaite(get = function(path, query)
    collection_response(list(list(uid = "a"))))
  senaite_get("department", complete = TRUE, children = TRUE, verbose = FALSE)
  expect_identical(log$get[[1]]$query$complete, "yes")
  expect_identical(log$get[[1]]$query$children, "yes")
})

test_that("a non-collection response is an error", {
  local_fake_senaite(get = function(path, query) list(version = "2.6.0"))
  expect_error(senaite_get("version", verbose = FALSE), "did not return a collection")
})

test_that("malformed collection responses are errors", {
  local_fake_senaite(get = function(path, query) list(pages = "x", items = list()))
  expect_error(senaite_get("client", verbose = FALSE), "invalid 'pages'")
  local_fake_senaite(get = function(path, query) list(pages = 1, items = "x"))
  expect_error(senaite_get("client", verbose = FALSE), "did not contain an 'items' list")
})

test_that("flatten returns a data.table", {
  local_fake_senaite(get = function(path, query)
    collection_response(list(list(uid = "a", title = "North"))))
  out <- senaite_get("client", flatten = TRUE, verbose = FALSE)
  expect_s3_class(out, "data.table")
  expect_identical(out$title, "North")
})

test_that("progress is reported when verbose", {
  local_fake_senaite(get = function(path, query) collection_response(list(list(uid = "a"))))
  expect_message(senaite_get("client", verbose = TRUE), "Downloading client: page 1")
})