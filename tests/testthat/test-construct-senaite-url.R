base <- "https://lims.example.org/senaite"
api <- paste0(base, "/@@API/senaite/v1/")

test_that("endpoints are added under the API path of the instance", {
  expect_identical(
    construct_senaite_url("client", base_url = base),
    paste0(api, "client")
  )
  # A leading slash and a trailing slash on the instance URL are tolerated.
  expect_identical(
    construct_senaite_url("/analysisrequest/AR-0001", base_url = paste0(base, "/")),
    paste0(api, "analysisrequest/AR-0001")
  )
})

test_that("each query component is URL-encoded separately", {
  url <- construct_senaite_url(
    "client",
    params = list(q = "a&b=c d", limit = 50, complete = TRUE),
    base_url = base
  )
  expect_identical(url, paste0(api, "client?q=a%26b%3Dc%20d&limit=50&complete=TRUE"))

  # Values are treated as plain strings, so an encoded value is encoded again.
  expect_identical(
    construct_senaite_url("client", params = list(q = "50%"), base_url = base),
    paste0(api, "client?q=50%25")
  )
  expect_identical(
    construct_senaite_url("client", params = list("\u00e9" = "\u00fc"), base_url = base),
    paste0(api, "client?%C3%A9=%C3%BC")
  )
})

test_that("an empty parameter list adds no query string", {
  expect_identical(
    construct_senaite_url("client", params = list(), base_url = base),
    paste0(api, "client")
  )
})

test_that("the endpoint must be a relative API path", {
  for (endpoint in c("https://evil.example.org/x", "client?limit=1", "//host",
                     "../secret", "client/../../x", "a b", "")) {
    expect_error(
      construct_senaite_url(endpoint, base_url = base),
      "relative API path",
      info = endpoint
    )
  }
  expect_error(construct_senaite_url(NA_character_, base_url = base), "relative API path")
  expect_error(construct_senaite_url(c("a", "b"), base_url = base), "relative API path")
})

test_that("the instance URL is required and checked", {
  expect_error(construct_senaite_url("client"), "Supply `base_url` explicitly")
  expect_error(construct_senaite_url("client", base_url = "lims.example.org"), "full http")
  # HTTP is allowed here; the profile's opt-in is checked elsewhere.
  expect_identical(
    construct_senaite_url("client", base_url = "http://192.168.1.10:8080/senaite"),
    "http://192.168.1.10:8080/senaite/@@API/senaite/v1/client"
  )
})

test_that("query parameters must be named, non-missing atomic values", {
  expect_error(
    construct_senaite_url("client", params = "x", base_url = base),
    "named list"
  )
  expect_error(
    construct_senaite_url("client", params = data.frame(a = 1), base_url = base),
    "named list"
  )
  expect_error(
    construct_senaite_url("client", params = list("x"), base_url = base),
    "unique, non-empty name"
  )
  expect_error(
    construct_senaite_url("client", params = list(a = 1, a = 2), base_url = base),
    "unique, non-empty name"
  )
  for (value in list(NA, list("a"), NULL, character())) {
    expect_error(
      construct_senaite_url("client", params = list(a = value), base_url = base),
      "non-missing character"
    )
  }
})

test_that("a vector query value becomes repeated keys", {
  expect_identical(
    construct_senaite_url("client", params = list(review_state = c("a", "b")),
                          base_url = base),
    paste0(api, "client?review_state=a&review_state=b")
  )
  expect_identical(
    construct_senaite_url("client", params = list(n = c(1, 2)), base_url = base),
    paste0(api, "client?n=1&n=2")
  )
})
