# The internal request functions use httr. These tests replace httr::GET()
# and httr::POST() with fakes that return canned responses.

test_that("senaite_get_json() builds the URL and parses the JSON body", {
  seen <- NULL
  local_mocked_bindings(
    GET = function(url, ...) {
      seen <<- url
      fake_httr_response(200, '{"count": 1, "items": [{"uid": "a"}]}')
    },
    .package = "httr"
  )

  out <- senaite_get_json("client", fake_auth(), list(review_state = "active"))
  expect_identical(
    seen,
    "https://lims.example.org/senaite/@@API/senaite/v1/client?review_state=active"
  )
  expect_identical(out, list(count = 1L, items = list(list(uid = "a"))))
})

test_that("senaite_get_json() refuses redirects", {
  local_mocked_bindings(
    GET = function(url, ...) fake_httr_response(302),
    .package = "httr"
  )
  expect_error(senaite_get_json("client", fake_auth()), "redirect \\(HTTP 302\\)")
})

test_that("senaite_get_json() turns HTTP errors into R errors", {
  local_mocked_bindings(
    GET = function(url, ...) fake_httr_response(404, '{"message": "Not Found"}'),
    .package = "httr"
  )
  expect_error(senaite_get_json("preservation", fake_auth()), "HTTP 404")
})

test_that("senaite_get_json() fails on a page that is not JSON", {
  local_mocked_bindings(
    GET = function(url, ...) {
      fake_httr_response(200, "<html><body>Log in</body></html>",
                         content_type = "text/html")
    },
    .package = "httr"
  )
  expect_error(senaite_get_json("client", fake_auth()))
})

test_that("senaite_post_json() sends JSON and returns the parsed reply", {
  sent <- NULL
  local_mocked_bindings(
    POST = function(url, ..., body = NULL, encode = NULL) {
      sent <<- list(url = url, body = body, encode = encode)
      fake_httr_response(200, '{"count": 1, "items": [{"uid": "u1"}]}')
    },
    .package = "httr"
  )
  payload <- list(portal_type = "Method", title = "D\u00e9faut", flag = TRUE,
                  number = 1.5, values = list("a", "b"))

  out <- senaite_post_json("create", fake_auth(), payload)
  expect_identical(sent$url, "https://lims.example.org/senaite/@@API/senaite/v1/create")
  expect_null(sent$encode)
  expect_identical(
    jsonlite::fromJSON(rawToChar(sent$body), simplifyVector = FALSE),
    payload
  )
  expect_identical(out$items[[1]]$uid, "u1")
})

test_that("senaite_post_json() can send a URL-encoded form", {
  sent <- NULL
  local_mocked_bindings(
    POST = function(url, ..., body = NULL, encode = NULL) {
      sent <<- list(body = body, encode = encode)
      fake_httr_response(200, '{"count": 1, "items": [{"uid": "u1"}]}')
    },
    .package = "httr"
  )
  payload <- list(portal_type = "Department", title = "Haematology")

  senaite_post_json("create", fake_auth(), payload, encoding = "form")
  expect_identical(sent, list(body = payload, encode = "form"))
})

test_that("senaite_post_json() reports SENAITE's error text", {
  local_mocked_bindings(
    POST = function(url, ...) {
      fake_httr_response(400, '{"success": false, "message": "Title is required"}')
    },
    .package = "httr"
  )
  expect_error(
    senaite_post_json("create", fake_auth(), list(portal_type = "Method")),
    "SENAITE create failed \\(HTTP 400\\)\\.\n.*Title is required"
  )
})

test_that("senaite_post_json() handles empty response bodies", {
  status <- 500L
  local_mocked_bindings(
    POST = function(url, ...) fake_httr_response(status, ""),
    .package = "httr"
  )
  expect_error(
    senaite_post_json("create", fake_auth(), list(portal_type = "Method")),
    "no error body"
  )

  status <- 200L
  expect_null(senaite_post_json("create", fake_auth(), list(portal_type = "Method")))
})

test_that("senaite_post_json() refuses redirects and non-JSON replies", {
  status <- 302L
  body <- ""
  local_mocked_bindings(
    POST = function(url, ...) fake_httr_response(status, body),
    .package = "httr"
  )
  expect_error(
    senaite_post_json("create", fake_auth(), list(portal_type = "Method")),
    "redirect \\(HTTP 302\\)"
  )

  status <- 200L
  body <- "<html>Log in</html>"
  expect_error(
    senaite_post_json("create", fake_auth(), list(portal_type = "Method")),
    "was not JSON"
  )
})
