# The request layer (senaite_request) uses httr2. These tests mock httr2
# responses with httr2::local_mocked_responses() and exercise the two internal
# adapters, senaite_get_json() and senaite_post_json().

test_that("senaite_get_json() builds the URL and parses the JSON body", {
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req$url
    httr2::response_json(body = list(count = 1, items = list(list(uid = "a"))))
  })

  out <- senaite_get_json("client", fake_auth(), list(review_state = "active"))
  expect_identical(
    seen,
    "https://lims.example.org/senaite/@@API/senaite/v1/client?review_state=active"
  )
  expect_identical(out, list(count = 1L, items = list(list(uid = "a"))))
})

test_that("senaite_get_json() refuses redirects", {
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 302))
  expect_error(senaite_get_json("client", fake_auth()), "redirect \\(HTTP 302\\)",
               class = "sen8r_http_error")
})

test_that("senaite_get_json() turns HTTP errors into classed R errors", {
  httr2::local_mocked_responses(function(req)
    httr2::response_json(status_code = 404, body = list(message = "Not Found")))
  expect_error(senaite_get_json("preservation", fake_auth()), "HTTP 404",
               class = "sen8r_not_found")
})

test_that("senaite_get_json() recognises an HTML login page", {
  httr2::local_mocked_responses(function(req) httr2::response(
    status_code = 200, body = charToRaw("<html><body>Log in</body></html>"),
    headers = list(`Content-Type` = "text/html")))
  expect_error(senaite_get_json("client", fake_auth()), "login page",
               class = "sen8r_auth_error")
})

test_that("a 401 is an auth error carrying SENAITE's message", {
  httr2::local_mocked_responses(function(req)
    httr2::response_json(status_code = 401, body = list(message = "Unauthorized")))
  expect_error(senaite_get_json("client", fake_auth()), "Unauthorized",
               class = "sen8r_auth_error")
})

test_that("senaite_post_json() sends JSON and returns the parsed reply", {
  sent <- NULL
  httr2::local_mocked_responses(function(req) {
    sent <<- req
    httr2::response_json(body = list(count = 1, items = list(list(uid = "u1"))))
  })
  payload <- list(portal_type = "Method", title = "D\u00e9faut", flag = TRUE,
                  number = 1.5, values = list("a", "b"))

  out <- senaite_post_json("create", fake_auth(), payload)
  expect_identical(sent$url, "https://lims.example.org/senaite/@@API/senaite/v1/create")
  expect_true(sent$body$type %in% c("raw", "string"))
  sent_text <- if (is.raw(sent$body$data)) rawToChar(sent$body$data) else sent$body$data
  expect_identical(jsonlite::fromJSON(sent_text, simplifyVector = FALSE), payload)
  expect_identical(out$items[[1]]$uid, "u1")
})

test_that("senaite_post_json() can send a URL-encoded form", {
  sent <- NULL
  httr2::local_mocked_responses(function(req) {
    sent <<- req
    httr2::response_json(body = list(count = 1, items = list(list(uid = "u1"))))
  })
  payload <- list(portal_type = "Department", title = "Haematology")

  senaite_post_json("create", fake_auth(), payload, encoding = "form")
  expect_identical(sent$body$type, "form")
  expect_identical(lapply(sent$body$data, unclass), payload)
})

test_that("whole doubles keep a decimal in the JSON body", {
  sent <- NULL
  httr2::local_mocked_responses(function(req) {
    sent <<- req
    httr2::response_json(body = list(ok = TRUE))
  })
  senaite_post_json("create", fake_auth(),
                    list(sort_key = 5, title = "x", ratio = 2.5))
  body <- if (is.raw(sent$body$data)) rawToChar(sent$body$data) else sent$body$data
  expect_match(body, '"sort_key":5\\.0')
  expect_match(body, '"ratio":2\\.5')
})

test_that("senaite_post_json() reports SENAITE's error text", {
  httr2::local_mocked_responses(function(req)
    httr2::response_json(status_code = 400,
                         body = list(success = FALSE, message = "Title is required")))
  expect_error(
    senaite_post_json("create", fake_auth(), list(portal_type = "Method")),
    "SENAITE create failed \\(HTTP 400\\)\\.\n.*Title is required",
    class = "sen8r_http_error"
  )
})

test_that("senaite_post_json() handles empty response bodies", {
  status <- 500L
  httr2::local_mocked_responses(function(req) httr2::response(status_code = status))
  expect_error(
    senaite_post_json("create", fake_auth(), list(portal_type = "Method")),
    "no error body"
  )

  status <- 200L
  expect_null(senaite_post_json("create", fake_auth(), list(portal_type = "Method")))
})

test_that("senaite_post_json() refuses redirects and recognises HTML replies", {
  status <- 302L
  body <- ""
  httr2::local_mocked_responses(function(req)
    httr2::response(status_code = status, body = charToRaw(body)))
  expect_error(
    senaite_post_json("create", fake_auth(), list(portal_type = "Method")),
    "redirect \\(HTTP 302\\)"
  )

  status <- 200L
  body <- "<html>Log in</html>"
  expect_error(
    senaite_post_json("create", fake_auth(), list(portal_type = "Method")),
    "login page", class = "sen8r_auth_error"
  )
})

test_that("GET retries on a 5xx and then succeeds", {
  withr::local_options(sen8r.retry_backoff = function(i) 0)
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    if (calls < 3L) {
      httr2::response_json(status_code = 503, body = list(message = "busy"))
    } else {
      httr2::response_json(body = list(ok = TRUE))
    }
  })
  out <- senaite_get_json("client", fake_auth())
  expect_identical(calls, 3L)
  expect_true(out$ok)
})

test_that("POST is never retried", {
  withr::local_options(sen8r.retry_backoff = function(i) 0)
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    httr2::response_json(status_code = 503, body = list(message = "busy"))
  })
  expect_error(senaite_post_json("create", fake_auth(), list(portal_type = "Method")),
               "HTTP 503")
  expect_identical(calls, 1L)
})