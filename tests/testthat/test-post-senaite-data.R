body <- list(portal_type = "Method", parent_path = "/senaite/methods", title = "Default method")

test_that("post_senaite_data() sends the payload to the create route", {
  log <- local_fake_senaite(post = function(path, body, encoding) create_response("u1"))

  out <- post_senaite_data(body, profile = "lab")
  expect_identical(out$items[[1]]$uid, "u1")
  expect_identical(log$post[[1]], list(path = "create", body = body, encoding = "json"))
  expect_identical(log$profiles, "lab")

  post_senaite_data(body, encoding = "form")
  expect_identical(log$post[[2]]$encoding, "form")
})

test_that("post_senaite_data() rejects malformed payloads before any request", {
  log <- local_fake_senaite()
  expect_error(post_senaite_data(list()), "non-empty list")
  expect_error(post_senaite_data("x"), "non-empty list")
  expect_error(post_senaite_data(list("x")), "non-empty list")
  expect_error(post_senaite_data(list(a = 1, a = 2)), "unique, non-empty names")
  expect_error(post_senaite_data(data.frame(a = 1)), "non-empty list")
  expect_length(log$profiles, 0)
  expect_error(post_senaite_data(body, encoding = "xml"), "should be one of")
})

test_that("create_senaite_object() builds the payload and sends it as JSON", {
  log <- local_fake_senaite(post = function(path, body, encoding) create_response("u1"))

  out <- create_senaite_object("SamplePoint", "/senaite/setup/samplepoints",
                               fields = list(title = "Training"), profile = "lab")
  expect_identical(out, create_response("u1"))
  expect_identical(
    log$post[[1]],
    list(path = "create",
         body = list(portal_type = "SamplePoint",
                     parent_path = "/senaite/setup/samplepoints",
                     title = "Training"),
         encoding = "json")
  )
})
