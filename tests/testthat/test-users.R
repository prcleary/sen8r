test_that("a client contact can be linked to a user", {
  contact_uid <- paste(rep("e", 32), collapse = "")
  log <- local_fake_senaite(
    get = function(path, query) {
      if (path == "labcontact") return(collection_response(list()))
      if (path == "contact") {
        return(collection_response(list(list(
          uid = contact_uid, EmailAddress = "paul@clients.org", Username = ""))))
      }
      if (path == contact_uid) return(list(uid = contact_uid, Username = "paul"))
      collection_response(list())
    },
    rest = function(method, url, body, encoding) NULL,
    post = function(path, body, encoding) NULL)
  r <- senaite_create_lab_user("paul", "Paul Cleary", "paul@clients.org",
                               contact = "paul@clients.org", dry_run = FALSE)
  expect_identical(r$contact_uid, contact_uid)
  # The link is written on the client contact.
  expect_true(any(vapply(log$post, function(p)
    identical(p$path, paste0("update/", contact_uid)), logical(1))))
})

test_that("an unknown contact is reported across both contact types", {
  local_fake_senaite(
    get = function(path, query) collection_response(list()),
    rest = function(method, url, body, encoding) NULL)
  expect_error(senaite_create_lab_user("x", "X", "x@example.org",
                                       contact = "nobody@example.org",
                                       dry_run = TRUE),
               "No lab or client contact matches")
})
