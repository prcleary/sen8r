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

test_that("an existing account's password is not returned as if it were set", {
  log <- local_fake_senaite(
    get = function(path, query) collection_response(list()),
    rest = function(method, url, body, encoding) {
      if (identical(method, "GET")) return(list(username = "paul"))
      NULL
    })
  r <- senaite_create_lab_user("paul", "Paul", "p@example.org", dry_run = FALSE)
  expect_false(r$created)
  expect_true(is.na(r$password))
  expect_false(any(vapply(log$rest, function(x)
    identical(x$method, "PATCH") && !is.null(x$body$password), logical(1))))
})

test_that("reset_password sets a new password on an existing account", {
  log <- local_fake_senaite(
    get = function(path, query) collection_response(list()),
    rest = function(method, url, body, encoding) {
      if (identical(method, "GET")) return(list(username = "paul"))
      NULL
    })
  r <- senaite_create_lab_user("paul", "Paul", "p@example.org",
                               reset_password = TRUE, dry_run = FALSE)
  expect_false(r$created)
  expect_false(is.na(r$password))
  patches <- Filter(function(x)
    identical(x$method, "PATCH") && grepl("/@users/paul$", x$url), log$rest)
  expect_length(patches, 1L)
  expect_identical(patches[[1L]]$body$password, r$password)
})

test_that("a new account returns its generated password", {
  local_fake_senaite(
    get = function(path, query) collection_response(list()),
    rest = function(method, url, body, encoding) {
      if (identical(method, "GET")) senaite_abort("sen8r_not_found", "no user", 404L)
      NULL
    })
  r <- senaite_create_lab_user("new", "New", "n@example.org", dry_run = FALSE)
  expect_true(r$created)
  expect_identical(nchar(r$password), 16L)
})

test_that("set_password plans by default and sends the supplied password", {
  log <- local_fake_senaite(
    get = function(path, query) collection_response(list()),
    rest = function(method, url, body, encoding) {
      if (identical(method, "GET")) return(list(username = "jdoe"))
      NULL
    })
  plan <- senaite_set_password("jdoe", "N3w-passw0rd!")
  expect_true(plan$dry_run)
  expect_false(plan$changed)
  expect_identical(plan$password, "N3w-passw0rd!")
  expect_false(any(vapply(log$rest, function(x) identical(x$method, "PATCH"),
                          logical(1))))

  done <- senaite_set_password("jdoe", "N3w-passw0rd!", dry_run = FALSE)
  expect_true(done$changed)
  patches <- Filter(function(x) identical(x$method, "PATCH"), log$rest)
  expect_length(patches, 1L)
  expect_match(patches[[1L]]$url, "/@users/jdoe$")
  expect_identical(patches[[1L]]$body$password, "N3w-passw0rd!")
})

test_that("set_password generates a strong password when none is given", {
  local_fake_senaite(
    get = function(path, query) collection_response(list()),
    rest = function(method, url, body, encoding) {
      if (identical(method, "GET")) return(list(username = "jdoe"))
      NULL
    })
  r <- senaite_set_password("jdoe")
  expect_true(nchar(r$password) >= 16L)
})

test_that("set_password refuses an unknown account", {
  local_fake_senaite(
    get = function(path, query) collection_response(list()),
    rest = function(method, url, body, encoding) NULL)
  expect_error(senaite_set_password("nobody", dry_run = FALSE),
               "No user account 'nobody' exists")
})

test_that("set_password validates its arguments", {
  expect_error(senaite_set_password(""), "non-empty string")
  expect_error(senaite_set_password("jdoe", password = ""),
               "NULL or a non-empty string")
})
