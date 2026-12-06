contact_uid <- "c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0"
contacts_path <- "/senaite/bika_setup/bika_labcontacts"

# A fake lab contacts folder that saves the posted fields. `tamper` can
# change the saved record to simulate a field that SENAITE did not store.
labcontact_server <- function(tamper = identity, uid = contact_uid) {
  state <- new.env(parent = emptyenv())
  list(
    post = function(path, body, encoding) {
      saved <- body[setdiff(names(body), c("portal_type", "parent_path"))]
      saved$uid <- contact_uid
      state$saved <- tamper(saved)
      list(count = 1L, items = list(list(uid = uid)))
    },
    get = function(path, query) state$saved
  )
}

test_that("contact fields are posted as a form using SENAITE's field names", {
  srv <- labcontact_server()
  log <- local_fake_senaite(get = srv$get, post = srv$post)

  out <- senaite_create_lab_contact(" Ada ", "Lovelace", profile = "lab",
                           email_address = "ada@example.org", middle_initial = "A",
                           job_title = "Analyst")
  expect_identical(out$items[[1]]$uid, contact_uid)
  expect_identical(
    log$post[[1]],
    list(path = "create",
         body = list(portal_type = "LabContact", parent_path = contacts_path,
                     Firstname = "Ada", Surname = "Lovelace", JobTitle = "Analyst",
                     EmailAddress = "ada@example.org", Middleinitial = "A"),
         encoding = "form")
  )
  expect_identical(log$get[[1]], list(path = contact_uid, query = list(complete = "yes")))
})

test_that("addresses switch the request to JSON", {
  srv <- labcontact_server()
  log <- local_fake_senaite(get = srv$get, post = srv$post)

  senaite_create_lab_contact("Ada", "Lovelace",
                    physical_address = list(city = " York ", zip = "01234"),
                    postal_address = list(address = "PO Box 1"))
  expect_identical(log$post[[1]]$encoding, "json")
  expect_identical(log$post[[1]]$body$PhysicalAddress, list(city = "York", zip = "01234"))
  expect_identical(log$post[[1]]$body$PostalAddress, list(address = "PO Box 1"))
})

test_that("a field that does not read back is reported, not reposted", {
  srv <- labcontact_server(tamper = function(x) {
    x$Surname <- "Byron"
    x
  })
  log <- local_fake_senaite(get = srv$get, post = srv$post)

  expect_error(senaite_create_lab_contact("Ada", "Lovelace"), "did not read back exactly as submitted: Surname")
  expect_length(log$post, 1)
})

test_that("an address component that does not read back is reported", {
  srv <- labcontact_server(tamper = function(x) {
    x$PhysicalAddress$zip <- "1234"
    x
  })
  local_fake_senaite(get = srv$get, post = srv$post)

  expect_error(
    senaite_create_lab_contact("Ada", "Lovelace", physical_address = list(zip = "01234")),
    "address components did not read back exactly as submitted: PhysicalAddress\\$zip"
  )
})

test_that("a create response without a UID, or a failed read-back, is an error", {
  srv <- labcontact_server(uid = NULL)
  local_fake_senaite(get = srv$get, post = srv$post)
  expect_error(senaite_create_lab_contact("Ada", "Lovelace"), "without one lab contact UID")

  srv <- labcontact_server()
  local_fake_senaite(get = function(path, query) stop("Timeout"), post = srv$post)
  expect_error(senaite_create_lab_contact("Ada", "Lovelace"), "read-back failed: Timeout. Do not repost")
})

test_that("inputs are checked before any request", {
  log <- local_fake_senaite()
  expect_error(senaite_create_lab_contact("", "Lovelace"), "`firstname` must be one non-empty string")
  expect_error(senaite_create_lab_contact("Ada", NA_character_), "`surname`")
  expect_error(senaite_create_lab_contact("Ada", "Lovelace", job_title = 1), "`JobTitle`")
  expect_error(senaite_create_lab_contact("Ada", "Lovelace", parent_path = ""), "`parent_path`")
  expect_error(
    senaite_create_lab_contact("Ada", "Lovelace", physical_address = list(town = "York")),
    "chosen from: address, city, district, state, zip, country"
  )
  expect_error(senaite_create_lab_contact("Ada", "Lovelace", postal_address = list()), "`postal_address`")
  expect_error(
    senaite_create_lab_contact("Ada", "Lovelace", physical_address = list(zip = 1234)),
    "`physical_address\\$zip`"
  )
  expect_length(log$post, 0)
})

test_that("creating a lab contact clears the reference cache", {
  state <- new.env(parent = emptyenv())
  state$contacts <- list()
  post <- function(path, body, encoding) {
    saved <- body[setdiff(names(body), c("portal_type", "parent_path"))]
    saved$uid <- contact_uid
    state$contacts <- list(saved)
    list(count = 1L, items = list(list(uid = contact_uid)))
  }
  get <- function(path, query) {
    if (path == "labcontact") return(collection_response(state$contacts))
    if (path == contact_uid) return(state$contacts[[1L]])
    collection_response(list())
  }
  local_fake_senaite(get = get, post = post)
  # Cache an empty lab-contact collection first.
  expect_length(cached_records("labcontact", "default"), 0L)
  senaite_create_lab_contact("Ada", "Lovelace", email_address = "ada@example.org")
  uid <- resolve_ref("ada@example.org",
                     field("contact", "Username", kind = "ref",
                           to = "labcontact", match = "email_address"),
                     "default")
  expect_identical(uid, contact_uid)
})
