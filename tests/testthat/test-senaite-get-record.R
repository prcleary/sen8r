uid <- "0123456789ABCDEF0123456789abcdef"

test_that("one record is requested by UID, with complete fields", {
  log <- local_fake_senaite(get = function(path, query) {
    list(uid = tolower(uid), title = "Chemistry")
  })

  record <- senaite_get_record(paste0(" ", uid, " "), profile = "lab")
  expect_identical(record, list(uid = tolower(uid), title = "Chemistry"))
  expect_identical(log$get[[1]], list(path = tolower(uid), query = list(complete = "yes")))
  expect_identical(log$profiles, "lab")
})

test_that("a response holding one item is unwrapped", {
  local_fake_senaite(get = function(path, query) {
    collection_response(list(list(uid = tolower(uid), title = "Chemistry")))
  })
  expect_identical(senaite_get_record(uid)$title, "Chemistry")
})

test_that("a real API response is returned as the record", {
  # SENAITE 2.6 returns the record itself for GET <uid>, not a collection.
  response <- read_fixture("labcontact-record.json")
  local_fake_senaite(get = function(path, query) response)

  record <- senaite_get_record(response$uid)
  expect_identical(record, response)
  expect_identical(record$portal_type, "LabContact")
  expect_identical(record$PhysicalAddress$country, "Pakistan")
})

test_that("missing, multiple or different records are errors", {
  response <- collection_response(list())
  local_fake_senaite(get = function(path, query) response)
  expect_error(senaite_get_record(uid), "No record was returned")

  response <- collection_response(list(list(uid = tolower(uid)), list(uid = tolower(uid))))
  expect_error(senaite_get_record(uid), "Expected one SENAITE record")

  response <- list(title = "No UID")
  expect_error(senaite_get_record(uid), "Response fields: title")

  response <- list(uid = "ffffffffffffffffffffffffffffffff")
  expect_error(senaite_get_record(uid), "different UID")
})

test_that("the UID is checked before any request", {
  local_fake_senaite()
  for (bad in list("abc", "https://lims.example.org/senaite/x", NA_character_,
                   c(uid, uid), 123, paste0(substr(uid, 1, 31), "g"))) {
    expect_error(senaite_get_record(bad), "`uid`")
  }
})
