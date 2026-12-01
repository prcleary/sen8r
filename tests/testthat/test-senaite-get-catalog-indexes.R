test_that("index names are read from a catalog's metadata", {
  response <- list(indexes = list(UID = "FieldIndex", created = "DateIndex"))
  log <- local_fake_senaite(get = function(path, query) response)

  expect_identical(senaite_get_catalog_indexes("senaite_catalog_client", profile = "lab"),
                   c("UID", "created"))
  expect_identical(log$get[[1]], list(path = "catalogs/senaite_catalog_client", query = list()))
  expect_identical(log$profiles, "lab")

  response <- list(indexes = list("UID", "created"))
  expect_identical(senaite_get_catalog_indexes("x"), c("UID", "created"))

  response <- list(indexes = list())
  expect_identical(senaite_get_catalog_indexes("x"), character())
})

test_that("a real catalog response lists its indexes", {
  response <- read_fixture("catalog-sample.json")
  local_fake_senaite(get = function(path, query) response)

  indexes <- senaite_get_catalog_indexes("senaite_catalog_sample")
  expect_type(indexes, "character")
  expect_true(all(c("UID", "created", "modified", "review_state") %in% indexes))
})

test_that("unexpected responses are errors", {
  response <- list(portal_types = list("Client"))
  local_fake_senaite(get = function(path, query) response)
  expect_error(senaite_get_catalog_indexes("x"), "No top-level `indexes` field.*portal_types")

  response <- list(indexes = "UID")
  expect_error(senaite_get_catalog_indexes("x"), "Unrecognized `indexes` format")
})

test_that("the catalog ID is checked before any request", {
  local_fake_senaite()
  for (bad in list("catalogs/x", "../x", "", NA_character_, c("a", "b"), 1)) {
    expect_error(senaite_get_catalog_indexes(bad), "single catalog ID")
  }
})
