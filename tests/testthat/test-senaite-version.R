test_that("the version route is read", {
  log <- local_fake_senaite(get = function(path, query) read_fixture("version.json"))
  version <- senaite_version(profile = "lab")
  expect_identical(version$version, "2.6.0")
  expect_identical(log$get[[1]], list(path = "version", query = list()))
  expect_identical(log$profiles, "lab")
})
