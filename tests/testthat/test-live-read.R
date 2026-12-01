# Read-only checks against a real instance. See helper-live.R.

test_that("a live instance answers read requests", {
  profile <- skip_if_no_live_senaite()

  version <- get_version(profile = profile)
  expect_match(version$version, "^[0-9]+\\.[0-9]+")

  departments <- get_senaite_data("department", params = list(complete = "yes"),
                                  verbose = FALSE, profile = profile)
  expect_type(departments, "list")
  if (length(departments)) {
    expect_s3_class(flatten_senaite_output(departments), "data.table")
    record <- get_senaite_record(departments[[1]]$uid, profile = profile)
    expect_identical(record$uid, departments[[1]]$uid)
  }

  indexes <- senaite_get_catalog_indexes("senaite_catalog_sample", profile = profile)
  expect_true(all(c("UID", "created", "modified") %in% indexes))
})
