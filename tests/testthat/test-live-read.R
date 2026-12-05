# Read-only checks against a real instance. See helper-live.R.

test_that("a live instance answers read requests", {
  profile <- skip_if_no_live_senaite()

  version <- senaite_version(profile = profile)
  expect_match(version$version, "^[0-9]+\\.[0-9]+")

  departments <- senaite_get("department", complete = TRUE,
                             verbose = FALSE, profile = profile)
  expect_type(departments, "list")
  if (length(departments)) {
    expect_s3_class(senaite_flatten(departments), "data.table")
    record <- senaite_get_record(departments[[1]]$uid, profile = profile)
    expect_identical(record$uid, departments[[1]]$uid)
  }

  indexes <- senaite_catalog_indexes("senaite_catalog_sample", profile = profile)
  expect_true(all(c("UID", "created", "modified") %in% indexes))
})