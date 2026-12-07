test_that("senaite_types lists writable and read-only types", {
  dt <- senaite_types()
  expect_s3_class(dt, "data.table")
  expect_true(all(c("type", "portal_type", "plural", "writable", "sheet", "key") %in% names(dt)))
  expect_true("department" %in% dt$type)
  expect_true("analysisrequest" %in% dt$type)
  expect_true(dt[writable == TRUE, all(!is.na(sheet))])
  w <- senaite_types(writable_only = TRUE)
  expect_true(all(w$writable))
  expect_false("analysisrequest" %in% w$type)
})

test_that("senaite_types follows the creation order for writable types", {
  w <- senaite_types(writable_only = TRUE)
  order <- senaite_creation_order()
  expect_identical(w$type, order)
})

test_that("senaite_fields describes a writable type's fields", {
  dt <- senaite_fields("department")
  expect_s3_class(dt, "data.table")
  expect_true(all(c("column", "write", "kind", "required", "updatable", "to", "match") %in% names(dt)))
  expect_true("department_id" %in% dt$column)
  mgr <- dt[column == "manager"]
  expect_identical(mgr$kind, "ref")
  expect_identical(mgr$to, "labcontact")
  expect_true(mgr$required)
  # The natural key is not updatable.
  expect_false(dt[column == "department_id"]$updatable)
})

test_that("senaite_fields accepts aliases and includes child fields", {
  expect_identical(senaite_fields("Department")$column, senaite_fields("department")$column)
  svc <- senaite_fields("analysisservice")
  expect_true("result_options" %in% svc$column)
  expect_true(any(svc$child_sheet == "ResultOptions", na.rm = TRUE))
})

test_that("senaite_fields returns an empty table for a read-only type", {
  dt <- senaite_fields("analysisrequest")
  expect_identical(nrow(dt), 0L)
  expect_true("column" %in% names(dt))
})
