records <- list(
  list(uid = "a", title = "North", count = 2L,
       location = list(latitude = 51.5), tags = list("urgent", "repeat")),
  list(uid = "b", title = "South", count = NULL, tags = list())
)

test_that("nested objects become dotted columns; arrays stay in list-columns", {
  out <- flatten_senaite_output(records)
  expect_s3_class(out, "data.table")
  expect_identical(names(out), c("uid", "title", "count", "location.latitude", "tags"))
  expect_identical(out$uid, c("a", "b"))
  expect_identical(out$count, c(2L, NA))
  expect_identical(out$location.latitude, c(51.5, NA))
  expect_identical(out$tags, list(list("urgent", "repeat"), list()))
})

test_that("collapse joins arrays of simple values into text", {
  out <- flatten_senaite_output(records, collapse = "; ")
  expect_identical(out$tags, c("urgent; repeat", ""))
})

test_that("arrays of objects or with nulls are never collapsed", {
  x <- list(list(uid = "a", results = list(list(k = 1), list(k = 2)),
                 codes = list("x", NULL)))
  out <- flatten_senaite_output(x, collapse = ",")
  expect_identical(out$results, list(list(list(k = 1), list(k = 2))))
  expect_identical(out$codes, list(list("x", NULL)))
})

test_that("column types follow the values", {
  # Integers and doubles share a numeric column.
  expect_identical(
    flatten_senaite_output(list(list(x = 1L), list(x = 2.5)))$x,
    c(1, 2.5)
  )
  # Other mixtures stay as they are, in a list-column.
  expect_identical(
    flatten_senaite_output(list(list(x = 1L), list(x = "a")))$x,
    list(1L, "a")
  )
  # A field that is null in every record is logical NA.
  expect_identical(
    flatten_senaite_output(list(list(uid = "a", x = NULL), list(uid = "b", x = NULL)))$x,
    c(NA, NA)
  )
  # Missing text values are NA_character_.
  expect_identical(
    flatten_senaite_output(list(list(uid = "a", t = "x"), list(uid = "b")))$t,
    c("x", NA)
  )
})

test_that("columns appear in order of first appearance", {
  out <- flatten_senaite_output(list(list(b = 1), list(a = 2, b = 3)))
  expect_identical(names(out), c("b", "a"))
  expect_identical(out$a, c(NA, 2))
})

test_that("an empty collection gives an empty data.table", {
  out <- flatten_senaite_output(list())
  expect_s3_class(out, "data.table")
  expect_identical(dim(out), c(0L, 0L))
})

test_that("input that is not a collection of named records is rejected", {
  expect_error(flatten_senaite_output(NULL), "must be a list")
  expect_error(flatten_senaite_output("a"), "must be a list")
  expect_error(flatten_senaite_output(data.frame(a = 1)), "must be a list")
  expect_error(flatten_senaite_output(list(1)), "Record 1 must be a named list")
  expect_error(flatten_senaite_output(list(list(uid = "a"), list(1, 2))), "Record 2 must be a named list")
  expect_error(flatten_senaite_output(list(list())), "no named fields")
  expect_error(flatten_senaite_output(list(list(a.b = 1))), "free of literal dots")
  expect_error(flatten_senaite_output(records, collapse = c(",", ";")), "`collapse`")
  expect_error(flatten_senaite_output(records, collapse = 1), "`collapse`")
})

test_that("real API records flatten to one row each", {
  departments <- read_fixture("department-collection.json")$items
  out <- flatten_senaite_output(departments)
  expect_identical(nrow(out), length(departments))
  expect_true(all(c("uid", "title", "department_id", "manager.uid") %in% names(out)))
  expect_type(out$uid, "character")
  expect_false(anyNA(out$manager.uid))
})
