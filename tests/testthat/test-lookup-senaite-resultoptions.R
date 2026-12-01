opts <- list(
  list(ResultValue = "P", ResultText = "Positive"),
  list(ResultValue = "N", ResultText = "Negative")
)

test_that("coded results become labels, in selection order", {
  expect_identical(lookup_senaite_resultoptions('"P"', opts), "Positive")
  expect_identical(lookup_senaite_resultoptions('["N","P"]', opts), "Negative, Positive")
})

test_that("numeric codes match option values written as text or numbers", {
  numeric_opts <- list(
    list(ResultValue = 1, ResultText = "Low"),
    list(ResultValue = "2", ResultText = "High")
  )
  expect_identical(lookup_senaite_resultoptions("1", numeric_opts), "Low")
  expect_identical(lookup_senaite_resultoptions("[2, 1]", numeric_opts), "High, Low")
})

test_that("unknown codes are kept, with a warning", {
  expect_warning(
    out <- lookup_senaite_resultoptions('["X","P"]', opts),
    "Unknown result code\\(s\\): X"
  )
  expect_identical(out, "X, Positive")
})

test_that("results are returned unchanged when there are no options", {
  expect_identical(lookup_senaite_resultoptions("Not detected", list()), "Not detected")
  expect_identical(lookup_senaite_resultoptions("Not detected", NULL), "Not detected")
})

test_that("missing and empty selections give NA", {
  expect_identical(lookup_senaite_resultoptions(NA_character_, opts), NA_character_)
  expect_identical(lookup_senaite_resultoptions("null", opts), NA_character_)
  expect_identical(lookup_senaite_resultoptions("[]", opts), NA_character_)
})

test_that("malformed results and options are errors", {
  expect_error(lookup_senaite_resultoptions(1, opts), "single character string")
  expect_error(lookup_senaite_resultoptions(c("a", "b"), opts), "single character string")
  expect_error(lookup_senaite_resultoptions('{"a": 1}', opts), "JSON code or an array")
  expect_error(lookup_senaite_resultoptions("P", opts))
  expect_error(
    lookup_senaite_resultoptions('"P"', c(opts, list(list(ResultValue = "P", ResultText = "Again")))),
    "must be unique"
  )
  expect_error(
    lookup_senaite_resultoptions('"P"', list(list(ResultValue = "P"))),
    "`ResultText` label"
  )
  expect_error(
    lookup_senaite_resultoptions('"P"', list(list(ResultText = "Positive"))),
    "single `ResultValue`"
  )
})
