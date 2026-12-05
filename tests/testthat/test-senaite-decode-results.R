opts <- list(
  list(ResultValue = "P", ResultText = "Positive"),
  list(ResultValue = "N", ResultText = "Negative")
)

test_that("coded results become labels, in selection order", {
  expect_identical(senaite_decode_results('"P"', opts), "Positive")
  expect_identical(senaite_decode_results('["N","P"]', opts), "Negative, Positive")
})

test_that("decoding is vectorised over results", {
  expect_identical(senaite_decode_results(c('"P"', '"N"'), opts),
                   c("Positive", "Negative"))
})

test_that("numeric codes match option values written as text or numbers", {
  numeric_opts <- list(
    list(ResultValue = 1, ResultText = "Low"),
    list(ResultValue = "2", ResultText = "High")
  )
  expect_identical(senaite_decode_results("1", numeric_opts), "Low")
  expect_identical(senaite_decode_results("[2, 1]", numeric_opts), "High, Low")
})

test_that("unknown codes are kept, with a warning", {
  expect_warning(
    out <- senaite_decode_results('["X","P"]', opts),
    "Unknown result code\\(s\\): X"
  )
  expect_identical(out, "X, Positive")
})

test_that("results are returned unchanged when there are no options", {
  expect_identical(senaite_decode_results("Not detected", list()), "Not detected")
  expect_identical(senaite_decode_results("Not detected", NULL), "Not detected")
})

test_that("missing and empty selections give NA", {
  expect_identical(senaite_decode_results(NA_character_, opts), NA_character_)
  expect_identical(senaite_decode_results("null", opts), NA_character_)
  expect_identical(senaite_decode_results("[]", opts), NA_character_)
})

test_that("malformed results and options are errors", {
  expect_error(senaite_decode_results(1, opts), "character vector")
  expect_error(senaite_decode_results('{"a": 1}', opts), "JSON code or an array")
  expect_error(senaite_decode_results("P", opts))
  expect_error(
    senaite_decode_results('"P"', c(opts, list(list(ResultValue = "P", ResultText = "Again")))),
    "must be unique"
  )
  expect_error(
    senaite_decode_results('"P"', list(list(ResultValue = "P"))),
    "`ResultText` label"
  )
  expect_error(
    senaite_decode_results('"P"', list(list(ResultText = "Positive"))),
    "single `ResultValue`"
  )
})
