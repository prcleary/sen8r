test_that("child rows are attached to the parent by natural key", {
  entity <- senaite_entity("analysisservice")
  wb <- list(ResultOptions = data.frame(
    service = c("svc_a", "svc_a", "svc_b"),
    result_value = c("1", "2", "1"),
    result_text = c("Growth", "No growth", "Positive"),
    .row = 2:4, stringsAsFactors = FALSE))
  values <- attach_children(entity, list(keyword = "svc_a", title = "A"), wb)
  expect_length(values$result_options, 2)
  expect_identical(values$result_options[[1]]$result_value, "1")
  expect_identical(values$result_options[[2]]$result_text, "No growth")
})

test_that("a child row converts to a dict keyed by write keys", {
  f <- field_by_column(senaite_entity("analysisservice"), "result_options")
  row <- prepare_child_row(f, list(result_value = "1", result_text = "Growth"), "default")
  expect_identical(row, list(ResultValue = "1", ResultText = "Growth"))
})

test_that("a missing required child field is an error", {
  f <- field_by_column(senaite_entity("analysisservice"), "result_options")
  expect_error(prepare_child_row(f, list(result_value = "1"), "default"),
               "Missing required child field")
})

test_that("child verification matches rows on every subfield", {
  f <- field_by_column(senaite_entity("analysisservice"), "result_options")
  expect_rows <- list(list(ResultValue = "1", ResultText = "Growth"),
                      list(ResultValue = "2", ResultText = "No growth"))
  saved <- list(ResultOptions = rev(expect_rows))   # order-insensitive
  expect_true(verify_field(f, saved, expect_rows))
  saved_bad <- list(ResultOptions = list(list(ResultValue = "1", ResultText = "WRONG")))
  expect_false(verify_field(f, saved_bad, expect_rows))
})
test_that("a child list field splits ';'-separated strings into a string list", {
  f <- field_by_column(senaite_entity("analysisservice"), "interim_fields")
  row <- prepare_child_row(f, list(keyword = "dil", title = "Dilution",
                                   choices = "a; b"), "default")
  expect_identical(row$choices, list("a", "b"))
  row2 <- prepare_child_row(f, list(keyword = "dil", title = "Dilution",
                                    choices = c("x", "y")), "default")
  expect_identical(row2$choices, list("x", "y"))
  row3 <- prepare_child_row(f, list(keyword = "dil", title = "Dilution"), "default")
  expect_identical(row3$choices, list())
})
