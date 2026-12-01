test_that("a payload holds the type, the destination and the fields", {
  expect_identical(
    senaite_create_body("SamplePoint", "/senaite/setup/samplepoints",
                        fields = list(title = "Training", composite = FALSE)),
    list(portal_type = "SamplePoint", parent_path = "/senaite/setup/samplepoints",
         title = "Training", composite = FALSE)
  )
  expect_identical(
    senaite_create_body("Method", "/senaite/methods"),
    list(portal_type = "Method", parent_path = "/senaite/methods")
  )
})

test_that("nested field values are kept as they are", {
  ranges <- list(list(keyword = "na", min = 10, max = 20))
  body <- senaite_create_body("AnalysisSpec", "/senaite/bika_setup/bika_analysisspecs",
                              list(title = "Spec", ResultsRange = ranges))
  expect_identical(body$ResultsRange, ranges)
})

test_that("the type, destination and field names are checked", {
  expect_error(senaite_create_body("", "/senaite/methods"), "`portal_type`")
  expect_error(senaite_create_body(c("A", "B"), "/senaite/methods"), "`portal_type`")
  expect_error(senaite_create_body("Method", "senaite/methods"), "beginning with '/'")
  expect_error(senaite_create_body("Method", NA_character_), "`parent_path`")
  expect_error(senaite_create_body("Method", "/senaite/methods", "x"), "named list")
  expect_error(senaite_create_body("Method", "/senaite/methods", list("x")), "unique, non-empty name")
  expect_error(senaite_create_body("Method", "/senaite/methods", list(a = 1, a = 2)), "unique, non-empty name")
  expect_error(
    senaite_create_body("Method", "/senaite/methods", list(portal_type = "Client")),
    "as arguments, not fields"
  )
})
