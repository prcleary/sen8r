contacts <- data.frame(
  firstname     = c(" Alex ", "Jo"),
  surname       = c("Example", "Sample"),
  middle_name   = c("Morgan", NA),
  physical_city = c("York", "Bath"),
  physical_zip  = c("01234", NA),
  postal_city   = c(NA, "Leeds"),
  stringsAsFactors = FALSE
)

test_that("a row becomes senaite_create_lab_contact() arguments", {
  expect_identical(
    labcontact_row_args(contacts[1, , drop = FALSE]),
    list(firstname = "Alex", surname = "Example", middle_name = "Morgan",
         physical_address = list(city = "York", zip = "01234"))
  )
  expect_identical(
    labcontact_row_args(contacts[2, , drop = FALSE]),
    list(firstname = "Jo", surname = "Sample",
         physical_address = list(city = "Bath"), postal_address = list(city = "Leeds"))
  )
})

test_that("factor and blank cells are handled like text and empty cells", {
  row <- data.frame(firstname = factor("Ada"), surname = "Lovelace", job_title = "  ",
                    email_address = NA, stringsAsFactors = FALSE)
  expect_identical(labcontact_row_args(row), list(firstname = "Ada", surname = "Lovelace"))
})

test_that("required, unknown and non-text cells are errors", {
  expect_error(
    labcontact_row_args(data.frame(firstname = "Ada", surname = NA)),
    "Missing `surname`"
  )
  expect_error(
    labcontact_row_args(data.frame(firstname = "Ada", surname = " ")),
    "Blank `surname`"
  )
  expect_error(
    labcontact_row_args(data.frame(firstname = "Ada", surname = "L", nickname = "x")),
    "Unrecognised LabContact column\\(s\\): nickname"
  )
  expect_error(
    labcontact_row_args(data.frame(firstname = "Ada", surname = "L", physical_zip = 1234)),
    "`physical_zip` must contain text"
  )
  expect_error(labcontact_row_args(contacts), "one-row data frame")
  expect_error(labcontact_row_args(list(firstname = "Ada")), "one-row data frame")
})

test_that("the mapper prepares a batch of lab contacts", {
  plan <- create_from_rows(contacts, senaite_create_lab_contact, labcontact_row_args)
  expect_identical(plan$report$status, c("ready", "ready"))
  expect_identical(plan$arguments[[1]]$physical_address$zip, "01234")
  expect_null(plan$arguments[[1]]$postal_address)
  expect_identical(plan$arguments[[2]]$postal_address$city, "Leeds")
})
