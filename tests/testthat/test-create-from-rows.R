rows <- data.frame(name = c("a", "b", "c"), stringsAsFactors = FALSE)
map_name <- function(row) list(name = row$name)
uid_for <- function(name) list(items = list(list(uid = paste0("uid-", name))))

test_that("a dry run maps every row and creates nothing", {
  create <- function(name, profile) stop("create should not be called")
  res <- create_from_rows(rows, create, map_name)
  expect_identical(res$report$status, rep("ready", 3))
  expect_identical(res$report$input_row, 1:3)
  expect_identical(res$arguments, list(list(name = "a"), list(name = "b"), list(name = "c")))
})

test_that("an invalid row stops the run before any create", {
  map_bad <- function(row) if (row$name == "b") stop("Missing name") else list(name = row$name)
  called <- FALSE
  create <- function(name, profile) {
    called <<- TRUE
    uid_for(name)
  }

  res <- create_from_rows(rows, create, map_bad, dry_run = FALSE)
  expect_false(called)
  expect_identical(res$report$status, c("not_attempted", "invalid", "not_attempted"))
  expect_identical(res$report$message[2], "Missing name")
})

test_that("mapper output is checked against the create function", {
  create <- function(name, profile) uid_for(name)
  res <- create_from_rows(rows, create, function(row) list(name = row$name, extra = 1))
  expect_identical(res$report$status, rep("invalid", 3))
  expect_match(res$report$message[1], "Unknown create argument\\(s\\): extra")

  res <- create_from_rows(rows, create, function(row) list(name = row$name, profile = "x"))
  expect_match(res$report$message[1], "Set `profile` on the runner")

  res <- create_from_rows(rows, create, function(row) "x")
  expect_match(res$report$message[1], "uniquely named argument list")

  # A create function with ... accepts any argument names.
  res <- create_from_rows(rows, function(...) NULL, function(row) list(other = 1))
  expect_identical(res$report$status, rep("ready", 3))
})

test_that("a live run creates rows in order and stops at the first failure", {
  seen <- character()
  create <- function(name, profile) {
    seen <<- c(seen, paste(name, profile))
    if (name == "b") stop("HTTP 500")
    uid_for(name)
  }

  res <- create_from_rows(rows, create, map_name, profile = "lab", dry_run = FALSE)
  expect_identical(seen, c("a lab", "b lab"))
  expect_identical(res$report$status, c("verified", "needs_review", "not_attempted"))
  expect_identical(res$report$uid, c("uid-a", NA, NA))
  expect_identical(res$report$message, c(NA, "HTTP 500", NA))
})

test_that("a UID carried by an error condition is kept for review", {
  create <- function(name, profile) {
    stop(structure(
      class = c("sen8r_verify_error", "error", "condition"),
      list(message = "Saved title differs", call = NULL, uid = "uid-partial")
    ))
  }
  res <- create_from_rows(rows, create, map_name, dry_run = FALSE)
  expect_identical(res$report$status, c("needs_review", "not_attempted", "not_attempted"))
  expect_identical(res$report$uid[1], "uid-partial")
  expect_identical(res$report$message[1], "Saved title differs")
})

test_that("a create result without one UID needs review", {
  res <- create_from_rows(rows, function(name, profile) list(items = list()), map_name,
                          dry_run = FALSE)
  expect_identical(res$report$status[1], "needs_review")
  expect_match(res$report$message[1], "no single UID")

  res <- create_from_rows(rows, function(name, profile) list(id = name), map_name,
                          dry_run = FALSE, get_uid = function(x) paste0("custom-", x$id))
  expect_identical(res$report$uid, c("custom-a", "custom-b", "custom-c"))
})

test_that("runner arguments are checked", {
  create <- function(name, profile) NULL
  expect_error(create_from_rows(list(name = "a"), create, map_name), "data frame")
  bad_names <- data.frame(a = 1, a = 2, check.names = FALSE)
  expect_error(create_from_rows(bad_names, create, map_name), "unique, non-empty names")
  expect_error(create_from_rows(rows, "create", map_name), "must be functions")
  expect_error(create_from_rows(rows, function(name) NULL, map_name), "accept a `profile` argument")
  expect_error(create_from_rows(rows, create, map_name, profile = ""), "`profile`")
  expect_error(create_from_rows(rows, create, map_name, dry_run = NA), "`dry_run`")
})
