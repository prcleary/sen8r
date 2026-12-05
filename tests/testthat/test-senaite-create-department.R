manager <- "a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1"
new_uid <- "d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0d0"
departments_path <- "/senaite/setup/departments"

# senaite_create_department() reads the departments folder with progress messages
# switched on. These tests do not check the messages.
create_quietly <- function(...) suppressMessages(senaite_create_department(...))

# A fake departments folder. The POST handler saves what it receives; set
# `saved_manager` to make the saved manager differ from the request.
department_server <- function(existing = list(), saved_manager = NULL,
                              fail_on_get = Inf) {
  state <- new.env(parent = emptyenv())
  state$departments <- existing
  state$gets <- 0L
  list(
    get = function(path, query) {
      state$gets <- state$gets + 1L
      if (state$gets >= fail_on_get) stop("Connection reset", call. = FALSE)
      collection_response(state$departments)
    },
    post = function(path, body, encoding) {
      saved <- list(
        uid = new_uid, title = body$title, department_id = body$DepartmentID,
        parent_path = body$parent_path,
        manager = list(uid = if (is.null(saved_manager)) body$Manager else saved_manager)
      )
      state$departments[[length(state$departments) + 1L]] <- saved
      create_response(new_uid)
    }
  )
}

test_that("a department is posted as a form, then read back and verified", {
  srv <- department_server()
  log <- local_fake_senaite(get = srv$get, post = srv$post)

  out <- create_quietly(" Microbiology ", " MICRO ", manager, profile = "lab")
  expect_identical(out, create_response(new_uid))
  expect_length(log$post, 1)
  expect_identical(
    log$post[[1]],
    list(path = "create",
         body = list(portal_type = "Department", parent_path = departments_path,
                     title = "Microbiology", DepartmentID = "MICRO", Manager = manager),
         encoding = "form")
  )
  # One read to check for duplicates, one to verify.
  expect_length(log$get, 2)
  expect_identical(log$get[[1]], list(path = "department", query = list(complete = "yes", sort_on = "created", limit = 100)))
  expect_true(all(log$profiles == "lab"))
})

test_that("progress messages report each read of the departments folder", {
  withr::local_options(sen8r.verbose = TRUE)
  srv <- department_server()
  local_fake_senaite(get = srv$get, post = srv$post)
  messages <- capture_messages(senaite_create_department("Microbiology", "MICRO", manager))
  expect_length(messages, 2)
  expect_match(messages, "Downloading department: page 1", all = TRUE)
})

test_that("a duplicate title or code stops the create before any POST", {
  # Real departments: "Chemistry" (CHEM) and "Haematology" (Haem).
  srv <- department_server(existing = read_fixture("department-collection.json")$items)
  log <- local_fake_senaite(get = srv$get, post = srv$post)

  expect_error(create_quietly("chemistry", "NEW", manager), "already exists")
  expect_error(create_quietly("Blood", "HAEM", manager), "already exists")
  expect_length(log$post, 0)
})

test_that("a department with the same title in another folder is not a duplicate", {
  elsewhere <- read_fixture("department-collection.json")$items[[1]]
  elsewhere$parent_path <- "/senaite/setup/other"
  srv <- department_server(existing = list(elsewhere))
  log <- local_fake_senaite(get = srv$get, post = srv$post)

  create_quietly(elsewhere$title, elsewhere$department_id, manager)
  expect_length(log$post, 1)
})

test_that("a saved department that does not match is reported, not reposted", {
  srv <- department_server(saved_manager = "ffffffffffffffffffffffffffffffff")
  log <- local_fake_senaite(get = srv$get, post = srv$post)

  expect_error(create_quietly("Microbiology", "MICRO", manager), "could not be verified. Do not repost")
  expect_length(log$post, 1)
})

test_that("a failed read-back after the POST is reported, not reposted", {
  srv <- department_server(fail_on_get = 2L)
  log <- local_fake_senaite(get = srv$get, post = srv$post)

  expect_error(create_quietly("Microbiology", "MICRO", manager), "read-back failed.*Do not repost")
  expect_length(log$post, 1)
})

test_that("a create response without one UID is an error", {
  local_fake_senaite(
    get = function(path, query) collection_response(list()),
    post = function(path, body, encoding) list(count = 0L, items = list())
  )
  expect_error(create_quietly("Microbiology", "MICRO", manager), "did not return one department UID")
})

test_that("inputs are checked before any request", {
  log <- local_fake_senaite()
  expect_error(senaite_create_department("", "MICRO", manager), "`title` must be one non-empty string")
  expect_error(senaite_create_department("Microbiology", NA_character_, manager), "`department_id`")
  expect_error(senaite_create_department("Microbiology", "MICRO", c(manager, manager)), "`manager_uid`")
  expect_length(log$get, 0)
})
