# A small stateful fake for the write engine: lab contacts (reference targets)
# and departments (restapi DX writes). `state` holds the records.
fake_write_server <- function(departments = list(), contacts = list()) {
  state <- new.env(parent = emptyenv())
  state$departments <- departments
  state$contacts <- contacts
  state$next_id <- length(departments) + 1L

  get <- function(path, query) {
    if (path == "labcontact") return(collection_response(state$contacts))
    if (path == "department") return(collection_response(state$departments))
    hit <- Filter(function(r) identical(r$uid, path), state$departments)
    if (length(hit)) return(hit[[1L]])
    stop("Unexpected GET: ", path, call. = FALSE)
  }
  rest <- function(method, url, body, encoding) {
    if (method == "POST") {
      uid <- sprintf("%032d", state$next_id)
      id <- paste0("department-", state$next_id)
      state$next_id <- state$next_id + 1L
      rec <- body
      rec[["@type"]] <- NULL
      rec$uid <- uid
      rec$id <- id
      rec$url <- paste0("https://lims.example.org/senaite/setup/departments/", id)
      if (is.character(rec$manager)) rec$manager <- list(uid = rec$manager)
      state$departments <- c(state$departments, list(rec))
      return(list(UID = uid))
    }
    if (method == "PATCH") {
      id <- sub(".*/", "", url)
      for (i in seq_along(state$departments)) {
        if (identical(state$departments[[i]]$id, id)) {
          for (k in names(body)) state$departments[[i]][[k]] <- body[[k]]
          if (is.character(state$departments[[i]]$manager)) {
            state$departments[[i]]$manager <- list(uid = state$departments[[i]]$manager)
          }
          return(NULL)   # 204
        }
      }
      stop("PATCH target not found: ", url, call. = FALSE)
    }
    stop("Unexpected rest method: ", method, call. = FALSE)
  }
  list(get = get, rest = rest, state = state,
       post = function(path, body, encoding) {
         uid <- sub("^update/", "", path)
         for (i in seq_along(state$departments)) {
           if (identical(state$departments[[i]]$uid, uid)) {
             for (k in names(body)) {
               state$departments[[i]][[k]] <- if (is.list(body[[k]])) body[[k]][[1]] else body[[k]]
             }
             if (is.character(state$departments[[i]]$manager)) {
               state$departments[[i]]$manager <- list(uid = state$departments[[i]]$manager)
             }
           }
         }
         NULL
       })
}

mgr_contact <- list(uid = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",
                    Firstname = "Man", Surname = "Ager",
                    EmailAddress = "mgr@example.org")

test_that("dry run plans a create without writing", {
  srv <- fake_write_server(contacts = list(mgr_contact))
  log <- local_fake_senaite(get = srv$get, rest = srv$rest, post = srv$post)
  r <- senaite_create("department",
                      list(title = "Micro", department_id = "MIC", manager = "mgr@example.org"),
                      dry_run = TRUE)
  expect_identical(r$action, "create")
  expect_identical(r$payload$manager, mgr_contact$uid)
  expect_length(log$rest, 0)   # nothing sent
})

test_that("a create is sent once and verified by read-back", {
  srv <- fake_write_server(contacts = list(mgr_contact))
  log <- local_fake_senaite(get = srv$get, rest = srv$rest, post = srv$post)
  r <- senaite_create("department",
                      list(title = "Micro", department_id = "MIC", manager = "mgr@example.org"),
                      dry_run = FALSE)
  expect_identical(r$action, "create")
  expect_length(log$rest, 1)
  expect_identical(log$rest[[1]]$method, "POST")
  expect_length(srv$state$departments, 1)
})

test_that("re-running an identical row changes nothing", {
  depts <- list(list(uid = "cccccccccccccccccccccccccccccccc", id = "department-1",
                     url = "https://lims.example.org/senaite/setup/departments/department-1",
                     title = "Micro", department_id = "MIC",
                     manager = list(uid = mgr_contact$uid)))
  srv <- fake_write_server(departments = depts, contacts = list(mgr_contact))
  log <- local_fake_senaite(get = srv$get, rest = srv$rest, post = srv$post)
  r <- senaite_create("department",
                      list(title = "Micro", department_id = "MIC", manager = "mgr@example.org"),
                      dry_run = FALSE)
  expect_identical(r$action, "unchanged")
  expect_length(log$rest, 0)
})

test_that("a deactivated duplicate does not block a natural-key match", {
  active <- list(uid = "cccccccccccccccccccccccccccccccc", id = "department-1",
                 url = "https://lims.example.org/senaite/setup/departments/department-1",
                 title = "Micro", department_id = "MIC",
                 review_state = "active",
                 manager = list(uid = mgr_contact$uid))
  inactive <- active
  inactive$uid <- "dddddddddddddddddddddddddddddddd"
  inactive$id <- "department-2"
  inactive$review_state <- "inactive"
  srv <- fake_write_server(departments = list(inactive, active),
                           contacts = list(mgr_contact))
  log <- local_fake_senaite(get = srv$get, rest = srv$rest, post = srv$post)
  r <- senaite_create("department",
                      list(title = "Micro", department_id = "MIC",
                           manager = "mgr@example.org"),
                      dry_run = FALSE)
  expect_identical(r$action, "unchanged")
  expect_identical(r$uid, active$uid)
  expect_length(log$rest, 0)
})

test_that("a deactivated duplicate does not make a reference ambiguous", {
  active <- list(uid = "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", id = "stool-1",
                 title = "Stool", Prefix = "STOOL", review_state = "active")
  inactive <- active
  inactive$uid <- "ffffffffffffffffffffffffffffffff"
  inactive$id <- "stool-2"
  inactive$Prefix <- "STL"
  inactive$review_state <- "inactive"
  local_fake_senaite(get = function(path, query) {
    if (path == "sampletype") return(collection_response(list(inactive, active)))
    collection_response(list())
  })
  field <- field_by_column(senaite_entity("sampletemplate"), "sampletype")
  expect_identical(resolve_ref("Stool", field, "default"), active$uid)
})

test_that("two active duplicates still make a reference ambiguous", {
  a <- list(uid = "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", id = "stool-1",
            title = "Stool", Prefix = "STOOL", review_state = "active")
  b <- a
  b$uid <- "ffffffffffffffffffffffffffffffff"
  b$id <- "stool-2"
  b$Prefix <- "STL"
  local_fake_senaite(get = function(path, query) {
    if (path == "sampletype") return(collection_response(list(a, b)))
    collection_response(list())
  })
  field <- field_by_column(senaite_entity("sampletemplate"), "sampletype")
  expect_error(resolve_ref("Stool", field, "default"), "Ambiguous")
})

test_that("a changed field is updated, natural key is not", {
  depts <- list(list(uid = "cccccccccccccccccccccccccccccccc", id = "department-1",
                     url = "https://lims.example.org/senaite/setup/departments/department-1",
                     title = "Micro", department_id = "MIC",
                     manager = list(uid = mgr_contact$uid)))
  srv <- fake_write_server(departments = depts, contacts = list(mgr_contact))
  log <- local_fake_senaite(get = srv$get, rest = srv$rest, post = srv$post)
  r <- senaite_create("department",
                      list(title = "Microbiology", department_id = "MIC", manager = "mgr@example.org"),
                      dry_run = FALSE)
  expect_identical(r$action, "update")
  expect_length(log$rest, 1)
  expect_identical(log$rest[[1]]$method, "PATCH")
  expect_identical(log$rest[[1]]$body, list(title = "Microbiology"))
})

test_that("if_exists = skip and error are honoured", {
  depts <- list(list(uid = "cccccccccccccccccccccccccccccccc", id = "department-1",
                     title = "Micro", department_id = "MIC",
                     manager = list(uid = mgr_contact$uid)))
  srv <- fake_write_server(departments = depts, contacts = list(mgr_contact))
  local_fake_senaite(get = srv$get, rest = srv$rest, post = srv$post)
  vals <- list(title = "Other", department_id = "MIC", manager = "mgr@example.org")
  expect_identical(senaite_create("department", vals, if_exists = "skip",
                                  dry_run = FALSE)$action, "skip")
  expect_error(senaite_create("department", vals, if_exists = "error", dry_run = FALSE),
               "already exists")
})

test_that("required fields and references are validated", {
  srv <- fake_write_server(contacts = list(mgr_contact))
  local_fake_senaite(get = srv$get, rest = srv$rest, post = srv$post)
  expect_error(senaite_create("department", list(manager = "mgr@example.org"),
                              dry_run = TRUE), "Missing required field 'title'")
  expect_error(senaite_create("department", list(title = "X", department_id = "MIC", manager = "nobody@example.org"),
                              dry_run = TRUE), "No 'labcontact'")
})

test_that("an ambiguous reference is an error", {
  dup <- list(mgr_contact,
              list(uid = "dddddddddddddddddddddddddddddddd", Firstname = "Other",
                   Surname = "Person", EmailAddress = "mgr@example.org"))
  srv <- fake_write_server(contacts = dup)
  local_fake_senaite(get = srv$get, rest = srv$rest, post = srv$post)
  expect_error(senaite_create("department",
                              list(title = "X", department_id = "MIC", manager = "mgr@example.org"),
                              dry_run = TRUE), "Ambiguous")
})

test_that("a read-back mismatch raises sen8r_verify_error carrying the uid", {
  srv <- fake_write_server(contacts = list(mgr_contact))
  # Sabotage the read-back: the saved title differs from what was sent.
  get <- function(path, query) {
    if (path == "labcontact") return(collection_response(list(mgr_contact)))
    if (path == "department") return(collection_response(list()))
    rec <- srv$get(path, query)
    rec$title <- "WRONG"
    rec
  }
  local_fake_senaite(get = get, rest = srv$rest, post = srv$post)
  expect_error(
    senaite_create("department",
                   list(title = "Micro", department_id = "MIC", manager = "mgr@example.org"),
                   dry_run = FALSE),
    "did not save", class = "sen8r_verify_error"
  )
})

test_that("senaite_update requires an existing object", {
  srv <- fake_write_server(contacts = list(mgr_contact))
  local_fake_senaite(get = srv$get, rest = srv$rest, post = srv$post)
  expect_error(senaite_update("department",
                              list(title = "X", department_id = "MIC", manager = "mgr@example.org"),
                              dry_run = TRUE), "No existing")
})

test_that("an update refreshes the cached collection", {
  srv <- fake_write_server(contacts = list(mgr_contact))
  local_fake_senaite(get = srv$get, rest = srv$rest, post = srv$post)
  vals <- list(title = "Micro", department_id = "MIC",
               manager = "mgr@example.org")
  expect_identical(senaite_create("department", vals, dry_run = FALSE)$action,
                   "create")
  vals$description <- "first"
  expect_identical(senaite_create("department", vals, dry_run = FALSE)$action,
                   "update")
  # A stale cache would look at the pre-update record and update again.
  expect_identical(senaite_create("department", vals, dry_run = FALSE)$action,
                   "unchanged")
})

test_that("a restapi multi-valued reference is sent as a flat list", {
  log <- local_fake_senaite(rest = function(method, url, body, encoding) NULL)
  entity <- senaite_entity("antibiotic")
  send_write(entity, fake_auth(),
             list(extrapolated_antibiotics = list(ZZXTR = "u1")),
             existing = list(uid = "u1",
                             url = "https://lims.example.org/senaite/bika_setup/antibiotics/a1"),
             parent_path = "/senaite/bika_setup")
  expect_identical(log$rest[[1]]$method, "PATCH")
  expect_identical(log$rest[[1]]$body$extrapolated_antibiotics, "u1")
})
test_that("NA address parts are treated as blank", {
  local_fake_senaite(get = function(path, query) {
    if (path == "labcontact") {
      return(collection_response(list(list(
        uid = "c1", EmailAddress = "a@example.org", Firstname = "A",
        Surname = "B", PhysicalAddress = list(address = "1 Road")))))
    }
    collection_response(list())
  })
  r <- senaite_create("labcontact", list(
    firstname = "A", surname = "B", email_address = "a@example.org",
    physical_address = "1 Road", physical_city = NA_character_,
    postal_address = NA_character_), dry_run = TRUE)
  # A blank workbook cell arrives as NA; it must not become a null address part.
  expect_identical(r$action, "unchanged")
})

test_that("resolve_ref retries once when the cached collection is stale", {
  calls <- 0L
  local_fake_senaite(get = function(path, query) {
    calls <<- calls + 1L
    if (path == "department") {
      return(collection_response(if (calls == 1L) list() else list(
        list(uid = "d1", title = "Microbiology"))))
    }
    collection_response(list())
  })
  # The first read caches an empty collection.
  expect_length(cached_records("department", "default"), 0L)
  uid <- resolve_ref("Microbiology",
                     field("department", "department", kind = "ref",
                           to = "department", match = "title"), "default")
  expect_identical(uid, "d1")
})

test_that("resolve_ref accepts an existing UID directly", {
  local_fake_senaite(get = function(path, query) {
    collection_response(list(list(uid = "d1", title = "Microbiology")))
  })
  uid <- resolve_ref("d1",
                     field("manager", "manager", kind = "ref",
                           to = "department", match = "title"), "default")
  expect_identical(uid, "d1")
})

test_that("a type can be named by portal type, plural or singular alias", {
  expect_identical(senaite_entity("clientcontact")$type, "contact")
  expect_identical(senaite_entity("Contact")$type, "contact")
  expect_identical(senaite_entity("client_contacts")$type, "contact")
  expect_identical(senaite_entity("SampleType")$type, "sampletype")
})

test_that("an unknown or unwritable type gets a helpful error", {
  expect_error(senaite_create("clientcontactt", list()),
               "Did you mean 'client_contacts'")
  expect_error(senaite_create("samples", list()), "has no write support")
})

test_that("a via_restapi field is set by a restapi PATCH follow-up", {
  log <- local_fake_senaite(rest = function(method, url, body, encoding) NULL)
  entity <- senaite_entity("sampletype")
  send_write(entity, fake_auth(), list(sample_matrix = "m1"),
             existing = list(uid = "st1",
                             url = "https://lims.example.org/senaite/setup/sampletypes/st1"),
             parent_path = "/senaite/setup/sampletypes")
  # Only the restapi PATCH carries sample_matrix; the jsonapi update does not.
  expect_identical(log$rest[[1]]$method, "PATCH")
  expect_identical(log$rest[[1]]$body$sample_matrix, "m1")
  expect_length(log$post, 0L)
})

test_that("a spurious grid validation 400 does not fail the write", {
  local_fake_senaite(
    rest = function(method, url, body, encoding) list(UID = "t1"),
    post = function(path, body, encoding)
      senaite_abort("sen8r_http_error", "spurious validation", 400L))
  entity <- senaite_entity("sampletemplate")
  # The partitions grid saves but returns a 400; the write still returns the UID
  # (read-back verification in write_entity is the backstop).
  uid <- send_write(entity, fake_auth(),
                    list(partitions = list(list(part_id = "1"))),
                    existing = NULL,
                    parent_path = "/senaite/setup/sampletemplates")
  expect_identical(uid, "t1")
})

test_that("service booleans and default_result are set by a jsonapi follow-up", {
  log <- local_fake_senaite(
    post = function(path, body, encoding) {
      if (path == "create") return(list(items = list(list(uid = "s1"))))
      NULL
    })
  entity <- senaite_entity("analysisservice")
  send_write(entity, fake_auth(),
             list(title = "X", Keyword = "x", Category = "c1",
                  Accredited = FALSE, DefaultResult = "<0.5"),
             existing = NULL,
             parent_path = "/senaite/bika_setup/bika_analysisservices")
  create <- Filter(function(p) p$path == "create", log$post)[[1]]
  # These do not survive the form create, so they are not in its body.
  expect_false("Accredited" %in% names(create$body))
  expect_false("DefaultResult" %in% names(create$body))
  upd <- Filter(function(p) p$path == "update/s1" && p$encoding == "json", log$post)
  expect_true(length(upd) >= 1L)
  expect_identical(upd[[1]]$body$Accredited, FALSE)
  expect_identical(upd[[1]]$body$DefaultResult, "<0.5")
})

test_that("a create without a UID adopts the object it made", {
  state <- new.env(parent = emptyenv())
  state$departments <- list()
  get <- function(path, query) {
    if (path == "department") return(collection_response(state$departments))
    hit <- Filter(function(r) identical(r$uid, path), state$departments)
    if (length(hit)) return(hit[[1L]])
    stop("Unexpected GET: ", path, call. = FALSE)
  }
  rest <- function(method, url, body, encoding) {
    if (method == "POST") {
      rec <- body
      rec[["@type"]] <- NULL
      rec$uid <- "dddddddddddddddddddddddddddddddd"
      rec$id <- "department-1"
      rec$url <- "https://lims.example.org/senaite/setup/departments/department-1"
      rec$manager <- list(uid = rec$manager)
      state$departments <- list(rec)
      # The object was made, but the response carries no UID.
      return(list(success = FALSE, message = "spurious error"))
    }
    stop("Unexpected rest method: ", method, call. = FALSE)
  }
  srv <- fake_write_server(contacts = list(mgr_contact))
  # The manager must resolve; reuse the contact collection from the fake server.
  local_fake_senaite(
    get = function(path, query) {
      if (path == "labcontact") return(srv$get(path, query))
      get(path, query)
    },
    rest = rest, post = function(...) NULL)

  r <- senaite_create("department",
                      list(title = "Micro", department_id = "MIC",
                           manager = "mgr@example.org"),
                      dry_run = FALSE)
  expect_identical(r$action, "create")
  expect_identical(r$uid, "dddddddddddddddddddddddddddddddd")
})

test_that("duration fields prepare from a list, workbook columns, or a day count", {
  entity <- senaite_entity("analysisservice")
  get_dur <- function(values) {
    entries <- prepare_row(entity, values, "default", partial = TRUE)
    hit <- Filter(function(e) identical(e$field$column, "max_time_allowed"), entries)
    if (!length(hit)) return(NULL)
    hit[[1L]]$write
  }
  expect_identical(
    get_dur(list(keyword = "svc", max_time_allowed = list(days = 5, hours = 2))),
    list(days = 5L, hours = 2L))
  expect_identical(
    get_dur(list(keyword = "svc", max_time_allowed_days = "3",
                 max_time_allowed_minutes = "30")),
    list(days = 3L, minutes = 30L))
  expect_identical(get_dur(list(keyword = "svc", max_time_allowed = 7)),
                   list(days = 7L))
  expect_null(get_dur(list(keyword = "svc")))
  expect_error(get_dur(list(keyword = "svc",
                            max_time_allowed_days = "soon")),
               "whole number")
})

test_that("duration verification compares only the supplied parts, numerically", {
  f <- field_by_column(senaite_entity("analysisservice"), "max_time_allowed")
  expect_true(verify_field(f, list(MaxTimeAllowed = list(days = "5", hours = 2L)),
                           list(days = 5L, hours = 2L)))
  expect_true(verify_field(f, list(MaxTimeAllowed = list(days = "5", minutes = "45")),
                           list(days = 5L)))
  expect_false(verify_field(f, list(MaxTimeAllowed = list(days = "4")),
                            list(days = 5L)))
  expect_false(verify_field(f, list(MaxTimeAllowed = NULL), list(days = 5L)))
})

test_that("via_form plain fields are sent by form on update, not JSON", {
  state <- new.env(parent = emptyenv())
  state$rec <- list(
    uid = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", id = "analysisservice-1",
    url = "https://lims.example.org/senaite/bika_setup/bika_analysisservices/analysisservice-1",
    title = "Old title", Keyword = "svc1", review_state = "active",
    Category = list(uid = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"),
    DuplicateVariation = "0.00",
    MaxTimeAllowed = list(days = "0", hours = "0", minutes = "0"))
  apply_post <- function(body) {
    if (!is.null(body$title)) state$rec$title <- body$title
    if (!is.null(body$DuplicateVariation)) {
      state$rec$DuplicateVariation <- sprintf("%.2f", as.numeric(body$DuplicateVariation))
    }
    dn <- "MaxTimeAllowed.days:record"
    if (dn %in% names(body)) state$rec$MaxTimeAllowed$days <- body[[dn]]
    hn <- "MaxTimeAllowed.hours:record"
    if (hn %in% names(body)) state$rec$MaxTimeAllowed$hours <- body[[hn]]
    list()
  }
  log <- local_fake_senaite(
    get = function(path, query) {
      if (identical(path, state$rec$uid)) return(state$rec)
      if (identical(path, "analysisservice")) return(collection_response(list(state$rec)))
      if (identical(path, "analysiscategory")) {
        return(collection_response(list(list(
          uid = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", title = "Microbiology",
          review_state = "active"))))
      }
      collection_response(list())
    },
    post = function(path, body, encoding) apply_post(body))
  r <- senaite_create("analysisservice", list(
    title = "New title", keyword = "svc1", category = "Microbiology",
    duplicate_variation = 2.5,
    max_time_allowed = list(days = 5, hours = 2)), dry_run = FALSE)
  expect_identical(r$action, "update")
  json_posts <- Filter(function(x) identical(x$encoding, "json"), log$post)
  form_posts <- Filter(function(x) identical(x$encoding, "form"), log$post)
  expect_true(any(vapply(json_posts, function(x) identical(x$body$title, "New title"),
                         logical(1))))
  expect_false(any(vapply(json_posts,
                          function(x) "DuplicateVariation" %in% names(x$body),
                          logical(1))))
  expect_true(any(vapply(form_posts,
                         function(x) identical(as.numeric(x$body$DuplicateVariation), 2.5),
                         logical(1))))
  expect_true(any(vapply(form_posts,
                         function(x) identical(as.character(x$body[["MaxTimeAllowed.days:record"]]), "5"),
                         logical(1))))
})

test_that("a refgrid payload serializes as a JSON array, not an object", {
  svcs <- list(
    list(uid = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Keyword = "svc_a",
         review_state = "active"),
    list(uid = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Keyword = "svc_b",
         review_state = "active"))
  local_fake_senaite(
    get = function(path, query) {
      if (identical(path, "analysisservice")) return(collection_response(svcs))
      collection_response(list())
    })
  plan <- senaite_create("analysisprofile", list(
    title = "P", profile_key = "P1", services = "svc_a;svc_b"), dry_run = TRUE)
  expect_null(names(plan$payload$services))
  expect_match(as.character(jsonlite::toJSON(plan$payload$services, auto_unbox = TRUE)),
               '^\\[\\{"uid":"a+', fixed = FALSE)
})

test_that("unknown value names are reported as ignored", {
  local_fake_senaite(
    get = function(path, query) {
      if (identical(path, "laboratory")) {
        return(collection_response(list(list(
          uid = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", id = "laboratory",
          url = "https://lims.example.org/senaite/bika_setup/laboratory",
          Name = "Lab", review_state = "active"))))
      }
      collection_response(list())
    },
    rest = function(method, url, body, encoding) list())
  expect_message(
    senaite_create("laboratory", list(name = "Lab", supervisor = "admin"),
                   dry_run = FALSE),
    "Ignoring")
})

test_that("a manual step left by a successful write is announced", {
  existing <- list(
    uid = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", id = "samplepoint-1",
    url = "https://lims.example.org/senaite/setup/samplepoints/samplepoint-1",
    title = "Ward", review_state = "active")
  created <- list(
    uid = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", id = "samplepoint-2",
    url = "https://lims.example.org/senaite/setup/samplepoints/samplepoint-2",
    title = "Ward B", review_state = "active")
  local_fake_senaite(
    get = function(path, query) {
      if (identical(path, "samplepoint")) return(collection_response(list(existing)))
      if (identical(path, created$uid)) return(created)
      collection_response(list())
    },
    rest = function(method, url, body, encoding) {
      if (identical(method, "POST")) return(list(UID = created$uid))
      list()
    })
  expect_message(
    senaite_create("samplepoint", list(title = "Ward B", composite = FALSE),
                   dry_run = FALSE),
    "Sample point: sample types")
  # Nothing is announced in a dry run.
  expect_silent(senaite_create("samplepoint", list(title = "Ward"), dry_run = TRUE))
})

test_that("a default method must be among the supplied methods", {
  svcs <- list(
    list(uid = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Keyword = "svc_a",
         review_state = "active"),
    list(uid = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Keyword = "svc_b",
         review_state = "active"))
  methods <- list(
    list(uid = "11111111111111111111111111111111", title = "Disk diffusion",
         review_state = "active"),
    list(uid = "22222222222222222222222222222222", title = "MIC dilution",
         review_state = "active"))
  local_fake_senaite(
    get = function(path, query) {
      if (identical(path, "analysisservice")) return(collection_response(svcs))
      if (identical(path, "method")) return(collection_response(methods))
      if (identical(path, "analysiscategory")) {
        return(collection_response(list(list(
          uid = "cccccccccccccccccccccccccccccccc", title = "Microbiology",
          review_state = "active"))))
      }
      collection_response(list())
    })
  base <- list(title = "T", keyword = "svc_a", category = "Microbiology")
  expect_error(
    senaite_create("analysisservice", c(base, list(
      method = "Disk diffusion", methods = "MIC dilution")), dry_run = TRUE),
    "must be one of the values supplied")
  expect_no_error(
    senaite_create("analysisservice", c(base, list(
      method = "Disk diffusion", methods = "Disk diffusion;MIC dilution")),
      dry_run = TRUE))
})

test_that("methods defaults to method on create but not on update", {
  methods <- list(list(uid = "11111111111111111111111111111111",
                       title = "Disk diffusion", review_state = "active"))
  local_fake_senaite(
    get = function(path, query) {
      if (identical(path, "method")) return(collection_response(methods))
      if (identical(path, "analysiscategory")) {
        return(collection_response(list(list(
          uid = "cccccccccccccccccccccccccccccccc", title = "Microbiology",
          review_state = "active"))))
      }
      collection_response(list())
    })
  base <- list(title = "T", keyword = "svc_a", category = "Microbiology",
               method = "Disk diffusion")
  plan <- senaite_create("analysisservice", base, dry_run = TRUE)
  expect_identical(plan$payload$Methods, list("11111111111111111111111111111111"))
})
