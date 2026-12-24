# Phase 19 field-coverage writes, exercised against a generic stateful fake
# (collections by endpoint, jsonapi create/update by portal type and UID,
# restapi create/PATCH by @type and URL). The fake merges bodies the way the
# engine sends them (form `:list`/`:record` suffixes included), so the
# engine's own read-back verification checks every new field. Live read-back
# on a real 2.6.0 instance is still to be run (see PLAN.md, Phase 19).

fake_registry_server <- function(seed = list(), jsonapi_drop = list()) {
  state <- new.env(parent = emptyenv())
  state$.next <- 100L
  for (nm in names(seed)) state[[nm]] <- seed[[nm]]

  new_uid <- function() {
    state$.next <- state$.next + 1L
    sprintf("%032d", state$.next)
  }
  collection <- function(type) state[[type]] %||% list()
  locate <- function(uid) {
    for (type in ls(state, all.names = TRUE)) {
      if (type == ".next") next
      for (i in seq_along(collection(type))) {
        if (identical(collection(type)[[i]]$uid, uid)) {
          return(list(type = type, i = i, rec = collection(type)[[i]]))
        }
      }
    }
    NULL
  }
  put <- function(type, rec) {
    state[[type]] <- c(collection(type), list(rec))
    rec
  }
  replace <- function(hit, rec) {
    all <- collection(hit$type)
    all[[hit$i]] <- rec
    state[[hit$type]] <- all
    rec
  }
  decorate <- function(rec, type) {
    rec$id <- paste0(type, "-", state$.next)
    folder <- senaite_entity(type)$folder
    rec$url <- paste0("https://lims.example.org/senaite/", folder, "/", rec$id)
    rec
  }
  merge_body <- function(rec, body, encoding) {
    if (!length(body)) return(rec)
    if (identical(encoding, "form")) {
      done_list <- character()
      for (j in seq_along(body)) {
        nm <- names(body)[j]
        v <- body[[j]]
        if (grepl(":list$", nm)) {
          base <- sub(":list$", "", nm)
          if (!(base %in% done_list)) {
            rec[[base]] <- list()
            done_list <- c(done_list, base)
          }
          rec[[base]] <- c(rec[[base]], list(v))
        } else if (grepl(":record$", nm)) {
          m <- regmatches(nm, regexec("^([^.]+)\\.([^:]+):record$", nm))[[1L]]
          if (!is.list(rec[[m[2L]]])) rec[[m[2L]]] <- list()
          rec[[m[2L]]][[m[3L]]] <- v
        } else {
          rec[[nm]] <- v
        }
      }
      return(rec)
    }
    for (nm in names(body)) rec[[nm]] <- body[[nm]]
    rec
  }

  # The jsonapi serializer omits some fields entirely (a profile's Decimal
  # prices, its sample-type references); `jsonapi_drop` models that per type.
  drop_fields <- function(type, rec) {
    for (nm in jsonapi_drop[[type]] %||% character()) rec[[nm]] <- NULL
    rec
  }
  get <- function(path, query) {
    if (path %in% senaite_registry()$type) {
      return(collection_response(lapply(collection(path), function(r) drop_fields(path, r))))
    }
    hit <- locate(path)
    if (!is.null(hit)) return(drop_fields(hit$type, hit$rec))
    stop("Unexpected GET: ", path, call. = FALSE)
  }
  post <- function(path, body, encoding) {
    if (identical(path, "create")) {
      type <- senaite_registry_entry(body$portal_type)$type
      rec <- merge_body(list(), body, encoding)
      rec$portal_type <- NULL
      rec$parent_path <- NULL
      rec$uid <- new_uid()
      return(create_response(put(type, decorate(rec, type))$uid))
    }
    if (grepl("^update/", path)) {
      hit <- locate(sub("^update/", "", path))
      if (is.null(hit)) stop("Update of unknown UID: ", path, call. = FALSE)
      replace(hit, merge_body(hit$rec, body, encoding))
      return(NULL)
    }
    stop("Unexpected POST: ", path, call. = FALSE)
  }
  rest <- function(method, url, body, encoding) {
    if (identical(method, "GET")) {
      for (type in ls(state, all.names = TRUE)) {
        if (type == ".next") next
        for (rec in collection(type)) {
          if (identical(rec$url, url)) return(rec)
        }
      }
      stop("GET target not found: ", url, call. = FALSE)
    }
    if (identical(method, "POST")) {
      type <- senaite_registry_entry(body[["@type"]])$type
      rec <- merge_body(list(), body, encoding)
      rec[["@type"]] <- NULL
      rec$uid <- new_uid()
      rec <- put(type, decorate(rec, type))
      return(list(UID = rec$uid))
    }
    if (identical(method, "PATCH")) {
      for (type in ls(state, all.names = TRUE)) {
        if (type == ".next") next
        for (i in seq_along(collection(type))) {
          if (identical(collection(type)[[i]]$url, url)) {
            all <- collection(type)
            all[[i]] <- merge_body(all[[i]], body, encoding)
            state[[type]] <- all
            return(NULL)
          }
        }
      }
      stop("PATCH target not found: ", url, call. = FALSE)
    }
    stop("Unexpected rest method: ", method, call. = FALSE)
  }
  list(get = get, post = post, rest = rest, state = state)
}

local_fake_registry <- function(seed = list(), jsonapi_drop = list(), .env = parent.frame()) {
  srv <- fake_registry_server(seed, jsonapi_drop = jsonapi_drop)
  local_fake_senaite(get = srv$get, post = srv$post, rest = srv$rest, .env = .env)
  local_mocked_bindings(
    senaite_addons = function(profile = "default", refresh = FALSE) {
      c("senaite.ast", "senaite.diagnosis", "senaite.abx",
        "senaite.microorganism", "senaite.patient")
    },
    .env = .env)
  srv
}

seed_rec <- function(uid, ...) {
  c(list(uid = uid), list(...))
}

test_that("laboratory accreditation and accounting fields save and re-run unchanged", {
  srv <- local_fake_registry(seed = list(laboratory = list(seed_rec(
    "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", id = "laboratory",
    url = "https://lims.example.org/senaite/bika_setup/laboratory",
    Name = "Example Laboratory"))))
  vals <- list(name = "Example Laboratory", tax_number = "GB 123",
               fax = "+44 20 7946 0001", confidence = 95,
               laboratory_accredited = TRUE, accreditation_body = "UKAS",
               accreditation = "ISO 15189",
               accreditation_reference = "1234",
               accreditation_page_header = "Accredited to ISO 15189.",
               account_number = "12345678", bank_name = "Example Bank",
               billing_city = "London", billing_zip = "SW1A 1AA")
  r <- senaite_create("laboratory", vals, dry_run = FALSE)
  expect_identical(r$action, "update")
  saved <- srv$state$laboratory[[1L]]
  expect_identical(saved$TaxNumber, "GB 123")
  expect_identical(saved$Confidence, 95L)
  expect_true(saved$LaboratoryAccredited)
  expect_identical(saved$BillingAddress$city, "London")
  expect_identical(senaite_create("laboratory", vals, dry_run = FALSE)$action,
                   "unchanged")
})

test_that("the laboratory address country is omitted from the write (HTTP 500 on 2.6.0)", {
  srv <- local_fake_registry(seed = list(laboratory = list(seed_rec(
    "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", id = "laboratory",
    url = "https://lims.example.org/senaite/bika_setup/laboratory",
    Name = "Example Laboratory"))))
  vals <- list(name = "Example Laboratory", physical_city = "London",
               physical_country = "United Kingdom")
  r <- senaite_create("laboratory", vals, dry_run = FALSE)
  expect_identical(r$action, "update")
  saved <- srv$state$laboratory[[1L]]
  expect_identical(saved$PhysicalAddress$city, "London")
  expect_null(saved$PhysicalAddress$country)
  # The omitted part is not expected back, so a re-run is unchanged.
  expect_identical(senaite_create("laboratory", vals, dry_run = FALSE)$action,
                   "unchanged")
})

test_that("a sample template's point, type and flags save through restapi", {
  srv <- local_fake_registry(seed = list(
    samplepoint = list(seed_rec("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", title = "Ward A")),
    sampletype = list(seed_rec("cccccccccccccccccccccccccccccccc", title = "Stool", prefix = "STL")),
    analysisservice = list(seed_rec("dddddddddddddddddddddddddddddddd", title = "Colony count", Keyword = "colony_count")),
    samplecontainer = list(seed_rec("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", title = "Urine 50 mL")),
    samplepreservation = list(seed_rec("ffffffffffffffffffffffffffffffff", title = "None"))))
  r <- senaite_create("sampletemplate", list(
    title = "Stool template", samplepoint = "Ward A", sampletype = "Stool",
    composite = TRUE, sampling_required = TRUE,
    services = list(list(service = "colony_count", part_id = "1", hidden = FALSE)),
    partitions = list(list(part_id = "1", sampletype = "Stool",
                           container = "Urine 50 mL", preservation = "None"))),
    dry_run = FALSE)
  expect_identical(r$action, "create")
  saved <- srv$state$sampletemplate[[1L]]
  expect_identical(saved$samplepoint, "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")
  expect_identical(saved$sampletype, "cccccccccccccccccccccccccccccccc")
  expect_true(saved$composite)
  expect_true(saved$sampling_required)
  expect_identical(saved$partitions[[1L]]$sampletype,
                   "cccccccccccccccccccccccccccccccc")
})

test_that("an analysis profile's price fields and sample types save", {
  # These fields are invisible to the jsonapi serializer (verified live):
  # sen8r must diff and verify them through restapi instead.
  srv <- local_fake_registry(
    jsonapi_drop = list(analysisprofile = c("analysis_profile_price",
                                            "analysis_profile_vat",
                                            "sample_types")),
    seed = list(
    analysisservice = list(seed_rec("dddddddddddddddddddddddddddddddd", title = "Colony count", Keyword = "colony_count")),
    sampletype = list(seed_rec("cccccccccccccccccccccccccccccccc", title = "Stool", prefix = "STL"))))
  r <- senaite_create("analysisprofile", list(
    title = "Profile", profile_key = "PROF", commercial_id = "PROF-1",
    use_analysis_profile_price = TRUE, analysis_profile_price = 25,
    analysis_profile_vat = 20, sample_types = "Stool",
    services = "colony_count"), dry_run = FALSE)
  expect_identical(r$action, "create")
  saved <- srv$state$analysisprofile[[1L]]
  expect_identical(saved$commercial_id, "PROF-1")
  expect_true(saved$use_analysis_profile_price)
  # Decimal fields are sent as numeric text (SENAITE rejects JSON numbers).
  expect_identical(saved$analysis_profile_price, "25")
  expect_true("cccccccccccccccccccccccccccccccc" %in% unlist(saved$sample_types))
  expect_identical(senaite_create("analysisprofile", list(
    title = "Profile", profile_key = "PROF", commercial_id = "PROF-1",
    use_analysis_profile_price = TRUE, analysis_profile_price = 25,
    analysis_profile_vat = 20, sample_types = "Stool",
    services = "colony_count"), dry_run = FALSE)$action, "unchanged")
})

test_that("a worksheet template's method and instrument save via restapi follow-up", {
  srv <- local_fake_registry(seed = list(
    method = list(seed_rec("11111111111111111111111111111111", title = "Disk diffusion (CLSI)")),
    instrument = list(seed_rec("22222222222222222222222222222222", title = "Example AST reader"))))
  vals <- list(title = "Worksheet", restrict_to_method = "Disk diffusion (CLSI)",
               instrument = "Example AST reader", num_of_positions = 12)
  r <- senaite_create("worksheettemplate", vals, dry_run = FALSE)
  expect_identical(r$action, "create")
  saved <- srv$state$worksheettemplate[[1L]]
  expect_identical(saved$restrict_to_method, "11111111111111111111111111111111")
  expect_identical(saved$instrument, "22222222222222222222222222222222")
  expect_identical(senaite_create("worksheettemplate", vals, dry_run = FALSE)$action,
                   "unchanged")
})

test_that("a reference definition's flags and reference results save", {
  srv <- local_fake_registry(seed = list(
    analysisservice = list(seed_rec("dddddddddddddddddddddddddddddddd", title = "Colony count", Keyword = "colony_count"))))
  r <- senaite_create("referencedefinition", list(
    title = "Example reference", blank = FALSE, hazardous = TRUE,
    reference_results = list(list(service = "colony_count", result = "10",
                                  min = "0", max = "100", error = "10"))),
    dry_run = FALSE)
  expect_identical(r$action, "create")
  saved <- srv$state$referencedefinition[[1L]]
  expect_false(saved$Blank)
  expect_true(saved$Hazardous)
  expect_identical(saved$ReferenceResults[[1L]]$uid,
                   "dddddddddddddddddddddddddddddddd")
  expect_identical(saved$ReferenceResults[[1L]]$max, "100")
})

test_that("a lab contact's default department must be among its departments", {
  srv <- local_fake_registry(seed = list(department = list(
    seed_rec("33333333333333333333333333333333", title = "Microbiology", department_id = "MICRO"),
    seed_rec("44444444444444444444444444444444", title = "Chemistry", department_id = "CHEM"))))
  r <- senaite_create("labcontact", list(
    firstname = "Alice", surname = "Microbe",
    email_address = "alice@example.org",
    departments = "Microbiology;Chemistry",
    default_department = "Microbiology"), dry_run = FALSE)
  expect_identical(r$action, "create")
  saved <- srv$state$labcontact[[1L]]
  expect_identical(saved$DefaultDepartment, "33333333333333333333333333333333")
  expect_error(
    senaite_create("labcontact", list(
      firstname = "Bob", surname = "Chemist",
      email_address = "bob@example.org",
      departments = "Chemistry", default_department = "Microbiology"),
      dry_run = TRUE),
    "must be one of the values supplied in `departments`")
})

test_that("a symptom's gender and severity flag save, and bad genders are refused", {
  srv <- local_fake_registry()
  r <- senaite_create("symptom", list(code = "FEV", title = "Fever",
                                      gender = "f", severity_levels = TRUE),
                     dry_run = FALSE)
  expect_identical(r$action, "create")
  saved <- srv$state$symptom[[1L]]
  expect_identical(saved$gender, "f")
  expect_true(saved$severity_levels)
  expect_error(
    senaite_create("symptom", list(code = "X", title = "X", gender = "x"),
                   dry_run = TRUE),
    "must be one of")
})

test_that("a sample type's container type saves via restapi", {
  srv <- local_fake_registry(seed = list(
    samplematrix = list(seed_rec("55555555555555555555555555555555", title = "Stool")),
    containertype = list(seed_rec("66666666666666666666666666666666", title = "Urine cup"))))
  r <- senaite_create("sampletype", list(
    title = "Stool", prefix = "STL", min_volume = "5 ml",
    sample_matrix = "Stool", container_type = "Urine cup"),
    dry_run = FALSE)
  expect_identical(r$action, "create")
  saved <- srv$state$sampletype[[1L]]
  expect_identical(saved$container_type, "66666666666666666666666666666666")
  # The sticker-template datagrid is not modelled: it does not save through
  # the API (live-probed; see the registry comment on `sampletype`).
  expect_false("stickers" %in% senaite_fields("sampletype")$column)
})

test_that("descriptions save on containers, specs and AST panels", {
  srv <- local_fake_registry(seed = list(
    sampletype = list(seed_rec("cccccccccccccccccccccccccccccccc", title = "Stool", prefix = "STL")),
    containertype = list(seed_rec("66666666666666666666666666666666", title = "Urine cup"))))
  expect_identical(senaite_create("samplecontainer", list(
    title = "Urine 50 mL", description = "Sterile urine pot",
    containertype = "Urine cup"), dry_run = FALSE)$action, "create")
  expect_identical(srv$state$samplecontainer[[1L]]$description,
                   "Sterile urine pot")
  expect_identical(senaite_create("analysisspec", list(
    title = "Stool spec", sampletype = "Stool", description = "Spec desc"),
    dry_run = FALSE)$action, "create")
  expect_identical(srv$state$analysisspec[[1L]]$description, "Spec desc")
  expect_identical(senaite_create("astpanel", list(
    title = "Panel", method = "diffusion_disk", description = "Panel desc"),
    dry_run = FALSE)$action, "create")
  expect_identical(srv$state$astpanel[[1L]]$description, "Panel desc")
})

test_that("a calculation UID resolves back to its title on export", {
  srv <- local_fake_registry(seed = list(
    calculation = list(seed_rec("77777777777777777777777777777777", title = "Calc A"))))
  calc <- senaite_entity("method")$fields[
    vapply(senaite_entity("method")$fields, function(f) f$column == "calculations", logical(1))][[1L]]
  expect_identical(cell_text(calc, list("77777777777777777777777777777777"), "live146"),
                   "Calc A")
})

test_that("calculation is not writable but stays resolvable by title", {
  expect_false("calculation" %in% senaite_types(writable_only = TRUE)$type)
  expect_identical(nrow(senaite_fields("calculation")), 0L)
  expect_error(senaite_create("calculation", list(title = "Calc"), dry_run = FALSE),
               "no write support")
  srv <- local_fake_registry(seed = list(
    calculation = list(seed_rec("77777777777777777777777777777777", title = "Calc A"))))
  plan <- senaite_create("method", list(title = "M", calculations = "Calc A"),
                         dry_run = TRUE)
  expect_identical(plan$payload$Calculations[[1L]],
                   "77777777777777777777777777777777")
})
