# Test data for disposable instances: patients, samples, workflow transitions
# and results. Every function refuses a profile that is not marked
# `test_instance = TRUE`, so it can never write into a production LIMS.
#
# Creation routes (probed on the test instance; see the developer article):
#   - Patient: restapi POST <site>/patients with `@type: Patient`. The schema's
#     `description` must be present (an empty string), otherwise the
#     deserializer fails with "Object is of wrong type".
#   - Sample: jsonapi `create` with portal_type AnalysisRequest, parent_path
#     clients/<client>, Client/Contact/SampleType UIDs and Analyses = UID list.
#   - Workflow: plone.restapi POST <object>/@workflow/<transition>.
#   - Results: jsonapi `update/<analysis uid>` with Result = value, or a form
#     `Result:list` for multi-valued results.

# Refuse a profile that is not marked as a test instance. Returns the auth.
test_instance_auth <- function(profile) {
  auth <- senaite_credentials(profile)
  if (!isTRUE(auth$test_instance)) {
    stop("Test data can only be written to a profile marked ",
         "`test_instance = TRUE` (see senaite_set_profile()).",
         call. = FALSE)
  }
  auth
}

# Match one readable value in a collection (case-insensitive), erroring when
# there is no match or more than one.
match_one <- function(records, field, value, what) {
  hits <- Filter(function(r) same_text(r[[field]] %||% "", value), records)
  if (!length(hits)) {
    stop("No '", what, "' with ", field, " = '", value, "'.", call. = FALSE)
  }
  uids <- unique(vapply(hits, function(r) r$uid %||% NA_character_, character(1)))
  if (length(uids) > 1L) {
    stop("Ambiguous '", what, "' for ", field, " = '", value, "'.", call. = FALSE)
  }
  hits[[1L]]
}

# Resolve a reference given as a UID or a readable value on one or more fields.
resolve_or_match <- function(type, value, fields, profile) {
  if (is.null(value) || !nzchar(trimws(as.character(value)))) return(NULL)
  value <- trimws(as.character(value))
  records <- cached_records(type, profile)
  if (grepl("^[0-9a-f]{32}$", value)) {
    hit <- Filter(function(r) identical(r$uid, value), records)
    if (length(hit)) return(hit[[1L]])
  }
  for (f in fields) {
    ambiguous <- NULL
    hit <- tryCatch(match_one(records, f, value, type), error = function(e) {
      if (grepl("^Ambiguous", conditionMessage(e))) ambiguous <<- e
      NULL
    })
    if (!is.null(hit)) return(hit)
    if (!is.null(ambiguous)) stop(ambiguous)
  }
  stop("No '", type, "' matches '", value, "' on ", paste(fields, collapse = "/"),
       ".", call. = FALSE)
}

#' Create a patient (test instances only)
#'
#' Creates a patient in the `patients` folder, or returns the existing patient
#' with the same medical record number. Refuses a profile that is not marked
#' `test_instance = TRUE`.
#'
#' This is find-or-create by MRN and is safe to re-run: an existing patient is
#' returned with `action = "unchanged"` and its stored fields are **not**
#' updated, even if the arguments differ.
#'
#' @param mrn Medical record number (the natural key).
#' @param firstname,surname Patient names.
#' @param sex,gender One of `"m"`, `"f"` or `""` (not specified).
#' @param birthdate Date of birth (`"YYYY-MM-DD"`), or `NULL`.
#' @param marital_status One of `"S"`, `"M"`, `"D"`, `"W"` or `"UNK"`.
#' @param email,phone Contact details.
#' @param profile Connection profile.
#' @returns A list with `uid`, `id`, `mrn` and `action` (`"create"` or
#'   `"unchanged"`).
#' @examples
#' \dontrun{
#' senaite_create_patient("MRN-001", firstname = "Ada", surname = "Lovelace",
#'   profile = "sandbox")
#' }
#' @export
senaite_create_patient <- function(mrn, firstname = "Test", surname = "Patient",
                                   sex = "f", gender = "f", birthdate = NULL,
                                   marital_status = "UNK", email = NULL,
                                   phone = NULL,
                                   profile = senaite_default_profile()) {
  auth <- test_instance_auth(profile)
  senaite_require_addon("patient", profile)
  if (!is.character(mrn) || length(mrn) != 1L || !nzchar(trimws(mrn))) {
    stop("`mrn` must be a non-empty string.", call. = FALSE)
  }
  mrn <- trimws(mrn)
  existing <- Filter(function(p) same_text(p$mrn %||% "", mrn),
                     senaite_get("patient", complete = TRUE, profile = profile,
                                 verbose = FALSE))
  if (length(existing)) {
    return(list(uid = existing[[1L]]$uid, id = existing[[1L]]$id,
                mrn = mrn, action = "unchanged"))
  }
  body <- list(`@type` = "Patient", description = "", mrn = mrn,
               firstname = firstname, lastname = surname,
               sex = sex, gender = gender, marital_status = marital_status)
  if (!is.null(birthdate)) body$birthdate <- as.character(birthdate)
  if (!is.null(email)) body$email <- email
  if (!is.null(phone)) body$phone <- phone
  res <- senaite_request("POST", paste0(auth$base_url, "/patients"), auth,
                         body = body, encoding = "json")
  uid <- res$UID %||% res$uid
  saved <- Filter(function(p) identical(p$uid, uid),
                  senaite_get("patient", complete = TRUE, profile = profile,
                              verbose = FALSE))
  if (!length(saved) || !same_text(saved[[1L]]$mrn %||% "", mrn)) {
    stop("Patient ", mrn, " was not saved as sent. Check SENAITE before retrying.",
         call. = FALSE)
  }
  list(uid = uid, id = saved[[1L]]$id, mrn = mrn, action = "create")
}

#' Create a sample (test instances only)
#'
#' Creates an analysis request for a client with the given analyses, and
#' optionally links or creates a patient. Refuses a profile that is not marked
#' `test_instance = TRUE`.
#'
#' **Not idempotent**: every call creates a new sample. Re-running with the
#' same arguments creates another sample (the linked patient is reused by
#' MRN). Store the returned UID/`getId` if you need to refer to this sample.
#'
#' @param client Client title, client ID or UID.
#' @param sample_type Sample type title, prefix or UID.
#' @param services Analysis service keywords, titles or UIDs (a character
#'   vector).
#' @param contact Client contact email or UID, or `NULL` for the client's
#'   first contact.
#' @param date_sampled Sampling date (`"YYYY-MM-DD"`).
#' @param priority Integer priority, `1` (highest) to `5`.
#' @param patient Optional patient: a medical record number, or a list with
#'   `mrn`, `fullname`, `birthdate`, `sex` and `gender` (the patient is linked
#'   by MRN and created from the details if it does not exist).
#' @param profile Connection profile.
#' @returns The created sample record (a list with `uid`, `getId`, `url` and
#'   `review_state`).
#' @examples
#' \dontrun{
#' # A complete disposable workflow: patient, sample, results, verify.
#' senaite_create_patient("MRN-001", firstname = "Ada", surname = "Lovelace",
#'                        profile = "sandbox")
#' s <- senaite_create_sample(
#'   client = "EXH", sample_type = "Whole blood",
#'   services = c("haemoglobin", "total_white_cell_count"),
#'   patient = "MRN-001", priority = 1L, profile = "sandbox"
#' )
#' senaite_do_transition(s, "receive", profile = "sandbox")
#' senaite_set_results(s, list(haemoglobin = "13.5", total_white_cell_count = "6.2"),
#'                     submit = TRUE, profile = "sandbox")
#' }
#' @export
senaite_create_sample <- function(client, sample_type, services,
                                  contact = NULL,
                                  date_sampled = format(Sys.Date(), "%Y-%m-%d"),
                                  priority = 3L, patient = NULL,
                                  profile = senaite_default_profile()) {
  auth <- test_instance_auth(profile)
  client_rec <- resolve_or_match("client", client, c("ClientID", "title"), profile)
  st_rec <- resolve_or_match("sampletype", sample_type, c("title", "prefix"), profile)
  if (!is.character(services) || !length(services)) {
    stop("`services` must be a non-empty character vector.", call. = FALSE)
  }
  svc_uids <- vapply(services, function(s) {
    rec <- resolve_or_match("analysisservice", s, c("Keyword", "getKeyword", "title"), profile)
    rec$uid
  }, character(1))
  if (is.null(contact)) {
    contacts <- senaite_get("contact", complete = TRUE, profile = profile,
                            verbose = FALSE)
    own <- Filter(function(c) {
      parent <- c$parent_uid %||% ""
      identical(parent, client_rec$uid)
    }, contacts)
    contact_uid <- if (length(own)) own[[1L]]$uid else NULL
  } else {
    contact_uid <- resolve_or_match("contact", contact, c("EmailAddress", "email_address"), profile)$uid
  }

  body <- list(portal_type = "AnalysisRequest",
               parent_path = paste0(site_path(auth), "/clients/", client_rec$id),
               Client = client_rec$uid, SampleType = st_rec$uid,
               DateSampled = as.character(date_sampled),
               Priority = as.character(priority),
               Analyses = unname(as.list(svc_uids)))
  if (!is.null(contact_uid)) body$Contact <- contact_uid
  if (!is.null(patient)) {
    info <- if (is.character(patient)) list(mrn = patient) else patient
    if (is.null(info$mrn)) stop("`patient` needs an `mrn`.", call. = FALSE)
    body$MedicalRecordNumber <- info$mrn
    if (!is.null(info$fullname)) body$PatientFullName <- info$fullname
    if (!is.null(info$birthdate)) body$DateOfBirth <- as.character(info$birthdate)
    if (!is.null(info$sex)) body$Sex <- info$sex
    if (!is.null(info$gender)) body$Gender <- info$gender
  }
  res <- senaite_post_json("create", auth, body, encoding = "json")
  if (!is.null(res$message) && !isTRUE(res$success)) {
    stop("Sample was not created: ", res$message, call. = FALSE)
  }
  sample <- res$items[[1L]]
  if (is.null(sample) || is.null(sample$uid)) {
    stop("Sample create returned no object. Check SENAITE before retrying.",
         call. = FALSE)
  }
  # The create response is not the full record (no getId), so read it back.
  rec <- senaite_get_record(sample$uid, profile)
  rec$getId <- rec$getId %||% rec$id
  rec
}

# The URL of an object given a record, UID or URL.
object_url <- function(x, profile) {
  if (is.list(x)) return(x$url)
  x <- as.character(x)[1L]
  if (grepl("^https?://", x)) return(x)
  senaite_get_record(x, profile)$url
}

#' Perform a workflow transition (test instances only)
#'
#' Reads the object's available transitions and performs the requested one.
#' Refuses a profile that is not marked `test_instance = TRUE`.
#'
#' @details
#' The available transitions are read from the object's workflow before the
#' request; an unavailable action fails with the list of valid ids. The new
#' review state is returned, so a pipeline can assert `received`, `verified` or
#' `published`. This is a test-data helper: it refuses a profile that is not
#' marked `test_instance = TRUE`.
#'
#' The transition is performed once. Repeating the call errors if that
#' transition is no longer available from the new state — check the object's
#' review state before re-running a script that includes this step.
#'
#' @param x A UID, URL or record of the object (e.g. a sample or an analysis).
#' @param action Transition id, e.g. `"receive"`, `"submit"` or `"verify"`.
#' @param comment Optional transition comment.
#' @param profile Connection profile.
#' @returns The object's review state after the transition.
#' @examples
#' \dontrun{
#' senaite_do_transition(sample_uid, "receive", profile = "sandbox")
#' }
#' @export
senaite_do_transition <- function(x, action, comment = "",
                                  profile = senaite_default_profile()) {
  auth <- test_instance_auth(profile)
  url <- object_url(x, profile)
  state <- perform_transition(url, action, auth, comment)
  if (is.na(state) && !is.list(x) && grepl("^[0-9a-f]{32}$", as.character(x)[1L])) {
    state <- senaite_get_record(as.character(x)[1L], profile)$review_state
  }
  state
}

#' Set results on a sample's analyses (test instances only)
#'
#' Writes a result to each named analysis and optionally submits the analyses.
#' Refuses a profile that is not marked `test_instance = TRUE`.
#'
#' @details
#' Only analyses whose keyword appears in `results` are touched; the others are
#' left alone. A vector value is written as a multi-valued `Result:list` form
#' field, which is what SENAITE uses for identification and multi-select
#' services. With `submit = TRUE` the analysis is submitted only when that
#' transition is currently available. The result reports each analysis's
#' keyword, value and review state.
#'
#' Setting a result overwrites the previous one while the analysis is still
#' editable. Once an analysis has been submitted/verified, SENAITE may refuse
#' further result writes, so a workflow that submits should not expect to
#' re-run this step unchanged afterwards.
#'
#' @param sample A sample record or UID.
#' @param results A named character vector or list, analysis keyword to result.
#'   A multi-valued result (e.g. identification) can be a character vector.
#' @param submit If `TRUE`, submit each analysis after setting its result.
#' @param profile Connection profile.
#' @returns A data.table with `keyword`, `result` and `state` per analysis.
#' @examples
#' \dontrun{
#' # One result per keyword; a multi-valued result is a character vector.
#' senaite_set_results(
#'   sample_uid,
#'   list(haemoglobin = "13.5",
#'        senaite_ast_identification = c("Escherichia coli", "Klebsiella pneumoniae")),
#'   submit = TRUE, profile = "sandbox"
#' )
#' }
#' @export
senaite_set_results <- function(sample, results, submit = FALSE,
                                profile = senaite_default_profile()) {
  auth <- test_instance_auth(profile)
  s <- if (is.list(sample)) sample else senaite_get_record(sample, profile)
  if (is.null(names(results))) stop("`results` must be named by analysis keyword.", call. = FALSE)
  analyses <- s$Analyses %||% list()
  rows <- list()
  for (a in analyses) {
    uid <- if (is.list(a)) a$uid else a
    rec <- senaite_get_record(uid, profile)
    keyword <- rec$getKeyword %||% rec$Keyword
    if (!keyword %in% names(results)) next
    value <- results[[keyword]]
    r <- if (identical(rec$ResultType, "multiselect") || length(value) > 1L) {
      form <- list()
      for (v in as.character(value)) {
        form[[length(form) + 1L]] <- v
        names(form)[length(form)] <- "Result:list"
      }
      senaite_post_json(paste0("update/", uid), auth, form, encoding = "form")
    } else {
      senaite_post_json(paste0("update/", uid), auth,
                        list(Result = as.character(value)), encoding = "json")
    }
    state <- rec$review_state
    if (isTRUE(submit)) {
      wf <- senaite_request("GET", paste0(rec$url, "/@workflow"), auth)
      avail <- vapply(wf$transitions %||% list(),
                      function(t) sub(".*/", "", t$`@id` %||% ""), character(1))
      if ("submit" %in% avail) {
        senaite_request("POST", paste0(rec$url, "/@workflow/submit"), auth,
                        body = list(comment = "sen8r test data"), encoding = "json")
      }
      state <- senaite_get_record(uid, profile)$review_state
    }
    rows[[length(rows) + 1L]] <- data.frame(
      keyword = keyword, result = paste(as.character(value), collapse = ","),
      state = state, stringsAsFactors = FALSE)
  }
  if (!length(rows)) {
    return(data.table::data.table(keyword = character(), result = character(),
                                  state = character()))
  }
  data.table::as.data.table(do.call(rbind, rows))
}

#' Generate test data (test instances only)
#'
#' Creates `n` patients and samples with random analyses and results, and a
#' microbiology subset. Deterministic for a given seed (object values, not
#' object ids). Refuses a profile that is not marked `test_instance = TRUE`.
#'
#' @details
#' The generator uses the instance's own metadata: the first client, its sample
#' types, and its services. Every fifth sample is microbiology-themed and uses
#' `gram_stain`/`colony_count` when those services exist, otherwise the
#' instance's microbiology/culture services. Values are
#' deterministic for a seed, but UIDs and object ids are assigned by SENAITE, so
#' they differ between runs. It creates patients, samples, a `receive`
#' transition and results, and refuses a profile that is not a test instance.
#'
#' **Not idempotent**: every run creates new samples (patients are reused by
#' their deterministic MRN when the same `seed`/`prefix` is used). Bump the
#' prefix or roll the instance back between runs if you need isolation.
#'
#' @param n Number of samples to create.
#' @param seed Random seed.
#' @param prefix Name prefix for patients and medical record numbers.
#' @param profile Connection profile.
#' @returns A data.table summarising the created samples.
#' @examples
#' \dontrun{
#' # Deterministic: the same seed and instance metadata give the same values.
#' run <- senaite_generate_test_data(n = 50, seed = 42, profile = "sandbox")
#' run[, .(samples = .N, patients = uniqueN(patient_mrn))]
#' }
#' @export
senaite_generate_test_data <- function(n = 10L, seed = 1L, prefix = "SEN8R",
                                       profile = senaite_default_profile()) {
  test_instance_auth(profile)
  # Seed locally: restore the caller's RNG state afterwards.
  old_seed <- if (exists(".Random.seed", envir = globalenv())) {
    get(".Random.seed", envir = globalenv())
  } else NULL
  on.exit({
    if (is.null(old_seed)) {
      if (exists(".Random.seed", envir = globalenv())) rm(".Random.seed", envir = globalenv())
    } else assign(".Random.seed", old_seed, envir = globalenv())
  }, add = TRUE)
  set.seed(seed)
  types <- senaite_get("sampletype", complete = TRUE, profile = profile, verbose = FALSE)
  types <- Filter(function(t) nzchar(t$title %||% ""), types)
  tkeys <- vapply(types, function(t) t$title, character(1))
  types <- types[!duplicated(tkeys) & !duplicated(tkeys, fromLast = TRUE)]
  svcs <- senaite_get("analysisservice", complete = TRUE, profile = profile, verbose = FALSE)
  svcs <- Filter(function(s) nzchar(s$Keyword %||% ""), svcs)
  skeys <- vapply(svcs, function(s) s$Keyword, character(1))
  svcs <- svcs[!duplicated(skeys) & !duplicated(skeys, fromLast = TRUE)]
  clients <- senaite_get("client", complete = TRUE, profile = profile, verbose = FALSE)
  client_key <- if (length(clients)) clients[[1L]]$client_id %||% clients[[1L]]$title else "client"
  first <- c("Ada", "Ben", "Cleo", "Dan", "Eve", "Finn", "Gus", "Hana", "Ivan", "Jo")
  last <- c("Adeyemi", "Bauer", "Castillo", "Dubois", "Evans", "Fischer",
            "Garcia", "Hassan", "Ibrahim", "Jensen")
  # `from` wrapped around a vector's end.
  wrap <- function(v, from, k) v[(from - 1L + seq_len(k) - 1L) %% length(v) + 1L]
  rows <- list()
  for (i in seq_len(n)) {
    mrn <- sprintf("%s-%s-%04d", prefix, seed, i)
    pfirst <- first[(i - 1L) %% length(first) + 1L]
    plast <- last[(i * 3L - 3L) %% length(last) + 1L]
    psex <- if (i %% 2L) "f" else "m"
    patient <- senaite_create_patient(
      mrn = mrn, firstname = pfirst, surname = plast,
      sex = psex, gender = psex,
      birthdate = sprintf("%04d-01-01", 1940L + (i * 7L) %% 60L),
      profile = profile)
    st <- types[[(i - 1L) %% length(types) + 1L]]
    micro <- i %% 5L == 0L
    chosen <- if (micro) {
      m <- Filter(function(s) s$Keyword %in% c("gram_stain", "colony_count"), svcs)
      if (!length(m)) {
        # No dedicated microbiology services: use the instance's own
        # microbiology/culture services (e.g. the example lab's C/S tests).
        m <- Filter(function(s) {
          grepl("micro|culture", s$getCategoryTitle %||% "", ignore.case = TRUE)
        }, svcs)
      }
      if (length(m)) wrap(m, (i * 5L) %% length(m) + 1L, min(2L, length(m))) else m
    } else {
      wrap(svcs, (i * 5L) %% length(svcs) + 1L, min(2L, length(svcs)))
    }
    chosen <- chosen[!duplicated(vapply(chosen, function(s) s$Keyword, character(1)))]
    if (!length(chosen)) chosen <- svcs[1L]
    sample <- senaite_create_sample(
      client = client_key, sample_type = st$title,
      services = vapply(chosen, function(s) s$Keyword, character(1)),
      date_sampled = format(Sys.Date() - (i %% 30L), "%Y-%m-%d"),
      priority = (i %% 5L) + 1L,
      patient = list(mrn = mrn, fullname = paste(pfirst, plast),
                     sex = psex, gender = psex),
      profile = profile)
    senaite_do_transition(sample, "receive", profile = profile)
    results <- list()
    for (s in chosen) {
      results[[s$Keyword]] <- if (identical(s$Keyword, "gram_stain")) {
        if (i %% 2L) "positive" else "negative"
      } else if (identical(s$ResultType, "numeric")) {
        as.character(if (i %% 4L == 0L) 999 else 5)
      } else if (identical(s$ResultType, "select") && length(s$ResultOptions)) {
        as.character(s$ResultOptions[[1L]]$ResultValue %||% "positive")
      } else {
        "positive"
      }
    }
    res <- tryCatch(senaite_set_results(sample$uid, results, submit = TRUE,
                                       profile = profile),
                    error = function(e) NULL)
    state <- senaite_get_record(sample$uid, profile)$review_state
    rows[[length(rows) + 1L]] <- data.frame(
      patient_mrn = mrn, sample_id = sample$getId, sample_type = st$title,
      analyses = length(chosen), results = if (is.null(res)) 0L else nrow(res),
      state = state, stringsAsFactors = FALSE)
  }
  data.table::as.data.table(do.call(rbind, rows))
}
