# Shared harness for the Phase 1 write-path spikes.
#
# These scripts probe how the SENAITE 2.6 API saves each kind of field, so the
# write engine (Phase 3) can be built on verified methods. They CREATE objects
# on a TEST instance. Every object is named with test_prefix() so it is easy to
# find and deactivate; the API cannot delete most of them. Roll the test VM back
# to its template afterwards.
#
# Run from the package root, one spike at a time, e.g.:
#
#   KEYRING_PASSPHRASE=... SEN8R_SPIKE_CONFIRM=1 \
#     Rscript dev/spikes/01-dx-write-matrix.R
#
# The profile comes from SEN8R_TEST_PROFILE (default "default"). On Linux the
# file keyring is unlocked non-interactively from KEYRING_PASSPHRASE; the
# passphrase is never written to a file or log. Results are saved as CSV under
# dev/spikes/results/ and summarised in the developer article.

if (!"sen8r" %in% loadedNamespaces()) pkgload::load_all(quiet = TRUE)

# test_prefix() lives in the live-test helper; reuse it so spike objects share
# the naming convention of the live tests.
source(file.path("tests", "testthat", "helper-live.R"), local = TRUE)

spike_profile <- function() Sys.getenv("SEN8R_TEST_PROFILE", "default")

# Resolve credentials, unlocking the Linux file keyring without a prompt when
# KEYRING_PASSPHRASE is set. Never log or print the password.
spike_auth <- function(profile = spike_profile()) {
  pass <- Sys.getenv("KEYRING_PASSPHRASE")
  if (nzchar(pass) && Sys.info()[["sysname"]] == "Linux") {
    backend <- sen8r:::senaite_backend()
    if (backend$keyring_is_locked()) backend$keyring_unlock(password = pass)
  }
  sen8r:::senaite_credentials(profile)
}

# Safety guard: spikes write, so confirm the target. Interactive sessions ask;
# non-interactive runs need SEN8R_SPIKE_CONFIRM=1.
spike_confirm_target <- function(auth) {
  msg <- paste0("Spikes will CREATE objects on: ", auth$base_url,
                " (user ", auth$username, ")")
  if (interactive()) {
    ans <- readline(paste0(msg, "\nType 'yes' to continue: "))
    if (!identical(tolower(trimws(ans)), "yes")) stop("Aborted.", call. = FALSE)
  } else if (!identical(Sys.getenv("SEN8R_SPIKE_CONFIRM"), "1")) {
    stop(msg, "\nSet SEN8R_SPIKE_CONFIRM=1 to run non-interactively.", call. = FALSE)
  }
  message(msg)
  invisible(auth)
}

# URL builders -------------------------------------------------------------

api_url <- function(path, auth, query = list()) {
  sen8r:::construct_senaite_url(path, query, auth$base_url)
}
rest_url <- function(path, auth) {
  paste0(sub("/+$", "", auth$base_url), "/", sub("^/+", "", path))
}

# One HTTP request. Never retried. Returns status, raw text and parsed JSON
# (NULL when the body is not JSON). Does not stop on HTTP errors, so a spike
# can record a failed attempt and move on.
spike_http <- function(method, url, auth, body = NULL,
                       encoding = c("json", "form", "none", "raw"),
                       accept = "application/json", handle = NULL) {
  encoding <- match.arg(encoding)
  cfg <- list(
    httr::authenticate(auth$username, auth$password, type = "basic"),
    httr::accept(accept),
    httr::config(followlocation = 0L)
  )
  if (!is.null(body) && encoding == "json") {
    payload <- jsonlite::toJSON(body, auto_unbox = TRUE, null = "null",
                                na = "null", digits = NA)
    cfg <- c(cfg, list(httr::content_type_json(),
                       body = charToRaw(enc2utf8(as.character(payload)))))
  } else if (!is.null(body) && encoding == "raw") {
    # body is already a JSON string (used to force float formatting)
    cfg <- c(cfg, list(httr::content_type_json(),
                       body = charToRaw(enc2utf8(body))))
  } else if (!is.null(body) && encoding == "form") {
    cfg <- c(cfg, list(body = spike_normalize_form(body), encode = "form"))
  }
  verb <- getExportedValue("httr", toupper(method))
  args <- c(list(url), cfg)
  if (!is.null(handle)) args <- c(args, list(handle = handle))
  response <- do.call(verb, args)
  text <- httr::content(response, as = "text", encoding = "UTF-8")
  json <- if (nzchar(trimws(text)) && jsonlite::validate(text)) {
    jsonlite::fromJSON(text, simplifyVector = FALSE)
  } else NULL
  list(status = httr::status_code(response), text = text, json = json,
       handle = response$handle)
}

# jsonapi create / update --------------------------------------------------

spike_create <- function(auth, portal_type, parent_path, fields,
                         encoding = c("json", "form")) {
  body <- c(list(portal_type = portal_type, parent_path = parent_path), fields)
  spike_http("POST", api_url("create", auth), auth, body, match.arg(encoding))
}
spike_update <- function(auth, uid, fields, encoding = c("json", "form")) {
  spike_http("POST", api_url(paste0("update/", uid), auth), auth, fields,
             match.arg(encoding))
}

# plone.restapi create / patch / delete ------------------------------------

spike_rest_create <- function(auth, folder, body) {
  spike_http("POST", rest_url(folder, auth), auth, body, "json")
}
spike_rest_patch <- function(auth, path, body) {
  spike_http("PATCH", rest_url(path, auth), auth, body, "json")
}
spike_rest_get <- function(auth, path, accept = "application/json") {
  spike_http("GET", rest_url(path, auth), auth, accept = accept)
}
spike_rest_delete <- function(auth, path) {
  spike_http("DELETE", rest_url(path, auth), auth)
}

# Read-back ----------------------------------------------------------------

# Read one record by UID. Add-on folder objects are not cataloged, so GET <uid>
# can fail for them; fall back to the type endpoint and filter by UID.
spike_read <- function(auth, uid, type_endpoint = NULL) {
  res <- spike_http("GET", api_url(uid, auth, list(complete = "yes")), auth)
  if (res$status == 200 && !is.null(res$json) && !is.null(res$json$uid)) {
    return(res$json)
  }
  if (!is.null(type_endpoint)) {
    col <- spike_http("GET",
      api_url(type_endpoint, auth, list(complete = "yes", limit = 5000)), auth)
    if (col$status == 200 && !is.null(col$json$items)) {
      hit <- Filter(function(x) identical(x$uid, uid), col$json$items)
      if (length(hit)) return(hit[[1]])
    }
  }
  NULL
}

# Extract the new UID from a create response. jsonapi returns items[[1]]$uid;
# plone.restapi returns the object itself with UID.
spike_uid <- function(res) {
  j <- res$json
  if (is.null(j)) return(NULL)
  if (!is.null(j$items) && length(j$items) && !is.null(j$items[[1]]$uid)) {
    return(j$items[[1]]$uid)
  }
  j$UID %||% j$uid %||% NULL
}

# Naming and results -------------------------------------------------------

spike_prefix <- test_prefix()
spike_name <- function(suffix) paste0(spike_prefix, "-", suffix)

.spike_results <- new.env(parent = emptyenv())
.spike_results$rows <- list()

# Record one attempt. `ok` is the verification verdict; `detail` is free text.
spike_record <- function(spike, question, method, object = NA_character_,
                         uid = NA_character_, status = NA_integer_,
                         ok = NA, detail = "") {
  .spike_results$rows[[length(.spike_results$rows) + 1L]] <- data.frame(
    spike = spike, question = question, method = method, object = object,
    uid = uid, status = as.integer(status), ok = ok, detail = detail,
    stringsAsFactors = FALSE
  )
  verdict <- if (isTRUE(ok)) "OK " else if (isFALSE(ok)) "FAIL" else "-- "
  message(sprintf("  [%s] %-28s %-12s %s", verdict, method,
                  ifelse(is.na(status), "", paste0("HTTP ", status)), detail))
}

spike_save <- function(name) {
  rows <- .spike_results$rows
  if (!length(rows)) {
    message("No results to save for ", name)
    return(invisible(NULL))
  }
  df <- do.call(rbind, rows)
  dir <- file.path("dev", "spikes", "results")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(dir, paste0(name, ".csv"))
  utils::write.csv(df, path, row.names = FALSE, na = "")
  message("Saved ", nrow(df), " results to ", path)
  invisible(df)
}

# Compare a saved record against expected field values. Returns a logical and
# records a detail string. Reference fields read back as lists with $uid.
spike_verify <- function(saved, expected) {
  if (is.null(saved)) return(list(ok = FALSE, detail = "read-back returned NULL"))
  bad <- character()
  for (key in names(expected)) {
    want <- expected[[key]]
    got <- saved[[key]]
    if (is.list(want) && !is.null(want$uid)) {
      same <- is.list(got) && identical(got$uid, want$uid)
    } else if (is.list(want) && length(want) && is.character(want[[1]])) {
      # a list of UIDs may read back as a list of {uid,...} or of strings
      got_uids <- if (is.list(got)) {
        vapply(got, function(x) {
          if (is.list(x)) (x$uid %||% NA_character_) else as.character(x)
        }, character(1))
      } else if (is.character(got)) got else character()
      same <- setequal(got_uids, unlist(want))
    } else {
      if (is.logical(want) && length(want) == 1L && !is.na(want)) {
        # DX booleans read back as true or null, never false
        same <- identical(isTRUE(got), want)
      } else {
        same <- identical(got, want) || identical(as.character(got), as.character(want))
      }
    }
    if (!same) bad <- c(bad, key)
  }
  list(ok = !length(bad),
       detail = if (length(bad)) paste("mismatch:", paste(bad, collapse = ",")) else "verified")
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Save the exact read-back records so the observed field shapes can be
# inspected and quoted in the developer article.
spike_save_records <- function(name, records) {
  dir <- file.path("dev", "spikes", "results")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(dir, paste0(name, "-records.json"))
  jsonlite::write_json(records, path, auto_unbox = TRUE, pretty = TRUE,
                       null = "null", na = "null")
  message("Saved read-back records to ", path)
}

# A short, unique code for natural-key fields (department code, abbreviation).
# Counter + time keeps codes short (no truncation) and unique within a run.
.spike_code_n <- 0L
spike_code <- function(n = NULL) {
  .spike_code_n <<- .spike_code_n + 1L
  paste0("ZZ", format(Sys.time(), "%H%M%S"), sprintf("%02d", .spike_code_n))
}

# Build a form body with repeated keys (Zope :list marshalling). httr's form
# encoder needs each element to be a scalar, so repeat the name per value.
spike_form_list <- function(body, key, values) {
  extra <- setNames(as.list(values), rep(key, length(values)))
  c(body, extra)
}

# httr's form encoder needs every value to be a scalar. Expand character
# vectors and lists of scalars into repeated keys (Zope's default multi-value
# marshalling). A list of lists (a data grid) cannot be form-encoded this way;
# use :records marshalling for those.
spike_normalize_form <- function(body) {
  out <- list()
  add <- function(nm, v) {
    out[[length(out) + 1L]] <<- v
    names(out)[length(out)] <<- nm
  }
  for (nm in names(body)) {
    v <- body[[nm]]
    if (is.list(v) && length(v) && is.list(v[[1]])) {
      stop("Field '", nm, "' is a data grid; use :records form marshalling.",
           call. = FALSE)
    }
    if (is.list(v) || length(v) > 1L) {
      for (item in v) add(nm, item)
    } else {
      add(nm, v)
    }
  }
  out
}