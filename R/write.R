# The write engine. Agnostic: it is driven entirely by the registry's entity
# and field specs. For each row it resolves readable references to UIDs, finds
# any existing object by its natural key, creates or updates with one request,
# then reads the object back and verifies every field. A POST is never retried.

# Per-session cache of downloaded reference/target collections.
.write_cache <- new.env(parent = emptyenv())

# Fallback reference records (from workbook rows during a dry run), so a
# reference to an object created in the same import can be planned.
.write_ref_fallback <- new.env(parent = emptyenv())

write_cache_clear <- function() {
  rm(list = ls(.write_cache), envir = .write_cache)
  invisible(NULL)
}

set_ref_fallback <- function(type, records) {
  .write_ref_fallback[[type]] <- records
  invisible(NULL)
}
clear_ref_fallback <- function() {
  rm(list = ls(.write_ref_fallback), envir = .write_ref_fallback)
  invisible(NULL)
}

# Download all records of a type once per instance (for lookups/matching).
cached_records <- function(type, profile) {
  auth <- senaite_credentials(profile)
  key <- paste(auth$base_url, type, sep = "|")
  if (is.null(.write_cache[[key]])) {
    .write_cache[[key]] <- senaite_get(type, complete = TRUE,
                                     profile = profile, verbose = FALSE)
  }
  .write_cache[[key]]
}

# Site root path from the profile URL; container paths are resolved against it,
# never hard-coded with /senaite.
site_path <- function(auth) {
  sub("/+$", "", httr2::url_parse(auth$base_url)$path)
}
entity_parent_path <- function(entity, auth, values = NULL, profile = NULL) {
  # A nested entity (e.g. a client contact) lives inside another object whose
  # path comes from a reference field in the row.
  if (!is.null(entity$parent_field) && !is.null(values)) {
    ref <- values[[entity$parent_field]]
    if (!is.null(ref) && nzchar(trimws(as.character(ref)))) {
      f <- field_by_column(entity, entity$parent_field)
      uid <- resolve_ref(ref, f, profile)
      target <- senaite_entity(f$to)
      rec <- Filter(function(r) identical(r$uid, uid), cached_records(f$to, profile))
      if (length(rec) && !is.null(rec[[1L]]$path)) return(rec[[1L]]$path)
    }
  }
  paste0(site_path(auth), "/", entity$folder)
}

field_by_column <- function(entity, column) {
  hit <- Filter(function(f) identical(f$column, column), entity$fields)
  if (length(hit)) hit[[1L]] else NULL
}

# Case-insensitive, trimmed equality used for natural keys and reference matches.
same_text <- function(a, b) {
  identical(tolower(trimws(as.character(a))), tolower(trimws(as.character(b))))
}

# Convert a raw cell value to the field's kind (references handled separately).
convert_value <- function(field, value) {
  switch(field$kind,
    text = trimws(as.character(value)),
    choice = trimws(as.character(value)),
    date = trimws(as.character(value)),
    boolean = {
      v <- tolower(trimws(as.character(value)))
      if (v %in% c("true", "1", "yes")) TRUE
      else if (v %in% c("false", "0", "no")) FALSE
      else stop("Field '", field$column, "' must be a boolean.", call. = FALSE)
    },
    integer = {
      x <- suppressWarnings(as.integer(value))
      if (is.na(x)) stop("Field '", field$column, "' must be a whole number.", call. = FALSE)
      x
    },
    number = {
      x <- suppressWarnings(as.numeric(value))
      if (is.na(x)) stop("Field '", field$column, "' must be a number.", call. = FALSE)
      x
    },
    trimws(as.character(value))
  )
}

# Resolve one reference value to a target UID by matching a readable field.
resolve_ref <- function(value, field, profile) {
  target <- senaite_entity(field$to)
  if (is.null(target)) {
    stop("Reference target '", field$to, "' has no write spec.", call. = FALSE)
  }
  match_field <- field_by_column(target, field$match)
  if (is.null(match_field)) {
    stop("Match column '", field$match, "' not found on '", field$to, "'.", call. = FALSE)
  }
  read_key <- match_field$read
  records <- c(cached_records(field$to, profile),
               .write_ref_fallback[[field$to]] %||% list())
  hits <- Filter(function(r) same_text(r[[read_key]] %||% "", value), records)
  # Identical records (e.g. the same planned object seen twice) are not ambiguous.
  uids <- unique(vapply(hits, function(r) r$uid %||% NA_character_, character(1)))
  hits <- hits[match(uids, vapply(hits, function(r) r$uid %||% NA_character_, character(1)))]
  if (!length(hits)) {
    stop("No '", field$to, "' with ", field$match, " = '", value, "'.", call. = FALSE)
  }
  if (length(hits) > 1L) {
    stop("Ambiguous '", field$to, "' for ", field$match, " = '", value, "'.", call. = FALSE)
  }
  hits[[1L]]$uid
}

# Collect address parts (prefix_address, prefix_city, ...) into a nested list.
address_parts <- function(prefix, values) {
  parts <- c("address", "city", "district", "state", "zip", "country")
  out <- list()
  for (p in parts) {
    v <- values[[paste(prefix, p, sep = "_")]]
    if (!is.null(v) && nzchar(trimws(as.character(v)))) {
      out[[p]] <- trimws(as.character(v))
    }
  }
  out
}

# Prepare one row: validate required fields, convert values, resolve references.
# Returns a list of per-field entries with the write value and the read-back
# expectation. Blank optional fields are omitted.
prepare_row <- function(entity, values, profile, partial = FALSE) {
  entries <- list()
  for (f in entity$fields) {
    if (isTRUE(f$transient)) next   # used only for parent/dependency resolution
    if (identical(f$kind, "address")) {
      addr <- address_parts(f$column, values)
      if (!length(addr)) {
        if (f$required && !partial) stop("Missing required address '", f$column, "'.", call. = FALSE)
        next
      }
      entries[[length(entries) + 1L]] <- list(field = f, write = addr, expect = addr)
      next
    }

    raw <- values[[f$column]]
    blank <- is.null(raw) || (is.atomic(raw) && length(raw) == 1L &&
                              (is.na(raw) || !nzchar(trimws(as.character(raw)))))
    if (blank) {
      required_here <- isTRUE(f$required) && !isTRUE(partial) &&
        !identical(f$column, entity$key)
      if (required_here) stop("Missing required field '", f$column, "'.", call. = FALSE)
      next
    }

    if (identical(f$kind, "ref")) {
      uid <- resolve_ref(raw, f, profile)
      entries[[length(entries) + 1L]] <- list(field = f, write = uid, expect = uid)
    } else if (identical(f$kind, "refs")) {
      # A form sends repeated keys; JSON sends a list. Some AT fields only save
      # a multi-valued reference when it is a list.
      items <- trimws(strsplit(as.character(raw), ";", fixed = TRUE)[[1L]])
      items <- items[nzchar(items)]
      uids <- vapply(items, function(x) resolve_ref(x, f, profile), character(1))
      entries[[length(entries) + 1L]] <- list(field = f,
        write = as.list(uids), expect = uids)
    } else {
      v <- convert_value(f, raw)
      entries[[length(entries) + 1L]] <- list(field = f, write = v, expect = v)
    }
  }
  entries
}

# Find an existing object by the entity's natural key (or the singleton).
find_existing <- function(entity, values, profile) {
  records <- cached_records(entity$type, profile)
  if (isTRUE(entity$singleton)) {
    return(if (length(records)) records[[1L]] else NULL)
  }
  key_field <- field_by_column(entity, entity$key)
  key_value <- values[[entity$key]]
  if (is.null(key_value) || !nzchar(trimws(as.character(key_value)))) return(NULL)
  read_key <- key_field$read
  hits <- Filter(function(r) same_text(r[[read_key]] %||% "", key_value), records)
  # In a dry run, a row may match an object planned earlier in the same workbook.
  if (!length(hits) && length(.write_ref_fallback[[entity$type]] %||% list())) {
    hits <- Filter(function(r) same_text(r[[read_key]] %||% "", key_value),
                   .write_ref_fallback[[entity$type]])
  }
  if (length(hits) > 1L) {
    stop("More than one '", entity$type, "' matches natural key '", key_value, "'.",
         call. = FALSE)
  }
  if (length(hits)) hits[[1L]] else NULL
}

# Compare one saved field against its expectation, according to kind.
verify_field <- function(field, saved, expect) {
  got <- saved[[field$read]]
  switch(field$kind,
    boolean = identical(isTRUE(got), isTRUE(expect)),
    integer = ,
    number = !is.null(got) && isTRUE(all.equal(as.numeric(got), as.numeric(expect))),
    ref = {
      got_uid <- if (is.list(got)) got$uid else got
      identical(as.character(got_uid), as.character(expect))
    },
    refs = {
      got_uids <- if (is.list(got)) {
        vapply(got, function(x) if (is.list(x)) (x$uid %||% NA_character_) else as.character(x),
               character(1))
      } else if (is.character(got)) got else character()
      setequal(got_uids, expect)
    },
    address = {
      if (!is.list(got)) return(FALSE)
      all(vapply(names(expect), function(p) identical(got[[p]], expect[[p]]), logical(1)))
    },
    identical(as.character(got %||% ""), as.character(expect))
  )
}

# Send a create or update using the entity's proven transport. Returns the UID.
send_write <- function(entity, auth, payload, existing, parent_path = NULL) {
  parent <- parent_path %||% entity_parent_path(entity, auth)
  refs_fields <- Filter(function(f) f$kind %in% c("ref", "refs"), entity$fields)
  ref_keys <- vapply(refs_fields, function(f) f$write, character(1))
  ref_kind <- setNames(vapply(refs_fields, function(f) f$kind, character(1)), ref_keys)

  # Set reference fields with a jsonapi form update (:list for multi-valued).
  # This is the route that reliably saves DX references (Phase 1).
  set_refs <- function(uid, refs) {
    form <- list()
    for (k in names(refs)) {
      vals <- if (identical(ref_kind[[k]], "refs")) as.list(refs[[k]]) else list(refs[[k]])
      for (v in vals) {
        form[[length(form) + 1L]] <- v
        names(form)[length(form)] <- if (identical(ref_kind[[k]], "refs"))
          paste0(k, ":list") else k
      }
    }
    senaite_post_json(paste0("update/", uid), auth, form, encoding = "form")
  }

  if (is.null(existing)) {
    # restapi saves references sent in the body, so send the whole payload at
    # once (a required reference must be present at create). jsonapi silently
    # drops references from JSON, so it sends the plain fields and follows up.
    if (identical(entity$write_method, "restapi")) {
      if (is.null(payload$description)) payload$description <- ""
      body <- c(list(`@type` = entity$portal_type), payload)
      res <- senaite_request("POST", paste0(auth$base_url, "/", entity$folder),
                             auth, body = body, encoding = "json")
      return(res$UID %||% res$uid)
    }
    refs <- payload[intersect(ref_keys, names(payload))]
    plain <- payload[setdiff(names(payload), ref_keys)]
    body <- c(list(portal_type = entity$portal_type, parent_path = parent), plain)
    res <- senaite_post_json("create", auth, body, encoding = "json")
    uid <- if (length(res$items) == 1L) res$items[[1L]]$uid else NULL
    if (!is.null(uid) && length(refs)) set_refs(uid, refs)
    return(uid)
  }

  uid <- existing$uid
  if (identical(entity$write_method, "restapi") &&
      !any(ref_keys %in% names(payload))) {
    url <- existing$url %||% paste0(auth$base_url, "/", entity$folder, "/", existing$id)
    senaite_request("PATCH", url, auth, body = payload, encoding = "json")
    return(uid)
  }
  refs <- payload[intersect(ref_keys, names(payload))]
  plain <- payload[setdiff(names(payload), ref_keys)]
  if (length(plain)) {
    if (identical(entity$write_method, "restapi")) {
      url <- existing$url %||% paste0(auth$base_url, "/", entity$folder, "/", existing$id)
      senaite_request("PATCH", url, auth, body = plain, encoding = "json")
    } else {
      senaite_post_json(paste0("update/", uid), auth, plain, encoding = "json")
    }
  }
  if (length(refs)) set_refs(uid, refs)
  uid
}

# The create-or-update engine for one row.
write_entity <- function(entity, values, profile, if_exists = "update",
                         dry_run = TRUE) {
  auth <- senaite_credentials(profile)
  existing <- find_existing(entity, values, profile)
  # A row that only updates fields (e.g. LabContactDepartments) may omit the
  # natural key; it then matches nothing and is treated as a partial update.
  key_value <- values[[entity$key]]
  key_blank <- is.null(key_value)
  if (!key_blank) {
    kv <- as.character(key_value)
    key_blank <- any(is.na(kv)) || !nzchar(trimws(kv[1L]))
  }
  # A row is "partial" (an update of named fields only) when it provides no
  # required field value, e.g. LabContactDepartments sets only `departments`.
  # Otherwise it is a create and gets the normal required-field errors.
  provided <- names(Filter(function(v) {
    !is.null(v) && !(is.atomic(v) && length(v) == 1L && is.na(v)) &&
      any(nzchar(trimws(as.character(v))))
  }, values))
  required_cols <- vapply(Filter(function(f) isTRUE(f$required), entity$fields),
                          function(f) f$column, character(1))
  partial <- !is.null(existing) || is.na(entity$key) ||
    (key_blank && !any(required_cols %in% provided))
  if (is.null(existing) && partial && !isTRUE(entity$singleton)) {
    stop("No existing '", entity$type, "' matches; supply its natural key ('",
         entity$key, "') to update it.", call. = FALSE)
  }
  entries <- prepare_row(entity, values, profile, partial = partial)
  if (!is.null(existing) && !is.na(entity$key)) {
    # The natural key is not updatable anyway; drop it from a partial update.
    entries <- Filter(function(e) !identical(e$field$column, entity$key), entries)
  }

  payload <- list()
  expected <- list()
  for (e in entries) {
    payload[[e$field$write]] <- e$write
    expected[[e$field$read]] <- e$expect
  }

  if (!is.null(existing)) {
    if (identical(if_exists, "skip")) {
      return(list(action = "skip", uid = existing$uid, dry_run = dry_run))
    }
    if (identical(if_exists, "error")) {
      stop("A '", entity$type, "' already exists for this natural key.", call. = FALSE)
    }
    # Update only fields that differ and are updatable.
    diff <- list()
    for (e in entries) {
      if (!e$field$updatable) next
      if (!verify_field(e$field, existing, e$expect)) {
        diff[[e$field$write]] <- e$write
      }
    }
    if (!length(diff)) {
      return(list(action = "unchanged", uid = existing$uid, dry_run = dry_run))
    }
    if (dry_run) {
      return(list(action = "update", uid = existing$uid, payload = diff, dry_run = TRUE))
    }
    uid <- send_write(entity, auth, diff, existing, entity_parent_path(entity, auth, values, profile))
    saved <- senaite_get_record(uid, profile)
    bad <- names(diff)[!vapply(names(diff), function(k) {
      f <- Filter(function(fl) identical(fl$write, k), entity$fields)[[1L]]
      verify_field(f, saved, expected[[f$read]])
    }, logical(1))]
    if (length(bad)) {
      senaite_abort("sen8r_verify_error", paste0(
        "Update of '", entity$type, "' ", uid, " did not save: ",
        paste(bad, collapse = ", ")), body = list(uid = uid))
    }
    return(list(action = "update", uid = uid, dry_run = FALSE))
  }

  if (dry_run) {
    return(list(action = "create", payload = payload, dry_run = TRUE))
  }
  uid <- send_write(entity, auth, payload, NULL, entity_parent_path(entity, auth, values, profile))
  if (is.null(uid)) {
    stop("Create of '", entity$type, "' returned no UID. Check SENAITE before retrying.",
         call. = FALSE)
  }
  saved <- senaite_get_record(uid, profile)
  bad <- names(expected)[!vapply(names(expected), function(k) {
    f <- Filter(function(fl) identical(fl$read, k), entity$fields)[[1L]]
    verify_field(f, saved, expected[[k]])
  }, logical(1))]
  if (length(bad)) {
    senaite_abort("sen8r_verify_error", paste0(
      "Create of '", entity$type, "' ", uid, " did not save: ",
      paste(bad, collapse = ", ")), body = list(uid = uid))
  }
  # Refresh the cached collection so later rows see the new object.
  write_cache_clear()
  list(action = "create", uid = uid, dry_run = FALSE)
}

#' Create or update one SENAITE object from readable values
#'
#' Driven by the type registry: resolves references, matches an existing object
#' by its natural key, then creates or updates and reads the result back to
#' verify every field. Never retries a POST.
#'
#' @param type A registry type with write support, e.g. `"department"`.
#' @param values A named list of workbook-column values.
#' @param profile Connection profile.
#' @param dry_run If `TRUE` (default), return the plan/payload without writing.
#' @param if_exists What to do when the natural key already exists:
#'   `"update"` (default), `"skip"` or `"error"`.
#' @returns A list with `action`, `uid` (when written) and `payload` (dry run).
#' @export
senaite_create <- function(type, values, profile = senaite_default_profile(),
                           dry_run = TRUE, if_exists = c("update", "skip", "error")) {
  entity <- senaite_entity(type)
  if (is.null(entity)) stop("No write support for type '", type, "'.", call. = FALSE)
  if (!is.list(values)) stop("`values` must be a named list.", call. = FALSE)
  write_entity(entity, values, profile, match.arg(if_exists), dry_run)
}

#' Update one SENAITE object from readable values
#'
#' Like [senaite_create()] but requires the object to exist (matched by natural
#' key). Fields marked not updatable are left unchanged.
#'
#' @inheritParams senaite_create
#' @returns A list with `action`, `uid` and `payload` (dry run).
#' @export
senaite_update <- function(type, values, profile = senaite_default_profile(),
                           dry_run = TRUE) {
  entity <- senaite_entity(type)
  if (is.null(entity)) stop("No write support for type '", type, "'.", call. = FALSE)
  auth <- senaite_credentials(profile)
  existing <- find_existing(entity, values, profile)
  if (is.null(existing)) {
    stop("No existing '", type, "' matches the natural key; use senaite_create().",
         call. = FALSE)
  }
  write_entity(entity, values, profile, if_exists = "update", dry_run = dry_run)
}