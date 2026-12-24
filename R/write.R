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
    choice = {
      v <- trimws(as.character(value))
      if (!is.null(field$choices)) {
        hit <- match(tolower(v), tolower(field$choices))
        if (is.na(hit)) {
          stop("Field '", field$column, "' must be one of: ",
               paste(field$choices, collapse = ", "), ".", call. = FALSE)
        }
        v <- field$choices[[hit]]
      }
      v
    },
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
    # A zope Decimal field (e.g. an analysis profile's price): SENAITE's
    # restapi rejects a JSON number ("Object is of wrong type") but accepts a
    # numeric string, and reads it back as a string. Send the trimmed string.
    decimal = {
      v <- trimws(as.character(value))
      if (is.na(suppressWarnings(as.numeric(v)))) {
        stop("Field '", field$column, "' must be a number.", call. = FALSE)
      }
      v
    },
    trimws(as.character(value))
  )
}

# Resolve one reference value to a target UID by matching a readable field.
resolve_ref <- function(value, field, profile) {
  target <- senaite_entity(field$to)
  if (is.null(target)) {
    # A read-only target with no write spec (e.g. `calculation`, which cannot
    # be created through the API) can still be matched by a readable field
    # whose API name is the match column itself (its title).
    if (is.null(senaite_registry_entry(field$to))) {
      stop("Reference target '", field$to, "' is not a known type.", call. = FALSE)
    }
    read_key <- field$match
  } else {
    match_field <- field_by_column(target, field$match)
    if (is.null(match_field)) {
      stop("Match column '", field$match, "' not found on '", field$to, "'.", call. = FALSE)
    }
    read_key <- match_field$read
  }
  value <- trimws(as.character(value))
  lookup <- function() {
    c(cached_records(field$to, profile),
      .write_ref_fallback[[field$to]] %||% list())
  }
  # A value that is already a UID is accepted as-is (e.g. a manager UID).
  by_uid <- Filter(function(r) identical(as.character(r$uid %||% ""), value), lookup())
  if (length(by_uid) == 1L) return(by_uid[[1L]]$uid)
  hits <- Filter(function(r) same_text(r[[read_key]] %||% "", value), lookup())
  if (!length(hits)) {
    # A stale per-session cache (or an object created moments ago) can hide a
    # record that exists: retry once against a fresh collection.
    write_cache_clear()
    hits <- Filter(function(r) same_text(r[[read_key]] %||% "", value), lookup())
  }
  # Identical records (e.g. the same planned object seen twice) are not ambiguous.
  uids <- unique(vapply(hits, function(r) r$uid %||% NA_character_, character(1)))
  hits <- hits[match(uids, vapply(hits, function(r) r$uid %||% NA_character_, character(1)))]
  if (!length(hits)) {
    stop("No '", field$to, "' with ", field$match, " = '", value, "'.", call. = FALSE)
  }
  if (length(hits) > 1L) {
    # An inactive duplicate does not make a reference ambiguous: prefer the
    # active object, the same rule natural-key matching uses. Planned rows
    # carry no review_state and count as active.
    states <- vapply(hits, function(r) r$review_state %||% "active", character(1))
    act <- hits[states == "active"]
    if (length(act) == 1L) return(act[[1L]]$uid)
    stop("Ambiguous '", field$to, "' for ", field$match, " = '", value, "'.", call. = FALSE)
  }
  hits[[1L]]$uid
}

# A helpful error for an unknown or unwritable type.
no_write_support_message <- function(type) {
  entry <- senaite_registry_entry(type)
  if (!is.null(entry)) {
    return(paste0("Type '", type, "' (", entry$type, ") has no write support."))
  }
  reg <- senaite_registry()
  choices <- unique(c(reg$type, reg$plural))
  near <- choices[which.min(utils::adist(registry_key(type), registry_key(choices)))]
  suggestion <- if (!is.null(near)) paste0(" Did you mean '", near, "'?") else ""
  paste0("No write support for type '", type, "'.", suggestion)
}

# Collect address parts (prefix_address, prefix_city, ...) into a nested list.
address_parts <- function(prefix, values) {
  parts <- c("address", "city", "district", "state", "zip", "country")
  out <- list()
  for (p in parts) {
    v <- values[[paste(prefix, p, sep = "_")]]
    if (is.null(v)) next
    v <- trimws(as.character(v))
    # A blank workbook cell can arrive as NA; it is not a value.
    if (length(v) && !is.na(v[1L]) && nzchar(v[1L])) out[[p]] <- v[1L]
  }
  out
}

# Collect duration parts (days/hours/minutes) from the direct form
# `list(days = 1, hours = 2)`, from workbook columns `<column>_days` etc., or
# from a bare number (interpreted as days). Supplied parts only; each is
# converted to an integer.
duration_parts <- function(field, values) {
  parts <- vapply(field$child_fields, function(cf) cf$column, character(1))
  raw <- values[[field$column]]
  out <- list()
  if (is.list(raw) && length(raw)) {
    for (pt in parts) {
      v <- raw[[pt]]
      if (is.null(v) || (length(v) == 1L && (is.na(v) || !nzchar(trimws(as.character(v)))))) next
      iv <- suppressWarnings(as.integer(v))
      if (is.na(iv)) stop("Duration part `", pt, "` of `", field$column,
                          "` must be a whole number.", call. = FALSE)
      out[[pt]] <- iv
    }
    return(out)
  }
  for (pt in parts) {
    v <- values[[paste(field$column, pt, sep = "_")]]
    if (is.null(v) || (length(v) == 1L && (is.na(v) || !nzchar(trimws(as.character(v)))))) next
    iv <- suppressWarnings(as.integer(v))
    if (is.na(iv)) stop("Duration part `", pt, "` of `", field$column,
                        "` must be a whole number.", call. = FALSE)
    out[[pt]] <- iv
  }
  if (!length(out) && !is.null(raw) && length(raw) == 1L && !is.na(raw) &&
      nzchar(trimws(as.character(raw)))) {
    iv <- suppressWarnings(as.integer(raw))
    if (is.na(iv)) stop("Duration `", field$column,
                        "` must be a day count or list(days, hours, minutes).",
                        call. = FALSE)
    out$days <- iv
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
      if (identical(entity$type, "laboratory") && !is.null(addr$country)) {
        # Phase 19 (live, 2.6.0): the laboratory address `country` part returns
        # HTTP 500 via restapi PATCH in every format tried. Omit it from the
        # write and the read-back expectation; manual_step_notes() messages it
        # as a web-UI step.
        addr$country <- NULL
      }
      if (!length(addr)) {
        if (f$required && !partial) stop("Missing required address '", f$column, "'.", call. = FALSE)
        next
      }
      entries[[length(entries) + 1L]] <- list(field = f, write = addr, expect = addr)
      next
    }
    if (identical(f$kind, "duration")) {
      dur <- duration_parts(f, values)
      if (!length(dur)) {
        if (f$required && !partial) stop("Missing required duration '", f$column, "'.", call. = FALSE)
        next
      }
      entries[[length(entries) + 1L]] <- list(field = f, write = dur, expect = dur)
      next
    }

    raw <- values[[f$column]]
    blank <- is.null(raw) || (is.list(raw) && !length(raw)) ||
      (is.atomic(raw) && length(raw) == 1L &&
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
        write = as.list(unname(uids)), expect = unname(uids))
    } else if (identical(f$kind, "refgrid")) {
      # A grid of references, e.g. a profile's services: [{uid, hidden}].
      items <- trimws(strsplit(as.character(raw), ";", fixed = TRUE)[[1L]])
      items <- items[nzchar(items)]
      uids <- vapply(items, function(x) resolve_ref(x, f, profile), character(1))
      # Unname: a named list serializes as a JSON object, not an array, and
      # SENAITE then stores a single malformed grid row.
      grid <- lapply(unname(uids), function(u) list(uid = u, hidden = FALSE))
      entries[[length(entries) + 1L]] <- list(field = f, write = grid, expect = unname(uids))
    } else if (identical(f$kind, "child")) {
      # A child table: `raw` is a list of rows (named lists of child columns).
      rows <- lapply(raw, function(row) prepare_child_row(f, row, profile))
      entries[[length(entries) + 1L]] <- list(field = f, write = rows, expect = rows)
    } else {
      v <- convert_value(f, raw)
      entries[[length(entries) + 1L]] <- list(field = f, write = v, expect = v)
    }
  }
  # Cross-field consistency: some values are only usable when another field
  # contains them (a service's default method must be one of its methods, or
  # SENAITE's selector shows none). Checked only when both are supplied.
  for (f in entity$fields) {
    if (is.null(f$requires_in)) next
    hit <- Filter(function(e) identical(e$field$column, f$column), entries)
    other <- Filter(function(e) identical(e$field$column, f$requires_in), entries)
    if (!length(hit) || !length(other)) next
    if (!all(unlist(hit[[1L]]$expect) %in% unlist(other[[1L]]$expect))) {
      stop("`", f$column, "` must be one of the values supplied in `",
           f$requires_in, "` (SENAITE only offers those).", call. = FALSE)
    }
  }
  entries
}

# Convert one child-table row to a dict keyed by the child fields' write keys.
prepare_child_row <- function(field, row, profile) {
  out <- list()
  for (cf in field$child_fields) {
    v <- row[[cf$column]]
    blank <- is.null(v) || (is.atomic(v) && length(v) == 1L &&
                            (is.na(v) || !nzchar(trimws(as.character(v)))))
    if (blank) {
      if (isTRUE(cf$required)) {
        stop("Missing required child field '", cf$column, "' in '",
             field$child_sheet, "'.", call. = FALSE)
      }
      # DX grids need every column present; references and string lists use
      # an empty collection.
      out[[cf$write]] <- if (cf$kind %in% c("ref", "refs", "refgrid", "list")) list() else NULL
      next
    }
    if (identical(cf$kind, "ref")) {
      out[[cf$write]] <- resolve_ref(v, cf, profile)
    } else if (identical(cf$kind, "refs")) {
      items <- trimws(strsplit(as.character(v), ";", fixed = TRUE)[[1L]])
      items <- items[nzchar(items)]
      out[[cf$write]] <- as.list(unname(vapply(items, function(x) resolve_ref(x, cf, profile),
                                        character(1))))
    } else if (identical(cf$kind, "list")) {
      # A list of plain strings (e.g. interim-field choices): a character
      # vector, or one ';'-separated workbook string.
      items <- trimws(unlist(strsplit(
        if (is.list(v)) as.character(unlist(v)) else as.character(v),
        ";", fixed = TRUE)))
      out[[cf$write]] <- as.list(items[nzchar(items)])
    } else {
      out[[cf$write]] <- convert_value(cf, v)
    }
  }
  out
}

# Find an existing object by the entity's natural key (or the singleton).
record_is_inactive <- function(r) {
  state <- tolower(as.character(r$review_state %||% ""))
  state %in% c("inactive", "cancelled", "retracted")
}

find_existing <- function(entity, values, profile, inactive_only = FALSE) {
  records <- cached_records(entity$type, profile)
  # Deactivated objects stay in the catalog (and cannot be deleted through the
  # API), so a deactivated duplicate must not make a natural key ambiguous.
  # Reactivate one with senaite_activate() before updating it.
  if (isTRUE(inactive_only)) {
    records <- Filter(record_is_inactive, records)
  } else {
    records <- Filter(function(r) !record_is_inactive(r), records)
  }
  if (isTRUE(entity$singleton)) {
    return(if (length(records)) records[[1L]] else NULL)
  }
  key_field <- field_by_column(entity, entity$key)
  key_value <- values[[entity$key]]
  if (is.null(key_value) || !nzchar(trimws(as.character(key_value)))) return(NULL)
  read_key <- key_field$read
  # A reference natural key (e.g. a spec's SampleType) matches on the target UID.
  if (identical(key_field$kind, "ref")) {
    key_uid <- tryCatch(resolve_ref(key_value, key_field, profile), error = function(e) NULL)
    if (is.null(key_uid)) return(NULL)
    hits <- Filter(function(r) {
      got <- r[[read_key]]
      identical(as.character(if (is.list(got)) got$uid else got), key_uid)
    }, records)
  } else {
    hits <- Filter(function(r) same_text(r[[read_key]] %||% "", key_value), records)
  }
  # In a dry run, refs to objects planned earlier in the same workbook are
  # resolved via the fallback in resolve_ref(). Do not treat a planned row as
  # an existing object here: a new row should plan as a create.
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
    # SENAITE stores a few integer fields (notably Precision) as NULL when the
    # value is 0, so the API cannot distinguish "0" from "unset".
    integer = isTRUE(all.equal(as.numeric(got %||% 0), as.numeric(expect))),
    number = !is.null(got) && isTRUE(all.equal(as.numeric(got), as.numeric(expect))),
    # Decimal fields read back via restapi (flagged `read_via_restapi`); the
    # jsonapi serializer cannot represent them and returns NULL. Accept NULL
    # here only as a fallback - the engine merges restapi values for flagged
    # fields before comparing, so a NULL means the merge was unavailable.
    decimal = is.null(got) ||
      isTRUE(all.equal(as.numeric(got), as.numeric(expect))),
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
    duration = {
      if (!is.list(got)) return(FALSE)
      # Only the supplied parts are compared; SENAITE may store them as
      # strings or ints, and omit untouched parts.
      all(vapply(names(expect), function(p) {
        gv <- suppressWarnings(as.numeric(got[[p]] %||% NA))
        !is.na(gv) && isTRUE(all.equal(gv, as.numeric(expect[[p]])))
      }, logical(1)))
    },
    refgrid = {
      got_uids <- if (is.list(got)) {
        vapply(got, function(x) if (is.list(x)) (x$uid %||% NA_character_) else as.character(x),
               character(1))
      } else character()
      setequal(got_uids, expect)
    },
    child = {
      if (!is.list(got)) return(FALSE)
      if (length(got) != length(expect)) return(FALSE)
      # Each expected row must match some saved row on every child subfield.
      keys <- vapply(field$child_fields, function(cf) cf$write, character(1))
      norm <- function(v) {
        if (is.list(v)) {
          if (!is.null(v$uid)) return(as.character(v$uid))
          return(sort(vapply(v, function(x) if (is.list(x)) (x$uid %||% "") else as.character(x),
                             character(1))))
        }
        as.character(v %||% "")
      }
      all(vapply(expect, function(er) {
        any(vapply(got, function(gr) {
          all(vapply(keys, function(k) identical(norm(er[[k]]), norm(gr[[k]])), logical(1)))
        }, logical(1)))
      }, logical(1)))
    },
    identical(as.character(got %||% ""), as.character(expect))
  )
}

# Fields flagged `read_via_restapi` are invisible to the jsonapi serializer
# (an analysis profile's Decimal price fields and its sample-type references
# read back as NULL there, although restapi stores and returns them). Merge
# their restapi values into a jsonapi record so diffing and verification see
# what is stored; without this the fields would look eternally "not saved"
# (or, worse, eternally already-correct). Returns the record unchanged when
# the entity has no flagged fields or the record has no URL (a dry-run plan).
merge_restapi_reads <- function(record, fields, profile) {
  flagged <- Filter(function(f) isTRUE(f$read_via_restapi), fields)
  if (!length(flagged)) return(record)
  url <- record$url
  if (is.null(url) || !nzchar(url)) return(record)
  auth <- senaite_credentials(profile)
  full <- senaite_request("GET", url, auth, encoding = "json")
  for (f in flagged) record[[f$read]] <- full[[f$read]]
  record
}

# Send a create or update using the entity's proven transport. Returns the UID.
send_write <- function(entity, auth, payload, existing, parent_path = NULL) {
  parent <- parent_path %||% entity_parent_path(entity, auth)
  kind_of <- setNames(vapply(entity$fields, function(f) f$kind, character(1)),
                      vapply(entity$fields, function(f) f$write, character(1)))
  via_form_of <- setNames(vapply(entity$fields, function(f) isTRUE(f$via_form), logical(1)),
                          vapply(entity$fields, function(f) f$write, character(1)))
  via_json_of <- setNames(vapply(entity$fields, function(f) isTRUE(f$via_json), logical(1)),
                          vapply(entity$fields, function(f) f$write, character(1)))
  via_restapi_of <- setNames(vapply(entity$fields, function(f) isTRUE(f$via_restapi), logical(1)),
                             vapply(entity$fields, function(f) f$write, character(1)))
  keys_in <- function(kinds) intersect(names(payload),
    names(kind_of)[kind_of %in% kinds])
  # Fields flagged via_restapi (e.g. SampleType sample_matrix, a DX reference
  # that only restapi persists) are set by a restapi PATCH follow-up, not in the
  # main write.
  restapi_keys <- names(payload)[which(via_restapi_of[names(payload)])]
  restapi_values <- payload[restapi_keys]
  ref_keys <- setdiff(keys_in(c("ref", "refs")), restapi_keys)
  grid_keys <- keys_in(c("child", "refgrid"))
  record_keys <- keys_in(c("address", "duration"))
  json_keys <- names(payload)[which(via_json_of[names(payload)])]
  json_values <- payload[json_keys]
  # References flagged via_form (e.g. ASTPanel choice lists) always use a form
  # :list follow-up; restapi rejects them in the body when multi-valued. On AT
  # types every reference is also re-sent by form after the write, because a
  # JSON update drops references; the JSON body still carries them at create,
  # where they do save.
  form_ref_keys <- ref_keys[via_form_of[ref_keys]]
  if (identical(entity$framework, "AT")) form_ref_keys <- ref_keys
  body_ref_keys <- setdiff(ref_keys, ref_keys[via_form_of[ref_keys]])
  plain_keys <- setdiff(names(payload), c(ref_keys, grid_keys, record_keys, json_keys, restapi_keys))
  form_refs <- payload[form_ref_keys]
  body_refs <- payload[body_ref_keys]
  grids <- payload[grid_keys]
  records <- payload[record_keys]
  plain <- payload[plain_keys]
  # Plain fields flagged `via_form` (e.g. AnalysisService DuplicateVariation,
  # limits of quantification, result-options sorting) are silently dropped by
  # a JSON update and must not ride the delegated form-create body either
  # (the adapter errors after creating the object when they are present);
  # they are sent by a form follow-up instead of JSON.
  plain_form_keys <- intersect(names(plain), names(payload)[via_form_of[names(payload)]])
  plain_form <- plain[plain_form_keys]
  plain_json <- plain[setdiff(names(plain), plain_form_keys)]

  set_form_refs <- function(uid) {
    if (!length(form_refs)) return(invisible(NULL))
    form <- list()
    for (k in names(form_refs)) {
      vals <- if (identical(kind_of[[k]], "refs")) as.list(form_refs[[k]]) else list(form_refs[[k]])
      for (v in vals) {
        form[[length(form) + 1L]] <- v
        names(form)[length(form)] <- if (identical(kind_of[[k]], "refs"))
          paste0(k, ":list") else k
      }
    }
    senaite_post_json(paste0("update/", uid), auth, form, encoding = "form")
  }
  # DX references sent as JSON are dropped; reset them by form (Phase 1).
  set_body_refs <- function(uid) {
    if (!length(body_refs) || identical(entity$framework, "AT")) return(invisible(NULL))
    form <- list()
    for (k in names(body_refs)) {
      vals <- if (identical(kind_of[[k]], "refs")) as.list(body_refs[[k]]) else list(body_refs[[k]])
      for (v in vals) {
        form[[length(form) + 1L]] <- v
        names(form)[length(form)] <- if (identical(kind_of[[k]], "refs"))
          paste0(k, ":list") else k
      }
    }
    senaite_post_json(paste0("update/", uid), auth, form, encoding = "form")
  }
  set_plain_form <- function(uid) {
    if (!length(plain_form)) return(invisible(NULL))
    senaite_post_json(paste0("update/", uid), auth, plain_form, encoding = "form")
  }
  set_grids <- function(uid) {
    if (!length(grids)) return(invisible(NULL))
    # Some grids (SampleTemplate partitions/services) save but then return a
    # spurious validation 400. Do not trust the status: the read-back
    # verification in write_entity() is the backstop.
    tryCatch(senaite_post_json(paste0("update/", uid), auth, grids, encoding = "json"),
             error = function(e) invisible(NULL))
  }
  # AT record fields (addresses) are dropped by a JSON update; a form
  # `Field.subfield:record` update saves them.
  set_records <- function(uid) {
    if (!length(records)) return(invisible(NULL))
    form <- list()
    for (k in names(records)) {
      for (p in names(records[[k]])) {
        form[[length(form) + 1L]] <- records[[k]][[p]]
        names(form)[length(form)] <- paste0(k, ".", p, ":record")
      }
    }
    senaite_post_json(paste0("update/", uid), auth, form, encoding = "form")
  }
  # Some DX boolean fields ignore a FALSE sent through restapi (the ASTPanel
  # flags); a jsonapi JSON update saves them.
  set_json_values <- function(uid) {
    if (!length(json_values)) return(invisible(NULL))
    senaite_post_json(paste0("update/", uid), auth, json_values, encoding = "json")
  }
  # Fields that only restapi persists (e.g. the SampleType sample_matrix DX
  # reference) are set by a restapi PATCH after the main write.
  set_restapi_values <- function(uid) {
    if (!length(restapi_values)) return(invisible(NULL))
    url <- existing$url %||% senaite_get_json(uid, auth, list(complete = "yes"))$url
    senaite_request("PATCH", url, auth, body = restapi_values, encoding = "json")
  }
  # restapi expects a multi-valued reference as a plain list of UID strings;
  # a named list becomes a JSON object ("unhashable type: 'dict'").
  body_ref_values <- function() {
    out <- body_refs
    for (k in names(out)) {
      if (identical(kind_of[[k]], "refs")) out[[k]] <- unname(unlist(out[[k]]))
    }
    out
  }
  new_uid <- function(res) {
    if (length(res$items) == 1L && !is.null(res$items[[1L]]$uid)) return(res$items[[1L]]$uid)
    res$uid %||% res$UID
  }

  if (is.null(existing)) {
    if (identical(entity$write_method, "restapi")) {
      # Record (address) fields ride the restapi body as nested dicts: the
      # jsonapi form follow-up used for AT types is rejected by some objects
      # (e.g. the Laboratory singleton), while a restapi PATCH with the dict
      # saves (Phase 11).
      body <- c(list(`@type` = entity$portal_type), plain, records, body_ref_values())
      if (is.null(body$description)) body$description <- ""
      # restapi rejects populated grid rows at create but accepts empty grids;
      # send them empty (satisfies required fields), then fill via JSON update.
      for (k in grid_keys) body[[k]] <- list()
      # Multi-valued reference fields need an empty collection present at create
      # even when the user leaves them blank (SENAITE marks some as required).
      for (f in entity$fields) {
        if (identical(f$kind, "refs") && !isTRUE(f$via_form) && is.null(body[[f$write]])) {
          body[[f$write]] <- list()
        }
      }
      res <- senaite_request("POST", paste0(auth$base_url, "/", entity$folder),
                             auth, body = body, encoding = "json")
      uid <- res$UID %||% res$uid
      if (!is.null(uid)) { set_grids(uid); set_form_refs(uid); set_json_values(uid); set_restapi_values(uid) }
      return(uid)
    }
    if (identical(entity$write_method, "form")) {
      # AT types with a delegated create adapter (AnalysisService): form create
      # with plain fields + references; grids follow as JSON. `via_form` plain
      # fields are NOT put in the create body (the adapter errors after
      # creating the object when they are present, returning no UID); they
      # follow by form update like the grids.
      body <- c(list(portal_type = entity$portal_type, parent_path = parent),
                plain_json, body_refs)
      res <- senaite_post_json("create", auth, body, encoding = "form")
      uid <- new_uid(res)
      if (!is.null(uid)) { set_grids(uid); set_form_refs(uid); set_records(uid); set_json_values(uid); set_plain_form(uid); set_restapi_values(uid) }
      return(uid)
    }
    # jsonapi: AT references save in the JSON body; DX references are dropped and
    # reset by form. Grids save in the JSON body.
    body <- c(list(portal_type = entity$portal_type, parent_path = parent),
              plain_json, grids, body_refs)
    res <- senaite_post_json("create", auth, body, encoding = "json")
    uid <- new_uid(res)
    if (!is.null(uid)) { set_body_refs(uid); set_form_refs(uid); set_records(uid); set_json_values(uid); set_plain_form(uid); set_restapi_values(uid) }
    return(uid)
  }

  uid <- existing$uid
  if (identical(entity$write_method, "restapi")) {
    url <- existing$url %||% paste0(auth$base_url, "/", entity$folder, "/", existing$id)
    body <- c(plain, records, body_ref_values())
    if (length(body)) senaite_request("PATCH", url, auth, body = body, encoding = "json")
    set_grids(uid); set_form_refs(uid); set_json_values(uid); set_restapi_values(uid)
    return(uid)
  }
  if (length(plain_json) || length(grids) || length(body_refs)) {
    senaite_post_json(paste0("update/", uid), auth,
                      c(plain_json, grids, body_refs), encoding = "json")
  }
  set_body_refs(uid); set_form_refs(uid); set_records(uid); set_json_values(uid); set_plain_form(uid); set_restapi_values(uid)
  uid
}

# Fill a field that another field requires (a service's available methods
# default to its default method) when it is blank. Only for a new object: on
# update a blank field means "leave unchanged", and synthesizing it would
# shrink an existing grid.
default_required_values <- function(entity, values) {
  for (f in entity$fields) {
    if (is.null(f$requires_in)) next
    if (!is_blank_value(values[[f$column]]) &&
        is_blank_value(values[[f$requires_in]])) {
      values[[f$requires_in]] <- values[[f$column]]
    }
  }
  values
}

# The create-or-update engine for one row.
write_entity <- function(entity, values, profile, if_exists = "update",
                         dry_run = TRUE, force_partial = FALSE) {
  auth <- senaite_credentials(profile)
  senaite_require_addon(entity$type, profile)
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
  partial <- force_partial || !is.null(existing) || is.na(entity$key) ||
    (key_blank && !any(required_cols %in% provided))
  # In a dry run a partial row whose object is only planned earlier in the
  # same workbook (e.g. a contact created above) counts as existing, so the
  # plan matches what the live run will do.
  if (dry_run && is.null(existing) && force_partial && !is.na(entity$key)) {
    key_field <- field_by_column(entity, entity$key)
    planned <- Filter(function(r) same_text(r[[key_field$read]] %||% "", key_value),
                      .write_ref_fallback[[entity$type]] %||% list())
    if (length(planned)) existing <- planned[[1L]]
  }
  if (is.null(existing) && partial && !isTRUE(entity$singleton)) {
    stop("No existing '", entity$type, "' matches; supply its natural key ('",
         entity$key, "') to update it.", call. = FALSE)
  }
  if (is.null(existing)) values <- default_required_values(entity, values)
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
    # Fields the JSON API cannot read back are merged from restapi first, so
    # the diff (and any "unchanged" report) compares stored values.
    existing <- merge_restapi_reads(existing, entity$fields, profile)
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
    saved <- merge_restapi_reads(senaite_get_record(uid, profile), entity$fields, profile)
    bad <- names(diff)[!vapply(names(diff), function(k) {
      f <- Filter(function(fl) identical(fl$write, k), entity$fields)[[1L]]
      verify_field(f, saved, expected[[f$read]])
    }, logical(1))]
    if (length(bad)) {
      senaite_abort("sen8r_verify_error", paste0(
        "Update of '", entity$type, "' ", uid, " did not save: ",
        paste(bad, collapse = ", ")), body = list(uid = uid))
    }
    # Refresh the cached collection so later rows see the saved values.
    write_cache_clear()
    return(list(action = "update", uid = uid, dry_run = FALSE))
  }

  if (dry_run) {
    return(list(action = "create", payload = payload, dry_run = TRUE))
  }
  uid <- tryCatch(
    send_write(entity, auth, payload, NULL, entity_parent_path(entity, auth, values, profile)),
    error = function(e) e)
  if (is.null(uid) || inherits(uid, "error")) {
    # Some types (e.g. AnalysisProfile, AnalysisService with a field the create
    # adapter mishandles) report an error or no UID yet still create the
    # object. Re-check by natural key before trusting the response (Phase 1).
    write_cache_clear()
    made <- find_existing(entity, values, profile)
    if (is.null(made)) {
      if (inherits(uid, "error")) stop(uid)
      stop("Create of '", entity$type, "' returned no UID. Check SENAITE before retrying.",
           call. = FALSE)
    }
    uid <- made$uid
    # The interrupted create skipped the follow-ups; apply them now.
    kind_of <- setNames(vapply(entity$fields, function(f) f$kind, character(1)),
                        vapply(entity$fields, function(f) f$write, character(1)))
    gk <- intersect(names(payload), names(kind_of)[kind_of %in% c("child", "refgrid")])
    if (length(gk)) {
      senaite_post_json(paste0("update/", uid), auth, payload[gk], encoding = "json")
    }
    via_json_of <- setNames(vapply(entity$fields, function(f) isTRUE(f$via_json), logical(1)),
                            vapply(entity$fields, function(f) f$write, character(1)))
    jk <- names(payload)[which(via_json_of[names(payload)])]
    if (length(jk)) {
      senaite_post_json(paste0("update/", uid), auth, payload[jk], encoding = "json")
    }
  }
  saved <- merge_restapi_reads(senaite_get_record(uid, profile), entity$fields, profile)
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
#' This is an **upsert**: with the default `if_exists = "update"`, an absent
#' natural key is created, an identical object reports `unchanged`, and
#' differing supplied fields update the same object in place — a re-run never
#' duplicates. Use `if_exists = "skip"` to leave an existing object untouched
#' or `"error"` to fail on one. If a create fails part-way (SENAITE sometimes
#' persists an object while reporting an error), check the instance before
#' re-running.
#'
#' @param type A registry type with write support, e.g. `"department"`. The
#'   portal type or plural getter name also works (`"Department"`,
#'   `"departments"`), as does a singular alias (`"clientcontact"`).
#' @param values A named list of workbook-column values.
#' @param profile Connection profile.
#' @param dry_run If `TRUE` (default), return the plan/payload without writing.
#' @param if_exists What to do when the natural key already exists:
#'   `"update"` (default), `"skip"` or `"error"`.
#' @returns A list with `action`, `uid` (when written) and `payload` (dry run).
#' @details
#' Values use the workbook column names; see [senaite_fields()] for every field
#' of a type and [senaite_types()] for the writable types in creation order.
#' Pass R values — `TRUE`/`FALSE` for booleans, plain numbers for numeric and
#' integer fields (the character forms `"FALSE"`, `"8.50"` are also accepted
#' and converted, as workbook cells are text). A blank or omitted value leaves
#' an existing field unchanged; it never clears it. Reference columns take a
#' readable value (a manager's email, an antibiotic abbreviation) which is
#' resolved to a UID; multi-valued references are one `;`-separated string.
#' Child tables (e.g. `result_options`, `breakpoints`) are lists of row lists;
#' when supplied they replace the parent's grid, so pass the complete list.
#' Duration fields (an analysis service's `max_time_allowed` /
#' `max_holding_time`) take `list(days = , hours = , minutes = )` or a bare day
#' count; in a workbook they are the `<field>_days`/`_hours`/`_minutes`
#' columns. Re-running with the same values reports `unchanged`.
#'
#' The guide *Every type, with a realistic example*
#' (`vignette("type-examples")`) has one call for every writable type, generated
#' from [senaite_example_workbook()], and [senaite_import_workbook()] applies a
#' whole workbook in dependency order.
#' @seealso [senaite_update()], [senaite_import_workbook()],
#'   [senaite_example_workbook()], [senaite_fields()], [senaite_types()]
#' @export
#' @examples
#' \dontrun{
#' # Plan first (dry_run = TRUE is the default), then write.
#' senaite_create("department", list(
#'   title = "Microbiology", department_id = "MICRO",
#'   manager = "alice@example.org"), profile = "lab")
#' senaite_create("department", list(
#'   title = "Microbiology", department_id = "MICRO",
#'   manager = "alice@example.org"), profile = "lab", dry_run = FALSE)
#'
#' # A client contact is created inside its client.
#' senaite_create("clientcontact", list(
#'   client = "EXH", firstname = "Paul", surname = "Cleary",
#'   email_address = "paul@example.org"), profile = "lab", dry_run = FALSE)
#'
#' # An analysis service with result options (child sheet rows).
#' senaite_create("analysisservice", list(
#'   title = "Colony count", keyword = "colony_count",
#'   category = "Microbiology", result_type = "numeric",
#'   result_options = list(list(result_value = "0", result_text = "None"))),
#'   profile = "lab", dry_run = FALSE)
#'
#' # Every field of a type, and the writable types in creation order:
#' senaite_fields("analysisservice")
#' senaite_types(writable_only = TRUE)
#' }
senaite_create <- function(type, values, profile = senaite_default_profile(),
                           dry_run = TRUE, if_exists = c("update", "skip", "error")) {
  entity <- senaite_entity(type)
  if (is.null(entity)) {
    stop(no_write_support_message(type), call. = FALSE)
  }
  if (!is.list(values)) stop("`values` must be a named list.", call. = FALSE)
  warn_unknown_values(entity, values)
  res <- write_entity(entity, values, profile, match.arg(if_exists), dry_run)
  if (!dry_run && res$action %in% c("create", "update")) notify_manual_steps(entity$type)
  res
}

#' Update one SENAITE object from readable values
#'
#' Like [senaite_create()] but requires the object to exist (matched by natural
#' key). Fields marked not updatable are left unchanged.
#'
#' @details
#' The object is matched by its natural key; if it does not exist the call
#' errors (use [senaite_create()] to create it) — this is update-only, never a
#' create. Only the values you supply are compared and written, and fields
#' marked not updatable are left alone. A blank or omitted value leaves the
#' field unchanged (it does not clear it), and re-running the same values
#' reports `unchanged`.
#'
#' @inheritParams senaite_create
#' @returns A list with `action`, `uid` and `payload` (dry run).
#' @seealso [senaite_create()], [senaite_deactivate()], [senaite_activate()]
#' @export
#' @examples
#' \dontrun{
#' # Change a department's manager (matched by its natural key, department_id).
#' senaite_update("department", list(
#'   department_id = "MICRO", manager = "bob@example.org"),
#'   profile = "lab", dry_run = FALSE)
#' }
senaite_update <- function(type, values, profile = senaite_default_profile(),
                           dry_run = TRUE) {
  entity <- senaite_entity(type)
  if (is.null(entity)) {
    stop(no_write_support_message(type), call. = FALSE)
  }
  auth <- senaite_credentials(profile)
  warn_unknown_values(entity, values)
  existing <- find_existing(entity, values, profile)
  if (is.null(existing)) {
    stop("No existing '", type, "' matches the natural key; use senaite_create().",
         call. = FALSE)
  }
  res <- write_entity(entity, values, profile, if_exists = "update", dry_run = dry_run)
  if (!dry_run && res$action %in% c("create", "update")) notify_manual_steps(entity$type)
  res
}