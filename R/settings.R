# Site settings (the optional Settings sheet). Settings live in three places,
# all writable through plone.restapi PATCH (proven in the Phase 1 spikes):
#   - bika_setup (AT)  -> PATCH <site>/bika_setup
#   - setup (DX)       -> PATCH <site>/setup
#   - Plone registry   -> PATCH <site>/@registry
# A blank value leaves the setting unchanged.
#
# The sheet may use a curated friendly name (see senaite_settings_map()) or
# address any key directly as "<target>:<key>", e.g.
#   bika_setup:AutoLogOff
#   setup:show_lab_name_in_login
#   registry:senaite.patient.gender_visible

# Curated site settings: name -> target, API key and value kind.
senaite_settings_map <- function() {
  list(
    self_verification        = list(target = "bika_setup", key = "SelfVerificationEnabled", kind = "boolean"),
    auto_log_off             = list(target = "bika_setup", key = "AutoLogOff", kind = "integer"),
    immediate_results_entry  = list(target = "bika_setup", key = "ImmediateResultsEntry", kind = "boolean"),
    auto_verify_samples      = list(target = "bika_setup", key = "AutoVerifySamples", kind = "boolean"),
    show_lab_name_in_login   = list(target = "setup", key = "show_lab_name_in_login", kind = "boolean"),
    categorize_sample_analyses = list(target = "setup", key = "categorize_sample_analyses", kind = "boolean"),
    patient_gender_visible   = list(target = "registry", key = "senaite.patient.gender_visible", kind = "boolean"),
    patient_require_mrn      = list(target = "registry", key = "senaite.patient.require_patient", kind = "boolean"),
    patient_future_birthdate = list(target = "registry", key = "senaite.patient.future_birthdate", kind = "boolean")
  )
}

# Resolve a Settings-sheet name to list(name, target, key, kind). A qualified
# name ("target:key") accepts any key and infers its kind from the current value
# (or from the sheet value when the current value cannot be read).
senaite_setting_spec <- function(name) {
  name <- trimws(as.character(name)[1L])
  if (is.na(name) || !nzchar(name)) {
    stop("A setting name must be a non-empty string.", call. = FALSE)
  }
  map <- senaite_settings_map()
  if (name %in% names(map)) {
    return(c(list(name = name), map[[name]]))
  }
  parts <- regmatches(name, regexec("^(@?[A-Za-z_]+)\\s*:\\s*(.+)$", name))[[1L]]
  if (!length(parts)) {
    stop("Unknown setting '", name, "'. Use a known name (",
         paste(names(map), collapse = ", "),
         ") or '<target>:<key>' with target bika_setup, setup or registry.",
         call. = FALSE)
  }
  target <- tolower(parts[[2L]])
  if (identical(target, "@registry")) target <- "registry"
  if (!target %in% c("bika_setup", "setup", "registry")) {
    stop("Unknown setting target '", parts[[2L]],
         "'. Use bika_setup, setup or registry.", call. = FALSE)
  }
  key <- trimws(parts[[3L]])
  if (!nzchar(key)) stop("A setting key must not be empty.", call. = FALSE)
  list(name = name, target = target, key = key, kind = "auto")
}

# Decide how to send an untyped setting value. The current value wins when it
# is available (so a boolean key never receives the string "true"); otherwise
# the sheet text is inspected.
infer_setting_kind <- function(value, current = NULL) {
  if (is.logical(current)) return("boolean")
  if (is.integer(current)) return("integer")
  if (is.numeric(current)) return("number")
  # A text field stays text even when its value looks numeric (e.g. a
  # discount "33.33" or a notation flag "1" stored as a string); otherwise it
  # would be coerced to a number and never compare equal on re-import.
  if (is.character(current)) return("text")
  v <- tolower(trimws(as.character(value)))
  if (v %in% c("true", "false", "yes", "no")) return("boolean")
  if (grepl("^-?[0-9]+$", v)) return("integer")
  if (grepl("^-?([0-9]+\\.?[0-9]*|\\.[0-9]+)$", v)) return("number")
  "text"
}

# Read one setting's current value (NULL when it cannot be read).
senaite_setting_value <- function(name, profile = senaite_default_profile()) {
  spec <- senaite_setting_spec(name)
  auth <- senaite_credentials(profile)
  if (identical(spec$target, "registry")) {
    # plone.restapi answers @registry/<key> with the bare JSON value.
    return(senaite_request("GET", paste0(auth$base_url, "/@registry/", spec$key),
                           auth, encoding = "json"))
  }
  rec <- senaite_request("GET", paste0(auth$base_url, "/", spec$target),
                         auth, encoding = "json")
  rec[[spec$key]]
}

# The kind to use for a sheet value. An untyped (qualified) name infers it from
# the current value when one was read, otherwise from the sheet text.
setting_value_kind <- function(spec, value, current = NULL) {
  if (!identical(spec$kind, "auto")) return(spec$kind)
  infer_setting_kind(value, current)
}

# Whether a stored setting already equals the value about to be written. The
# workbook reads every cell as trimmed text, so a text setting that differs
# only in leading/trailing whitespace is treated as equal (the cell cannot
# express that whitespace); numbers compare across integer/double storage.
same_setting_value <- function(current, v) {
  if (identical(current, v)) return(TRUE)
  if (is.character(current) && is.character(v)) {
    return(identical(trimws(current), trimws(v)))
  }
  if (is.numeric(current) && is.numeric(v)) {
    return(isTRUE(all.equal(as.numeric(current), as.numeric(v))))
  }
  FALSE
}

# Apply one setting. Returns a list(action, setting). A blank value is a no-op.
senaite_apply_setting <- function(name, value, profile = senaite_default_profile(),
                                  dry_run = TRUE) {
  spec <- senaite_setting_spec(name)
  if (is_blank_value(value)) {
    return(list(action = "unchanged", setting = spec$name))
  }
  current <- tryCatch(senaite_setting_value(spec, profile), error = function(e) NULL)
  # A list/dict value cannot be represented by one sheet cell. Refuse instead
  # of writing a string that SENAITE would store as a one-element list.
  if (!is.null(current) && is.list(current) && !is.data.frame(current)) {
    stop("Setting '", spec$name, "' holds a list/dict value; the Settings sheet ",
         "only writes scalar settings. Set it in the SENAITE web UI.", call. = FALSE)
  }
  kind <- setting_value_kind(spec, value, current)
  v <- convert_value(list(kind = kind, column = spec$name), value)
  if (!is.null(current) && same_setting_value(current, v)) {
    return(list(action = "unchanged", setting = spec$name, value = v))
  }
  if (dry_run) return(list(action = "update", setting = spec$name, value = v))

  auth <- senaite_credentials(profile)
  body <- setNames(list(v), spec$key)
  path <- if (identical(spec$target, "registry")) "@registry" else spec$target
  senaite_request("PATCH", paste0(auth$base_url, "/", path), auth,
                  body = body, encoding = "json")
  list(action = "update", setting = spec$name, value = v)
}

# Comprehensive settings export (Phase 20) ---------------------------------
# A complete export enumerates every scalar setting across bika_setup, setup
# and the Plone registry, not just the curated nine. Two things are excluded
# and reported rather than written:
#   - per-instance/volatile keys and object metadata (UIDs, timestamps, ids);
#   - Plone system/generated namespaces (resource registry, bundles,
#     querystring operation definitions) that are not portable lab config.
# List/dict-valued settings cannot be re-imported from one text cell, so they
# are skipped from the sheet and recorded (and messaged) as web-UI steps.

# Keys that are object metadata / per-instance state, never a setting. Applies
# to the bika_setup and setup objects (the registry has its own namespace rule).
settings_metadata_keys <- function() {
  c("UID", "id", "title", "description", "created", "modified",
    "creation_date", "modification_date", "review_state", "layout", "version",
    "is_folderish", "items_total", "items", "parent", "next_item",
    "previous_item", "relatedItems", "lock", "language", "location", "subject",
    "rights", "creators", "contributors", "effectiveDate", "expirationDate",
    "allowDiscussion", "excludeFromNav", "nextPreviousEnabled",
    "constrainTypesMode", "immediatelyAddableTypes", "locallyAllowedTypes",
    # The ID server's per-instance object counters: volatile state, not config.
    "IDServerValues")
}

# Registry namespace prefixes that are Plone system/generated records, not
# portable configuration. Extensible; documented in the setup guide.
settings_registry_denylist <- function() {
  c("plone.bundles", "plone.resources", "plone.app.querystring",
    "plone.app.discussion", "plone.app.theming", "plone.app.layout",
    "Products.")
}

# Is a registry/object value a single scalar (writable as one sheet cell)?
is_scalar_setting_value <- function(v) {
  !is.null(v) && !is.list(v) && length(v) == 1L &&
    (is.logical(v) || is.integer(v) || is.double(v) || is.character(v))
}

# Read every Plone registry record, robustly. `GET @registry` pages 25 at a
# time; a page returns HTTP 500 if any record on it holds a value that is not
# JSON-serializable (on 2.6.0 the `plone.bundles/*.last_compilation`
# datetimes). On a failed page, bisect down to single keys, skipping the bad
# ones and still returning every other record. Returns a list of records
# (name, value); the number skipped is attached as attribute "skipped".
plone_registry_records <- function(profile = senaite_default_profile()) {
  auth <- senaite_credentials(profile)
  base <- paste0(auth$base_url, "/@registry")
  fetch <- function(start, size) {
    url <- paste0(base, "?b_start=", start, "&b_size=", size)
    # max_tries = 1: a non-serializable value fails deterministically, so a
    # retry would only add backoff before the inevitable bisection.
    senaite_request("GET", url, auth, encoding = "json", max_tries = 1L)
  }
  skipped <- 0L
  fetch_range <- function(start, size) {
    res <- tryCatch(fetch(start, size), error = function(e) e)
    if (!inherits(res, "error") && is.list(res) && !is.null(res$items)) {
      return(res$items)
    }
    if (size <= 1L) {
      skipped <<- skipped + 1L
      return(list())
    }
    mid <- size %/% 2L
    c(fetch_range(start, mid), fetch_range(start + mid, size - mid))
  }
  first <- fetch_range(0L, 25L)
  # items_total comes from any successful page; re-read the head to get it.
  head <- tryCatch(fetch(0L, 1L), error = function(e) NULL)
  total <- if (!is.null(head) && !is.null(head$items_total)) head$items_total
           else length(first)
  records <- first
  start <- 25L
  while (start < total) {
    size <- min(25L, total - start)
    records <- c(records, fetch_range(start, size))
    start <- start + size
  }
  # De-duplicate by name (bisection can overlap at a boundary) and keep order.
  nms <- vapply(records, function(r) as.character(r$name %||% ""), character(1))
  records <- records[!duplicated(nms)]
  attr(records, "skipped") <- skipped
  records
}

# Enumerate every exportable scalar setting as (name, target, key, value).
# `name` is the curated friendly name when one exists, else "target:key".
# Returns list(rows = list of lists, list_dict = character, skipped_registry = n).
enumerate_settings <- function(profile = senaite_default_profile()) {
  auth <- senaite_credentials(profile)
  map <- senaite_settings_map()
  # (target,key) -> friendly name, to label curated settings and avoid dupes.
  curated <- setNames(names(map),
                      vapply(map, function(m) paste(m$target, m$key, sep = ":"), character(1)))
  meta_keys <- settings_metadata_keys()
  deny <- settings_registry_denylist()
  rows <- list()
  list_dict <- character()
  seen <- character()
  add <- function(target, key, value) {
    qk <- paste(target, key, sep = ":")
    if (qk %in% seen) return(invisible(NULL))
    seen <<- c(seen, qk)
    if (!is_scalar_setting_value(value)) {
      if (is.list(value)) list_dict <<- c(list_dict, qk)
      return(invisible(NULL))   # null (unset) or list/dict: not a scalar row
    }
    name <- if (qk %in% names(curated)) curated[[qk]] else qk
    rows[[length(rows) + 1L]] <<- list(name = name, target = target, key = key,
                                       value = value)
    invisible(NULL)
  }
  # bika_setup and setup: every scalar key that is not object metadata.
  for (target in c("bika_setup", "setup")) {
    rec <- tryCatch(senaite_request("GET", paste0(auth$base_url, "/", target),
                                    auth, encoding = "json"),
                    error = function(e) NULL)
    if (is.null(rec)) next
    for (key in names(rec)) {
      if (startsWith(key, "@") || key %in% meta_keys) next
      add(target, key, rec[[key]])
    }
  }
  # Plone registry: every non-null scalar outside the system namespaces.
  records <- plone_registry_records(profile)
  for (r in records) {
    key <- as.character(r$name %||% "")
    if (!nzchar(key)) next
    if (any(vapply(deny, function(p) startsWith(key, p), logical(1)))) next
    add("registry", key, r$value)
  }
  list(rows = rows, list_dict = list_dict,
       skipped_registry = attr(records, "skipped") %||% 0L)
}

# Format a setting value as the text the Settings sheet reads.
setting_value_text <- function(value) {
  if (is.logical(value)) return(if (isTRUE(value)) "true" else "false")
  as.character(value)[1L]
}
