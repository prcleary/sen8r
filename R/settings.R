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
  if (!is.null(current) && identical(current, v)) {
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
