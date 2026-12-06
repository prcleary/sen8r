# Site settings (the optional Settings sheet). Settings live in three places,
# all writable through plone.restapi PATCH (proven in the Phase 1 spikes):
#   - bika_setup (AT)  -> PATCH <site>/bika_setup
#   - setup (DX)       -> PATCH <site>/setup
#   - Plone registry   -> PATCH <site>/@registry
# A blank value leaves the setting unchanged.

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

# Read one setting's current value (NULL when it cannot be read).
senaite_setting_value <- function(name, profile = senaite_default_profile()) {
  spec <- senaite_settings_map()[[name]]
  if (is.null(spec)) stop("Unknown setting '", name, "'.", call. = FALSE)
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

# Apply one setting. Returns a list(action, setting). A blank value is a no-op.
senaite_apply_setting <- function(name, value, profile = senaite_default_profile(),
                                  dry_run = TRUE) {
  map <- senaite_settings_map()
  spec <- map[[name]]
  if (is.null(spec)) stop("Unknown setting '", name, "'.", call. = FALSE)
  if (is.null(value) || !nzchar(trimws(as.character(value)))) {
    return(list(action = "unchanged", setting = name))
  }
  v <- convert_value(list(kind = spec$kind, column = name), value)
  if (dry_run) return(list(action = "update", setting = name, value = v))

  current <- tryCatch(senaite_setting_value(name, profile), error = function(e) NULL)
  if (!is.null(current) && identical(current, v)) {
    return(list(action = "unchanged", setting = name, value = v))
  }

  auth <- senaite_credentials(profile)
  body <- setNames(list(v), spec$key)
  path <- if (identical(spec$target, "registry")) "@registry" else spec$target
  senaite_request("PATCH", paste0(auth$base_url, "/", path), auth,
                  body = body, encoding = "json")
  list(action = "update", setting = name, value = v)
}
