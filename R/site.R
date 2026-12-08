# Site and add-on discovery, cached per profile (per instance URL) for the
# session. Add-ons are detected by probing a representative type endpoint:
# a collection means the add-on is installed, a 404 means it is absent. This
# works for low-privilege accounts that cannot read @addons.

.senaite_site <- new.env(parent = emptyenv())

# One representative type per supported add-on.
senaite_addon_probe_types <- function() {
  c(
    "senaite.patient"       = "patient",
    "senaite.ast"           = "astpanel",
    "senaite.abx"           = "antibiotic",
    "senaite.microorganism" = "microorganism",
    "senaite.diagnosis"     = "disease"
  )
}

# Clear the discovery cache (used by tests and after a profile changes).
senaite_site_cache_clear <- function() {
  rm(list = ls(.senaite_site), envir = .senaite_site)
  invisible(NULL)
}

#' List the SENAITE add-ons installed on an instance
#'
#' Detects the supported add-ons (senaite.patient, senaite.ast, senaite.abx,
#' senaite.microorganism, senaite.diagnosis) by probing a representative type
#' endpoint for each. The result is cached per instance for the session.
#'
#' @param profile Connection profile.
#' @param refresh If `TRUE`, re-detect instead of using the cached result.
#' @details
#' Detection probes one representative type per add-on, so it also works for a
#' low-privilege pipeline account that cannot read `@addons`. The result is
#' cached per instance URL for the session; pass `refresh = TRUE` after an
#' add-on is installed. Getter calls check the relevant add-on automatically.
#'
#' @returns A character vector of installed add-on ids.
#' @examples
#' \dontrun{
#' senaite_addons(profile = "lab")
#' }
#' @export
senaite_addons <- function(profile = senaite_default_profile(), refresh = FALSE) {
  auth <- senaite_credentials(profile)
  key <- auth$base_url
  if (is.null(.senaite_site$addons)) .senaite_site$addons <- list()
  if (!refresh && !is.null(.senaite_site$addons[[key]])) {
    return(.senaite_site$addons[[key]])
  }

  probes <- senaite_addon_probe_types()
  installed <- character()
  for (addon in names(probes)) {
    ok <- tryCatch({
      senaite_get_json(probes[[addon]], auth, list(limit = 1))
      TRUE
    }, sen8r_not_found = function(e) FALSE, error = function(e) FALSE)
    if (ok) installed <- c(installed, addon)
  }
  .senaite_site$addons[[key]] <- installed
  installed
}

#' Whether a SENAITE add-on is installed
#'
#' @param addon An add-on id, e.g. `"senaite.ast"`.
#' @param profile Connection profile.
#' @details
#' Shorthand for `"senaite.ast" %in% senaite_addons(...)`. Use it to guard code
#' that needs an add-on, for example
#' `if (senaite_has_addon("senaite.ast")) ...`. A getter for a missing add-on
#' raises `sen8r_addon_missing` rather than returning an empty result.
#'
#' @returns `TRUE` or `FALSE`.
#' @examples
#' \dontrun{
#' senaite_has_addon("senaite.ast", profile = "lab")
#' }
#' @export
senaite_has_addon <- function(addon, profile = senaite_default_profile()) {
  addon %in% senaite_addons(profile)
}

# Raise a classed error when a type's add-on is not installed.
senaite_require_addon <- function(type, profile) {
  entry <- senaite_registry_entry(type)
  if (is.null(entry) || is.na(entry$addon)) return(invisible(NULL))
  if (!senaite_has_addon(entry$addon, profile)) {
    senaite_abort("sen8r_addon_missing", paste0(
      "Type '", type, "' needs the add-on '", entry$addon,
      "', which is not installed on profile '", profile, "'."))
  }
  invisible(NULL)
}