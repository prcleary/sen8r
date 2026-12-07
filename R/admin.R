# Day-to-day administration: deactivating / reactivating setup objects and
# setting a user's password. These are workflow / account operations, not
# test-data, so they work on any profile (not only test instances).

# Perform a workflow transition on an object URL, checking it is available.
# Returns the resulting review state.
perform_transition <- function(url, action, auth, comment = "") {
  wf <- senaite_request("GET", paste0(url, "/@workflow"), auth)
  available <- vapply(wf$transitions %||% list(),
                      function(t) sub(".*/", "", t$`@id` %||% ""), character(1))
  if (!action %in% available) {
    stop("Transition '", action, "' is not available; available: ",
         paste(available, collapse = ", "), ".", call. = FALSE)
  }
  res <- senaite_request("POST", paste0(url, "/@workflow/", action), auth,
                         body = list(comment = comment), encoding = "json")
  res$review_state %||% NA_character_
}

# Resolve one object by its natural key (or the singleton).
resolve_by_key <- function(entity, key, profile) {
  if (is.na(entity$key)) {
    recs <- cached_records(entity$type, profile)
    if (!length(recs)) stop("No '", entity$type, "' exists.", call. = FALSE)
    return(recs[[1L]])
  }
  values <- stats::setNames(list(key), entity$key)
  obj <- find_existing(entity, values, profile)
  if (is.null(obj)) {
    stop("No '", entity$type, "' matches ", entity$key, " = '", key, "'.",
         call. = FALSE)
  }
  obj
}

#' Deactivate a setup object
#'
#' SENAITE setup objects are deactivated rather than deleted (the API cannot
#' delete content). This performs the `deactivate` workflow transition on the
#' object matched by its natural key. Deactivated objects stay referenced by
#' historical samples but are hidden from new selection.
#'
#' @param type A registry type, e.g. `"analysisservice"`.
#' @param key The natural-key value (e.g. a service keyword, a department code).
#' @param profile Connection profile.
#' @param comment Optional transition comment.
#' @returns The resulting review state (e.g. `"inactive"`).
#' @seealso [senaite_activate()]
#' @export
#' @examples
#' \dontrun{
#' senaite_deactivate("analysisservice", "old_test", profile = "lab")
#' }
senaite_deactivate <- function(type, key, profile = senaite_default_profile(),
                               comment = "") {
  entity <- senaite_entity(type)
  if (is.null(entity)) stop(no_write_support_message(type), call. = FALSE)
  auth <- senaite_credentials(profile)
  obj <- resolve_by_key(entity, key, profile)
  perform_transition(obj$url, "deactivate", auth, comment)
}

#' Reactivate a setup object
#'
#' Performs the `activate` workflow transition on the object matched by its
#' natural key, returning it to service.
#'
#' @inheritParams senaite_deactivate
#' @returns The resulting review state (e.g. `"active"`).
#' @seealso [senaite_deactivate()]
#' @export
#' @examples
#' \dontrun{
#' senaite_activate("analysisservice", "old_test", profile = "lab")
#' }
senaite_activate <- function(type, key, profile = senaite_default_profile(),
                             comment = "") {
  entity <- senaite_entity(type)
  if (is.null(entity)) stop(no_write_support_message(type), call. = FALSE)
  auth <- senaite_credentials(profile)
  obj <- resolve_by_key(entity, key, profile)
  perform_transition(obj$url, "activate", auth, comment)
}
