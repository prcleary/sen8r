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

# Resolve one object by its natural key (or the singleton). `prefer_inactive`
# picks the deactivated duplicate when one exists (reactivating it), and falls
# back to the active object so the transition check still reports a clear error.
resolve_by_key <- function(entity, key, profile, prefer_inactive = FALSE) {
  if (is.na(entity$key)) {
    recs <- cached_records(entity$type, profile)
    if (!length(recs)) stop("No '", entity$type, "' exists.", call. = FALSE)
    return(recs[[1L]])
  }
  values <- stats::setNames(list(key), entity$key)
  obj <- NULL
  if (isTRUE(prefer_inactive)) {
    obj <- find_existing(entity, values, profile, inactive_only = TRUE)
  }
  if (is.null(obj)) {
    obj <- find_existing(entity, values, profile)
  }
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
#' This is a one-shot transition, not a no-op repeat: once the object is
#' inactive, `deactivate` is no longer available and calling this again errors.
#' Check the object's state first if a script may run twice.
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
#' @details
#' If an active and a deactivated object share the natural key, this reactivates
#' the deactivated one; otherwise it falls back to the active object so an
#' unavailable transition is still reported clearly. The new review state is
#' returned. Like [senaite_deactivate()], a repeat call errors once the object
#' is active again, because `activate` is no longer available.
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
  obj <- resolve_by_key(entity, key, profile, prefer_inactive = TRUE)
  perform_transition(obj$url, "activate", auth, comment)
}
