#' Build a SENAITE object creation payload
#'
#' @param portal_type SENAITE object type, for example `"SamplePoint"`.
#' @param parent_path Absolute site path of the destination container,
#'   for example `"/senaite/setup/samplepoints"`.
#' @param fields Named list of fields for the new object. Field names and
#'   values are preserved; SENAITE validates type-specific requirements.
#'
#' @returns A named list suitable for [post_senaite_data()].
#' @keywords internal
senaite_create_body <- function(portal_type, parent_path, fields = list()) {
  is_string <- function(x) {
    is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
  }

  if (!is_string(portal_type)) {
    stop("`portal_type` must be one non-empty string.", call. = FALSE)
  }
  if (!is_string(parent_path) || !startsWith(parent_path, "/")) {
    stop("`parent_path` must be a site path beginning with '/'.", call. = FALSE)
  }
  if (!is.list(fields) || is.data.frame(fields)) {
    stop("`fields` must be a named list or list().", call. = FALSE)
  }

  if (length(fields)) {
    keys <- names(fields)
    if (is.null(keys) || anyNA(keys) || any(!nzchar(keys)) ||
        anyDuplicated(keys)) {
      stop("Each field must have a unique, non-empty name.", call. = FALSE)
    }
    if (any(keys %in% c("portal_type", "parent_path"))) {
      stop("Supply `portal_type` and `parent_path` as arguments, not fields.",
           call. = FALSE)
    }
  }

  c(list(portal_type = portal_type, parent_path = parent_path), fields)
}
#' Create a SENAITE object from a prepared payload
#'
#' Submits a named list to the SENAITE `create` endpoint using the
#' connection settings for the selected profile.
#'
#' This always posts a new object: there is no natural-key matching, no
#' de-duplication and no read-back verification. Prefer [senaite_create()]
#' for repeatable work; if a post here fails, check SENAITE before retrying,
#' as the object may still have been created.
#'
#' @param body A non-empty named list containing the create payload.
#'   Field names and nested values are passed to the API without flattening.
#' @param profile Name of the connection profile saved by [senaite_set_profile()].
#' @param encoding Request body encoding. Defaults to `"json"`; use `"form"`
#'   for a URL-encoded form.
#'
#' @returns The parsed, unflattened JSON response, or `NULL` for an empty
#'   successful response. HTTP errors raise an error.
#'
#' @seealso [senaite_set_profile()], [senaite_get()]
#' @keywords internal
post_senaite_data <- function(body, profile = "default", encoding = c("json", "form")) {
  keys <- names(body)

  if (!is.list(body) || is.data.frame(body) || !length(body) ||
      is.null(keys) || anyNA(keys) || any(!nzchar(keys)) ||
      anyDuplicated(keys)) {
    stop(
      "`body` must be a non-empty list with unique, non-empty names.",
      call. = FALSE
    )
  }

  auth <- senaite_credentials(profile)
  senaite_post_json(path = "create", auth = auth, body = body, encoding = match.arg(encoding))
}

# Internal helper: send one POST request using resolved credentials.
# A thin adapter over senaite_request().
senaite_post_json <- function(path, auth, body, encoding = c("json", "form")) {
  url <- construct_senaite_url(
    endpoint = path,
    params = list(),
    base_url = auth$base_url
  )
  senaite_request("POST", url, auth, body = body, encoding = match.arg(encoding))
}
#' Create a SENAITE object
#'
#' Builds a payload with [senaite_create_body()] and submits it with
#' [post_senaite_data()]. To inspect a payload without creating an object,
#' use [senaite_create_body()] on its own.
#'
#' @inheritParams senaite_create_body
#' @inheritParams post_senaite_data
#' @returns The response from [post_senaite_data()], returned unchanged.
#' @examples
#' \dontrun{
#' created <- create_senaite_object(
#'   portal_type = "SamplePoint",
#'   parent_path = "/senaite/setup/samplepoints",
#'   fields = list(title = "Training sample point"),
#'   profile = "default"
#' )
#' }
#' @keywords internal
create_senaite_object <- function(portal_type, parent_path, fields = list(),
                                  profile = "default") {
  body <- senaite_create_body(
    portal_type = portal_type,
    parent_path = parent_path,
    fields = fields
  )

  post_senaite_data(body = body, profile = profile)
}
