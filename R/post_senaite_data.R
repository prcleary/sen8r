#' Create a SENAITE object from a prepared payload
#'
#' Submits a named list to the SENAITE `create` endpoint using the
#' connection settings for the selected profile.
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
