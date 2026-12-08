# The single HTTP layer, built on httr2. Every request to SENAITE goes through
# senaite_request(). It sets Basic auth, a timeout and a sen8r user agent;
# retries GET requests only (never a POST); refuses redirects; recognises an
# HTML login page; and turns SENAITE's JSON error messages into classed
# conditions. Query values are sent as repeated keys by the URL builder.

# Classed error helper. `class` is a sen8r_* condition class so pipelines can
# handle specific failures; the message stays human-readable.
senaite_abort <- function(class, message, status = NA_integer_, body = NULL) {
  cond <- structure(
    class = c(class, "sen8r_error", "error", "condition"),
    list(message = message, call = NULL, status = status, body = body)
  )
  stop(cond)
}

sen8r_user_agent <- function() {
  paste0("sen8r/", as.character(utils::packageVersion("sen8r")))
}

# Perform one request. `url` is a complete API URL (see construct_senaite_url).
# Returns the parsed JSON body (simplifyVector = FALSE), or NULL for an empty
# successful POST. HTTP problems raise classed conditions.
# Keys whose value is a whole-number double, anywhere in a (possibly nested)
# body. Used to restore a decimal so SENAITE Float fields accept the value.
whole_double_keys <- function(x) {
  keys <- character()
  if (is.list(x) && !is.null(names(x))) {
    for (k in names(x)) {
      v <- x[[k]]
      if (is.double(v) && length(v) == 1L && !is.na(v) && v == floor(v)) {
        keys <- c(keys, k)
      } else if (is.list(v)) {
        keys <- c(keys, whole_double_keys(v))
      }
    }
  } else if (is.list(x)) {
    for (v in x) keys <- c(keys, whole_double_keys(v))
  }
  unique(keys)
}

senaite_request <- function(method, url, auth, body = NULL,
                            encoding = c("json", "form"), max_tries = 3L,
                            parse = c("json", "text")) {
  encoding <- match.arg(encoding)
  parse <- match.arg(parse)

  req <- httr2::request(url)
  req <- httr2::req_auth_basic(req, auth$username, auth$password)
  req <- httr2::req_user_agent(req, sen8r_user_agent())
  req <- httr2::req_timeout(req, getOption("sen8r.timeout", 60))
  req <- httr2::req_headers(req, Accept = "application/json")
  req <- httr2::req_method(req, method)
  # Refuse redirects: a 3xx is returned and reported, never followed.
  req <- httr2::req_options(req, followlocation = FALSE)
  # Handle HTTP status ourselves so we can attach SENAITE's message and class.
  req <- httr2::req_error(req, is_error = function(resp) FALSE)

  if (!is.null(body)) {
    if (encoding == "json") {
      # jsonlite emits a whole double (e.g. 5.0) as 5, which Python reads as an
      # int; SENAITE Float fields reject an int. Add a decimal back for double
      # values that are whole numbers, including nested child-grid rows.
      dbl_keys <- whole_double_keys(body)
      payload <- as.character(jsonlite::toJSON(body, auto_unbox = TRUE,
        null = "null", na = "null", digits = NA))
      for (k in dbl_keys) {
        pattern <- paste0('("', gsub("([.\\\\])", "\\\\\\\\\\1", k), '":)([0-9]+)(?=[,}])')
        payload <- gsub(pattern, "\\1\\2.0", payload, perl = TRUE)
      }
      req <- httr2::req_body_raw(req, payload, type = "application/json")
    } else {
      req <- httr2::req_body_form(req, !!!body)
    }
  }

  # Retry GET only, after 5xx or a connection failure, with backoff. A POST is
  # never retried: a failed create may already have made the object.
  backoff <- getOption("sen8r.retry_backoff", function(i) min(2^(i - 1), 30))
  resp <- NULL
  if (identical(method, "GET")) {
    for (i in seq_len(max_tries)) {
      resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
      if (inherits(resp, "error")) {
        if (i == max_tries) stop(resp)
      } else if (httr2::resp_status(resp) < 500L) {
        break
      } else if (i == max_tries) {
        break
      }
      Sys.sleep(backoff(i))
    }
  } else {
    resp <- httr2::req_perform(req)
  }

  status <- httr2::resp_status(resp)
  raw <- resp$body
  text <- if (length(raw)) rawToChar(raw) else ""
  ctype <- httr2::resp_content_type(resp)

  if (status >= 300L && status < 400L) {
    senaite_abort("sen8r_http_error", paste0(
      "SENAITE returned a redirect (HTTP ", status, "). ",
      "Check that the profile contains the final instance URL."), status)
  }

  # An HTML page (usually the login form) instead of JSON.
  if (grepl("text/html", ctype, fixed = TRUE) ||
      grepl("^\\s*<(!doctype|html)", text, ignore.case = TRUE)) {
    senaite_abort("sen8r_auth_error", paste0(
      "SENAITE returned an HTML page (HTTP ", status, "), likely a login page, ",
      "instead of JSON. Check the profile's URL and credentials."), status, text)
  }

  if (status >= 400L) {
    detail <- trimws(text)
    if (nzchar(detail) && jsonlite::validate(detail)) {
      parsed <- jsonlite::fromJSON(detail, simplifyVector = FALSE)
      if (is.list(parsed) && is.character(parsed$message) &&
          length(parsed$message) == 1L) {
        detail <- parsed$message
      }
    }
    if (!nzchar(detail)) detail <- "(SENAITE returned no error body)"
    class <- if (status %in% c(401L, 403L)) "sen8r_auth_error"
             else if (status == 404L) "sen8r_not_found"
             else "sen8r_http_error"
    prefix <- if (identical(method, "POST")) {
      paste0("SENAITE create failed (HTTP ", status, ").\n")
    } else {
      paste0("SENAITE request failed (HTTP ", status, "). ")
    }
    senaite_abort(class, paste0(prefix, substr(detail, 1L, 2000L)), status, text)
  }

  if (!nzchar(trimws(text))) {
    if (method %in% c("POST", "PATCH", "PUT", "DELETE")) return(NULL)
    senaite_abort("sen8r_http_error",
                  paste0("SENAITE returned an empty body (HTTP ", status, ")."), status)
  }

  # Some legacy browser views answer with plain text, not JSON.
  if (identical(parse, "text")) return(text)

  if (!jsonlite::validate(text)) {
    if (identical(method, "POST")) {
      senaite_abort("sen8r_http_error", paste0(
        "SENAITE returned HTTP ", status, " but the response was not JSON. ",
        "Check whether the object was created before retrying."), status, text)
    }
    senaite_abort("sen8r_http_error",
                  paste0("SENAITE returned a non-JSON body (HTTP ", status, ")."), status, text)
  }

  jsonlite::fromJSON(text, simplifyVector = FALSE)
}#' Construct a SENAITE API URL
#'
#' Build a URL under the supplied instance's `@@API/senaite/v1/` path.
#' Query parameter names and values are URL-encoded. Pass ordinary R
#' strings, not strings that have already been URL-encoded.
#'
#' @param endpoint A relative API endpoint name, such as `"client"`, or a
#'   relative record path, such as `"analysisrequest/AR-0001"`. A single
#'   leading slash is optional. Do not include a URL or query string.
#' @param params A named list of query parameters. Each value must be one
#'   non-missing character, numeric, or logical value. An empty list adds
#'   no query string.
#' @param base_url The SENAITE instance URL, including its port and instance
#'   path if applicable. Required. When called from [senaite_get()],
#'   this comes from the selected connection profile.
#'
#' @returns A single character string containing the complete API URL.
#'
#' @seealso [senaite_get()], [senaite_set_profile()]
#' @keywords internal
construct_senaite_url <- function(endpoint, params = list(), base_url) {
  if (missing(base_url)) {
    stop("Supply `base_url` explicitly.", call. = FALSE)
  }

  # Reuse the URL validation in credentials.R. This helper only builds a
  # string; the profile's HTTP opt-in is checked by senaite_credentials()
  # before the getter uses that URL for an authenticated request.
  base_url <- senaite_normalize_base_url(base_url, allow_http = TRUE)

  if (!is.character(endpoint) || length(endpoint) != 1L || is.na(endpoint)) {
    stop("`endpoint` must be a single relative API path.", call. = FALSE)
  }

  # Accept "/client" as well as "client", but not "//host", an absolute
  # URL, a query string, or a path that can escape the API directory.
  endpoint <- sub("^/", "", endpoint)
  if (!grepl("^[A-Za-z0-9._~-]+(/[A-Za-z0-9._~-]+)*\\z",
             endpoint, perl = TRUE) ||
      any(strsplit(endpoint, "/", fixed = TRUE)[[1L]] %in% c(".", ".."))) {
    stop(
      "`endpoint` must be a relative API path such as 'client' or ",
      "'analysisrequest/AR-0001'. Supply query parameters in `params`.",
      call. = FALSE
    )
  }

  api_url <- paste0(base_url, "/@@API/senaite/v1/", endpoint)

  if (!is.list(params) || is.data.frame(params)) {
    stop("`params` must be a named list, or list().", call. = FALSE)
  }
  if (!length(params)) {
    return(api_url)
  }

  keys <- names(params)
  if (is.null(keys) || anyNA(keys) || any(!nzchar(keys)) ||
      anyDuplicated(keys)) {
    stop("Each query parameter must have a unique, non-empty name.",
         call. = FALSE)
  }

  # Encode components individually so that '&' or '=' inside a value
  # stays part of that value rather than changing the query structure.
  encode <- function(x) {
    utils::URLencode(enc2utf8(x), reserved = TRUE, repeated = TRUE)
  }

  # A vector value becomes repeated keys (key=v1&key=v2), which SENAITE
  # combines with OR. Scalars are the single-value case.
  pairs <- character()
  for (i in seq_along(params)) {
    value <- params[[i]]

    if (!is.atomic(value) || is.null(value) || !length(value) || anyNA(value) ||
        !(is.character(value) || is.numeric(value) || is.logical(value))) {
      stop(
        "Query parameter '", keys[[i]],
        "' must be a non-missing character, numeric, or logical value; ",
        "a vector gives repeated keys.",
        call. = FALSE
      )
    }

    ek <- encode(keys[[i]])
    for (v in value) {
      pairs <- c(pairs, paste0(ek, "=", encode(as.character(v))))
    }
  }

  paste0(api_url, "?", paste(pairs, collapse = "&"))
}
# Fetch one JSON response from a relative SENAITE API path.
# Internal: no @export. A thin adapter over senaite_request().
senaite_get_json <- function(path, auth, query = list()) {
  url <- construct_senaite_url(
    endpoint = path,
    params = query,
    base_url = auth$base_url
  )
  senaite_request("GET", url, auth)
}