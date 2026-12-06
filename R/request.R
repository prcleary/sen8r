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
}