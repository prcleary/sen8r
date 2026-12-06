# Every request goes through senaite_request() (R/request.R, httr2), via the two
# internal adapters senaite_get_json() and senaite_post_json(), after
# senaite_credentials() has read the profile. local_fake_senaite() replaces the
# adapters and the credential reader for the calling test, records each request,
# and answers it with the supplied responder functions, so no request leaves the
# machine. Replacing the adapters (rather than httr2 mocking) keeps query values
# type-faithful for these unit tests; the request layer itself is tested with
# httr2::local_mocked_responses() in test-request.R.

fake_auth <- function(base_url = "https://lims.example.org/senaite",
                      test_instance = TRUE) {
  list(base_url = base_url, username = "tester", password = "s3cret",
       test_instance = test_instance)
}

# `get(path, query)` and `post(path, body, encoding)` return the parsed
# response. `rest(method, url, body, encoding)` answers plone.restapi writes.
# A request without a responder fails the test.
local_fake_senaite <- function(get = NULL, post = NULL, rest = NULL,
                               test_instance = TRUE, .env = parent.frame()) {
  senaite_site_cache_clear()
  write_cache_clear()
  log <- new.env(parent = emptyenv())
  log$get <- list()
  log$post <- list()
  log$rest <- list()
  log$profiles <- character()

  local_mocked_bindings(
    senaite_credentials = function(profile = "default") {
      log$profiles <- c(log$profiles, profile)
      fake_auth(test_instance = test_instance)
    },
    # The real functions always use `auth`, so force it: callers may pass
    # senaite_credentials(profile) directly as the argument.
    senaite_get_json = function(path, auth, query = list()) {
      force(auth)
      log$get[[length(log$get) + 1L]] <- list(path = path, query = query)
      if (is.null(get)) stop("Unexpected GET request: ", path, call. = FALSE)
      get(path, query)
    },
    senaite_post_json = function(path, auth, body,
                                 encoding = c("json", "form")) {
      force(auth)
      encoding <- match.arg(encoding)
      log$post[[length(log$post) + 1L]] <-
        list(path = path, body = body, encoding = encoding)
      if (is.null(post)) stop("Unexpected POST request: ", path, call. = FALSE)
      post(path, body, encoding)
    },
    senaite_request = function(method, url, auth, body = NULL,
                               encoding = c("json", "form"), max_tries = 3L,
                               parse = c("json", "text")) {
      force(auth)
      log$rest[[length(log$rest) + 1L]] <-
        list(method = method, url = url, body = body)
      if (is.null(rest)) stop("Unexpected rest request: ", method, " ", url, call. = FALSE)
      rest(method, url, body, encoding)
    },
    .env = .env
  )
  log
}

# A collection response in the shape returned by senaite.jsonapi.
collection_response <- function(items, page = 1L, pages = 1L,
                                 count = length(items)) {
  list(count = count, pagesize = length(items), items = items, page = page,
       pages = pages, `next` = NULL, previous = NULL)
}

# A successful create response holding one new object.
create_response <- function(uid = "0123456789abcdef0123456789abcdef") {
  list(count = 1L, items = list(list(uid = uid)))
}

# Parsed JSON captured from a SENAITE 2.6.0 test instance by
# dev/capture-test-fixtures.R, with the host name replaced.
read_fixture <- function(name) {
  jsonlite::fromJSON(test_path("fixtures", name), simplifyVector = FALSE)
}

# A minimal httr response object, for tests of the internal HTTP functions.
fake_httr_response <- function(status = 200L, body = "",
                               url = "https://lims.example.org/x",
                               content_type = "application/json") {
  structure(
    list(
      url = url,
      status_code = as.integer(status),
      headers = structure(list(`content-type` = content_type),
                          class = c("insensitive", "list")),
      all_headers = list(),
      cookies = data.frame(),
      content = charToRaw(enc2utf8(body)),
      date = Sys.time(),
      times = numeric(),
      request = list(),
      handle = NULL
    ),
    class = "response"
  )
}
