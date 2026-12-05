# An in-memory stand-in for a keyring backend, so tests never touch
# Windows Credential Manager or a Linux file keyring. It provides the
# backend methods that sen8r calls.
fake_keyring <- function(prompt_password = "prompted-password") {
  store <- new.env(parent = emptyenv())
  key <- function(service, username) {
    paste(service, if (is.null(username)) "" else username, sep = "\u001f")
  }

  list(
    store = store,
    get = function(service, username = NULL, keyring = NULL) {
      k <- key(service, username)
      if (!exists(k, envir = store, inherits = FALSE)) {
        stop("The specified item could not be found in the keychain.",
             call. = FALSE)
      }
      get(k, envir = store, inherits = FALSE)
    },
    # The real backend prompts for the password; the fake supplies one.
    set = function(service, username = NULL, keyring = NULL,
                   prompt = "Password: ") {
      assign(key(service, username), prompt_password, envir = store)
      invisible(NULL)
    },
    set_with_value = function(service, username = NULL, password = NULL,
                              keyring = NULL) {
      assign(key(service, username), password, envir = store)
      invisible(NULL)
    },
    list = function(keyring = NULL) {
      ks <- ls(store)
      svc <- vapply(strsplit(ks, "\u001f", fixed = TRUE),
                    function(p) p[1], character(1))
      data.frame(service_name = svc, stringsAsFactors = FALSE)
    },
    delete = function(service, username = NULL, keyring = NULL) {
      k <- key(service, username)
      if (exists(k, envir = store, inherits = FALSE)) {
        rm(list = k, envir = store)
      }
      invisible(NULL)
    }
  )
}

# Make `backend` the keyring backend that sen8r uses until the calling test
# ends. Pass NULL to clear the cached backend.
local_fake_keyring <- function(backend = fake_keyring(),
                               .env = parent.frame()) {
  state <- .senaite_state
  old <- state$backend
  state$backend <- backend
  withr::defer(state$backend <- old, envir = .env)
  invisible(backend)
}

# Store a profile in the same format that senaite_set_profile() writes.
store_fake_profile <- function(backend, profile = "default",
                               base_url = "https://lims.example.org/senaite",
                               username = "tester", password = "s3cret",
                               allow_http = FALSE, test_instance = FALSE) {
  config <- list(base_url = base_url, username = username,
                 allow_http = allow_http, test_instance = test_instance)
  backend$set_with_value(
    service = senaite_profile_key(profile),
    username = "config",
    password = as.character(jsonlite::toJSON(config, auto_unbox = TRUE))
  )
  backend$set_with_value(
    service = senaite_password_key(base_url),
    username = username,
    password = password
  )
  invisible(backend)
}