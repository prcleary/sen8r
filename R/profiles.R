# SENAITE connection profiles.
#
# Public functions:
#   senaite_set_profile()      Create or update a named connection profile.
#   senaite_list_profiles()    List the profiles stored on this computer.
#   senaite_remove_profile()   Remove a profile's local credentials.
#   senaite_check_connection() Verify a profile can reach its instance.
#
# Internal, for API callers:
#   senaite_credentials()      Read a profile's URL, username and password.
#   senaite_default_profile()  Resolve the default profile name.


# Backend selection --------------------------------------------------------

# Reuse the selected backend within the current R session.
# This environment holds the backend object, not a list of SENAITE passwords.
.senaite_state <- new.env(parent = emptyenv())

# Wrapped so tests can mock the operating system and cover both backends.
senaite_os <- function() Sys.info()[["sysname"]]

senaite_backend <- function() {
  if (!is.null(.senaite_state$backend)) {
    return(.senaite_state$backend)
  }

  os <- senaite_os()

  backend <- switch(
    os,
    Windows = keyring::backend_wincred$new(),
    Linux   = keyring::backend_file$new(),
    stop(
      "SENAITE credential storage is supported on Windows and Linux. ",
      "Detected OS: ", os, ".",
      call. = FALSE
    )
  )

  .senaite_state$backend <- backend
  backend
}

# On Linux a scheduled job cannot answer a passphrase prompt. Unlock the file
# keyring from a passphrase file that only the job's account can read, named by
# SEN8R_KEYRING_PASSPHRASE_FILE. Interactive sessions still prompt as usual.
senaite_unlock_keyring <- function(backend = senaite_backend()) {
  if (!identical(senaite_os(), "Linux")) return(invisible(FALSE))
  if (!is.function(backend$keyring_is_locked)) return(invisible(FALSE))
  if (!backend$keyring_is_locked()) return(invisible(FALSE))
  path <- Sys.getenv("SEN8R_KEYRING_PASSPHRASE_FILE")
  if (!nzchar(path) || !file.exists(path)) return(invisible(FALSE))
  passphrase <- readLines(path, n = 1L, warn = FALSE)
  backend$keyring_unlock(password = passphrase)
  invisible(TRUE)
}


# Key names and validation -------------------------------------------------

# The profile entry stores connection settings, not the password.
senaite_profile_key <- function(profile) {
  if (!is.character(profile) || length(profile) != 1L || is.na(profile) ||
      !grepl("^[A-Za-z0-9][A-Za-z0-9_-]*$", profile)) {
    stop(
      "`profile` must be a name such as 'default', 'production', or 'lab-lan'.",
      call. = FALSE
    )
  }

  paste0("sen8r:profile:", profile)
}

# The service name includes the scheme, host, port, and instance path.
# The backend's separate username argument identifies the account.
senaite_password_key <- function(base_url) {
  paste0("sen8r:password:", base_url)
}

senaite_normalize_base_url <- function(base_url, allow_http = FALSE) {
  if (!is.logical(allow_http) || length(allow_http) != 1L || is.na(allow_http)) {
    stop("`allow_http` must be TRUE or FALSE.", call. = FALSE)
  }

  if (!is.character(base_url) || length(base_url) != 1L || is.na(base_url)) {
    stop("Supply one SENAITE instance URL.", call. = FALSE)
  }

  # Accept a pasted URL with surrounding whitespace or a trailing slash.
  base_url <- sub("/+$", "", trimws(base_url))

  if (!grepl("^https?://", base_url) ||
      grepl("[?#[:space:][:cntrl:]]", base_url) ||
      grepl("\\", base_url, fixed = TRUE)) {
    stop(
      "Use a full http:// or https:// instance URL without spaces, ",
      "backslashes, a query string, or a fragment.",
      call. = FALSE
    )
  }

  url <- httr2::url_parse(base_url)

  if (is.null(url$hostname) || !nzchar(url$hostname) ||
      !is.null(url$username) || !is.null(url$password)) {
    stop(
      "The URL must include a hostname or IP address. ",
      "Supply the username and password separately, not in the URL.",
      call. = FALSE
    )
  }

  if (identical(url$scheme, "http") && !allow_http) {
    stop(
      "This SENAITE instance uses HTTP. Use HTTPS if available, or set ",
      "`allow_http = TRUE` when configuring this profile.",
      call. = FALSE
    )
  }

  base_url
}

# The default profile: an explicit option, then the environment, then "default".
senaite_default_profile <- function() {
  opt <- getOption("sen8r.profile")
  if (is.character(opt) && length(opt) == 1L && !is.na(opt) && nzchar(opt)) {
    return(opt)
  }
  env <- Sys.getenv("SEN8R_PROFILE")
  if (nzchar(env)) return(env)
  "default"
}


# Public profile functions -------------------------------------------------

#' Configure credentials for a named SENAITE instance
#'
#' Stores connection settings and a password for a SENAITE instance.
#' Windows uses Windows Credential Store. Linux uses an encrypted file
#' keyring, which may prompt for its own passphrase when created or unlocked.
#' The keyring passphrase is separate from the SENAITE account password.
#'
#' @param profile Local profile name, such as `"default"`, `"lab-lan"`,
#'   or `"production"`. Run setup again with the same name to update it.
#' @param base_url Full SENAITE instance URL, including its port and instance
#'   path if applicable. If `NULL`, prompts interactively.
#' @param username SENAITE account name. If `NULL`, prompts interactively.
#' @param allow_http Whether to accept an unencrypted HTTP URL for this
#'   profile. Defaults to `FALSE`. Only enable this deliberately.
#' @param test_instance Whether this profile points at a disposable test
#'   instance. Test-data functions refuse any profile not marked as a test
#'   instance. Defaults to `FALSE`.
#'
#' @details Profiles using the same instance URL and username share a
#'   password entry. Updating that password updates it for both profiles.
#'   Setup stores credentials; it does not test a login to SENAITE.
#'
#' @returns Invisibly returns `NULL`.
#' @examples
#' \dontrun{
#' senaite_set_profile(
#'   profile = "sandbox",
#'   base_url = "https://lims.example.org/senaite",
#'   test_instance = TRUE
#' )
#' }
#' @export
senaite_set_profile <- function(profile = "default", base_url = NULL,
                                username = NULL, allow_http = FALSE,
                                test_instance = FALSE) {
  profile_key <- senaite_profile_key(profile)

  if (!is.logical(test_instance) || length(test_instance) != 1L ||
      is.na(test_instance)) {
    stop("`test_instance` must be TRUE or FALSE.", call. = FALSE)
  }

  if (!interactive()) {
    stop("Run senaite_set_profile() in an interactive R session.", call. = FALSE)
  }

  backend <- senaite_backend()

  if (is.null(base_url)) {
    base_url <- readline(sprintf("SENAITE instance URL for '%s': ", profile))
  }
  base_url <- senaite_normalize_base_url(base_url, allow_http = allow_http)

  uses_http <- startsWith(base_url, "http://")
  if (uses_http) {
    warning(
      "HTTP is enabled for ", base_url, ". Credentials and API data ",
      "will not be encrypted in transit.",
      call. = FALSE,
      immediate. = TRUE
    )
  }

  if (is.null(username)) {
    username <- readline(sprintf("SENAITE username for %s: ", base_url))
  }
  if (!is.character(username) || length(username) != 1L || is.na(username) ||
      !nzchar(trimws(username))) {
    stop("Supply a non-empty SENAITE username.", call. = FALSE)
  }
  username <- trimws(username)

  config <- list(
    base_url      = base_url,
    username      = username,
    allow_http    = uses_http,
    test_instance = test_instance
  )

  # The backend prompts for the password without putting it in R history.
  # Write it first so cancelling the prompt does not repoint the profile.
  message("Enter the SENAITE account password for ", username, " at ", base_url, ".")
  backend$set(
    service  = senaite_password_key(base_url),
    username = username
  )

  backend$set_with_value(
    service  = profile_key,
    username = "config",
    password = as.character(jsonlite::toJSON(config, auto_unbox = TRUE))
  )

  message("Saved SENAITE profile '", profile, "' for ", base_url, ".")
  invisible(NULL)
}

#' List the SENAITE profiles stored on this computer
#'
#' @details
#' This lists the profile names only; the URL, account and keyring entry stay in
#' the operating system's credential store. Use [senaite_check_connection()] to
#' test one, and [senaite_remove_profile()] to delete one.
#'
#' @returns A character vector of profile names, sorted. An empty store
#'   returns `character(0)`.
#' @examples
#' \dontrun{
#' senaite_list_profiles()
#' }
#' @export
senaite_list_profiles <- function() {
  backend <- senaite_backend()
  if (!is.function(backend$list)) {
    stop("This credential backend cannot list profiles.", call. = FALSE)
  }
  items <- backend$list()
  services <- if (is.data.frame(items)) items$service else items$service_name
  keys <- services[grepl("^sen8r:profile:", services)]
  sort(sub("^sen8r:profile:", "", keys))
}

#' Remove a SENAITE profile's local credentials
#'
#' Deletes the profile's settings and its password entry from the local
#' credential store. It does not touch anything on the SENAITE instance.
#'
#' @param profile Name of the profile to remove.
#' @details
#' Profiles that point at the same instance URL and username share one password
#' entry. Removing any of them deletes that shared password; the other profiles
#' remain but will ask for the password again. Nothing on the SENAITE instance
#' is changed.
#'
#' @returns Invisibly returns `TRUE` if a profile was removed, `FALSE` if it
#'   did not exist.
#' @examples
#' \dontrun{
#' senaite_remove_profile("old-lab")
#' }
#' @export
senaite_remove_profile <- function(profile) {
  profile_key <- senaite_profile_key(profile)
  backend <- senaite_backend()

  config_json <- tryCatch(
    backend$get(service = profile_key, username = "config"),
    error = function(e) NULL
  )
  if (is.null(config_json)) return(invisible(FALSE))

  config <- jsonlite::fromJSON(config_json)
  backend$delete(service = profile_key, username = "config")
  tryCatch(
    backend$delete(service = senaite_password_key(config$base_url),
                   username = config$username),
    error = function(e) NULL
  )
  invisible(TRUE)
}

#' Check that a profile can reach its SENAITE instance
#'
#' Reads the profile and requests the instance's version endpoint. Reports the
#' instance URL, account and SENAITE version. Raises a classed error if the
#' instance cannot be reached or the credentials are rejected.
#'
#' @param profile Name of the connection profile. Defaults to the resolved
#'   default profile: option `sen8r.profile`, then `SEN8R_PROFILE`, then
#'   `"default"`.
#' @details
#' This is the quickest way to prove that a profile is usable: it reads the
#' version endpoint with the stored credentials and reports the instance URL,
#' account and SENAITE version. It does not test write permission; use a
#' `dry_run = TRUE` create for that.
#'
#' @returns A named list with `base_url`, `username`, `version`, `url`,
#'   `target_version` (the SENAITE version this sen8r release targets) and
#'   `version_match` (whether the instance matches the target).
#' @examples
#' \dontrun{
#' senaite_check_connection(profile = "lab")
#' }
#' @export
senaite_check_connection <- function(profile = senaite_default_profile()) {
  auth <- senaite_credentials(profile)
  version <- senaite_get_json(path = "version", auth = auth)
  target <- senaite_target_version()
  match <- !is.na(target) && identical(as.character(version$version), target)
  if (!is.na(target) && !match) {
    cli::cli_alert_info(paste0("Instance SENAITE ", version$version,
      " differs from the version this sen8r release targets (", target,
      "); write routes are verified against ", target, "."))
  }
  list(
    base_url = auth$base_url,
    username = auth$username,
    version  = version$version,
    url      = version$url,
    target_version = target,
    version_match = match
  )
}


# Internal retrieval function ----------------------------------------------

# Use this inside the package's HTTP request code. Do not log or print its
# result: the password must be available in memory to authenticate a request.
senaite_credentials <- function(profile = senaite_default_profile()) {
  profile_key <- senaite_profile_key(profile)
  backend <- senaite_backend()
  senaite_unlock_keyring(backend)

  config_json <- tryCatch(
    backend$get(service = profile_key, username = "config"),
    error = function(e) {
      stop(
        "Cannot read SENAITE profile '", profile, "'. ",
        "Check that the credential store can be unlocked and that you ",
        "have run senaite_set_profile() for this profile.\n",
        "Backend message: ", conditionMessage(e),
        call. = FALSE
      )
    }
  )

  config <- jsonlite::fromJSON(config_json)
  base_url <- senaite_normalize_base_url(
    config$base_url,
    allow_http = isTRUE(config$allow_http)
  )

  password <- backend$get(
    service  = senaite_password_key(base_url),
    username = config$username
  )

  invisible(list(
    base_url      = base_url,
    username      = config$username,
    password      = password,
    test_instance = isTRUE(config$test_instance)
  ))
}