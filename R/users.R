# Lab user accounts: create a Plone user, assign SENAITE groups (which grant the
# roles), and link the user to a lab contact. Uses plone.restapi @users/@groups
# (Route A, proven in the Phase 1 spikes). The initial password is generated,
# returned once, and never written to a log.

# Resolve a contact given by email or UID: lab contacts first, then client
# contacts. Returns list(uid, type).
resolve_contact <- function(value, profile) {
  for (type in c("labcontact", "contact")) {
    f <- field("contact", "Username", kind = "ref", to = type,
               match = "email_address")
    uid <- tryCatch(resolve_ref(value, f, profile), error = function(e) {
      if (grepl("^No ", conditionMessage(e))) NULL else stop(e)
    })
    if (!is.null(uid)) return(list(uid = uid, type = type))
  }
  stop("No lab or client contact matches '", value, "' (by email or UID).",
       call. = FALSE)
}

# A strong random password (letters, digits, symbols).
generate_password <- function(n = 16L) {
  chars <- c(letters, LETTERS, 0:9, strsplit("!@#$%^&*-_=+", "")[[1L]])
  paste0(sample(chars, n, replace = TRUE), collapse = "")
}

#' Create a lab user account and link it to a contact
#'
#' Creates the account with `POST @users`, adds it to the given SENAITE groups
#' with `PATCH @groups`, and (optionally) links a lab or client contact by
#' setting its `Username`. A strong initial password is generated and returned
#' once in the result; it is never logged.
#'
#' This is an account **upsert** and is safe to re-run: if the account already
#' exists it is reused (`created = FALSE`), its groups and contact link are
#' re-applied, and its password is left alone (the returned `password` is
#' `NA`, since passwords cannot be read back) unless `reset_password = TRUE`.
#' Groups are added; membership of other groups is never removed.
#'
#' @param username Login name for the new account.
#' @param fullname Display name.
#' @param email Email address.
#' @param groups Character vector of SENAITE group ids (e.g. `"LabClerks"`).
#' @param contact Optional lab-contact or client-contact email (or UID) to
#'   link; the contact's `Username` is set to `username`.
#' @param profile Connection profile.
#' @param reset_password If the account already exists, set its password to a
#'   newly generated one. By default an existing password is left alone and the
#'   returned `password` is `NA` (it cannot be read back).
#' @param dry_run If `TRUE` (default), return the plan without creating.
#' @returns A list with `username`, `password`, `groups`, `contact_uid` and
#'   `created` (`TRUE` for a new account, `FALSE` for an existing one).
#' @examples
#' \dontrun{
#' u <- senaite_create_lab_user("jdoe", "Jane Doe", "jdoe@example.org",
#'   groups = "Analysts", contact = "jdoe@example.org", profile = "lab", dry_run = FALSE)
#' u$password  # shown once
#' }
#' @export
senaite_create_lab_user <- function(username, fullname, email,
                                    groups = "LabClerks", contact = NULL,
                                    reset_password = FALSE,
                                    profile = senaite_default_profile(),
                                    dry_run = TRUE) {
  for (arg in list(username = username, fullname = fullname, email = email)) {
    if (!is.character(arg) || length(arg) != 1L || is.na(arg) || !nzchar(trimws(arg))) {
      stop("`username`, `fullname` and `email` must be non-empty strings.", call. = FALSE)
    }
  }
  if (!is.character(groups) || !length(groups)) {
    stop("`groups` must be a non-empty character vector.", call. = FALSE)
  }
  auth <- senaite_credentials(profile)

  contact_uid <- NULL
  if (!is.null(contact)) {
    hit <- resolve_contact(contact, profile)
    contact_uid <- hit$uid
  }
  password <- generate_password()
  existing <- tryCatch(senaite_request("GET", paste0(auth$base_url, "/@users/", username),
                                      auth), sen8r_not_found = function(e) NULL, error = function(e) NULL)
  if (dry_run) {
    return(list(username = username,
                password = if (is.null(existing) || reset_password) password else NA_character_,
                groups = groups, contact_uid = contact_uid,
                created = is.null(existing), dry_run = TRUE))
  }

  # Idempotent: if the account exists, only (re)assign groups and the link.
  if (is.null(existing)) {
    senaite_request("POST", paste0(auth$base_url, "/@users"), auth,
                    body = list(username = username, fullname = fullname,
                                email = email, password = password),
                    encoding = "json")
  } else if (isTRUE(reset_password)) {
    # PATCH @users/<id> sets the password (Users and Groups permission).
    senaite_request("PATCH", paste0(auth$base_url, "/@users/", username), auth,
                    body = list(password = password), encoding = "json")
  } else {
    # The existing password cannot be read back, and the generated one was
    # not applied: do not return it as if it were valid.
    password <- NA_character_
  }

  # Add to each group (grants the group's roles).
  for (g in groups) {
    senaite_request("PATCH", paste0(auth$base_url, "/@groups/", g), auth,
                    body = list(users = setNames(list(TRUE), username)),
                    encoding = "json")
  }

  # Link the contact by setting its Username, and verify it.
  if (!is.null(contact_uid)) {
    senaite_post_json(paste0("update/", contact_uid), auth,
                      list(Username = username), encoding = "json")
    saved <- senaite_get_record(contact_uid, profile)
    if (!identical(as.character(saved$Username %||% ""), username)) {
      senaite_abort("sen8r_verify_error", paste0(
        "Contact ", contact_uid, " was not linked to user '", username, "'."),
        body = list(uid = contact_uid))
    }
  }
  # The contact's cached record now has a stale Username.
  write_cache_clear()

  if (!is.na(password)) {
    cli::cli_alert_info(
      "Password for {.val {username}} is shown once in the result; store it now (it cannot be read back).")
  }
  list(username = username, password = password, groups = groups,
       contact_uid = contact_uid, created = is.null(existing), dry_run = FALSE)
}

#' Set a user's password
#'
#' Sets the password of an existing account with `PATCH @users/<username>`.
#' Passwords cannot be read back from the API, so the returned value is the
#' password that was sent (generated when `password` is `NULL`) and the only
#' confirmation is that the request succeeded. Use
#' [senaite_create_lab_user()] to create an account.
#'
#' Not idempotent when `password` is `NULL`: every live call generates and
#' sets a new password, invalidating the previous one. Passing the same
#' password twice sets the same password twice. A dry run changes nothing.
#'
#' @param username Login name of an existing account.
#' @param password The new password, or `NULL` to generate a strong one.
#' @param profile Connection profile.
#' @param dry_run If `TRUE` (default), return the plan without changing
#'   anything.
#' @returns A list with `username`, `password`, `changed` and `dry_run`.
#'   `password` is the value that was (or would be) set.
#' @seealso [senaite_create_lab_user()]
#' @export
#' @examples
#' \dontrun{
#' r <- senaite_set_password("jdoe", profile = "lab", dry_run = FALSE)
#' r$password  # shown once
#' }
senaite_set_password <- function(username, password = NULL,
                                 profile = senaite_default_profile(),
                                 dry_run = TRUE) {
  if (!is.character(username) || length(username) != 1L || is.na(username) ||
      !nzchar(trimws(username))) {
    stop("`username` must be a non-empty string.", call. = FALSE)
  }
  if (!is.null(password) &&
      (!is.character(password) || length(password) != 1L || is.na(password) ||
       !nzchar(password))) {
    stop("`password` must be NULL or a non-empty string.", call. = FALSE)
  }
  auth <- senaite_credentials(profile)
  existing <- tryCatch(
    senaite_request("GET", paste0(auth$base_url, "/@users/", username), auth),
    sen8r_not_found = function(e) NULL)
  if (is.null(existing)) {
    stop("No user account '", username, "' exists.", call. = FALSE)
  }
  if (is.null(password)) password <- generate_password()
  if (!dry_run) {
    senaite_request("PATCH", paste0(auth$base_url, "/@users/", username), auth,
                    body = list(password = password), encoding = "json")
    cli::cli_alert_info(
      "Password for {.val {username}} was changed and is shown once in the result; store it now (it cannot be read back).")
  }
  list(username = username, password = password, changed = !dry_run,
       dry_run = dry_run)
}