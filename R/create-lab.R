#' Create a SENAITE department
#'
#' Creates a department using the URL-encoded form tested with SENAITE 2.6.0.
#' The manager must already exist as a LabContact. After creation, fetches
#' the saved department and verifies its code and manager UID.
#'
#' @details
#' This is a convenience wrapper for one object. The registry-driven
#' [senaite_create()] covers the same type and supports `dry_run` and
#' `if_exists`; use it for a workbook or a repeatable script. Either route
#' reads the saved object back and compares it with what was sent.
#'
#' Unlike [senaite_create()], this is **not an upsert**: it first checks for a
#' department with the same title or code in `parent_path` and errors before
#' posting if one exists. A re-run therefore fails rather than duplicating or
#' updating — use [senaite_create()] (matched by `department_id`) to update an
#' existing department.
#'
#' @param title Department title, for example `"Haematology"`.
#' @param department_id Department code, for example `"Haem"`.
#' @param manager_uid UID of the existing LabContact who manages the department.
#' @param profile SENAITE connection profile.
#' @param parent_path Site path to the departments folder.
#' @returns The original create response, after successful verification.
#' @examples
#' \dontrun{
#' senaite_create_department("Microbiology", "MICRO", manager_uid, profile = "lab")
#' }
#' @export
senaite_create_department <- function(title, department_id, manager_uid,
                              profile = "default",
                              parent_path = "/senaite/setup/departments") {
  inputs <- list(title = title, department_id = department_id,
                 manager_uid = manager_uid)
  for (key in names(inputs)) {
    x <- inputs[[key]]
    if (!is.character(x) || length(x) != 1L || is.na(x) ||
        !nzchar(trimws(x))) {
      stop("`", key, "` must be one non-empty string.", call. = FALSE)
    }
  }

  title <- trimws(title)
  department_id <- trimws(department_id)
  manager_uid <- trimws(manager_uid)

  read_departments <- function() {
    senaite_get("department", complete = TRUE, profile = profile)
  }

  # Catch an accidental rerun before issuing a write.
  same_text <- function(x, y) {
    is.character(x) && length(x) == 1L && !is.na(x) &&
      tolower(trimws(x)) == tolower(y)
  }
  existing <- read_departments()
  duplicate <- vapply(existing, function(x) {
    identical(x$parent_path, parent_path) &&
      (same_text(x$title, title) || same_text(x$department_id, department_id))
  }, logical(1))
  if (any(duplicate)) {
    stop("A department with that title or code already exists in ",
         parent_path, ". Nothing was posted.", call. = FALSE)
  }

  # Write names follow the 2.6.0 form example; read names differ below.
  form <- senaite_create_body(
    portal_type = "Department",
    parent_path = parent_path,
    fields = list(title = title, DepartmentID = department_id,
                  Manager = manager_uid)
  )
  created <- post_senaite_data(body = form, profile = profile, encoding = "form")

  if (length(created$items) != 1L || is.null(created$items[[1L]]$uid)) {
    stop("POST succeeded but did not return one department UID. ",
         "Check SENAITE before retrying.", call. = FALSE)
  }
  uid <- created$items[[1L]]$uid

  saved <- tryCatch(
    Filter(function(x) identical(x$uid, uid), read_departments()),
    error = function(e) {
      stop("POST succeeded for department ", uid, ", but read-back failed: ",
           conditionMessage(e), ". Do not repost.", call. = FALSE)
    }
  )
  if (length(saved) != 1L ||
      !identical(saved[[1L]]$department_id, department_id) ||
      !is.list(saved[[1L]]$manager) ||
      !identical(saved[[1L]]$manager$uid, manager_uid)) {
    stop("Department ", uid, " was created, but its saved code or manager ",
         "could not be verified. Do not repost.", call. = FALSE)
  }

  write_cache_clear()
  created
}
#' Create a SENAITE laboratory contact
#'
#' Creates one LabContact and reads it back by UID to verify every supplied
#' contact field. Optional fields set to NULL are omitted from the POST.
#' Names are not unique; calling this function again can create a duplicate.
#'
#' @details
#' This is a convenience wrapper for one object. The registry-driven
#' [senaite_create()] covers the same type and supports `dry_run` and
#' `if_exists`; use it for a workbook or a repeatable script. Either route
#' reads the saved object back and compares it with what was sent.
#'
#' Unlike [senaite_create()], this is **not idempotent**: every call posts a
#' new contact. Names are not unique and no existing contact is matched or
#' updated, so re-running duplicates the contact. In a repeatable script use
#' [senaite_create()] with the contact's `email_address` as the natural key.
#'
#' @param firstname Contact's first name.
#' @param surname Contact's surname.
#' @param profile SENAITE connection profile.
#' @param parent_path Site path to the laboratory contacts folder.
#' @param salutation Optional greeting title, as entered in the web UI.
#' @param job_title Optional job title.
#' @param email_address Optional email address.
#' @param business_phone,business_fax,home_phone,mobile_phone Optional
#'   telephone or fax numbers. Supply as character strings.
#' @param middle_initial Optional middle initial, as entered in the web UI.
#' @param middle_name Optional middle name, as entered in the web UI.
#' @param physical_address,postal_address Optional named lists of address
#'   components. Allowed names are `address`, `city`, `district`, `state`,
#'   `zip`, and `country`. Supply values as non-empty strings; omit unused
#'   components. Use a string for `zip` to preserve leading zeros.
#' @returns The original create response. The new contact's UID is in
#'   `result$items[[1L]]$uid`.
#' @examples
#' \dontrun{
#' senaite_create_lab_contact("Ada", "Lovelace", email_address = "ada@example.org",
#'   profile = "lab")
#' }
#' @export
senaite_create_lab_contact <- function(firstname, surname, profile = "default",
                              parent_path = "/senaite/bika_setup/bika_labcontacts",
                              salutation = NULL, job_title = NULL,
                              email_address = NULL, business_phone = NULL,
                              business_fax = NULL, home_phone = NULL,
                              mobile_phone = NULL, middle_initial = NULL,
                              middle_name = NULL, physical_address = NULL,
                              postal_address = NULL) {
  check_text <- function(x, name) {
    if (!is.character(x) || length(x) != 1L || is.na(x) ||
        !nzchar(trimws(x))) {
      stop("`", name, "` must be one non-empty string.", call. = FALSE)
    }
    trimws(x)
  }

  parent_path <- check_text(parent_path, "parent_path")
  fields <- list(
    Firstname = check_text(firstname, "firstname"),
    Surname   = check_text(surname, "surname")
  )

  optional <- list(
    Salutation    = salutation,
    JobTitle      = job_title,
    EmailAddress  = email_address,
    BusinessPhone = business_phone,
    BusinessFax   = business_fax,
    HomePhone     = home_phone,
    MobilePhone   = mobile_phone,
    Middleinitial = middle_initial,
    Middlename = middle_name
  )

  for (key in names(optional)) {
    if (!is.null(optional[[key]])) {
      fields[[key]] <- check_text(optional[[key]], key)
    }
  }

  check_address <- function(x, name) {
    allowed <- c("address", "city", "district", "state", "zip", "country")
    keys <- names(x)

    if (!is.list(x) || is.data.frame(x) || !length(x) ||
        is.null(keys) || anyNA(keys) || any(!nzchar(keys)) ||
        anyDuplicated(keys) || !all(keys %in% allowed)) {
      stop("`", name, "` must be a non-empty named list with unique keys ",
           "chosen from: ", paste(allowed, collapse = ", "), ".",
           call. = FALSE)
    }

    for (key in keys) {
      x[[key]] <- check_text(x[[key]], paste0(name, "$", key))
    }
    x
  }

  addresses <- list()
  if (!is.null(physical_address)) {
    addresses$PhysicalAddress <- check_address(physical_address, "physical_address")
  }
  if (!is.null(postal_address)) {
    addresses$PostalAddress <- check_address(postal_address, "postal_address")
  }

  form <- senaite_create_body(
    portal_type = "LabContact",
    parent_path = parent_path,
    fields = c(fields, addresses)
  )
  created <- post_senaite_data(
    body = form,
    profile = profile,
    encoding = if (length(addresses)) "json" else "form"
  )
  uid <- if (length(created$items) == 1L) created$items[[1L]]$uid
  if (!is.character(uid) || length(uid) != 1L || is.na(uid) || !nzchar(uid)) {
    stop("POST returned without one lab contact UID. ",
         "Check SENAITE before retrying.", call. = FALSE)
  }

  saved <- tryCatch(
    senaite_get_record(uid, profile = profile),
    error = function(e) {
      stop("LabContact ", uid, " was created, but read-back failed: ",
           conditionMessage(e), ". Do not repost.", call. = FALSE)
    }
  )

  verified <- vapply(names(fields), function(key) {
    identical(saved[[key]], fields[[key]])
  }, logical(1))

  if (any(!verified)) {
    stop("LabContact ", uid, " was created, but these fields did not ",
         "read back exactly as submitted: ",
         paste(names(fields)[!verified], collapse = ", "),
         ". Inspect the saved record; do not repost.", call. = FALSE)
  }

  mismatches <- character()
  for (key in names(addresses)) {
    expected <- addresses[[key]]
    actual <- saved[[key]]

    for (part in names(expected)) {
      if (!is.list(actual) || !identical(actual[[part]], expected[[part]])) {
        mismatches <- c(mismatches, paste0(key, "$", part))
      }
    }
  }

  if (length(mismatches)) {
    stop("LabContact ", uid, " was created, but these address components ",
         "did not read back exactly as submitted: ",
         paste(mismatches, collapse = ", "),
         ". Inspect the saved record. Do not repost.", call. = FALSE)
  }
  # Later lookups (e.g. a user's contact) must see this contact, not a
  # collection cached before it existed.
  write_cache_clear()
  # Cross-cutting rule: announce the manual steps this type still leaves.
  notify_manual_steps("labcontact")
  created
}
