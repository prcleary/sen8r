# Reading: senaite_get() and friends. These are agnostic to the metadata — the
# type/endpoint is an argument, and the registry supplies catalog/add-on facts.

#' Retrieve records of one SENAITE type
#'
#' Pages through a collection, sorting on a fixed index and de-duplicating by
#' UID so records that change mid-download are not skipped or duplicated.
#'
#' @param type A SENAITE type/endpoint name, such as `"analysisrequest"` or
#'   `"client"`. Supply a name, not a URL.
#' @param query A named list of filters. A vector value becomes repeated keys
#'   (combined with OR). Do not include `limit` or `b_start`; paging is managed.
#' @param complete If `TRUE`, return every field (`complete=yes`), not just the
#'   catalog metadata columns.
#' @param children If `TRUE`, include child objects (`children=yes`).
#' @param page_size Positive whole number of records per page.
#' @param flatten If `TRUE`, return a [senaite_flatten()] data.table instead of
#'   a list of records.
#' @param profile Connection profile. Defaults to the resolved default profile.
#' @param verbose If `TRUE`, report download progress.
#'
#' @details
#' The download uses a fixed `created` sort (unless you supply `sort_on`) and
#' keeps the first copy of each UID, so a record that changes during the
#' download cannot duplicate a row. Catalog metadata is the default; use
#' `complete = TRUE` when you need fields that are not indexed, and
#' `flatten = TRUE` for a data.table. A type whose add-on is missing raises
#' `sen8r_addon_missing` before any request.
#'
#' @returns A list of records (or a data.table when `flatten = TRUE`). An empty
#'   collection returns an empty list. A non-collection response is an error.
#' @examples
#' \dontrun{
#' # Catalog metadata is fast; complete = TRUE reads full records.
#' samples <- senaite_get("analysisrequest",
#'                        query = list(review_state = "verified"))
#' # A flattened data.table, one row per record.
#' senaite_get("analysisrequest", query = list(review_state = "verified"),
#'             flatten = TRUE)
#' }
#' @export
senaite_get <- function(type, query = list(), complete = FALSE, children = FALSE,
                        page_size = 100, flatten = FALSE,
                        profile = senaite_default_profile(),
                        verbose = getOption("sen8r.verbose", interactive())) {
  if (!is.character(type) || length(type) != 1L || is.na(type) ||
      !grepl("^[A-Za-z][A-Za-z0-9_]*$", type)) {
    stop("`type` must be a single endpoint name, e.g. 'client', not a URL.",
         call. = FALSE)
  }
  if (!is.list(query) || is.data.frame(query)) {
    stop("`query` must be a named list, or list().", call. = FALSE)
  }
  if (length(query)) {
    nm <- names(query)
    if (is.null(nm) || anyNA(nm) || any(!nzchar(nm)) || anyDuplicated(nm)) {
      stop("Each entry in `query` must have a unique, non-empty name.", call. = FALSE)
    }
    if (any(nm %in% c("limit", "b_start"))) {
      stop("Use `page_size` for page size; do not supply `limit` or `b_start`.",
           call. = FALSE)
    }
  }
  if (!is.numeric(page_size) || length(page_size) != 1L || !is.finite(page_size) ||
      page_size < 1 || page_size != floor(page_size)) {
    stop("`page_size` must be a positive whole number.", call. = FALSE)
  }
  for (flag in list(complete = complete, children = children,
                    flatten = flatten, verbose = verbose)) {
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag)) {
      stop("`complete`, `children`, `flatten` and `verbose` must be TRUE or FALSE.",
           call. = FALSE)
    }
  }

  auth <- senaite_credentials(profile)
  senaite_require_addon(type, profile)
  params <- query
  if (complete) params$complete <- "yes"
  if (children) params$children <- "yes"
  # A stable sort keeps paging consistent while records change.
  if (is.null(params$sort_on)) params$sort_on <- "created"

  fetch_page <- function(page, offset) {
    q <- params
    q$limit <- page_size
    if (offset > 0) q$b_start <- offset
    if (verbose) cli::cli_alert_info("Downloading {type}: page {page}")
    senaite_get_json(path = type, auth = auth, query = q)
  }

  first <- fetch_page(1L, 0)
  if (is.null(first[["pages"]])) {
    stop("Endpoint '", type, "' did not return a collection. Use ",
         "senaite_get_record() for one record or senaite_version() for version.",
         call. = FALSE)
  }
  n_pages <- suppressWarnings(as.numeric(first[["pages"]]))
  if (length(n_pages) != 1L || !is.finite(n_pages) || n_pages < 0 ||
      n_pages != floor(n_pages)) {
    stop("SENAITE returned an invalid 'pages' value.", call. = FALSE)
  }
  if (n_pages == 0) {
    return(if (flatten) senaite_flatten(list()) else list())
  }

  page_items <- function(body, page) {
    items <- body[["items"]]
    if (is.null(items) || !is.list(items)) {
      stop("SENAITE page ", page, " did not contain an 'items' list.", call. = FALSE)
    }
    items
  }

  batches <- vector("list", n_pages)
  batches[[1L]] <- page_items(first, 1L)
  if (n_pages > 1L) {
    for (page in seq.int(2L, n_pages)) {
      batches[[page]] <- page_items(fetch_page(page, (page - 1) * page_size), page)
    }
  }
  records <- do.call(c, unname(batches))

  # De-duplicate by UID, keeping the first occurrence.
  uids <- vapply(records, function(r) r$uid %||% NA_character_, character(1))
  if (any(!is.na(uids))) {
    records <- records[!duplicated(uids) | is.na(uids)]
  }

  if (flatten) senaite_flatten(records) else records
}

#' Fetch one SENAITE record by UID
#'
#' @param uid A SENAITE record UID (32 hexadecimal characters).
#' @param profile Connection profile.
#' @details
#' The UID is the only identifier accepted; the record is always requested with
#' every field. Use [senaite_get()] with a query when you know a natural key
#' (a sample id, a client title) rather than a UID. A 404 or an empty collection
#' is an error, and the returned UID must match the one requested.
#'
#' @returns The record as a named list.
#' @examples
#' \dontrun{
#' rec <- senaite_get_record("0123456789abcdef0123456789abcdef", profile = "lab")
#' rec$Client        # the client record (a list, not a UID)
#' rec$getRequestID  # the sample id
#' }
#' @export
senaite_get_record <- function(uid, profile = senaite_default_profile()) {
  if (!is.character(uid) || length(uid) != 1L || is.na(uid)) {
    stop("`uid` must be one SENAITE record UID.", call. = FALSE)
  }
  uid <- tolower(trimws(uid))
  if (nchar(uid) != 32L || !grepl("^[0-9a-f]{32}$", uid)) {
    stop("`uid` must contain exactly 32 hexadecimal characters, not a URL.",
         call. = FALSE)
  }

  body <- senaite_get_json(path = uid, auth = senaite_credentials(profile),
                           query = list(complete = "yes"))

  record <- NULL
  if (is.list(body) && !is.null(body[["uid"]])) {
    record <- body
  } else if (is.list(body) && "items" %in% names(body)) {
    items <- body[["items"]]
    if (is.list(items) && length(items) == 0L) {
      stop("No record was returned for UID ", uid, ".", call. = FALSE)
    }
    if (is.list(items) && length(items) == 1L) record <- items[[1L]]
  }
  if (!is.list(record) || is.null(record[["uid"]])) {
    stop("Expected one SENAITE record with a UID. Response fields: ",
         paste(names(body), collapse = ", "), ".", call. = FALSE)
  }
  if (!identical(tolower(record[["uid"]]), uid)) {
    stop("SENAITE returned a different UID from the one requested.", call. = FALSE)
  }
  record
}

#' Get SENAITE version metadata
#'
#' @param profile Connection profile.
#' @details
#' This is the version reported by the `version` endpoint, not the version of
#' sen8r or of an add-on. Use [senaite_addons()] to see which optional add-ons
#' are installed, and [senaite_check_connection()] to test the whole profile.
#'
#' @returns The parsed version response (`url`, `date`, `version`).
#' @examples
#' \dontrun{
#' senaite_version(profile = "lab")
#' }
#' @export
senaite_version <- function(profile = senaite_default_profile()) {
  senaite_get_json(path = "version", auth = senaite_credentials(profile))
}

#' The SENAITE version this sen8r release targets
#'
#' Returns the SENAITE version this release of sen8r was built and verified
#' against, recorded in the package DESCRIPTION (`Config/sen8r/senaite-version`).
#' sen8r is developed against a specific SENAITE release; SENAITE is a work in
#' progress, so later sen8r releases will target later SENAITE versions. Compare
#' it with the instance's own [senaite_version()] to see whether they match.
#'
#' @returns A version string (e.g. `"2.6.0"`), or `NA_character_` if unset.
#' @details
#' This is a compatibility marker, not a hard gate: sen8r does not refuse to talk
#' to a different SENAITE version, but its write routes and field coverage are
#' verified against the target version. [senaite_check_connection()] reports both
#' versions and whether they match.
#' @examples
#' senaite_target_version()
#' @export
senaite_target_version <- function() {
  d <- utils::packageDescription("sen8r")
  v <- d[["Config/sen8r/senaite-version"]]
  if (is.null(v) || is.na(v) || !nzchar(v)) return(NA_character_)
  as.character(v)
}

#' List the catalogs on a SENAITE instance
#'
#' @param profile Connection profile.
#' @details
#' Catalog IDs and index names are instance-specific. [senaite_search()] uses
#' [senaite_catalog_indexes()] to reject a filter on a missing index, which
#' SENAITE would otherwise silently ignore and return every record.
#'
#' @returns A list of catalog records (each with its id and portal types).
#' @examples
#' \dontrun{
#' senaite_catalogs(profile = "lab")
#' }
#' @export
senaite_catalogs <- function(profile = senaite_default_profile()) {
  senaite_get_json(path = "catalogs", auth = senaite_credentials(profile),
                   query = list(limit = 500))$items
}

#' Get the search indexes for a SENAITE catalog
#'
#' @param catalog_id A single catalog ID, e.g. `"senaite_catalog_sample"`.
#' @param profile Connection profile.
#' @details
#' Use the result to check a planned filter before downloading, or to discover
#' which fields an instance indexes. Date-range filters use the
#' `<index>.query:record:date` syntax; [senaite_search()] checks the base index.
#'
#' @returns A character vector of index names.
#' @examples
#' \dontrun{
#' senaite_catalog_indexes("senaite_catalog_sample", profile = "lab")
#' }
#' @export
senaite_catalog_indexes <- function(catalog_id, profile = senaite_default_profile()) {
  if (!is.character(catalog_id) || length(catalog_id) != 1L || is.na(catalog_id) ||
      !grepl("^[A-Za-z0-9_~-][A-Za-z0-9._~-]*\\z", catalog_id, perl = TRUE)) {
    stop("`catalog_id` must be a single catalog ID, not a path or URL.", call. = FALSE)
  }
  metadata <- senaite_get_json(path = paste0("catalogs/", catalog_id),
                               auth = senaite_credentials(profile))
  if (!is.list(metadata) || is.null(metadata[["indexes"]])) {
    fields <- names(metadata)
    stop("No top-level `indexes` field in the response from 'catalogs/",
         catalog_id, "'. Response fields: ",
         if (length(fields)) paste(fields, collapse = ", ") else "<none>",
         ".", call. = FALSE)
  }
  indexes <- metadata[["indexes"]]
  if (is.list(indexes) && !is.null(names(indexes)) && all(nzchar(names(indexes)))) {
    return(names(indexes))
  }
  is_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  if (is.list(indexes) && is.null(names(indexes)) &&
      all(vapply(indexes, is_string, logical(1)))) {
    return(vapply(indexes, identity, character(1), USE.NAMES = FALSE))
  }
  stop("Unrecognized `indexes` format for catalog '", catalog_id, "'.", call. = FALSE)
}

#' Search a SENAITE type with catalog index checks
#'
#' Like [senaite_get()], but first verifies that every filter index exists in
#' the type's catalog. SENAITE silently ignores a filter on a missing index and
#' returns everything, so this check prevents accidental full downloads. Date
#' ranges use the `<index>.query:record:date` syntax; the base index is checked.
#'
#' @param type A SENAITE type/endpoint name.
#' @param query A named list of filters (see [senaite_get()]).
#' @param profile Connection profile.
#' @param ... Passed to [senaite_get()] (e.g. `complete`, `page_size`).
#' @returns As [senaite_get()].
#' @examples
#' \dontrun{
#' senaite_search("analysisrequest",
#'   query = list(review_state = "verified"), profile = "lab")
#' }
#' @export
senaite_search <- function(type, query = list(), profile = senaite_default_profile(), ...) {
  entry <- senaite_registry_entry(type)
  catalog <- if (!is.null(entry)) entry$catalog else NA_character_
  if (!is.na(catalog) && length(query)) {
    indexes <- senaite_catalog_indexes(catalog, profile)
    reserved <- c("complete", "children", "sort_on", "sort_order", "limit", "b_start")
    keys <- setdiff(names(query), reserved)
    base <- sub("\\..*$", "", keys)   # date-range syntax: index.query:record:date
    missing <- setdiff(base, indexes)
    if (length(missing)) {
      stop("Catalog '", catalog, "' has no index(es): ",
           paste(missing, collapse = ", "),
           ". A filter on a missing index is silently ignored by SENAITE.",
           call. = FALSE)
    }
  }
  senaite_get(type, query = query, profile = profile, ...)
}
