# Download report files using the connection profile. Credentials are only ever
# sent to URLs under the profile's base URL, redirects are refused, and existing
# files are not overwritten unless asked.

#' Download SENAITE report files
#'
#' Downloads one or more report files (for example PDFs) using the connection
#' profile. Only URLs under the profile's base URL are accepted, so credentials
#' are never sent to an unrelated host. Redirects are refused.
#'
#' Existing files are skipped unless `overwrite = TRUE`, so re-running is safe
#' and only downloads what is missing.
#'
#' @param records_or_urls A character vector of report download URLs, or a list
#'   of report records each holding a download URL in `url`.
#' @param dir Directory to save the files into. Created if missing.
#' @param overwrite If `FALSE` (default), skip a file that already exists.
#' @param profile Connection profile.
#'
#' @returns Invisibly, a character vector of the files written.
#' @examples
#' \dontrun{
#' senaite_download_reports(report_urls, dir = "reports")
#' }
#' @export
senaite_download_reports <- function(records_or_urls, dir, overwrite = FALSE,
                                     profile = senaite_default_profile()) {
  auth <- senaite_credentials(profile)
  urls <- report_urls(records_or_urls)
  if (!length(urls)) return(invisible(character()))

  base <- sub("/+$", "", auth$base_url)
  for (u in urls) {
    if (!startsWith(u, paste0(base, "/"))) {
      stop("Report URL is not under the profile's base URL (", base, "): ", u,
           call. = FALSE)
    }
  }

  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  written <- character()
  for (u in urls) {
    path <- file.path(dir, report_filename(u))
    if (file.exists(path) && !isTRUE(overwrite)) {
      cli::cli_alert_info("Skipping existing file: {path}")
      next
    }
    req <- httr2::request(u)
    req <- httr2::req_auth_basic(req, auth$username, auth$password)
    req <- httr2::req_user_agent(req, sen8r_user_agent())
    req <- httr2::req_timeout(req, getOption("sen8r.timeout", 60))
    req <- httr2::req_options(req, followlocation = FALSE)
    req <- httr2::req_error(req, is_error = function(resp) FALSE)
    resp <- httr2::req_perform(req)
    status <- httr2::resp_status(resp)
    if (status >= 300L && status < 400L) {
      stop("SENAITE returned a redirect (HTTP ", status, ") for ", u,
           ". Check the profile's base URL.", call. = FALSE)
    }
    if (status != 200L) {
      cli::cli_alert_warning("Failed to download {u} (HTTP {status}).")
      next
    }
    writeBin(httr2::resp_body_raw(resp), path)
    cli::cli_alert_info("Downloaded {path}")
    written <- c(written, path)
  }
  invisible(written)
}

# Normalise the input to a character vector of URLs.
report_urls <- function(records_or_urls) {
  if (is.character(records_or_urls)) {
    return(records_or_urls)
  }
  if (is.list(records_or_urls)) {
    urls <- vapply(records_or_urls, function(r) {
      if (is.character(r)) return(r)
      if (is.list(r) && is.character(r$url)) return(r$url)
      stop("Each record needs a character `url`.", call. = FALSE)
    }, character(1))
    return(urls)
  }
  stop("`records_or_urls` must be a character vector of URLs or a list of records.",
       call. = FALSE)
}

# Derive a file name from a report URL. For an AR report the sample ID (the path
# component before arreport-N) is used; otherwise the last path component.
report_filename <- function(url) {
  parts <- strsplit(sub("\\?.*$", "", url), "/", fixed = TRUE)[[1L]]
  parts <- parts[nzchar(parts)]
  idx <- which(grepl("^arreport-", parts))
  if (length(idx) && idx[1L] > 1L) {
    return(paste0(parts[idx[1L] - 1L], ".pdf"))
  }
  paste0(parts[length(parts)], ".pdf")
}