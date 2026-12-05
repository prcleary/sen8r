# Capture the JSON fixtures used by the unit tests.
#
# The fixtures are real responses from a SENAITE 2.6 test instance, so the
# unit tests check sen8r against the shapes the API actually returns.
# Refresh them when the supported SENAITE version changes.
#
# Use a profile for a TEST instance holding only dummy data. The script only
# reads; it never writes to SENAITE. From the package root:
#
#   pkgload::load_all()
#   Sys.setenv(SEN8R_FIXTURE_PROFILE = "lab-lan")
#   source("dev/capture-test-fixtures.R")
#
# The instance address is replaced with https://lims.example.org. Review the
# files before committing them: they must not contain real personal data.

if (!"sen8r" %in% loadedNamespaces()) pkgload::load_all(quiet = TRUE)

local({
  profile <- Sys.getenv("SEN8R_FIXTURE_PROFILE", "default")
  auth <- sen8r:::senaite_credentials(profile)
  origin <- sub("^(https?://[^/]+).*$", "\\1", auth$base_url)
  host <- httr::parse_url(auth$base_url)$hostname
  out_dir <- file.path("tests", "testthat", "fixtures")
  dir.create(out_dir, showWarnings = FALSE)

  fetch <- function(path, query = list()) {
    response <- httr::GET(
      sen8r:::construct_senaite_url(path, query, auth$base_url),
      httr::authenticate(auth$username, auth$password, type = "basic"),
      httr::accept_json(),
      httr::config(followlocation = 0L)
    )
    httr::stop_for_status(response, task = paste("read", path))
    httr::content(response, as = "text", encoding = "UTF-8")
  }

  # Keep the response text as sent, apart from layout and the address.
  save_fixture <- function(name, text) {
    text <- as.character(jsonlite::prettify(text, indent = 2))
    text <- gsub(origin, "https://lims.example.org", text, fixed = TRUE)
    text <- gsub(host, "lims.example.org", text, fixed = TRUE)
    writeLines(enc2utf8(text), file.path(out_dir, name), useBytes = TRUE)
    message("Saved ", name)
  }

  save_fixture("version.json", fetch("version"))

  # The first page that get_senaite_data("department", list(complete = "yes"))
  # requests.
  save_fixture(
    "department-collection.json",
    fetch("department", list(complete = "yes", limit = 100))
  )

  # One complete lab contact record, fetched by UID. Prefer a contact with a
  # physical address, so the fixture shows how addresses are returned.
  contacts <- jsonlite::fromJSON(
    fetch("labcontact", list(complete = "yes", limit = 100)),
    simplifyVector = FALSE
  )$items
  if (!length(contacts)) stop("The instance has no lab contacts.", call. = FALSE)
  has_address <- vapply(contacts, function(x) {
    values <- unlist(x$PhysicalAddress)
    is.character(values) && any(nzchar(values))
  }, logical(1))
  contact <- contacts[[if (any(has_address)) which(has_address)[1] else 1L]]
  save_fixture(
    "labcontact-record.json",
    fetch(contact$uid, list(complete = "yes"))
  )

  save_fixture("catalog-sample.json", fetch("catalogs/senaite_catalog_sample"))
})
