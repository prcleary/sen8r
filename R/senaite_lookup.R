#' Create a cached lookup for a SENAITE endpoint
#'
#' Download and flatten an endpoint's records once, then return a function
#' that translates values between fields without making further API requests.
#'
#' @param endpoint A SENAITE collection endpoint, such as `"analysisservice"`,
#'   `"client"`, or `"samplepoint"`.
#' @param profile Connection profile passed to [senaite_get()].
#' @param verbose If `TRUE`, report download progress and the available
#'   lookup fields.
#'
#' @returns A function with signature `function(values, from, to)`.
#'   `values` is a vector of lookup values; `from` and `to` are exact,
#'   case-sensitive field names in the flattened table. The result is the
#'   `to` column indexed in the same order as `values`. For an atomic
#'   `to` column, an unmatched value returns a typed `NA`.
#'
#' @details
#' Use a unique field such as `"uid"` for `from` when possible. If several
#' records have the same `from` value, the first matching record is used.
#' Missing input values are treated as unmatched.
#'
#' The lookup is a snapshot of one endpoint on one profile. Create it again
#' to pick up changes on the server. An empty collection raises an error
#' because there are no records from which to discover the lookup fields.
#'
#' @examples
#' \dontrun{
#' services <- senaite_lookup("analysisservice", profile = "lab")
#' services(c("serum_creatinine", "haemoglobin"), from = "keyword", to = "title")
#' services("Serum Creatinine", from = "title", to = "uid")
#' }
#'
#' @seealso [senaite_get()], [senaite_flatten()]
#' @export
senaite_lookup <- function(endpoint, profile = senaite_default_profile(), verbose = getOption("sen8r.verbose", interactive())) {
  records <- senaite_get(
    type = endpoint,
    complete = TRUE,
    children = TRUE,
    profile = profile,
    verbose = verbose
  )

  if (is.null(records)) {
    stop(
      "Endpoint '", endpoint, "' did not return a collection.",
      call. = FALSE
    )
  }
  if (!length(records)) {
    stop(
      "No records available for lookup in endpoint '", endpoint, "'.",
      call. = FALSE
    )
  }

  lookup_table <- senaite_flatten(records)
  rm(records)  # Don't retain both raw and flattened records in the closure.
  fields <- names(lookup_table)

  if (!length(fields)) {
    stop("No lookup fields found in endpoint '", endpoint, "'.",
         call. = FALSE)
  }

  if (verbose) {
    cli::cli_alert_info("Lookup fields: {paste(fields, collapse = ', ')}")
  }

  check_field <- function(field, arg) {
    if (!is.character(field) || length(field) != 1L || is.na(field) ||
        !field %in% fields) {
      stop(
        "`", arg, "` must be one of: ", paste(fields, collapse = ", "), ".",
        call. = FALSE
      )
    }
  }

  function(values, from, to) {
    check_field(from, "from")
    check_field(to, "to")

    positions <- match(values, lookup_table[[from]], incomparables = NA)
    lookup_table[[to]][positions]
  }
}
