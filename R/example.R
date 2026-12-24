# The example laboratory: a full teaching-hospital metadata set as a workbook.
# This is package content (not dev-only) so users can generate a realistic
# starting workbook. The data ships as one CSV per sheet under
# inst/extdata/example-lab/, in the readable workbook format (references as
# titles/keywords/e-mail addresses). data-raw/build-example-lab.R regenerates
# the CSVs from a legacy SENAITE export plus curated GLASS/CLSI/LOINC content;
# dev/regenerate-example-workbook.R writes the shipped .xlsx from them.

# Read one example sheet CSV and expand it to the sheet's full column set
# (empty cells are blank), so the result is a drop-in for
# senaite_read_workbook() output.
example_read_sheet <- function(sheet, columns) {
  path <- system.file("extdata", "example-lab", paste0(sheet, ".csv"),
                      package = "sen8r")
  if (nzchar(path)) {
    df <- utils::read.csv(path, colClasses = "character", check.names = FALSE,
                          na.strings = "", strip.white = TRUE)
  } else {
    df <- as.data.frame(stats::setNames(rep(list(character()), length(columns)),
                                        columns), stringsAsFactors = FALSE)
  }
  unknown <- setdiff(names(df), columns)
  if (length(unknown)) {
    stop("Example sheet '", sheet, "' has unknown columns: ",
         paste(unknown, collapse = ", "), call. = FALSE)
  }
  df[] <- lapply(df, function(x) { x[is.na(x)] <- ""; x })
  for (cc in setdiff(columns, names(df))) df[[cc]] <- ""
  df <- df[, columns, drop = FALSE]
  df$.row <- seq_len(nrow(df)) + 1L
  df
}

#' An example laboratory workbook
#'
#' A full teaching-hospital metadata set as a workbook: a named list of data
#' frames, one per sheet, with realistic values. It exercises the registry and
#' the workbook engine and is the basis of the shipped example file. Use
#' [senaite_write_example_workbook()] to save it, then edit the copy.
#'
#' @details
#' The example is a coherent clinical laboratory distilled from a real
#' SENAITE export: 7 departments, 16 sample types, 30 methods, 180 analysis
#' services across 86 categories, analysis specs, profiles and sample
#' templates, WHONET-coded antibiotics, all eight WHO GLASS surveillance
#' pathogens with CLSI M100 training-subset breakpoints and matching AST
#' panels, plus the supporting setup types and the settings an import needs.
#' People and the institution are pseudonymised; roles and the laboratory
#' structure are kept.
#'
#' Services whose tests map to LOINC carry the code at the end of their
#' description (`... | LOINC: 2345-7`): a documented convention, not a SENAITE
#' field. The keyword-to-code table ships as
#' `system.file("extdata", "loinc-mapping.csv", package = "sen8r")` (LOINC
#' code, long common name and canonical UCUM unit). The mapping is a partial
#' training subset — verify codes against the current LOINC release before
#' clinical use.
#'
#' The data ships as one CSV per sheet under `inst/extdata/example-lab/`;
#' `data-raw/build-example-lab.R` regenerates them from a legacy export.
#'
#' @returns A named list of data frames (the workbook).
#' @seealso [senaite_write_example_workbook()], [senaite_check_workbook()]
#' @export
#' @examples
#' wb <- senaite_example_workbook()
#' names(wb)
#' nrow(wb$AnalysisServices)
senaite_example_workbook <- function() {
  sheets <- lapply(workbook_sheets(), function(s) {
    example_read_sheet(s$sheet, sheet_columns(s))
  })
  names(sheets) <- vapply(workbook_sheets(), function(s) s$sheet, character(1))
  children <- lapply(child_sheet_specs(), function(cs) {
    example_read_sheet(cs$sheet, cs$columns)
  })
  names(children) <- vapply(child_sheet_specs(), function(cs) cs$sheet, character(1))
  c(sheets, children)
}


#' Write the example workbook to a file
#'
#' Writes [senaite_example_workbook()] to an .xlsx file. The result passes
#' [senaite_check_workbook()] offline; edit a copy for a real laboratory.
#'
#' @details
#' The result passes [senaite_check_workbook()] offline. Edit a copy for a real
#' laboratory rather than the shipped file, and re-run
#' `senaite_write_example_workbook()` only when the generator changes.
#'
#' @param path File path to write.
#' @returns Invisibly, the path.
#' @seealso [senaite_example_workbook()]
#' @export
#' @examples
#' path <- tempfile(fileext = ".xlsx")
#' senaite_write_example_workbook(path)
senaite_write_example_workbook <- function(path = "example-setup.xlsx") {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`path` must be a non-empty file path.", call. = FALSE)
  }
  senaite_write_workbook(senaite_example_workbook(), path)
}
