# Compare an import workbook with an export of the same instance. This is the
# verification step after a live import: every non-blank input cell must appear
# in the exported row with the same value (case-insensitive; numbers compared
# numerically; ';' lists compared as sets). Blank input cells are not compared,
# because a blank cell leaves the existing value unchanged.

# Normalise a workbook value for comparison.
compare_norm_value <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  x
}

# Are two workbook values equivalent? A blank input value matches anything.
compare_same_value <- function(a, b) {
  a <- compare_norm_value(a)
  b <- compare_norm_value(b)
  if (!nzchar(a)) return(TRUE)
  if (!nzchar(b)) return(FALSE)
  an <- suppressWarnings(as.numeric(a))
  bn <- suppressWarnings(as.numeric(b))
  if (!is.na(an) && !is.na(bn)) return(isTRUE(all.equal(an, bn)))
  al <- trimws(strsplit(tolower(a), ";", fixed = TRUE)[[1L]])
  bl <- trimws(strsplit(tolower(b), ";", fixed = TRUE)[[1L]])
  if (length(al) > 1L || length(bl) > 1L) return(setequal(al, bl))
  tolower(a) == tolower(b)
}

# Compare one input row with one exported row over `columns`. Returns a
# character vector of problems (empty when the row matches).
compare_row <- function(input_row, exported_row, columns) {
  for (col in columns) {
    if (!(col %in% names(exported_row))) {
      return(paste0(col, ": column missing from export"))
    }
    if (!compare_same_value(input_row[[col]], exported_row[[col]])) {
      return(paste0(col, ": workbook '", compare_norm_value(input_row[[col]]),
                    "' vs export '", compare_norm_value(exported_row[[col]]), "'"))
    }
  }
  character()
}

#' Compare an import workbook with an export
#'
#' Checks that the values in an import workbook reached SENAITE: every non-blank
#' input cell must appear in the exported row with the same value. Values are
#' compared case-insensitively, numbers numerically, and `;`-separated lists as
#' sets. Blank input cells are not compared, because a blank cell leaves the
#' existing value unchanged. Child-table sheets are checked row by row under
#' their parent key.
#'
#' This is the verification step after [senaite_import_workbook()]: import,
#' export with [senaite_export_setup()], then compare.
#'
#' @param input The import workbook: a path or a workbook list as returned by
#'   [senaite_read_workbook()].
#' @param exported The export workbook: a path or a workbook list as returned
#'   by [senaite_export_setup()] or [senaite_read_workbook()].
#' @param sheets Optional character vector of sheet names to compare. The
#'   default compares every sheet present in the input (except LabUsers and
#'   Settings, which are never exported by default).
#' @returns A data frame with one row per problem (`sheet`, `row`, `issue`).
#'   Zero rows means the export matches the workbook.
#' @seealso [senaite_import_workbook()], [senaite_export_setup()]
#' @export
#' @examples
#' \dontrun{
#' exported <- senaite_export_setup(tempfile(fileext = ".xlsx"))
#' problems <- senaite_compare_workbooks("setup.xlsx", exported)
#' problems
#' }
senaite_compare_workbooks <- function(input, exported, sheets = NULL) {
  if (is.character(input)) input <- senaite_read_workbook(input)
  if (is.character(exported)) exported <- senaite_read_workbook(exported)
  if (!is.list(input) || !is.list(exported)) {
    stop("`input` and `exported` must be workbook paths or workbook lists.",
         call. = FALSE)
  }
  if (!is.null(sheets)) {
    sheets <- as.character(sheets)
    input <- input[names(input) %in% sheets]
  }
  issues <- list()
  add <- function(sheet, row, issue) {
    issues[[length(issues) + 1L]] <<- data.frame(
      sheet = sheet, row = as.integer(row), issue = issue,
      stringsAsFactors = FALSE)
  }
  match_rows <- function(edf, key_col, value) {
    if (is.na(key_col)) return(1L)
    which(tolower(compare_norm_value(edf[[key_col]])) ==
            tolower(compare_norm_value(value)))
  }
  for (spec in workbook_sheets()) {
    sn <- spec$sheet
    if (spec$mode %in% c("user", "settings")) next
    idf <- input[[sn]]
    if (is.null(idf) || !nrow(idf)) next
    edf <- exported[[sn]]
    if (is.null(edf) || !nrow(edf)) {
      add(sn, NA, "Sheet missing from export")
      next
    }
    key_col <- if (identical(sn, "Laboratory")) names(idf)[1L] else {
      entity <- senaite_entity(spec$entity)
      if (!is.na(entity$key) && entity$key %in% names(idf)) entity$key else names(idf)[1L]
    }
    cols <- setdiff(names(idf), ".row")
    for (i in seq_len(nrow(idf))) {
      row <- idf[i, , drop = FALSE]
      cand <- match_rows(edf, key_col, row[[key_col]])
      if (!length(cand)) {
        add(sn, row$.row, paste0("row not found in export (", key_col, " = '",
                                 compare_norm_value(row[[key_col]]), "')"))
        next
      }
      problems <- lapply(cand, function(j) compare_row(row, edf[j, , drop = FALSE], cols))
      if (!length(problems) || !any(lengths(problems) == 0L)) {
        add(sn, row$.row, problems[[1L]])
      }
    }
  }
  # Child-table sheets: every input row must be one of the parent's exported rows.
  for (cs in child_sheet_specs()) {
    idf <- input[[cs$sheet]]
    if (is.null(idf) || !nrow(idf)) next
    edf <- exported[[cs$sheet]]
    if (is.null(edf) || !nrow(edf)) {
      add(cs$sheet, NA, "Sheet missing from export")
      next
    }
    if (!cs$key %in% names(idf)) {
      add(cs$sheet, NA, paste0("Key column '", cs$key, "' missing from workbook"))
      next
    }
    cols <- setdiff(names(idf), ".row")
    for (i in seq_len(nrow(idf))) {
      row <- idf[i, , drop = FALSE]
      cand <- which(tolower(compare_norm_value(edf[[cs$key]])) ==
                      tolower(compare_norm_value(row[[cs$key]])))
      ok <- length(cand) && any(vapply(cand, function(j)
        length(compare_row(row, edf[j, , drop = FALSE], cols)) == 0L, logical(1)))
      if (!ok) {
        add(cs$sheet, row$.row, paste0("row not found under '",
                                       compare_norm_value(row[[cs$key]]), "' in export"))
      }
    }
  }
  if (!length(issues)) {
    return(data.frame(sheet = character(), row = integer(), issue = character(),
                      stringsAsFactors = FALSE))
  }
  do.call(rbind, issues)
}
