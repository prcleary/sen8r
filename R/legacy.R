# Convert a legacy setup export (one sheet or CSV per object type, Bika/
# SENAITE field names) into a sen8r workbook. The mapping is registry-driven:
# sheet names are matched to workbook sheets, entity types or portal types, and
# columns to a field's workbook column, write key or read key, ignoring case
# and punctuation. The result is checked offline before import.

# Normalise a legacy sheet or column name for matching.
legacy_norm <- function(x) gsub("[^a-z0-9]", "", tolower(as.character(x)))

# Every sheet/type alias that maps to a workbook sheet or child sheet.
legacy_targets <- function() {
  targets <- list()
  add_target <- function(key, target) {
    if (!nzchar(key)) return(invisible(NULL))
    if (is.null(targets[[key]])) targets[[key]] <<- target
    singular <- sub("s$", "", key)
    if (nzchar(singular) && is.null(targets[[singular]])) {
      targets[[singular]] <<- target
    }
    invisible(NULL)
  }
  for (spec in workbook_sheets()) {
    target <- list(spec = spec, kind = "sheet")
    add_target(legacy_norm(spec$sheet), target)
    if (!is.na(spec$entity)) {
      entity <- senaite_entity(spec$entity)
      if (!is.null(entity)) {
        for (alias in c(entity$type, entity$portal_type, entity$plural)) {
          add_target(legacy_norm(alias), target)
        }
      }
    }
  }
  for (cs in child_sheet_specs()) {
    add_target(legacy_norm(cs$sheet), list(spec = cs, kind = "child"))
  }
  targets
}

# Map normalised legacy column names to workbook columns for one sheet.
legacy_column_map <- function(target) {
  spec <- target$spec
  if (identical(target$kind, "child")) {
    cols <- spec$columns
    fields <- spec$field$child_fields
  } else if (identical(spec$mode, "settings")) {
    return(c(setting = "setting", name = "setting", key = "setting",
             value = "value"))
  } else if (identical(spec$mode, "user")) {
    cols <- sheet_columns(spec)
    fields <- list()
  } else {
    cols <- sheet_columns(spec)
    entity <- senaite_entity(spec$entity)
    fields <- entity$fields
  }
  map <- stats::setNames(cols, legacy_norm(cols))
  for (f in fields) {
    if (!(f$column %in% cols)) next
    for (alias in c(f$column, f$write, f$read)) {
      key <- legacy_norm(alias)
      if (!nzchar(key) || key %in% names(map)) next
      map[[key]] <- f$column
    }
  }
  map
}

# Read a legacy export: a directory of CSV files, or an .xlsx workbook.
legacy_read_input <- function(path) {
  if (dir.exists(path)) {
    files <- list.files(path, pattern = "\\.csv$", full.names = TRUE,
                        ignore.case = TRUE)
    if (!length(files)) {
      stop("No .csv files found in '", path, "'.", call. = FALSE)
    }
    out <- lapply(files, function(f) {
      utils::read.csv(f, colClasses = "character", check.names = FALSE,
                      na.strings = "", strip.white = TRUE)
    })
    names(out) <- sub("\\.csv$", "", basename(files), ignore.case = TRUE)
    return(out)
  }
  if (!file.exists(path)) {
    stop("'", path, "' does not exist.", call. = FALSE)
  }
  wb <- openxlsx2::wb_load(path)
  out <- list()
  for (sn in wb$sheet_names) {
    if (sn %in% c("README", "_meta")) next
    out[[sn]] <- openxlsx2::read_xlsx(path, sheet = sn, detect_dates = FALSE)
  }
  out
}

# All values as trimmed text, blank cells as "".
legacy_clean <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  df[] <- lapply(df, function(x) {
    x <- trimws(as.character(x))
    x[is.na(x)] <- ""
    x
  })
  df
}

# Convert one input sheet. Returns the workbook-shaped data frame and the
# legacy columns that could not be mapped.
legacy_convert_sheet <- function(df, target) {
  df <- legacy_clean(df)
  spec <- target$spec
  cols <- if (identical(target$kind, "child")) spec$columns else sheet_columns(spec)
  map <- legacy_column_map(target)
  out <- stats::setNames(rep("", length(cols)), cols)
  unmapped <- character()
  for (j in names(df)) {
    key <- legacy_norm(j)
    if (!nzchar(key)) next
    if (!(key %in% names(map))) {
      unmapped <- c(unmapped, j)
    } else {
      out[[map[[key]]]] <- df[[j]]
    }
  }
  out <- as.data.frame(as.list(out), stringsAsFactors = FALSE,
                       check.names = FALSE)
  out$.row <- seq_len(nrow(df)) + 1L
  list(df = out, unmapped = unmapped)
}

#' Convert a legacy setup export to a sen8r workbook
#'
#' Converts a setup export from an older Bika/SENAITE instance into the workbook
#' format used by [senaite_check_workbook()] and [senaite_import_workbook()].
#' The input is either a directory of `.csv` files (one per object type) or an
#' `.xlsx` workbook with one sheet per type. Sheet names are matched to workbook
#' sheets, entity types (`analysisservice`) or portal types (`AnalysisService`);
#' columns are matched to each field's workbook column, write key or read key,
#' ignoring case and punctuation. Every target column is present in the result,
#' so it can be checked and edited before import.
#'
#' References must be readable values (titles, keywords, email addresses), not
#' UIDs: the converter has no connection to the source instance. Unmapped
#' columns are reported in a warning and dropped; use `strict = TRUE` to make
#' them an error. Always run [senaite_check_workbook()] on the result and review
#' the report before importing.
#'
#' @param path A directory of `.csv` files, or an `.xlsx` workbook.
#' @param out Optional path to write the converted workbook to. When `NULL`,
#'   the workbook list is returned.
#' @param sheets Optional character vector of target sheet names to keep.
#' @param strict If `TRUE`, an unknown sheet or column is an error instead of a
#'   warning.
#' @returns A workbook list (invisibly when `out` is supplied).
#' @seealso [senaite_check_workbook()], [senaite_import_workbook()],
#'   [senaite_export_setup()]
#' @export
#' @examples
#' \dontrun{
#' wb <- senaite_convert_legacy_export("legacy-export/")
#' problems <- senaite_check_workbook(wb)
#' senaite_write_workbook(wb, "converted.xlsx")
#' }
senaite_convert_legacy_export <- function(path, out = NULL, sheets = NULL,
                                          strict = FALSE) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`path` must be a directory or an .xlsx file.", call. = FALSE)
  }
  input <- legacy_read_input(path)
  targets <- legacy_targets()
  result <- list()
  for (sn in names(input)) {
    target <- targets[[legacy_norm(sn)]]
    if (is.null(target)) {
      msg <- paste0("Skipped '", sn, "': no matching workbook sheet.")
      if (isTRUE(strict)) stop(msg, call. = FALSE)
      warning(msg, call. = FALSE)
      next
    }
    converted <- legacy_convert_sheet(input[[sn]], target)
    if (length(converted$unmapped)) {
      msg <- paste0("Unmapped columns in '", sn, "': ",
                    paste(converted$unmapped, collapse = ", "), ".")
      if (isTRUE(strict)) stop(msg, call. = FALSE)
      warning(msg, call. = FALSE)
    }
    result[[target$spec$sheet]] <- converted$df
  }
  if (!length(result)) {
    stop("No input sheet matched a workbook sheet.", call. = FALSE)
  }
  if (!is.null(sheets)) {
    result <- result[names(result) %in% as.character(sheets)]
  }
  if (!is.null(out)) {
    senaite_write_workbook(result, out)
    return(invisible(out))
  }
  result
}
