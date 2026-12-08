# Transform: flatten records to a data.table, decode coded results, and the
# cached lookup. These are agnostic to the metadata being read.

#' Flatten SENAITE records into a data.table
#'
#' Convert a collection of parsed SENAITE records to one row per record.
#' Named nested objects become dotted columns. Arrays never create extra rows.
#' ISO 8601 date columns are converted to POSIXct in UTC.
#'
#' @param x A list of records, as returned by [senaite_get()]. Each record must
#'   be a named list. Supply a collection, not a single record.
#' @param collapse A single string used to join arrays of simple values.
#'   Defaults to `NULL` to keep arrays as list-columns.
#' @param parse_dates If `TRUE`, convert columns whose values are all ISO 8601
#'   timestamps to POSIXct in UTC.
#'
#' @returns A `data.table` in input row order. Columns are ordered by first
#'   appearance. Missing scalar values are `NA`; missing list-column values are
#'   `NULL`. An empty collection returns a zero-row, zero-column `data.table`.
#'
#' @details
#' Intended for JSON parsed with `simplifyVector = FALSE`. Unnamed lists
#' represent arrays; non-empty named lists represent objects. Arrays containing
#' objects, nested arrays, or nulls are kept intact rather than converted to
#' text. Literal dots in object field names are rejected to prevent collisions
#' with generated paths such as `location.latitude`.
#'
#' @examples
#' records <- list(
#'   list(uid = "a", title = "North", count = 2L,
#'        location = list(latitude = 51.5), tags = list("urgent", "repeat")),
#'   list(uid = "b", title = "South", count = NULL, tags = list())
#' )
#' senaite_flatten(records)
#' @export
senaite_flatten <- function(x, collapse = NULL, parse_dates = TRUE) {
  if (is.null(x) || !is.list(x) || is.data.frame(x)) {
    stop("`x` must be a list of SENAITE records.", call. = FALSE)
  }
  if (!is.null(collapse) &&
      (!is.character(collapse) || length(collapse) != 1L || is.na(collapse))) {
    stop("`collapse` must be a single string or NULL.", call. = FALSE)
  }
  if (!is.logical(parse_dates) || length(parse_dates) != 1L || is.na(parse_dates)) {
    stop("`parse_dates` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!length(x)) {
    return(data.table::data.table())
  }

  is_scalar <- function(v) {
    !is.object(v) && is.null(dim(v)) && length(v) == 1L &&
      typeof(v) %in% c("logical", "integer", "double", "character")
  }

  flatten_record <- function(record, i) {
    if (!is.list(record) || is.data.frame(record) ||
        (length(record) && is.null(names(record)))) {
      stop("Record ", i, " must be a named list.", call. = FALSE)
    }
    row <- list()
    walk <- function(obj, prefix = "") {
      keys <- names(obj)
      if (anyNA(keys) || any(!nzchar(keys)) || anyDuplicated(keys) ||
          any(grepl(".", keys, fixed = TRUE))) {
        stop("Record ", i, ": field names must be unique within each object, ",
             "non-empty, and free of literal dots.", call. = FALSE)
      }
      for (j in seq_along(obj)) {
        key <- if (nzchar(prefix)) paste(prefix, keys[j], sep = ".") else keys[j]
        value <- obj[[j]]
        if (is.list(value) && !is.null(names(value)) && length(value)) {
          walk(value, key)
          next
        }
        if (!is.null(value) && !is_scalar(value) && !is.null(collapse)) {
          parts <- if (is.atomic(value)) as.list(value) else value
          if (all(vapply(parts, is_scalar, logical(1))) &&
              !any(vapply(parts, anyNA, logical(1)))) {
            value <- paste(vapply(parts, as.character, character(1)),
                           collapse = collapse)
          }
        }
        row[key] <<- list(value)
      }
    }
    walk(record)
    row
  }

  rows <- lapply(seq_along(x), function(i) flatten_record(x[[i]], i))
  fields <- unique(unlist(lapply(rows, names), use.names = FALSE))
  if (!length(fields)) {
    stop("The collection contains records but no named fields.", call. = FALSE)
  }

  make_column <- function(key) {
    values <- lapply(rows, `[[`, key)
    present <- !vapply(values, is.null, logical(1))
    if (!any(present)) return(rep(NA, length(rows)))
    observed <- values[present]
    if (!all(vapply(observed, is_scalar, logical(1)))) return(values)
    types <- unique(vapply(observed, typeof, character(1)))
    if (length(types) > 1L && !all(types %in% c("integer", "double"))) return(values)
    combined <- unlist(observed, use.names = FALSE)
    column <- combined[rep(NA_integer_, length(rows))]
    column[present] <- combined
    column
  }

  columns <- lapply(fields, make_column)
  names(columns) <- fields
  dt <- data.table::as.data.table(columns)

  if (parse_dates) {
    for (key in names(dt)) {
      col <- dt[[key]]
      if (is.character(col) && all(is.na(col) | grepl(.senaite_iso_re, col))) {
        if (any(!is.na(col))) {
          data.table::set(dt, j = key, value = .senaite_parse_iso(col))
        }
      }
    }
  }
  dt
}

# ISO 8601 timestamps as SENAITE returns them, e.g. 2026-12-05T13:49:26+00:00.
.senaite_iso_re <- "^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}([.,]\\d+)?(Z|[+-]\\d{2}:?\\d{2})?$"

.senaite_parse_iso <- function(x) {
  y <- sub("([+-]\\d{2}):(\\d{2})$", "\\1\\2", x)   # +00:00 -> +0000 for %z
  y <- sub("Z$", "+0000", y)
  out <- as.POSIXct(y, format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC")
  attr(out, "tzone") <- "UTC"
  out
}

#' Translate SENAITE result codes to labels (vectorised)
#'
#' @details
#' Result options come from the analysis service and are attached to each
#' analysis by the extractors. The stored result is a JSON scalar or array;
#' matching is on `ResultValue` and the label is `ResultText`. With options,
#' a missing value becomes `NA_character_`; without options the input is
#' returned unchanged, so free-text results are not lost.
#'
#' @param result A character vector. Each element encodes a JSON string, number,
#'   or array of those values (a single selection or several).
#' @param result_options A list of option records with `ResultValue` and
#'   `ResultText` fields. `NULL` or an empty list means no translation.
#'
#' @returns A character vector the same length as `result`. Labels within one
#'   result are joined with `", "`. Unknown codes are retained with a warning.
#'   With no options, `result` is returned unchanged. A missing result, JSON
#'   `null`, or an empty selection returns `NA_character_` when options exist.
#'
#' @examples
#' opts <- list(
#'   list(ResultValue = "P", ResultText = "Positive"),
#'   list(ResultValue = "N", ResultText = "Negative")
#' )
#' senaite_decode_results(c('["N","P"]', '"P"'), opts)
#' senaite_decode_results("Not detected", list())
#' @export
senaite_decode_results <- function(result, result_options) {
  if (!is.character(result)) {
    stop("`result` must be a character vector.", call. = FALSE)
  }
  if (!length(result_options)) {
    return(result)
  }
  vapply(result, decode_one_result, character(1),
         result_options = result_options, USE.NAMES = FALSE)
}

decode_one_result <- function(result, result_options) {
  if (is.na(result)) return(result)
  selected <- jsonlite::fromJSON(result, simplifyVector = FALSE)
  if (is.null(selected) || identical(selected, list())) return(NA_character_)

  is_code <- function(x) {
    (is.character(x) || is.numeric(x)) && length(x) == 1L && !is.na(x)
  }
  if (!is.list(selected)) selected <- list(selected)
  if (!is.null(names(selected)) || !all(vapply(selected, is_code, logical(1)))) {
    stop("Expected a JSON code or an array of codes.", call. = FALSE)
  }
  codes <- vapply(selected, as.character, character(1))

  keys <- vapply(result_options, function(option) {
    key <- option[["ResultValue"]]
    if (!is_code(key)) stop("Each option needs a single `ResultValue`.", call. = FALSE)
    as.character(key)
  }, character(1))
  labels <- vapply(result_options, function(option) {
    label <- option[["ResultText"]]
    if (!is.character(label) || length(label) != 1L || is.na(label)) {
      stop("Each option needs a single `ResultText` label.", call. = FALSE)
    }
    label
  }, character(1))
  if (anyDuplicated(keys)) {
    stop("`ResultValue` must be unique within an option set.", call. = FALSE)
  }

  index <- match(codes, keys)
  unknown <- is.na(index)
  if (any(unknown)) {
    warning("Unknown result code(s): ",
            paste(unique(codes[unknown]), collapse = ", "), call. = FALSE)
  }
  output <- codes
  output[!unknown] <- labels[index[!unknown]]
  paste(output, collapse = ", ")
}