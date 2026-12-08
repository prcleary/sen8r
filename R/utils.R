# Small helpers shared across the package.

`%||%` <- function(a, b) if (is.null(a)) b else a

# A cell or argument with no value: NULL, empty, NA or only whitespace.
is_blank_value <- function(x) {
  is.null(x) || !length(x) ||
    (length(x) == 1L && (is.na(x) || !nzchar(trimws(as.character(x)))))
}
