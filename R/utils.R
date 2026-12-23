# Small helpers shared across the package.

`%||%` <- function(a, b) if (is.null(a)) b else a

# A cell or argument with no value: NULL, empty, NA or only whitespace.
is_blank_value <- function(x) {
  is.null(x) || !length(x) ||
    (length(x) == 1L && (is.na(x) || !nzchar(trimws(as.character(x)))))
}

# Steps SENAITE's API cannot do for a type, so a successful write can still
# leave manual work. Kept in one place so the messages and the guides agree.
manual_step_notes <- function(type) {
  switch(as.character(type),
    laboratory = c(
      "The Laboratory Supervisor cannot be set through the API; set it in the SENAITE web UI."),
    samplepoint = c(
      "Sample-point sample types are not saved by the API; set them in the SENAITE web UI."),
    astpanel = c(
      "Applying an AST panel to a sample is a browser step in SENAITE."),
    character())
}

# Inform the user about manual steps left after a successful live write.
notify_manual_steps <- function(type) {
  notes <- manual_step_notes(type)
  for (note in notes) cli::cli_alert_info(note)
  invisible(notes)
}

# Every name `values` may legitimately use for an entity: field columns plus
# the expanded workbook columns of address and duration fields.
known_value_names <- function(entity) {
  cols <- character()
  for (f in entity$fields) {
    cols <- c(cols, f$column)
    if (identical(f$kind, "address")) cols <- c(cols, address_part_names(f$column))
    if (identical(f$kind, "duration")) cols <- c(cols, duration_part_names(f))
  }
  cols
}

# Values that no field will read are silently ignored by the engine; say so,
# because they usually mean a typo or a field that only the web UI can set.
warn_unknown_values <- function(entity, values, type = entity$type) {
  nms <- names(values)
  if (is.null(nms)) return(invisible(NULL))
  unknown <- setdiff(nms[nzchar(nms)], known_value_names(entity))
  if (length(unknown)) {
    cli::cli_alert_warning(
      "Ignoring {.val {unknown}}: not a field of {.val {type}}. See {.fun senaite_fields}; some fields can only be set in the SENAITE web UI.")
  }
  invisible(unknown)
}
