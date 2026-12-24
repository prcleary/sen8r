# Small helpers shared across the package.

`%||%` <- function(a, b) if (is.null(a)) b else a

# A cell or argument with no value: NULL, empty, NA or only whitespace.
is_blank_value <- function(x) {
  is.null(x) || !length(x) ||
    (length(x) == 1L && (is.na(x) || !nzchar(trimws(as.character(x)))))
}

# Steps SENAITE's API cannot do for a type, so a successful write can still
# leave manual work. Kept in one place so the messages and the guides agree
# (the cross-cutting rule in PLAN.md): every manual step is messaged to the R
# user on the individual write, on import and on export, not just documented.
# Each note names the field(s) and where to set them. Evidence for each is in
# the registry comments and the API-notes article.
manual_step_notes <- function(type) {
  switch(as.character(type),
    laboratory = c(
      "Laboratory: the Supervisor reference is accepted but not saved - set it in the web UI.",
      "Laboratory: the address `country` part is rejected (HTTP 500) - set it in the web UI; the other address parts save.",
      "Laboratory: the accreditation logo (AccreditationBodyLogo) is an image upload - set it in the web UI."),
    samplepoint = c(
      "Sample point: sample types are not saved by the API - set them in the web UI (an optional filter).",
      "Sample point: location (GPS), elevation, sampling frequency and the attachment file are web-UI steps."),
    sampletype = c(
      "Sample type: the retention period defaults from the setup value - edit it in the web UI.",
      "Sample type: the sticker-template defaults (admitted_sticker_templates) cannot be saved by the API - set them in the web UI."),
    supplier = c(
      "Supplier: tax number, phones, e-mail, account/bank details, NIB and address do not persist through the API - set them in the web UI (website, remarks, IBAN and SWIFT code do save)."),
    method = c(
      "Method: the Instruments picklist and the MethodDocument file do not save through the API - set them in the web UI."),
    instrument = c(
      "Instrument: the Methods picklist, data interfaces, result-files grid, photo and installation certificate do not save through the API - set them in the web UI."),
    analysisservice = c(
      "Analysis service: linking a Calculation is a web-UI step (calculations cannot be created through the API).",
      "Analysis service: the add-on-created AST services reject most field edits (401) - edit those in the web UI; services sen8r creates are fully writable."),
    calculation = c(
      "Calculation: cannot be created through the API (a SENAITE setFormula bug) - create calculations in the web UI."),
    worksheettemplate = c(
      "Worksheet template: the layout grid and its services are web-UI steps."),
    interpretationtemplate = c(
      "Interpretation template: the analysis-template and sample-type links are web-UI steps (analysis templates are a legacy type with no container on 2.6.0)."),
    labcontact = c(
      "Lab contact: the Signature is an image upload - set it in the web UI."),
    astpanel = c(
      "AST panel: applying a panel to a sample is a browser step in SENAITE."),
    character())
}

# Manual steps that are not tied to one writable type (deployment / file-upload
# steps). Messaged on a complete export so a migration is not a surprise.
manual_global_notes <- function() {
  c("Report templates and dynamic analysis specs are file uploads - recreate them in the web UI.",
    "Add-ons, report-template files and schema additions are server-side deployment steps on the target instance.")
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
