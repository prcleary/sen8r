# The setup workbook: template, read, offline check, import and export. All
# driven by the registry, so the package stays agnostic to the metadata.
#
# Sheets are processed in creation order. LabContacts are created before
# Departments (a department needs a manager who is a contact); the
# LabContactDepartments sheet then links departments back onto the contacts.

# Ordered sheet specs. `mode` is "write" (registry engine) or "user"
# (senaite_create_lab_user). `drop`/`only` restrict the entity's fields.
workbook_sheets <- function() {
  list(
    list(sheet = "Settings", entity = NA_character_, mode = "settings"),
    list(sheet = "Laboratory", entity = "laboratory", mode = "write"),
    list(sheet = "LabContacts", entity = "labcontact", mode = "write",
         drop = c("departments", "default_department")),
    list(sheet = "LabUsers", entity = "labuser", mode = "user"),
    list(sheet = "Departments", entity = "department", mode = "write"),
    list(sheet = "LabContactDepartments", entity = "labcontact", mode = "write",
         only = c("email_address", "departments", "default_department")),
    list(sheet = "Clients", entity = "client", mode = "write"),
    list(sheet = "ClientContacts", entity = "contact", mode = "write"),
    list(sheet = "ContainerTypes", entity = "containertype", mode = "write"),
    list(sheet = "Preservations", entity = "samplepreservation", mode = "write"),
    list(sheet = "Containers", entity = "samplecontainer", mode = "write"),
    list(sheet = "SampleMatrices", entity = "samplematrix", mode = "write"),
    list(sheet = "SampleTypes", entity = "sampletype", mode = "write"),
    list(sheet = "SamplePoints", entity = "samplepoint", mode = "write"),
    list(sheet = "Manufacturers", entity = "manufacturer", mode = "write"),
    list(sheet = "Suppliers", entity = "supplier", mode = "write"),
    list(sheet = "Methods", entity = "method", mode = "write"),
    list(sheet = "InstrumentTypes", entity = "instrumenttype", mode = "write"),
    list(sheet = "InstrumentLocations", entity = "instrumentlocation", mode = "write"),
    list(sheet = "AnalysisCategories", entity = "analysiscategory", mode = "write"),
    # Instruments precede AnalysisServices so a service can reference its
    # default/available instruments in the same import.
    list(sheet = "Instruments", entity = "instrument", mode = "write"),
    list(sheet = "AnalysisServices", entity = "analysisservice", mode = "write"),
    list(sheet = "AnalysisSpecs", entity = "analysisspec", mode = "write"),
    list(sheet = "AnalysisProfiles", entity = "analysisprofile", mode = "write"),
    list(sheet = "SampleTemplates", entity = "sampletemplate", mode = "write"),
    list(sheet = "SubGroups", entity = "subgroup", mode = "write"),
    list(sheet = "SampleConditions", entity = "samplecondition", mode = "write"),
    list(sheet = "SamplingDeviations", entity = "samplingdeviation", mode = "write"),
    list(sheet = "AttachmentTypes", entity = "attachmenttype", mode = "write"),
    list(sheet = "BatchLabels", entity = "batchlabel", mode = "write"),
    list(sheet = "Labels", entity = "label", mode = "write"),
    list(sheet = "StorageLocations", entity = "storagelocation", mode = "write"),
    list(sheet = "LabProducts", entity = "labproduct", mode = "write"),
    list(sheet = "EtiologicAgents", entity = "etiologicagent", mode = "write"),
    list(sheet = "Diseases", entity = "disease", mode = "write"),
    list(sheet = "Symptoms", entity = "symptom", mode = "write"),
    list(sheet = "InterpretationTemplates", entity = "interpretationtemplate", mode = "write"),
    list(sheet = "WorksheetTemplates", entity = "worksheettemplate", mode = "write"),
    list(sheet = "ReferenceDefinitions", entity = "referencedefinition", mode = "write"),
    list(sheet = "AntibioticClasses", entity = "antibioticclass", mode = "write"),
    list(sheet = "Antibiotics", entity = "antibiotic", mode = "write"),
    list(sheet = "MicroorganismCategories", entity = "microorganismcategory", mode = "write"),
    list(sheet = "Microorganisms", entity = "microorganism", mode = "write"),
    list(sheet = "BreakpointsTables", entity = "breakpointstable", mode = "write"),
    list(sheet = "ASTPanels", entity = "astpanel", mode = "write")
  )
}

address_part_names <- function(prefix) {
  paste(prefix, c("address", "city", "district", "state", "zip", "country"), sep = "_")
}

# Workbook columns for a duration field: <column>_days, <column>_hours, ...
duration_part_names <- function(field) {
  paste(field$column,
        vapply(field$child_fields, function(cf) cf$column, character(1)),
        sep = "_")
}

# Child-table sheets (ResultOptions, SpecRanges, TemplatePartitions, ...). Each
# belongs to a parent entity and is keyed by the parent's natural-key value.
child_sheet_specs <- function() {
  out <- list()
  for (type in names(senaite_write_specs())) {
    entity <- senaite_entity(type)
    for (f in entity$fields) {
      if (!identical(f$kind, "child")) next
      out[[length(out) + 1L]] <- list(
        sheet = f$child_sheet, entity = type, field = f,
        key = f$child_key,
        columns = c(f$child_key, vapply(f$child_fields, function(cf) cf$column, character(1))),
        required = c(f$child_key,
                     vapply(Filter(function(cf) isTRUE(cf$required), f$child_fields),
                            function(cf) cf$column, character(1))))
    }
  }
  out
}

# Attach child-table rows to a parent row's values, grouped by the parent key.
attach_children <- function(entity, values, wb) {
  for (f in entity$fields) {
    if (!identical(f$kind, "child")) next
    cdf <- wb[[f$child_sheet]]
    if (is.null(cdf) || !nrow(cdf)) { values[[f$column]] <- list(); next }
    key_val <- trimws(as.character(values[[entity$key]] %||% ""))
    match <- trimws(as.character(cdf[[f$child_key]])) == key_val & nzchar(key_val)
    rows <- lapply(which(match), function(i) {
      as.list(cdf[i, setdiff(names(cdf), c(".row", f$child_key)), drop = FALSE])
    })
    values[[f$column]] <- rows
  }
  values
}

# Workbook columns for a sheet, expanding address fields into their parts.
# `complete` ignores the sheet's `drop` list (an export that backs up the
# instance keeps every field).
sheet_columns <- function(spec, complete = FALSE) {
  if (identical(spec$mode, "user")) {
    return(c("username", "fullname", "email", "groups", "contact"))
  }
  if (identical(spec$mode, "settings")) return(c("setting", "value"))
  entity <- senaite_entity(spec$entity)
  fields <- entity$fields
  if (!is.null(spec$only)) fields <- Filter(function(f) f$column %in% spec$only, fields)
  if (!is.null(spec$drop) && !complete) {
    fields <- Filter(function(f) !f$column %in% spec$drop, fields)
  }
  # Child-table fields have their own sheet, keyed by the parent natural key.
  # A refgrid (e.g. a profile's services) stays a normal `;`-separated column.
  fields <- Filter(function(f) !f$kind %in% c("child"), fields)
  cols <- character()
  for (f in fields) {
    if (identical(f$kind, "address")) cols <- c(cols, address_part_names(f$column))
    else if (identical(f$kind, "duration")) cols <- c(cols, duration_part_names(f))
    else cols <- c(cols, f$column)
  }
  cols
}

# Required columns for a sheet (for marking and checking).
sheet_required <- function(spec) {
  if (identical(spec$mode, "user")) return(c("username", "fullname", "email"))
  if (identical(spec$mode, "settings")) return("setting")
  entity <- senaite_entity(spec$entity)
  fields <- entity$fields
  if (!is.null(spec$only)) fields <- Filter(function(f) f$column %in% spec$only, fields)
  if (!is.null(spec$drop)) fields <- Filter(function(f) !f$column %in% spec$drop, fields)
  fields <- Filter(function(f) !f$kind %in% c("child"), fields)
  req <- character()
  for (f in fields) {
    if (!f$required) next
    if (identical(f$kind, "address")) req <- c(req, address_part_names(f$column))
    else req <- c(req, f$column)
  }
  req
}

# Build the template workbook object from the registry.
build_template_wb <- function() {
  wb <- openxlsx2::wb_workbook()
  wb$add_worksheet("README")
  readme <- data.frame(
    Topic = c("Purpose", "Order", "Required", "Blanks", "References", "Text"),
    Detail = c(
      "Fill one sheet per metadata type, then import with senaite_import_workbook().",
      "Sheets are imported in creation order: Settings, Laboratory, LabContacts, LabUsers, Departments, LabContactDepartments.",
      "Required columns are marked with * in the header and a comment.",
      "A blank cell leaves an existing value unchanged on update.",
      "Reference columns hold a readable value (e.g. a manager's email), resolved to a UID on import.",
      "All cells are read as text so phone numbers and postcodes keep leading zeros."
    ), stringsAsFactors = FALSE
  )
  wb$add_data("README", readme)

  for (spec in workbook_sheets()) {
    cols <- sheet_columns(spec)
    req <- sheet_required(spec)
    wb$add_worksheet(spec$sheet)
    header <- as.data.frame(as.list(setNames(rep("", length(cols)), cols)),
                            stringsAsFactors = FALSE)
    wb$add_data(spec$sheet, header, col_names = TRUE)
    for (j in seq_along(cols)) {
      if (cols[j] %in% req) {
        wb$add_comment(spec$sheet, dim = paste0(openxlsx2::int2col(j), "1"),
                       comment = "Required")
      }
    }
    if (identical(spec$mode, "settings")) {
      # Pre-fill the curated setting names so the sheet is self-documenting.
      wb$add_data(spec$sheet, data.frame(setting = names(senaite_settings_map()),
                                         value = "", stringsAsFactors = FALSE),
                  start_row = 2, col_names = FALSE)
    }
  }

  # Child-table sheets, keyed by the parent's natural-key value.
  for (cs in child_sheet_specs()) {
    wb$add_worksheet(cs$sheet)
    header <- as.data.frame(as.list(setNames(rep("", length(cs$columns)), cs$columns)),
                            stringsAsFactors = FALSE)
    wb$add_data(cs$sheet, header, col_names = TRUE)
    for (j in seq_along(cs$columns)) {
      if (cs$columns[j] %in% cs$required) {
        wb$add_comment(cs$sheet, dim = paste0(openxlsx2::int2col(j), "1"),
                       comment = "Required")
      }
    }
  }

  wb$add_worksheet("_meta")
  wb$add_data("_meta", data.frame(key = "template_version", value = "1"))
  wb
}

#' Write the setup workbook template
#'
#' Creates an Excel template with one sheet per metadata type, in creation
#' order, plus README and _meta sheets. Required columns are marked.
#'
#' @details
#' The template has a README sheet, one sheet per writable type in creation
#' order, the child-table sheets, and a `_meta` sheet recording the template
#' version. Required columns are marked with a comment. Fill in only the sheets
#' your laboratory needs; blank rows and blank cells are ignored by the import.
#'
#' @param path File path to write the .xlsx template to.
#' @returns Invisibly, the path.
#' @examples
#' path <- tempfile(fileext = ".xlsx")
#' senaite_write_template(path)
#' @export
senaite_write_template <- function(path) {
  wb <- build_template_wb()
  openxlsx2::wb_save(wb, path)
  invisible(path)
}

#' Write a workbook to a file
#'
#' Writes a named list of data frames (one per sheet) to an .xlsx file, ready
#' for [senaite_check_workbook()] and [senaite_import_workbook()]. The internal
#' `.row` column, when present, is not written.
#'
#' @details
#' The file is plain .xlsx: one sheet per metadata type, a header row, and one
#' row per object. The internal `.row` column, which `senaite_read_workbook()`
#' adds for error messages, is not written. Values are written as text, so a
#' department code such as `"001"` keeps its leading zeros.
#'
#' @param wb A workbook: a named list of data frames, as returned by
#'   [senaite_read_workbook()], [senaite_export_setup()] or
#'   [senaite_example_workbook()].
#' @param path File path to write.
#' @returns Invisibly, the path.
#' @seealso [senaite_read_workbook()], [senaite_write_example_workbook()]
#' @export
#' @examples
#' wb <- list(Departments = data.frame(
#'   department_id = "MICRO", title = "Microbiology",
#'   stringsAsFactors = FALSE))
#' path <- tempfile(fileext = ".xlsx")
#' senaite_write_workbook(wb, path)
senaite_write_workbook <- function(wb, path) {
  if (!is.list(wb) || is.null(names(wb)) || any(!nzchar(names(wb)))) {
    stop("`wb` must be a named list of data frames, one per sheet.",
         call. = FALSE)
  }
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`path` must be a non-empty file path.", call. = FALSE)
  }
  out <- openxlsx2::wb_workbook()
  for (sn in names(wb)) {
    df <- wb[[sn]]
    if (!is.data.frame(df)) {
      stop("Sheet '", sn, "' is not a data frame.", call. = FALSE)
    }
    out$add_worksheet(sn)
    df <- df[, setdiff(names(df), ".row"), drop = FALSE]
    if (ncol(df) && nrow(df)) out$add_data(sn, df)
    else if (ncol(df)) out$add_data(sn, df[0, , drop = FALSE])
  }
  openxlsx2::wb_save(out, path)
  invisible(path)
}

#' Read a setup workbook, keeping every column as text
#'
#' @details
#' Reading is deliberately conservative: every cell becomes text (so phone
#' numbers and postcodes keep leading zeros), `NA` becomes `""`, the `.row`
#' column keeps the Excel row number for error messages, and rows with no value
#' in any cell are dropped. README and `_meta` are not metadata and are skipped.
#'
#' @param path Path to the .xlsx workbook.
#' @returns A named list of data.frames (one per metadata sheet), each with a
#'   `.row` column giving the Excel row number. A blank cell is an empty
#'   string, and a row with no value in any cell is dropped. README and _meta
#'   are skipped.
#' @examples
#' path <- system.file("extdata", "example-setup.xlsx", package = "sen8r")
#' wb <- senaite_read_workbook(path)
#' names(wb)
#' @export
senaite_read_workbook <- function(path) {
  wb <- openxlsx2::wb_load(path)
  out <- list()
  for (sn in wb$sheet_names) {
    if (sn %in% c("README", "_meta")) next
    df <- openxlsx2::read_xlsx(path, sheet = sn, detect_dates = FALSE)
    # A blank cell is read as NA; keep it as empty text ("no value").
    df <- as.data.frame(lapply(df, function(x) {
      x <- trimws(as.character(x))
      x[is.na(x)] <- ""
      x
    }), stringsAsFactors = FALSE)
    df$.row <- seq_len(nrow(df)) + 1L
    # A row with no value in any cell (the template's empty first row, or a
    # gap between blocks of rows) is not data.
    cells <- df[, setdiff(names(df), ".row"), drop = FALSE]
    if (ncol(cells)) df <- df[rowSums(cells != "") > 0L, , drop = FALSE]
    rownames(df) <- NULL
    out[[sn]] <- df
  }
  out
}

#' Check a setup workbook offline
#'
#' Validates required values, unknown columns, duplicate natural keys and
#' cross-sheet references without contacting the instance.
#'
#' @details
#' The check runs entirely offline: required values, unknown columns, choice
#' vocabularies, duplicate natural keys, cross-sheet references and rows that
#' need an add-on the instance lacks. Each issue names the sheet, the Excel row
#' and the column, so it can be fixed in place. An empty result means the
#' workbook is ready for a dry run.
#'
#' @param wb A workbook as returned by `senaite_read_workbook()`, or a path.
#' @returns A data.table of issues (sheet, row, column, issue). Zero rows means
#'   the workbook is ready.
#' @examples
#' path <- system.file("extdata", "example-setup.xlsx", package = "sen8r")
#' senaite_check_workbook(path)  # zero rows = ready
#' @export
senaite_check_workbook <- function(wb) {
  if (is.character(wb)) wb <- senaite_read_workbook(wb)
  issues <- list()
  add <- function(sheet, row, column, issue) {
    issues[[length(issues) + 1L]] <<- data.frame(sheet = sheet,
      row = as.integer(row), column = column, issue = issue, stringsAsFactors = FALSE)
  }
  blank <- function(x) {
    if (is.null(x) || !length(x)) return(TRUE)
    is.na(x) | !nzchar(trimws(as.character(x)))
  }

  for (spec in workbook_sheets()) {
    sn <- spec$sheet
    if (is.null(wb[[sn]])) next
    df <- wb[[sn]]
    # Accept every registry field of the entity, including ones the sheet
    # normally drops: a complete export carries them (e.g. LabContacts'
    # departments), and they are valid columns, not typos.
    cols <- sheet_columns(spec, complete = TRUE)
    req <- sheet_required(spec)
    unknown <- setdiff(setdiff(names(df), ".row"), cols)
    for (u in unknown) add(sn, NA, u, "Unknown column")
    for (r in setdiff(req, names(df))) add(sn, NA, r, "Missing required column")
    for (i in seq_len(nrow(df))) {
      for (r in req) {
        if (r %in% names(df) && isTRUE(blank(df[[r]][i]))) {
          add(sn, df$.row[i], r, "Missing required value")
        }
      }
    }
    # Duplicate natural keys within the sheet.
    if (identical(spec$mode, "settings")) {
      for (i in seq_len(nrow(df))) {
        s <- df$setting[i]
        if (blank(s)) next
        spec_setting <- tryCatch(senaite_setting_spec(s), error = function(e) NULL)
        if (is.null(spec_setting)) {
          add(sn, df$.row[i], "setting", "Unknown setting")
          next
        }
        v <- df$value[i]
        if (blank(v)) next
        kind <- setting_value_kind(spec_setting, v)
        ok <- tryCatch({
          convert_value(list(kind = kind, column = s), v)
          TRUE
        }, error = function(e) FALSE)
        if (!ok) add(sn, df$.row[i], "value",
                     paste0("Must be ", if (identical(kind, "integer")) "an" else "a",
                            " ", kind, " value"))
      }
    } else if (!identical(spec$mode, "user")) {
      entity <- senaite_entity(spec$entity)
      key <- entity$key
      if (!is.na(key) && key %in% names(df)) {
        k <- df[[key]]
        dups <- duplicated(k) & !blank(k)
        for (i in which(dups)) add(sn, df$.row[i], key, "Duplicate natural key")
      }
      # Values outside a field's fixed list of choices.
      for (f in entity$fields) {
        if (is.null(f$choices) || !(f$column %in% names(df))) next
        v <- df[[f$column]]
        bad <- !blank(v) & !(tolower(trimws(v)) %in% tolower(f$choices))
        for (i in which(bad)) add(sn, df$.row[i], f$column, paste0(
          "Must be one of: ", paste(f$choices, collapse = ", ")))
      }
    }
  }

  # Child-table sheets: required child fields and a parent key that exists.
  for (cs in child_sheet_specs()) {
    cdf <- wb[[cs$sheet]]
    if (is.null(cdf) || !nrow(cdf)) next
    unknown <- setdiff(setdiff(names(cdf), ".row"), cs$columns)
    for (u in unknown) add(cs$sheet, NA, u, "Unknown column")
    for (r in setdiff(cs$required, names(cdf))) add(cs$sheet, NA, r, "Missing required column")
    if (!(cs$key %in% names(cdf))) {
      add(cs$sheet, NA, cs$key, "Missing parent key column")
      next
    }
    parent_df <- wb[[senaite_entity(cs$entity)$sheet]]
    parent_keys <- if (!is.null(parent_df)) {
      pk <- senaite_entity(cs$entity)$key
      if (!is.na(pk) && pk %in% names(parent_df)) trimws(as.character(parent_df[[pk]])) else character()
    } else character()
    for (i in seq_len(nrow(cdf))) {
      for (r in cs$required) {
        if (r %in% names(cdf) && isTRUE(blank(cdf[[r]][i]))) {
          add(cs$sheet, cdf$.row[i], r, "Missing required value")
        }
      }
      kv <- trimws(as.character(cdf[[cs$key]][i]))
      if (!blank(kv) && length(parent_keys) && !(kv %in% parent_keys)) {
        add(cs$sheet, cdf$.row[i], cs$key, "Parent key not found in parent sheet")
      }
    }
  }

  # Cross-sheet references: department manager and LabContactDepartments email
  # must exist among the LabContacts emails.
  emails <- if (!is.null(wb$LabContacts)) wb$LabContacts$email_address else character()
  emails <- emails[!blank(emails)]
  if (!is.null(wb$Departments) && "manager" %in% names(wb$Departments)) {
    for (i in seq_len(nrow(wb$Departments))) {
      m <- wb$Departments$manager[i]
      if (!blank(m) && !(m %in% emails)) {
        add("Departments", wb$Departments$.row[i], "manager",
            "Manager email not found in LabContacts")
      }
    }
  }
  if (!is.null(wb$LabContactDepartments) &&
      "email_address" %in% names(wb$LabContactDepartments)) {
    for (i in seq_len(nrow(wb$LabContactDepartments))) {
      e <- wb$LabContactDepartments$email_address[i]
      if (!blank(e) && !(e %in% emails)) {
        add("LabContactDepartments", wb$LabContactDepartments$.row[i], "email_address",
            "Email not found in LabContacts")
      }
    }
  }

  if (!length(issues)) {
    return(data.table::data.table(sheet = character(), row = integer(),
                                  column = character(), issue = character()))
  }
  data.table::as.data.table(do.call(rbind, issues))
}

#' Import a setup workbook into an instance
#'
#' Plans every row (dry run) or creates/updates objects in creation order,
#' verifying each by reading it back. If a row fails in a live run, the rest
#' of that sheet is skipped and the report contains an `error` row: treat the
#' run as incomplete, fix the cause, and re-run the same workbook (rows
#' already written report `unchanged`).
#'
#' @details
#' Settings are applied first, then objects are created or updated in the
#' registry's dependency order; child-table rows are attached to their parent by
#' its natural key. The run log is written when `run_log` is supplied, including
#' for a partially completed run. In an interactive session a live run asks you
#' to confirm the instance URL before the first write.
#'
#' **Extent of idempotence.** Under the default `if_exists = "update"` each
#' metadata/setting row is an upsert by natural key: an absent key is created,
#' an identical row reports `unchanged` (nothing is written), and differing
#' supplied values `update` the same object in place. Re-running the *same*
#' workbook therefore creates no duplicates and converges the fields the
#' workbook supplies. That is the whole extent of the guarantee:
#'
#' * It is not a transaction and not a mirror. Rows written before a failure
#'   stay written (re-running is the resume mechanism, not a rollback);
#'   objects absent from the workbook are never deleted or deactivated;
#'   changing a natural key creates a new object and leaves the old one.
#' * Blank cells never clear a stored value, and a parent with no child rows
#'   in the workbook keeps its existing child grid. When child rows *are*
#'   supplied for a parent they replace its grid as a complete set.
#' * Only supplied, non-blank, updatable fields converge; natural keys and
#'   fields not in the workbook are left as they are. Deactivated duplicates
#'   are ignored when matching (an active duplicate wins); two active objects
#'   with the same key are an `error` until resolved.
#' * `LabUsers` rows are the reporting exception: an existing account is
#'   reused (groups added, contact link re-applied, password left alone;
#'   stored name/email are not updated), but the live report still says
#'   `created` (`plan` in a dry run) rather than `unchanged`.
#'
#' With `if_exists = "skip"`, existing objects are left untouched (`skip`);
#' with `"error"`, an existing key is an error, so a repeat run does not
#' succeed. Rows whose add-on is missing report `blocked` on every run until
#' the add-on is installed. A dry run writes nothing and may be repeated.
#'
#' @param wb A workbook from `senaite_read_workbook()`, or a path.
#' @param sheets Optional character vector of sheet names to import.
#' @param if_exists `"update"` (default), `"skip"` or `"error"`.
#' @param dry_run If `TRUE` (default), plan without writing.
#' @param profile Connection profile.
#' @param run_log Optional CSV path to write a per-row run log with UIDs.
#' @returns A data.table with one row per input row: sheet, row, action, uid,
#'   message. Generated lab-user passwords are attached as the `passwords`
#'   attribute (named by username) and are never written to the run log.
#' @examples
#' \dontrun{
#' path <- system.file("extdata", "example-setup.xlsx", package = "sen8r")
#' senaite_import_workbook(path, dry_run = TRUE, profile = "lab")   # plan
#' senaite_import_workbook(path, dry_run = FALSE, profile = "lab")  # apply
#' }
#' @export
senaite_import_workbook <- function(wb, sheets = NULL,
                                    if_exists = c("update", "skip", "error"),
                                    dry_run = TRUE,
                                    profile = senaite_default_profile(),
                                    run_log = NULL) {
  if (is.character(wb)) wb <- senaite_read_workbook(wb)
  if_exists <- match.arg(if_exists)
  if (!dry_run && interactive()) {
    auth <- senaite_credentials(profile)
    ans <- readline(paste0("Import into ", auth$base_url, "? Type 'yes': "))
    if (!identical(tolower(trimws(ans)), "yes")) stop("Aborted.", call. = FALSE)
  }
  specs <- workbook_sheets()
  if (!is.null(sheets)) specs <- Filter(function(s) s$sheet %in% sheets, specs)

  # Planned rows from an earlier run in this process must never leak into a
  # live run; in a dry run nothing is written, so references to objects created
  # earlier in the same workbook are resolved against their planned rows.
  clear_ref_fallback()
  if (dry_run) {
    for (spec in specs) {
      if (spec$mode %in% c("user", "settings")) next
      entity <- senaite_entity(spec$entity)
      df <- wb[[spec$sheet]]
      if (is.null(df) || !nrow(df)) next
      real <- tryCatch(cached_records(entity$type, profile), error = function(e) list())
      key_field <- if (!is.na(entity$key)) field_by_column(entity, entity$key) else NULL
      recs <- lapply(seq_len(nrow(df)), function(i) {
        rec <- list(uid = paste0("planned:", i))
        for (f in entity$fields) {
          if (f$column %in% names(df)) rec[[f$read]] <- df[[f$column]][i]
        }
        # A row that matches a real object is a planned update. Project it onto
        # the real record (same UID, new values) so a later row can reference a
        # value this update will write, e.g. an antibiotic abbreviation.
        if (!is.null(key_field)) {
          key_value <- df[[key_field$column]][i]
          hit <- if (!is_blank_value(key_value)) {
            Filter(function(x) same_text(x[[key_field$read]] %||% "", key_value), real)
          } else list()
          if (length(hit)) {
            merged <- hit[[1L]]
            for (f in entity$fields) {
              if (!(f$column %in% names(df))) next
              value <- df[[f$column]][i]
              if (!is_blank_value(value)) merged[[f$read]] <- value
            }
            rec <- merged
          }
        }
        rec
      })
      if (length(recs)) set_ref_fallback(entity$type, recs)
    }
  }

  rows <- list()
  passwords <- character()
  manual_types <- character()
  for (spec in specs) {
    sn <- spec$sheet
    df <- wb[[sn]]
    if (is.null(df) || !nrow(df)) next
    # An absent add-on blocks its rows but does not stop the rest of the import.
    if (!spec$mode %in% c("user", "settings")) {
      entry <- senaite_registry_entry(spec$entity)
      if (!is.null(entry) && !is.na(entry$addon) &&
          !senaite_has_addon(entry$addon, profile)) {
        for (i in seq_len(nrow(df))) {
          rows[[length(rows) + 1L]] <- data.frame(sheet = sn, row = df$.row[i],
            action = "blocked", uid = NA_character_,
            message = paste0("Add-on '", entry$addon, "' is not installed."),
            stringsAsFactors = FALSE)
        }
        next
      }
    }
    for (i in seq_len(nrow(df))) {
      row <- df[i, , drop = FALSE]
      values <- as.list(row[setdiff(names(row), ".row")])
      if (!spec$mode %in% c("user", "settings")) {
        # Respect the sheet's drop list. A complete export carries fields that
        # belong to another sheet (e.g. LabContacts' departments/default_department,
        # which LabContactDepartments sets after Departments exist). Resolving them
        # here would reference objects not yet created at this point in the order.
        if (length(spec$drop)) values <- values[setdiff(names(values), spec$drop)]
        values <- attach_children(senaite_entity(spec$entity), values, wb)
      }
      res <- tryCatch({
        if (identical(spec$mode, "user")) {
          groups <- if (is_blank_value(values$groups)) "LabClerks" else
            trimws(strsplit(values$groups, ";", fixed = TRUE)[[1L]])
          groups <- groups[nzchar(groups)]
          contact <- if (is_blank_value(values$contact)) NULL else values$contact
          u <- senaite_create_lab_user(values$username, values$fullname, values$email,
                                       groups = groups, contact = contact,
                                       profile = profile, dry_run = dry_run)
          if (!dry_run && is.list(u) && length(u$password) &&
              !is.na(u$password)) {
            passwords[[u$username]] <- u$password
          }
          list(action = if (dry_run) "plan" else "created", uid = u$username)
        } else if (identical(spec$mode, "settings")) {
          senaite_apply_setting(values$setting, values$value, profile = profile,
                                dry_run = dry_run)
        } else {
          write_entity(senaite_entity(spec$entity), values, profile,
                       if_exists = if_exists, dry_run = dry_run,
                       force_partial = !is.null(spec$only))
        }
      }, error = identity)
      if (inherits(res, "error")) {
        rows[[length(rows) + 1L]] <- data.frame(sheet = sn, row = row$.row,
          action = "error", uid = NA_character_, message = conditionMessage(res),
          stringsAsFactors = FALSE)
        if (!dry_run) break
      } else {
        rows[[length(rows) + 1L]] <- data.frame(sheet = sn, row = row$.row,
          action = res$action %||% "ok", uid = res$uid %||% NA_character_,
          message = "", stringsAsFactors = FALSE)
        if (!dry_run && !spec$mode %in% c("user", "settings") &&
            (res$action %||% "") %in% c("create", "update")) {
          manual_types <- c(manual_types, spec$entity)
        }
      }
    }
  }
  report <- if (length(rows)) data.table::as.data.table(do.call(rbind, rows)) else
    data.table::data.table(sheet = character(), row = integer(), action = character(),
                           uid = character(), message = character())
  if (!is.null(run_log)) utils::write.csv(report, run_log, row.names = FALSE)
  # Generated passwords are returned once, separately from the report, so they
  # never reach the run log.
  attr(report, "passwords") <- passwords
  # Manual follow-up for the types that were actually written (once each).
  for (type in unique(manual_types)) notify_manual_steps(type)
  report
}

# Reverse-resolve a UID to a readable value on the target entity.
uid_to_readable <- function(uid, to, match, profile) {
  target <- senaite_entity(to)
  match_field <- field_by_column(target, match)
  # A spec-less target (e.g. `calculation`, read-only) matches on the column
  # itself, as in resolve_ref().
  read_key <- if (is.null(match_field)) match else match_field$read
  records <- cached_records(to, profile)
  hit <- Filter(function(r) identical(r$uid, uid), records)
  # Not found (e.g. an object outside the cached collection): keep the UID so
  # the value is not silently lost.
  if (!length(hit)) return(as.character(uid))
  as.character(hit[[1L]][[read_key]] %||% NA_character_)
}

# The UIDs from a saved reference value (a list of dicts, a dict, or a list
# of UID strings), in order, without missing values.
ref_uids <- function(v) {
  uids <- if (is.list(v)) {
    vapply(v, function(x) if (is.list(x)) as.character(x$uid %||% NA_character_)
           else as.character(x), character(1))
  } else {
    as.character(v %||% character())
  }
  uids[!is.na(uids)]
}

# One saved value as workbook/readable text: the inverse of prepare_row()'s
# conversions for single-cell kinds. Shared by the parent and child export
# loops so both agree with what the import reads.
cell_text <- function(f, v, profile) {
  switch(f$kind,
    ref = {
      uid <- if (is.list(v)) v$uid else v
      if (is.null(uid)) "" else uid_to_readable(uid, f$to, f$match, profile)
    },
    refs = ,
    refgrid = {
      vals <- vapply(ref_uids(v), function(u) uid_to_readable(u, f$to, f$match, profile),
                     character(1))
      paste(vals[!is.na(vals)], collapse = ";")
    },
    # A FALSE boolean is stored as absent, so read it as an explicit FALSE.
    boolean = if (is.null(v)) "FALSE" else as.character(isTRUE(v)),
    list = if (is.null(v)) "" else paste(unlist(v), collapse = ";"),
    if (is.null(v)) "" else as.character(v)
  )
}

# Map instance records onto a sheet's columns (read keys -> workbook columns).
records_to_sheet <- function(records, spec, profile, complete = FALSE) {
  entity <- senaite_entity(spec$entity)
  fields <- entity$fields
  if (!is.null(spec$only)) fields <- Filter(function(f) f$column %in% spec$only, fields)
  if (!is.null(spec$drop) && !complete) {
    fields <- Filter(function(f) !f$column %in% spec$drop, fields)
  }
  cols <- sheet_columns(spec, complete = complete)
  out <- data.frame(matrix("", nrow = length(records), ncol = length(cols)),
                    stringsAsFactors = FALSE)
  names(out) <- cols
  for (i in seq_along(records)) {
    # Fields the JSON API cannot read back (flagged `read_via_restapi`) are
    # merged from restapi so the export keeps them.
    r <- merge_restapi_reads(records[[i]], fields, profile)
    for (f in fields) {
      if (identical(f$kind, "child")) next
      if (identical(f$kind, "address")) {
        addr <- r[[f$read]]
        if (is.list(addr)) {
          parts <- sub(paste0("^", f$column, "_"), "", address_part_names(f$column))
          for (p in parts) {
            out[i, paste(f$column, p, sep = "_")] <- addr[[p]] %||% ""
          }
        }
      } else if (identical(f$kind, "duration")) {
        dur <- r[[f$read]]
        if (is.list(dur)) {
          for (p in vapply(f$child_fields, function(cf) cf$column, character(1))) {
            out[i, paste(f$column, p, sep = "_")] <- dur[[p]] %||% ""
          }
        }
      } else {
        v <- r[[f$read]]
        # A nested entity's parent is implied by its folder, not stored on the
        # record: export it from parent_uid so the export can be re-imported.
        if (identical(f$kind, "ref") && is.null(v) && isTRUE(f$transient) &&
            !is.null(r$parent_uid)) {
          v <- r$parent_uid
        }
        out[i, f$column] <- cell_text(f, v, profile)
      }
    }
  }
  out
}

#' Export an instance's setup to the workbook format
#'
#' Reads the instance's metadata into the same workbook format, so a
#' configuration can be backed up or copied between instances. By default it
#' exports the metadata sheets only (lab users are not exported, and Settings is
#' left out so the export can be re-imported without changing site settings).
#' With `complete = TRUE` it exports everything available for migrating to a
#' new instance: every field (including ones a sheet normally drops), every
#' scalar site setting, the lab user accounts (without passwords - the import
#' generates new ones), and a `_meta` sheet with provenance.
#'
#' @param path File path to write the .xlsx workbook to.
#' @param profile Connection profile.
#' @param complete If `TRUE`, export all available metadata for a new instance
#'   (see Details).
#' @returns Invisibly, the path.
#' @details
#' With `complete = TRUE` the Settings sheet lists every scalar setting across
#' `bika_setup`, `setup` and the Plone registry, under its curated friendly name
#' where one exists and its qualified `target:key` name otherwise. Two kinds of
#' key are excluded and reported rather than written: per-instance/volatile keys
#' and object metadata (UIDs, timestamps, ids), and Plone system/generated
#' namespaces (resource registry, bundles, querystring definitions) that are not
#' portable lab configuration. A list/dict-valued setting cannot be re-imported
#' from one text cell, so it is skipped and listed in `_meta` (and messaged) as a
#' web-UI step. Deactivated objects are not exported: they are not part of the
#' working configuration to migrate, and an inactive duplicate would collide with
#' the active natural key.
#'
#' The registry is read robustly: `GET @registry` pages, and a page holding a
#' non-serializable value (a volatile datetime key) is bisected so the bad key is
#' skipped and every other key is still returned.
#'
#' A complete export also messages the manual steps that remain for the types it
#' exported (the cross-cutting rule that every manual step is announced, not just
#' documented), so a migration holds no surprises. Re-importing the export into
#' the source instance reports every setting `unchanged`.
#' @examples
#' \dontrun{
#' senaite_export_setup("setup-backup.xlsx", profile = "lab")
#' senaite_export_setup("full.xlsx", profile = "lab", complete = TRUE)
#' }
#' @export
senaite_export_setup <- function(path, profile = senaite_default_profile(),
                                 complete = FALSE) {
  wb <- openxlsx2::wb_workbook()
  settings_list_dict <- character()
  settings_skipped <- 0L
  exported_types <- character()
  for (spec in workbook_sheets()) {
    if (identical(spec$mode, "settings")) {
      if (!isTRUE(complete)) next
      sdf <- export_settings_sheet(profile)
      settings_list_dict <- attr(sdf, "list_dict") %||% character()
      settings_skipped <- attr(sdf, "skipped_registry") %||% 0L
      wb$add_worksheet(spec$sheet)
      wb$add_data(spec$sheet, sdf)
      next
    }
    if (identical(spec$mode, "user")) {
      if (!isTRUE(complete)) next
      wb$add_worksheet(spec$sheet)
      wb$add_data(spec$sheet, export_users_sheet(profile))
      next
    }
    entity <- senaite_entity(spec$entity)
    records <- senaite_get(entity$type, complete = TRUE, profile = profile, verbose = FALSE)
    # Deactivated objects are not part of the working configuration to migrate
    # (and an inactive duplicate would collide with the active natural key).
    records <- Filter(function(r) !record_is_inactive(r), records)
    df <- records_to_sheet(records, spec, profile, complete = complete)
    if (length(records)) exported_types <- c(exported_types, spec$entity)
    wb$add_worksheet(spec$sheet)
    wb$add_data(spec$sheet, df)
  }
  # Child-table sheets, reconstructed from each parent record's child field.
  for (cs in child_sheet_specs()) {
    entity <- senaite_entity(cs$entity)
    records <- senaite_get(entity$type, complete = TRUE, profile = profile, verbose = FALSE)
    records <- Filter(function(r) !record_is_inactive(r), records)
    f <- cs$field
    key_field <- field_by_column(entity, entity$key)
    rows <- list()
    for (r in records) {
      kids <- r[[f$read]]
      if (!is.list(kids) || !length(kids)) next
      key_val <- r[[key_field$read]]
      key_uid <- if (is.list(key_val)) key_val$uid else key_val
      key_val <- if (identical(key_field$kind, "ref") && !is.null(key_uid)) {
        uid_to_readable(key_uid, key_field$to, key_field$match, profile)
      } else {
        as.character(key_uid %||% "")
      }
      for (k in kids) {
        row <- setNames(rep("", length(cs$columns)), cs$columns)
        row[[cs$key]] <- key_val
        for (cf in f$child_fields) {
          row[[cf$column]] <- cell_text(cf, k[[cf$write]], profile)
        }
        rows[[length(rows) + 1L]] <- as.data.frame(as.list(row), stringsAsFactors = FALSE)
      }
    }
    df <- if (length(rows)) do.call(rbind, rows) else
      as.data.frame(as.list(setNames(rep("", length(cs$columns)), cs$columns)), stringsAsFactors = FALSE)
    wb$add_worksheet(cs$sheet)
    wb$add_data(cs$sheet, df)
  }
  auth <- senaite_credentials(profile)
  meta_keys <- c("template_version", "exported_at", "base_url", "sen8r_version")
  meta_vals <- c("1", format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                 auth$base_url, as.character(utils::packageVersion("sen8r")))
  if (isTRUE(complete)) {
    # Record what could not be exported so a migration is not a surprise.
    if (settings_skipped > 0L) {
      meta_keys <- c(meta_keys, "registry_records_skipped")
      meta_vals <- c(meta_vals, paste0(settings_skipped,
        " registry record(s) hold a non-serializable value and were skipped (volatile system keys)."))
    }
    for (qk in settings_list_dict) {
      meta_keys <- c(meta_keys, "setting_not_exported")
      meta_vals <- c(meta_vals, paste0(qk, " (list/dict value; set it in the web UI)"))
    }
  }
  wb$add_worksheet("_meta")
  wb$add_data("_meta", data.frame(key = meta_keys, value = meta_vals,
                                  stringsAsFactors = FALSE))
  openxlsx2::wb_save(wb, path)
  # Cross-cutting rule: spell out the manual steps that remain after this
  # export, so a migration is not a surprise. Only for a complete export.
  if (isTRUE(complete)) {
    if (length(settings_list_dict)) {
      cli::cli_alert_info(paste0(length(settings_list_dict),
        " list/dict setting(s) were not exported (one text cell cannot hold them); ",
        "set them in the web UI. They are listed in the `_meta` sheet."))
    }
    for (type in unique(exported_types)) notify_manual_steps(type)
    for (note in manual_global_notes()) cli::cli_alert_info(note)
  }
  invisible(path)
}

# Settings sheet content for a complete export: every scalar setting across
# bika_setup, setup and the Plone registry (curated friendly names where they
# exist, qualified "target:key" otherwise). List/dict settings and the count of
# non-serializable registry records are attached as attributes so the caller can
# record them in `_meta` and message them as web-UI steps.
export_settings_sheet <- function(profile) {
  enum <- enumerate_settings(profile)
  rows <- lapply(seq_along(enum$rows), function(i) {
    r <- enum$rows[[i]]
    data.frame(setting = r$name, value = setting_value_text(r$value),
               .row = i + 1L, stringsAsFactors = FALSE)
  })
  df <- if (length(rows)) do.call(rbind, rows) else
    data.frame(setting = character(), value = character(), .row = integer(),
               stringsAsFactors = FALSE)
  attr(df, "list_dict") <- enum$list_dict
  attr(df, "skipped_registry") <- enum$skipped_registry
  df
}

# LabUsers sheet content for a complete export: every Plone account, its
# groups (from each group's user collection) and its linked lab contact.
# Passwords cannot be read back; the import generates new ones.
export_users_sheet <- function(profile) {
  auth <- senaite_credentials(profile)
  users <- tryCatch(senaite_request("GET", paste0(auth$base_url, "/@users"), auth),
                    error = function(e) list())
  groups <- tryCatch(senaite_request("GET", paste0(auth$base_url, "/@groups"), auth),
                     error = function(e) list())
  group_ids <- vapply(groups, function(g) as.character(g$id %||% g$groupname %||% ""),
                      character(1))
  # AuthenticatedUsers is virtual and added automatically.
  group_ids <- setdiff(group_ids[nzchar(group_ids)], "AuthenticatedUsers")
  membership <- list()
  for (g in group_ids) {
    one <- tryCatch(senaite_request("GET", paste0(auth$base_url, "/@groups/", g), auth),
                    error = function(e) NULL)
    for (u in vapply(one$users$items %||% list(), as.character, character(1))) {
      membership[[u]] <- c(membership[[u]], g)
    }
  }
  contacts <- tryCatch(senaite_get("labcontact", complete = TRUE,
                                   profile = profile, verbose = FALSE),
                       error = function(e) list())
  contact_email <- function(username) {
    for (contact in contacts) {
      if (identical(as.character(contact$Username %||% ""), username)) {
        return(as.character(contact$EmailAddress %||% ""))
      }
    }
    ""
  }
  rows <- lapply(users, function(u) {
    username <- as.character(u$username %||% u$id %||% "")
    if (!nzchar(username)) return(NULL)
    data.frame(username = username,
               fullname = as.character(u$fullname %||% ""),
               email = as.character(u$email %||% ""),
               groups = paste(membership[[username]] %||% character(), collapse = ";"),
               contact = contact_email(username),
               stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) {
    return(data.frame(username = character(), fullname = character(),
                      email = character(), groups = character(),
                      contact = character(), .row = integer(),
                      stringsAsFactors = FALSE))
  }
  df <- do.call(rbind, rows)
  df$.row <- seq_len(nrow(df)) + 1L
  df
}