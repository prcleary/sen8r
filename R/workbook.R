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
    list(sheet = "Laboratory", entity = "laboratory", mode = "write"),
    list(sheet = "LabContacts", entity = "labcontact", mode = "write",
         drop = "departments"),
    list(sheet = "LabUsers", entity = "labuser", mode = "user"),
    list(sheet = "Departments", entity = "department", mode = "write"),
    list(sheet = "LabContactDepartments", entity = "labcontact", mode = "write",
         only = c("email_address", "departments")),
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
    list(sheet = "Calculations", entity = "calculation", mode = "write"),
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
    list(sheet = "Symptoms", entity = "symptom", mode = "write")
  )
}

address_part_names <- function(prefix) {
  paste(prefix, c("address", "city", "district", "state", "zip", "country"), sep = "_")
}

# Workbook columns for a sheet, expanding address fields into their parts.
sheet_columns <- function(spec) {
  if (identical(spec$mode, "user")) {
    return(c("username", "fullname", "email", "groups", "contact"))
  }
  entity <- senaite_entity(spec$entity)
  fields <- entity$fields
  if (!is.null(spec$only)) fields <- Filter(function(f) f$column %in% spec$only, fields)
  if (!is.null(spec$drop)) fields <- Filter(function(f) !f$column %in% spec$drop, fields)
  cols <- character()
  for (f in fields) {
    if (identical(f$kind, "address")) cols <- c(cols, address_part_names(f$column))
    else cols <- c(cols, f$column)
  }
  cols
}

# Required columns for a sheet (for marking and checking).
sheet_required <- function(spec) {
  if (identical(spec$mode, "user")) return(c("username", "fullname", "email"))
  entity <- senaite_entity(spec$entity)
  fields <- entity$fields
  if (!is.null(spec$only)) fields <- Filter(function(f) f$column %in% spec$only, fields)
  if (!is.null(spec$drop)) fields <- Filter(function(f) !f$column %in% spec$drop, fields)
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
      "Sheets are imported in creation order: Laboratory, LabContacts, LabUsers, Departments, LabContactDepartments.",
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
#' @param path File path to write the .xlsx template to.
#' @returns Invisibly, the path.
#' @export
senaite_write_template <- function(path) {
  wb <- build_template_wb()
  openxlsx2::wb_save(wb, path)
  invisible(path)
}

#' Read a setup workbook, keeping every column as text
#'
#' @param path Path to the .xlsx workbook.
#' @returns A named list of data.frames (one per metadata sheet), each with a
#'   `.row` column giving the Excel row number. README and _meta are skipped.
#' @export
senaite_read_workbook <- function(path) {
  wb <- openxlsx2::wb_load(path)
  out <- list()
  for (sn in wb$sheet_names) {
    if (sn %in% c("README", "_meta")) next
    df <- openxlsx2::read_xlsx(path, sheet = sn, detect_dates = FALSE)
    df <- as.data.frame(lapply(df, function(x) trimws(as.character(x))),
                        stringsAsFactors = FALSE)
    df$.row <- seq_len(nrow(df)) + 1L
    out[[sn]] <- df
  }
  out
}

#' Check a setup workbook offline
#'
#' Validates required values, unknown columns, duplicate natural keys and
#' cross-sheet references without contacting the instance.
#'
#' @param wb A workbook as returned by `senaite_read_workbook()`, or a path.
#' @returns A data.table of issues (sheet, row, column, issue). Zero rows means
#'   the workbook is ready.
#' @export
senaite_check_workbook <- function(wb) {
  if (is.character(wb)) wb <- senaite_read_workbook(wb)
  issues <- list()
  add <- function(sheet, row, column, issue) {
    issues[[length(issues) + 1L]] <<- data.frame(sheet = sheet,
      row = as.integer(row), column = column, issue = issue, stringsAsFactors = FALSE)
  }
  blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))

  for (spec in workbook_sheets()) {
    sn <- spec$sheet
    if (is.null(wb[[sn]])) next
    df <- wb[[sn]]
    cols <- sheet_columns(spec)
    req <- sheet_required(spec)
    unknown <- setdiff(setdiff(names(df), ".row"), cols)
    for (u in unknown) add(sn, NA, u, "Unknown column")
    for (i in seq_len(nrow(df))) {
      for (r in req) {
        if (r %in% names(df) && isTRUE(blank(df[[r]][i]))) {
          add(sn, df$.row[i], r, "Missing required value")
        }
      }
    }
    # Duplicate natural keys within the sheet.
    if (!identical(spec$mode, "user")) {
      entity <- senaite_entity(spec$entity)
      key <- entity$key
      if (!is.na(key) && key %in% names(df)) {
        k <- df[[key]]
        dups <- duplicated(k) & !blank(k)
        for (i in which(dups)) add(sn, df$.row[i], key, "Duplicate natural key")
      }
    }
  }

  # Cross-sheet references: department manager and LabContactDepartments email
  # must exist among the LabContacts emails.
  emails <- if (!is.null(wb$LabContacts)) wb$LabContacts$email_address else character()
  emails <- emails[!blank(emails)]
  if (!is.null(wb$Departments)) {
    for (i in seq_len(nrow(wb$Departments))) {
      m <- wb$Departments$manager[i]
      if (!blank(m) && !(m %in% emails)) {
        add("Departments", wb$Departments$.row[i], "manager",
            "Manager email not found in LabContacts")
      }
    }
  }
  if (!is.null(wb$LabContactDepartments)) {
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
#' verifying each by reading it back. A live run stops at the first failure;
#' re-running resumes where it stopped (unchanged rows are skipped).
#'
#' @param wb A workbook from `senaite_read_workbook()`, or a path.
#' @param sheets Optional character vector of sheet names to import.
#' @param if_exists `"update"` (default), `"skip"` or `"error"`.
#' @param dry_run If `TRUE` (default), plan without writing.
#' @param profile Connection profile.
#' @param run_log Optional CSV path to write a per-row run log with UIDs.
#' @returns A data.table with one row per input row: sheet, row, action, uid,
#'   message.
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

  # In a dry run nothing is written, so references to objects created earlier
  # in the same workbook are resolved against their planned rows instead. This
  # is populated for every sheet up front (the user step also resolves refs).
  if (dry_run) {
    clear_ref_fallback()
    for (spec in specs) {
      if (identical(spec$mode, "user")) next
      entity <- senaite_entity(spec$entity)
      df <- wb[[spec$sheet]]
      if (is.null(df) || !nrow(df)) next
      recs <- lapply(seq_len(nrow(df)), function(i) {
        rec <- list(uid = paste0("planned:", i))
        for (f in entity$fields) {
          if (f$column %in% names(df)) rec[[f$read]] <- df[[f$column]][i]
        }
        rec
      })
      # Skip rows that already match a real object, so a planned record never
      # duplicates an existing one (which would look ambiguous).
      real <- tryCatch(cached_records(entity$type, profile), error = function(e) list())
      if (length(real)) {
        key_field <- if (!is.na(entity$key)) field_by_column(entity, entity$key) else NULL
        if (!is.null(key_field)) {
          keep <- vapply(recs, function(r) {
            !any(vapply(real, function(x)
              same_text(x[[key_field$read]] %||% "", r[[key_field$read]] %||% ""),
              logical(1)))
          }, logical(1))
          recs <- recs[keep]
        }
      }
      if (length(recs)) set_ref_fallback(entity$type, recs)
    }
  }

  rows <- list()
  for (spec in specs) {
    sn <- spec$sheet
    df <- wb[[sn]]
    if (is.null(df) || !nrow(df)) next
    for (i in seq_len(nrow(df))) {
      row <- df[i, , drop = FALSE]
      values <- as.list(row[setdiff(names(row), ".row")])
      res <- tryCatch({
        if (identical(spec$mode, "user")) {
          groups <- trimws(strsplit(values$groups %||% "LabClerks", ";", fixed = TRUE)[[1L]])
          u <- senaite_create_lab_user(values$username, values$fullname, values$email,
                                       groups = groups, contact = values$contact,
                                       profile = profile, dry_run = dry_run)
          list(action = if (dry_run) "plan" else "created", uid = u$username)
        } else {
          senaite_create(spec$entity, values, profile = profile,
                         dry_run = dry_run, if_exists = if_exists)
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
      }
    }
  }
  report <- if (length(rows)) data.table::as.data.table(do.call(rbind, rows)) else
    data.table::data.table(sheet = character(), row = integer(), action = character(),
                           uid = character(), message = character())
  if (!is.null(run_log)) utils::write.csv(report, run_log, row.names = FALSE)
  report
}

# Reverse-resolve a UID to a readable value on the target entity.
uid_to_readable <- function(uid, to, match, profile) {
  target <- senaite_entity(to)
  match_field <- field_by_column(target, match)
  records <- cached_records(to, profile)
  hit <- Filter(function(r) identical(r$uid, uid), records)
  if (!length(hit)) return(NA_character_)
  as.character(hit[[1L]][[match_field$read]] %||% NA_character_)
}

# Map instance records onto a sheet's columns (read keys -> workbook columns).
records_to_sheet <- function(records, spec, profile) {
  entity <- senaite_entity(spec$entity)
  fields <- entity$fields
  if (!is.null(spec$only)) fields <- Filter(function(f) f$column %in% spec$only, fields)
  if (!is.null(spec$drop)) fields <- Filter(function(f) !f$column %in% spec$drop, fields)
  cols <- sheet_columns(spec)
  out <- data.frame(matrix("", nrow = length(records), ncol = length(cols)),
                    stringsAsFactors = FALSE)
  names(out) <- cols
  for (i in seq_along(records)) {
    r <- records[[i]]
    for (f in fields) {
      if (identical(f$kind, "address")) {
        addr <- r[[f$read]]
        if (is.list(addr)) {
          for (p in c("address", "city", "district", "state", "zip", "country")) {
            out[i, paste(f$column, p, sep = "_")] <- addr[[p]] %||% ""
          }
        }
      } else if (identical(f$kind, "ref")) {
        got <- r[[f$read]]
        uid <- if (is.list(got)) got$uid else got
        out[i, f$column] <- if (is.null(uid)) "" else uid_to_readable(uid, f$to, f$match, profile)
      } else if (identical(f$kind, "refs")) {
        got <- r[[f$read]]
        uids <- if (is.list(got)) vapply(got, function(x) if (is.list(x)) x$uid else x, character(1)) else got
        vals <- vapply(uids, function(u) uid_to_readable(u, f$to, f$match, profile), character(1))
        out[i, f$column] <- paste(vals[!is.na(vals)], collapse = ";")
      } else {
        v <- r[[f$read]]
        out[i, f$column] <- if (is.null(v)) "" else as.character(v)
      }
    }
  }
  out
}

#' Export an instance's setup to the workbook format
#'
#' Reads the instance's metadata into the same workbook format, so a
#' configuration can be backed up or copied between instances. Lab users are not
#' exported (their passwords cannot be read back).
#'
#' @param path File path to write the .xlsx workbook to.
#' @param profile Connection profile.
#' @returns Invisibly, the path.
#' @export
senaite_export_setup <- function(path, profile = senaite_default_profile()) {
  wb <- openxlsx2::wb_workbook()
  for (spec in workbook_sheets()) {
    if (identical(spec$mode, "user")) next
    entity <- senaite_entity(spec$entity)
    records <- senaite_get(entity$type, complete = TRUE, profile = profile, verbose = FALSE)
    df <- records_to_sheet(records, spec, profile)
    wb$add_worksheet(spec$sheet)
    wb$add_data(spec$sheet, df)
  }
  openxlsx2::wb_save(wb, path)
  invisible(path)
}