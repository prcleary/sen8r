# Extraction: analysis-ready data.tables from the API, and the daily refresh
# that writes them to Parquet. Agnostic to the metadata: the column maps below
# are the only place that knows SENAITE's field names.
#
# Catalog metadata is read by default (no `complete=yes`): the API answers from
# catalog indexes without loading each object. Full records are read only where
# a column needs them (patients) or when the caller asks for them.

# API key -> stable output column, per extracted table. The maps must be
# injective; a renamed column keeps its position.
sample_renames <- function() {
  c(
    uid = "sample_uid", id = "sample_id", title = "sample_title",
    getClientUID = "client_uid", getClientTitle = "client_title",
    getClientID = "client_id", getContactUID = "contact_uid",
    getSampleTypeUID = "sample_type_uid",
    getSampleTypeTitle = "sample_type_title",
    getSamplePointTitle = "sample_point_title",
    getPatientFullName = "patient_full_name",
    getMedicalRecordNumberValue = "patient_mrn",
    getCNIC = "patient_cnic", getDistrict = "district",
    getProvince = "province",
    getDateSampled = "date_sampled", getDateReceived = "date_received",
    getDateVerified = "date_verified", getDatePublished = "date_published",
    getDueDate = "due_date", getSamplingDate = "sampling_date",
    getTemplateTitle = "template_title", getProfilesTitleStr = "profiles",
    getBatchID = "batch_id", getClientSampleID = "client_sample_id",
    getProgress = "progress", getHazardous = "hazardous",
    isMedicalRecordTemporary = "mrn_temporary"
  )
}

result_renames <- function() {
  c(
    uid = "analysis_uid", parent_uid = "sample_uid",
    getRequestID = "sample_id", getKeyword = "keyword",
    getServiceUID = "service_uid", getResult = "result",
    getResultOptions = "result_options", getUnit = "unit",
    getResultCaptureDate = "result_captured",
    getSubmittedBy = "submitted_by", getVerificators = "verificators",
    getRetestOfUID = "retest_of", getRemarks = "remarks",
    review_state = "review_state", title = "analysis_title",
    getClientTitle = "client_title", getSampleTypeUID = "sample_type_uid",
    getDateSampled = "date_sampled", getDateReceived = "date_received",
    getDueDate = "due_date", getMethodTitle = "method_title"
  )
}

patient_renames <- function() {
  c(
    uid = "patient_uid", id = "patient_id", mrn = "mrn", title = "full_name",
    firstname = "first_name", middlename = "middle_name",
    lastname = "last_name", sex = "sex", gender = "gender",
    birthdate = "birthdate", marital_status = "marital_status",
    email = "email", phone = "phone", cnic = "cnic"
  )
}

# Columns dropped from every extract: large, instance-internal or sensitive.
extract_drop <- function() {
  c("allowedRolesAndUsers", "tags", "effective", "api_url", "parent_url")
}

# Empty strings become NA before flattening, so a whole column of ISO dates
# still parses to POSIXct when some records have an empty value.
empty_to_na <- function(records) {
  rapply(records, function(x) {
    if (is.character(x) && !is.na(x) && !nzchar(trimws(x))) NA_character_ else x
  }, classes = "character", how = "replace")
}

# Rename known API keys, keeping every other column.
rename_columns <- function(dt, map) {
  old <- intersect(names(dt), names(map))
  data.table::setnames(dt, old = old, new = unname(map[old]), skip_absent = TRUE)
  dt
}

# Add missing expected columns as NA so the table's shape is stable.
ensure_columns <- function(dt, columns) {
  for (col in setdiff(columns, names(dt))) {
    data.table::set(dt, j = col, value = rep(NA, nrow(dt)))
  }
  dt
}

# Move the expected columns first, keep the rest (custom fields) after them.
order_columns <- function(dt, columns) {
  front <- intersect(columns, names(dt))
  data.table::setcolorder(dt, c(front, setdiff(names(dt), front)))
  dt
}

# One string per list-column value: a scalar stays itself, anything else is
# JSON text (Parquet-friendly, lossless enough to read back).
list_columns_to_text <- function(dt) {
  for (col in names(dt)) {
    v <- dt[[col]]
    if (!is.list(v)) next
    text <- vapply(v, function(x) {
      if (is.null(x)) return(NA_character_)
      if (is.atomic(x) && length(x) == 1L) return(as.character(x))
      as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))
    }, character(1))
    data.table::set(dt, j = col, value = text)
  }
  dt
}

# A lower-bound query for a catalog index. `modified` uses the shorthand
# parameter; other indexes use the documented date-range form.
since_query <- function(index, since) {
  if (is.null(since)) return(list())
  value <- format(as.POSIXct(since), "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  if (identical(index, "modified")) return(list(modified_since = value))
  out <- list(value, "min")
  names(out) <- c(paste0(index, ".query:record:date"),
                  paste0(index, ".range:record"))
  out
}

#' Extract samples
#'
#' Returns one row per sample (AnalysisRequest) from catalog metadata: ids,
#' client, sample type, patient, dates, review state, plus any custom metadata
#' column the instance has. Columns are renamed to stable snake_case names;
#' array values become JSON text.
#'
#' @param profile Connection profile.
#' @param since Optional lower bound; only samples modified at or after this
#'   time are returned (uses the sample `modified` index).
#' @param complete If `TRUE`, read full records instead of catalog metadata
#'   (slower; includes fields that are not indexed).
#' @param page_size Page size for paging requests.
#' @returns A data.table with `sample_uid` first.
#' @examples
#' \dontrun{
#' library(data.table)
#' samples <- senaite_extract_samples(profile = "lab")
#' samples[, .(sample_id, client_title, sample_type_title, date_received)]
#' # Only verified samples received this year.
#' samples[review_state == "verified" &
#'           date_received >= as.Date("2026-01-01")]
#' # Custom metadata fields become columns automatically.
#' names(samples)
#' }
#' @export
senaite_extract_samples <- function(profile = senaite_default_profile(),
                                    since = NULL, complete = FALSE,
                                    page_size = 100) {
  records <- senaite_get("analysisrequest", query = since_query("modified", since),
                         complete = complete, page_size = page_size,
                         profile = profile, verbose = FALSE)
  dt <- senaite_flatten(empty_to_na(records))
  dt <- rename_columns(dt, sample_renames())
  dt <- dt[, setdiff(names(dt), extract_drop()), with = FALSE]
  dt <- list_columns_to_text(dt)
  dt <- ensure_columns(dt, unname(sample_renames()))
  order_columns(dt, unname(sample_renames()))
}

# Decode results whose option set is known: group rows by their option set and
# decode each group once. Only JSON-coded values are decoded (a quoted string or
# an array); plain results such as "positive" or a bare number are left as-is.
decode_results <- function(result, options) {
  if (!length(result)) return(character())
  keys <- vapply(options, function(o) {
    if (is.null(o) || !length(o)) return("")
    paste(vapply(o, function(x) {
      paste(x$ResultValue %||% "", x$ResultText %||% "", sep = "\t")
    }, character(1)), collapse = "\n")
  }, character(1))
  out <- as.character(result)
  coded <- !is.na(out) & grepl("^\\s*[\\[\"]", out)
  for (key in unique(keys[nzchar(keys)])) {
    idx <- which(keys == key & coded)
    if (!length(idx)) next
    opts <- options[[idx[1L]]]
    if (is.character(opts)) opts <- jsonlite::fromJSON(opts, simplifyVector = FALSE)
    out[idx] <- senaite_decode_results(out[idx], opts)
  }
  out
}

#' Extract results
#'
#' Returns one row per analysis, joined to its sample and patient fields by
#' UID (sample) and MRN (patient). Coded results are decoded with the
#' analysis's result options. Columns are renamed to stable snake_case names.
#'
#' @param profile Connection profile.
#' @param since Optional lower bound; only analyses with a result capture date
#'   at or after this time are returned (an optional, less tested mode: the
#'   analysis catalog has no `modified` index).
#' @param join If `TRUE` (default), add the sample's type, point and patient
#'   fields, and the patient's sex, gender and birthdate.
#' @param page_size Page size for paging requests.
#' @returns A data.table with `analysis_uid` and `sample_uid` first.
#' @examples
#' \dontrun{
#' library(data.table)
#' results <- senaite_extract_results(profile = "lab")
#' # Decoded positive results by service and sample type.
#' results[result_text == "Positive", .N, by = .(keyword, sample_type_title)]
#' # Analyses only, without the sample and patient join.
#' senaite_extract_results(profile = "lab", join = FALSE)
#' }
#' @export
senaite_extract_results <- function(profile = senaite_default_profile(),
                                    since = NULL, join = TRUE,
                                    page_size = 100) {
  records <- senaite_get("analysis",
                         query = since_query("getResultCaptureDate", since),
                         page_size = page_size, profile = profile,
                         verbose = FALSE)
  dt <- senaite_flatten(empty_to_na(records))
  dt <- rename_columns(dt, result_renames())
  dt <- dt[, setdiff(names(dt), extract_drop()), with = FALSE]
  # Decode before the option lists become text.
  options <- dt$result_options
  if (!is.null(options) && length(options)) {
    dt[, result_text := decode_results(result, options)]
  } else {
    dt[, result_text := NA_character_]
  }
  dt <- list_columns_to_text(dt)
  dt <- ensure_columns(dt, c(unname(result_renames()), "result_text"))

  if (isTRUE(join)) {
    samples <- senaite_extract_samples(profile = profile, page_size = page_size)
    keep <- c("sample_uid", "sample_type_title", "sample_point_title",
              "patient_full_name", "patient_mrn", "client_uid")
    keep <- intersect(keep, names(samples))
    dt <- merge(dt, samples[, keep, with = FALSE], by = "sample_uid",
                all.x = TRUE, sort = FALSE)
    if (senaite_has_addon("senaite.patient", profile)) {
      patients <- senaite_extract_patients(profile = profile, page_size = page_size)
      patients <- data.table::copy(
        patients[!duplicated(patients$mrn) & !is.na(patients$mrn),
                 c("mrn", "sex", "gender", "birthdate"), with = FALSE])
      data.table::setnames(patients, c("sex", "gender", "birthdate"),
                           c("patient_sex", "patient_gender", "patient_birthdate"))
      dt <- merge(dt, patients, by.x = "patient_mrn", by.y = "mrn",
                  all.x = TRUE, sort = FALSE)
    }
  }
  order_columns(dt, c(unname(result_renames()), "result_text",
                      "patient_sex", "patient_gender", "patient_birthdate"))
}

#' Extract patients
#'
#' Returns one row per patient from full records (the patient table is small):
#' MRN, names, sex, gender, birthdate, contact details and review state. Grid
#' fields (address, identifiers, race) become JSON text.
#'
#' @param profile Connection profile.
#' @param page_size Page size for paging requests.
#' @returns A data.table with `patient_uid` first.
#' @examples
#' \dontrun{
#' library(data.table)
#' patients <- senaite_extract_patients(profile = "lab")
#' patients[, .(mrn, full_name, sex, birthdate, review_state)]
#' patients[sex == "f", .N]
#' }
#' @export
senaite_extract_patients <- function(profile = senaite_default_profile(),
                                     page_size = 100) {
  senaite_require_addon("patient", profile)
  records <- senaite_get("patient", complete = TRUE, page_size = page_size,
                         profile = profile, verbose = FALSE)
  dt <- senaite_flatten(empty_to_na(records))
  dt <- rename_columns(dt, patient_renames())
  dt <- dt[, setdiff(names(dt), extract_drop()), with = FALSE]
  dt <- list_columns_to_text(dt)
  dt <- ensure_columns(dt, unname(patient_renames()))
  order_columns(dt, unname(patient_renames()))
}

# Write a table under a temporary name, then rename it into place, so a failed
# run never leaves a half-written file.
write_table_atomic <- function(dt, path, format) {
  tmp <- paste0(path, ".tmp-", Sys.getpid())
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  if (identical(format, "parquet")) {
    nanoparquet::write_parquet(dt, tmp)
  } else {
    data.table::fwrite(dt, tmp)
  }
  if (!file.rename(tmp, path)) stop("Could not rename ", tmp, " to ", path, call. = FALSE)
  invisible(path)
}

#' Run the daily full refresh
#'
#' Extracts the selected tables and writes one Parquet file per table (CSV when
#' nanoparquet is not installed), each with an `extracted_at` timestamp. Files
#' are written under a temporary name and renamed. Counts and timings are
#' logged, and returned as a data.table.
#'
#' Safe to re-run and overwrite: each run replaces that table's file
#' atomically (a failed extract leaves the previous file in place) and never
#' writes to the instance.
#'
#' @param dir Output directory (created if needed).
#' @param profile Connection profile.
#' @param tables Tables to write: any of `"samples"`, `"results"`,
#'   `"patients"`.
#' @param format `"parquet"` (default when nanoparquet is installed), `"csv"`,
#'   or `NULL` to choose automatically.
#' @param since Optional lower bound passed to the extract functions.
#' @param page_size Page size for paging requests. The default (1000) keeps a
#'   full refresh to a few thousand requests at the largest expected volume.
#' @param verbose If `TRUE`, log each table's count and timing.
#' @returns A data.table with `table`, `rows`, `seconds`, `path` and `format`.
#' @examples
#' \dontrun{
#' # Everything, choosing Parquet or CSV from what is installed.
#' senaite_refresh(dir = "senaite-data", profile = "lab")
#' # A CSV-only subset for a quick look.
#' senaite_refresh(dir = "senaite-data", profile = "lab",
#'                 tables = c("samples", "results"), format = "csv")
#' }
#' @export
senaite_refresh <- function(dir, profile = senaite_default_profile(),
                            tables = c("samples", "results", "patients"),
                            format = NULL, since = NULL, page_size = 1000,
                            verbose = getOption("sen8r.verbose", interactive())) {
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) || !nzchar(dir)) {
    stop("`dir` must be a single directory path.", call. = FALSE)
  }
  tables <- match.arg(tables, several.ok = TRUE,
                      choices = c("samples", "results", "patients"))
  if (is.null(format)) {
    format <- if (requireNamespace("nanoparquet", quietly = TRUE)) "parquet" else "csv"
    if (!identical(format, "parquet") && isTRUE(verbose)) {
      cli::cli_inform("nanoparquet is not installed: writing CSV files.")
    }
  }
  format <- match.arg(format, c("parquet", "csv"))
  if (identical(format, "parquet") && !requireNamespace("nanoparquet", quietly = TRUE)) {
    stop("Writing Parquet needs the nanoparquet package.", call. = FALSE)
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  rows <- list()
  for (table in tables) {
    started <- Sys.time()
    dt <- switch(table,
      samples = senaite_extract_samples(profile = profile, since = since,
                                        page_size = page_size),
      results = senaite_extract_results(profile = profile, since = since,
                                        page_size = page_size),
      patients = senaite_extract_patients(profile = profile,
                                         page_size = page_size))
    dt[, extracted_at := as.POSIXct(Sys.time(), tz = "UTC")]
    path <- file.path(dir, paste0(table, ".", format))
    write_table_atomic(dt, path, format)
    seconds <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    if (isTRUE(verbose)) {
      cli::cli_inform("{table}: {nrow(dt)} rows in {round(seconds, 1)} s -> {path}")
    }
    rows[[length(rows) + 1L]] <- data.frame(
      table = table, rows = nrow(dt), seconds = round(seconds, 2),
      path = path, format = format, stringsAsFactors = FALSE)
  }
  data.table::as.data.table(do.call(rbind, rows))
}
