# AMR outputs: the AST long table (sample x organism x antibiotic) and the
# isolate line list for WHONET/BacLink. Everything is parsed from the AST
# analyses SENAITE creates, whose interim fields hold one entry per antibiotic.
#
# AST analysis keywords (senaite.ast):
#   senaite_ast_identification      the identified organisms (multiselect)
#   senaite_ast_breakpoint          chosen breakpoints table per antibiotic
#   senaite_ast_zone                zone diameter (mm) per antibiotic
#   senaite_ast_mic                 MIC value per antibiotic
#   senaite_ast_potency             disk content (ug) per antibiotic
#   senaite_ast_resistance          S/I/R category per antibiotic
#   senaite_ast_report              selective reporting (Y/N) per antibiotic
#   senaite_ast_report_extrapolated selective reporting of extrapolated ones

ast_keywords <- function() {
  c(identification = "senaite_ast_identification",
    breakpoint = "senaite_ast_breakpoint",
    zone = "senaite_ast_zone",
    mic = "senaite_ast_mic",
    potency = "senaite_ast_potency",
    resistance = "senaite_ast_resistance",
    report = "senaite_ast_report",
    report_extrapolated = "senaite_ast_report_extrapolated")
}

# Map a keyword to the long-table field it fills.
ast_field_of <- function(keyword) {
  k <- names(ast_keywords())[match(keyword, ast_keywords())]
  switch(k,
    breakpoint = "breakpoints_table_uid",
    zone = "zone",
    mic = "mic",
    potency = "disk_content",
    resistance = "category_raw",
    report = "reportable_raw",
    report_extrapolated = "extrapolated_raw",
    NA_character_)
}

# Decode a choice index ("1") with its choices ("0:|1:S|2:I|3:R").
decode_choice <- function(value, choices) {
  if (is.null(choices) || !nzchar(choices)) return(value)
  pairs <- strsplit(choices, "|", fixed = TRUE)[[1L]]
  codes <- sub(":.*$", "", pairs)
  labels <- sub("^[^:]*:", "", pairs)
  hit <- match(as.character(value), codes)
  if (is.na(hit)) value else labels[hit]
}

# Short title of an analysis (the organism for AST analyses).
analysis_organism <- function(a) {
  as.character(a$getShortTitle %||% a$ShortTitle %||% "")
}

#' Extract AST results
#'
#' Returns one row per sample, organism and antibiotic from SENAITE's AST
#' analyses: the S/I/R category, MIC, zone diameter, disk content, breakpoints
#' table, and whether the result is reportable or extrapolated.
#'
#' @param profile Connection profile.
#' @details
#' Each AST analysis contributes one row per organism and antibiotic. The
#' S/I/R category is decoded from the result option index, and MIC, zone
#' diameter and disk content are kept as recorded. `reportable` and
#' `extrapolated` preserve SENAITE's `Y`/`N` flags, and the breakpoints table is
#' named so a result can be traced back to its rule set. With `join = TRUE` the
#' sample, client and patient fields are added.
#'
#' @param join If `TRUE` (default), add the sample's id, type, sampling date,
#'   client and patient fields.
#' @param page_size Page size for paging requests.
#' @returns A data.table with `sample_uid`, `organism`, `antibiotic_uid` and
#'   `antibiotic` first.
#' @examples
#' \dontrun{
#' library(data.table)
#' ast <- senaite_extract_ast(profile = "lab")
#' # Ampicillin results for each organism.
#' ast[antibiotic == "AMP", .N, by = .(organism, category)]
#' # Reportable results only, by antibiotic.
#' ast[reportable == "Y", .(samples = uniqueN(sample_uid)), by = antibiotic]
#' }
#' @export
senaite_extract_ast <- function(profile = senaite_default_profile(),
                                join = TRUE, page_size = 100) {
  senaite_require_addon("astpanel", profile)
  records <- senaite_get("analysis", query = list(getPointOfCapture = "ast"),
                         complete = TRUE, page_size = page_size,
                         profile = profile, verbose = FALSE)
  records <- Filter(function(a) {
    grepl("^senaite_ast_", as.character(a$getKeyword %||% ""))
  }, records)

  # One long row per analysis x antibiotic, then reshape to one row per
  # sample/organism/antibiotic.
  long <- lapply(records, function(a) {
    keyword <- as.character(a$getKeyword)
    field <- ast_field_of(keyword)
    interims <- a$InterimFields %||% list()
    if (is.na(field) || !length(interims)) return(NULL)
    data.table::rbindlist(lapply(interims, function(it) {
      value <- it$value
      if (is.null(value) || !length(value)) value <- NA_character_
      data.table::data.table(
        sample_uid = as.character(a$parent_uid %||% ""),
        sample_id = as.character(a$getRequestID %||% ""),
        organism = analysis_organism(a),
        keyword = keyword,
        antibiotic_uid = as.character(it$uid %||% ""),
        antibiotic = as.character(it$keyword %||% ""),
        antibiotic_title = as.character(it$full_title %||% ""),
        field = field,
        value = as.character(value)[1L],
        choices = as.character(it$choices %||% "")[1L],
        primary = as.character(it$primary %||% "")[1L]
      )
    }))
  })
  long <- data.table::rbindlist(Filter(Negate(is.null), long), fill = TRUE)
  if (!nrow(long)) {
    return(data.table::data.table(
      sample_uid = character(), organism = character(),
      antibiotic_uid = character(), antibiotic = character()))
  }
  # Category is a choice index; keep its label before reshaping.
  long[field == "category_raw",
       value := vapply(seq_len(.N), function(i) decode_choice(value[i], choices[i]),
                       character(1))]
  long[field == "reportable_raw", value := ifelse(value == "1", "TRUE",
                                                 ifelse(value == "2", "FALSE", NA))]
  long[field == "extrapolated_raw", value := "TRUE"]
  wide <- data.table::dcast(
    long, sample_uid + sample_id + organism + antibiotic_uid + antibiotic +
      antibiotic_title ~ field,
    value.var = "value",
    fun.aggregate = function(x) {
      x <- x[!is.na(x) & nzchar(x)]
      if (length(x)) x[1L] else NA_character_
    },
    fill = NA_character_)
  data.table::setnames(wide, c("category_raw", "reportable_raw", "extrapolated_raw"),
                       c("category", "reportable", "extrapolated"),
                       skip_absent = TRUE)
  for (col in c("breakpoints_table_uid", "zone", "mic", "disk_content",
                "reportable", "extrapolated")) {
    if (!col %in% names(wide)) wide[, (col) := NA_character_]
  }
  # Extrapolated antibiotics carry their representative antibiotic.
  prim <- long[field == "extrapolated_raw" & nzchar(primary),
               .(antibiotic_uid, primary_antibiotic_uid = primary)]
  prim <- prim[!duplicated(antibiotic_uid)]
  wide <- merge(wide, prim, by = "antibiotic_uid", all.x = TRUE, sort = FALSE)
  wide[, extrapolated := !is.na(extrapolated)]
  wide[, reportable := as.logical(reportable)]

  # Breakpoints table titles.
  tables <- tryCatch(cached_records("breakpointstable", profile),
                     error = function(e) list())
  titles <- vapply(tables, function(t) as.character(t$title %||% ""), character(1))
  uids <- vapply(tables, function(t) as.character(t$uid %||% ""), character(1))
  wide[, breakpoints_table := titles[match(breakpoints_table_uid, uids)]]

  if (isTRUE(join)) {
    samples <- senaite_extract_samples(profile = profile, page_size = page_size)
    keep <- intersect(c("sample_uid", "sample_type_title", "date_sampled",
                        "client_title", "patient_full_name", "patient_mrn"),
                      names(samples))
    wide <- merge(wide, samples[, keep, with = FALSE], by = "sample_uid",
                  all.x = TRUE, sort = FALSE)
  }
  # MIC and zone values can carry an operator ("<=2"): keep them as text.
  wide[, disk_content := as.numeric(disk_content)]
  order_columns(wide, c("sample_uid", "sample_id", "sample_type_title",
                        "date_sampled", "client_title", "patient_full_name",
                        "patient_mrn", "organism", "antibiotic_uid",
                        "antibiotic", "antibiotic_title", "category", "mic",
                        "zone", "disk_content", "breakpoints_table_uid",
                        "breakpoints_table", "reportable", "extrapolated",
                        "primary_antibiotic_uid"))
}

# The actual column name matching `name` case-insensitively (the admission
# date field's spelling is not settled yet: DateOfHospitalisation).
match_field_name <- function(names, name) {
  hit <- match(tolower(name), tolower(names))
  if (is.na(hit)) NULL else names[hit]
}

# Column name for one antibiotic in the isolate line list.
isolate_antibiotic_code <- function(abbreviation, mapping) {
  if (is.null(mapping) || !nrow(mapping)) return(abbreviation)
  hit <- which(as.character(mapping$abbreviation) == abbreviation)
  if (!length(hit)) return(abbreviation)
  code <- as.character(mapping$code[hit[1L]])
  if (is.na(code) || !nzchar(code)) abbreviation else code
}

#' Extract an isolate line list
#'
#' Returns one row per sample and organism, in a layout for WHONET's BacLink
#' import: patient (laboratory, id, sex, birthdate, age), admission and
#' location, specimen (number, date, type), organism, and one S/I/R column per
#' antibiotic (plus MIC and zone diameter columns when recorded). Built from
#' [senaite_extract_ast()].
#'
#' @param profile Connection profile.
#' @details
#' The isolate table is built from [senaite_extract_ast()]: one row per sample
#' and organism, with the patient, specimen and organism fields and one S/I/R
#' column per antibiotic. Column names come from the antibiotic abbreviation,
#' or from `mapping` when supplied; a MIC and zone column follow when recorded.
#' `origin` classifies the admission date against the specimen date as
#' hospital, community or unknown. `pseudonymise` replaces the patient id with
#' a keyed hash, so the same key links records without exposing the MRN.
#'
#' @param admission_field Optional name of a sample field holding the admission
#'   date (the planned senaite.starter field is `DateOfHospitalisation`). The
#'   name is matched case-insensitively. When given, its value is exported as
#'   `admission_date`.
#' @param mapping Optional data.frame with `abbreviation` and `code` columns
#'   (e.g. WHONET codes) to name the antibiotic columns; a `disk_content`
#'   column overrides the recorded disk content in the column name.
#' @param pseudonymise If `TRUE`, replace the patient id with a keyed hash.
#' @param hash_key Secret key for the hash (required when `pseudonymise`).
#' @param origin If `TRUE`, add a GLASS-style `origin` column (hospital,
#'   community or unknown) from the admission date.
#' @param page_size Page size for paging requests.
#' @returns A data.table in isolate order.
#' @examples
#' \dontrun{
#' library(data.table)
#' isolates <- senaite_extract_isolates(
#'   profile = "lab",
#'   admission_field = "DateOfHospitalisation",  # senaite.starter field
#'   origin = TRUE                               # GLASS hospital/community
#' )
#' isolates[, .(sample_id, organism, origin)]
#' # The per-antibiotic S/I/R columns.
#' names(isolates)[grepl("_ND|_NM", names(isolates))]
#' # A keyed pseudonym instead of the patient id, for sharing.
#' senaite_extract_isolates(profile = "lab", pseudonymise = TRUE,
#'                          hash_key = Sys.getenv("SEN8R_HASH_KEY"))
#' }
#' @export
senaite_extract_isolates <- function(profile = senaite_default_profile(),
                                     admission_field = NULL,
                                     mapping = NULL,
                                     pseudonymise = FALSE, hash_key = NULL,
                                     origin = FALSE, page_size = 100) {
  if (isTRUE(pseudonymise)) {
    if (is.null(hash_key) || !nzchar(hash_key)) {
      stop("`hash_key` is required when `pseudonymise = TRUE`.", call. = FALSE)
    }
    if (!requireNamespace("digest", quietly = TRUE)) {
      stop("Pseudonymising needs the digest package.", call. = FALSE)
    }
  }
  ast <- senaite_extract_ast(profile = profile, join = TRUE, page_size = page_size)
  out_columns <- c("laboratory", "patient_id", "sex", "birthdate", "age_years",
                   "admission_date", "location", "specimen_number",
                   "specimen_date", "specimen_type", "organism")
  if (!nrow(ast)) {
    return(data.table::as.data.table(setNames(
      replicate(length(out_columns), character(), simplify = FALSE), out_columns)))
  }
  iso <- ast[, .(sample_uid, specimen_number = sample_id,
                 specimen_date = date_sampled, specimen_type = sample_type_title,
                 client = client_title, patient_name = patient_full_name,
                 patient_mrn, organism)]
  iso <- unique(iso, by = c("sample_uid", "organism"))

  patients <- senaite_extract_patients(profile = profile, page_size = page_size)
  patients <- data.table::copy(
    patients[!duplicated(patients$mrn) & !is.na(patients$mrn),
             c("mrn", "sex", "birthdate"), with = FALSE])
  iso <- merge(iso, patients, by.x = "patient_mrn", by.y = "mrn",
               all.x = TRUE, sort = FALSE)

  samples <- senaite_extract_samples(profile = profile, page_size = page_size)
  if (!is.null(admission_field)) {
    col <- match_field_name(names(samples), admission_field)
    if (is.null(col)) {
      full <- senaite_get("analysisrequest", complete = TRUE, profile = profile,
                          verbose = FALSE)
      adm <- vapply(full, function(s) {
        name <- match_field_name(names(s), admission_field)
        v <- if (is.null(name)) NULL else s[[name]]
        if (is.null(v) || !length(v)) NA_character_ else as.character(v)[1L]
      }, character(1))
      lookup <- data.table::data.table(
        sample_uid = vapply(full, function(s) as.character(s$uid %||% ""), character(1)),
        admission_date = adm)
      samples <- merge(samples, lookup, by = "sample_uid", all.x = TRUE, sort = FALSE)
    } else if (!identical(col, "admission_date")) {
      data.table::setnames(samples, col, "admission_date")
    }
  }
  iso <- merge(iso, samples[, intersect(c("sample_uid", "sample_point_title",
                                         "admission_date"), names(samples)),
                            with = FALSE],
               by = "sample_uid", all.x = TRUE, sort = FALSE)
  if (!"admission_date" %in% names(iso)) iso[, admission_date := NA_character_]
  iso[, admission_date := as.POSIXct(admission_date)]
  iso[, location := ifelse(!is.na(sample_point_title) & nzchar(sample_point_title),
                           sample_point_title, client)]
  iso[, sample_point_title := NULL]
  iso[, client := NULL]

  lab <- tryCatch(senaite_get("laboratory", complete = TRUE, profile = profile,
                              verbose = FALSE),
                  error = function(e) list())
  lab_name <- if (length(lab)) {
    as.character(lab[[1]]$Name %||% lab[[1]]$title %||% NA_character_)
  } else NA_character_
  iso[, laboratory := lab_name]
  iso[, patient_id := if (isTRUE(pseudonymise)) {
    vapply(patient_mrn, function(x) {
      if (is.na(x)) return(NA_character_)
      substr(digest::digest(paste0(hash_key, x), algo = "sha256",
                            serialize = FALSE), 1L, 12L)
    }, character(1))
  } else as.character(patient_mrn)]
  iso[, age_years := as.integer(floor(as.numeric(difftime(
    as.POSIXct(specimen_date), as.POSIXct(birthdate), units = "days")) / 365.25))]

  if (isTRUE(origin)) {
    adm <- as.POSIXct(iso$admission_date)
    sampled <- as.POSIXct(iso$specimen_date)
    iso[, origin := ifelse(is.na(adm), "unknown",
                           ifelse(as.numeric(difftime(sampled, adm, units = "days")) > 2,
                                  "hospital", "community"))]
  }

  # One S/I/R column per antibiotic (plus MIC/zone when recorded).
  keys <- paste(iso$sample_uid, iso$organism, sep = "\r")
  for (ab in unique(ast$antibiotic)) {
    sub <- ast[antibiotic == ab]
    code <- isolate_antibiotic_code(ab, mapping)
    disk <- sub$disk_content[!is.na(sub$disk_content)]
    if (!is.null(mapping) && "disk_content" %in% names(mapping)) {
      hit <- which(as.character(mapping$abbreviation) == ab)
      if (length(hit) && !is.na(mapping$disk_content[hit[1L]])) {
        disk <- as.numeric(mapping$disk_content[hit[1L]])
      }
    }
    has_mic <- any(!is.na(sub$mic))
    has_zone <- any(!is.na(sub$zone))
    sir_col <- if (length(disk)) paste0(code, "_ND", disk)
               else if (has_mic) paste0(code, "_NM") else code
    sub_keys <- paste(sub$sample_uid, sub$organism, sep = "\r")
    idx <- match(keys, sub_keys)
    iso[, (sir_col) := sub$category[idx]]
    if (has_mic) iso[, (paste0(code, "_MIC")) := sub$mic[idx]]
    if (has_zone) iso[, (paste0(code, "_ZD")) := sub$zone[idx]]
  }

  iso[, patient_name := NULL]
  order_columns(iso, c(out_columns, "patient_mrn"))
}
