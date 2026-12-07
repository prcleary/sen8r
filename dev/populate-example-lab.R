# Populate a plausible, GLASS/CLSI-ready "example laboratory" metadata set.
#
# This adds coherent, real-valued metadata on top of the instance (it does not
# delete the Phase 1 spike objects). It is idempotent: objects are matched by
# their natural key and skipped or updated, so it can be re-run safely.
#
# Write methods are the ones verified in Phase 1 (see the developer article):
#   - restapi POST/PATCH for DX types (avoids false-uniqueness errors)
#   - FORM for AnalysisService (JSON create leaves orphans)
#   - JSON for AnalysisSpec / SampleType
#
# Run from the package root:
#   KEYRING_PASSPHRASE=... SEN8R_SPIKE_CONFIRM=1 Rscript dev/populate-example-lab.R

source(file.path("dev", "spikes", "spike-helpers.R"))
auth <- spike_confirm_target(spike_auth())
log <- new.env(parent = emptyenv()); log$rows <- list()
note <- function(step, object, action, detail = "") {
  log$rows[[length(log$rows) + 1L]] <- data.frame(step = step, object = object,
    action = action, detail = detail, stringsAsFactors = FALSE)
  message(sprintf("  %-14s %-38s %s %s", step, object, action, detail))
}

# Look up a record by title (or another field) in a type endpoint.
find_by <- function(endpoint, field, value) {
  col <- spike_http("GET", api_url(endpoint, auth, list(complete = "yes", limit = 5000)), auth)
  items <- col$json$items
  if (is.null(items)) return(NULL)
  hit <- Filter(function(x) identical(as.character(x[[field]]), as.character(value)), items)
  if (length(hit)) hit[[1]] else NULL
}
uid_by_title <- function(endpoint, title) { r <- find_by(endpoint, "title", title); if (is.null(r)) NULL else r$uid }

# Create via restapi only if the title is not already present.
ensure_rest <- function(step, endpoint, folder, portal_type, title, fields) {
  existing <- find_by(endpoint, "title", title)
  if (!is.null(existing)) { note(step, title, "exists"); return(existing$uid) }
  res <- spike_rest_create(auth, folder, c(list(`@type` = portal_type, title = title,
    description = ""), fields))
  uid <- spike_uid(res)
  if (is.null(uid)) { note(step, title, "FAILED", substr(trimws(res$text), 1, 120)); return(NULL) }
  note(step, title, "created")
  uid
}

# 1. Antibiotics: WHONET codes + class assignment ------------------------------
# Match the senaite.abx defaults by title; update abbreviation to the WHONET
# code and assign a class. restapi PATCH avoids the false-uniqueness error.

whonet <- list(
  "Penicillin" = c("PEN", "Penicillins"), "Oxacillin" = c("OXA", "Penicillins"),
  "Ampicillin" = c("AMP", "Penicillins"), "Ampicillin Sulbactam" = c("SAM", "Penicillins"),
  "Piperacillin" = c("PIP", "Penicillins"), "Cefazolin" = c("CZO", "Cephalosporins"),
  "Ceftriaxone" = c("CRO", "Cephalosporins"), "Cefepime" = c("FEP", "Cephalosporins"),
  "Cefuroxime" = c("CXM", "Cephalosporins"), "Cefotaxime" = c("CTX", "Cephalosporins"),
  "Ceftazidime" = c("CAZ", "Cephalosporins"), "Ciprofloxacin" = c("CIP", "Fluoroquinolones"),
  "Levofloxacin" = c("LVX", "Fluoroquinolones"), "Moxifloxacin" = c("MXF", "Fluoroquinolones"),
  "Amikacin" = c("AMK", "Aminoglycosides"), "Gentamicin" = c("GEN", "Aminoglycosides"),
  "Tobramycin" = c("TOB", "Aminoglycosides"), "Aztreonam" = c("ATM", "Monobactams"),
  "Ertapenem" = c("ETP", "Carbapenems"), "Imienem" = c("IPM", "Carbapenems"),
  "Meropenem" = c("MEM", "Carbapenems"), "Azithromycin" = c("AZM", "Macrolides"),
  "Clarithromycin" = c("CLR", "Macrolides"), "Erythromycin" = c("ERY", "Macrolides"),
  "Clindamycin" = c("CLI", "Other"), "Vancomycin" = c("VAN", "Other"),
  "Rifampin" = c("RIF", "Other"), "Linezolid" = c("LZD", "Other"),
  "Tetracycline" = c("TET", "Tetracyclines"), "Trimethoprim" = c("TMP", "Other"))

ab_col <- spike_http("GET", api_url("antibiotic", auth, list(complete = "yes", limit = 5000)), auth)$json$items
for (a in ab_col) {
  title <- a$title
  if (is.null(title) || !title %in% names(whonet)) next
  code <- whonet[[title]][1]; class_title <- whonet[[title]][2]
  class_uid <- uid_by_title("antibioticclass", class_title)
  patch <- list(abbreviation = code)
  if (!is.null(class_uid)) patch$antibiotic_class <- class_uid
  if (identical(title, "Imienem")) patch$title <- "Imipenem"   # fix the default typo
  if (identical(a$abbreviation, code) &&
      is.list(a$antibiotic_class) && identical(a$antibiotic_class$uid, class_uid)) {
    note("antibiotic", title, "already WHONET"); next
  }
  res <- spike_rest_patch(auth, substring(a$url, nchar(auth$base_url) + 2L), patch)
  note("antibiotic", title, if (res$status %in% c(200, 204)) paste("->", code) else "FAILED",
       if (res$status %in% c(200, 204)) class_title else substr(trimws(res$text), 1, 90))
}

# 2. Microorganism categories + GLASS priority organisms -----------------------

mo_categories <- c("Enterobacterales", "Staphylococci", "Streptococci",
                   "Enterococci", "Non-fermenters", "Other bacteria")
for (cat in mo_categories) {
  ensure_rest("mo-category", "microorganismcategory", "bika_setup/microorganism_categories",
              "MicroorganismCategory", cat, list())
}

# name, gram_stain, shape, category, glass flag
organisms <- list(
  list("Escherichia coli",        "gram-", "rod",                "Enterobacterales", TRUE),
  list("Klebsiella pneumoniae",   "gram-", "rod",                "Enterobacterales", TRUE),
  list("Salmonella enterica",     "gram-", "rod",                "Enterobacterales", TRUE),
  list("Shigella flexneri",       "gram-", "rod",                "Enterobacterales", TRUE),
  list("Staphylococcus aureus",   "gram+", "coccus.staphylococci","Staphylococci",    TRUE),
  list("Streptococcus pneumoniae","gram+", "coccus.diplococci",  "Streptococci",     TRUE),
  list("Streptococcus pyogenes",  "gram+", "coccus.streptococci","Streptococci",     FALSE),
  list("Enterococcus faecium",    "gram+", "coccus",             "Enterococci",      TRUE),
  list("Enterococcus faecalis",   "gram+", "coccus",             "Enterococci",      TRUE),
  list("Acinetobacter baumannii", "gram-", "rod.coccobacilli",   "Non-fermenters",   TRUE),
  list("Pseudomonas aeruginosa",  "gram-", "rod",                "Non-fermenters",   TRUE),
  list("Neisseria gonorrhoeae",   "gram-", "coccus.diplococci",  "Other bacteria",   TRUE),
  list("Haemophilus influenzae",  "gram-", "rod.coccobacilli",   "Other bacteria",   FALSE))
for (o in organisms) {
  cat_uid <- uid_by_title("microorganismcategory", o[[4]])
  ensure_rest("microorganism", "microorganism", "bika_setup/microorganisms",
    "Microorganism", o[[1]], list(gram_stain = o[[2]], shape = o[[3]],
      category = cat_uid, glass = o[[5]], multi_resistant = FALSE))
}

# 3. CLSI M100 breakpoints tables (disk_content populated) ---------------------
# Rows: antibiotic, microorganism, mic_s, mic_r, disk_content, diameter_s, diameter_r.
# Values are CLSI M100 (Enterobacterales / Staphylococcus); floats kept non-integer
# so jsonlite does not emit them as ints (a DX Float rejects an int).

ab_uid <- function(title) uid_by_title("antibiotic", title)
mo_uid <- function(title) uid_by_title("microorganism", title)
# The breakpoints `microorganism` choice is the species vocabulary, which lists
# microorganism CATEGORIES (CLSI breakpoints apply to a group, e.g. Enterobacterales).
mo_cat_uid <- function(title) uid_by_title("microorganismcategory", title)
bp_row <- function(ab, mo_cat, mic_s, mic_r, disk, dia_s, dia_r) {
  list(antibiotic = ab_uid(ab), microorganism = mo_cat_uid(mo_cat),
       mic_s = mic_s, mic_r = mic_r, disk_content = as.integer(disk),
       diameter_s = as.integer(dia_s), diameter_r = as.integer(dia_r))
}

# Real CLSI M100 breakpoints (MIC S<=/R>= in ug/mL; disk S>=/R<= in mm).
entero_rows <- list(
  bp_row("Ampicillin",     "Enterobacterales", 8,    32,   10, 17, 13),
  bp_row("Ceftriaxone",    "Enterobacterales", 1,    4,    30, 23, 19),
  bp_row("Cefotaxime",     "Enterobacterales", 1,    4,    30, 23, 19),
  bp_row("Ceftazidime",    "Enterobacterales", 4,    16,   30, 21, 17),
  bp_row("Cefepime",       "Enterobacterales", 2,    16,   30, 25, 18),
  bp_row("Gentamicin",     "Enterobacterales", 4,    16,   10, 15, 12),
  bp_row("Amikacin",       "Enterobacterales", 16,   64,   30, 17, 14),
  bp_row("Ciprofloxacin",  "Enterobacterales", 0.25, 1,     5, 26, 19),
  bp_row("Meropenem",      "Enterobacterales", 1,    4,    10, 23, 19))
staph_rows <- list(
  bp_row("Oxacillin",      "Staphylococci", 2,   4,  1, 13, 10),
  bp_row("Gentamicin",     "Staphylococci", 4,   16, 10, 15, 12),
  bp_row("Ciprofloxacin",  "Staphylococci", 1,   4,  5, 21, 15),
  bp_row("Erythromycin",   "Staphylococci", 0.5, 8,  15, 23, 13),
  bp_row("Clindamycin",    "Staphylococci", 0.5, 4,  2, 21, 14),
  bp_row("Vancomycin",     "Staphylococci", 2,   16, 0, 0, 0))   # MIC-only, no disk

# jsonlite emits whole numbers without a decimal; Python then parses an int,
# which the DX Float field rejects. Force a decimal on the MIC fields.
force_mic_floats <- function(json) {
  json <- gsub('"mic_s":([0-9]+)(?=[,}])', '"mic_s":\\1.0', json, perl = TRUE)
  gsub('"mic_r":([0-9]+)(?=[,}])', '"mic_r":\\1.0', json, perl = TRUE)
}
upsert_breakpoints <- function(title, rows) {
  existing <- find_by("breakpointstable", "title", title)
  payload <- force_mic_floats(as.character(jsonlite::toJSON(list(breakpoints = rows),
    auto_unbox = TRUE, null = "null", na = "null", digits = NA)))
  if (!is.null(existing)) {
    rel <- substring(existing$url, nchar(auth$base_url) + 2L)
    res <- spike_http("PATCH", rest_url(rel, auth), auth, payload, "raw")
    note("breakpoints", title, if (res$status %in% c(200, 204)) "updated" else "FAILED",
         if (res$status %in% c(200, 204)) paste(length(rows), "rows") else substr(trimws(res$text), 1, 100))
  } else {
    create_json <- force_mic_floats(as.character(jsonlite::toJSON(
      list(`@type` = "BreakpointsTable", title = title, description = "", breakpoints = rows),
      auto_unbox = TRUE, null = "null", na = "null", digits = NA)))
    res <- spike_http("POST", rest_url("bika_setup/astbreakpoints", auth), auth, create_json, "raw")
    note("breakpoints", title, if (!is.null(spike_uid(res))) "created" else "FAILED",
         if (is.null(spike_uid(res))) substr(trimws(res$text), 1, 100) else paste(length(rows), "rows"))
  }
}
upsert_breakpoints("CLSI M100 Enterobacterales", entero_rows)
upsert_breakpoints("CLSI M100 Staphylococcus", staph_rows)

# 4. AST panels linked to breakpoints tables ----------------------------------
#
# restapi's deserializer for the panel's List-of-Choice fields raises
# "unhashable type: 'dict'" for 2+ items. The reliable route is a minimal
# restapi create, then a jsonapi FORM update with :list marshalling.

ensure_panel <- function(title, ab_titles, mo_titles, bt_title) {
  existing <- find_by("astpanel", "title", title)
  uid <- if (!is.null(existing)) existing$uid else {
    res <- spike_rest_create(auth, "bika_setup/astpanels",
      list(`@type` = "ASTPanel", title = title, description = "", method = "diffusion_disk"))
    spike_uid(res)
  }
  if (is.null(uid)) { note("astpanel", title, "FAILED create"); return(NULL) }
  body <- list()
  body <- spike_form_list(body, "antibiotics:list", vapply(ab_titles, ab_uid, character(1)))
  body <- spike_form_list(body, "microorganisms:list", vapply(mo_titles, mo_uid, character(1)))
  res <- spike_update(auth, uid, body, "form")
  # breakpoints_table is a single reference: restapi PATCH handles it cleanly.
  bt_uid <- uid_by_title("breakpointstable", bt_title)
  rel <- substring(spike_read(auth, uid, "astpanel")$url, nchar(auth$base_url) + 2L)
  spike_rest_patch(auth, rel, list(breakpoints_table = bt_uid))
  saved <- spike_read(auth, uid, "astpanel")
  ok <- is.list(saved$antibiotics) && length(saved$antibiotics) == length(ab_titles) &&
        is.list(saved$breakpoints_table)
  note("astpanel", title, if (ok) "linked" else "FAILED link",
       paste0("ab=", length(saved$antibiotics), " mo=", length(saved$microorganisms),
              " bt=", if (is.list(saved$breakpoints_table)) "set" else "none"))
  uid
}

invisible(ensure_panel("Enterobacterales AST panel",
  c("Ampicillin","Ceftriaxone","Cefotaxime","Ceftazidime","Cefepime","Gentamicin",
    "Amikacin","Ciprofloxacin","Meropenem"),
  c("Escherichia coli","Klebsiella pneumoniae"), "CLSI M100 Enterobacterales"))
invisible(ensure_panel("Staphylococcus AST panel",
  c("Oxacillin","Gentamicin","Ciprofloxacin","Erythromycin","Clindamycin","Vancomycin"),
  c("Staphylococcus aureus"), "CLSI M100 Staphylococcus"))

# 5. Core metadata -------------------------------------------------------------

# Lab contact (manager) + Microbiology department.
mgr_uid <- uid_by_title("labcontact", "Microbe")   # match by surname below if needed
if (is.null(mgr_uid)) {
  lc <- find_by("labcontact", "Surname", "Microbe")
  if (!is.null(lc)) mgr_uid <- lc$uid
}
if (is.null(mgr_uid)) {
  res <- spike_create(auth, "LabContact", "/senaite/bika_setup/bika_labcontacts",
    list(Firstname = "Alice", Surname = "Microbe", JobTitle = "Microbiology manager",
         EmailAddress = "alice.microbe@example.org"), "form")
  mgr_uid <- spike_uid(res)
  note("labcontact", "Alice Microbe", if (!is.null(mgr_uid)) "created" else "FAILED")
}
dep_uid <- uid_by_title("department", "Microbiology")
if (is.null(dep_uid)) {
  res <- spike_rest_create(auth, "setup/departments",
    list(`@type` = "Department", title = "Microbiology", description = "",
         department_id = "MICRO", manager = mgr_uid))
  dep_uid <- spike_uid(res)
  note("department", "Microbiology", if (!is.null(dep_uid)) "created" else "FAILED",
       if (is.null(dep_uid)) substr(trimws(res$text), 1, 100) else "")
}

# Analysis category (AST category already exists from senaite.ast).
micro_cat_uid <- uid_by_title("analysiscategory", "Microbiology")
if (is.null(micro_cat_uid)) {
  res <- spike_rest_create(auth, "setup/analysiscategories",
    list(`@type` = "AnalysisCategory", title = "Microbiology", description = "",
         department = dep_uid))
  micro_cat_uid <- spike_uid(res)
  note("category", "Microbiology", if (!is.null(micro_cat_uid)) "created" else "FAILED")
}

# Analysis services: FORM only (JSON create leaves orphans). Lowercase title.
ensure_service <- function(title, keyword, result_type = "string", result_options = NULL) {
  existing <- find_by("analysisservice", "Keyword", keyword)
  if (!is.null(existing)) { note("service", title, "exists"); return(existing$uid) }
  fields <- list(title = title, Keyword = keyword, Category = micro_cat_uid,
                 Department = dep_uid, PointOfCapture = "lab", ResultType = result_type)
  if (!is.null(result_options)) {
    # Zope :records pairs subfields sequentially, so interleave value/text per row.
    for (opt in result_options) {
      fields[[length(fields) + 1L]] <- opt[1]
      names(fields)[length(fields)] <- "ResultOptions.ResultValue:records"
      fields[[length(fields) + 1L]] <- opt[2]
      names(fields)[length(fields)] <- "ResultOptions.ResultText:records"
    }
  }
  res <- spike_create(auth, "AnalysisService", "/senaite/bika_setup/bika_analysisservices",
                      fields, "form")
  uid <- spike_uid(res)
  note("service", title, if (!is.null(uid)) "created" else "FAILED",
       if (is.null(uid)) substr(trimws(res$text), 1, 100) else keyword)
  uid
}
blood_uid <- ensure_service("Blood culture", "blood_culture", "string")
urine_uid <- ensure_service("Urine culture", "urine_culture", "string")
gram_uid  <- ensure_service("Gram stain", "gram_stain", "string")
count_uid <- ensure_service("Colony count", "colony_count", "numeric")
ident_uid <- uid_by_title("analysisservice", "Microorganism identification")

# Sample types (DX; @types unavailable, JSON snake_case works).
ensure_sampletype <- function(title, prefix, min_volume) {
  existing <- find_by("sampletype", "title", title)
  if (!is.null(existing)) { note("sampletype", title, "exists"); return(existing$uid) }
  res <- spike_create(auth, "SampleType", "setup/sampletypes",
    list(title = title, prefix = prefix, min_volume = min_volume), "json")
  uid <- spike_uid(res)
  note("sampletype", title, if (!is.null(uid)) "created" else "FAILED",
       if (is.null(uid)) substr(trimws(res$text), 1, 100) else prefix)
  uid
}
blood_st <- ensure_sampletype("Blood", "BLD", "5 ml")
urine_st <- ensure_sampletype("Urine", "URN", "10 ml")
sputum_st <- ensure_sampletype("Sputum", "SPT", "2 ml")

# Sample points.
for (sp in c("Inpatient ward", "Outpatient clinic")) {
  ensure_rest("samplepoint", "samplepoint", "setup/samplepoints", "SamplePoint", sp, list())
}

# Analysis profile: restapi create (jsonapi create raises false uniqueness),
# then set the services grid via jsonapi JSON (full {uid, hidden} rows).
prof_uid <- uid_by_title("analysisprofile", "Microbiology profile")
if (is.null(prof_uid)) {
  res <- spike_rest_create(auth, "setup/analysisprofiles",
    list(`@type` = "AnalysisProfile", title = "Microbiology profile",
         description = "", profile_key = "MICRO", services = list()))
  prof_uid <- spike_uid(res)
}
if (!is.null(prof_uid)) {
  svc_rows <- Filter(Negate(is.null), lapply(list(blood_uid, gram_uid, ident_uid),
    function(u) if (is.null(u)) NULL else list(uid = u, hidden = FALSE)))
  spike_update(auth, prof_uid, list(services = svc_rows), "json")
  saved <- spike_read(auth, prof_uid, "analysisprofile")
  n <- if (is.list(saved$services)) length(saved$services) else 0
  note("profile", "Microbiology profile", if (n == length(svc_rows)) "services set" else "FAILED",
       paste0("services=", n))
} else note("profile", "Microbiology profile", "FAILED create")

# Analysis spec with constituent ResultsRange values (JSON CamelCase). The
# AnalysisSpec title is computed from its SampleType, so match on SampleType.
if (!is.null(blood_st) && !is.null(count_uid)) {
  specs <- spike_http("GET", api_url("analysisspec", auth, list(complete = "yes", limit = 5000)), auth)$json$items
  has_spec <- any(vapply(specs, function(x)
    is.list(x$SampleType) && identical(x$SampleType$uid, blood_st), logical(1)))
  if (!has_spec) {
    res <- spike_create(auth, "AnalysisSpec", "/senaite/bika_setup/bika_analysisspecs",
      list(SampleType = blood_st,
           ResultsRange = list(list(keyword = "colony_count", min = "0", max = "100"))), "json")
    note("analysisspec", "Blood (colony count)",
         if (!is.null(spike_uid(res))) "created" else "FAILED",
         if (is.null(spike_uid(res))) substr(trimws(res$text), 1, 110) else "")
  } else note("analysisspec", "Blood (colony count)", "exists")
}

# Save the log
dir.create(file.path("dev", "spikes", "results"), showWarnings = FALSE, recursive = TRUE)
utils::write.csv(do.call(rbind, log$rows),
  file.path("dev", "spikes", "results", "populate-example-lab.csv"), row.names = FALSE, na = "")
message("\nExample-lab population done. Log: dev/spikes/results/populate-example-lab.csv")