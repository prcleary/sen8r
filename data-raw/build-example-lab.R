# Build the shipped example laboratory from a legacy SENAITE API dump.
#
# Usage (from the package root):
#   Rscript data-raw/build-example-lab.R <legacy-export.xlsx>
#
# Input: an older sen8r `senaite_get(complete = TRUE)` style export — one sheet
# per portal type, raw API field names, `.uid`/`.url` reference expansions and
# the heavy-plus sign (U+2795) as the multi-value separator. The source used
# here is the AIMS-AJK legacy export (SENAITE 2.x, older sen8r).
#
# Output: inst/extdata/example-lab/<Sheet>.csv, one file per workbook sheet in
# the current readable workbook format (references as titles/keywords/emails).
# These CSVs are the canonical example data; senaite_example_workbook() reads
# them and dev/regenerate-example-workbook.R writes the shipped .xlsx.
#
# Rationalisation decisions (Phase 21, agreed 24 December 2026):
#   - Enrich the shipped example itself (not a separate training workbook).
#   - Keep every active lab service; drop the 16 inactive services and the 8
#     senaite_ast_* add-on services (the senaite.ast add-on creates those on
#     the target instance; they are not laboratory metadata).
#   - Pseudonymise people and the institution: real staff names, personal
#     e-mail addresses, phone numbers and the laboratory identity never ship
#     in a public package. Roles, department assignments and the full lab
#     structure are kept. Placeholder identities are deterministic.
#   - Antibiotic abbreviations become WHONET codes; the "Imienem" typo is
#     corrected to Imipenem.
#   - Profiles lose their client link (the export carries no clients): they
#     ship as global profiles.
#   - All GLASS surveillance pathogens (WHO GLASS-8) are added, with CLSI
#     M100 training-subset breakpoints per organism group and matching AST
#     panels. Pseudomonas and Acinetobacter get separate categories so each
#     group can carry its own breakpoints (the Breakpoints child references
#     the microorganism *category*).
#   - LOINC: inst/extdata/loinc-mapping.csv maps service keywords to LOINC
#     codes/names/UCUM units; mapped services carry " | LOINC: <code>" at the
#     end of their description (a documented convention, not a SENAITE field).
#   - Volatile/site-specific settings (ID server, workdays, sticker templates,
#     worksheet layout, rejection reasons, country/currency) are not shipped;
#     list/dict settings stay manual web-UI steps (Phase 20 rule).

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L || !file.exists(args[[1L]])) {
  stop("Usage: Rscript data-raw/build-example-lab.R <legacy-export.xlsx>",
       call. = FALSE)
}
src <- normalizePath(args[[1L]])
pkgload::load_all(".", quiet = TRUE)
suppressMessages(library(openxlsx2))

out_dir <- "inst/extdata/example-lab"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create("dev/spikes/results", recursive = TRUE, showWarnings = FALSE)
report <- "dev/spikes/results/example-lab-build-report.txt"
rpt <- file(report, "w")
say <- function(...) { cat(..., "\n"); cat(..., "\n", file = rpt) }

rd <- function(sn) {
  df <- read_xlsx(src, sheet = sn, detect_dates = FALSE)
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  df[] <- lapply(df, function(x) trimws(as.character(x)))
  df[] <- lapply(df, function(x) { x[is.na(x)] <- ""; x })
  df
}
PLUS <- "\u2795"                    # the legacy multi-value separator
split_multi <- function(x) {
  x <- as.character(x)[1L]
  if (is.na(x) || !nzchar(x)) return(character())
  trimws(strsplit(x, PLUS, fixed = TRUE)[[1L]])
}
active <- function(df) df[df$review_state == "active", , drop = FALSE]
uid_map <- function(df, col = "title") setNames(df[[col]], df$uid)
lookup <- function(map, key) {
  v <- unname(map[as.character(key)[1L]])
  if (length(v) != 1L || is.na(v)) "" else v
}
# Resolve one or more ➕-joined UIDs to readable values (";"-joined).
resolve <- function(uids, map, sep = ";") {
  vapply(split_multi(uids), function(u) {
    if (!nzchar(u)) return("")
    if (is.na(map[u])) stop("Unresolved UID ", u, call. = FALSE)
    unname(map[u])
  }, character(1)) |> paste(collapse = sep)
}
resolve1 <- function(uids, map) {
  v <- split_multi(uids)
  if (!length(v) || !nzchar(v[1L])) return("")
  resolve(v[1L], map)
}
bool <- function(x) {
  x <- toupper(trimws(as.character(x)))
  ifelse(x %in% c("TRUE", "FALSE"), x, "")
}

sheets <- list()
put <- function(name, df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  sheets[[name]] <<- df
  say(sprintf("%-26s %4d rows", name, nrow(df)))
}

# ---------------------------------------------------------------------------
# 1. Read the legacy dump and build UID -> readable maps.
# ---------------------------------------------------------------------------
svc_all  <- rd("analysisservice")
cat_all  <- rd("analysiscategory")
dep_all  <- rd("department")
met_all  <- rd("method")
st_all   <- rd("sampletype")
sm_all   <- rd("samplematrix")
ct_all   <- rd("containertype")
pr_all   <- rd("preservation")
sc_all   <- rd("samplecontainer")
lc_all   <- rd("labcontact")
ab_all   <- rd("antibiotic")
abc_all  <- rd("antibioticclass")
ap_all   <- rd("analysisprofile")
sp_all   <- rd("analysisspec")
at_all   <- rd("artemplate")
it_all   <- rd("interpretationtemplate")
bs       <- rd("bikasetup")

# --- Pseudonymised lab contacts -------------------------------------------
# One contact per (source e-mail, surname) cluster: true duplicates merge
# (departments unioned); different people sharing one mailbox stay separate.
# Identities are assigned deterministically in order of first appearance.
roster <- list(
  c("Alice", "Microbe"), c("Bob", "Chemist"), c("Carol", "Analyst"),
  c("David", "Epidemiologist"), c("Emma", "Technician"), c("Farah", "Incharge"),
  c("Graham", "Technician"), c("Helen", "Technologist"), c("Ibrahim", "Technician"),
  c("Julia", "Technician"), c("Kamran", "Technician"), c("Reception", "Clerk"),
  c("Ian", "Informatics"), c("Jane", "Informatics"), c("Brian", "Analyst"),
  c("Mark", "Analyst"), c("Nadia", "Analyst"), c("Omar", "Analyst")
)
lc_all$.surname <- vapply(strsplit(lc_all$Fullname, " +"), function(w) tail(w, 1L), character(1))
lc_all$.cluster <- paste(tolower(lc_all$EmailAddress), tolower(lc_all$.surname), sep = "|")
clusters <- unique(lc_all$.cluster)
if (length(clusters) > length(roster)) stop("More contact clusters than roster names.")
contact_identity <- setNames(lapply(seq_along(clusters), function(i) {
  id <- roster[[i]]
  list(firstname = id[[1L]], surname = id[[2L]],
       email = tolower(paste0(id[[1L]], ".", id[[2L]], "@example.org")),
       username = tolower(paste0(id[[1L]], "_", id[[2L]])))
}), clusters)
# Merge each cluster: first row's role, union of departments, first default.
lc_merged <- lapply(clusters, function(cl) {
  rows <- lc_all[lc_all$.cluster == cl, , drop = FALSE]
  id <- contact_identity[[cl]]
  deps <- unique(unlist(lapply(rows$Departments.uid, split_multi)))
  deps <- deps[nzchar(deps)]
  def <- rows$DefaultDepartment.uid[nzchar(rows$DefaultDepartment.uid)][1L]
  list(id = id, job_title = rows$JobTitle[1L], deps = deps,
       default = if (is.na(def)) "" else def, source_uids = rows$uid)
})
# Source contact UID -> pseudonymised e-mail (for Department.manager etc.).
lc_uid_email <- unlist(lapply(lc_merged, function(m) {
  setNames(rep(m$id$email, length(m$source_uids)), m$source_uids)
}), use.names = TRUE)

dep_map <- uid_map(dep_all)
met_map <- uid_map(met_all)
cat_map <- uid_map(cat_all)
st_map  <- uid_map(st_all)
sm_map  <- uid_map(sm_all)
ct_map  <- uid_map(ct_all)
pr_map  <- uid_map(pr_all)
abc_map <- uid_map(abc_all)
svc_map <- uid_map(svc_all, "Keyword")     # services resolve to keywords
ab_map  <- uid_map(ab_all, "abbreviation") # (rewritten to WHONET below)

# ---------------------------------------------------------------------------
# 2. Simple setup sheets.
# ---------------------------------------------------------------------------
put("ContainerTypes", data.frame(title = ct_all$title, description = ct_all$description))
put("SampleMatrices", data.frame(title = sm_all$title, description = sm_all$description))
put("Preservations", data.frame(title = pr_all$title,
                                category = tolower(pr_all$Category),
                                description = pr_all$description))
sc <- sc_all
put("Containers", data.frame(
  title = sc$title, description = sc$description,
  containertype = vapply(sc$containertype.uid, resolve1, character(1), map = ct_map),
  preservation = vapply(sc$preservation.uid, resolve1, character(1), map = pr_map),
  capacity = sc$capacity,
  # The server requires pre_preserved on create; the dump leaves it unset for
  # most containers. Default to FALSE (a plain container).
  pre_preserved = ifelse(nzchar(bool(sc$pre_preserved)), bool(sc$pre_preserved), "FALSE"),
  security_seal_intact = ""))
st <- st_all
put("SampleTypes", data.frame(
  title = st$title, description = st$description, prefix = st$Prefix,
  min_volume = st$MinimumVolume, hazardous = "",
  sample_matrix = vapply(st$SampleMatrix.uid, resolve1, character(1), map = sm_map),
  container_type = vapply(st$ContainerType.uid, resolve1, character(1), map = ct_map)))

met <- met_all
methods <- data.frame(title = met$title, description = met$description,
                      method_id = met$MethodID, accredited = "",
                      instructions = "", calculations = "")
# Curated AST/microbiology methods the upload lacks (kept from the small
# example so the AST workflow and instrument references stay coherent).
for (m in list(
  list("Disk diffusion (CLSI)", "Kirby-Bauer, CLSI M02"),
  list("MIC broth dilution", "CLSI M07"),
  list("Blood culture incubation", "Automated bottle incubation"),
  list("Manual microscopy", "Gram stain by light microscopy"),
  list("Plate culture", "Semi-quantitative plate culture"))) {
  if (!(m[[1L]] %in% methods$title)) {
    methods <- rbind(methods, data.frame(title = m[[1L]], description = m[[2L]],
                                         method_id = "", accredited = "",
                                         instructions = "", calculations = ""))
  }
}
put("Methods", methods)

dep <- dep_all
put("Departments", data.frame(
  title = dep$title, department_id = dep$DepartmentID,
  manager = vapply(dep$Manager.uid, function(u) lookup(lc_uid_email, u), character(1)),
  description = dep$description))

lc_rows <- lapply(lc_merged, function(m) {
  data.frame(firstname = m$id$firstname, surname = m$id$surname,
             email_address = m$id$email, salutation = "", middle_initial = "",
             middle_name = "", job_title = m$job_title, business_phone = "",
             business_fax = "", home_phone = "", mobile_phone = "",
             physical_address = "", physical_city = "", physical_district = "",
             physical_state = "", physical_zip = "", physical_country = "",
             postal_address = "", postal_city = "", postal_district = "",
             postal_state = "", postal_zip = "", postal_country = "",
             username = m$id$username)
})
put("LabContacts", do.call(rbind, lc_rows))
lcd <- lapply(lc_merged, function(m) {
  data.frame(email_address = m$id$email,
             departments = paste(vapply(m$deps, function(u) dep_map[u], character(1)),
                                 collapse = ";"),
             default_department = if (nzchar(m$default)) dep_map[m$default] else "")
})
put("LabContactDepartments", do.call(rbind, lcd))

catg <- cat_all
put("AnalysisCategories", data.frame(
  title = catg$title,
  department = vapply(catg$Department.uid, resolve1, character(1), map = dep_map),
  description = catg$description, comments = catg$Comments, sort_key = catg$SortKey))

it <- active(it_all)
put("InterpretationTemplates", data.frame(title = it$title,
                                          description = it$description, text = it$text))

# ---------------------------------------------------------------------------
# 3. Antibiotics: WHONET codes, class links, typo fix.
# ---------------------------------------------------------------------------
whonet <- c(
  "Penicillin" = "PEN", "Oxacillin" = "OXA", "Ampicillin" = "AMP",
  "Ampicillin Sulbactam" = "SAM", "Piperacillin" = "PIP", "Cefazolin" = "CZO",
  "Ceftriaxone" = "CRO", "Cefepime" = "FEP", "Cefuroxime" = "CXM",
  "Cefotaxime" = "CTX", "Ceftazidime" = "CAZ", "Ciprofloxacin" = "CIP",
  "Levofloxacin" = "LVX", "Moxifloxacin" = "MXF", "Amikacin" = "AMK",
  "Gentamicin" = "GEN", "Tobramycin" = "TOB", "Aztreonam" = "AZT",
  "Ertapenem" = "ETP", "Imienem" = "IPM", "Meropenem" = "MEM",
  "Azithromycin" = "AZM", "Clarithromycin" = "CLR", "Erythromycin" = "ERY",
  "Clindamycin" = "CLI", "Vancomycin" = "VAN", "Rifampin" = "RIF",
  "Linezolid" = "LZD", "Tetracycline" = "TET", "Trimethoprim" = "TMP")
ab <- ab_all
ab$title[ab$title == "Imienem"] <- "Imipenem"
ab$whonet <- unname(whonet[ab_all$title])
if (anyNA(ab$whonet)) stop("No WHONET code for: ", paste(ab$title[is.na(ab$whonet)], collapse = ", "))
ab_map <- setNames(ab$whonet, ab$uid)   # breakpoints/panels use WHONET codes
put("AntibioticClasses", data.frame(title = abc_all$title, description = abc_all$description))
put("Antibiotics", data.frame(
  title = ab$title, abbreviation = ab$whonet,
  antibiotic_class = vapply(ab$antibiotic_class.uid, resolve1, character(1), map = abc_map),
  extrapolated_antibiotics = "", description = ab$description))

# ---------------------------------------------------------------------------
# 4. Analysis services (active lab services only) and their child tables.
# ---------------------------------------------------------------------------
svc <- active(svc_all)
is_addon_ast <- grepl("^senaite_ast_", svc$Keyword)
say("Dropped add-on AST services:", paste(svc$Keyword[is_addon_ast], collapse = ", "))
svc <- svc[!is_addon_ast, , drop = FALSE]
if (anyDuplicated(svc$Keyword)) {
  dups <- svc$Keyword[duplicated(svc$Keyword)]
  say("Dropped duplicate keywords:", paste(unique(dups), collapse = ", "))
  svc <- svc[!duplicated(svc$Keyword), , drop = FALSE]
}
svc$result_type <- tolower(svc$ResultOptionsType)
put("AnalysisServices", data.frame(
  title = svc$title, keyword = svc$Keyword,
  category = vapply(svc$Category.uid, resolve1, character(1), map = cat_map),
  department = vapply(svc$Department.uid, resolve1, character(1), map = dep_map),
  point_of_capture = svc$PointOfCapture, result_type = svc$result_type,
  unit = svc$Unit, short_title = svc$ShortTitle, default_result = svc$StringResult,
  precision = svc$Precision, sort_key = svc$SortKey, price = svc$Price,
  bulk_price = svc$BulkPrice, vat = svc$VAT, commercial_id = "", protocol_id = "",
  lower_detection_limit = svc$LowerDetectionLimit,
  upper_detection_limit = svc$UpperDetectionLimit,
  exponential_format_precision = svc$ExponentialFormatPrecision,
  number_of_required_verifications = svc$NumberOfRequiredVerifications,
  accredited = "", attachment_required = "", hidden = bool(svc$Hidden),
  scientific_name = "", manual_entry_of_results = bool(svc$ManualEntryOfResults),
  instrument_entry_of_results = bool(svc$InstrumentEntryOfResults),
  allow_manual_detection_limit = "", allow_manual_uncertainty = "",
  precision_from_uncertainty = "", remarks = svc$Remarks,
  description = svc$description, duplicate_variation = svc$DuplicateVariation,
  self_verification = svc$SelfVerification,
  lower_limit_of_quantification = "", upper_limit_of_quantification = "",
  detection_limit_selector = "", result_options_sorting = svc$ResultOptionsSorting,
  method = vapply(svc$Method.uid, resolve1, character(1), map = met_map),
  methods = vapply(svc$Methods.uid, resolve, character(1), map = met_map),
  instrument = "", instruments = "",
  max_time_allowed_days = svc$MaxTimeAllowed.days,
  max_time_allowed_hours = svc$MaxTimeAllowed.hours,
  max_time_allowed_minutes = svc$MaxTimeAllowed.minutes,
  max_holding_time_days = "", max_holding_time_hours = "",
  max_holding_time_minutes = ""))

# ResultOptions / UnitChoices child rows from the ➕-joined parallel arrays.
ro <- list(); uc <- list()
for (i in seq_len(nrow(svc))) {
  kw <- svc$Keyword[i]
  vals <- split_multi(svc$ResultOptions.ResultValue[i])
  txts <- split_multi(svc$ResultOptions.ResultText[i])
  if (length(vals)) {
    txts <- c(txts, rep("", length(vals) - length(txts)))[seq_along(vals)]
    ro[[length(ro) + 1L]] <- data.frame(service = kw, result_value = vals,
                                        result_text = txts)
  }
  units <- split_multi(svc$UnitChoices.value[i])
  if (length(units)) uc[[length(uc) + 1L]] <- data.frame(service = kw, value = units)
}
put("ResultOptions", if (length(ro)) do.call(rbind, ro) else
  data.frame(service = character(), result_value = character(), result_text = character()))
put("UnitChoices", if (length(uc)) do.call(rbind, uc) else
  data.frame(service = character(), value = character()))

# ---------------------------------------------------------------------------
# 5. Analysis specs + SpecRanges; profiles; sample templates + children.
# ---------------------------------------------------------------------------
# References must resolve to shipped services: drop links to inactive or
# add-on services (reported), so the workbook imports cleanly.
shipped_kw <- svc$Keyword
dropped_refs <- character()
filter_refs <- function(joined, allowed, context) {
  toks <- strsplit(joined, ";", fixed = TRUE)[[1L]]
  keep <- toks %in% allowed
  if (any(!keep)) dropped_refs <<- c(dropped_refs, paste0(context, ": ", toks[!keep]))
  paste(toks[keep], collapse = ";")
}
sp <- active(sp_all)
put("AnalysisSpecs", data.frame(
  title = sp$title, description = sp$description,
  sampletype = vapply(sp$SampleType.uid, resolve1, character(1), map = st_map)))
sr <- list()
for (i in seq_len(nrow(sp))) {
  kws <- split_multi(sp$ResultsRange.keyword[i])
  mins <- split_multi(sp$ResultsRange.min[i])
  maxs <- split_multi(sp$ResultsRange.max[i])
  if (!length(kws)) next
  mins <- c(mins, rep("", length(kws) - length(mins)))[seq_along(kws)]
  maxs <- c(maxs, rep("", length(kws) - length(maxs)))[seq_along(kws)]
  keep <- kws %in% shipped_kw
  if (any(!keep)) dropped_refs <- c(dropped_refs, paste0("SpecRanges ", sp$title[i], ": ", kws[!keep]))
  if (!any(keep)) next
  sr[[length(sr) + 1L]] <- data.frame(title = sp$title[i], keyword = kws[keep],
                                      min = mins[keep], max = maxs[keep])
}
put("SpecRanges", if (length(sr)) do.call(rbind, sr) else
  data.frame(title = character(), keyword = character(), min = character(), max = character()))

ap <- active(ap_all)
# Some source profiles have no key: derive a deterministic one from the title
# (the profile key is the natural key and is required).
slug <- function(x) {
  x <- tolower(trimws(x))
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_+|_+$", "", x)
}
empty_key <- !nzchar(ap$ProfileKey)
if (any(empty_key)) {
  ap$ProfileKey[empty_key] <- slug(ap$title[empty_key])
  say("Derived profile keys:", paste(ap$ProfileKey[empty_key], collapse = ", "))
}
if (anyDuplicated(ap$ProfileKey)) {
  say("Dropped duplicate profile keys:",
      paste(ap$ProfileKey[duplicated(ap$ProfileKey)], collapse = ", "))
  ap <- ap[!duplicated(ap$ProfileKey), , drop = FALSE]
}
ap_services <- vapply(seq_len(nrow(ap)), function(i) {
  filter_refs(resolve(ap$Service.uid[i], svc_map), shipped_kw,
              paste0("Profile ", ap$title[i]))
}, character(1))
put("AnalysisProfiles", data.frame(
  title = ap$title, profile_key = ap$ProfileKey, description = ap$description,
  commercial_id = "", use_analysis_profile_price = bool(ap$UseAnalysisProfilePrice),
  analysis_profile_price = ap$AnalysisProfilePrice,
  analysis_profile_vat = ap$AnalysisProfileVAT, sample_types = "",
  services = ap_services))

at <- active(at_all)
put("SampleTemplates", data.frame(
  title = at$title, description = at$description, samplepoint = "",
  sampletype = vapply(at$SampleType.uid, resolve1, character(1), map = st_map),
  composite = "", sampling_required = "", auto_partition = bool(at$AutoPartition)))
ts <- list(); tp <- list()
for (i in seq_len(nrow(at))) {
  uids <- split_multi(at$Analyses.service_uid[i])
  parts <- split_multi(at$Analyses.partition[i])
  hidden <- split_multi(at$AnalysisServicesSettings.hidden[i])
  if (length(uids)) {
    parts <- c(parts, rep("part-1", length(uids) - length(parts)))[seq_along(uids)]
    hidden <- c(hidden, rep("FALSE", length(uids) - length(hidden)))[seq_along(uids)]
    kws <- vapply(uids, function(u) lookup(svc_map, u), character(1))
    keep <- kws %in% shipped_kw
    if (any(!keep)) dropped_refs <- c(dropped_refs, paste0("Template ", at$title[i], ": ", kws[!keep]))
    if (any(keep)) {
      ts[[length(ts) + 1L]] <- data.frame(
        template = at$title[i], service = kws[keep],
        part_id = parts[keep], hidden = bool(hidden[keep]))
    }
  }
  pids <- unique(c(parts, split_multi(at$Partitions.part_id[i])))
  pids <- pids[nzchar(pids)]
  if (length(pids)) {
    tp[[length(tp) + 1L]] <- data.frame(
      template = at$title[i], part_id = pids,
      sampletype = resolve1(at$SampleType.uid[i], st_map),
      container = "", preservation = "")
  }
}
put("TemplateServices", if (length(ts)) do.call(rbind, ts) else
  data.frame(template = character(), service = character(),
             part_id = character(), hidden = character()))
put("TemplatePartitions", if (length(tp)) do.call(rbind, tp) else
  data.frame(template = character(), part_id = character(),
             sampletype = character(), container = character(), preservation = character()))

# ---------------------------------------------------------------------------
# 6. Settings and Laboratory.
# ---------------------------------------------------------------------------
# Curated friendly settings (kept from the small example) plus the meaningful
# scalar bika_setup settings from the dump, by qualified name. Volatile,
# list/dict and site-specific keys stay out (manual steps are messaged).
settings <- list(
  list(setting = "self_verification", value = "true"),
  list(setting = "auto_log_off", value = "99"),
  list(setting = "show_lab_name_in_login", value = "true"),
  list(setting = "patient_gender_visible", value = "true"),
  list(setting = "patient_require_mrn", value = "true"),
  list(setting = "patient_future_birthdate", value = "false"))
bs_keys <- c("SampleAnalysesRequired", "DashboardByDefault", "CategoriseAnalysisServices",
             "NumberOfRequiredVerifications", "RestrictWorksheetManagement",
             "AutoPrintStickers", "ScientificNotationReport", "PrintingWorkflowEnabled",
             "DefaultNumberOfARsToAdd", "ScientificNotationResults", "ShowPrices",
             "ResultsDecimalMark", "AllowToSubmitNotAssigned",
             "AlwaysCCResponsiblesInReportEmail", "MaxNumberOfSamplesAdd",
             "MinimumResults", "AutoreceiveSamples", "ShowPartitions",
             "EnableAnalysisRemarks", "ExponentialFormatThreshold",
             "TypeOfmultiVerification", "AutoVerifySamples", "DefaultNumberOfCopies",
             "DecimalMark")
for (k in bs_keys) {
  v <- bs[[k]][1L]
  if (!nzchar(v)) next
  if (toupper(v) %in% c("TRUE", "FALSE")) v <- tolower(v)
  settings[[length(settings) + 1L]] <- list(setting = paste0("bika_setup:", k), value = v)
}
put("Settings", do.call(rbind, lapply(settings, as.data.frame, stringsAsFactors = FALSE)))

# The laboratory identity is pseudonymised (the source institution never ships).
put("Laboratory", data.frame(
  name = "Example Teaching Laboratory", email_address = "lab@example.org",
  phone = "+44 20 7946 0000", lab_url = "https://lims.example.org",
  physical_address = "1 Example Road", physical_city = "London",
  physical_district = "", physical_state = "", physical_zip = "SW1A 1AA",
  physical_country = "",
  postal_address = "1 Example Road", postal_city = "London",
  postal_district = "", postal_state = "", postal_zip = "SW1A 1AA",
  postal_country = "",
  billing_address = "Accounts Office, 1 Example Road", billing_city = "London",
  billing_district = "", billing_state = "", billing_zip = "SW1A 1AA",
  billing_country = "",
  tax_number = "GB 123 4567 89", fax = "+44 20 7946 0001",
  account_type = "Business current", account_name = "Example Teaching Laboratory Ltd",
  account_number = "12345678", bank_name = "Example Bank", bank_branch = "London Main",
  confidence = "95", laboratory_accredited = "TRUE", accreditation_body = "UKAS",
  accreditation_body_url = "https://www.ukas.com", accreditation = "ISO 15189",
  accreditation_reference = "1234",
  accreditation_page_header = "Example Teaching Laboratory is accredited to ISO 15189 by UKAS."))
put("LabUsers", data.frame(username = character(), fullname = character(),
                           email = character(), groups = character(), contact = character()))

# ---------------------------------------------------------------------------
# 7. Curated sheets the upload does not carry (kept coherent with the lab).
# ---------------------------------------------------------------------------
put("Clients", data.frame(
  title = c("Example Hospital", "Example Clinic"), client_id = c("EXH", "EXC"),
  email_address = c("hospital@example.org", "clinic@example.org"),
  phone = c("+44 20 7946 1000", "+44 20 7946 2000"), fax = c("", ""),
  physical_address = c("2 Hospital Way", ""), physical_city = c("London", ""),
  physical_district = c("", ""), physical_state = c("", ""),
  physical_zip = c("SW1A 2BB", ""), physical_country = c("United Kingdom", ""),
  postal_address = c("", ""), postal_city = c("", ""), postal_district = c("", ""),
  postal_state = c("", ""), postal_zip = c("", ""), postal_country = c("", ""),
  billing_address = c("", ""), billing_city = c("", ""), billing_district = c("", ""),
  billing_state = c("", ""), billing_zip = c("", ""), billing_country = c("", ""),
  tax_number = c("", ""), bulk_discount = c("", ""),
  member_discount_applies = c("", ""), account_type = c("", ""),
  account_name = c("", ""), account_number = c("", ""), bank_name = c("", ""),
  bank_branch = c("", ""), cc_emails = c("", ""),
  default_decimal_mark = c("", ""), decimal_mark = c("", "")))
put("ClientContacts", data.frame(
  client = c("EXH", "EXC"), firstname = c("Jane", "John"), surname = c("Doe", "Smith"),
  email_address = c("jane.doe@example.org", "john.smith@example.org"),
  job_title = c("Laboratory liaison", "Clinic manager"),
  business_phone = c("+44 20 7946 1001", ""), salutation = c("", ""),
  middle_initial = c("", ""), middle_name = c("", ""), department = c("", ""),
  business_fax = c("", ""), home_phone = c("", ""), mobile_phone = c("", ""),
  physical_address = c("", ""), physical_city = c("", ""), physical_district = c("", ""),
  physical_state = c("", ""), physical_zip = c("", ""), physical_country = c("", ""),
  postal_address = c("", ""), postal_city = c("", ""), postal_district = c("", ""),
  postal_state = c("", ""), postal_zip = c("", ""), postal_country = c("", "")))
put("SamplePoints", data.frame(
  title = c("Emergency department", "Ward A"), description = c("", ""),
  sample_types = c("", ""), composite = c("FALSE", "TRUE")))
put("Manufacturers", data.frame(title = c("Oxoid", "bioMerieux"),
                                description = c("Culture media", "AST instruments")))
put("Suppliers", data.frame(title = "Example Supplies Ltd", website = "",
                            remarks = "", iban = "", swift_code = ""))
put("InstrumentTypes", data.frame(
  title = c("Automated AST reader", "Haematology analyser", "Clinical chemistry analyser"),
  description = c("Reads disk zones", "Automated CBC", "Automated clinical chemistry")))
put("InstrumentLocations", data.frame(title = "Microbiology bench",
                                      description = "Main lab bench"))
put("Instruments", data.frame(
  title = "Example AST reader", supplier = "Example Supplies Ltd",
  instrumenttype = "Automated AST reader", manufacturer = "bioMerieux",
  instrumentlocation = "Microbiology bench", method = "Disk diffusion (CLSI)",
  asset_number = "", description = "", model = "", serial_no = "",
  installation_date = "", dispose_until_next_calibration = "",
  inlab_calibration_procedure = "", preventive_maintenance_procedure = ""))
put("SubGroups", data.frame(title = "Example subgroup", sort_key = "10",
                            description = "A subgroup"))
put("SampleConditions", data.frame(title = "Haemolysed", description = "Haemolysed sample"))
put("SamplingDeviations", data.frame(title = "Wrong container",
                                     description = "Sample in the wrong container"))
put("AttachmentTypes", data.frame(title = "Request form",
                                  description = "Scanned request form"))
put("BatchLabels", data.frame(title = "Example batch label"))
put("Labels", data.frame(title = "Example label", description = "A label"))
put("StorageLocations", data.frame(
  title = "Fridge 2-8 C", description = "Cold storage",
  site_title = "", site_code = "", site_description = "",
  location_title = "", location_code = "", location_description = "",
  location_type = "", shelf_title = "", shelf_code = "", shelf_description = ""))
put("LabProducts", data.frame(title = "Example reagent", description = "",
                              labproduct_price = "12.50", labproduct_volume = "",
                              labproduct_unit = "", labproduct_vat = ""))
put("EtiologicAgents", data.frame(title = "Example agent", description = "An etiologic agent"))
put("Diseases", data.frame(code = "EXD1", title = "Example disease", description = "A disease"))
put("Symptoms", data.frame(code = "EXS1", title = "Example symptom",
                           description = "A symptom", gender = "f", severity_levels = "TRUE"))
put("WorksheetTemplates", data.frame(
  title = "Example worksheet", description = "A worksheet",
  restrict_to_method = "Disk diffusion (CLSI)", instrument = "Example AST reader",
  num_of_positions = "1"))
put("ReferenceDefinitions", data.frame(title = "Example reference",
                                       description = "A reference definition",
                                       blank = "FALSE", hazardous = "FALSE"))
put("ReferenceResults", data.frame(reference_definition = "Example reference",
                                   service = "serum_creatinine", result = "1.0",
                                   min = "0.6", max = "1.2", error = "10"))
put("Uncertainties", data.frame(service = "serum_creatinine", intercept_min = "0",
                                intercept_max = "1000", errorvalue = "10%"))
put("InterimFields", data.frame(
  service = "urine_protein_24_hours", keyword = "dilution", title = "Dilution factor",
  value = "1", choices = "", result_type = "numeric", hidden = "FALSE",
  allow_empty = "TRUE", unit = "", report = "TRUE", wide = "FALSE"))
put("Conditions", data.frame(service = character(), title = character(),
                             description = character(), required = character(),
                             type = character(), choices = character(),
                             default = character()))

# ---------------------------------------------------------------------------
# 8. Microbiology: GLASS organisms, CLSI training breakpoints, AST panels.
# ---------------------------------------------------------------------------
put("MicroorganismCategories", data.frame(
  title = c("Enterobacterales", "Staphylococci", "Streptococci", "Enterococci",
            "Pseudomonas", "Acinetobacter", "Neisseria"),
  description = c("Gram-negative enteric rods (E. coli, Klebsiella, Salmonella, Shigella)",
                  "Gram-positive cocci in clusters",
                  "Gram-positive cocci in pairs/chains (S. pneumoniae)",
                  "Gram-positive cocci (E. faecalis, E. faecium)",
                  "Non-fermenting Gram-negative rods (P. aeruginosa)",
                  "Non-fermenting Gram-negative coccobacilli",
                  "Gram-negative diplococci (N. gonorrhoeae)")))
# The eight WHO GLASS surveillance pathogens (glass = TRUE), plus
# P. aeruginosa and the two enterococci for AMR training depth (glass = FALSE:
# they are WHO BPPL organisms but not in the GLASS surveillance set).
put("Microorganisms", data.frame(
  title = c("Acinetobacter spp.", "Escherichia coli", "Klebsiella pneumoniae",
            "Salmonella spp.", "Shigella spp.", "Staphylococcus aureus",
            "Streptococcus pneumoniae", "Neisseria gonorrhoeae",
            "Pseudomonas aeruginosa", "Enterococcus faecalis", "Enterococcus faecium"),
  category = c("Acinetobacter", "Enterobacterales", "Enterobacterales",
               "Enterobacterales", "Enterobacterales", "Staphylococci",
               "Streptococci", "Neisseria", "Pseudomonas", "Enterococci", "Enterococci"),
  gram_stain = c("gram-", "gram-", "gram-", "gram-", "gram-", "gram+",
                 "gram+", "gram-", "gram-", "gram+", "gram+"),
  shape = c("rod.coccobacilli", "rod", "rod", "rod", "rod",
            "coccus.staphylococci", "coccus.diplococci", "coccus.diplococci",
            "rod", "coccus", "coccus"),
  glass = c(rep("TRUE", 8), "FALSE", "FALSE", "FALSE"),
  multi_resistant = rep("FALSE", 11), mro_phenotype = rep("", 11),
  description = c("WHO GLASS priority pathogen (non-fermenter).",
                  "WHO GLASS priority pathogen.",
                  "WHO GLASS priority pathogen.",
                  "WHO GLASS priority pathogen (non-typhoidal Salmonella).",
                  "WHO GLASS priority pathogen.",
                  "WHO GLASS priority pathogen.",
                  "WHO GLASS priority pathogen.",
                  "WHO GLASS priority pathogen.",
                  "WHO BPPL critical priority; not in the GLASS surveillance set.",
                  "WHO BPPL high priority; not in the GLASS surveillance set.",
                  "WHO BPPL high priority; not in the GLASS surveillance set.")))

bp_tables <- c("CLSI Enterobacterales", "CLSI Staphylococci", "CLSI Streptococci",
               "CLSI Enterococci", "CLSI Pseudomonas", "CLSI Acinetobacter",
               "CLSI Neisseria gonorrhoeae")
bp_desc <- paste("CLSI M100 training subset (34th ed., 2024 values);",
                 "S/R only, intermediate/SDD ranges omitted. Verify against",
                 "the current licensed edition before clinical use.")
put("BreakpointsTables", data.frame(
  title = bp_tables,
  description = ifelse(bp_tables == "CLSI Enterobacterales",
                       paste(bp_desc, "SAM disks are 10/10 ug ampicillin/sulbactam;",
                             "disk_content records the ampicillin component (10)."),
                       ifelse(bp_tables == "CLSI Streptococci",
                              paste(bp_desc, "Penicillin susceptibility is screened with an",
                                    "oxacillin 1 ug disk (zone >= 20 mm predicts susceptibility);",
                                    "confirm with a penicillin MIC. The screen is a web-UI step,",
                                    "not a breakpoint row."),
                              bp_desc))))
# table, antibiotic (WHONET), MIC S<=, MIC R>=, disk content, zone S>=, zone R<=
# The breakpoints datagrid requires every subfield: MIC-only agents carry 0
# ("not applicable") in the disk fields, the convention the small example used
# for vancomycin. Blank disk fields make the whole grid fail to save (probed
# live on 2.6.0).
bp_category <- c("CLSI Enterobacterales" = "Enterobacterales",
                 "CLSI Staphylococci" = "Staphylococci",
                 "CLSI Streptococci" = "Streptococci",
                 "CLSI Enterococci" = "Enterococci",
                 "CLSI Pseudomonas" = "Pseudomonas",
                 "CLSI Acinetobacter" = "Acinetobacter",
                 "CLSI Neisseria gonorrhoeae" = "Neisseria")
bp <- function(table, abx, mic_s, mic_r, disk = "0", ds = "0", dr = "0") {
  data.frame(table = table, antibiotic = abx,
             microorganism = unname(bp_category[table]),
             mic_s = mic_s, mic_r = mic_r, disk_content = disk,
             diameter_s = ds, diameter_r = dr, stringsAsFactors = FALSE)
}
bps <- list()
add <- function(...) bps[[length(bps) + 1L]] <<- bp(...)
E <- "CLSI Enterobacterales"
add(E, "AMP", "8", "32", "10", "17", "13")
add(E, "SAM", "8", "32", "10", "15", "11")
add(E, "CZO", "2", "8")
add(E, "CXM", "8", "32", "30", "18", "14")
add(E, "CTX", "1", "4", "30", "23", "19")
add(E, "CRO", "1", "4", "30", "23", "19")
add(E, "CAZ", "4", "16", "30", "18", "14")
add(E, "FEP", "2", "16", "30", "25", "18")
add(E, "AZT", "4", "16", "30", "22", "15")
add(E, "ETP", "0.5", "2", "10", "22", "18")
add(E, "IPM", "1", "4", "10", "23", "19")
add(E, "MEM", "1", "4", "10", "23", "19")
add(E, "AMK", "16", "64", "30", "17", "14")
add(E, "GEN", "4", "16", "10", "15", "12")
add(E, "TOB", "4", "16", "10", "15", "12")
add(E, "CIP", "0.25", "1", "5", "26", "19")
add(E, "LVX", "0.5", "2")
add(E, "TET", "4", "16", "30", "19", "14")
add(E, "TMP", "2", "8", "5", "16", "10")
S <- "CLSI Staphylococci"
add(S, "PEN", "0.12", "0.25", "10", "29", "28")
add(S, "OXA", "2", "4", "1", "13", "10")
add(S, "GEN", "4", "16", "10", "15", "12")
add(S, "AMK", "16", "64", "30", "17", "14")
add(S, "TOB", "4", "16", "10", "15", "12")
add(S, "CIP", "1", "4", "5", "21", "15")
add(S, "LVX", "1", "4")
add(S, "MXF", "0.5", "2")
add(S, "ERY", "0.5", "8", "15", "23", "13")
add(S, "AZM", "2", "8", "15", "18", "13")
add(S, "CLR", "2", "8", "15", "18", "13")
add(S, "CLI", "0.5", "4", "2", "21", "14")
add(S, "VAN", "2", "16", "30", "0", "0")
add(S, "TET", "4", "16", "30", "19", "14")
add(S, "TMP", "2", "8", "5", "16", "10")
add(S, "RIF", "1", "4", "5", "20", "16")
add(S, "LZD", "4", "8", "30", "21", "20")
T <- "CLSI Streptococci"
add(T, "PEN", "0.06", "2")
add(T, "AMP", "0.25", "2")
add(T, "CRO", "0.5", "2")
add(T, "CTX", "0.5", "2")
add(T, "MEM", "0.25", "1")
add(T, "VAN", "1", "2")
add(T, "ERY", "0.25", "1", "15", "21", "15")
add(T, "AZM", "0.5", "2")
add(T, "CLR", "0.25", "1")
add(T, "CLI", "0.5", "4")
add(T, "TET", "2", "8")
add(T, "LZD", "2", "4")
add(T, "LVX", "2", "8")
add(T, "MXF", "0.5", "2")
N <- "CLSI Enterococci"
add(N, "AMP", "8", "16", "10", "17", "13")
add(N, "PEN", "8", "16")
add(N, "VAN", "4", "32")
add(N, "LZD", "2", "8")
add(N, "TET", "4", "16")
add(N, "ERY", "0.5", "8")
add(N, "CIP", "1", "4")
add(N, "LVX", "1", "4")
P <- "CLSI Pseudomonas"
add(P, "MEM", "2", "8", "10", "23", "19")
add(P, "IPM", "2", "8", "10", "23", "19")
add(P, "CAZ", "8", "32", "30", "18", "14")
add(P, "FEP", "8", "32", "30", "18", "14")
add(P, "AZT", "8", "32")
add(P, "CIP", "0.5", "2")
add(P, "GEN", "4", "16", "10", "15", "12")
add(P, "AMK", "16", "64", "30", "17", "14")
add(P, "TOB", "4", "16", "10", "15", "12")
A <- "CLSI Acinetobacter"
add(A, "SAM", "8", "32")
add(A, "MEM", "2", "8")
add(A, "IPM", "2", "8")
add(A, "CAZ", "8", "32", "30", "18", "14")
add(A, "FEP", "8", "32")
add(A, "CIP", "1", "4")
add(A, "GEN", "4", "16", "10", "15", "12")
add(A, "AMK", "16", "64", "30", "17", "14")
add(A, "TOB", "4", "16", "10", "15", "12")
add(A, "AZT", "8", "32")
add(A, "TET", "4", "16")
G <- "CLSI Neisseria gonorrhoeae"
add(G, "CRO", "0.25", "0.5")
add(G, "CIP", "0.06", "1", "5", "41", "27")
add(G, "TET", "0.25", "2", "30", "38", "30")
add(G, "AZM", "0.5", "2")
add(G, "PEN", "0.06", "2")
put("Breakpoints", do.call(rbind, bps))

panel <- function(title, table, organisms, desc) {
  abx <- unique(bps_df$antibiotic[bps_df$table == table])
  data.frame(title = title, description = desc, method = "diffusion_disk",
             antibiotics = paste(abx, collapse = ";"),
             microorganisms = paste(organisms, collapse = ";"),
             breakpoints_table = table, disk_content = "TRUE", zone_size = "TRUE",
             mic_value = "TRUE", selective_reporting = "FALSE",
             stringsAsFactors = FALSE)
}
bps_df <- do.call(rbind, bps)
put("ASTPanels", rbind(
  panel("Enterobacterales AST panel", E,
        c("Escherichia coli", "Klebsiella pneumoniae", "Salmonella spp.", "Shigella spp."),
        "Disk diffusion and MIC panel for the GLASS Enterobacterales."),
  panel("Staphylococci AST panel", S, "Staphylococcus aureus",
        "Disk diffusion and MIC panel for S. aureus."),
  panel("Streptococci AST panel", T, "Streptococcus pneumoniae",
        "MIC-led panel for S. pneumoniae (oxacillin disk screen)."),
  panel("Enterococci AST panel", N,
        c("Enterococcus faecalis", "Enterococcus faecium"),
        "MIC-led panel for enterococci."),
  panel("Pseudomonas AST panel", P, "Pseudomonas aeruginosa",
        "Disk diffusion and MIC panel for P. aeruginosa."),
  panel("Acinetobacter AST panel", A, "Acinetobacter spp.",
        "Disk diffusion and MIC panel for Acinetobacter spp."),
  panel("Gonococcal AST panel", G, "Neisseria gonorrhoeae",
        "MIC-led panel for N. gonorrhoeae.")))

# ---------------------------------------------------------------------------
# 9. LOINC mapping (curated; partial by design) + embedded codes.
# ---------------------------------------------------------------------------
# keyword, LOINC code, LOINC long common name, canonical UCUM unit.
# High-confidence core clinical chemistry / haematology / coagulation codes.
# Verify against the current LOINC release before clinical use; unmapped
# services (microscopy, culture, serology panels) are intentionally left out.
loinc <- read.csv(text = "keyword,loinc_code,loinc_name,ucum_unit
ldh,2532-0,Lactate dehydrogenase [Enzymatic activity/volume] in Serum or Plasma,U/L
lactate_dehydrogenase_ldh,2532-0,Lactate dehydrogenase [Enzymatic activity/volume] in Serum or Plasma,U/L
serum_albumin,1751-7,Albumin [Mass/volume] in Serum or Plasma,g/dL
serum_amylase,1798-8,Amylase [Enzymatic activity/volume] in Serum or Plasma,U/L
serum_calcium,17861-6,Calcium [Mass/volume] in Serum or Plasma,mg/dL
serum_chloride,2075-0,Chloride [Moles/volume] in Serum or Plasma,mmol/L
serum_creatinine,2160-0,Creatinine [Mass/volume] in Serum or Plasma,mg/dL
serum_potassium,2823-3,Potassium [Moles/volume] in Serum or Plasma,mmol/L
serum_total_protein,2885-2,Protein [Mass/volume] in Serum or Plasma,g/dL
serum_sodium,2951-2,Sodium [Moles/volume] in Serum or Plasma,mmol/L
serum_triglycerides,2571-8,Triglyceride [Mass/volume] in Serum or Plasma,mg/dL
serum_urea,3094-0,Urea nitrogen [Mass/volume] in Serum or Plasma,mg/dL
urate,3084-1,Urate [Mass/volume] in Serum or Plasma,mg/dL
phosphorus,2777-1,Phosphate [Mass/volume] in Serum or Plasma,mg/dL
magnesium,2601-3,Magnesium [Mass/volume] in Serum or Plasma,mg/dL
cholesterol,2093-3,Cholesterol [Mass/volume] in Serum or Plasma,mg/dL
hdl_cholesterol,2085-9,Cholesterol in HDL [Mass/volume] in Serum or Plasma,mg/dL
ldl_cholesterol,2089-1,Cholesterol in LDL [Mass/volume] in Serum or Plasma,mg/dL
total_bilirubin,1975-2,Bilirubin.total [Mass/volume] in Serum or Plasma,mg/dL
direct_bilirubin,1968-7,Bilirubin.direct [Mass/volume] in Serum or Plasma,mg/dL
indirect_bilirubin,1971-1,Bilirubin.indirect [Mass/volume] in Serum or Plasma,mg/dL
alanine_aminotransferase,1742-6,Alanine aminotransferase [Enzymatic activity/volume] in Serum or Plasma,U/L
aspartate_aminotransferase,1920-8,Aspartate aminotransferase [Enzymatic activity/volume] in Serum or Plasma,U/L
alkaline_phosphatase,6768-6,Alkaline phosphatase [Enzymatic activity/volume] in Serum or Plasma,U/L
crp,1988-5,C reactive protein [Mass/volume] in Serum or Plasma,mg/L
creatine_phosphokinase_cpk,2157-6,Creatine kinase [Enzymatic activity/volume] in Serum or Plasma,U/L
ck_mb,13969-1,Creatine kinase.MB [Enzymatic activity/volume] in Serum or Plasma,U/L
hba1c,4548-4,Hemoglobin A1c/Hemoglobin.total in Blood,%
ogtt_fasting,1558-6,Fasting glucose [Mass/volume] in Serum or Plasma,mg/dL
plasma-glucose-random,2345-7,Glucose [Mass/volume] in Serum or Plasma,mg/dL
plasma-glucose-2-hr,1554-5,Glucose [Mass/volume] in Serum or Plasma --2 hours post dose glucose,mg/dL
haemoglobin,718-7,Hemoglobin [Mass/volume] in Blood,g/dL
haematocrit,4544-3,Hematocrit [Volume Fraction] of Blood by Automated count,%
total_white_cell_count,6690-2,Leukocytes [#/volume] in Blood by Automated count,10*3/uL
red_blood_cell_count,789-8,Erythrocytes [#/volume] in Blood by Automated count,10*6/uL
platelet_count,777-3,Platelets [#/volume] in Blood by Automated count,10*3/uL
mean_corpuscular_volume,787-2,MCV [Entitic volume] by Automated count,fL
mean_corpuscular_haemoglobin,785-6,MCH [Entitic mass] by Automated count,pg
mean_corpuscular_haemoglobin_concentration,786-4,MCHC [Mass/volume] by Automated count,g/dL
rdw-cv,788-0,Erythrocyte distribution width [Ratio] by Automated count,%
neutrophils,770-8,Neutrophils/100 leukocytes in Blood by Automated count,%
lymphocytes,736-9,Lymphocytes/100 leukocytes in Blood by Automated count,%
monocytes,5905-5,Monocytes/100 leukocytes in Blood by Automated count,%
eosinophils,711-2,Eosinophils/100 leukocytes in Blood by Automated count,%
basophils,704-7,Basophils/100 leukocytes in Blood by Automated count,%
absolute-neutrophil-count,751-8,Neutrophils [#/volume] in Blood by Automated count,10*3/uL
absolute-lymphocyte-count,731-0,Lymphocytes [#/volume] in Blood by Automated count,10*3/uL
absolute-monocyte-count,742-7,Monocytes [#/volume] in Blood by Automated count,10*3/uL
absolute-eosinophil-count,713-8,Eosinophils [#/volume] in Blood by Automated count,10*3/uL
reticulocytes,60474-4,Reticulocytes [#/volume] in Blood by Automated count,10*3/uL
erythrocyte_sedimentation_rate,30341-2,Erythrocyte sedimentation rate,mm/h
prothrombin_time,5902-2,Prothrombin time,s
activated_partial_prothrombin_time,3173-2,Activated partial thromboplastin time,s
inr,6301-6,INR in Platelet poor plasma by Coagulation assay,{INR}
abg-ph,2744-1,pH of Blood,1
abg-pao2,2703-7,Oxygen [Partial pressure] in Arterial blood,mm[Hg]
abg-paco2,2019-8,Carbon dioxide [Partial pressure] in Arterial blood,mm[Hg]
abg-so2,2708-6,Oxygen saturation in Arterial blood,%
abg-hco3,1963-8,Bicarbonate [Moles/volume] in Arterial blood,mmol/L
abg-base-excess-blood,1925-7,Base excess in Arterial blood by calculation,mmol/L
abg-hb,718-7,Hemoglobin [Mass/volume] in Blood,g/dL
csf_glucose,2342-4,Glucose [Mass/volume] in Cerebral spinal fluid,mg/dL
csf_protein,2880-3,Protein [Mass/volume] in Cerebral spinal fluid,mg/dL
pleural-fliud-protein,2881-1,Protein [Mass/volume] in Pleural fluid,g/dL
synovial-fluid-protein,2884-5,Protein [Mass/volume] in Synovial fluid,g/dL
urine-creatinine,2164-2,Creatinine [Mass/volume] in Urine,mg/dL
urine_for_albumin,14957-5,Albumin [Mass/volume] in Urine,mg/dL
urine_protein_24_hours,2166-7,Protein [Mass/time] in 24 hour Urine,mg/(24.h)
urine-protein-2,2888-6,Protein [Mass/volume] in Urine,mg/dL
hbsag,5195-3,Hepatitis B virus surface Ag [Presence] in Serum by Immunoassay,1
anti_hcv,22327-1,Hepatitis C virus Ab [Presence] in Serum or Plasma by Immunoassay,1
hiv,7918-6,HIV 1+2 Ab [Presence] in Serum or Plasma by Immunoassay,1
blood_grouping_abo,883-9,ABO group [Type] in Blood,1
blood_grouping_rhesus_d_antigen,10331-7,Rh D Ag [Type] in Blood,1
", stringsAsFactors = FALSE, colClasses = "character")
write.csv(loinc, "inst/extdata/loinc-mapping.csv", row.names = FALSE)
say("LOINC mappings:", nrow(loinc))
# Embed the code in the service description (documented convention).
asvc <- sheets$AnalysisServices
hit <- match(asvc$keyword, loinc$keyword)
mapped <- !is.na(hit)
asvc$description[mapped] <- paste0(
  trimws(asvc$description[mapped]),
  ifelse(nzchar(trimws(asvc$description[mapped])), " | ", ""),
  "LOINC: ", loinc$loinc_code[hit[mapped]])
sheets$AnalysisServices <- asvc
say("Services with embedded LOINC code:", sum(mapped))
unmapped <- setdiff(loinc$keyword, asvc$keyword)
if (length(unmapped)) say("LOINC rows with no matching service:", paste(unmapped, collapse = ", "))

# ---------------------------------------------------------------------------
# 10. Write every sheet as CSV in template column order.
# ---------------------------------------------------------------------------
spec_cols <- function(sheet) {
  spec <- Filter(function(s) identical(s$sheet, sheet), workbook_sheets())
  if (length(spec)) return(sheet_columns(spec[[1L]]))
  cs <- Filter(function(c) identical(c$sheet, sheet), child_sheet_specs())
  if (length(cs)) return(cs[[1L]]$columns)
  stop("Unknown sheet: ", sheet)
}
all_sheets <- c(vapply(workbook_sheets(), function(s) s$sheet, character(1)),
                vapply(child_sheet_specs(), function(c) c$sheet, character(1)))
missing <- setdiff(all_sheets, names(sheets))
if (length(missing)) stop("Sheets not built: ", paste(missing, collapse = ", "))
for (nm in all_sheets) {
  df <- sheets[[nm]]
  cols <- spec_cols(nm)
  unknown <- setdiff(names(df), cols)
  if (length(unknown)) stop("Sheet ", nm, " has unknown columns: ", paste(unknown, collapse = ", "))
  df[] <- lapply(df, function(x) { x <- as.character(x); x[is.na(x)] <- ""; x })
  for (cc in setdiff(cols, names(df))) df[[cc]] <- ""
  df <- df[, cols, drop = FALSE]
  write.csv(df, file.path(out_dir, paste0(nm, ".csv")), row.names = FALSE, na = "")
}
say("Wrote", length(all_sheets), "sheet CSVs to", out_dir)
if (length(dropped_refs)) {
  say("References dropped (not shipped services):")
  for (d in unique(dropped_refs)) say("  ", d)
}
close(rpt)
cat("Report:", report, "\n")
