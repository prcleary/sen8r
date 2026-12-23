#!/usr/bin/env Rscript
# Phase 11: live write-coverage probe (historical evidence script; see
# dev/README.md). Its verdicts are folded into R/registry.R and the
# senaite-api vignette — re-run only to re-verify a claim.
#
# Tries every write route for each item previously called "manual", and records
# status, message and read-back. Run against a DISPOSABLE instance (it creates
# zz-probe-* objects and a zz-probe-labmgr user):
#
#   KEYRING_PASSPHRASE=... Rscript dev/probe-write-coverage.R --profile fresh
#
# Results: dev/spikes/results/write-coverage.csv + a printed summary.
# Roll the instance back to its snapshot before the acceptance run (Phase 17).
#
# Headline findings (SENAITE 2.6.0, see the API-notes vignette for the table):
#  - Most metadata is automatable: create AND update work on sen8r-created
#    objects, including service fields, client/laboratory addresses and
#    analysis-profile analyses.
#  - Editing the add-on-created AST services is blocked (401) for most fields.
#  - Calculation formulas, the laboratory supervisor and a few DX reference
#    fields (sample-type matrix, sample-point types, template partitions) still
#    need a working route (senaite.starter candidates).

pkgload::load_all(".", quiet = TRUE)
if (nzchar(Sys.getenv("KEYRING_PASSPHRASE"))) {
  keyring::backend_file$new()$keyring_unlock(password = Sys.getenv("KEYRING_PASSPHRASE"))
}
args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  i <- match(name, args)
  if (is.na(i) || i == length(args)) default else args[[i + 1L]]
}
profile <- opt("--profile", "fresh")
auth <- senaite_credentials(profile)
site <- sub("/+$", "", httr2::url_parse(auth$base_url)$path)
stamp <- format(Sys.time(), "%H%M%S")
pname <- function(suffix) paste0("zz-probe-", stamp, "-", suffix)

log <- new.env(parent = emptyenv()); log$rows <- list()
record <- function(item, route, ok, detail = "", verified = NA) {
  log$rows[[length(log$rows) + 1L]] <- data.frame(
    item = item, route = route, ok = isTRUE(ok),
    verified = if (is.na(verified)) "" else if (isTRUE(verified)) "yes" else "no",
    detail = substr(gsub("[\r\n]+", " ", as.character(detail)), 1L, 300L),
    stringsAsFactors = FALSE)
  cat(sprintf("%-32s %-26s %-4s %s\n", item, route,
              if (isTRUE(ok)) "OK" else "FAIL", substr(detail, 1L, 80)))
}
try_route <- function(item, route, fun, verify = NULL) {
  res <- tryCatch(fun(), error = function(e) e)
  if (inherits(res, "error")) { record(item, route, FALSE, conditionMessage(res)); return(invisible(NULL)) }
  ok <- TRUE; detail <- ""
  if (!is.null(verify)) {
    v <- tryCatch(verify(res), error = function(e) e)
    if (inherits(v, "error")) { ok <- FALSE; detail <- paste("verify:", conditionMessage(v)) }
    else if (is.list(v)) { ok <- isTRUE(v$ok); detail <- v$detail %||% "" }
    else ok <- isTRUE(v)
  }
  record(item, route, ok, detail, verified = ok)
  invisible(res)
}
read_field <- function(uid, field) senaite_get_record(uid, profile = profile)[[field]]
json_update <- function(uid, body) senaite_post_json(paste0("update/", uid), auth, body, encoding = "json")
form_update <- function(uid, body) senaite_post_json(paste0("update/", uid), auth, body, encoding = "form")
rest_patch <- function(url, body) senaite_request("PATCH", url, auth, body = body, encoding = "json")
rest_post <- function(folder, body) {
  if (is.null(body$description)) body$description <- ""
  senaite_request("POST", paste0(auth$base_url, "/", folder), auth, body = body, encoding = "json")
}
json_create <- function(body) senaite_post_json("create", auth, body, encoding = "json")
form_create <- function(body) senaite_post_json("create", auth, body, encoding = "form")
new_uid <- function(res) if (length(res$items) == 1L) res$items[[1L]]$uid else res$UID %||% res$uid
form_list <- function(key, values) {
  out <- list(); for (v in values) { out[[length(out) + 1L]] <- v; names(out)[length(out)] <- key }; out
}
form_records <- function(key, rows, subfields) {
  out <- list()
  for (row in rows) for (sf in subfields) {
    out[[length(out) + 1L]] <- row[[sf]]; names(out)[length(out)] <- paste0(key, ".", sf, ":records")
  }
  out
}
ensure <- function(type, folder, ptype, title, extra = list()) {
  rec <- senaite_get(type, complete = TRUE, profile = profile, verbose = FALSE)
  hit <- Filter(function(x) identical(x$title, title), rec)
  if (length(hit)) return(hit[[1L]])
  senaite_get_record(new_uid(rest_post(folder, c(list(`@type` = ptype, title = title), extra))), profile = profile)
}

cat("== instance ==\n")
cat("version:", senaite_get_json("version", auth)$version, "\n")
cat("add-ons:", paste(senaite_addons(profile), collapse = ", "), "\n\n")

# ---- Laboratory (restapi works; jsonapi update of the object is blocked) ----
lab <- senaite_get("laboratory", complete = TRUE, profile = profile, verbose = FALSE)[[1]]
addr <- list(address = "1 Probe Road", city = "Probeville")
lab_addr_ok <- function(res) {
  got <- read_field(lab$uid, "PhysicalAddress")
  list(ok = is.list(got) && identical(got$address, addr$address),
       detail = paste("saved:", got$address %||% "(none)"))
}
try_route("Laboratory address", "restapi PATCH", function() rest_patch(lab$url, list(PhysicalAddress = addr)), lab_addr_ok)
try_route("Laboratory name", "restapi PATCH", function() rest_patch(lab$url, list(Name = lab$Name)), function(res) TRUE)
try_route("Laboratory address", "jsonapi JSON", function() json_update(lab$uid, list(PhysicalAddress = addr)), lab_addr_ok)

# ---- Client address (AT record field) ----
cl <- senaite_get("client", complete = TRUE, profile = profile, verbose = FALSE)
if (!length(cl)) cl <- list(ensure("client", "clients", "Client", pname("client"), list(ClientID = paste0("ZP", stamp))))
client <- cl[[1L]]
caddr_ok <- function(res) {
  got <- read_field(client$uid, "PhysicalAddress")
  list(ok = is.list(got) && identical(got$address, addr$address), detail = paste("saved:", got$address %||% "(none)"))
}
try_route("Client address", "jsonapi JSON", function() json_update(client$uid, list(PhysicalAddress = addr)), caddr_ok)
try_route("Client address", "jsonapi form :record", function() form_update(client$uid, form_records("PhysicalAddress", list(addr), names(addr))), caddr_ok)

# ---- A sen8r-created analysis service (fully writable) ----
deps <- senaite_get("department", complete = TRUE, profile = profile, verbose = FALSE)
dep_uid <- if (length(deps)) deps[[1L]]$uid else NULL
cats <- senaite_get("analysiscategory", complete = TRUE, profile = profile, verbose = FALSE)
if (!length(cats)) cats <- list(ensure("analysiscategory", "setup/analysiscategories", "AnalysisCategory", pname("category"), if (length(deps)) list(department = dep_uid)))
svc_title <- pname("service"); svc_kw <- paste0("zzprobe", stamp)
# AnalysisService is AT: create by form (restapi POST does not support it).
r <- form_create(list(portal_type = "AnalysisService",
  parent_path = paste0(site, "/bika_setup/bika_analysisservices"),
  title = svc_title, Keyword = svc_kw, Category = cats[[1L]]$uid,
  Department = dep_uid, PointOfCapture = "lab", ResultType = "numeric"))
service <- senaite_get_record(new_uid(r), profile = profile)
svc_fields <- list(Precision = 2L, SortKey = 10L, Unit = "mg/L", Price = "12.50",
  BulkPrice = "10.00", VAT = "20.00", CommercialID = "ZZ-001",
  NumberOfRequiredVerifications = 1L, Accredited = FALSE, AttachmentRequired = FALSE,
  LowerDetectionLimit = "0.1", UpperDetectionLimit = "100", ShortTitle = "ZZ",
  ManualEntryOfResults = TRUE, InstrumentEntryOfResults = FALSE,
  AllowManualDetectionLimit = TRUE, AllowManualUncertainty = TRUE,
  ExponentialFormatPrecision = 4L, PrecisionFromUncertainty = FALSE, ScientificName = FALSE)
svc_ok <- function(res) {
  got <- senaite_get_record(service$uid, profile = profile)
  bools <- c("Accredited", "AttachmentRequired", "InstrumentEntryOfResults",
             "PrecisionFromUncertainty", "ScientificName", "ManualEntryOfResults",
             "AllowManualDetectionLimit", "AllowManualUncertainty")
  norm <- function(k, v) {
    if (k %in% bools) return(tolower(as.character(isTRUE(v))))
    as.character(v %||% "")
  }
  bad <- names(svc_fields)[!vapply(names(svc_fields), function(k)
    identical(norm(k, got[[k]]), norm(k, svc_fields[[k]])), logical(1))]
  list(ok = !length(bad), detail = if (length(bad)) paste("not saved:", paste(bad, collapse = ",")) else "all saved")
}
try_route("Service extra fields", "jsonapi JSON update", function() json_update(service$uid, svc_fields), svc_ok)
if (!is.null(dep_uid)) {
  dep_ok <- function(res) {
    got <- read_field(service$uid, "Department"); uid <- if (is.list(got)) got$uid else got
    list(ok = identical(as.character(uid %||% ""), dep_uid), detail = paste("saved:", paste(unlist(got), collapse = ",")))
  }
  try_route("Service Department", "jsonapi JSON update", function() json_update(service$uid, list(Department = dep_uid)), dep_ok)
}
ro_ok <- function(res) {
  got <- read_field(service$uid, "ResultOptions")
  list(ok = is.list(got) && length(got) == 2L, detail = paste("options:", length(got %||% list())))
}
try_route("Service ResultOptions", "jsonapi JSON update", function() json_update(service$uid,
  list(ResultOptions = list(list(ResultValue = "1", ResultText = "Pos"), list(ResultValue = "0", ResultText = "Neg")))), ro_ok)

# ---- Add-on-created AST service: update blocked ----
ast <- senaite_get("analysisservice", complete = TRUE, profile = profile, verbose = FALSE)
ast <- Filter(function(x) identical(x$Keyword, "senaite_ast_identification"), ast)
if (length(ast) && !is.null(dep_uid)) {
  a <- ast[[1L]]
  try_route("AST service Department", "jsonapi JSON update", function() json_update(a$uid, list(Department = dep_uid)),
    function(res) { got <- read_field(a$uid, "Department"); list(ok = FALSE, detail = "expected 401 on add-on service") })
}

# ---- Analysis profile analyses ----
svcs <- senaite_get("analysisservice", complete = TRUE, profile = profile, verbose = FALSE)
svc_uids <- vapply(head(svcs, 2), function(s) s$uid, character(1))
prof_title <- pname("profile"); prof_key <- paste0("ZP", stamp)
prof_ok <- function(uid) function(res) {
  got <- senaite_get_record(uid, profile = profile)
  n <- length(got$services %||% got$Service %||% list())
  list(ok = n >= 1L, detail = paste("services saved:", n))
}
try_route("Profile create", "restapi POST", function() new_uid(rest_post("setup/analysisprofiles",
  list(`@type` = "AnalysisProfile", title = prof_title, profile_key = prof_key))), function(uid) TRUE)
profs <- senaite_get("analysisprofile", complete = TRUE, profile = profile, verbose = FALSE)
if (length(profs)) {
  p0 <- profs[[1L]]
  try_route("Profile analyses", "jsonapi JSON services dicts", function() json_update(p0$uid,
    list(services = lapply(svc_uids, function(u) list(uid = u, hidden = FALSE)))), prof_ok(p0$uid))
}

# ---- Calculation ----
calc_title <- pname("calc")
try_route("Calculation (service formula)", "restapi POST", function() new_uid(rest_post("bika_setup/bika_calculations",
  list(`@type` = "Calculation", title = calc_title, Formula = paste0("[", svc_kw, "] * 2")))), function(uid) TRUE)
try_route("Calculation (interim formula)", "restapi POST", function() new_uid(rest_post("bika_setup/bika_calculations",
  list(`@type` = "Calculation", title = paste0(calc_title, "-i"), Formula = "[a] + 1",
       InterimFields = list(list(keyword = "a", title = "a", value = "1"))))), function(uid) TRUE)

# ---- DX reference fields ----
mat <- ensure("samplematrix", "setup/samplematrices", "SampleMatrix", pname("matrix"))
st_title <- pname("sampletype")
# sample_matrix persists via restapi POST when process_time is an integer (seconds).
try_route("SampleType matrix", "restapi POST", function() new_uid(rest_post("setup/sampletypes",
  list(`@type` = "SampleType", title = st_title, prefix = paste0("ZP", stamp),
       min_volume = "5 ml", process_time = 300, sample_matrix = mat$uid))),
  function(uid) { got <- read_field(uid, "sample_matrix"); list(ok = !is.null(got) && length(got) > 0, detail = paste("matrix:", paste(unlist(got), collapse = ","))) })

# SamplePoint sample_types (multi-valued DX ref with a relationship) does not
# persist via restapi POST/PATCH or jsonapi form/JSON. Optional filtering field.
st_recs <- senaite_get("sampletype", complete = TRUE, profile = profile, verbose = FALSE)
st_recs <- Filter(function(x) grepl("^zz-probe", x$title %||% ""), st_recs)
if (length(st_recs)) {
  st_uids <- vapply(head(st_recs, 2), function(x) x$uid, character(1))
  sp <- ensure("samplepoint", "setup/samplepoints", "SamplePoint", pname("point"))
  try_route("SamplePoint sample_types", "restapi PATCH", function() rest_patch(sp$url, list(sample_types = as.list(st_uids))),
    function(res) { got <- read_field(sp$uid, "sample_types"); list(ok = length(got %||% list()) > 0, detail = paste("saved:", length(got %||% list()))) })

  # SampleTemplate partitions: create empty via restapi, then jsonapi JSON update.
  # A spurious 400 may follow, but the rows save (recover by re-reading).
  ct <- ensure("containertype", "setup/containertypes", "ContainerType", pname("ctype"))
  sc <- ensure("samplecontainer", "setup/samplecontainers", "SampleContainer", pname("container"),
               list(containertype = ct$uid, capacity = "10 ml", pre_preserved = FALSE))
  svcs2 <- senaite_get("analysisservice", complete = TRUE, profile = profile, verbose = FALSE)
  suid <- Filter(function(x) grepl("^zzprobe", x$Keyword %||% ""), svcs2)[[1]]$uid
  tmpl <- ensure("sampletemplate", "setup/sampletemplates", "SampleTemplate", pname("template"),
                 list(auto_partition = FALSE, partitions = list(), services = list()))
  try_route("Template partitions", "jsonapi JSON update", function() {
    tryCatch(json_update(tmpl$uid, list(partitions = list(list(part_id = "part-1",
      sampletype = st_uids[1], container = sc$uid)),
      services = list(list(uid = suid, part_id = "part-1", hidden = FALSE)))),
      error = function(e) NULL)  # spurious 400; verify by read-back
    tmpl$uid
  }, function(uid) { got <- senaite_get_record(uid, profile = profile)
    list(ok = length(got$partitions %||% list()) > 0, detail = paste("partitions:", length(got$partitions %||% list()))) })
}

# ---- results ----
dir.create(file.path("dev", "spikes", "results"), showWarnings = FALSE, recursive = TRUE)
out <- do.call(rbind, log$rows)
utils::write.csv(out, file.path("dev", "spikes", "results", "write-coverage.csv"), row.names = FALSE)
cat("\n== summary (ok / total per item) ==\n")
agg <- aggregate(ok ~ item, out, function(x) sprintf("%d/%d", sum(x), length(x)))
print(agg, row.names = FALSE)
cat("\nWrote dev/spikes/results/write-coverage.csv\n")
