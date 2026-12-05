# Phase 1, spike 3: updates.
#
# - jsonapi POST update/<uid> for DX and AT types
# - the reported false "must be unique" errors (Department, Antibiotic,
#   Microorganism)
# - plone.restapi PATCH as a DX fallback
# - the single Laboratory object
# - site settings: bika_setup (AT), setup (DX) and the Plone registry
#
# Every changed setting is restored afterwards. Run from the package root:
#   KEYRING_PASSPHRASE=... SEN8R_SPIKE_CONFIRM=1 Rscript dev/spikes/03-updates.R

source(file.path("dev", "spikes", "spike-helpers.R"))
auth <- spike_confirm_target(spike_auth())
SPIKE <- "03-updates"
records <- list()

# Record an update attempt: send, read back, verify a field. `url` is used for
# restapi PATCH; otherwise jsonapi update/<uid>.
upd <- function(question, method, uid, endpoint, fields, encoding = "json",
                url = NULL, check = NULL) {
  res <- if (identical(method, "restapi-patch")) {
    spike_http("PATCH", url, auth, fields, "json")
  } else {
    spike_update(auth, uid, fields, encoding)
  }
  saved <- spike_read(auth, uid, endpoint)
  records[[paste0(question, "-", method)]] <<- saved
  v <- if (!is.null(check)) check(saved, res) else list(ok = res$status %in% c(200, 201),
                                                       detail = paste("HTTP", res$status))
  # A write can report an error yet still persist; note the read-back verdict.
  spike_record(SPIKE, question, method, endpoint, uid, res$status, v$ok, v$detail)
  invisible(saved)
}

# 1. Department (DX): create by form, then update ----------------------------

mgr <- spike_create(auth, "LabContact", "/senaite/bika_setup/bika_labcontacts",
  list(Firstname = "Spike", Surname = spike_name("m")), "form")
mgr_uid <- spike_uid(mgr)
dep_code <- spike_code(1)
dep <- spike_create(auth, "Department", "setup/departments",
  list(title = spike_name("dep"), DepartmentID = dep_code, Manager = mgr_uid), "form")
dep_uid <- spike_uid(dep)
dep_url <- spike_read(auth, dep_uid, "department")$url
stopifnot(!is.null(dep_uid))

upd("dep-title", "jsonapi-form", dep_uid, "department",
    list(title = spike_name("dep-form")), "form",
    check = function(s, r) list(ok = identical(s$title, spike_name("dep-form")),
                                detail = paste("title=", s$title)))
upd("dep-title", "jsonapi-json-snake", dep_uid, "department",
    list(title = spike_name("dep-json")), "json",
    check = function(s, r) list(ok = identical(s$title, spike_name("dep-json")),
                                detail = paste("title=", s$title)))
# Re-send the SAME natural key: does validation raise a false uniqueness error?
upd("dep-same-key", "jsonapi-form", dep_uid, "department",
    list(title = spike_name("dep-key"), DepartmentID = dep_code), "form",
    check = function(s, r) list(ok = identical(s$title, spike_name("dep-key")),
                                detail = paste0("HTTP ", r$status, " ",
                                  substr(trimws(r$text), 1, 90))))
upd("dep-title", "restapi-patch", dep_uid, "department",
    list(title = spike_name("dep-patch")), url = dep_url,
    check = function(s, r) list(ok = identical(s$title, spike_name("dep-patch")),
                                detail = paste("title=", s$title)))

# 2. LabContact (AT): update -------------------------------------------------

lc <- spike_create(auth, "LabContact", "/senaite/bika_setup/bika_labcontacts",
  list(Firstname = "Spike", Surname = spike_name("lc")), "form")
lc_uid <- spike_uid(lc)
upd("labcontact-surname", "jsonapi-json-camel", lc_uid, "labcontact",
    list(Surname = spike_name("lc-upd")), "json",
    check = function(s, r) list(ok = identical(s$Surname, spike_name("lc-upd")),
                                detail = paste("Surname=", s$Surname)))

# 3. Antibiotic & Microorganism: false uniqueness on update ------------------
# jsonapi create fails for these (false uniqueness), so create via restapi.

ac_uid <- spike_http("GET", api_url("antibioticclass", auth, list(limit = 1)), auth)$json$items[[1]]$uid
ab <- spike_rest_create(auth, "bika_setup/antibiotics",
  list(`@type` = "Antibiotic", title = spike_name("ab"), description = "",
       abbreviation = spike_code(2), antibiotic_class = ac_uid,
       extrapolated_antibiotics = list()))
ab_uid <- spike_uid(ab)
if (is.null(ab_uid)) stop("Antibiotic create failed: ", substr(ab$text, 1, 200), call. = FALSE)
ab_rec <- spike_read(auth, ab_uid, "antibiotic")
upd("antibiotic-title", "jsonapi-json-snake", ab_uid, "antibiotic",
    list(title = spike_name("ab-upd")), "json",
    check = function(s, r) {
      persisted <- identical(s$title, spike_name("ab-upd"))
      list(ok = persisted, detail = paste0("HTTP ", r$status,
        if (persisted && r$status == 400) " false-uniqueness error BUT title persisted;" else "",
        " ", substr(trimws(r$text), 1, 70)))
    })
upd("antibiotic-title", "restapi-patch", ab_uid, "antibiotic",
    list(title = spike_name("ab-patch")), url = ab_rec$url,
    check = function(s, r) list(ok = identical(s$title, spike_name("ab-patch")),
                                detail = paste("title=", s$title)))

mc <- spike_rest_create(auth, "bika_setup/microorganism_categories",
  list(`@type` = "MicroorganismCategory", title = spike_name("mcat"), description = ""))
mc_uid <- spike_uid(mc)
mo <- spike_rest_create(auth, "bika_setup/microorganisms",
  list(`@type` = "Microorganism", title = spike_name("mo"), description = "",
       category = mc_uid, gram_stain = "gram-", shape = "coccus"))
mo_uid <- spike_uid(mo)
if (is.null(mo_uid)) stop("Microorganism create failed: ", substr(mo$text, 1, 200), call. = FALSE)
mo_rec <- spike_read(auth, mo_uid, "microorganism")
upd("microorganism-title", "jsonapi-json-snake", mo_uid, "microorganism",
    list(title = spike_name("mo-upd")), "json",
    check = function(s, r) list(ok = identical(s$title, spike_name("mo-upd")),
                                detail = paste0("HTTP ", r$status, " ",
                                  substr(trimws(r$text), 1, 90))))
upd("microorganism-title", "restapi-patch", mo_uid, "microorganism",
    list(title = spike_name("mo-patch")), url = mo_rec$url,
    check = function(s, r) list(ok = identical(s$title, spike_name("mo-patch")),
                                detail = paste("title=", s$title)))

# 3b. Update each field kind with its verified method ------------------------
# Confirms the create-matrix encodings also apply to updates via the same
# transport (jsonapi update/<uid> or restapi PATCH).

ab_uids <- vapply(spike_http("GET", api_url("antibiotic", auth, list(limit = 5000)), auth)$json$items,
                  function(x) x$uid, character(1))

# boolean (SampleContainer): JSON update
sc <- spike_create(auth, "SampleContainer", "setup/samplecontainers",
  list(title = spike_name("sc"), capacity = "10 ml", pre_preserved = FALSE,
       security_seal_intact = FALSE), "json")
sc_uid <- spike_uid(sc)
upd("update-boolean", "jsonapi-json-snake", sc_uid, "samplecontainer",
    list(security_seal_intact = TRUE), "json",
    check = function(s, r) list(ok = isTRUE(s$security_seal_intact),
                                detail = paste("security_seal_intact=", s$security_seal_intact)))

# number (SubGroup): JSON update with a non-integer float
sg <- spike_create(auth, "SubGroup", "setup/subgroups",
  list(title = spike_name("sg"), sort_key = 1.5), "json")
sg_uid <- spike_uid(sg)
upd("update-number", "jsonapi-json-snake", sg_uid, "subgroup",
    list(sort_key = 9.5), "json",
    check = function(s, r) list(ok = identical(as.numeric(s$sort_key), 9.5),
                                detail = paste("sort_key=", s$sort_key)))

# single reference (Department manager): restapi PATCH
dep2_code <- spike_code(5)
dep2 <- spike_create(auth, "Department", "setup/departments",
  list(title = spike_name("dep2"), DepartmentID = dep2_code, Manager = mgr_uid), "form")
dep2_uid <- spike_uid(dep2)
dep2_url <- spike_read(auth, dep2_uid, "department")$url
mgr2 <- spike_create(auth, "LabContact", "/senaite/bika_setup/bika_labcontacts",
  list(Firstname = "Spike", Surname = spike_name("mgr2")), "form")
mgr2_uid <- spike_uid(mgr2)
upd("update-single-ref", "restapi-patch", dep2_uid, "department",
    list(manager = mgr2_uid), url = dep2_url,
    check = function(s, r) list(ok = is.list(s$manager) && identical(s$manager$uid, mgr2_uid),
                                detail = paste("manager=", if (is.list(s$manager)) s$manager$uid else "none")))

# multiple references (Antibiotic extrapolated): restapi PATCH
ab2 <- spike_rest_create(auth, "bika_setup/antibiotics",
  list(`@type` = "Antibiotic", title = spike_name("ab2"), description = "",
       abbreviation = spike_code(6), antibiotic_class = ac_uid,
       extrapolated_antibiotics = list()))
ab2_uid <- spike_uid(ab2)
ab2_url <- spike_read(auth, ab2_uid, "antibiotic")$url
upd("update-multi-ref", "restapi-patch", ab2_uid, "antibiotic",
    list(extrapolated_antibiotics = as.list(ab_uids[1:2])), url = ab2_url,
    check = function(s, r) {
      got <- s$extrapolated_antibiotics
      uids <- if (is.list(got)) vapply(got, function(x) if (is.list(x)) x$uid else x, character(1)) else got
      list(ok = setequal(uids, ab_uids[1:2]), detail = paste("n=", length(uids)))
    })

# data grid (WorksheetTemplate layout): restapi PATCH with a full row
wt <- spike_create(auth, "WorksheetTemplate", "setup/worksheettemplates",
  list(title = spike_name("wt"), template_layout = list(
    list(pos = 1L, type = "a", blank_ref = list(), control_ref = list(),
         reference_proxy = NULL, dup_proxy = NULL, dup = NULL))), "json")
wt_uid <- spike_uid(wt)
wt_url <- spike_read(auth, wt_uid, "worksheettemplate")$url
upd("update-data-grid", "restapi-patch", wt_uid, "worksheettemplate",
    list(template_layout = list(
      list(pos = 1L, type = "a", blank_ref = list(), control_ref = list(),
           reference_proxy = NULL, dup_proxy = NULL, dup = NULL),
      list(pos = 2L, type = "d", blank_ref = list(), control_ref = list(),
           reference_proxy = NULL, dup_proxy = NULL, dup = NULL))), url = wt_url,
    check = function(s, r) list(ok = is.list(s$template_layout) && length(s$template_layout) == 2,
                                detail = paste("rows=", if (is.list(s$template_layout)) length(s$template_layout) else 0)))

# 4. Laboratory (AT singleton) ----------------------------------------------
# jsonapi update/<uid> is blocked (401, like bika_setup); restapi PATCH works.

lab <- spike_http("GET", api_url("laboratory", auth, list(complete = "yes")), auth)$json
lab_rec <- if (!is.null(lab$items)) lab$items[[1]] else lab
lab_uid <- lab_rec$uid
lab_old_title <- lab_rec$title
upd("laboratory-title", "jsonapi-json-camel", lab_uid, "laboratory",
    list(title = spike_name("lab")), "json",
    check = function(s, r) list(ok = FALSE,
                                detail = paste0("HTTP ", r$status, " ", substr(trimws(r$text), 1, 70))))
lab_url <- spike_rest_get(auth, "bika_setup/laboratory")$json[["@id"]]
p <- spike_rest_patch(auth, "bika_setup/laboratory", list(title = spike_name("lab")))
lab_now <- spike_rest_get(auth, "bika_setup/laboratory")$json$title
spike_record(SPIKE, "laboratory-title", "restapi-patch", "laboratory", lab_uid,
             p$status, identical(lab_now, spike_name("lab")), paste("title=", lab_now))
invisible(spike_rest_patch(auth, "bika_setup/laboratory", list(title = lab_old_title)))

# 5. Site settings -----------------------------------------------------------
#
# bika_setup (AT) rejects jsonapi update/<uid> (401 "Update ... not allowed"),
# and jsonapi setup?complete=yes hits a RichText serialization bug. Both
# settings objects ARE writable through plone.restapi PATCH.

# bika_setup (AT): jsonapi update is blocked; restapi PATCH works.
bs <- spike_http("GET", api_url("bikasetup", auth, list(complete = "yes")), auth)$json
bs_rec <- if (!is.null(bs$items)) bs$items[[1]] else bs
bs_uid <- bs_rec$uid
bs_old <- bs_rec$AutoLogOff
upd("bikasetup-autologoff", "jsonapi-json-camel", bs_uid, "bikasetup",
    list(AutoLogOff = 99), "json",
    check = function(s, r) list(ok = FALSE,
                                detail = paste0("HTTP ", r$status, " ", substr(trimws(r$text), 1, 80))))
bs_rest <- spike_rest_get(auth, "bika_setup")
p <- spike_rest_patch(auth, "bika_setup", list(AutoLogOff = 99))
bs_now <- spike_rest_get(auth, "bika_setup")$json$AutoLogOff
spike_record(SPIKE, "bikasetup-autologoff", "restapi-patch", "bika_setup", bs_uid,
             p$status, identical(as.character(bs_now), "99"), paste("AutoLogOff=", bs_now))
invisible(spike_rest_patch(auth, "bika_setup", list(AutoLogOff = bs_old)))

# setup (DX): restapi GET/PATCH (jsonapi complete=yes errors on a RichText field).
su <- spike_rest_get(auth, "setup")
setup_uid <- su$json$UID
setup_url <- su$json[["@id"]]
setup_old <- su$json$show_lab_name_in_login
p2 <- spike_rest_patch(auth, "setup", list(show_lab_name_in_login = !isTRUE(setup_old)))
setup_now <- spike_rest_get(auth, "setup")$json$show_lab_name_in_login
spike_record(SPIKE, "setup-showlabname", "restapi-patch", "setup", setup_uid,
             p2$status, identical(isTRUE(setup_now), !isTRUE(setup_old)),
             paste("show_lab_name_in_login=", setup_now))
invisible(spike_rest_patch(auth, "setup", list(show_lab_name_in_login = setup_old)))

# Plone registry (senaite.patient)
reg_key <- "senaite.patient.gender_visible"
reg_old_val <- spike_rest_get(auth, paste0("@registry/", reg_key))$json
new_val <- !isTRUE(reg_old_val)
res <- spike_rest_patch(auth, "@registry", setNames(list(new_val), reg_key))
reg_now <- spike_rest_get(auth, paste0("@registry/", reg_key))$json
spike_record(SPIKE, "registry-gender-visible", "restapi-patch", "@registry", NA,
             res$status, identical(isTRUE(reg_now), new_val),
             paste("set", new_val, "read", reg_now))
invisible(spike_rest_patch(auth, "@registry", setNames(list(reg_old_val), reg_key)))

spike_save(SPIKE)
spike_save_records(SPIKE, records)
message("\nDone. Inspect dev/spikes/results/", SPIKE, ".csv and -records.json")