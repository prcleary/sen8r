# Phase 1, spike 1: Dexterity write matrix.
#
# For one DX type per field kind, try every create method and read the object
# back to see which fields actually saved. Methods:
#   M1 jsonapi JSON, snake_case (DX schema) keys
#   M2 jsonapi JSON, CamelCase setter keys
#   M3 jsonapi form, CamelCase keys
#   M4 jsonapi form, :list / :records marshalling (multi-valued fields only)
#   M5 plone.restapi POST <folder>, JSON with @type, snake_case keys
#
# Run from the package root:
#   KEYRING_PASSPHRASE=... SEN8R_SPIKE_CONFIRM=1 Rscript dev/spikes/01-dx-write-matrix.R

source(file.path("dev", "spikes", "spike-helpers.R"))
auth <- spike_confirm_target(spike_auth())
SPIKE <- "01-dx-write-matrix"
records <- list()

# Prerequisites -------------------------------------------------------------

# A lab contact to be the department manager.
contact <- spike_create(auth, "LabContact", "/senaite/bika_setup/bika_labcontacts",
  list(Firstname = "Spike", Surname = spike_name("mgr"),
       EmailAddress = paste0(spike_name("mgr"), "@example.org")), "form")
manager_uid <- contact$json$items[[1]]$uid
stopifnot(!is.null(manager_uid))

# Existing antibiotics and a class, as reference targets.
ab_col <- spike_http("GET", api_url("antibiotic", auth, list(complete = "yes", limit = 5000)), auth)
ab_uids <- vapply(ab_col$json$items, function(x) x$uid, character(1))
ac_col <- spike_http("GET", api_url("antibioticclass", auth, list(complete = "yes", limit = 100)), auth)
class_uid <- ac_col$json$items[[1]]$uid

# Attempt driver ------------------------------------------------------------

# spec: kind, portal_type, folder, endpoint, snake, camel, expected,
#       marshalled (form body for M4 or NULL), grid (custom verify fn or NULL)
run_spec <- function(spec) {
  message("\n== ", spec$kind, " (", spec$portal_type, ") ==")
  methods <- list(
    M1 = function(i) spike_create(auth, spec$portal_type, spec$folder, spec$snake(i), "json"),
    M2 = function(i) spike_create(auth, spec$portal_type, spec$folder, spec$camel(i), "json"),
    M3 = function(i) spike_create(auth, spec$portal_type, spec$folder,
                                  if (!is.null(spec$form3)) spec$form3(i) else spec$camel(i), "form"),
    M4 = function(i) if (is.null(spec$marshalled)) NULL else
      spike_http("POST", api_url("create", auth), auth,
                 c(list(portal_type = spec$portal_type, parent_path = spec$folder),
                   spec$marshalled(i)), "form"),
    M5 = function(i) {
      fields <- spec$snake(i)
      if (is.null(fields$description)) fields$description <- ""
      spike_rest_create(auth, spec$folder, c(list(`@type` = spec$portal_type), fields))
    }
  )
  for (m in names(methods)) {
    label <- paste0(spec$kind, "-", m)
    if (m == "M4" && is.null(spec$marshalled)) {
      spike_record(SPIKE, spec$kind, m, detail = "n/a (no multi-valued field)")
      next
    }
    res <- methods[[m]](label)
    uid <- spike_uid(res)
    if (res$status %in% c(200, 201) && !is.null(uid)) {
      saved <- spike_read(auth, uid, spec$endpoint)
      records[[label]] <<- saved
      v <- if (!is.null(spec$grid)) spec$grid(saved) else spike_verify(saved, spec$expected(label))
      spike_record(SPIKE, spec$kind, m, spec$portal_type, uid, res$status, v$ok, v$detail)
    } else {
      detail <- substr(trimws(res$text), 1, 160)
      spike_record(SPIKE, spec$kind, m, spec$portal_type, NA, res$status, FALSE, detail)
    }
  }
}

# The matrix ----------------------------------------------------------------

run_spec(list(
  kind = "text", portal_type = "ContainerType", folder = "setup/containertypes",
  endpoint = "containertype",
  snake = function(i) list(title = spike_name(i), description = "spike text"),
  camel = function(i) list(title = spike_name(i), description = "spike text"),
  expected = function(i) list(title = spike_name(i), description = "spike text"),
  marshalled = NULL, grid = NULL
))

run_spec(list(
  kind = "boolean", portal_type = "SampleContainer", folder = "setup/samplecontainers",
  endpoint = "samplecontainer",
  snake = function(i) list(title = spike_name(i), capacity = "10 ml",
                           pre_preserved = FALSE, security_seal_intact = TRUE),
  camel = function(i) list(title = spike_name(i), capacity = "10 ml",
                           PrePreserved = FALSE, SecuritySealIntact = TRUE),
  expected = function(i) list(title = spike_name(i), capacity = "10 ml",
                              pre_preserved = FALSE, security_seal_intact = TRUE),
  marshalled = NULL, grid = NULL
))

run_spec(list(
  kind = "number", portal_type = "SubGroup", folder = "setup/subgroups",
  endpoint = "subgroup",
  snake = function(i) list(title = spike_name(i), sort_key = 7.5),
  camel = function(i) list(title = spike_name(i), SortKey = 7.5),
  expected = function(i) list(title = spike_name(i), sort_key = 7.5),
  marshalled = NULL, grid = NULL
))

run_spec(list(
  kind = "single-ref", portal_type = "Department", folder = "setup/departments",
  endpoint = "department",
  snake = function(i) list(title = spike_name(i), department_id = spike_code(i), manager = manager_uid),
  camel = function(i) list(title = spike_name(i), DepartmentID = spike_code(i), Manager = manager_uid),
  expected = function(i) list(title = spike_name(i), manager = list(uid = manager_uid)),
  marshalled = NULL, grid = NULL
))

run_spec(list(
  kind = "multi-ref", portal_type = "Antibiotic", folder = "bika_setup/antibiotics",
  endpoint = "antibiotic",
  snake = function(i) list(title = spike_name(i), abbreviation = spike_code(i),
                           antibiotic_class = class_uid,
                           extrapolated_antibiotics = list(ab_uids[1], ab_uids[2])),
  camel = function(i) list(title = spike_name(i), Abbreviation = spike_code(i),
                           AntibioticClass = class_uid,
                           ExtrapolatedAntibiotics = list(ab_uids[1], ab_uids[2])),
  expected = function(i) list(title = spike_name(i),
                              antibiotic_class = list(uid = class_uid),
                              extrapolated_antibiotics = list(ab_uids[1], ab_uids[2])),
  marshalled = function(i) spike_form_list(
    list(title = spike_name(i), Abbreviation = spike_code(i), AntibioticClass = class_uid),
    "ExtrapolatedAntibiotics:list", c(ab_uids[1], ab_uids[2])),
  grid = NULL
))

# A data grid row must carry EVERY column of its row schema; optional columns
# are sent as null or an empty list. A partial row fails validation silently.
layout_row <- list(pos = 1L, type = "a", blank_ref = list(), control_ref = list(),
                   reference_proxy = NULL, dup_proxy = NULL, dup = NULL)
run_spec(list(
  kind = "data-grid", portal_type = "WorksheetTemplate", folder = "setup/worksheettemplates",
  endpoint = "worksheettemplate",
  snake = function(i) list(title = spike_name(i), template_layout = list(layout_row)),
  camel = function(i) list(title = spike_name(i), TemplateLayout = list(layout_row)),
  expected = function(i) list(title = spike_name(i)),
  marshalled = function(i) list(title = spike_name(i),
    `template_layout.pos:records` = "1",
    `template_layout.type:records` = "a"),
  form3 = function(i) list(title = spike_name(i),
    `template_layout.pos:records` = "1",
    `template_layout.type:records` = "a"),
  grid = function(saved) {
    tl <- saved$template_layout
    if (!is.list(tl) || !length(tl)) return(list(ok = FALSE, detail = "template_layout empty"))
    row <- tl[[1]]
    list(ok = identical(as.integer(row$pos), 1L),
         detail = paste0("rows=", length(tl), " row1=",
           substr(jsonlite::toJSON(row, auto_unbox = TRUE, null = "null"), 1, 120)))
  }
))

spike_save(SPIKE)
spike_save_records(SPIKE, records)
message("\nDone. Inspect dev/spikes/results/", SPIKE, ".csv and -records.json")