# Phase 1, spike 4: creating objects in the add-on folders.
#
# The add-on folders are not cataloged, so objects are created with parent_path
# (jsonapi) or by POSTing to the folder (plone.restapi). Read-back falls back to
# the type endpoint. Antibiotic and Microorganism hit false-uniqueness on
# jsonapi create, so restapi is the reliable route for them.
#
# Run from the package root:
#   KEYRING_PASSPHRASE=... SEN8R_SPIKE_CONFIRM=1 Rscript dev/spikes/04-addon-folders.R

source(file.path("dev", "spikes", "spike-helpers.R"))
auth <- spike_confirm_target(spike_auth())
SPIKE <- "04-addon-folders"
records <- list()

# Prerequisites and vocabulary tokens ---------------------------------------

ac_uid <- spike_http("GET", api_url("antibioticclass", auth, list(limit = 1)), auth)$json$items[[1]]$uid
ab_uids <- vapply(spike_http("GET", api_url("antibiotic", auth, list(limit = 5000)), auth)$json$items,
                  function(x) x$uid, character(1))
vocab_tokens <- function(name, n = 3) {
  v <- spike_rest_get(auth, paste0("@vocabularies/", name, "?b_size=", n))$json$items
  vapply(v, function(x) x$token, character(1))
}
ab_vocab <- vocab_tokens("senaite.ast.vocabularies.antibiotics")
mo_vocab <- vocab_tokens("senaite.ast.vocabularies.microorganisms")
species_vocab <- vocab_tokens("senaite.ast.vocabularies.species")

# Generic attempt: jsonapi form, jsonapi JSON, restapi -----------------------

addon_attempt <- function(question, portal_type, folder, endpoint, fields_snake,
                          fields_camel = fields_snake, expected = NULL, custom = NULL) {
  methods <- list(
    "jsonapi-form" = function() spike_create(auth, portal_type, folder, fields_camel, "form"),
    "jsonapi-json" = function() spike_create(auth, portal_type, folder, fields_snake, "json"),
    "restapi" = function() spike_rest_create(auth, folder,
      c(list(`@type` = portal_type, description = ""), fields_snake))
  )
  for (m in names(methods)) {
    res <- tryCatch(methods[[m]](), error = function(e)
      list(status = NA_integer_, text = conditionMessage(e), json = NULL))
    uid <- spike_uid(res)
    label <- paste0(question, "-", m)
    if (!is.na(res$status) && res$status %in% c(200, 201) && !is.null(uid)) {
      saved <- spike_read(auth, uid, endpoint)
      records[[label]] <<- saved
      v <- if (!is.null(custom)) custom(saved) else
        spike_verify(saved, if (!is.null(expected)) expected else list(title = fields_snake$title))
      spike_record(SPIKE, question, m, portal_type, uid, res$status, v$ok, v$detail)
    } else {
      spike_record(SPIKE, question, m, portal_type, NA, res$status, FALSE,
                   substr(trimws(res$text), 1, 130))
    }
  }
}

# Simple types ---------------------------------------------------------------

addon_attempt("antibiotic-class", "AntibioticClass", "bika_setup/antibiotic_classes",
  "antibioticclass", list(title = spike_name("ac")))
addon_attempt("microorganism-category", "MicroorganismCategory",
  "bika_setup/microorganism_categories", "microorganismcategory",
  list(title = spike_name("mcat")))
addon_attempt("disease", "Disease", "bika_setup/diseases", "disease",
  list(code = spike_code(1), title = spike_name("dis")))
addon_attempt("symptom", "Symptom", "bika_setup/symptoms", "symptom",
  list(code = spike_code(2), title = spike_name("sym")))
addon_attempt("etiologic-agent", "EtiologicAgent", "bika_setup/etiologic_agents",
  "etiologicagent", list(title = spike_name("ea")))

# Antibiotic and Microorganism (false-uniqueness on jsonapi create) -----------

addon_attempt("antibiotic", "Antibiotic", "bika_setup/antibiotics", "antibiotic",
  list(title = spike_name("ab"), abbreviation = spike_code(3),
       antibiotic_class = ac_uid, extrapolated_antibiotics = list()),
  fields_camel = list(title = spike_name("ab"), Abbreviation = spike_code(4),
                      AntibioticClass = ac_uid, ExtrapolatedAntibiotics = list()))

mc_uid <- spike_http("GET", api_url("microorganismcategory", auth, list(limit = 1)), auth)$json$items[[1]]$uid
addon_attempt("microorganism", "Microorganism", "bika_setup/microorganisms", "microorganism",
  list(title = spike_name("mo"), category = mc_uid, gram_stain = "gram-", shape = "coccus"),
  fields_camel = list(title = spike_name("mo"), Category = mc_uid,
                      GramStain = "gram-", Shape = "coccus"))

# ASTPanel and BreakpointsTable (complex; restapi with valid vocabulary data) --

if (length(ab_vocab) && length(mo_vocab)) {
  addon_attempt("astpanel", "ASTPanel", "bika_setup/astpanels", "astpanel",
    list(title = spike_name("panel"), method = "diffusion_disk",
         antibiotics = as.list(ab_vocab[1]), microorganisms = as.list(mo_vocab[1])),
    expected = list(title = spike_name("panel")),
    custom = function(s) list(ok = !is.null(s$method),
                              detail = paste("method=", s$method)))
}
if (length(ab_vocab) && length(species_vocab)) {
  bp_row <- list(antibiotic = ab_vocab[1], microorganism = species_vocab[1],
                 mic_s = 2.5, mic_r = 8.5, disk_content = 10L,
                 diameter_s = 20L, diameter_r = 10L)
  addon_attempt("breakpointstable", "BreakpointsTable", "bika_setup/astbreakpoints",
    "breakpointstable", list(title = spike_name("bpt"), breakpoints = list(bp_row)),
    expected = list(title = spike_name("bpt")),
    custom = function(s) {
      bp <- s$breakpoints
      list(ok = is.list(bp) && length(bp) >= 1,
           detail = paste0("rows=", if (is.list(bp)) length(bp) else 0))
    })
}

spike_save(SPIKE)
spike_save_records(SPIKE, records)
message("\nDone. Inspect dev/spikes/results/", SPIKE, ".csv and -records.json")