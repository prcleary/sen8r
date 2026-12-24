#!/usr/bin/env Rscript
# Phase 19: audit the metadata fields of every writable type.
#
# For each writable registry type, read the Web UI edit form of one existing
# object and extract its field ids, widgets and labels. Compare them with the
# fields sen8r can write (senaite_fields(), including child grids). The output
# is a per-field table (covered / MISSING / registry-only) written to
# dev/spikes/results/field-coverage.csv (git-ignored) and summarised on screen.
#
# `calculation` is not audited: it has no write spec because a calculation
# cannot be created through the API at all (see R/registry.R).
#
# Read-only in intent, but fetching an `/edit` form makes Plone lock the
# object (lockingbehavior), and a locked object then refuses API writes with
# HTTP 403 "Resource is locked". Unlock with `DELETE <object-url>/@lock`
# (basic auth) if a later write is refused; locks also expire on their own.
#
# Read-only: it never writes to the instance. Run from the package root:
#   KEYRING_PASSPHRASE=... Rscript dev/audit-field-coverage.R --profile default
#
# Triage a MISSING row by probing its write route (dev/probe-write-coverage.R):
# either add it to R/registry.R, or record why it cannot be written.

pkgload::load_all(".", quiet = TRUE)
if (nzchar(Sys.getenv("KEYRING_PASSPHRASE"))) {
  keyring::backend_file$new()$keyring_unlock(password = Sys.getenv("KEYRING_PASSPHRASE"))
}
args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  i <- match(name, args)
  if (is.na(i) || i == length(args)) default else args[[i + 1L]]
}
profile <- opt("--profile", "default")
out_path <- opt("--out", file.path("dev", "spikes", "results", "field-coverage.csv"))
auth <- senaite_credentials(profile)

fetch_html <- function(url) {
  req <- httr2::request(url)
  req <- httr2::req_auth_basic(req, auth$username, auth$password)
  req <- httr2::req_options(req, followlocation = TRUE)
  resp <- httr2::req_perform(req)
  if (httr2::resp_status(resp) != 200L) {
    stop("HTTP ", httr2::resp_status(resp), " for ", url, call. = FALSE)
  }
  rawToChar(resp$body)
}

strip_tags <- function(x) {
  x <- gsub("<[^>]+>", " ", x)
  trimws(gsub("[[:space:]]+", " ", x))
}

# One row per field div on an edit form: an actual field id attribute
# (id="archetypes-fieldname-X" for AT, id="form-widgets-x" for DX), not the
# behavior/interface names that also appear in inline-validation attributes.
parse_form_fields <- function(html) {
  pattern <- 'id="(archetypes-fieldname|form-widgets)-[A-Za-z0-9_.]+"'
  m <- gregexpr(pattern, html)[[1]]
  ids <- if (m[1L] == -1L) character() else regmatches(html, list(m))[[1L]]
  # DX behavior forms name fields as name="form.widgets.<IBehavior>.<field>"
  # instead of giving them an id.
  nm <- gregexpr('name="form\\.widgets\\.[^"]+"', html)[[1]]
  named <- if (nm[1L] == -1L) character() else {
    x <- regmatches(html, list(nm))[[1L]]
    x <- sub('^name="', "", sub('"$', "", x))
    x <- sub("-empty-marker$", "", x)
    x <- sub("\\.(from|to)$", "", x)
    paste0("form-widgets-", sub("^.*\\.", "", x))
  }
  ids <- c(ids, named)
  pos <- c(m, if (exists("nm") && nm[1L] != -1L) nm else integer())
  keep <- !duplicated(ids)
  ids <- sub('^id="', "", sub('"$', "", ids[keep]))
  pos <- pos[keep]
  if (!length(ids)) {
    return(data.frame(field = character(), widget = character(),
                      label = character(), stringsAsFactors = FALSE))
  }
  rows <- lapply(seq_along(ids), function(i) {
    name <- sub("^(archetypes-fieldname|form-widgets)-", "", ids[i])
    before <- substr(html, max(1L, pos[i] - 3000L), pos[i])
    wm <- gregexpr('class="[^"]*Widget[^"]*"', before)[[1]]
    widget <- if (wm[1L] == -1L) "" else {
      cls <- regmatches(before, list(wm))[[1L]]
      cls <- cls[length(cls)]
      tok <- strsplit(cls, "[[:space:]]+")[[1L]]
      tok <- tok[grepl("Widget$", tok)]
      if (length(tok)) tok[1L] else ""
    }
    lm <- regmatches(html, regexpr(
      paste0('<label[^>]*for="', ids[i], '"[^>]*>.*?</label>'), html))
    label <- if (length(lm)) strip_tags(lm) else ""
    data.frame(field = name, widget = widget, label = label,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

types <- senaite_types(writable_only = TRUE)
rows <- list()
for (i in seq_len(nrow(types))) {
  type <- types$type[i]
  entity <- senaite_entity(type)
  recs <- tryCatch(senaite_get(type, complete = TRUE, profile = profile, verbose = FALSE),
                   error = function(e) NULL)
  recs <- Filter(function(r) !is.null(r$url), recs)
  if (!length(recs)) {
    message("Skipping ", type, ": no object to audit.")
    next
  }
  # Some collections list an object whose edit view has no fields (for example
  # an inactive one); try records until one yields a real edit form.
  ff <- NULL
  for (rec in recs) {
    html <- tryCatch(fetch_html(paste0(rec$url, "/edit")), error = function(e) NULL)
    if (is.null(html)) next
    cand <- parse_form_fields(html)
    if (nrow(cand)) {
      ff <- cand
      break
    }
  }
  if (is.null(ff)) {
    message("Skipping ", type, ": no edit form with fields found.")
    next
  }
  writes <- vapply(entity$fields, function(f) f$write, character(1))
  registry_col <- vapply(entity$fields, function(f) f$column, character(1))
  map <- stats::setNames(registry_col, writes)
  # Normalise transport suffixes (`Method:list`, `ResultOptions:records`).
  ff$field <- sub(":(list|records|record)$", "", ff$field)
  ff <- ff[!duplicated(ff$field), , drop = FALSE]
  # Drop grid-cell noise: data-grid widgets name their cells by row/column
  # (`0`, `1`, ..., `AA`, `TT`, `count`) and record widgets name subfield
  # inputs `days:record:int` etc. The parent field is listed separately, so
  # these rows only add noise (they hid real gaps in the first run).
  ff <- ff[!(grepl("^[0-9]+$", ff$field) | ff$field %in% c("AA", "TT", "count") |
             grepl(":record:", ff$field, fixed = TRUE)), , drop = FALSE]
  # A form field named like a covered field's subfield (a duration/address
  # part, or a child-grid column such as a breakpoints row's `mic_s`) is
  # covered by that field. Caveat: a subfield name can coincide with a real
  # top-level field (a sample template's own `sampletype` vs its partitions
  # grid) - model the top-level field when one exists.
  subfields <- character()
  for (f in entity$fields) {
    if (length(f$child_fields)) {
      subfields <- c(subfields,
                     vapply(f$child_fields, function(cf) cf$column, character(1)))
    }
  }
  # A few form fields are API getters for a covered field, not separate
  # fields: a client's `Name` returns its title.
  getters <- list(client = c(Name = "title"))
  ff$sen8r_column <- unname(map[ff$field])
  if (!is.null(getters[[type]])) {
    hit <- ff$field %in% names(getters[[type]])
    ff$sen8r_column[hit] <- unname(map[getters[[type]][ff$field[hit]]])
  }
  ff$type <- type
  ff$portal_type <- types$portal_type[i]
  ff$status <- ifelse(!is.na(ff$sen8r_column), "covered",
                      ifelse(ff$field %in% subfields, "covered (subfield)", "MISSING"))
  rows[[length(rows) + 1L]] <- ff
}
audit <- do.call(rbind, rows)
dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
utils::write.csv(audit, out_path, row.names = FALSE)

miss <- audit[audit$status == "MISSING", ]
cat("\nAudited", length(unique(audit$type)), "types:",
    nrow(audit), "form fields,", nrow(miss), "not covered by sen8r.\n\n")
tab <- as.data.frame(table(miss$type), stringsAsFactors = FALSE)
for (j in seq_len(nrow(tab))) {
  if (!tab$Freq[j]) next
  cat(sprintf("%-26s %2d:", tab$Var1[j], tab$Freq[j]))
  cat(paste0("\n    ", miss$field[miss$type == tab$Var1[j]],
             " [", miss$widget[miss$type == tab$Var1[j]], "]"), sep = "")
  cat("\n")
}
cat("\nFull table:", out_path, "\n")
