#!/usr/bin/env Rscript
# Phase 6 end-to-end build: import the example workbook, check counts and
# references, re-run (must change nothing), export and compare.
#
# Run from the package root with the keyring available:
#   KEYRING_PASSPHRASE=... Rscript dev/e2e-build.R --profile default
#
# Options:
#   --profile NAME       connection profile (default: default)
#   --workbook PATH      read this .xlsx instead of the in-memory example
#   --write-workbook P   write the example workbook to P before running
#   --export PATH        export path (default: /tmp/opencode/e2e-export.xlsx)
#   --run-log PATH       per-row import log (default: /tmp/opencode/e2e-run.csv)
#   --sheets A,B,C       only these sheets
#   --skip A,B           all but these sheets
#   --max-attempts N     resume attempts after a failed row (default: 3)
#   --no-export          skip the export/compare step
#
# A fresh instance is the intended target. The API cannot delete objects, so
# roll back to a snapshot before each full run. The script is resumable: a
# failed row stops that run, and the next attempt skips the rows already done.

pkgload::load_all(".", quiet = TRUE)
# Unlock the file keyring in this process when the passphrase is supplied
# (dev convenience; a scheduled job uses SEN8R_KEYRING_PASSPHRASE_FILE).
if (nzchar(Sys.getenv("KEYRING_PASSPHRASE"))) {
  keyring::backend_file$new()$keyring_unlock(password = Sys.getenv("KEYRING_PASSPHRASE"))
}
source(file.path("dev", "example-lab.R"))

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  i <- match(name, args)
  if (is.na(i) || i == length(args)) return(default)
  args[[i + 1L]]
}
flag <- function(name) name %in% args

profile <- opt("--profile", "default")
export_path <- opt("--export", "/tmp/opencode/e2e-export.xlsx")
run_log <- opt("--run-log", "/tmp/opencode/e2e-run.csv")
max_attempts <- as.integer(opt("--max-attempts", "3"))
sheets <- if (!is.null(opt("--sheets"))) strsplit(opt("--sheets"), ",", fixed = TRUE)[[1L]]
skip <- if (!is.null(opt("--skip"))) strsplit(opt("--skip"), ",", fixed = TRUE)[[1L]]

fail <- function(...) stop(..., call. = FALSE)
section <- function(title) cat("\n== ", title, " ==\n", sep = "")

# ---- Comparison of the workbook with an export ------------------------------
# Every non-blank input cell must appear in the export row with the same value
# (case-insensitive; numbers compared numerically; ';' lists as sets). Blank
# input cells are not compared: a blank cell leaves the value unchanged.

norm_value <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  x
}

same_value <- function(a, b) {
  a <- norm_value(a)
  b <- norm_value(b)
  if (!nzchar(a)) return(TRUE)
  if (!nzchar(b)) return(FALSE)
  an <- suppressWarnings(as.numeric(a))
  bn <- suppressWarnings(as.numeric(b))
  if (!is.na(an) && !is.na(bn)) return(isTRUE(all.equal(an, bn)))
  al <- trimws(strsplit(tolower(a), ";", fixed = TRUE)[[1L]])
  bl <- trimws(strsplit(tolower(b), ";", fixed = TRUE)[[1L]])
  if (length(al) > 1L || length(bl) > 1L) return(setequal(al, bl))
  tolower(a) == tolower(b)
}

compare_row <- function(input_row, exported_row, columns) {
  for (col in columns) {
    if (!(col %in% names(exported_row))) return(paste0(col, ": column missing from export"))
    if (!same_value(input_row[[col]], exported_row[[col]])) {
      return(paste0(col, ": workbook '", norm_value(input_row[[col]]),
                    "' vs export '", norm_value(exported_row[[col]]), "'"))
    }
  }
  character()
}

compare_workbooks <- function(input, exported) {
  issues <- list()
  add <- function(sheet, row, issue) {
    issues[[length(issues) + 1L]] <<- data.frame(
      sheet = sheet, row = as.integer(row), issue = issue, stringsAsFactors = FALSE)
  }
  match_rows <- function(edf, key_col, value) {
    if (is.na(key_col)) return(1L)
    which(tolower(norm_value(edf[[key_col]])) == tolower(norm_value(value)))
  }
  for (spec in workbook_sheets()) {
    sn <- spec$sheet
    if (spec$mode %in% c("user", "settings")) next
    idf <- input[[sn]]
    if (is.null(idf) || !nrow(idf)) next
    edf <- exported[[sn]]
    if (is.null(edf) || !nrow(edf)) { add(sn, NA, "Sheet missing from export"); next }
    key_col <- if (identical(sn, "Laboratory")) names(idf)[1L] else {
      entity <- senaite_entity(spec$entity)
      if (!is.na(entity$key) && entity$key %in% names(idf)) entity$key else names(idf)[1L]
    }
    cols <- setdiff(names(idf), ".row")
    for (i in seq_len(nrow(idf))) {
      row <- idf[i, , drop = FALSE]
      cand <- match_rows(edf, key_col, row[[key_col]])
      if (!length(cand)) {
        add(sn, row$.row, paste0("row not found in export (", key_col, " = '",
                                 norm_value(row[[key_col]]), "')"))
        next
      }
      problems <- lapply(cand, function(j) compare_row(row, edf[j, , drop = FALSE], cols))
      if (!length(problems) || !any(lengths(problems) == 0L)) add(sn, row$.row, problems[[1L]])
    }
  }
  # Child-table sheets: every input row must be one of the parent's exported rows.
  for (cs in child_sheet_specs()) {
    idf <- input[[cs$sheet]]
    if (is.null(idf) || !nrow(idf)) next
    edf <- exported[[cs$sheet]]
    if (is.null(edf) || !nrow(edf)) { add(cs$sheet, NA, "Sheet missing from export"); next }
    cols <- setdiff(names(idf), ".row")
    for (i in seq_len(nrow(idf))) {
      row <- idf[i, , drop = FALSE]
      cand <- which(tolower(norm_value(edf[[cs$key]])) ==
                      tolower(norm_value(row[[cs$key]])))
      ok <- length(cand) && any(vapply(cand, function(j)
        length(compare_row(row, edf[j, , drop = FALSE], cols)) == 0L, logical(1)))
      if (!ok) add(cs$sheet, row$.row, paste0("row not found under '",
                                             norm_value(row[[cs$key]]), "' in export"))
    }
  }
  if (!length(issues)) {
    return(data.frame(sheet = character(), row = integer(), issue = character(),
                      stringsAsFactors = FALSE))
  }
  do.call(rbind, issues)
}

# The workbook: the shipped example, the in-memory example, or a file.
wb <- if (!is.null(opt("--workbook"))) {
  senaite_read_workbook(opt("--workbook"))
} else example_lab_workbook()
sheets <- sheets %||% names(wb)
if (length(skip)) sheets <- setdiff(sheets, skip)
wb <- wb[names(wb) %in% sheets]
sheets <- names(wb)

if (!is.null(opt("--write-workbook"))) {
  write_workbook_list(wb, opt("--write-workbook"))
  cat("Wrote workbook to", opt("--write-workbook"), "\n")
}

summarise <- function(report, label) {
  cat("\n", label, ":", nrow(report), "rows\n", sep = "")
  if (!nrow(report)) return(invisible())
  tab <- as.data.frame(table(report$sheet, report$action), stringsAsFactors = FALSE)
  tab <- tab[tab$Freq > 0, ]
  for (i in seq_len(nrow(tab))) {
    cat(sprintf("  %-26s %-10s %d\n", tab$Var1[i], tab$Var2[i], tab$Freq[i]))
  }
  errs <- report[report$action %in% c("error", "invalid"), ]
  for (i in seq_len(nrow(errs))) {
    cat(sprintf("  !! %s row %s: %s\n", errs$sheet[i], errs$row[i], errs$message[i]))
  }
}

# ---- 1. Offline check -------------------------------------------------------
section("Offline check")
issues <- senaite_check_workbook(wb)
if (nrow(issues)) {
  print(issues, n = 50)
  fail("The workbook has ", nrow(issues), " check issue(s).")
}
cat("OK: ", length(sheets), " sheets, ",
    sum(vapply(wb, nrow, integer(1))), " rows\n", sep = "")

# ---- 2. Dry run -------------------------------------------------------------
section("Dry run")
plan <- senaite_import_workbook(wb, sheets = sheets, dry_run = TRUE, profile = profile)
summarise(plan, "plan")
bad <- plan[plan$action %in% c("error", "invalid", "blocked"), ]
if (nrow(bad)) fail("The plan has ", nrow(bad), " row(s) that cannot import.")

# ---- 3. Live import (resumable) ---------------------------------------------
section("Live import")
attempt <- 0L
repeat {
  attempt <- attempt + 1L
  run <- senaite_import_workbook(wb, sheets = sheets, dry_run = FALSE,
                                 profile = profile, run_log = run_log)
  summarise(run, paste0("attempt ", attempt))
  if (!any(run$action == "error") || attempt >= max_attempts) break
  cat("  (resuming after the failed row)\n")
}
if (any(run$action == "error")) fail("The import stopped on an error (see above).")
if (any(!run$action %in% c("create", "update", "unchanged"))) {
  fail("Unexpected import actions: ", paste(unique(run$action), collapse = ", "))
}

# ---- 4. Re-run: nothing may change ------------------------------------------
section("Re-run (must change nothing)")
again <- senaite_import_workbook(wb, sheets = sheets, dry_run = FALSE, profile = profile)
summarise(again, "re-run")
changed <- again[again$action != "unchanged", ]
if (nrow(changed)) {
  for (i in seq_len(nrow(changed))) {
    cat(sprintf("  !! %s row %s: %s %s\n", changed$sheet[i], changed$row[i],
                changed$action[i], changed$message[i]))
  }
  fail(nrow(changed), " row(s) changed on the second import (not idempotent).")
}

# ---- 5. Export and compare --------------------------------------------------
if (!flag("--no-export")) {
  section("Export and compare")
  senaite_export_setup(export_path, profile = profile)
  exported <- senaite_read_workbook(export_path)
  cat("Exported", length(exported), "sheets to", export_path, "\n")
  cmp <- compare_workbooks(wb, exported)
  if (nrow(cmp)) {
    print(utils::head(cmp, 60), row.names = FALSE)
    fail(nrow(cmp), " exported value(s) do not match the workbook.")
  }
  cat("OK: every imported row is present in the export with the same values.\n")
}

cat("\nEnd-to-end build passed.\n")
