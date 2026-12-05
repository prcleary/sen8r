# Generate inst/extdata/sen8r-setup-template.xlsx from the registry.
# Run from the package root: Rscript data-raw/build-template.R
# Edit the registry or R/workbook.R, not the generated workbook.

if (!file.exists("DESCRIPTION") || !dir.exists("R")) {
  stop("Run this script from the package root.", call. = FALSE)
}
pkgload::load_all(quiet = TRUE)
dir.create(file.path("inst", "extdata"), showWarnings = FALSE, recursive = TRUE)
path <- file.path("inst", "extdata", "sen8r-setup-template.xlsx")
senaite_write_template(path)
message("Wrote template to ", path)