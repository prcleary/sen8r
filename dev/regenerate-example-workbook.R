# Regenerate the shipped example workbook from the package generator.
# Run from the package root:
#   Rscript dev/regenerate-example-workbook.R
pkgload::load_all(".", quiet = TRUE)
senaite_write_example_workbook("inst/extdata/example-setup.xlsx")
cat("wrote inst/extdata/example-setup.xlsx\n")
