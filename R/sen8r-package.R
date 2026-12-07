#' @keywords internal
#' @import data.table
#' @importFrom stats setNames
"_PACKAGE"

# Column names used inside data.table `[` expressions (not visible to
# codetools), so R CMD check does not report them as undefined globals.
utils::globalVariables(c(
  ".", ".order", "admission_date", "age_years", "antibiotic", "antibiotic_uid",
  "birthdate", "breakpoints_table", "breakpoints_table_uid", "choices",
  "client", "client_title", "date_sampled", "disk_content", "extracted_at",
  "extrapolated", "laboratory", "location", "organism", "patient_full_name",
  "patient_id", "patient_mrn", "patient_name", "primary", "reportable",
  "result", "result_text", "sample_id", "sample_point_title",
  "sample_type_title", "sample_uid", "specimen_date", "value"
))

## usethis namespace: start
## usethis namespace: end
NULL
