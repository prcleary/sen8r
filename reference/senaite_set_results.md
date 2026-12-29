# Set results on a sample's analyses (test instances only)

Writes a result to each named analysis and optionally submits the
analyses. Refuses a profile that is not marked `test_instance = TRUE`.

## Usage

``` r
senaite_set_results(
  sample,
  results,
  submit = FALSE,
  profile = senaite_default_profile()
)
```

## Arguments

- sample:

  A sample record or UID.

- results:

  A named character vector or list, analysis keyword to result. A
  multi-valued result (e.g. identification) can be a character vector.

- submit:

  If `TRUE`, submit each analysis after setting its result.

- profile:

  Connection profile.

## Value

A data.table with `keyword`, `result` and `state` per analysis.

## Details

Only analyses whose keyword appears in `results` are touched; the others
are left alone. A vector value is written as a multi-valued
`Result:list` form field, which is what SENAITE uses for identification
and multi-select services. With `submit = TRUE` the analysis is
submitted only when that transition is currently available. The result
reports each analysis's keyword, value and review state.

Setting a result overwrites the previous one while the analysis is still
editable. Once an analysis has been submitted/verified, SENAITE may
refuse further result writes, so a workflow that submits should not
expect to re-run this step unchanged afterwards.

## Examples

``` r
if (FALSE) { # \dontrun{
# One result per keyword; a multi-valued result is a character vector.
senaite_set_results(
  sample_uid,
  list(haemoglobin = "13.5",
       senaite_ast_identification = c("Escherichia coli", "Klebsiella pneumoniae")),
  submit = TRUE, profile = "sandbox"
)
} # }
```
