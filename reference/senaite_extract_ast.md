# Extract AST results

Returns one row per sample, organism and antibiotic from SENAITE's AST
analyses: the S/I/R category, MIC, zone diameter, disk content,
breakpoints table, and whether the result is reportable or extrapolated.

## Usage

``` r
senaite_extract_ast(
  profile = senaite_default_profile(),
  join = TRUE,
  page_size = 100
)
```

## Arguments

- profile:

  Connection profile.

- join:

  If `TRUE` (default), add the sample's id, type, sampling date, client
  and patient fields.

- page_size:

  Page size for paging requests.

## Value

A data.table with `sample_uid`, `organism`, `antibiotic_uid` and
`antibiotic` first.

## Details

Each AST analysis contributes one row per organism and antibiotic. The
S/I/R category is decoded from the result option index, and MIC, zone
diameter and disk content are kept as recorded. `reportable` and
`extrapolated` preserve SENAITE's `Y`/`N` flags, and the breakpoints
table is named so a result can be traced back to its rule set. With
`join = TRUE` the sample, client and patient fields are added.

## Examples

``` r
if (FALSE) { # \dontrun{
library(data.table)
ast <- senaite_extract_ast(profile = "lab")
# Ampicillin results for each organism.
ast[antibiotic == "AMP", .N, by = .(organism, category)]
# Reportable results only, by antibiotic.
ast[reportable == "Y", .(samples = uniqueN(sample_uid)), by = antibiotic]
} # }
```
