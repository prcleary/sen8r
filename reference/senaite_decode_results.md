# Translate SENAITE result codes to labels (vectorised)

Translate SENAITE result codes to labels (vectorised)

## Usage

``` r
senaite_decode_results(result, result_options)
```

## Arguments

- result:

  A character vector. Each element encodes a JSON string, number, or
  array of those values (a single selection or several).

- result_options:

  A list of option records with `ResultValue` and `ResultText` fields.
  `NULL` or an empty list means no translation.

## Value

A character vector the same length as `result`. Labels within one result
are joined with `", "`. Unknown codes are retained with a warning. With
no options, `result` is returned unchanged. A missing result, JSON
`null`, or an empty selection returns `NA_character_` when options
exist.

## Details

Result options come from the analysis service and are attached to each
analysis by the extractors. The stored result is a JSON scalar or array;
matching is on `ResultValue` and the label is `ResultText`. With
options, a missing value becomes `NA_character_`; without options the
input is returned unchanged, so free-text results are not lost.

## Examples

``` r
opts <- list(
  list(ResultValue = "P", ResultText = "Positive"),
  list(ResultValue = "N", ResultText = "Negative")
)
senaite_decode_results(c('["N","P"]', '"P"'), opts)
#> [1] "Negative, Positive" "Positive"          
senaite_decode_results("Not detected", list())
#> [1] "Not detected"
```
