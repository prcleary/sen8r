# Create a cached lookup for a SENAITE endpoint

Download and flatten an endpoint's records once, then return a function
that translates values between fields without making further API
requests.

## Usage

``` r
senaite_lookup(
  endpoint,
  profile = senaite_default_profile(),
  verbose = getOption("sen8r.verbose", interactive())
)
```

## Arguments

- endpoint:

  A SENAITE collection endpoint, such as `"analysisservice"`,
  `"client"`, or `"samplepoint"`.

- profile:

  Connection profile passed to
  [`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md).

- verbose:

  If `TRUE`, report download progress and the available lookup fields.

## Value

A function with signature `function(values, from, to)`. `values` is a
vector of lookup values; `from` and `to` are exact, case-sensitive field
names in the flattened table. The result is the `to` column indexed in
the same order as `values`. For an atomic `to` column, an unmatched
value returns a typed `NA`.

## Details

Use a unique field such as `"uid"` for `from` when possible. If several
records have the same `from` value, the first matching record is used.
Missing input values are treated as unmatched.

The lookup is a snapshot of one endpoint on one profile. Create it again
to pick up changes on the server. An empty collection raises an error
because there are no records from which to discover the lookup fields.

## See also

[`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md),
[`senaite_flatten()`](https://prcleary.github.io/sen8r/reference/senaite_flatten.md)

## Examples

``` r
if (FALSE) { # \dontrun{
services <- senaite_lookup("analysisservice", profile = "lab")
services(c("serum_creatinine", "haemoglobin"), from = "keyword", to = "title")
services("Serum Creatinine", from = "title", to = "uid")
} # }
```
