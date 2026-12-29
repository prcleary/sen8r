# Construct a SENAITE API URL

Build a URL under the supplied instance's `@API/senaite/v1/` path. Query
parameter names and values are URL-encoded. Pass ordinary R strings, not
strings that have already been URL-encoded.

## Usage

``` r
construct_senaite_url(endpoint, params = list(), base_url)
```

## Arguments

- endpoint:

  A relative API endpoint name, such as `"client"`, or a relative record
  path, such as `"analysisrequest/AR-0001"`. A single leading slash is
  optional. Do not include a URL or query string.

- params:

  A named list of query parameters. Each value must be one non-missing
  character, numeric, or logical value. An empty list adds no query
  string.

- base_url:

  The SENAITE instance URL, including its port and instance path if
  applicable. Required. When called from
  [`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md),
  this comes from the selected connection profile.

## Value

A single character string containing the complete API URL.

## See also

[`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md),
[`senaite_set_profile()`](https://prcleary.github.io/sen8r/reference/senaite_set_profile.md)
