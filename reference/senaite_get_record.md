# Fetch one SENAITE record by UID

Fetch one SENAITE record by UID

## Usage

``` r
senaite_get_record(uid, profile = senaite_default_profile())
```

## Arguments

- uid:

  A SENAITE record UID (32 hexadecimal characters).

- profile:

  Connection profile.

## Value

The record as a named list.

## Details

The UID is the only identifier accepted; the record is always requested
with every field. Use
[`senaite_get()`](https://prcleary.github.io/sen8r/reference/senaite_get.md)
with a query when you know a natural key (a sample id, a client title)
rather than a UID. A 404 or an empty collection is an error, and the
returned UID must match the one requested.

## Examples

``` r
if (FALSE) { # \dontrun{
rec <- senaite_get_record("0123456789abcdef0123456789abcdef", profile = "lab")
rec$Client        # the client record (a list, not a UID)
rec$getRequestID  # the sample id
} # }
```
