# Perform a workflow transition (test instances only)

Reads the object's available transitions and performs the requested one.
Refuses a profile that is not marked `test_instance = TRUE`.

## Usage

``` r
senaite_do_transition(
  x,
  action,
  comment = "",
  profile = senaite_default_profile()
)
```

## Arguments

- x:

  A UID, URL or record of the object (e.g. a sample or an analysis).

- action:

  Transition id, e.g. `"receive"`, `"submit"` or `"verify"`.

- comment:

  Optional transition comment.

- profile:

  Connection profile.

## Value

The object's review state after the transition.

## Details

The available transitions are read from the object's workflow before the
request; an unavailable action fails with the list of valid ids. The new
review state is returned, so a pipeline can assert `received`,
`verified` or `published`. This is a test-data helper: it refuses a
profile that is not marked `test_instance = TRUE`.

The transition is performed once. Repeating the call errors if that
transition is no longer available from the new state — check the
object's review state before re-running a script that includes this
step.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_do_transition(sample_uid, "receive", profile = "sandbox")
} # }
```
