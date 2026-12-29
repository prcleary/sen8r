# Export an instance's setup to the workbook format

Reads the instance's metadata into the same workbook format, so a
configuration can be backed up or copied between instances. By default
it exports the metadata sheets only (lab users are not exported, and
Settings is left out so the export can be re-imported without changing
site settings). With `complete = TRUE` it exports everything available
for migrating to a new instance: every field (including ones a sheet
normally drops), every scalar site setting, the lab user accounts
(without passwords - the import generates new ones), and a `_meta` sheet
with provenance.

## Usage

``` r
senaite_export_setup(
  path,
  profile = senaite_default_profile(),
  complete = FALSE
)
```

## Arguments

- path:

  File path to write the .xlsx workbook to.

- profile:

  Connection profile.

- complete:

  If `TRUE`, export all available metadata for a new instance (see
  Details).

## Value

Invisibly, the path.

## Details

With `complete = TRUE` the Settings sheet lists every scalar setting
across `bika_setup`, `setup` and the Plone registry, under its curated
friendly name where one exists and its qualified `target:key` name
otherwise. Two kinds of key are excluded and reported rather than
written: per-instance/volatile keys and object metadata (UIDs,
timestamps, ids), and Plone system/generated namespaces (resource
registry, bundles, querystring definitions) that are not portable lab
configuration. A list/dict-valued setting cannot be re-imported from one
text cell, so it is skipped and listed in `_meta` (and messaged) as a
web-UI step. Deactivated objects are not exported: they are not part of
the working configuration to migrate, and an inactive duplicate would
collide with the active natural key.

The registry is read robustly: `GET @registry` pages, and a page holding
a non-serializable value (a volatile datetime key) is bisected so the
bad key is skipped and every other key is still returned.

A complete export also messages the manual steps that remain for the
types it exported (the cross-cutting rule that every manual step is
announced, not just documented), so a migration holds no surprises.
Re-importing the export into the source instance reports every setting
`unchanged`.

## Examples

``` r
if (FALSE) { # \dontrun{
senaite_export_setup("setup-backup.xlsx", profile = "lab")
senaite_export_setup("full.xlsx", profile = "lab", complete = TRUE)
} # }
```
