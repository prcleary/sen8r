# Full testing walkthrough on a fresh instance

This is the full acceptance run for the current engine: configure a freshly
installed SENAITE from the example workbook with sen8r, prove it is idempotent,
export it back, and finish the few steps the API cannot do.

The example laboratory workbook ships as `inst/extdata/example-setup.xlsx`
(generated from `senaite_example_workbook()` in `R/example.R`; regenerate it
with `Rscript dev/regenerate-example-workbook.R` after editing the example
data). The runner is `dev/e2e-build.R`. See `dev/README.md` for the role of
each developer script.

## 0. What you need

- A SENAITE 2.6 instance with the add-ons you want to test:
  `senaite.patient`, `senaite.ast`, `senaite.abx`, `senaite.microorganism`,
  `senaite.diagnosis`. Create the Zope admin account.
- R with sen8r's dependencies, and this repository checked out.
- The instance URL and an admin (or lab-manager) login.

## 1. Snapshot the instance

The API cannot delete objects, so every full run needs a clean target:

1. Finish the base installation and install the add-ons.
2. Snapshot the VM in Proxmox **now**, before any sen8r run.
3. For a repeat run, roll back to that snapshot first.

## 2. Save the connection profile

In an R session at the package root:

```r
pkgload::load_all(".")
senaite_set_profile(
  profile = "lab",
  base_url = "http://<host>:8080/senaite",
  username = "admin",
  test_instance = TRUE,
  allow_http = TRUE          # only for a plain-HTTP instance
)
senaite_check_connection(profile = "lab")   # version, account, URL
```

On Linux the password is kept in an encrypted file keyring. Unlock it in each
session with `keyring::backend_file$new()$keyring_unlock()` (or set
`KEYRING_PASSPHRASE` for the dev scripts, which unlock it for you).

## 3. Check the workbook offline

```r
wb <- senaite_read_workbook("inst/extdata/example-setup.xlsx")
issues <- senaite_check_workbook(wb)
issues                    # must have zero rows
```

The check validates required values, unknown columns, duplicate natural keys,
cross-sheet references and child-table parent keys. It needs no instance.

## 4. Dry run

```r
plan <- senaite_import_workbook(wb, dry_run = TRUE, profile = "lab")
table(plan$sheet, plan$action)
```

Every row should be `create` (or `update` when you are re-running on a
partially configured instance). Any `error`, `invalid` or `blocked` row is
printed with its message; fix the workbook or the add-on before continuing.

## 5. Run the end-to-end script

The same steps, plus the live import, the idempotency re-run and the export
comparison, are wrapped in one script:

```sh
KEYRING_PASSPHRASE=... Rscript dev/e2e-build.R \
  --profile lab \
  --workbook inst/extdata/example-setup.xlsx \
  --export /tmp/e2e-export.xlsx
```

What it does, and what to look for:

1. **Offline check** - stops on any issue.
2. **Dry run** - prints the plan per sheet; stops on an impossible row.
3. **Live import** - creates and updates in dependency order, verifying every
   object by reading it back. A failed row stops the run; the script restarts
   the import (up to `--max-attempts`, default 3), and the already-written rows
   report `unchanged`, so it resumes where it stopped.
4. **Re-run** - every row must report `unchanged`. Any `create`/`update` here is
   a non-idempotent field and fails the run.
5. **Export and compare** - `senaite_export_setup()` writes the instance back
   to the workbook format; every non-blank cell of every imported row must
   appear in the export with the same value. A mismatch is printed as
   `sheet / row / issue`.

The run ends with `End-to-end build passed.`

Useful options: `--sheets Settings,LabContacts` (a subset),
`--skip AnalysisProfiles`, `--no-export`, `--write-workbook path.xlsx`
(write the example workbook first), `--run-log path.csv` (per-row UIDs).

## 6. Manual steps in the web UI

The API cannot do these (see the developer article for the evidence):

| Step | Why |
|---|---|
| Laboratory Supervisor | One reference field; the API accepts but does not save it |
| Sample-point sample-types | Optional filter; a point without it still works |
| Calculations | SENAITE `setFormula` validation bug |
| An add-on-created AST service's Department | `401 Not allowed to set the field 'Department'` (services sen8r creates are writable) |
| Report templates, dynamic analysis specs | File uploads |
| Apply an AST panel to a sample | Browser view (Phase 7) |

Check the Settings sheet values in Setup → Settings if you changed them.

## 7. Expected result

After the run:

- every workbook row is `unchanged` on the second import;
- the export matches the workbook for every imported row;
- the only objects that differ from the workbook are the manual ones above.

Keep the export: it is a backup of the instance's setup and can itself be
re-imported.

## Troubleshooting

- **Ambiguous reference** - the instance already has two objects with the same
  natural key (common after debugging). Roll back to the snapshot.
- **A row fails repeatedly** - the run log (`--run-log`) has the row, action,
  UID and message. Fix the workbook or the registry, or roll back and retry.
- **Keyring errors** - unlock the keyring in the session, or use a
  `SEN8R_KEYRING_PASSPHRASE_FILE` for scheduled jobs.
- **`blocked` rows** - the instance lacks that sheet's add-on. Install it or
  skip the sheet.
