# Phase 1 write-path spikes

These scripts probe how the SENAITE 2.6 API saves each kind of field, so the
write engine (Phase 3) can be built on verified methods. They **create objects**
on a **test instance**. Every object is named with `test_prefix()`
(`zz-sen8r-test-<timestamp>`) so it is easy to find and deactivate; the API
cannot delete most of them. Roll the test VM back to its template afterwards.

The findings are written up in the developer article
`vignettes/articles/senaite-api-notes.Rmd` ("Write-path spike results"). Raw
results are saved to `dev/spikes/results/` (git-ignored).

## Scripts

| Script | Probes |
|---|---|
| `01-dx-write-matrix.R` | One Dexterity type per field kind (text, boolean, number, single/multiple reference, data grid) across five create methods |
| `02-at-writes.R` | Archetypes: LabContact addresses, AnalysisService `ResultOptions`, AnalysisSpec `ResultsRange` |
| `03-updates.R` | `update/<uid>`, false uniqueness errors, restapi `PATCH`, Laboratory and site settings |
| `04-addon-folders.R` | Creating in the add-on folders with `parent_path` vs restapi |
| `05-users.R` | Lab users: restapi `@users`/`@groups` vs the Login details form |
| `06-pipeline-account.R` | The least-privileged group that can read samples, analyses and patients |

`spike-helpers.R` is the shared harness (credentials, raw HTTP, read-back,
result recording). It is sourced by each script.

## Running

Use a profile for a **test instance** holding only dummy data. From the package
root:

```sh
KEYRING_PASSPHRASE=... SEN8R_SPIKE_CONFIRM=1 SEN8R_TEST_PROFILE=default \
  Rscript dev/spikes/01-dx-write-matrix.R
```

- `SEN8R_TEST_PROFILE` selects the connection profile (default `default`).
- On Linux, `KEYRING_PASSPHRASE` unlocks the file keyring non-interactively. It
  is read from the environment only and never written to a file or log. Omit it
  in an interactive session to be prompted.
- `SEN8R_SPIKE_CONFIRM=1` is required for non-interactive runs; interactive
  sessions ask you to confirm the target URL instead. This guard exists because
  the spikes write.

Each script prints a per-attempt verdict and saves a CSV (and, where useful, a
JSON dump of the read-back records) under `dev/spikes/results/`.

## Safety rules

- Never retry a POST. Each attempt creates a new, uniquely named object.
- Always read a write back: some methods report an error yet persist the change,
  and some persist nothing yet report success.
- Spike users (spike 05) and the pipeline user (spike 06) are deleted with
  `DELETE @users/<username>` at the end of the script.
- Changed site settings (spike 03) are restored afterwards.