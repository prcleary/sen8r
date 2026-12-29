# The SENAITE API: what we learned

sen8r talks to two APIs on a SENAITE 2.6 instance:

- **senaite.jsonapi** (`@@API/senaite/v1/...`) - SENAITE’s own JSON API:
  `create`, `update/<uid>`, type endpoints, catalogs.
- **plone.restapi** (`@users`, `@groups`, `@workflow`, `@registry`,
  `@types`, `@vocabularies`, and `POST`/`PATCH` on folders/objects).

This vignette summarises the durable findings. The full, phase-by-phase
developer notes (with request/response examples) are in
`vignettes/articles/senaite-api-notes.Rmd`.

## Write-coverage evidence (Phase 11)

`dev/probe-write-coverage.R` re-runs every write route for each item
previously called “manual” against a disposable instance. **A
from-scratch import is largely automatable.** Most “manual” items were
fields the registry did not cover, or duplicate data on an old test
instance - not API limits.

| Item | Route that works | Verdict |
|----|----|----|
| Service fields, `ResultOptions`, `Department` | jsonapi create/update on a sen8r-created service | Automatable |
| Client address | jsonapi JSON or form `PhysicalAddress.<part>:record` | Automatable |
| Laboratory name/address | restapi `PATCH` | Automatable |
| Analysis profile analyses | jsonapi JSON update `services=[{uid,hidden}]` | Automatable |
| SampleType `sample_matrix` | restapi `POST` with `process_time` as integer seconds | Automatable |
| SampleTemplate partitions + services | restapi create empty, then jsonapi JSON update (spurious 400; rows save) | Automatable |
| Site settings | restapi `PATCH` on `bika_setup`/`setup`/`@registry` | Automatable |
| Department of add-on-created AST services | none (401, Manager and LabManager) | Blocked (8 fixed services, rarely edited) |
| Calculation formulas | jsonapi `setFormula` kwarg bug; restapi validator reads interims from `request.form` | Blocked (advanced/optional) |
| Laboratory `Supervisor` | accepted but not saved | Manual (one field) |
| SamplePoint `sample_types` | dropped by restapi POST/PATCH and jsonapi form/JSON | Manual (optional filter) |
| Add-on install, report-template files, schema additions | server-side | Manual / deployment |

**Verdict: a fully automated spreadsheet import is tenable.** Every
high-volume operation - linking profiles to services, services to
departments, service fields and result options, template partitions,
addresses and settings - is automatable. What remains manual is
low-volume or optional: the laboratory supervisor (one field),
sample-point sample-types (an optional filter), editing the eight
add-on-created AST services (rarely needed), and calculations (an
advanced feature the AMR workflow does not require). These are a short,
clearly-marked checklist, not a barrier to the spreadsheet approach.

## References are the hard part

- jsonapi JSON silently drops Dexterity references; re-send them by
  **form** (`field=<uid>` for one, repeated `field:list=<uid>` for
  many).
- AT record fields (addresses) are dropped by a JSON update; a form
  `Field.subfield:record` update saves them.
- restapi multi-valued references must be an **unnamed** list of UID
  strings (a named list becomes a JSON object and fails).
- Some DX booleans ignore a restapi `FALSE`; a jsonapi JSON update
  stores them.

## Other durable quirks

- **DX Float fields reject whole-number JSON** (`5` is an int); sen8r
  adds the decimal (`5.0`), including inside nested child rows.
- **AnalysisService** must be created by form (a JSON create leaves an
  orphan). Its `Keyword` is the natural key and is not updatable.
- **AnalysisSpec** is keyed by its own `title` (which may differ from
  the sample type); `SpecRanges` is keyed by that title too.
- **Breakpoints** `microorganism` takes a microorganism **category**
  title, while an AST panel’s `microorganisms` takes individual species
  titles. Breakpoint rows refer to antibiotics by abbreviation. The
  breakpoints datagrid requires **every subfield**: a row with blank
  disk fields (or empty MIC thresholds) makes the whole grid fail to
  save. MIC-only agents carry `0` (“not applicable”) in the disk fields.
- **The laboratory address `country` part** returns HTTP 500 via restapi
  `PATCH` in every format tried (2.6.0); the other address parts save.
  sen8r omits it from the write and messages it as a web-UI step.
- **ASTPanel** choice lists (`antibiotics`, `microorganisms`) need a
  form `:list` follow-up; in sen8r calls and workbook cells both are
  `;`-separated readable values (abbreviations/titles), resolved by the
  engine.
- **AnalysisService durations** (`MaxTimeAllowed`, `MaxHoldingTime`) are
  day/hour/minute records: a JSON dict or form `:record` subfields both
  save; sen8r sends the form record. A few plain AT fields
  (DuplicateVariation, limits of quantification, result-options sorting)
  are silently dropped by JSON updates and poison the delegated form
  create if included in its body, so sen8r sends them as a form
  follow-up. `SelfVerification` is an integer (`-1` default, `0` no —
  reads back as null — `1` yes).
- **Workflow** uses plone.restapi `@workflow` GET/POST; submitting all
  analyses moves a sample to `to_be_verified` itself.
- **A sample’s `modified`** changes on analysis submit, not on result
  entry.
- **Passwords** cannot be read back; `PATCH @users/<id>` sets a new one.
- **Content cannot be deleted** through the API as `admin` (401); remove
  it in the UI or roll back the instance.

## Reproducing the evidence (source checkout only)

`dev/` is not shipped with the installed package. In a clone of the
repository:

``` sh
KEYRING_PASSPHRASE=... Rscript dev/probe-write-coverage.R --profile fresh
```

It creates `zz-probe-*` objects on a disposable instance and writes
`dev/spikes/results/write-coverage.csv`. Roll the instance back to its
snapshot before an acceptance run. See `CONTRIBUTING.md` /
`dev/README.md` for the script inventory.
