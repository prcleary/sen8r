# Setting up microbiology and AST with individual commands

This guide builds the microbiology/AST metadata step by step with
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md):
antibiotic classes and antibiotics, microorganism categories and
organisms, a CLSI-style breakpoints table, and an AST panel that links
them together.

**You do not need the spreadsheet for this.** The workbook importer and
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
use the same registry and write engine. The workbook is recommended for
a whole instance because it orders the sheets, validates everything
offline, and gives you a run log. Individual calls are better for a
small, reviewable change (adding one antibiotic, revising one
breakpoints table, or wiring up one panel) and are what a script or
pipeline would use day to day. Every value below can equally be entered
in the workbook sheets `AntibioticClasses`, `Antibiotics`,
`MicroorganismCategories`, `Microorganisms`, `BreakpointsTables`,
`ASTPanels` and the child sheet `Breakpoints`.

## Before you start

Install the add-ons and check them:

``` r

library(sen8r)

senaite_check_connection(profile = "lab")
senaite_has_addon("senaite.abx", profile = "lab")           # antibiotics
senaite_has_addon("senaite.microorganism", profile = "lab") # organisms
senaite_has_addon("senaite.ast", profile = "lab")           # panels + breakpoints
```

A missing add-on stops the relevant call with a `sen8r_addon_missing`
error before anything is written; a workbook import reports those rows
as `blocked` and continues with the rest.

### How to read these calls

- **Order matters.** sen8r does not reorder individual calls. Create
  classes before antibiotics that use them, categories before organisms,
  and the breakpoints table before the panel that references it.
- **References are readable values**, resolved to UIDs for you: an
  antibiotic class by title, an organism category by title, a breakpoint
  row’s antibiotic by **abbreviation**, and a panel’s antibiotics by
  abbreviation and microorganisms by species title. Multi-valued
  references are one `;`-separated string (for example `"AMP;GEN;MEM"`),
  not an R vector.
- **Direct calls use R types.** Booleans are `TRUE`/`FALSE` (not
  `"FALSE"`), counts are numbers, and thresholds are numeric
  (`mic_s = 0.25`). The workbook stores the same values as cell text
  (`FALSE`, `0.25`); the importer converts them. Either form is accepted
  by the write engine, but R code reads better with real logicals and
  numbers.
- **Blank means “leave it alone”.** On an update, a field you omit (or
  leave blank) keeps its current value; it does not clear the field. To
  change a breakpoints table, supply its **complete** set of rows again
  — the supplied list replaces the grid; it does not append to it.

### Idempotency

[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
is an **upsert by natural key** (the registry key shown by
[`senaite_fields()`](https://prcleary.github.io/sen8r/reference/senaite_fields.md)).
With the default `if_exists = "update"`:

- no object with that key → it is created (`action = "create"`);
- an identical object exists → nothing is written
  (`action = "unchanged"`);
- an object exists with different supplied values → those fields are
  updated in place (`action = "update"`).

Re-running the calls below with the same values is therefore safe. Use
[`senaite_update()`](https://prcleary.github.io/sen8r/reference/senaite_update.md)
when you want the call to fail if the object does not exist yet, and
`if_exists = "skip"`/`"error"` on
[`senaite_create()`](https://prcleary.github.io/sen8r/reference/senaite_create.md)
to change the behaviour for an existing key. All calls default to
`dry_run = TRUE`: the examples pass `dry_run = FALSE` explicitly — plan
first while you adapt them.

The breakpoints table and the AST panel are both keyed by **title**, so
their titles are their identities. Keep titles stable; renaming one
creates a new object rather than renaming the old one.

## 1. Antibiotic classes and antibiotics

Classes are keyed by title. Antibiotics are also keyed by title (the
natural key), with the WHONET-style abbreviation as a required field
used by breakpoint rows and panels to refer to them.

``` r

senaite_create("antibioticclass", list(
  title = "Carbapenems"
), profile = "lab", dry_run = FALSE)

senaite_create("antibiotic", list(
  title = "Meropenem",
  abbreviation = "MEM",          # WHONET code recommended
  antibiotic_class = "Carbapenems"
), profile = "lab", dry_run = FALSE)
```

Add the other agents the panel needs, creating each class first. An
antibiotic can point at antibiotics it may be extrapolated from
(`extrapolated_antibiotics`, abbreviations separated by `;`) — those
antibiotics must already exist:

``` r

# Ceftriaxone first, then cefotaxime extrapolated from it.
senaite_create("antibiotic", list(
  title = "Ceftriaxone", abbreviation = "CRO",
  antibiotic_class = "Cephalosporins"
), profile = "lab", dry_run = FALSE)

senaite_create("antibiotic", list(
  title = "Cefotaxime", abbreviation = "CTX",
  antibiotic_class = "Cephalosporins",
  extrapolated_antibiotics = "CRO"
), profile = "lab", dry_run = FALSE)
```

Because an antibiotic is matched by title, changing its `abbreviation`
later updates the same object — but breakpoint rows and panels refer to
antibiotics **by abbreviation**, so update those rows/panels in the same
change.

## 2. Microorganism categories and organisms

Breakpoints are organised by microorganism **category** (for example
Enterobacterales), while AST panels list individual species. Both are
keyed by title; an organism’s `category` is the category title.

The shipped example laboratory carries all eight WHO GLASS surveillance
pathogens — *Acinetobacter* spp., *Escherichia coli*, *Klebsiella
pneumoniae*, *Salmonella* spp., *Shigella* spp., *Staphylococcus
aureus*, *Streptococcus pneumoniae* and *Neisseria gonorrhoeae* (each
with `glass = TRUE`) — plus *Pseudomonas aeruginosa* and the two
enterococci for AMR training depth. The calls below show the pattern for
two of them.

``` r

senaite_create("microorganismcategory", list(
  title = "Enterobacterales"
), profile = "lab", dry_run = FALSE)

senaite_create("microorganism", list(
  title = "Escherichia coli",
  category = "Enterobacterales",
  gram_stain = "gram-",          # gram+ or gram-
  shape = "rod",
  glass = TRUE,                  # GLASS priority organism (logical, not "TRUE")
  multi_resistant = FALSE
), profile = "lab", dry_run = FALSE)

senaite_create("microorganism", list(
  title = "Klebsiella pneumoniae",
  category = "Enterobacterales",
  gram_stain = "gram-",
  shape = "rod",
  glass = TRUE,
  multi_resistant = FALSE
), profile = "lab", dry_run = FALSE)
```

## 3. A CLSI breakpoints table

A breakpoints table is keyed by title. Its rows are a child table: in a
direct call they are nested under `breakpoints`; in the workbook they
are the `Breakpoints` sheet, keyed by the table title. Each row combines
one antibiotic (by abbreviation) with one microorganism **category** (by
title — not an individual species, even when the panel lists species).

The row fields follow the published table:

- `mic_s` / `mic_r` — the MIC thresholds (µg/mL) for S and R; numeric,
  so whole numbers are fine (`8`, not `"8"`).
- `disk_content` — disk load (µg) as an integer.
- `diameter_s` / `diameter_r` — the zone-diameter thresholds (mm) for S
  and R as integers (`0` where disk diffusion is not used for that
  agent).

The values below mirror the shipped example laboratory. Treat them as a
worked example of the *shape* of the data: before clinical use, replace
them with the current edition of CLSI M100 (and your laboratory’s
adopted interpretive criteria) for each organism group and agent.

``` r

senaite_create("breakpointstable", list(
  title = "CLSI Enterobacterales",
  description = "CLSI M100, Enterobacterales (verify current edition)",
  breakpoints = list(
    list(antibiotic = "AMP", microorganism = "Enterobacterales",
         mic_s = 8,    mic_r = 32, disk_content = 10L,
         diameter_s = 17L, diameter_r = 13L),
    list(antibiotic = "GEN", microorganism = "Enterobacterales",
         mic_s = 4,    mic_r = 16, disk_content = 10L,
         diameter_s = 15L, diameter_r = 12L),
    list(antibiotic = "MEM", microorganism = "Enterobacterales",
         mic_s = 1,    mic_r = 4,  disk_content = 10L,
         diameter_s = 23L, diameter_r = 19L),
    list(antibiotic = "CIP", microorganism = "Enterobacterales",
         mic_s = 0.25, mic_r = 1,  disk_content = 5L,
         diameter_s = 26L, diameter_r = 19L)
  )
), profile = "lab", dry_run = FALSE)
```

Add one row for every organism-category/antibiotic combination your
panel reports. To revise thresholds later, re-run the same call with the
**complete** row list: the matching is by table title, differing rows
are updated in place, and re-running with identical rows reports
`unchanged`. Supplying a shorter list replaces the grid with that
shorter list — it does not merge rows. Omitting `breakpoints` altogether
leaves the existing rows untouched.

## 4. The AST panel

The panel ties antibiotics, species and a breakpoints table together. It
is keyed by title. `antibiotics` takes abbreviations and
`microorganisms` takes species titles, both as `;`-separated strings.
The four flags are logicals; for a disk-diffusion panel set
`disk_content = TRUE` and `zone_size = TRUE`, and use `mic_value = TRUE`
for an MIC panel (`method = "mic"`).

``` r

senaite_create("astpanel", list(
  title = "Enterobacterales disk diffusion",
  method = "diffusion_disk",     # or "mic"
  antibiotics = "AMP;GEN;MEM;CIP",
  microorganisms = "Escherichia coli;Klebsiella pneumoniae",
  breakpoints_table = "CLSI Enterobacterales",
  disk_content = TRUE,
  zone_size = TRUE,
  mic_value = FALSE,
  selective_reporting = FALSE
), profile = "lab", dry_run = FALSE)
```

## 5. Verify and re-run

Read the objects back (complete records, because breakpoints and panel
lists are not catalog metadata):

``` r

senaite_get_antibiotics(profile = "lab", complete = TRUE, flatten = TRUE)
senaite_get_microorganisms(profile = "lab", complete = TRUE, flatten = TRUE)
senaite_get_breakpoints_tables(profile = "lab", complete = TRUE)
senaite_get_ast_panels(profile = "lab", complete = TRUE)
```

Then re-run the same calls: every one reports `unchanged`. Changing,
say, the meropenem `mic_s` value and re-running step 3 reports `update`
for that table and leaves the other tables and the panel untouched.

## 6. The spreadsheet equivalent

The workbook holds exactly the same objects, one sheet per type, plus
the `Breakpoints` child sheet keyed by table title:

| Sheet | Contents |
|----|----|
| `AntibioticClasses` | one row per class (title key) |
| `Antibiotics` | title, abbreviation, class, optional extrapolated abbreviations |
| `MicroorganismCategories` | one row per category (title key) |
| `Microorganisms` | title, category, Gram stain, shape, GLASS/MRO flags |
| `BreakpointsTables` | title and description |
| `Breakpoints` | table title, antibiotic abbreviation, microorganism **category**, MIC/disk/diameter thresholds |
| `ASTPanels` | title, method, `;`-separated antibiotics and species, breakpoints table title, flags |

Importing it applies the same upsert semantics in dependency order and
reports `create`/`update`/`unchanged` per row. Use the workbook for a
whole instance or a large breakpoint update; use the calls above for a
targeted change. The shipped example workbook
(`senaite_write_example_workbook("example.xlsx")`) carries this setup at
full training-lab scale: all eight GLASS pathogens, a CLSI M100
training-subset breakpoints table per organism group and a matching AST
panel for each.

## What this does not do

Creating the panel metadata does not itself put AST analyses on a
sample. Applying a panel to a sample remains a browser-view step in
SENAITE (the panel is applied to an identified organism on the sample),
and the add-on-created AST services (identification, zone, MIC, report)
are managed by `senaite.ast`, not by these calls. Once results exist,
[`vignette("extracting-data")`](https://prcleary.github.io/sen8r/articles/extracting-data.md)
covers reading them back with
[`senaite_extract_ast()`](https://prcleary.github.io/sen8r/reference/senaite_extract_ast.md)
and
[`senaite_extract_isolates()`](https://prcleary.github.io/sen8r/reference/senaite_extract_isolates.md).
