# Shared AWQP dictionaries in R

The ALS tool reads location and treatment labels from the public
[AWQP label-maker export](https://github.com/CSU-Agricultural-Water-Quality-Program/awqp-label-maker/blob/main/config/als_data_cleaning_tool_dicts.R).
It retains the other dictionaries, existing matching and event-count correction
rules, cleaning calculations, and CSV columns. Historical sample codes map to
the selected catalog's labels. For example, the bundled catalog interprets
`JY`, `BCR`, and `BRR` as **Bear River Ranch**; `JYN` remains its inflow code.

## Normal processing

Open the RStudio project and work from the repository root. Set data paths in
`Code/config.R` as before, then run:

```r
source("Code/file-merger.R")
dat <- returnAllFiles(d = directory, tss_fp = tss_file_path, export = TRUE)
# Or process one input:
# dat <- returnSingleFile(path = "path/to/synthetic-or-local-input.xls")
```

Each `returnAllFiles()` or `returnSingleFile()` call starts a processing run.
At its beginning the tool checks upstream `main` once, resolves it to a full
Git commit, and downloads the dictionary at that immutable commit if it is not
already cached. No API key or GitHub account is required. Requests use a
five-second timeout each (normally one commit lookup and, for a new revision,
one dictionary download). GitHub rate limits and unavailable networks use the
same fallback path as other download errors.

The selected location/treatment dictionaries and their matching tables remain
fixed throughout the run, including ALS, Kelso, and TSS inputs. A site-selector
batch builds its data once and passes that data and its provenance to every
site report. Direct calls to internal helpers such as `processData()` use the
bundled dictionary loaded when sourcing the script; use the public processing
functions for automatic updates and recorded provenance.

The console reports the source, full upstream commit, and catalog Git blob SHA.
Both HTML report templates also display these revisions. An unavailable update
is reported and falls back to the most recently validated cached copy, then to
the tracked bundled snapshot. A fresh checkout therefore works offline without
a prior successful download. Existing R package requirements still apply.

## Offline operation

Set options **before starting a processing call or knitting a report**:

```r
options(awqp.dictionaries.offline = TRUE)
source("Code/file-merger.R")
dat <- returnAllFiles(d = directory, export = FALSE)
```

Offline mode makes no dictionary network requests. It selects a validated cache
or the bundle. Restore normal update checks with:

```r
options(awqp.dictionaries.offline = FALSE)
```

This option controls dictionary requests; package installation and remote report
assets are separate from dictionary loading.

## Reproduce a specific upstream revision

Use the **full upstream Git commit SHA**, rather than a branch name, abbreviated
SHA, or catalog blob SHA. The two SHAs identify different objects.

```r
options(
  awqp.dictionaries.commit = "59abe2fb620d1b34bf3c54fbfb0062300e8f0146",
  awqp.dictionaries.offline = FALSE
)
dat <- returnAllFiles(d = directory, export = TRUE)
```

A pinned run downloads only that exact commit or uses its validated local copy.
It never resolves `main` and never substitutes a different revision. If the
exact revision is unavailable or invalid, processing stops with an explanatory
error. Once downloaded, use the same commit with `offline = TRUE`. The bundled
revision also works as an offline pin on a fresh checkout.

To follow upstream again:

```r
options(awqp.dictionaries.commit = NULL)
```

## Output provenance

CSV exports keep their existing columns. Each tool-generated CSV has an adjacent
file named `<output.csv>.awqp-dictionaries.dcf`. Keep this file with the CSV.
It records the upstream repository and path, commit, catalog Git blob SHA,
dictionary checksum, selection source, pin/offline settings, and run start time
in UTC. Site CSV sidecars retain the batch data's revision rather than loading
the current catalog during rendering.

Returned data frames also carry this information without adding columns:

```r
provenance <- attr(dat, "awqp_dictionary_provenance")
provenance$upstream_commit
provenance$catalog_git_blob_sha
```

If exporting data yourself, capture the attribute before transformations that
may discard custom attributes, then write its sidecar:

```r
write_awqp_provenance(provenance, "my_analysis.csv")
write.csv(dat, "my_analysis.csv", row.names = FALSE)
```

Reproducing a complete analysis also requires the same inputs, ALS tool version,
R environment, and analysis settings; pinning dictionaries controls only their
interpretation of sample codes.

## Validation and unresolved sample IDs

The loader accepts exactly the three expected literal data assignments, without
sourcing arbitrary downloaded R code. Both dictionaries must be nonempty named
lists of character codes. The existing validation rule is retained: a code,
after case and surrounding-whitespace normalization, cannot name multiple
labels within one dictionary. The catalog revision must be a full Git blob SHA.
Local copies must match their recorded checksum and revision metadata.

Malformed downloads are rejected before cache promotion. Previous complete cache
copies are retained. An unwritable cache produces a warning and the validated
download can still be used in memory for that run.

Before processing, a preflight audit inspects every selected ALS result, sample
metadata, Kelso result, and eligible TSS input. It checks for missing or
unrecognized alphabetic codes, absent locations, and conflicting location or
treatment interpretations. This includes an unknown site prefix paired with a
known treatment, which could otherwise inherit the treatment's location. Raw
imports are retained in memory and reused during processing so both passes use
the same input frames without reading the files twice.
Numeric event/date/fraction suffixes, standalone `D`, historical terminal numeric
suffixes such as `-10D`, and the existing `O1`–`O8` event-count corrections remain
permitted. Site-qualified blanks such as `BK-NHC-01-GB-10` may include the `BK`
QC marker and one recognized research location; this is not a location conflict.
The validator preserves the original sample ID and existing parser mappings.
It does not change duplicate flags: the existing parser detects `-D`, so accepting
an attached suffix such as `-10D` does not itself classify that row as a duplicate.

### Stagecoach ID convention

New IDs put the Stagecoach location code `SC` before the treatment code. The
shared catalog exports `SC-SCA`, `SC-SCI`, `SC-SCO`, `SC-MOR`, and `SC-TR`
under both the Stagecoach location and their respective treatments. The full
prefix takes precedence over its nested historical alias `SC`. Standalone `SC`
and `SB` in older IDs still map to Stagecoach ISCO, as does the canonical
treatment code `SCISC`. Historical compound prefixes such as `SB-SCI` still
map to their specific treatments. When adding a Stagecoach treatment, enter its
full `SC-<treatment>` alias in the Label Maker catalog and regenerate the R export.
The ALS [bundled revision record](../config/awqp-dictionaries/revision.dcf)
identifies the catalog version by upstream commit and catalog blob SHA.

### Warnings and manual inspection

The audit distinguishes two kinds of findings:

- **Review:** processing may continue with unchanged parser behavior. These flags
  include attached numeric-`D` annotations, event-count corrections, missing
  collection methods or event numbers, missing/unparseable collection dates after
  checking available source dates and paired metadata,
  conflicting dates within a sample ID/work order, and a work-order value that
  differs from the filename when the column actually identifies a work order.
  These are possible issues, not confirmed typos.
- **Error:** an ID cannot be interpreted safely, or an input cannot be read.
  The audit inspects the other selected inputs, emits a warning, saves the complete
  inspection report, and then asks whether to proceed with interpretable records.
  Choosing **Stop/No** ends the run without analytical exports. Choosing
  **Proceed/Yes** excludes unresolved sample IDs and unreadable files from this
  run, then processes the remaining records. Original input files are unchanged.

The default `awqp.qc.action = "ask"` uses an RStudio confirmation dialog where
available, an interactive console/native dialog, or a Windows Yes/No dialog for
noninteractive knitting. No is the default console/Windows choice. If a dialog
cannot be displayed, the report is saved and the run requests an explicit setting;
absence of input never counts as approval. For unattended/headless runs, choose
the policy before starting:

```r
options(awqp.qc.action = "proceed") # process interpretable records, log exclusions
# options(awqp.qc.action = "stop")  # save inspection reports, then stop
# options(awqp.qc.action = "ask")   # restore the interactive decision
```

The choice and its time are saved in `decision.dcf`. An approved partial run also
writes `exclusions.csv`, annotates each finding's disposition in `inspection.csv`,
and displays a batch-exclusions notice in the resulting HTML reports. The batch
summary retains the failures/exclusions messages. A failed site render does not
prevent other sites from rendering or hide their completed reports; if no site
can produce a report, the run explains that no report completed.

The site-selector console shows one progress line per site and reports the
completed and failed sites. It prints the paths to the inspection HTML and CSV
when there are findings, `exclusions.csv` after a proceed decision, and the dated
batch-summary CSV after a batch. Each run creates a
`site_selector_processing_YYYY-MM-DD_*.log` with detailed sample-processing
warnings, input-specific EPA mapping messages, and site-render errors. A
preflight decision prompt appears after the inspection files are saved.
Other processing calls display the full preflight warning in the console.

Every flagged record in the inspection CSV includes the issue, severity, source file, paired metadata file
when available, work-order source, and dictionary revisions. Work orders taken
from filenames are explicitly labeled. Dates are linked by exact sample ID and
work order when a work order is available, so a repeated ID in another work order
does not supply an unrelated date. Missing context stays missing; source values
are not automatically edited.

The Kelso importer retains `Date Collected`, `Project` (the parent Houston work
order), `Service Request` (the subcontract work order), and `Lab Code` as QC
context without adding analytical output columns. Date-only values such as
`4/15/2026` are recognized. For `-Samples.xls`, `LAB ID` values such as `-01` are
lab-sample suffixes; the parent work order comes from the filename. Those suffixes
are not compared with Houston work orders. The existing merger still obtains its
analytical collection dates from sample metadata and TSS as before. The preflight
checks dates only after its contextual metadata linkage, not simply because a
raw result table lacks a date column.

Each run with findings creates a new timestamped subfolder under:

- `site_selector_temporary_results/QC Inspection/` for site-selector knitting;
- `YTD Water Report/QC Inspection/` for other public processing calls.

Inspection files are written even when `export = FALSE` or the preflight prevents
knitting from finishing. Existing analysis outputs are not overwritten by the
inspection report. Review flags also appear visibly in successful HTML reports;
site reports display flags for the selected site's IDs. The separate inspection
files cover the full run, including laboratory-QC inputs.

To choose another inspection location:

```r
options(awqp.qc.dir = "C:/local-qc-reports")
```

Returned data carry the audit separately from measurement columns:

```r
inspection <- attr(dat, "awqp_qc_report")
inspection$issues
inspection$html_file
```

Open the inspection HTML or CSV, compare flagged records with the source exports
and field records, and correct confirmed mistakes in the appropriate source or
catalog before rerunning. A stale dictionary or an unsupported annotation can
also cause a flag. The audit cannot detect a plausible but incorrect value that
otherwise follows all recognized conventions.

The loader validates catalog structure, not the scientific correctness of an
upstream label. It does not update the existing coordinate key when labels
change; existing missing-coordinate warnings still apply.

## Cache and maintainer checks

Runtime copies live in `cache/awqp-dictionaries/<upstream-commit>/`, ignored by
Git through the existing `/cache/` rule. Each complete directory contains the R
dictionary and `revision.dcf`. Downloads are validated in temporary files and
then staged in a separate directory before promotion. Incomplete staging
directories are excluded from fallback. The tracked offline snapshot lives in
`config/awqp-dictionaries/` and is never changed by a processing run.

Optional settings:

```r
options(awqp.dictionaries.timeout = 3) # seconds per request; at least 1
options(awqp.dictionaries.cache_dir = "C:/local-awqp-cache")
```

Keep the cache when working offline. An exact cached revision may be needed
for an earlier analysis. To carry a pin to another computer, copy its complete
cache directory and set that computer's `cache_dir`, or download the pin online
first. Cache checksums detect accidental edits; they are not a cryptographic
signature from the upstream publisher.

From the repository root, run the synthetic tests with:

```r
system2(file.path(R.home("bin"), "Rscript"),
        c("--vanilla", "tests/test-awqp-dictionaries.R"))
```

From a terminal, optionally include the anonymous live-download smoke check:

```text
Rscript --vanilla tests/test-awqp-dictionaries.R --live
```

Tests use temporary synthetic fixtures and outputs; they do not read confidential
observations or modify existing analysis outputs. To deliberately refresh the
tracked bundle after reviewing a specific upstream commit, maintainers can run:

```text
Rscript --vanilla tests/refresh-bundled-snapshot.R <full-upstream-commit-SHA>
```

Review both bundled files in Git and rerun tests. The bundle uses LF line endings
so its recorded checksum also survives a fresh Windows checkout.
