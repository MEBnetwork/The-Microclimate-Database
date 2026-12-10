# 1-Data-control: the mebr app (version 0.9.103)

## Introduction

The mebr app checks and prepares a microclimate data submission for upload to BEXIS, from where it is pulled into the Microclimate DataBase (MDB). A submission is based on the MDB submission template (an Excel or ODS file, or the same tables as parquet or csv files). Data are loaded into the app, which then checks that the required tables are complete and in agreement with each other, that the submitted values are plausible and within reason, and that they meet the MDB quality criteria. Whenever potential problems are found, the app reports on them with suggestions as to how they can be fixed. Whenever a decision is required from the submitter/curator, an in-app question is shown. Upon receiving a 'Pass' (i.e., the dataset can be sent to BEXIS/MDB), the app builds the submission package ready for BEXIS. The package comprises a PDF report, a review workbook (.xlsx) and an encrypted .zip that guards the data against accidental changes before being pulled by the MDB. The back-end is an R package (`mebr`) with a Shiny front-end. The Shiny interface is not required to run the data pipeline, but allows for user interaction which the pure R pipeline is not built for.

## Steps to submission

The pipeline is made up of six steps, run in the following order (`R/phases.R`, composed in `R/run_pipeline.R`).

- **Load:** Reads the submitted files, removes the submission template's instruction and example rows, and groups the sheets by dataset identifier. To compare the original and the corrected data (e.g., column names, values), a copy of the original data is retained in memory as long as the app session remains active.
- **Clean:** Prior to checking, the submitted data is standardized and cleaned. Missing-value entries are converted to `NA`, broken characters are repaired (often happens due to encoding issues), category values and logger types are standardized, dates and times are recovered from Excel cells wherever possible, empty rows are left out and metadata rows that are exact copies are merged.
- **Validate:** Data are checked and flagged for issues (expected columns and values, cross-references between sheets, coordinates, time series, sensor heights and lengths, habitat, ...). Based on the flags, a dataset is assigned a verdict: Pass, Fail, or Rejected when the data cannot be put together at all (e.g., a missing Metadata sheet without which the submission cannot proceed). Some issues can be resolved in-app through interactive questions the submitter can answer, after which the relevant checks run again. The provided answers are used to write data into the final file.
- **Assemble:** Puts each dataset into the table structure expected by the MDB, which includes turning the time series from wide to long format and adding missing schema columns.
- **Export:** Writes the encrypted archive and generates a per-sheet plain CSV copy of the cleaned data with a README. The encrypted archive is built ONLY for a dataset that received the 'Pass' verdict.
- **Report:** Generates plots and figures, writes the PDF report, and makes an annotated review workbook (.xlsx), which highlights all cells that require further attention.

In the Shiny app, the "Check my submission" button runs the first three steps. The app stops in between to report on its findings. Then a "Build submission package" button appears, and pressing it continues from the saved state of the submitted data with the final three processing steps. In case a dataset does not receive a 'Pass' verdict, the same button shows "Build report and workbook" instead, which gives the report and the review workbook, but no submission package.

Each finding (the error flags) has a specific code (e.g., `TS_VALUE_CONFLICT`) and a severity. A **Critical** finding blocks the submission package, i.e., the dataset gets the verdict Fail, and no archive can be built. **Major** and **Minor** findings are reported, but do not prevent the archive from being built. **Adjusted** means a data point was changed by the app (e.g., a coordinate or rows it omitted). Many fixes run automatically when the transformation is reasonably safe to make, or once a submitter confirmed a change in the app. The app always reports on such changes so the submitter can check and verify them. Adjusted values are intended to be informational and advisory, and do not prevent data from being submitted. The codes, severities and their explanations are defined in `R/flags.R`.

## Running the Shiny app

A Docker Desktop (docker.com) installation is required (and needs to be running). The image is available on the GitHub container registry, with about 1.9 GB to download and ~7.6 GB on disk once pulled. To download and start the app:

```
docker run --rm -p 8080:8080 --platform linux/amd64 ghcr.io/mebnetwork/mebr-app:0.9.103
```

To build the image yourself from this folder instead (this takes 20-30 minutes the first time), open a terminal in this folder and run:

```
docker build --platform linux/amd64 -t mebr-app .
```

Then use `mebr-app` instead of `ghcr.io/mebnetwork/mebr-app:0.9.103` in the commands of this README. The image you build always matches the code in this folder.

Once the Shiny app is active, the terminal shows "Listening on http://0.0.0.0:8080". You can then access the app via http://localhost:8080 (or from whichever port you opened the app) in a browser. Press Ctrl+C in the terminal to terminate the app.

The `--platform linux/amd64` flag lets a Mac (Apple silicon) run the image through emulation. On non-mac machines this setting is simply ignored. If port 8080 is already taken, use for example `-p 8081:8080` and open http://localhost:8081.

The image does not require an internet connection once it has been pulled. Encryption of the submission archive requires a key, which is a placeholder in this repository. In practice, this means that data processed via the repository cannot be imported into the database unless the correct passphrase has been defined. The check and the report are not affected.

## Walk-through

The file `inst/extdata/ExamplePass.xlsx` is a small made-up dataset built to illustrate how the app works.

This walk-through describes version 0.9.103, the version in this repository and in the image above. Later versions of the app check more, so the same file can get a different verdict there. Each version comes with its own example file that passes on that version.

1. Open the page.
2. Upload `ExamplePass.xlsx` and press **Check my submission**. After several seconds, the verdict should show **Pass** with no Critical findings.
3. To build the submission package, answer the question about the Major findings with **Build as it is**, and on the Review tab answer "What unit are your sensor heights in?" with **Centimetres**.
4. Press **Build submission package**. After a few seconds the app offers the download `ExamplePass-submission.zip`.

## Running tests

The tests are written to verify that the app behaves and works as designed, and as described in this README. They are available in the source code (`tests/testthat`). To run them with the image, open a terminal in the source folder (the one with `DESCRIPTION`) and run, on Linux, Mac or in Windows PowerShell:

```
docker run --rm --platform linux/amd64 -v "${PWD}:/pkg" -w /pkg/tests/testthat --entrypoint Rscript ghcr.io/mebnetwork/mebr-app:0.9.103 -e "pkgload::load_all('/pkg', helpers = FALSE); Sys.setenv(NOT_CRAN = 'true'); testthat::test_dir('.', load_package = 'none')"
```

This mounts the source folder into the container, loads the package from that folder, and runs the full suite of tests. The image only provides R and the packages the code needs. The whole suite takes about 1 hour to finish (on a machine with 16 GB of memory). To run one test file, add `filter = 'ts-conflict-sheets'` (for example) to the `test_dir()` call.

## Deployment

The commands above run the app for one person, on their own computer. The same image can also run on a server, to offer the app to others as a web service. What is needed around it depends on the host, but these points apply to any setup:

- The app serves plain HTTP on port 8080 and has no sign-in of its own. A public service therefore needs a web server in front of it (a reverse proxy, e.g., Caddy or nginx) that provides the HTTPS address and, if access must be limited, the sign-in.
- Memory is the main requirement. A large submission has been observed to use about 25 GB during a check, so we advise at least 32 GB, and more when several people use the app at the same time. A memory limit on the container (`docker run --memory`) prevents one large submission from taking down the whole server.
- The settings of a hosted app are the arguments of `mdb_run_app()` (see `?mdb_run_app`): the upload limit (`max_upload_mb`, 100 MB by default), the contact address shown to submitters (`contact`), the time limit of a single run (`max_run_minutes`), and how long a finished check is kept in memory for the build (`resume_idle_minutes`). To change them, replace the image's start command, for example:

```
docker run --rm -p 8080:8080 --platform linux/amd64 --env-file mebr.env ghcr.io/mebnetwork/mebr-app:0.9.103 R -q -e "mebr::mdb_run_app(host = '0.0.0.0', port = 8080, launch.browser = FALSE, max_upload_mb = 200)"
```

- The passphrase of the encrypted archive is set with `MEBR_BEXIS_PASSPHRASE`, preferably in a file passed with `--env-file` as above, so that it does not end up in the shell history.
- Uploaded files and results are kept only in temporary folders, which are removed when the session ends.

Our own hosting notes are available on request from meb-network@outlook.com.

## Source folder structure

- `R/` stores the R code of the mebr package: the scripts for each step (load, clean, validate, assemble, export, report), the checks, the finding codes (`flags.R`) and the Shiny app itself (`app_*.R`).
- `man/` holds the help pages of the public functions (e.g., `?mdb_run_app`).
- `inst/app/` holds the app's styling (`_brand.yml`), its logo and its fonts.
- `inst/report/` contains the R Markdown templates for the PDF validation report and the rejection report, with the `assets/` folder holding the lookup tables that the clean step and the checks use (e.g., the country elevations and the logger types).
- `inst/extdata/` holds the column schema of the template (`columns_v3.xlsx`) and the example file (`ExamplePass.xlsx`).
- `tests/` holds the test suite (`tests/testthat`).

The `R/` folder has no subdirectories, so the list below groups its files by the step they belong to. Each step starts from its own function in `phases.R`, from `phase_load()` to `phase_report()`.

- **Running the R pipeline:** `run_pipeline()` in `run_pipeline.R` takes the settings checked by `mdb_config()` (`config.R`) and runs the six pipeline steps chronologically: all at once, or only load, clean and validate when `validate_only = TRUE` (the default behaviour for the Shiny app). On a re-check, after the submitter has answered questions in the app and pressed Apply, it writes those answers (such as confirmed units, licences and sensor heights) into the data between clean and validate. It does this with the `.apply_*()` functions in `run_pipeline.R`, except `.apply_campaign_split()`, which is in `campaign_split.R`. `run_revalidate()` re-checks from the state left by the earlier cleaning step, so a submitter can answer a question without the need to re-read files, and `run_build()` builds from the saved state of the last check. Most changes to the data are recorded with `record_transformation()` in `transformation_log.R`. The load step drops empty rows and columns, the submission template's instruction row and rows of free-text notes without recording them.
- **Load:** `phase_load()` reads the files, removes the template's instruction and example rows and groups the sheets by dataset identifier, based on the functions stored in `ingest.R`. The rule that recognises a row as one of the template's own example rows is in `template_rows.R`, and the rows it compares against are in `template_rows_data.R`.
- **Clean:** `phase_clean()` sequentially makes the data uniform, from missing-value codes and broken characters to dates, times and coordinates, using functions that are mostly in the `clean_*.R` and `canonicalise_*.R` files. Two checks on the time series also run here rather than in validate: the check of the time steps in `cadence_probe.R` and, as the last part of clean, the check for two different values of one sensor at the same moment in `ts_conflict_step.R`. Validate only reports on what these two latter checks found.
- **Validate:** `phase_validate()` runs the checks and compiles the results into flags/findings, together with two additional time series findings from the previous clean step. Most checks have a `validate_*.R` file of their own, but the check of the Metadata dates against the measurements is in `clean_dates.R`. The questions that are shown in the app (for a submitter to change or confirm something) are stored in several places (e.g., licence questions from `validate_licence.R`, the height, unit and campaign questions from `detect_height.R`, `detect_unit.R` and `campaign_split.R`). Finally, `translate_errors.R` translates the findings into the structure read by the report and export steps, marking each dataset that has at least one Critical finding. `phase_validate()` then gives each dataset the verdict `PASS` or `FAIL`, and `.reject_unassemblable_verdicts()` in `rejection_diagnostic.R` sets `REJECTED` for a dataset that cannot be assembled.
- **Assemble:** `phase_assemble()` calls `assemble_bexis_batch()` in `assemble_bexis.R`, where `assemble_bexis()` puts each dataset into the table structure that MDB is built upon, with the time series in long form. A dataset that cannot be assembled leads to a rejection report.
- **Export:** Using `export_bexis.R`, `phase_export()` writes the unencrypted R data file (`.rds`) and the encrypted archive of each dataset that receives the 'Pass' verdict, except in a build that only makes the report and the review workbook. Then, with `export_canonical_data.R`, it saves the plain CSV copies and a short `_README.txt` for every assembled dataset, regardless of the verdict.
- **Report:** `phase_report()` draws the plots with `report_plots.R` and uses `render_report.R` to make the PDF validation report (or the rejection report, with help from `rejection_diagnostic.R`). Most of the functions required to run the report templates are in `report_helpers.R`. `render_report.R` writes each dataset's transformations log (`<id>-transformations.csv`). `review_workbook.R` generates the review workbook. `build_submission_bundles.R` gathers the submission package of each dataset that passes, and `.app_zip_download()` in `app_backend.R` then zips it for download.
- **The Shiny app:** `mdb_run_app()` in `app_run.R` starts the app, `app_ui.R` holds the interface and `app_server.R` the required logic. The other `app_*.R` files are helper files. A separate background R session is started by `ensure_worker()` in `app_server.R` for each Shiny session (one browser tab), so the app stays responsive while checks or builds are being run. Without this separate worker, a run would occupy the app's own R process and the page would freeze until completion.

## Code glossary

The code comments use some internal jargon, which we explain below.

### The app and how it runs

**`rv`:** The one `shiny::reactiveValues()` object of a Shiny session, made at the top of `app_server()`. It holds all the bookkeeping of a given run in progress (process, run folder, log, clocks, errors), as well as the on-screen results from the previous run (verdicts, findings, previews, download pointers), a list of the questions presented to the submitter (the `*_detections` fields), the submitter's own answers and decisions, a step-back history allowing the user to return to a previous state of the dataset, and the record of answers. The validated data itself is not on `rv`; it stays in the worker ready to be processed.

**Check and build:** These are the two 'runs' a submission goes through. The check ("Check my submission", mode `"validate"`) runs the load, clean and validate phases and gives the verdict, the findings and the questions. The build (mode `"generate"`: "Build submission package" on a pass, "Build report and workbook" otherwise) then assembles, exports and reports, and produces the files to download.

**Worker:** One background R instance per Shiny session (`callr::r_session`, started by `ensure_worker()`) that runs every check and build. This makes the page stay responsive, and prevents a crash or a cancel from taking the app down. It keeps the last check's state in its own memory (`.mdb_state`, and the end-of-clean state `.mdb_clean`), so a build or a re-check can pick up from that point.

**Resume:** A build that starts from the (previous) state left by the last check (`run_build()`), or a re-check that starts from the end of the clean step (`run_revalidate()`), instead of doing a full run. Both refuse with a `mebr_cannot_resume` condition when something the kept state depends on has changed since the check, for example the uploaded files, or a coordinate correction confirmed after the check. The app then defaults to running the pipeline in full.

**Peek:** A quick look at an uploaded file before any check takes place (`.app_peek_file()`). It only reads the sheet names and headers, the SheetName column of a parquet, and a few rows of each optional sheet to see whether it is empty, and to tell whether the required Metadata, People and timeseries parts are there. In the app it runs in a short-lived process of its own (at most two at once), which is also responsible for computing the file's fingerprint (see below) and making the memory estimate (to trigger a warning if a very large file is about to be processed).

**Run reference and fingerprint:** The reference (`MDB-YYYYMMDD-HHMMSS-xxxx`) is made once per upload and is carried by every log line of that upload's runs, as well as by the error report. The fingerprint is the first 12 hex characters of the SHA-256 of the file's bytes. The reference can be used to inform the MDB team about an error, and lets us search the server log for it.

**Banner:** The status box displayed at the top of the window, which shows the verdict, the counts of findings by severity, and the build buttons together with any question that is awaiting a submitter's response or action.

### Findings and the verdict

**Flag and finding:** A problem found by one of the data checks, which is made with `make_flag()` and named with a code such as `TS_VALUE_CONFLICT`. "Flag" is the word used in code, while "finding" is what's used in the Shiny front-end. Every code, with its severity, explanation and advice, is defined once in `.FLAG_GLOSSARY` in `R/flags.R`.

**Severity:** One of Critical, Major, Minor or Adjusted (`.SEVERITY_LEVELS`, written in uppercase in the engine and in titlecase in the app and in `_FLAGS.csv`). Only a Critical finding can lead to a fail, while Major and Minor findings are reported and are advisory. The Adjusted label means that a data point was changed either by the app or after in-app confirmation by the submitter, which we record for transparency and provenance.

**Verdict:** The outcome per dataset, which follows from the findings and their severities. The verdict is set at the end of validate, and results in `FAIL` when there is at least one Critical finding, `PASS` otherwise. `REJECTED` occurs when the data cannot be assembled at all (no timeseries, or a timeseries without value columns, missing metadata), and `UNKNOWN` when the findings of a dataset could not be compiled. `UNKNOWN` means an error occurred in the app itself. A build writes its files under `PASS/`, `FAIL/` or `REJECTED/` folders named after the verdict, in the app as in a batch run.

**`CHECK_NOT_RUN`:** The Critical finding a check gives when it stopped with an error, so a file that was not fully checked cannot pass. An error caught in any step is also written to the log as a `[mebr-check]` line.

**`_FLAGS.csv`:** The table of every finding of a run, one row per dataset, sheet, severity, code, column and detail, written by both the check and the build. The app reads its findings from this file, and it is built from the same findings the PDF and the review workbook show.

### Questions and answers

**Question cards and detections:** A question the app presents to the submitter for them to decide, drawn from what the check detected (the `rv$*_detections` fields). These questions cover the unit of a group of sensors, the unit of the sensor heights, a missing height, a height on the wrong side of the surface, the licence, the DOI, a logger used in several campaigns, two sensors with the same readings, and the type of a sheet or a duplicate sheet. Most of them are on the Review tab (internal value `"Verify"`, input ids `verify_*`), while the coordinate decisions are on the Locations tab (internal value `"Geolocation"`), the Major findings question ("Build as it is" or correct the file first) is in the banner, and "which copy?" for a sheet given twice is asked on the upload panel before the check.

**Copies:** The word is used for two different things. A sheet given twice (`sheet_copies`) is the same sheet in two uploaded files, and the submitter picks which copy to use. Copied series (`TS_DUPLICATE_SERIES`, `dup_series_*`) are two sensors with the same readings, and the submitter can answer that a pair is not a copy.

**Staged, held and applied answers:** An answer is staged when the submitter has chosen it but not yet pressed Apply. Apply then acts on everything that was staged in one go, and the answer becomes a decision on `rv`. Some answers change no data and are only held on `rv` until the build. These are the answer that the heights are in centimetres, a sheet kept as it was named at data upload, a height confirmed as recorded, and the DOI answer. Applied answers accumulate across Applies (`rv$unit_answers`, `rv$licence_answers`, ...), because an answered question is no longer detected on the next check.

**Apply and re-check:** The Review tab's single button (`input$verify_apply`). It turns the staged answers into decisions, adds them to the record of answers, saves a step-back point and runs the check again with every decision so far (`launch_run("validate")`). The swap and "already WGS84" decisions from the Locations tab are not handled by Apply: they are kept until the build, which applies them in its clean step. Restoring dropped decimals is the exception: it takes effect on Apply, and the file is then checked again from the start.

**Step back:** Each Apply, and each build, saves a snapshot of the results and decisions on screen in `rv$history` (`.APP_STATE_SNAPSHOT_FIELDS`, `.APP_DECISION_FIELDS`), so "Undo" restores the previous point at once without a new run. It also drops the worker's kept state, so the next build runs in full.

**How answers reach the data:** Every applied answer goes as an argument of `mdb_config()` (`unit_answers`, `sheet_drop`, `sensor_height_convert`, and so on) into each later re-check and into the build. The coordinate decisions are applied inside clean, and the others are written in after clean and before validate, except the answer that two sensors are not copies, which validation reads without changing the data. Each change is written to the transformations log.

**Repairs and the decimal restoration:** Some values we repair automatically in clean and report as Adjusted, such as a coordinate whose decimal separator was lost and that then lands in the declared country (decimal repair). The app only proposes changes that are at best a guess, and applies them after the submitter confirms. These are the latitude/longitude swap, the "already WGS84" fix, the decimal restoration of projected coordinates (`rv$decimal_restore`), moving a height to the other side of the surface, and converting all heights from metres or millimetres.

**Record of answers:** What the submitter was asked and what they answered, built up step by step in `rv$confirmations`, since the inputs are reset after each Apply. The build hands it to the report (`mdb_config(submitter_confirmations = )`), which prints it as "What you confirmed" and checks each requested change against the transformations log, and the Review tab shows it once a build is done. It is included in the PDF, but not in the encrypted archive.

### The data and its cleaning

**Phases:** The six steps in `R/phases.R`, run in order by `run_pipeline()`: `phase_load` reads the files and removes the template's rows, `phase_clean` makes the values uniform, `phase_validate` runs every check and decides the verdict, `phase_assemble` builds the MDB table structure (the timeseries from wide to long), `phase_export` writes the archive and the CSV copies, and `phase_report` writes the plots, the PDFs and the review workbook.

**Dataset and `id`:** One submission as handled by the pipeline, keyed by its identifier. A workbook is read as one dataset, named after the file, and flat files named `<Type>_<id>` (for example `TIMESERIES_<id>.parquet`) are read as sheets of that dataset. In the app, every upload is saved (temporarily, as long as the session is active) under the confirmed submission id before a run.

**`state`, `norm` and `norm_orig`:** `state` is the list the phases pass on, each adding its own fields. `state$norm$data[[id]][[sheet]]` holds the sheets as cleaning ('normalizing') rewrites them; `norm_orig` is a copy taken after the template's rows are removed and before any other change, and the review workbook is written from it.

**Canonical form:** The one standard spelling the schema expects for a value or a column name (for example `CC0` for "CC-Zero"); to canonicalise is to rewrite to it. Data is read leniently but rewritten strictly, and every such change goes into the transformations log.

**Schema and vocabulary:** The schema is `inst/extdata/columns_v3.xlsx`, read by `parse_schema()`, which gives for each sheet and column a validation type (`LEVELS`, `BINOMIAL`, `RANGE`, `YEAR`, `NUMERIC`, `EMAIL`, `ORCID`, `DOI`, or `NO_CONTROL` for none) and a severity. For `LEVELS` and `BINOMIAL` columns it also lists the allowed values, which is what we call the vocabulary. Clean first rewrites known variants and aliases (`.LEVEL_ALIASES`) to an allowed value, so validate flags only values that are really not allowed or cannot be interpreted as an alias (`SCHEMA_LEVELS_VIOLATION`).

**Instruction row and example rows:** The submission template comes with an instruction row under the header and filled-in example rows. Load removes the instruction row (matched against the template's instruction text), sparse rows of prose notes, and rows equal cell for cell to one of the template's example rows. The removed example rows are reported as Adjusted (`TEMPLATE_EXAMPLE_ROWS_REMOVED`).

**NA sentinels:** Text that stands for a missing value (`"NA"`, `"N/A"`, `"#N/A"`, `"NaN"`, `"NULL"`, `"None"` and their case variants; `.NA_SENTINELS`). The first clean step turns them into a real `NA`, so later checks skip those cells. A bare `"NA"` is kept in a country-code column, where it is the code of Namibia. Timeseries sheets of 10,000 rows or more are not scanned, because their reading columns hold numbers and cannot contain such text; smaller sheets, timeseries included, are all scanned.

**Ghost rows and columns:** Load drops every row and column that is entirely empty (`clean_ghosts()`). In clean, an `NA_*` ghost row is a timeseries row whose Raw_data_identifier starts with `NA_` (left by a wide-to-long conversion where the base identifier was missing), has no year, month or day, and contains no reference to a Metadata row. Only rows that meet all three of these conditions are removed. The next step leaves out timeseries rows that hold a sensor name and nothing else, and reports them as Adjusted.

**Default fills:** Clean fills three kinds of blanks where the answer is apparent: an entirely empty People link (`META_ID`, `SURVEY_ID`) becomes the range of all Metadata rows, empty vegetation and trait availability cells (`SPECIES_COMPOSITION`, `SPECIES_TRAIT`) become `NO`, and an empty `SENSOR_SHIELDING` becomes `NO` where a shield is not applicable (e.g., a sensor below the soil surface). Each fill is written to the transformations log, and the People link fill is also reported as Adjusted.

**Raw_data_identifier (RDI):** The identifier of one logger or sensor series. A Metadata row names the RDI it describes and the timeseries rows link to the same RDI; the cross-reference check makes sure the two agree in both directions.

**`META_ID`:** The identifying number of a Metadata row. A People row links a person to Metadata rows through its `META_ID` cell, written as numbers or ranges such as `1-80`; clean renumbers duplicated META_IDs where that is safe and fills or recovers the People links.

**`clim_ts_values`:** A column in the template's long timeseries layout. Each sensor series then has its own RDI, while the wide layout gives the time series sheet one measurement column per sensor.

### The outputs

**Review workbook:** The file `<id>_for_review.xlsx` holds the submitter's own sheets as they were initially submitted, each row with two added columns, `_FLAGS_` and `_MAX_SEVERITY_`, which are coloured by severity, plus a Summary sheet and a glossary of the findings that came up. 

**Transformations log:** Every change the pipeline makes to the data (a renamed column, a coerced value, a removed row, a derived date, a reprojection, an applied answer) is recorded with `record_transformation()`, with the value before and after transformation. It is written per dataset as `<id>-transformations.csv`, per run as `_TRANSFORMATIONS.csv`, and printed in the PDF.

**PDF report:** The file `<id>-report.pdf` is the validation report rendered from `inst/report/pipeline_report.Rmd`, which shows the verdict, the findings, figures, the transformations, the record of answers and the location checks. A rejected dataset gets `<id>_REJECTED.pdf` from `rejection_report.Rmd` instead. The PDF report also holds the details for the BEXIS submission form, such as the authors grouped by role, the DOI, and a suggested title and abstract.

**Submission package:** For a dataset that receives the 'Pass' verdict, the build gathers these files in a `submission/` folder: the PDF report, the review workbook, the encrypted archive, a copy of each input file used and the per-sheet CSV files (`build_submission_bundles()`); the app offers a download for this package named `<id>-submission.zip`. Any other build offers `<id>-report-and-workbook.zip` (or `<id>-report.zip` when there is no workbook).

**Encrypted archive:** This is the file (named `<id>-BEXIS.zip` in the submission package) that will be stored on BEXIS and pulled into the MDB platform. It holds the dataset in the `FULL.OUTPUT` structure required for MDB (`DATA`, `REPORT`, `ERRORS`), saved as an R data file, encrypted with AES-256-CBC under the SHA-256 of a passphrase, and zipped. It is built only for a `PASS` and not for a report-only build. Without the passphrase (`MEBR_BEXIS_PASSPHRASE`) a placeholder key is used, and MDB will be unable to import and open the archive.

## Known issues

The main issues we are aware of in this version are listed in [KNOWN_ISSUES.md](KNOWN_ISSUES.md). These are bugs or gaps in the app's current capabilities that can let wrong or unchecked data reach the database, or cause silent data loss. We are still developing the app and plan to fix as many of them as possible in later releases.

## Licence

The code is released under the MIT licence, with copyright held by the MEB Network (see `LICENSE`).

The MEB Network logo is not covered by the MIT licence.

The habitat classes come from the IUCN Habitats Classification Scheme, version 3.1 (iucnredlist.org). The source of this and every other lookup table is given in `inst/report/assets/README.md`.

The country elevation and time zone abbreviation tables in `inst/report/assets/` are taken from Wikipedia and are available under the Creative Commons Attribution-ShareAlike 4.0 licence, not the MIT licence. Their exact sources are listed in that file as well.

The app includes two fonts in `inst/app/fonts`: Montserrat and Libre Baskerville. Both are available under the SIL Open Font License, version 1.1, and the licence texts are included next to the font files.

## Authors

- Rémy Beugnon
- Bedassa Chenaka
- Stijn Van de Vondel (maintainer, meb-network@outlook.com)
- Jonas Lembrechts

## Acknowledgements

The first prototype was built together by the authors. Much of the current code was written with the help of an AI coding assistant (Claude, by Anthropic), under the direction of Stijn Van de Vondel, who developed, reviewed and tested it. The authors take full responsibility for the code.
