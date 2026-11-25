# =============================================================================
# config.R
#
# mdb_config(): the single configuration object every pipeline run takes. It
# validates its inputs, fills defaults (including the bundled report templates
# and column reference from inst/), and returns a plain list of class
# "mdb_config". The batch driver, the environment-variable adapter, and a Shiny
# front-end all build one the same way, and run_pipeline() takes its settings
# from it. Two kinds of setting still come from outside it: the BEXIS
# passphrase, for which the MEBR_BEXIS_PASSPHRASE environment variable is read
# first, and the contact address and app mode that the reports read from the
# mebr.contact and mebr.submitter_app options.
# =============================================================================

# Resolve a file bundled under inst/ of the installed (or loaded) package.
.mebr_asset <- function(rel) {
  p <- system.file(rel, package = "mebr")
  if (!nzchar(p)) {
    stop("Bundled asset not found in package 'mebr': ", rel,
         "\n(Was the package installed with its inst/ files?)", call. = FALSE)
  }
  p
}

# Resolve a bundled asset (a CSV lookup or PNG) when a loader runs, so the copy
# in the installed package's inst/report/assets folder is found. Do not call it
# in a top-level constant. Those are evaluated at build time, before the package
# is installed, and would keep "". `fallbacks` are the older paths relative to
# the working directory, kept so a source()-based run still finds the asset.
# Returns NA when none exists (callers already handle NA).
.mebr_find_asset <- function(filename, fallbacks = character(0)) {
  cands <- c(system.file("report", "assets", filename, package = "mebr"), fallbacks)
  hit <- cands[nzchar(cands) & file.exists(cands)]
  if (length(hit)) hit[1] else NA_character_
}

# Escape regex metacharacters so a literal string matches only itself in grepl().
.escape_regex <- function(x) gsub("(\\W)", "\\\\\\1", x, perl = TRUE)

# The MDB team's contact address. This is the one place it is written down: the
# app, the error report and both PDF reports read it through .mdb_contact(), so
# a deployment changes it once, with mdb_run_app(contact = ) or
# options(mebr.contact = ).
.MDB_CONTACT_DEFAULT <- "meb-network@outlook.com"

# The address of the MDB data sharing agreement, which the Review tab's licence
# question links to ("The three licences are set out in the MDB data sharing
# agreement."). The agreement is still being drafted, so the address is empty
# and the sentence is not shown. Once the agreement has an address, set it with
# options(mebr.data_sharing_agreement_url = "https://...") in the command that
# starts the app, or change the default "" in this function. This is the one
# place the address is read. Only an http or https address counts: anything else
# is read as empty, so a mistyped setting hides the sentence rather than writing
# a broken link. The option is read each time the function is called, never
# stored.
#' @noRd
.mdb_agreement_url <- function() {
  x <- getOption("mebr.data_sharing_agreement_url", "")
  if (is.character(x) && length(x) == 1L && !is.na(x) &&
      grepl("^https?://[^[:space:]\"'<>]+$", trimws(x))) trimws(x) else ""
}

# Is `x` one plain email address? Deliberately strict: the address is pasted
# into mailto: links, a JavaScript string and LaTeX, and a plain address needs
# no escaping in any of them beyond the underscore in LaTeX text.
#' @noRd
.mdb_contact_ok <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) &&
    grepl("^[A-Za-z0-9._+-]+@[A-Za-z0-9-]+([.][A-Za-z0-9-]+)+$", x)
}

# The contact address in effect: the mebr.contact option when it holds a plain
# address, else the default. Read at use time, never frozen, so the worker
# process (which the app hands the option, see launch_run) prints the same
# address as the app does.
#' @noRd
.mdb_contact <- function() {
  x <- getOption("mebr.contact")
  if (.mdb_contact_ok(x)) x else .MDB_CONTACT_DEFAULT
}

# Whether this R process is building for the submission app. The app's worker
# sets options(mebr.submitter_app = TRUE) on every call, just as it sets the
# contact address (launch_run in R/app_server.R). A batch run, or mebr used
# directly, does not. render_report_batch() reads it, so a PDF report built in
# the app describes the app's download and speaks to the submitter, whereas a
# batch run's report describes its output folder and is written for a curator.
#' @noRd
.mdb_submitter_app <- function() isTRUE(getOption("mebr.submitter_app", FALSE))

# ---- How a submitter gets the package to us -----------------------------------
# Submitters email the submission package to the MDB team. Every sentence that
# tells them so is built with .mdb_send_it() below, so the verb ("email") and
# the words around it change here, in one go. The address after "at" is not part
# of that: it is .mdb_contact(), formatted where it is used (a mailto link in
# the app, latex_mailto() in the PDF, plain in the README). So a route that is
# not an email address (an upload page, say) also means revisiting the "at
# <address>" part in each place below. The places that use it, and what each one
# says (<address> is .mdb_contact()):
#
#   R/app_server.R, .render_welcome()
#       the welcome's third step, "Get your result": "See your verdict, then
#       build the submission package if it passes, and email it to the MDB team."
#   R/app_server.R, .app_package_next_step()
#       the "Your submission package is ready" banner: "Download it and email it
#       to the MDB team at <address>." (the address as a mailto link)
#   inst/report/pipeline_report.Rmd, .render_next_steps()
#       the PDF's "What to do next" box, one sentence in each of its branches:
#       did not pass: "Do not email the dataset to the MDB team until the check
#           reads PASS."
#       passed, no package built: "Build the submission package when your data
#           is ready, and email it to the MDB team at <address>."
#       passed, package built: "Email the submission package (this PDF, the
#           review workbook, the encrypted archive, your data as CSV files, and
#           your source file) to the MDB team at <address>."
#   R/export_canonical_data.R, export_canonical_data_one() via
#   .canon_readme_next_step()
#       the data folder's _README.txt, "What to do next", in the same three
#       cases as the PDF, plus a fourth with no instruction to send: a passing
#       dataset whose archive could not be built is told to contact the MDB
#       team, as the PDF's banner does. It sits in <id>/data/ of a run's
#       output, not in the submission/ folder the app hands out
#       (build_submission_bundle leaves it out), so it is read by whoever opens
#       the run's output folder.
# Two other texts are left as they are, because they name no route: the PASS
# headline "Ready to package and send" (.verdict_spec) and the Findings tab's
# "you're good to build and send" (R/app_server.R). The error report's "Send
# this file to the MDB team" is about an error report, not the package, and
# stays too.
#
# tests/testthat/test-send-instruction.R fails when the instruction is written
# out anywhere else in R/ or inst/, so a new place has to call .mdb_send_it()
# and be added to this list.
.MDB_SEND_BY <- "email"

# "email it to the MDB team", or with `at` (an address that the caller has
# already formatted for where it goes: a link in HTML or LaTeX, plain text
# otherwise) "email it to the MDB team at <at>". `what` is what is sent, and
# `capital` makes the sentence start with a capital letter.
#' @noRd
.mdb_send_it <- function(what = "it", at = NULL, capital = FALSE) {
  s <- paste(.MDB_SEND_BY, what, "to the MDB team")
  if (length(at) == 1L && !is.na(at) && nzchar(at)) s <- paste(s, "at", at)
  if (isTRUE(capital)) s <- paste0(toupper(substr(s, 1L, 1L)), substring(s, 2L))
  s
}

#' Build a validated pipeline configuration
#'
#' Constructs the configuration object consumed by [run_pipeline()]. Defaults
#' for the report templates and the column reference resolve to the copies
#' bundled in the package (`inst/`), so a caller normally only supplies
#' `data_dir` and `output_dir`.
#'
#' @param data_dir Path to the submission folder to process, or to one file in
#'   it, which is then the only file processed (`file_filter` is ignored). Must
#'   exist.
#' @param output_dir Path the run writes to. A dated sub-folder is created
#'   inside it per run. The interactive resolution / prompting that the
#'   command-line workflow uses lives in [run_pipeline_from_env()], not here.
#' @param validate_only If `TRUE`, run load -> clean -> validate and stop
#'   (skip assemble / export / report). Default `FALSE`.
#' @param file_filter Optional character vector of file-name fragments; only
#'   matching files in `data_dir` are processed. `NULL` (default) runs all.
#' @param reference_year Integer upper bound for YEAR validation. `NULL`
#'   (default) pins the calendar year at construction time.
#' @param columns,rmd_path,rejection_rmd_path Paths to the column reference
#'   workbook and the two report templates. `NULL` (default) uses the bundled
#'   copies.
#' @param run_tag Optional shared output-folder name. When supplied (e.g. by
#'   [run_batches()] so every batch shares one folder), it is used verbatim as
#'   the run sub-folder instead of the default `<date>_<tag>`. `NULL` (default)
#'   builds the dated name.
#' @param bexis_passphrase Optional passphrase for the encrypted BEXIS archive.
#'   It is set as the `mebr.bexis_passphrase` option for the run, so when the
#'   `MEBR_BEXIS_PASSPHRASE` environment variable is set, that variable is used
#'   instead. `NULL` (default) resolves it from the `MEBR_BEXIS_PASSPHRASE`
#'   environment variable, then the `mebr.bexis_passphrase` option, then a
#'   non-secret placeholder. The real passphrase is never stored in the package.
#' @param geo_apply_swap If `TRUE`, swap the Latitude and Longitude columns
#'   during clean, before the checks, in each dataset where the swap check finds
#'   swapped coordinates (a Major `GEO_LATLON_SWAP`); a dataset where it finds
#'   none is left alone. The swap is recorded as a transformation and reported
#'   as an Adjusted `GEO_SWAP_ADJUSTED` finding. The submitter app sets it on a
#'   build, never on a check, once the submitter has confirmed the swap on the
#'   Locations tab. `FALSE` (default) changes nothing, and the swap stays a
#'   finding.
#' @param geo_apply_crs4326 If `TRUE`, set the declared EPSG to 4326 during
#'   clean, before the checks, for a dataset that declares a projected EPSG
#'   while its coordinates are already degrees (a Major `GEO_CRS_MISMATCH`).
#'   This is not checked again here: every numeric EPSG value on the first sheet
#'   with an EPSG column (the Metadata sheet first) becomes 4326, unless the
#'   first of them already is. The coordinates are not changed. The change is
#'   recorded as a transformation and reported as an Adjusted
#'   `GEO_CRS_ADJUSTED` finding. The submitter app sets it on a build, never on
#'   a check, once the submitter has confirmed on the Locations tab that the
#'   coordinates are WGS84. `FALSE` (default) changes nothing, and the mismatch
#'   stays a finding.
#' @param geo_apply_decimal_restore If `TRUE`, restore during clean, before the
#'   checks, a decimal separator dropped from projected coordinates (5282521,49
#'   read as 528252149), the case of a Critical `GEO_CRS_MISMATCH` where most
#'   coordinates do not reproject to a place on Earth. Each easting and northing
#'   is divided by the one power of ten that brings it inside the declared
#'   country (the bounding box of the first two-letter Country_code, with a
#'   margin), and a row is changed only when both values find exactly one. The
#'   declared EPSG is kept, rows that cannot be placed keep their values, and
#'   the change is recorded as a transformation. It is not applied when
#'   `geo_review_as_submitted` is `TRUE`. The submitter app sets it on the check
#'   and the build once the submitter has chosen "Use the restored coordinates"
#'   on the Locations tab and applied it from the Review tab. `FALSE` (default)
#'   changes nothing.
#' @param sheet_reclassify Optional named character vector: the sheet type the
#'   submitter confirmed for a sheet whose columns fit another type than its
#'   name says. Names are sheet names, matched exactly; values are
#'   `"METADATA"`, `"PEOPLE"`, `"VEGETATION_METADATA"`, `"VEGETATION_DATA"` or
#'   `"SPECIES_DETAILS"`. For two sheets that were swapped, for example,
#'   `c("Vegetation data" = "VEGETATION_METADATA",
#'   "Vegetation metadata" = "VEGETATION_DATA")`. The data is not changed: the
#'   sheet-type check skips the sheets named here, and assembly packages each
#'   as its confirmed type, with a transformation record. A name that is not a
#'   sheet of the dataset, or a type not in that list, is ignored. The
#'   submitter app fills it from the Review tab. `NULL` (default): every sheet
#'   is packaged by its name, and each such sheet stays a Major
#'   `SHEET_ROLE_MISLABELLED` or `SHEET_ROLE_SWAPPED` finding.
#' @param sheet_drop Optional character vector of sheet names: the sheets the
#'   submitter confirmed are a duplicate of another sheet. Each is removed
#'   after clean and before any check, from every dataset that has a sheet of
#'   that name (compared ignoring case and surrounding spaces), with a
#'   transformation record, so it is not checked, assembled or packaged. A
#'   name that matches no sheet changes nothing. The submitter app fills it
#'   from the Review tab. `NULL` (default) removes nothing, and each such sheet
#'   stays a `SHEET_CONTENT_DUPLICATE` finding.
#' @param sensor_height_convert Optional character vector of the changes the
#'   submitter confirmed for SENSOR_HEIGHT in METADATA. `"all_mm"` or `"all_m"`:
#'   every height was given in millimetres or metres, and each numeric height is
#'   divided by 10 or multiplied by 100. Only one of the two is applied (the
#'   last one given), and `"unit_mm"` and `"unit_m"` are then ignored. Without
#'   it, `"unit_mm"` divides by 10 only the heights above 1000 or below -1000,
#'   and `"unit_m"` multiplies by 100 only those between -1 and 1 (but not 0).
#'   `"sign_flip"`: each height on the wrong side of the surface for its
#'   measurement (a Major `MC_HEIGHT_DOMAIN_MISMATCH`) gets the other sign, with
#'   the same magnitude. Written after clean and before `height_answer`, with a
#'   transformation record. Other values are ignored. The submitter app fills it
#'   from the Review tab. `NULL` (default) changes nothing.
#' @param unit_answers Optional named character vector: the UNIT to record for
#'   a group of sensors in METADATA. Names are `"<MEASUREMENT>|<state>"`, with
#'   the measurement's canonical name and the state `"blank"` (no unit given)
#'   or `"contradiction"` (a known unit that cannot measure that quantity).
#'   Values are the unit, for example `c("SOIL_MOISTURE|blank" = "Count")`.
#'   Written after clean, with a transformation record, into the UNIT cells of
#'   the rows still in that state, so the checks and the package see the
#'   confirmed unit. A sheet with no UNIT column gets one. A unit that fits the
#'   measurement settles the Critical `MC_UNIT_MISSING` or
#'   `MC_UNIT_MEASUREMENT_MISMATCH` finding on those rows. An empty value or
#'   `"unknown"` is ignored. The submitter app fills it from the Review tab.
#'   `NULL` (default) changes nothing.
#' @param licence_answers Optional named character vector: the licence to record
#'   for each LICENCE value MDB does not accept. Names are the value as the file
#'   gives it (compared ignoring case and surrounding spaces; `"(empty)"` or `""`
#'   for the rows that give no licence), values are `"CC-BY"`, `"CC0"` or `"C"`.
#'   For example `c("CC-BY-SA" = "CC-BY", "No" = "C")`. Written into METADATA
#'   after clean, with a transformation record, so the check and the package see
#'   the chosen licence. The submitter app fills it from the Review tab; a batch
#'   run can pass it directly. `NULL` (default) changes nothing, and each such
#'   value stays a Critical `LICENCE_NOT_ACCEPTED` finding.
#' @param height_answer Optional single number: the height in centimetres at
#'   which the sensors with no SENSOR_HEIGHT all sit, with the template's sign
#'   convention (negative below the soil surface, 0 at it, positive above it).
#'   It is written after clean, with a transformation record, into every
#'   SENSOR_HEIGHT cell that is empty or is not a single number (such as "from
#'   -10 to -20", which counts as missing), for a sensor whose measurement needs
#'   a height (one of the 11 measurements in .HEIGHT_REQUIRED_MEASUREMENTS), and
#'   only there: a numeric height the file gives is never overwritten, and a
#'   sheet with no SENSOR_HEIGHT column gets one. It is applied only where one
#'   height fits: nothing is written (with a warning) when those sensors include
#'   both a soil type and an air type, or when the height is on the wrong side
#'   of the soil surface for any of them (above 0 for soil moisture, below 0 for
#'   humidity). It is applied after `sensor_height_convert`, so it is never
#'   converted. A sensor given a height above 0 is then checked like any other:
#'   a temperature or humidity sensor above ground with no SENSOR_SHIELDING is a
#'   Critical `SENSOR_SHIELDING_MISSING`. The submitter app fills it from the
#'   Review tab. `NULL` (default) changes nothing, and each such sensor stays a
#'   Critical `MC_HEIGHT_MISSING` finding.
#' @param campaign_split Optional character vector of Raw_data_identifiers the
#'   submitter confirmed as one logger used in several campaigns. Such a logger
#'   has Metadata rows whose periods follow each other, with every measurement
#'   in one of them (see `detect_campaign_split()`). After clean, each campaign
#'   gets its own identifier, `<identifier>_1`, `<identifier>_2`, ... in date
#'   order, on its Metadata row and on the measurements of its dates, with a
#'   transformation record. A letter is added where that name is already taken.
#'   No row is added or removed. An identifier that is not such a case is left
#'   alone. The submitter app fills it from the Review tab. `NULL` (default)
#'   changes nothing, and each repeated identifier stays a Critical
#'   `CROSSREF_DUPLICATE_KEY` finding.
#' @param campaign_shared_day Optional, one for the whole run: where the
#'   measurements go that were taken on a day when one campaign of a confirmed
#'   logger ends and the next starts. This happens when a logger is read out and
#'   set out again that day, and the dates alone cannot place those
#'   measurements. `"earlier"`: with the campaign that ends that day. `"later"`:
#'   with the one that starts it. `"remove"`: they are left out, and the earlier
#'   campaign's end date and the later one's start date move to the day before
#'   and the day after. Each is recorded as a transformation. `NULL` (default):
#'   an identifier in `campaign_split` with such measurements is left alone and
#'   stays a Critical `CROSSREF_DUPLICATE_KEY` finding. The submitter app fills
#'   it from the Review tab.
#' @param dup_series_not_copies Optional character vector: the pairs of sensors
#'   with the same measurements (a Critical `TS_DUPLICATE_SERIES`) that the
#'   submitter confirmed are not copies, the sensors really recorded those values
#'   (two sensors under the same snow cover, for example). Each is
#'   `"<identifier>|<value column>|<identifier>|<value column>"`, as the app
#'   writes it (`"A|clim_ts_values|B|clim_ts_values"`), or `"A|B"` for every pair
#'   of those two identifiers; either one first. Read by validation only: those
#'   pairs are reported in a Major `TS_DUPLICATE_SERIES` instead, and nothing in
#'   the data changes. `NULL` (default): every pair stays Critical. The submitter
#'   app fills it from the Review tab.
#' @param geo_review_as_submitted If `TRUE`, report the coordinates as they were
#'   sent. Clean skips its automatic coordinate repairs (the longitude wrap, the
#'   decimal repair and `geo_apply_decimal_restore`), and a latitude beyond
#'   +/-90 that a swap would fix is reported as a Critical
#'   `GEO_RANGE_VIOLATION` instead of being carried by the swap finding. No
#'   submittable archive is built, even for a dataset that passes; the report
#'   and review workbook are still made. `geo_apply_swap` and
#'   `geo_apply_crs4326` are still applied when set. The submitter app sets it
#'   only on a build of the report and workbook, and not once the submitter has
#'   confirmed a coordinate answer on the Locations tab or applied the restored
#'   coordinates. `FALSE` (default) runs the repairs and builds the archive as
#'   usual.
#' @param review_only If `TRUE`, the run builds the report and review workbook
#'   but no submittable archive: the export writes no encrypted archive for any
#'   dataset, a PASS included, and records each as skipped on purpose. Every
#'   answer is applied as usual and no check result changes. Unlike
#'   `geo_review_as_submitted`, it leaves the coordinate repairs on. It may
#'   differ from the check that [run_build()] resumes from. The submitter app
#'   sets it when the submitter asks for the report and workbook only. Default
#'   `FALSE`: a PASS gets its archive.
#' @param submitter_confirmations Optional list: the app's record of the
#'   questions it asked the submitter and the answers given, as a list of
#'   entries. Each entry is a list of plain values with at least `class`,
#'   `topic`, `subject`, `question`, `answer`, `asked` and `stage`; a `class`
#'   the report has no block for stops the report. Nothing in the data changes.
#'   The report prints the record as "What you confirmed" and marks an entry
#'   that names a `stage` as applied or not, from whether the transformation
#'   record holds a change of that stage. A rejected dataset's report prints
#'   only which copy of a sheet given twice was used and what each uploaded file
#'   is. The record is used only when the run reports one dataset. It may
#'   differ from the check that [run_build()] resumes from. The submitter app
#'   fills it. `NULL` (default): the report says that none were recorded.
#' @param sheet_copies Optional list of choices, one per sheet given twice in a
#'   dataset (in the workbook and as a separate file named for its role, or as
#'   two timeseries sheets that share a Raw_data_identifier). Each choice is
#'   `list(id = <dataset, or NULL for any>, role = <"METADATA", "PEOPLE",
#'   "TIMESERIES", "VEGETATION DATA", "VEGETATION METADATA" or "SPECIES
#'   DETAILS">, keep = list(kind = ...), drop = list(kind = ...))`, where `kind`
#'   is `"sheet"` (a sheet of the dataset's workbook, named by `sheet =`),
#'   `"file"` (the separate file named for the role) or `"unstaged"` (a copy
#'   that was never handed to the run), and `label =` and `rows =` are optional
#'   words for the record. The copy in `drop` is left out when the files are
#'   read, and the run records which copy was used (stage
#'   `"choose_sheet_copy"`). The submitter app fills it from the upload panel.
#'   `NULL` (default): a sheet given twice keeps the copy read first (the
#'   workbook's), and the record says that no choice was made. A timeseries
#'   file that shares no identifier with the dataset's timeseries sheets is not
#'   a copy: it joins the dataset as another timeseries sheet.
#'
#' @return An object of class `mdb_config`.
#' @export
mdb_config <- function(data_dir,
                       output_dir,
                       validate_only = FALSE,
                       file_filter = NULL,
                       reference_year = NULL,
                       columns = NULL,
                       rmd_path = NULL,
                       rejection_rmd_path = NULL,
                       run_tag = NULL,
                       bexis_passphrase = NULL,
                       geo_apply_swap = FALSE,
                       geo_apply_crs4326 = FALSE,
                       geo_apply_decimal_restore = FALSE,
                       sheet_reclassify = NULL,
                       sheet_drop = NULL,
                       sensor_height_convert = NULL,
                       unit_answers = NULL,
                       licence_answers = NULL,
                       height_answer = NULL,
                       campaign_split = NULL,
                       campaign_shared_day = NULL,
                       dup_series_not_copies = NULL,
                       geo_review_as_submitted = FALSE,
                       review_only = FALSE,
                       submitter_confirmations = NULL,
                       sheet_copies = NULL) {
  .chk_path <- function(x, nm) {
    if (missing(x) || is.null(x) || !is.character(x) || length(x) != 1 || !nzchar(x)) {
      stop(sprintf("`%s` must be a single non-empty path.", nm), call. = FALSE)
    }
  }
  .chk_path(data_dir, "data_dir")
  if (!dir.exists(data_dir)) {
    if (file.exists(data_dir)) {
      # data_dir is a single file: only that file is processed, by pointing at
      # its folder and matching its exact name (anchored and regex-escaped, so a
      # name with special characters, or another file whose name contains this
      # one, cannot match by mistake). This lets data_dir be one, possibly
      # large, file as well as a folder. A single file given explicitly takes
      # precedence over any file_filter.
      if (!is.null(file_filter)) {
        message("data_dir is a single file; ignoring file_filter and processing ",
                basename(data_dir), " only.")
      }
      file_filter <- paste0("^", .escape_regex(basename(data_dir)), "$")
      data_dir    <- dirname(data_dir)
    } else {
      stop("`data_dir` does not exist (expected a folder, or a single file):\n  ",
           data_dir, call. = FALSE)
    }
  }
  .chk_path(output_dir, "output_dir")

  if (is.null(columns))            columns            <- .mebr_asset("extdata/columns_v3.xlsx")
  if (is.null(rmd_path))           rmd_path           <- .mebr_asset("report/pipeline_report.Rmd")
  if (is.null(rejection_rmd_path)) rejection_rmd_path <- .mebr_asset("report/rejection_report.Rmd")
  for (p in list(columns, rmd_path, rejection_rmd_path)) {
    if (!file.exists(p)) stop("Configured file does not exist:\n  ", p, call. = FALSE)
  }

  if (is.null(reference_year)) {
    reference_year <- as.integer(format(Sys.Date(), "%Y"))
  }
  reference_year <- suppressWarnings(as.integer(reference_year))
  if (length(reference_year) != 1 || is.na(reference_year)) {
    stop("`reference_year` must be a single integer (or NULL).", call. = FALSE)
  }

  if (!is.null(file_filter)) {
    file_filter <- as.character(file_filter)
    file_filter <- file_filter[nzchar(trimws(file_filter))]
    if (!length(file_filter)) file_filter <- NULL
  }

  if (!is.null(run_tag) &&
      (!is.character(run_tag) || length(run_tag) != 1 || !nzchar(run_tag))) {
    stop("`run_tag` must be NULL or a single non-empty string.", call. = FALSE)
  }

  if (!is.null(bexis_passphrase) &&
      (!is.character(bexis_passphrase) || length(bexis_passphrase) != 1 ||
       !nzchar(bexis_passphrase))) {
    stop("`bexis_passphrase` must be NULL or a single non-empty string.",
         call. = FALSE)
  }

  if (!is.null(submitter_confirmations) && !is.list(submitter_confirmations)) {
    stop("`submitter_confirmations` must be NULL or a list.", call. = FALSE)
  }

  # Checked here rather than left to fail silently at apply time: a licence
  # outside the three would be written into the data and then reported as not
  # accepted on the very rows the caller meant to fix.
  if (length(licence_answers)) {
    la <- as.character(licence_answers)
    if (is.null(names(licence_answers)) ||
        any(is.na(la)) || !all(.licence_canonical(la) %in% .LICENCE_ACCEPTED))
      stop(paste("`licence_answers` must be a named character vector whose values",
                 "are CC-BY, CC0 or C, named by the licence the file gives",
                 "(\"(empty)\" for the rows that give none)."), call. = FALSE)
  }

  # The answer must be one number, in centimetres. A bad value is refused here
  # rather than skipped when the answer is applied, where it would leave every
  # height missing without saying why.
  if (length(height_answer)) {
    ha <- if (is.numeric(height_answer)) height_answer
          else suppressWarnings(as.numeric(as.character(height_answer)))
    if (length(ha) != 1L || is.na(ha) || !is.finite(ha))
      stop(paste("`height_answer` must be a single number: the height in",
                 "centimetres of the sensors that have none (negative below the",
                 "soil surface)."), call. = FALSE)
    height_answer <- as.numeric(ha)
  } else {
    height_answer <- NULL
  }

  # The answer must be one of three words, and anything else is refused here. A
  # misspelt answer would otherwise leave every logger with a shared day
  # unsplit, without saying why.
  if (length(campaign_shared_day)) {
    csd <- as.character(campaign_shared_day)
    if (length(csd) != 1L || is.na(csd) || !csd %in% .CAMPAIGN_SHARED_DAY)
      stop(paste("`campaign_shared_day` must be \"earlier\", \"later\" or \"remove\": where the",
                 "readings go of a day on which one campaign ends and the next starts."),
           call. = FALSE)
    campaign_shared_day <- csd
  } else {
    campaign_shared_day <- NULL
  }

  # A malformed choice is caught here and stops the run before anything is read.
  # Otherwise the wrong copy would stay in the data without any message.
  sheet_copies <- .mdb_check_sheet_copies(sheet_copies)

  structure(
    list(
      data_dir           = data_dir,
      output_dir         = output_dir,
      validate_only      = isTRUE(validate_only),
      file_filter        = file_filter,
      reference_year     = reference_year,
      columns            = columns,
      rmd_path           = rmd_path,
      rejection_rmd_path = rejection_rmd_path,
      run_tag            = run_tag,
      bexis_passphrase   = bexis_passphrase,
      geo_apply_swap     = isTRUE(geo_apply_swap),
      geo_apply_crs4326  = isTRUE(geo_apply_crs4326),
      geo_apply_decimal_restore = isTRUE(geo_apply_decimal_restore),
      sheet_reclassify   = if (is.null(sheet_reclassify)) NULL else sheet_reclassify,
      sheet_drop         = if (is.null(sheet_drop)) NULL else as.character(sheet_drop),
      sensor_height_convert = if (is.null(sensor_height_convert)) NULL
                              else as.character(sensor_height_convert),
      # The units the submitter confirmed in the app, as a named character
      # vector whose names are "<MEASUREMENT>|<state>", where state is "blank"
      # (the file gave no unit) or "contradiction" (the unit given cannot
      # measure that quantity). They are applied after the clean step, so
      # validation and the submission package use the confirmed unit instead of
      # the one that was sent.
      unit_answers       = if (is.null(unit_answers)) NULL
                           else stats::setNames(as.character(unit_answers),
                                                names(unit_answers)),
      # The licence the submitter chose for each LICENCE value MDB does not
      # accept, keyed by that value ("(empty)" for no licence). Applied after
      # clean, like the units, and stored canonical ("cc-by 4.0" -> "CC-BY").
      licence_answers    = if (!length(licence_answers)) NULL
                           else stats::setNames(
                             .licence_canonical(as.character(licence_answers)),
                             names(licence_answers)),
      # The one height the submitter entered for the sensors with none, in cm.
      # Applied after clean and after the height conversions, so it is written
      # as given and never converted.
      height_answer      = height_answer,
      # The identifiers the submitter confirmed as one logger used in several
      # campaigns. Applied after clean, like the answers above: each campaign
      # gets its own identifier.
      campaign_split     = if (!length(campaign_split)) NULL
                           else unique(trimws(as.character(campaign_split))),
      # Where the measurements of a day shared by two campaigns go: one answer
      # for the whole run (.CAMPAIGN_SHARED_DAY), used together with
      # campaign_split.
      campaign_shared_day = campaign_shared_day,
      # The pairs of sensors with the same measurements the submitter confirmed
      # are not copies. Read by validation, which reports them as Major; the
      # data is not touched.
      dup_series_not_copies = { dn <- as.character(dup_series_not_copies %||% character(0))
                                dn <- unique(dn[!is.na(dn) & nzchar(dn)])
                                if (length(dn)) dn else NULL },
      geo_review_as_submitted = isTRUE(geo_review_as_submitted),
      # Build the report and review workbook but no submittable archive, on the
      # data as the run cleans it and with every answer above applied. The app
      # uses this for the report builds that follow an applied answer.
      # geo_review_as_submitted implies this option, but it also leaves the
      # coordinates as sent, which would undo a confirmed coordinate fix and the
      # routine coordinate repairs.
      review_only        = isTRUE(review_only),
      # What the submitter confirmed in the app, for the report's provenance
      # section ("What you confirmed"). It is supplied by the app and never
      # inferred here: it records what the submitter was asked, while the report
      # checks against the transformations log whether each answer was applied.
      # NULL for a command-line or batch run, which has no submitter.
      submitter_confirmations = submitter_confirmations,
      # Which copy to use of a sheet given twice (sheet_copies.R). The loader
      # reads it, so a re-check cannot resume from an earlier run once this
      # choice has changed (see .MDB_CLEAN_KEYS in run_pipeline.R).
      sheet_copies       = sheet_copies
    ),
    class = "mdb_config"
  )
}

#' @export
print.mdb_config <- function(x, ...) {
  cat("<mdb_config>\n")
  cat("  data_dir      :", x$data_dir, "\n")
  cat("  output_dir    :", x$output_dir, "\n")
  cat("  validate_only :", x$validate_only, "\n")
  cat("  file_filter   :", if (is.null(x$file_filter)) "(all files)"
                           else paste(x$file_filter, collapse = ", "), "\n")
  cat("  reference_year:", x$reference_year, "\n")
  cat("  columns       :", x$columns, "\n")
  invisible(x)
}
