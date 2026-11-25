# =============================================================================
# phases.R
#
# Pipeline phase functions. Each phase takes a running `state` list and returns
# an extended `state` with the phase's outputs added. The pipeline core
# run_pipeline() (`run_pipeline.R`) composes the six phases in sequence. A Shiny
# server or a package wrapper can call them individually, storing `state`
# between calls (for example in a `reactiveVal`).
#
# Six phases:
#
#   phase_load     - read files, normalise structure, strip instructions,
#                    snapshot norm_orig.
#   phase_clean    - upstream rewrites: NA sentinels, mojibake, levels,
#                    logger type, YMD recovery, date derivation, META_ID,
#                    plus the data-quality diagnostic pass.
#   phase_validate - every validator + translate_errors + verdict.
#   phase_assemble - classify + pivot + pad into the BEXIS DATA list.
#   phase_export   - encrypted BEXIS zip + canonical CSVs.
#   phase_report   - plots, PDFs, for-review workbook.
#
# Contract: the top of each phase's block lists the main state fields the phase
# reads and adds, not every one. Phases are side-effect-aware (they write to
# disk in phase_validate, which writes _TS_VALIDATION.csv, and in phase_export /
# phase_report). Callers pass config values as explicit arguments, except for
# the mebr.* options that phase_clean, phase_validate and phase_report read with
# getOption().
# =============================================================================


# Replaces the given top-level keys of `state` as whole objects: each phase
# returns `state` with a few keys added or replaced. modifyList() is
# deliberately not used for this. It goes into nested lists, and because data
# frames are lists too, it would go past `state$norm$data$<id>` into the
# individual sheets and merge them column by column with the copy already in
# `state`. As soon as a clean step changes the row count of a sheet (the NA_*
# ghost-row drop is the first to do so), that merge would fail with a recycle
# error ("Can't recycle input of size <new> to size <old>"). Every new value is
# a complete object, so replacing the key as a whole is correct and much cheaper
# than rebuilding multi-million-row timeseries tibbles column by column.
.update_state <- function(state, updates) {
  state[names(updates)] <- updates
  state
}


# =============================================================================
# phase_load
# =============================================================================
# Reads:  (no upstream state)
# Adds:   paths, norm, norm_orig, sheet_copies_used, unused_paths,
#         template_rows_dropped, empty_sheets_dropped
#
# `norm_orig` is a deep copy of `norm$data` taken after strip_instruction_rows
# but before any canonicalisation. The review workbook writes from it so the
# curator sees the submitter's original column names and values, not the
# pipeline's canonical rewrites.
# =============================================================================
# Lists the input files a run reads: every file in data_dir, or only those whose
# name matches file_filter (ignoring capitals). It is a function of its own so
# that a resume (.mdb_resume_inputs in run_pipeline.R) gets the same list from
# the same filter rule. It prints nothing because phase_load does the reporting.
#' @noRd
.mdb_input_paths <- function(data_dir, file_filter = NULL) {
  paths <- list.files(data_dir, full.names = TRUE)
  if (is.null(file_filter)) return(paths)
  pattern <- paste(file_filter, collapse = "|")
  paths[grepl(pattern, basename(paths), ignore.case = TRUE)]
}

phase_load <- function(data_dir, file_filter = NULL, sheet_copies = NULL) {
  message("\n", strrep("=", 60))
  message("PHASE: LOAD")
  message(strrep("=", 60))
  .check_errors_reset()   # check_errors.R: the errors this phase records

  paths <- .mdb_input_paths(data_dir, file_filter)
  if (!is.null(file_filter)) {
    message(sprintf("FILE_FILTER active: %d files matched from %s",
                    length(paths), paste(file_filter, collapse = ", ")))
  }

  # Fail loudly rather than silently producing an empty, verdict-less run.
  if (!length(paths)) {
    stop(if (!is.null(file_filter))
           sprintf("No files in '%s' matched file_filter (%s).",
                   data_dir, paste(file_filter, collapse = ", "))
         else sprintf("No files found in data_dir: %s", data_dir),
         call. = FALSE)
  }

  t0  <- Sys.time()
  raw <- load_files(paths)
  message(sprintf("Loaded %d entries in %.0f seconds.",
                  length(raw),
                  as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  # The sheets each file had that the loader dropped as empty (read_all_sheets).
  empty_sheets <- Filter(length, lapply(raw, attr, "empty_sheets"))

  # The template's own content is removed first: its instruction row, its
  # example rows (only exact matches, see template_rows.R) and free-text note
  # rows. A sheet that holds nothing else after that counts as absent in the
  # next step, so a separate file can fill it without asking the submitter which
  # copy to use. Since v0.9.97 this runs before normalise_structure.
  raw <- strip_instruction_rows(raw)
  stripped_summary <- attr(raw, "stripped")
  message(sprintf("Sheets stripped: %d", nrow(stripped_summary)))

  # A sheet given twice uses the copy chosen for it (sheet_copies.R): the
  # submitter's, from the app, or the first copy read when a batch run made no
  # choice. Either way it is recorded, by phase_clean.
  norm <- normalise_structure(raw, paths = paths, copies = sheet_copies)
  message(sprintf("Datasets: %d  |  Collisions: %d",
                  length(norm$data), length(norm$collisions)))
  if (length(norm$collisions) > 0) {
    message("  ** COLLISIONS NEED REVIEW: ",
            paste(names(norm$collisions), collapse = ", "))
    message("  ** Use inspect_collision(norm, 'name') to examine.")
    message("  ** Proceeding with first file's data for colliding identifiers.")
  }

  # Deep copy so subsequent canonicalisation steps cannot mutate this
  # snapshot in place.
  norm_orig <- lapply(norm$data, function(s) lapply(s, function(df) df))

  list(
    paths            = paths,
    norm             = norm,
    norm_orig        = norm_orig,
    # Each sheet given twice, and the input files whose copy was not used. Those
    # files are never copied into the submission package, nor named in the
    # report as raw data.
    sheet_copies_used = norm$copies %||% list(),
    unused_paths     = paths[basename(paths) %in% (norm$unused_files %||% character(0))],
    # The template's example rows left out, per dataset and sheet; phase_clean
    # records them and turns them into the Adjusted finding.
    template_rows_dropped = .template_rows_dropped(stripped_summary, raw, names(norm$data)),
    # The empty optional sheets left out, per dataset; phase_clean records them.
    empty_sheets_dropped = .empty_sheets_dropped(empty_sheets, raw, norm$data),
    # The steps that stopped with an error and were skipped (check_errors.R).
    # Last, so it holds everything this phase recorded.
    check_errors     = .check_errors_take()
  )
}


# =============================================================================
# phase_clean
# =============================================================================
# Reads:  state$norm, state$norm_orig, state$sheet_copies_used,
# state$template_rows_dropped, state$empty_sheets_dropped
# Adds:   norm (mutated), schema, ymd_recovery_diagnostics,
# canonicalise_special_flags, lt_results, cadence_results, time_readability,
# ts_conflict_results and the *_results of its other steps
#
# All upstream rewrites land here, in the order mandated by the downstream
# validators:
#   1. NA sentinel coercion          (before quality + validators)
#   1b/1c. NA_* ghost rows; then timeseries rows holding only a sensor name
#      (Raw_data_identifier filled down past the data), left out with an
#      ADJUSTED note: no later step needs to carry millions of empty rows.
#   2. Data-quality diagnostic      (before downstream rewrites see holes)
#   3. Mojibake repair               (before text-consuming canonicalisers)
#   4. LEVELS / BINOMIAL / HABITAT   (before validate_schema sees values)
#   5. LOGGER_TYPE pattern rewrite   (before validate_sensor_length looks up)
#   6. Recover Y/M/D from Excel dates (before derive_date_components)
#   7. Derive Y/M/D from a Date col  (before validate_schema / timeseries)
#   7b. Recover METADATA START/END date components
#   7b2. Canonicalise TIMESERIES TIME to "HH:MM:SS" (before the plots, the
#      validators and pivot_timeseries). readxl returns time-only Excel cells as
#      POSIXct dates on 1899-12-31, so a later step that pastes "<date> <time>"
#      together gets unparseable strings and silently falls back to midnight.
#      It runs before the duplicate-row collapse (7d), so the collapse guard and
#      the TS_VALUE_CONFLICT validator compare the same canonical TIME.
#   7c. Repeated METADATA rows are no longer collapsed (see step 7c below).
#   8. Auto-renumber duplicate META_IDs (before validate_crossref)
#
# The schema is parsed once at step 4 and flows forward; validate_schema
# later reuses the same object.
# =============================================================================
phase_clean <- function(state, columns_path) {
  message("\n", strrep("=", 60))
  message("PHASE: CLEAN")
  message(strrep("=", 60))
  .check_errors_reset()   # check_errors.R: the errors this phase records

  norm <- state$norm

  # 0. Reset the transformations log, .transform_env in transformation_log.R.
  #   This environment lasts for the whole R session, also when the package
  #   files are sourced again. render_report_batch() flushes it for each dataset
  #   at the end of a batch. If an earlier run stopped with an error after the
  #   per-dataset records were written but before that flush, those records leak
  #   into this run. The same happens if the pipeline is run again without
  #   restarting R. Section 5 of the report (Transformations) then lists them
  #   twice. Resetting it here gives every pipeline run a clean start.
  if (is.environment(.transform_env)) {
    .transform_env$records <- list()
    .transform_env$active_id <- NULL
  }

  # 0b. Reset the per-row special flags that the clean steps collect for each
  # identifier (.canonicalise_special_env$flags in clean_values.R): the TIMEZONE
  # cross-reference flags (TIMEZONE_CROSS_REFERENCE_*). Like .transform_env,
  # this environment lasts for the whole R session and is only emptied by
  # sourcing clean_values.R again. Without a reset here, calling phase_clean
  # twice in one session (as the Shiny app does, or anyone who calls the phases
  # one by one) would list these for-review rows twice. The reset here means a
  # clean run never depends on clean_values.R being sourced again.
  if (is.environment(.canonicalise_special_env)) {
    .canonicalise_special_env$flags <- list()
  }

  # 0c. A sheet given twice: which copy the loader used (sheet_copies.R). The
  # loader runs before the reset above, so its records are written here.
  .record_sheet_copies(state$sheet_copies_used)

  # 0d. The template's own example rows the loader left out (template_rows.R):
  # one record per sheet, and the Adjusted TEMPLATE_EXAMPLE_ROWS_REMOVED that
  # tells the submitter, merged into the findings by phase_validate.
  .record_template_rows(state$template_rows_dropped)
  template_row_results <- .template_rows_results(state$template_rows_dropped)

  # 0e. The empty optional sheets the loader left out (ingest.R), so the
  # report and the review workbook say where they went.
  .record_empty_sheets(state$empty_sheets_dropped)

  # 1. NA sentinels: normalise_na_sentinels_batch() in clean_text.R
  message("  [clean] NA sentinels")
  norm <- normalise_na_sentinels_batch(norm)

  # 1b. Drop the NA_* ghost timeseries rows: drop_na_ghost_rows_batch() in
  # clean_values.R. A ghost row has a Raw_data_identifier that starts with NA_
  # and is not in the Metadata sheet, and no date (YEAR, MONTH and DAY are all
  # NA). Such rows come from an earlier conversion of the data from wide to long
  # format, which wrote a missing identifier as NA. They are dropped early so
  # that they do not reach the quality diagnostics or the cross-reference check.
  message("  [clean] drop NA_* ghost rows")
  norm$data <- drop_na_ghost_rows_batch(norm$data)

  # 1c. Leave out the timeseries rows that hold a sensor name and nothing else:
  # no Year, Month, Day or value (the time column does not count). They appear
  # when Raw_data_identifier is filled down past the last measurement and are
  # removed by drop_empty_timeseries_rows_batch() in clean_values.R.
  #
  # This runs right after the load so these rows never reach the later steps,
  # which matters because they can be most of a file (e.g., 79.2M of 83.9M rows
  # in one large file). It runs after 1b, so the NA_* ghost rows are still
  # removed by 1b's own rule. The ADJUSTED finding for the submitter is merged
  # into sl_results (the findings for the report) in phase_validate.
  message("  [clean] leave out timeseries rows with only a sensor name")
  ts_empty_out     <- drop_empty_timeseries_rows_batch(norm$data)
  norm$data        <- ts_empty_out$norm_data
  ts_empty_results <- ts_empty_out$results
  rm(ts_empty_out)

  # 1d. Leave out the columns without a header that hold only text on a time
  # series sheet (notes) <-- headerless_text_columns.R These columns are notes,
  # not sensors (e.g., a column that readxl named ...7 because its header was
  # blank, holding only "sensor moved" and "battery changed"). Without this step
  # they would be read as sensor columns that no Metadata row describes, and the
  # file would fail on the Critical CROSSREF_RDI_MULTISENSOR_UNRESOLVED. This
  # runs early, so the cross-reference check, the wide-to-long reshape of the
  # time series (pivot_timeseries), the check for copied series and the value
  # checks never see them. The Adjusted finding that tells the submitter
  # (TS_HEADERLESS_TEXT_COLUMNS_REMOVED, one per sheet) is merged into
  # sl_results in phase_validate.
  message("  [clean] leave out columns without a header that hold only text")
  hl_out             <- drop_headerless_text_columns_batch(norm$data)
  norm$data          <- hl_out$norm_data
  headerless_results <- hl_out$results
  rm(hl_out)

  # 2. Quality diagnostic: validate_quality_batch() in validate_quality.R. It is
  #   advisory: its result is only logged.
  message("  [clean] quality diagnostics")
  quality_results <- validate_quality_batch(norm)
  # Its result is only logged, so it is removed here and gc() is called to free
  # its memory. R frees memory only when its own memory threshold is reached,
  # and it knows nothing of the container's memory limit. Without these gc()
  # calls, on a very large file the garbage of this step and of the two later
  # steps that leave the most garbage (the cadence probe and the duplicate-row
  # collapse) would stay in memory for the rest of the run (e.g., R held 25 GB
  # for 5 GB of data in a file of 83.9M rows). Memory is therefore also freed
  # after those two steps and after the value-conflict step.
  rm(quality_results); invisible(gc())

  # 3. Mojibake repair: normalise_mojibake_batch() in clean_text.R
  message("  [clean] mojibake repair")
  norm$data <- normalise_mojibake_batch(norm$data)

  # 4. Canonicalise LEVELS, BINOMIAL, HABITAT and SPECIAL values, in
  #   clean_values.R, using the schema from parse_schema() in validate_schema.R.
  #   The schema is kept in state$schema, so phase_validate reuses it. The
  #   code-side rule overrides (.SCHEMA_RULE_OVERRIDES) are applied here, once,
  #   so every later check, a resumed one included, sees the same rules.
  message("  [clean] canonicalise values")
  schema <- .apply_schema_overrides(parse_schema(columns_path))
  cl_out <- canonicalise_levels_batch(norm, schema)
  norm   <- cl_out$norm

  # 5. Canonicalise LOGGER_TYPE: canonicalise_logger_type_batch() in
  #   clean_values.R
  message("  [clean] canonicalise LOGGER_TYPE")
  lt_out     <- canonicalise_logger_type_batch(norm$data)
  norm$data  <- lt_out$norm_data
  lt_results <- lt_out$results

  # 6. Recover Y/M/D from Excel-date cells: recover_ymd_from_excel_date_batch()
  #   in clean_dates.R (section 1). The diagnostic cache is cleared first so
  #   that nothing leaks from an earlier run in the same R session.
  message("  [clean] recover Y/M/D from Excel dates")
  clear_ymd_recovery_diagnostics()
  recov_out       <- recover_ymd_from_excel_date_batch(norm$data)
  norm$data       <- recov_out$norm_data
  ymd_recovery_diagnostics <- recov_out$ymd_recovery_diagnostics

  # 7. Derive Y/M/D from a single Date column: derive_date_components_batch() in
  #   clean_dates.R (section 2)
  message("  [clean] derive Y/M/D components")
  norm$data <- derive_date_components_batch(norm$data)

  # 7b. Recover the METADATA START/END date components:
  # recover_metadata_date_components_batch() in clean_dates.R (section 1b). Full
  # dates in the wrong place are reshaped into integer components, and empty
  # dates are filled in from the span of the timeseries with the same
  # Raw_data_identifier. It runs before phase_validate so that the schema range
  # check sees valid components. The Adjusted advisories it returns are merged
  # into sl_results in phase_validate, so they reach the report, the _FLAGS.csv
  # file and the summary.
  message("  [clean] recover METADATA START/END dates")
  recov_md_out          <- recover_metadata_date_components_batch(norm$data)
  norm$data             <- recov_md_out$norm_data
  metadata_date_results <- recov_md_out$results

  # 7b2. Canonicalise TIMESERIES TIME to "HH:MM:SS": canonicalise_time_batch()
  # in clean_dates.R (section 3), which calls canonicalise_time() from
  # canonicalise_time.R on each cell. It must run before the duplicate-row
  # collapse (7d) and before the TS_VALUE_CONFLICT check in phase_validate, so
  # that both compare the same canonical TIME. Otherwise two spellings of one
  # instant ("08:00" and "08:00:00") would look like different timestamps to the
  # collapse and like the same timestamp to the validator.
  message("  [clean] canonicalise TIMESERIES TIME")
  .time_read_reset()
  norm$data <- canonicalise_time_batch(norm$data)
  # The TIME step notes how many TIME cells it could read and how many it could
  # not, as submitted, and which rows it emptied. Without this note,
  # TS_TIME_UNPARSEABLE (validate_timeseries) would never see an unreadable
  # time, because the step empties it. The counts go on the state as
  # time_readability for that flag. The emptied rows go to the cadence probe,
  # which then does not count them as "time of day missing" (see .time_read_env
  # in clean_dates.R).
  time_read <- .time_read_take()

  # 7b2b. Recover European decimal-comma TIMESERIES values:
  # recover_decimal_comma_values_batch() in clean_values.R. Some submitters
  # write measurements with a decimal comma (e.g., "22,6486"), which
  # as.numeric() turns into NA. Without this step, the checks for temperature
  # range, spikes and flatlines, and the TS_VALUE_CONFLICT check, would not see
  # those measurements. A dataset could then pass with no flags.
  # pivot_timeseries() also fixes the comma, but only in the assemble phase,
  # after phase_validate, so the fix is needed here too. It runs before the
  # duplicate-row collapse (7d) and the TS_VALUE_CONFLICT check, so that "22,6"
  # and "22.6" compare equal. Only a value column that is clearly decimal-comma
  # numeric is rewritten, so date, Raw_data_identifier, TIME and text columns
  # are never touched.
  message("  [clean] recover decimal-comma TIMESERIES values")
  norm$data <- recover_decimal_comma_values_batch(norm$data)

  # 7b2c. Recover corrupted TIMESERIES YEAR/MONTH/DAY, in clean_dates.R. It
  # repairs date corruptions that steps 6 and 7 leave, e.g., a day/month/year
  # column swap that puts the year in the Day column. It runs after 7b (the
  # recovery of the Metadata dates, so the measurement window is clean) and
  # before the cadence probe (7b3) and phase_validate, so both get the recovered
  # dates. Each rewrite is checked against the START to END window in the
  # dataset's Metadata, or against the dataset's own range of valid dates, and
  # is declined if it falls outside, so a bad guess is not applied. Rewrites are
  # made per row and are non-destructive.
  message("  [clean] recover TIMESERIES date components")
  norm$data <- recover_ts_date_components_batch(norm$data)

  # 7b3. Cadence probe, in cadence_probe.R. It only reads the data. It runs on
  # the raw data, for each RAW_DATA_IDENTIFIER and day, before the duplicate-row
  # collapse (7d) could hide repeated identical measurements at a broken time.
  # It produces TS_TIME_NOT_DISTINCT, TS_INTERVAL_TOO_LONG and
  # TS_SERIES_TOO_SHORT and, for each RAW_DATA_IDENTIFIER, a classification of
  # time artifacts that the conflict step (step 11) uses to set aside fake
  # conflicts. The result is kept on the state, and the flags are emitted in
  # phase_validate. Its time_kinds, which list for each sensor the kinds of rows
  # that cannot be put in time order, with counts and dates, also feed the app's
  # list under TS_TIME_NOT_DISTINCT (.flag_context_for).
  message("  [clean] cadence probe")
  cadence_results <- cadence_probe_batch(norm, verbose = FALSE,
                                         unreadable = time_read$unreadable)
  invisible(gc())   # the probe's working table is the biggest garbage of the run

  # 7c. Repeated METADATA rows are no longer collapsed, not even rows identical
  # in every column: a copy may stand for a sensor whose readings did not make
  # it into the file, so only the submitter can say which row goes. The rows
  # reach CROSSREF_DUPLICATE_KEY. The step number is kept so the steps below
  # keep theirs.
  dup_collapse_results <- NULL

  # 7d. Collapse byte-identical duplicate TIMESERIES rows, in clean_values.R. A
  # row that is identical in every column, including the canonical date and
  # TIME, is the same measurement recorded more than once, so one copy is kept
  # and nothing is lost. Rows that repeat a value at different times
  # (flatlining) are left alone, and so is any timestamp with two different
  # values, which is left for the TS_VALUE_CONFLICT check. The collapse runs on
  # the canonical TIME of step 7b2, so "08:00" and "08:00:00" match. It adds an
  # Adjusted advisory, which phase_validate merges into sl_results.
  message("  [clean] collapse duplicate TIMESERIES rows")
  ts_dup_collapse_out     <- collapse_duplicate_timeseries_rows_batch(norm$data)
  norm$data               <- ts_dup_collapse_out$norm_data
  ts_dup_collapse_results <- ts_dup_collapse_out$results
  rm(ts_dup_collapse_out); invisible(gc())   # the rows it removed are garbage now

  # 8. Renumber duplicate META_IDs automatically: canonicalise_meta_id_batch()
  #   in clean_values.R. Only the cases where renumbering is safe are handled;
  #   the comments in that function say which.
  message("  [clean] canonicalise META_ID")
  norm$data <- canonicalise_meta_id_batch(norm$data)

  # 8b. Owner-linkage auto-fill: owner_linkage_autofill_batch() in
  # clean_values.R. The owner linkage is the META_ID and SURVEY_ID columns of
  # the People sheet: META_ID says which Metadata rows a person owns, SURVEY_ID
  # which vegetation surveys. A column that is completely empty is filled with
  # "1-" followed by the highest id of that kind (all data linked to all
  # authors), with an Adjusted advisory; SURVEY_ID only when there is vegetation
  # metadata. A partly filled column is left alone and keeps its Critical
  # finding.
  message("  [clean] owner linkage auto-fill")
  ol_af_out <- owner_linkage_autofill_batch(norm$data)
  norm$data <- ol_af_out$norm_data

  # 8b-bis. Owner-linkage recovery: owner_linkage_recover_batch() in
  # clean_values.R, for a People META_ID that is not empty. Three cases are
  # rewritten to numeric META_IDs, each with an Adjusted advisory: ranges that
  # Excel has mangled; references by logger or Raw_data_identifier instead of
  # META_ID; and coverage gaps where filling them is safe. A coverage gap means
  # that the listed META_IDs cover only some of the Metadata rows.
  message("  [clean] owner linkage recover")
  ol_rec_out <- owner_linkage_recover_batch(norm$data)
  norm$data  <- ol_rec_out$norm_data
  # Both owner-linkage advisories are returned as validator results (merged into
  # sl_results in phase_validate), so they reach the report, _FLAGS and
  # BATCH_SUMMARY. They must not also go through the channel for review-only
  # flags, because the per-row table collects both channels and would count them
  # twice.
  people_linkage_results <- merge_sh_into_sl(ol_af_out$results, ol_rec_out$results)
  canonicalise_special_flags <- as.list(.canonicalise_special_env$flags)

  # 8c. Default empty vegetation and trait Yes/No availability columns to "NO":
  # default_veg_trait_no_batch() in clean_values.R
  message("  [clean] default veg/trait Yes/No -> NO")
  norm$data <- default_veg_trait_no_batch(norm$data)

  # 8d. Default an empty SENSOR_SHIELDING to "NO" where a shield does not apply:
  # default_sensor_shielding_batch() in validate_sensor_shielding.R.
  # Above-ground temperature and humidity sensors are left empty, so that
  # validate_sensor_shielding can flag them as Critical. The column is added if
  # it is missing entirely. The schema is passed so that an answer copied from
  # the measurement column is recognised as saying nothing about shielding. A
  # temperature or humidity sensor with no height is also left for
  # phase_validate (step 0b), because its height can still come from the app's
  # height question. That question is applied after clean, and the shielding
  # rule must then see that height like any other. The same goes for a sensor
  # whose height is on the wrong side of the surface (e.g., a humidity sensor at
  # -15 cm), because the app's sign fix, also applied after clean, can move it
  # above ground.
  message("  [clean] default sensor shielding -> NO")
  norm$data <- default_sensor_shielding_batch(norm$data, schema,
                                              defer_open_height = TRUE)

  # 9b. Write a three-letter Country_code as its two-letter code:
  # normalise_country_code_batch() in canonicalise_geo.R. The template uses
  # two-letter codes. The location checks already converted a three-letter code
  # on a working copy; this step also puts the two-letter code in the submission
  # package and records it in the transformations log (stage validate_geo_cc).
  # It is not a coordinate answer, so it runs whatever the submitter answered to
  # the coordinate questions, a build with the coordinates as submitted
  # included. The review workbook's data sheets are written from norm_orig, so
  # they keep the code as sent. The step runs before the coordinate steps below,
  # which read the country, so they see the two-letter code as they always did.
  message("  [clean] country codes (three-letter -> two-letter)")
  norm$data <- normalise_country_code_batch(norm$data)

  # 9c. Write an ORCID given with spaces, dots or missing hyphens as
  # XXXX-XXXX-XXXX-XXXX: normalise_orcid_batch() in orcid_adjusted.R. This is
  # only done when the check character is correct; any other value that is not
  # in that form keeps SCHEMA_ORCID_INVALID. The step runs before the schema
  # check, which reads the written form. The review workbook's data sheets are
  # written from norm_orig, so they keep the value as sent. The Adjusted finding
  # reaches the report from the transformations log (.route_orcid_adjustments).
  message("  [clean] orcids (spaces, dots, hyphens -> XXXX-XXXX-XXXX-XXXX)")
  norm$data <- normalise_orcid_batch(norm$data, schema)

  # 10. Normalise a wrapped longitude (e.g., -212.7 to 147.3), in
  #   canonicalise_geo.R. The wrapped and the normalised longitude are the same
  #   point, so the change is applied automatically before validate_geo, but
  #   only when the new point falls inside the declared country, and not when
  #   the coordinates are kept as submitted (mebr.geo_review_as_submitted). It
  #   runs before the decimal repair (10a), because the wrap is an exact
  #   identity with one candidate, while the decimal repair is a guess. In the
  #   other order, a longitude that is one full turn off (e.g., -355.58 for
  #   4.42, in Belgium) would be "repaired" to 3.5558, which is also in Belgium
  #   and so would be accepted, 60 km from the site.
  message("  [clean] normalise wrapped longitudes")
  norm$data <- normalise_longitude_batch(norm$data)

  # 10a. Repair out-of-range coordinates that lost their decimal separator, in
  # canonicalise_geo.R. A repair is made only when the declared country confirms
  # it; ambiguous cases are left for validate_geo to flag. This step sees only
  # the coordinates that the wrap (10) could not place inside the declared
  # country.
  message("  [clean] repair geo coordinates")
  norm$data <- repair_coordinate_decimals_batch(norm$data)

  # 10b. Apply a latitude/longitude swap that the submitter has confirmed (app
  # only), in canonicalise_geo.R. It is off by default. The app sets
  # mebr.geo_apply_swap when the submitter confirms the swap, so that a
  # confirmed swap flows into the validation, the archive and the
  # transformations log. Batch (command-line) runs never set it, so there the
  # swap stays a flag.
  if (isTRUE(getOption("mebr.geo_apply_swap", FALSE))) {
    message("  [clean] apply confirmed latitude/longitude swap")
    norm$data <- apply_geo_swap_batch(norm$data)
  }

  # 10c. Apply a CRS fix that the submitter has confirmed, "already WGS84" (app
  # only): apply_crs_wgs84_batch() in canonicalise_geo.R. It is off by default.
  # The app sets mebr.geo_apply_crs4326 when the submitter confirms the case
  # where a projected EPSG is declared but the coordinates are degrees. The EPSG
  # is set to 4326 and the coordinates are not changed. Batch (command-line)
  # runs leave it off, so there the mismatch stays a flag.
  if (isTRUE(getOption("mebr.geo_apply_crs4326", FALSE))) {
    message("  [clean] apply confirmed WGS84 CRS (EPSG -> 4326)")
    norm$data <- apply_crs_wgs84_batch(norm$data)
  }

  # 10d. Restore dropped decimals in projected coordinates (app flow only)
  # This step is off by default: the app sets mebr.geo_apply_decimal_restore
  # only when the submitter confirms the "projected coordinates too large to
  # reproject" case, where a decimal separator was dropped on some rows (e.g.,
  # 5282521,49 read as 528252149), so no one divisor fixes the column.
  #
  # repair_projected_coordinate_decimals_batch() in canonicalise_geo.R divides
  # each easting and northing by the one power of ten that brings it inside the
  # declared country. The country area is the bounding box of its outline
  # (widened by 5 km), reprojected to the declared EPSG, plus a margin of 20% of
  # the box's width and height. A row is restored only when both find exactly
  # one power. The country is the first two-letter Country_code; with no
  # outline, nothing changes.
  #
  # Batch/CLI runs leave the option off, so there the mismatch stays a flag.
  if (isTRUE(getOption("mebr.geo_apply_decimal_restore", FALSE))) {
    message("  [clean] restore projected-coordinate decimals")
    norm$data <- repair_projected_coordinate_decimals_batch(norm$data)
  }

  # 11. Resolve TS value conflicts and freeze their severity:
  #   ts_conflict_step_batch() in ts_conflict_step.R. It runs on the fully
  #   cleaned sheets, after the duplicate-row collapse (7d) and the META_ID
  #   renumbering (8), and before phase_validate. It detects the conflicts and
  #   sets aside those that are only cadence time artifacts. It resolves garbage
  #   sentinel values without loss and replaces ambiguous Major pairs by NA for
  #   the export. It also freezes the block or pass severity, based on the size
  #   of the conflict before that NA replacement. It changes norm$data;
  #   phase_validate emits the frozen flag and does not recompute it.
  message("  [clean] ts value-conflict resolve + freeze")
  tcs_out <- ts_conflict_step_batch(norm$data, cadence = cadence_results,
                                    verbose = FALSE)
  norm$data <- tcs_out$norm_data
  ts_conflict_results <- tcs_out$results
  rm(tcs_out); invisible(gc())   # the validate phase starts from what is alive

  # The rows changed by the automatic coordinate and country code corrections
  # (steps 9b and 10 to 10b), found by comparing the sheets as submitted with
  # the sheets as left (geo_adjusted_rows.R). This is done here, while the
  # transformations log still holds the corrections. phase_validate merges the
  # result into sl_results.
  geo_adjusted_results <- tryCatch(.geo_adjusted_results(state$norm_orig, norm$data),
                                   error = function(e) list())
  # The rows of the ORCIDs that step 9c rewrote, found the same way
  # (.orcid_adjusted_results in orcid_adjusted.R).
  orcid_adjusted_results <- tryCatch(.orcid_adjusted_results(state$norm_orig, norm$data),
                                     error = function(e) list())
  # The rows whose value was read as another word of the submission template
  # (e.g., "RH" as RELATIVE_HUMIDITY), through the alias table or through the
  # licence and species rewrites, found the same way (.alias_adjusted_results in
  # alias_adjusted_rows.R).
  alias_adjusted_results <- tryCatch(.alias_adjusted_results(state$norm_orig, norm$data),
                                     error = function(e) list())

  state <- .check_errors_into(state)   # steps of this phase that stopped (check_errors.R)
  .update_state(state, list(
    norm                       = norm,
    schema                     = schema,
    ymd_recovery_diagnostics            = ymd_recovery_diagnostics,
    canonicalise_special_flags = canonicalise_special_flags,
    lt_results                 = lt_results,
    metadata_date_results      = metadata_date_results,
    dup_collapse_results       = dup_collapse_results,
    ts_dup_collapse_results    = ts_dup_collapse_results,
    people_linkage_results     = people_linkage_results,
    cadence_results            = cadence_results,
    time_readability           = time_read$readability,
    ts_conflict_results        = ts_conflict_results,
    template_row_results       = template_row_results,
    ts_empty_results           = ts_empty_results,
    headerless_results         = headerless_results,
    geo_adjusted_results       = geo_adjusted_results,
    orcid_adjusted_results     = orcid_adjusted_results,
    alias_adjusted_results     = alias_adjusted_results
  ))
}


# =============================================================================
# phase_validate
# =============================================================================
# Reads:  state$norm, state$schema, state$ymd_recovery_diagnostics,
# state$lt_results, and the other fields that phase_clean and the applied
# answers left
# Adds:   norm (mutated by validate_microclimate, the deferred shielding default
# and the shield type rewrite), mc_results, sl_results (merged), hb_results,
# schema_results, geo_results, crossref_results, ts_validate_results, temp_out,
# regime_out, sheet_role_detections, height_detections, has_sensor_heights,
# sensor_heights_all_zero, missing_height_detections, unit_detections,
# campaign_detections, dup_series_detections, licence_detections,
# licence_values, batch_tr, verdicts
#
# The validators fall roughly into three groups:
#   * Microclimate, which also changes `norm`. It rewrites some temperature
#     labels to TEMPERATURE when the sensor height agrees.
#   * Checks whose findings are merged into one list, `sl_results`, by
#     merge_sh_into_sl(): sensor length, height, shielding, licence, elevation,
#     soil-moisture unit, date order and date span. The same list also takes the
#     LOGGER_TYPE and Adjusted records that phase_clean left, and the
#     CHECK_NOT_RUN finding for a schema check that did not run. The habitat
#     check keeps its own list.
#   * Standalone checks with their own results: schema, geo, cross-reference
#     and timeseries. The temperature, value range and regime flags are merged
#     into the timeseries results.
# translate_errors then turns all results into the errors list (L.ERRORS), the
# per-sheet report tree, the verdicts and the notes on the locations.
# =============================================================================
phase_validate <- function(state, columns_path, output_dir) {
  message("\n", strrep("=", 60))
  message("PHASE: VALIDATE")
  message(strrep("=", 60))
  .check_errors_reset()   # check_errors.R: the errors this phase records

  norm            <- state$norm
  schema          <- state$schema
  lt_results      <- state$lt_results
  metadata_date_results <- state$metadata_date_results
  dup_collapse_results  <- state$dup_collapse_results
  ts_dup_collapse_results <- state$ts_dup_collapse_results
  people_linkage_results <- state$people_linkage_results
  ymd_recovery_diagnostics <- state$ymd_recovery_diagnostics
  # The sensor heights the submitter typed into the app (see
  # .apply_height_answer). The height-unit question and the height cards skip
  # them: the app takes them in centimetres, and they are not values from the
  # submitted file.
  height_answered <- state$height_answered

  # 0a. The app's height question: detect_missing_heights() in detect_height.R.
  # It finds the sensors whose measurement needs a height but have none, as one
  # question per dataset. The answer comes back as mdb_config(height_answer=)
  # and is written into the data before this phase runs, so an answered question
  # is no longer detected. This runs before 0b fills in the shielding of those
  # sensors, so that the question can say how many of them have no
  # SENSOR_SHIELDING: a height above 0 makes that a Critical of its own.
  message("  [validate] missing sensor heights")
  missing_height_detections <- list()
  .dl0 <- extract_data_list(norm)
  for (.id in names(.dl0)) {
    det <- tryCatch(detect_missing_heights(.dl0[[.id]]), error = function(e) {
      .note_check_error("detect_missing_heights", .id, e)
      list()
    })
    if (length(det)) missing_height_detections[[.id]] <- det
  }

  # 0b. The shielding default for the sensors that phase_clean left open in its
  # step 8d: temperature and humidity sensors that had no height there, or a
  # height on the wrong side of the surface. Any height and any sign fix from
  # the app has been applied by now, so the shielding check sees the final
  # height like any other. A height that is still unknown counts as not above
  # ground.
  message("  [validate] default sensor shielding -> NO (heights now known)")
  norm$data <- default_sensor_shielding_batch(norm$data, state$schema)

  # 0c. Write SENSOR_SHIELDING_TYPE in the template's form
  # (validate_sensor_shielding.R). Row by row, starting with the shield answer:
  # for a sensor with a shield, a Yes, No, Y, N or a plain word for the shield's
  # maker becomes YES or NO; for one without, a No becomes NA. Any other value
  # is left as it is, some with a finding. Each rewrite is recorded. A change
  # that is only about how the answer is written stays on the Transformations
  # tab, while a change to what is written is the Adjusted finding
  # SENSOR_SHIELDING_TYPE_ADJUSTED. The step runs after 0b, so the shield answer
  # of a sensor whose height was open in clean is settled by then. It runs
  # before the shielding check below, which reports the rows still unsettled.
  # The review workbook's data sheets are written from norm_orig, so they keep
  # the values as sent.
  message("  [validate] sensor shield type -> YES / NO / NA")
  # The rows the Adjusted rewrites are about are worked out before the rewrites
  # are made, for the Your file tab and the review workbook. The transformations
  # log keeps five rows of each.
  shield_type_results <- .shield_type_results(norm$data)
  norm$data <- normalise_sensor_shielding_type_batch(norm$data)

  # 1. Microclimate against sensor height: validate_microclimate_batch() in
  #   validate_microclimate.R. It also changes norm. A temperature label such as
  #   "Soil temperature" is rewritten to TEMPERATURE, but only when
  #   SENSOR_HEIGHT agrees with the label (below 0 for soil, above 0 for air, 0
  #   for surface). Otherwise the label stays and gets a Major flag.
  message("  [validate] microclimate vs sensor height")
  mc_out     <- validate_microclimate_batch(norm$data)
  norm$data  <- mc_out$norm_data
  mc_results <- mc_out$results

  # 2. Sensor length, sensor height, soil-moisture unit and date order
  #   (validate_sensor_length.R, validate_sensor_height.R,
  #   validate_soil_moisture_unit.R and validate_date_order.R). All four are
  #   merged into one accumulator, sl_results, together with the LOGGER_TYPE
  #   canonicalisation records from phase_clean.
  message("  [validate] sensor length")
  sl_out     <- validate_sensor_length_batch(norm$data, schema = state$schema)
  sl_results <- sl_out$results

  message("  [validate] sensor height")
  sh_out     <- validate_sensor_height_batch(norm$data)
  sl_results <- merge_sh_into_sl(sl_results, sh_out$results)
  if (!is.null(lt_results)) {
    sl_results <- merge_sh_into_sl(sl_results, lt_results)
  }
  # ADJUSTED metadata-date advisories (recovery / back-fill) from phase_clean.
  if (!is.null(metadata_date_results)) {
    sl_results <- merge_sh_into_sl(sl_results, metadata_date_results)
  }
  # ADJUSTED duplicate-METADATA-row collapse advisories from phase_clean.
  if (!is.null(dup_collapse_results)) {
    sl_results <- merge_sh_into_sl(sl_results, dup_collapse_results)
  }
  # ADJUSTED duplicate-TIMESERIES-row collapse advisories from phase_clean.
  if (!is.null(ts_dup_collapse_results)) {
    sl_results <- merge_sh_into_sl(sl_results, ts_dup_collapse_results)
  }
  # ADJUSTED owner-linkage advisories (auto-fill / recover) from phase_clean.
  if (!is.null(people_linkage_results)) {
    sl_results <- merge_sh_into_sl(sl_results, people_linkage_results)
  }
  # ADJUSTED note on the timeseries rows with only a sensor name left out in clean.
  if (length(state$ts_empty_results)) {
    sl_results <- merge_sh_into_sl(sl_results, state$ts_empty_results)
  }
  # ADJUSTED note on the columns without a header that hold only text, left out in clean.
  if (length(state$headerless_results)) {
    sl_results <- merge_sh_into_sl(sl_results, state$headerless_results)
  }
  # ADJUSTED notes on the template's example rows the loader left out.
  if (length(state$template_row_results)) {
    sl_results <- merge_sh_into_sl(sl_results, state$template_row_results)
  }
  # The rows of the automatic coordinate and country code corrections (their flags
  # reach the report from the transformation log, so these carry rows only).
  if (length(state$geo_adjusted_results)) {
    sl_results <- merge_sh_into_sl(sl_results, state$geo_adjusted_results)
  }
  # The rows of the ORCIDs written with hyphens (their flag reaches the report the same way).
  if (length(state$orcid_adjusted_results)) {
    sl_results <- merge_sh_into_sl(sl_results, state$orcid_adjusted_results)
  }
  # The rows of the values read as another word (their finding reaches the report the same way).
  if (length(state$alias_adjusted_results)) {
    sl_results <- merge_sh_into_sl(sl_results, state$alias_adjusted_results)
  }

  message("  [validate] sensor shielding")
  ssh_out    <- validate_sensor_shielding_batch(norm$data)
  sl_results <- merge_sh_into_sl(sl_results, ssh_out$results)
  # The rows of the shield type rewrites (SENSOR_SHIELDING_TYPE_ADJUSTED).
  sl_results <- merge_sh_into_sl(sl_results, shield_type_results)

  # The licence check (validate_licence.R) accepts CC-BY, CC0 or C. Any other
  # value, an empty cell included, gives one Critical finding per distinct
  # value, and the same list is the app's licence questions. The schema's LEVELS
  # check skips this column. The accepted values are returned too, so that the
  # app and the report can explain what C means.
  message("  [validate] licence")
  lic_out            <- validate_licence_batch(norm$data)
  sl_results         <- merge_sh_into_sl(sl_results, lic_out$results)
  licence_detections <- lic_out$detections
  licence_values     <- lic_out$values

  # Elevation against the declared country. Independent of the geolocation
  # checks on purpose: an elevation can be corrupt with good coordinates and
  # the reverse, so this reads COUNTRY_CODE and ELEVATION only.
  message("  [validate] elevation vs country")
  el_out     <- validate_elevation_batch(norm$data)
  sl_results <- merge_sh_into_sl(sl_results, el_out$results)

  # 3. Habitat type against habitat sub-type: validate_habitat_batch() in
  #   validate_habitat.R
  message("  [validate] habitat type x sub-type")
  hb_out     <- validate_habitat_batch(norm$data)
  hb_results <- hb_out$results

  # 4. Schema checks (the LEVELS, NUMERIC, EMAIL, ORCID, DOI, RANGE and YEAR
  #   rules): validate_schema_batch() in validate_schema.R
  message("  [validate] schema")
  schema_results <- validate_schema_batch(norm, schema)
  # A sheet whose schema check stopped gives its dataset one Critical finding,
  # CHECK_NOT_RUN. It is filed with the Metadata-level findings, because the
  # report only builds the columns of the sheets it lists. The flag the batch
  # run gives that sheet would therefore reach neither a finding nor the verdict
  # (see check_not_run.R).
  sl_results <- merge_sh_into_sl(sl_results, .schema_not_run_results(schema_results))

  # 4b. Sheet-role mismatches: a sheet whose columns fit a different sheet role
  # than its name suggests (the cases are mislabel, swap, duplicate and
  # uncertain). This step only detects them. The findings appear in the Findings
  # tab and feed the app's Sheets review, and the correction is made only when
  # the submitter confirms it (the assemble phase reads the confirmed choices
  # from the option mebr.sheet_reclassify), never silently. The flags are added
  # to schema_results so that translate_errors passes them on to the verdict,
  # the report and the _FLAGS.csv file.
  message("  [validate] sheet-role mismatches")
  .cdef <- tryCatch({
    x <- readxl::read_excel(columns_path, sheet = "Columns_definition",
                            col_types = "text")
    x[!is.na(x$Sheet) & !is.na(x$Column), , drop = FALSE]
  }, error = function(e) {
    # Without the column reference no dataset gets the sheet-role check.
    .note_check_error("detect_sheet_role_mismatches", NULL, e)
    NULL
  })
  sheet_role_detections <- list()
  .confirmed <- getOption("mebr.sheet_reclassify", NULL)  # resolved by the submitter
  if (!is.null(.cdef)) {
    .dl <- extract_data_list(norm)
    for (.id in names(.dl)) {
      det <- tryCatch(detect_sheet_role_mismatches(.dl[[.id]], .cdef, .confirmed),
                      error = function(e) {
                        .note_check_error("detect_sheet_role_mismatches", .id, e)
                        list()
                      })
      if (!length(det)) next
      sheet_role_detections[[.id]] <- det
      for (d in det) {
        key <- paste0(.id, "/", d$sheet)
        if (is.null(schema_results[[key]])) next
        fl <- make_flag(severity = d$severity, flag = .sheet_role_flag_code(d$case),
                        column = d$sheet, description = d$message,
                        suggestion = .sheet_role_suggestion(d$case))
        schema_results[[key]]$flags <-
          if (is.null(schema_results[[key]]$flags) ||
              !nrow(schema_results[[key]]$flags)) fl
          else rbind(schema_results[[key]]$flags, fl)
      }
    }
  }

  # 4c. Sensor-height confirmations. detect_height_confirmations() in
  # detect_height.R finds heights the submitter should confirm: unit slips
  # (under 1 cm looks like metres, over 10 m like millimetres), heights on the
  # wrong side of the surface for the sensor (e.g., soil moisture above ground),
  # and heights more than 5 m from the surface. A height over 10 m counts as
  # millimetres only when no height in the file is from 1 to under 10 cm;
  # otherwise the file must be in centimetres and the height is out of range.
  # This step only detects, to feed the Review tab cards. The unit and sign
  # cases also have flags, which reach the Findings tab through
  # validate_sensor_height.R and validate_microclimate.R; a height more than 5 m
  # from the surface has no flag.
  #
  # has_sensor_heights decides whether the submitter is asked the mandatory
  # confirmation that the heights are in centimetres. It is TRUE when the file
  # gives a height other than 0, or one that looks like millimetres or metres.
  # When every height is 0 the question is not asked (0 is 0 in any unit);
  # sensor_heights_all_zero lets the app record that. Both read only the heights
  # the file itself gives, since a height entered in the app is already in
  # centimetres.
  #
  # The detection uses SENSOR_SHIELDING from before step 0b. Step 0b sets NO for
  # temperature and humidity sensors whose shielding step 8d of phase_clean left
  # for later (no height, or a wrong-side height) and that end up not above
  # ground. The wrong-side card counts the sensors that moving them above ground
  # would leave with no SENSOR_SHIELDING answer, so it needs the shielding from
  # before that.
  message("  [validate] sensor-height confirmations")
  height_detections  <- list()
  has_sensor_heights <- list()
  sensor_heights_all_zero <- list()
  .dlh <- extract_data_list(norm)
  for (.id in names(.dlh)) {
    sheets <- .dlh[[.id]]
    nms <- names(sheets)
    meta_idx <- which(grepl("^metadata$", nms, ignore.case = TRUE))
    if (!length(meta_idx)) next
    md <- sheets[[nms[meta_idx[1]]]]
    h_idx <- find_col(md, "SENSOR_HEIGHT")
    entered <- .height_answered_mask(height_answered, .id, nrow(md))
    if (!is.na(h_idx) && any(entered)) md[[h_idx]][entered] <- NA
    given <- if (is.na(h_idx)) numeric(0) else
      suppressWarnings(as.numeric(md[[h_idx]]))
    given <- given[!is.na(given)]
    sensor_heights_all_zero[[.id]] <- length(given) > 0L && all(given == 0)
    has_sensor_heights[[.id]] <- length(given) > 0L &&
      !sensor_heights_all_zero[[.id]]
    # Put back the SENSOR_SHIELDING values as phase_clean left them, from before
    # step 0b. A sign card (the app's question about a height on the wrong side
    # of the surface) counts the sensors that its fix would move above ground
    # with no SENSOR_SHIELDING (n_shield_open). Step 0b has by now given a
    # sensor left below ground "NO". This only affects the detection, because
    # `md` is a copy local to this loop.
    md0 <- tryCatch({
      s0 <- .dl0[[.id]]
      s0[[grep("^metadata$", names(s0), ignore.case = TRUE, value = TRUE)[1]]]
    }, error = function(e) NULL)
    sh1 <- find_col(md, .SS_SHIELD_COL)
    if (!is.na(sh1) && is.data.frame(md0) && nrow(md0) == nrow(md)) {
      sh0 <- find_col(md0, .SS_SHIELD_COL)
      md[[sh1]] <- if (is.na(sh0)) NA_character_ else as.character(md0[[sh0]])
    }
    det <- tryCatch(detect_height_confirmations(md, identifier = .id,
                      applied = getOption("mebr.sensor_height_convert", character(0))),
                    error = function(e) {
                      .note_check_error("detect_height_confirmations", .id, e)
                      list()
                    })
    if (length(det)) height_detections[[.id]] <- det
    # Heights that look like metres or millimetres are reported under the
    # height-unit question, because the app has no card of its own for them. So
    # that question is asked wherever such heights are found. They are heights
    # the file gave, so the question was already asked about them, and this
    # keeps it that way.
    if (length(det) && any(vapply(det, function(d) d$case %in% c("unit_mm", "unit_m"),
                                  logical(1))))
      has_sensor_heights[[.id]] <- TRUE
  }

  # 4d. Unit confirmations: the UNIT cell is empty, or names a unit that cannot
  # measure the declared quantity. This step only detects them and feeds the
  # app's Review card. The answer comes back as mdb_config(unit_answers=), which
  # run_pipeline writes into the Metadata sheet before this phase runs, so an
  # answered group is no longer detected on the re-check and nothing here has to
  # track which groups were answered.
  #
  # The detection works per group of sensors, not per submission: a quarter of
  # the affected submissions need more than one question, because the same
  # measurement can have some sensors with a blank unit and others with a
  # contradictory one.
  message("  [validate] unit confirmations")
  unit_detections <- list()
  for (.id in names(.dlh)) {
    det <- tryCatch(detect_unit_confirmations(.dlh[[.id]], identifier = .id),
                    error = function(e) {
                      .note_check_error("detect_unit_confirmations", .id, e)
                      list()
                    })
    if (length(det)) unit_detections[[.id]] <- det
  }

  # 4e. The campaign question (campaign_split.R): an identifier that is one
  # logger used in several campaigns. Like the units, this step only detects
  # them: a confirmed answer is applied before this phase runs (run_pipeline.R),
  # so that identifier is no longer detected. The attribute n_repeated counts
  # the repeated keys of the dataset and n_other_ids the identifiers among them
  # that the question does not ask about, so the app can tell whether a yes
  # clears CROSSREF_DUPLICATE_KEY or other repeats remain. What phase_clean
  # found (two values at one moment, measurements without a time of day) is read
  # from the state, so an identifier with either is not asked about, and the
  # cross-reference text below says the same.
  campaign_frozen <- lapply(stats::setNames(nm = names(.dlh)),
                            function(i) tryCatch(.campaign_frozen(state, i), error = function(e) {
                              .note_check_error("campaign_frozen", i, e)
                              NULL
                            }))
  # The cases are worked out once here and also passed to the cross-reference
  # check below, which uses them for the text of CROSSREF_DUPLICATE_KEY. Working
  # them out twice took 35 minutes on the largest file. n_other_ids counts the
  # other repeated identifiers, for the card, and n_repeated counts keys.
  campaign_cases_all <- list()
  campaign_detections <- list()
  for (.id in names(.dlh)) {
    det <- tryCatch({
      cases <- .campaign_cases(.dlh[[.id]], campaign_frozen[[.id]])
      campaign_cases_all[[.id]] <- cases
      d <- detect_campaign_split(.dlh[[.id]], cases = cases)
      other_ids <- unique(vapply(Filter(function(cs) !cs$kind %in% .CAMPAIGN_ASKED, cases),
                                 `[[`, "", "id"))
      if (length(d)) structure(d, n_repeated = length(cases), n_other_ids = length(other_ids))
      else list()
    }, error = function(e) {
      .note_check_error("detect_campaign_split", .id, e)
      list()
    })
    if (length(det)) campaign_detections[[.id]] <- det
  }

  # 5. Geo checks (range, CRS, latitude/longitude swap, country match, spatial
  #   outliers): validate_geo_batch() in validate_geo.R
  message("  [validate] geo")
  geo_results <- validate_geo_batch(norm)
  # The meta_id of each row that the checks read, taken from the submitted copy
  # of the sheets, so that the location findings that list rows can name them.
  geo_results <- .geo_attach_meta_ids(geo_results, state$norm_orig, norm)
  # The latitude, longitude and country code columns as the submitted sheet
  # writes them, for the location findings' per-row records (.geo_to_per_row).
  geo_results <- .geo_attach_columns(geo_results, state$norm_orig)

  # 6. Cross-references (Raw_data_identifier joins, SURVEY_ID joins, uniqueness
  #   of email and META_ID, and more): validate_crossref_batch() in
  #   validate_crossref.R
  message("  [validate] cross-references")
  crossref_results <- validate_crossref_batch(norm, frozen = campaign_frozen, cases = campaign_cases_all)

  # 7. Timeseries date usability: validate_timeseries_batch() in
  #   validate_timeseries.R. It takes ymd_recovery_diagnostics from step 6 of
  #   phase_clean, so that the TS_DATE_USABILITY descriptions can say why the
  #   date recovery gave up.
  message("  [validate] timeseries date usability")
  # What the cadence probe found for the rows that the TIME step emptied because
  # the written time could not be read. TS_TIME_UNPARSEABLE is never lower than
  # the severity that TS_TIME_NOT_DISTINCT would have given those rows.
  unread_severity <- vapply(state$cadence_results, function(r)
    if (is.null(r$unread_severity)) NA_character_ else as.character(r$unread_severity),
    character(1))
  ts_validate_results <- validate_timeseries_batch(
    norm, ymd_recovery_diagnostics = ymd_recovery_diagnostics,
    time_readability = state$time_readability,
    unread_severity = unread_severity
  )
  write_ts_validation_manifest(ts_validate_results, reports_dir = output_dir)

  # 8. Temperature value checks: validate_temperature_batch() in
  #   validate_temperature.R. Its flags are merged into ts_validate_results, and
  #   the per-row table ($per_row) is rebuilt so that the review workbook shows
  #   the merged flag codes.
  message("  [validate] temperature")
  temp_out <- validate_temperature_batch(norm$data, verbose = FALSE)
  for (id in names(ts_validate_results)) {
    tr <- temp_out$results[[id]]
    if (is.null(tr) || is.null(tr$flags) || nrow(tr$flags) == 0L) next
    existing <- ts_validate_results[[id]]$flags
    ts_validate_results[[id]]$flags <- rbind(existing, tr$flags)
    ts_validate_results[[id]]$per_row <- .flag_rows_to_per_row(
      id = id, flags = ts_validate_results[[id]]$flags,
      default_sheet = "TIMESERIES"
    )
  }

  # 8a-bis. Physical value bounds for measurements other than temperature
  # (validate_value_range.R); for now its table holds relative humidity only. It
  # only flags what a measurement cannot be according to its declared unit, and
  # a sensor with no unit is skipped rather than guessed at. Its flags are
  # merged into the same channel as the temperature flags, so they reach the
  # report the same way.
  message("  [validate] value ranges")
  for (id in names(ts_validate_results)) {
    vr <- tryCatch(validate_value_range(norm$data[[id]], identifier = id),
                   error = function(e) {
                     .note_check_error("validate_value_range", id, e)
                     NULL
                   })
    if (is.null(vr) || is.null(vr$flags) || !nrow(vr$flags)) next
    ts_validate_results[[id]]$flags <-
      rbind(ts_validate_results[[id]]$flags, vr$flags)
    ts_validate_results[[id]]$per_row <- .flag_rows_to_per_row(
      id = id, flags = ts_validate_results[[id]]$flags,
      default_sheet = "TIMESERIES"
    )
  }

  # 8b. Amplitude regime change in the timeseries (validate_ts_regime.R). It
  # catches sensors that were moved during the deployment (e.g., dug up by
  # wildlife, knocked over, or remounted without a note). Its flags are merged
  # into ts_validate_results like the temperature flags. The table of detected
  # shifts (`$shifts`) stays in `regime_out$results` and goes to the review
  # workbook, where the plot of the flagged timeseries marks each shift with a
  # vertical magenta line.
  message("  [validate] ts regime-change (amplitude)")
  regime_out <- validate_ts_regime_batch(norm$data, verbose = FALSE)
  for (id in names(ts_validate_results)) {
    rr <- regime_out$results[[id]]
    if (is.null(rr) || is.null(rr$flags) || nrow(rr$flags) == 0L) next
    existing <- ts_validate_results[[id]]$flags
    ts_validate_results[[id]]$flags <- rbind(existing, rr$flags)
    ts_validate_results[[id]]$per_row <- .flag_rows_to_per_row(
      id = id, flags = ts_validate_results[[id]]$flags,
      default_sheet = "TIMESERIES"
    )
  }

  # 8c. Emit the frozen TS_VALUE_CONFLICT finding, the cadence flags and the
  # advisories about automatic corrections. phase_clean decided the conflict
  # verdict in ts_conflict_step, using the conflict magnitude from before the
  # lossy step, and froze it. So it is emitted here and never recomputed
  # (validate_timeseries no longer computes its own vc_flags). The flags are
  # appended to ts_validate_results[[id]]$flags because translate_errors
  # replaces report$TIMESERIES as a whole, so they must travel in the same table
  # as the live date and temperature flags. A code can occur more than once
  # (e.g., TS_DUPLICATE_SERIES as a Critical and a Major); the ERRORS keys in
  # translate_errors carry the row's position, so they cannot collide.
  message("  [validate] emit frozen TS conflict + cadence flags")
  cadence_results     <- state$cadence_results
  ts_conflict_results <- state$ts_conflict_results
  # The pairs of the duplicate-series check still asked about in the app, per
  # dataset; a pair the submitter told us is not a copy is not asked again.
  dup_series_detections <- list()
  for (id in names(ts_validate_results)) {
    extra <- .TS_EMPTY_FLAGS
    if (!is.null(cadence_results[[id]]))
      extra <- rbind(extra, cadence_results[[id]]$flags)
    cr <- ts_conflict_results[[id]]
    if (!is.null(cr)) {
      extra <- rbind(extra, cr$flag, ts_conflict_advisory_flags(cr))
    }
    # The duplicate-series check (validate_duplicate_series.R): two sensors with
    # exactly the same measurements mean that one is a copy. If the check fails,
    # the dataset gets CHECK_NOT_RUN and the run goes on. The message printed on
    # failure has no "[validate]" step marker, because the app would show such a
    # line as a step. A pair that the submitter has said is not a copy becomes a
    # Major finding instead of a question. That answer is given with
    # mdb_config(dup_series_not_copies =), which run_pipeline and run_revalidate
    # set on the state. With timeframe = TRUE the check also reports two sensors
    # that have the same measurements for part of the time only. That finding is
    # TS_DUPLICATE_TIMEFRAME, a Major finding without a question
    # (validate_duplicate_timeframe.R).
    dup <- tryCatch(.dup_series_findings(norm$data[[id]], state$dup_series_not_copies,
                                         timeframe = TRUE, id = id),
                    error = function(e) {
      message("    duplicate series check failed for ", id, ": ", conditionMessage(e))
      .note_check_error("duplicate_series", id, e)
      # A check that did not run is reported as a Critical finding, not as
      # "nothing found" (see check_not_run.R). Otherwise, two identical sensors
      # would pass when this check stopped.
      list(flags = .check_not_run_flag("copied_series", "RAW_DATA_IDENTIFIER"))
    })
    if (!is.null(dup$flags)) extra <- rbind(extra, dup$flags)
    if (length(dup$question)) dup_series_detections[[id]] <- dup$question
    # What the review workbook marks on the Metadata rows of the pairs
    # (.dup_series_locate_rows, in gather_per_row_issues).
    ts_validate_results[[id]]$dup_marks <- dup$marks
    # And its "Identical measurements" tab: two rows per pair, one for each
    # sensor (export_annotated_one).
    ts_validate_results[[id]]$dup_table <- dup$table
    if (nrow(extra) == 0L) next
    ts_validate_results[[id]]$flags <- rbind(ts_validate_results[[id]]$flags, extra)
    ts_validate_results[[id]]$per_row <- .flag_rows_to_per_row(
      id = id, flags = ts_validate_results[[id]]$flags, default_sheet = "TIMESERIES")
  }

  # 9. Soil-moisture unit x values cross-check
  message("  [validate] soil moisture unit x values")
  sm_out     <- validate_soil_moisture_unit_batch(norm$data, verbose = FALSE)
  sl_results <- merge_sh_into_sl(sl_results, sm_out$results)

  # 10. Date-order sanity
  message("  [validate] END_DATE >= START_DATE")
  do_out     <- validate_date_order_batch(norm$data, verbose = FALSE)
  sl_results <- merge_sh_into_sl(sl_results, do_out$results)

  # 10b. METADATA start and end dates against the period covered by the
  # timeseries of the same Raw_data_identifier:
  # validate_metadata_date_span_batch() in clean_dates.R. It raises a Major
  # advisory when a date lies more than 90 days outside that period. The 90 days
  # allow for the real lag between deployment and the first measurement, while
  # still catching mistakes of a year or more.
  message("  [validate] METADATA dates vs timeseries span")
  mds_out    <- validate_metadata_date_span_batch(norm$data, verbose = FALSE)
  sl_results <- merge_sh_into_sl(sl_results, mds_out$results)

  # 10c. A finding in sl_results that has no per-row record gets one sheet-level
  # record, as the timeseries findings do; an automatic correction gets none.
  # Otherwise it would appear in the PDF report only and not in the review
  # workbook's Summary table.
  sl_results <- .sl_bridge_unrecorded_flags(sl_results)

  # 11. Translate validator results into L.ERRORS + verdict + notes.
  message("  [validate] translate_errors")
  batch_tr <- translate_errors_batch(
    norm             = norm,
    schema_results   = schema_results,
    crossref_results = crossref_results,
    schema           = schema,
    columns_path     = columns_path,
    geo_results      = geo_results,
    ts_results       = ts_validate_results,
    mc_results       = mc_results,
    sl_results       = sl_results,
    hb_results       = hb_results
  )

  # Verdict map used for routing downstream outputs into
  # <OUTPUT_DIR>/<VERDICT>/<id>/...
  verdicts <- setNames(vapply(names(batch_tr$bexis_eval), function(id) {
    ev <- batch_tr$bexis_eval[id]
    if (is.na(ev)) "UNKNOWN"
    else if (isTRUE(ev)) "FAIL"
    else "PASS"
  }, character(1)), names(batch_tr$bexis_eval))

  # A submission that cannot be assembled (it has no timeseries sheet, a
  # timeseries without measurement columns, or a missing required sheet) gets
  # the verdict REJECTED. This is decided here, on the cleaned data, so that the
  # check rejects it too and not only the build, where assemble returns NULL.
  # The rejection report uses the same detection, so the check and the build
  # agree.
  verdicts <- .reject_unassemblable_verdicts(verdicts, extract_data_list(norm))

  message(sprintf(
    "  [validate] verdict tally: PASS=%d FAIL=%d REJECTED=%d UNKNOWN=%d",
    sum(verdicts == "PASS"),
    sum(verdicts == "FAIL"),
    sum(verdicts == "REJECTED"),
    sum(verdicts == "UNKNOWN")
  ))

  state <- .check_errors_into(state)   # checks of this phase that stopped (check_errors.R)
  .update_state(state, list(
    norm                = norm,
    mc_results          = mc_results,
    sl_results          = sl_results,
    hb_results          = hb_results,
    schema_results      = schema_results,
    sheet_role_detections = sheet_role_detections,
    height_detections   = height_detections,
    has_sensor_heights  = has_sensor_heights,
    sensor_heights_all_zero = sensor_heights_all_zero,
    missing_height_detections = missing_height_detections,
    unit_detections     = unit_detections,
    campaign_detections = campaign_detections,
    dup_series_detections = dup_series_detections,
    licence_detections  = licence_detections,
    licence_values      = licence_values,
    geo_results         = geo_results,
    crossref_results    = crossref_results,
    ts_validate_results = ts_validate_results,
    temp_out            = temp_out,
    regime_out          = regime_out,
    batch_tr            = batch_tr,
    verdicts            = verdicts
  ))
}


# =============================================================================
# phase_assemble
# =============================================================================
# Reads:  state$norm (the column reference comes from columns_path)
# Adds:   assembled
#
# Classifies the sheets by role, pivots TIMESERIES from wide to long, adds the
# schema columns that are missing, and produces the DATA list in the shape BEXIS
# expects, one per dataset. A dataset that cannot be assembled gets NULL, and
# the rejection PDF picks up those cases later.
# =============================================================================
phase_assemble <- function(state, columns_path) {
  message("\n", strrep("=", 60))
  message("PHASE: ASSEMBLE")
  message(strrep("=", 60))
  .check_errors_reset()   # check_errors.R: the errors this phase records

  assembled <- assemble_bexis_batch(state$norm, columns_path = columns_path)
  n_ok <- sum(!vapply(assembled, is.null, logical(1)))
  message(sprintf("Assembled: %d / %d", n_ok, length(assembled)))

  state <- .check_errors_into(state)
  .update_state(state, list(assembled = assembled))
}


# =============================================================================
# phase_export
# =============================================================================
# Reads:  state$assembled, state$verdicts, state$batch_tr
# Adds:   exports, canonical_paths
#
# Writes the data artefacts per dataset under <output_dir>/<verdict>/<id>/:
#   - encrypted BEXIS zip + unencrypted RDS (export_bexis), for a PASS only and not in a review-only run
#   - per-sheet CSVs + README (export_canonical_data)
# =============================================================================
phase_export <- function(state, output_dir) {
  message("\n", strrep("=", 60))
  message("PHASE: EXPORT")
  message(strrep("=", 60))
  .check_errors_reset()   # check_errors.R: the errors this phase records

  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

  exports <- export_bexis_batch(
    assembled  = state$assembled,
    output_dir = output_dir,
    report     = state$batch_tr$report,
    errors     = state$batch_tr$errors,
    subdir     = "data",
    verdicts   = state$verdicts
  )
  n_exp <- sum(vapply(exports, `[[`, logical(1), "success"))
  message(sprintf("BEXIS exported: %d / %d", n_exp, length(exports)))

  canonical_paths <- export_canonical_data_batch(
    state$assembled, output_dir,
    verbose  = TRUE,
    verdicts = state$verdicts,
    exports  = exports
  )

  state <- .check_errors_into(state)
  .update_state(state, list(
    exports         = exports,
    canonical_paths = canonical_paths
  ))
}


# =============================================================================
# phase_report
# =============================================================================
# Reads:  state$assembled, state$verdicts, state$sl_results, state$batch_tr,
#         state$exports, state$norm, state$norm_orig, state$mc_results,
#         state$hb_results, state$schema_results, state$crossref_results,
#         state$ts_validate_results, state$temp_out, state$geo_results,
#         state$canonicalise_special_flags, state$schema
# Adds:   plot_results, plot_dirs, render_results, review_paths
#
# The final phase: plots, PDFs, for-review workbook, geo notes. Everything
# that targets a human reader (curator or submitter) lives here.
# =============================================================================
phase_report <- function(state, rmd_path, rejection_rmd_path, output_dir,
                         submitter_confirmations = NULL) {
  message("\n", strrep("=", 60))
  message("PHASE: REPORT")
  message(strrep("=", 60))

  assembled   <- state$assembled
  verdicts    <- state$verdicts
  sl_results  <- state$sl_results
  batch_tr    <- state$batch_tr

  # --- plots ---
  ids <- names(assembled)
  plot_dirs    <- setNames(vector("list", length(ids)), ids)
  plot_results <- setNames(vector("list", length(ids)), ids)

  # One plot job is built per dataset and run through the shared parallel runner
  # .dispatch_jobs() (render_report.R). A dataset with more than 5,000,000
  # timeseries rows (the default of MDB_PARALLEL_MAX_ROWS) is plotted one at a
  # time in this process, to keep the peak memory down. The others run in
  # parallel worker processes when MDB_PARALLEL_WORKERS is above 1. The workers
  # write the PNG files to the shared disk and return the plot outcome per
  # dataset. The figures folder (pd) is created here, so that two workers never
  # try to create it at once.
  plot_jobs <- list()
  for (id in ids) {
    if (is.null(assembled[[id]])) next
    v  <- verdicts[[id]] %||% "UNKNOWN"
    pd <- file.path(output_dir, v, id, "figures")
    if (!dir.exists(pd)) dir.create(pd, recursive = TRUE, showWarnings = FALSE)
    ds_flags <- if (!is.null(sl_results) && !is.null(sl_results[[id]])) {
      sl_results[[id]]$flags
    } else NULL
    plot_dirs[[id]] <- pd
    plot_jobs[[id]] <- list(identifier = id, data_list = assembled[[id]],
                            plot_dir = pd, flags = ds_flags)
  }
  pcfg     <- .report_parallel_config()
  plog_dir <- if (dir.exists(output_dir)) output_dir else tempdir()
  plot_outcomes <- .dispatch_jobs(plot_jobs, .plot_one_job, list(),
                                  pcfg$workers, pcfg$max_rows, plog_dir,
                                  log_name = "_plot_workers.log", label = "plots")
  for (id in names(plot_jobs)) plot_results[[id]] <- plot_outcomes[[id]]

  # The notes on the locations are written next to where each dataset's report
  # PDF goes. If the option mebr.report_geo_advisory_map is set, the advisory
  # map that the notes refer to is written as well.
  for (id in names(batch_tr$notes)) {
    pd <- plot_dirs[[id]]
    if (!is.null(pd) && dir.exists(pd)) {
      write_geo_notes(batch_tr$notes[[id]], id, dirname(pd))
      # geo.png shows the sites with the flagged rows marked. It is off by
      # default: section 3 of the report already has a site map, so nothing uses
      # geo.png now. Creating it would only cost time and leave an unused file
      # in figures/. plot_geo_advisory() is kept because only this map shows the
      # flagged points. To bring it back, set the option and add the include to
      # the Rmd again.
      #
      # It is written here in the main process, not in generate_report_plots(),
      # because the plot workers are PSOCK child processes that do not inherit
      # this session's mebr.* options, so a worker could apply a different swap
      # or review policy than the text beside the map.
      #
      # It is guarded, because a failed advisory map must not fail the run.
      if (isTRUE(getOption("mebr.report_geo_advisory_map", FALSE))) tryCatch({
        gr <- state$geo_results[[id]]
        sn <- attr(gr, "data_sheet")
        sheet <- if (!is.null(sn)) state$norm$data[[id]][[sn]] else NULL
        if (!is.null(gr) && !is.null(sheet)) {
          gp <- plot_geo_advisory(sheet, gr)
          if (!is.null(gp))
            ggplot2::ggsave(file.path(pd, "geo.png"), gp, width = 17, height = 10,
                            units = "cm", dpi = 150)
        }
      }, error = function(e)
        message(sprintf("  [report] advisory map skipped for %s: %s",
                        id, conditionMessage(e))))
    }
  }

  # --- PDFs (main + rejection) ---
  render_results <- render_report_batch(
    assembled          = assembled,
    plot_dirs          = plot_dirs,
    batch_tr           = batch_tr,
    export_results     = state$exports,
    norm               = state$norm,
    rmd_path           = rmd_path,
    rejection_rmd_path = rejection_rmd_path,
    output_dir         = output_dir,
    # Input files whose copy of a sheet given twice was not used are left out,
    # so the report does not name them as the place of the raw data (see
    # sheet_copies.R).
    source_paths       = .mdb_used_paths(state),
    submitter_confirmations = submitter_confirmations,
    geo_results        = state$geo_results
  )

  # --- for-review workbook (only for datasets whose assembly succeeded) ---
  assembled_ids <- names(assembled)[
    !vapply(assembled, is.null, logical(1))]
  message(sprintf("for-review: %d assembled datasets (excluding %d rejected)",
                  length(assembled_ids),
                  length(assembled) - length(assembled_ids)))

  review_paths <- export_annotated_batch(
    identifiers                = assembled_ids,
    norm_orig                  = state$norm_orig,
    mc_results                 = state$mc_results,
    sl_results                 = sl_results,
    hb_results                 = state$hb_results,
    schema_results             = state$schema_results,
    crossref_results           = state$crossref_results,
    ts_results                 = state$ts_validate_results,
    temp_results               = NULL,
    temp_bundles               = state$temp_out$results,
    regime_bundles             = state$regime_out$results,
    canonicalise_special_flags = state$canonicalise_special_flags,
    geo_results                = state$geo_results,
    report                     = batch_tr$report,
    schema                     = state$schema,
    output_dir                 = output_dir,
    verdicts                   = verdicts,
    cleaned_data               = state$norm$data
  )

  # --- run-info stamp: pipeline version + per-dataset verdict/export state ---
  # Guarded so the pipeline still runs if run_info.R wasn't sourced.
  if (exists("write_run_info", mode = "function")) {
    write_run_info(
      output_dir,
      ids      = names(assembled),
      verdicts = verdicts,
      exports  = state$exports,
      data_dir = if (length(state$paths)) dirname(state$paths[[1]]) else NA_character_
    )
  }

  # --- Submission package: for each PASS dataset, the files for the curator
  # (the PDF report, the review workbook, the encrypted BEXIS zip archive and
  # the per-sheet CSVs) are copied into a submission/ subfolder. This runs last,
  # once the export (the zip archive) and the report (PDF and workbook) are on
  # disk. The step only adds files and is guarded, so a failed copy cannot fail
  # the run.
  if (exists("build_submission_bundles", mode = "function")) {
    pass_dir <- file.path(output_dir, "PASS")
    if (dir.exists(pass_dir)) {
      message("\n[report] building submission/ bundles")
      # state$paths are the input files this run consumed. Passing them copies
      # each dataset's source file into its submission/ folder, since BEXIS
      # publishes that file alongside the report. A file whose copy of a sheet
      # given twice was not used is left out, so the package holds only what was
      # used.
      tryCatch(build_submission_bundles(pass_dir,
                                        source_paths = .mdb_used_paths(state),
                                        verbose = TRUE),
               error = function(e) warning(sprintf(
                 "build_submission_bundles: %s (submission/ not built)",
                 conditionMessage(e))))
    }
  }

  .update_state(state, list(
    plot_results   = plot_results,
    plot_dirs      = plot_dirs,
    render_results = render_results,
    review_paths   = review_paths
  ))
}
