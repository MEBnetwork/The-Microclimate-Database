# =============================================================================
# run_pipeline.R
#
# The pure pipeline core. It takes an mdb_config (see config.R), composes the
# six phase functions from phases.R, and returns the state object. The
# submission and every submitter answer come from the config, and the options it
# sets for the run are restored when the run ends. Only process-wide switches
# are read from options and environment variables (for example the BEXIS
# passphrase fallback, the parquet reader and the report workers). So it is safe
# to call from a batch driver, from run_pipeline_from_env(), or from a Shiny
# server, including two runs at the same time. The environment-variable and
# interactive workflow lives in run_from_env.R; the batch driver lives in
# run_batches.R.
#
# Pipeline shape (six phases):
#   phase_load -> phase_clean -> phase_validate -> phase_assemble ->
#   phase_export -> phase_report
# The state object carries every intermediate result forward (state$mc_results,
# state$batch_tr, ...) so a caller can inspect or resume from it.
# =============================================================================

#' Run the MDB pipeline on one submission folder
#'
#' @param config An `mdb_config` object (see [mdb_config()]).
#' @return The pipeline `state` list, invisibly.
#' @export
run_pipeline <- function(config) {
  if (!inherits(config, "mdb_config")) {
    stop("`config` must be an mdb_config object; see mdb_config().", call. = FALSE)
  }

  # Pin the YEAR-validation reference year for the whole run via the option that
  # .mdb_reference_year() (flags.R) reads, so verdicts never shift mid-run.
  old_ry <- getOption("mdb.reference_year")
  options(mdb.reference_year = config$reference_year)
  on.exit(options(mdb.reference_year = old_ry), add = TRUE)
  message(sprintf("Reference year (YEAR-validation upper bound): %d", config$reference_year))

  # A per-run BEXIS passphrase (if supplied via config) is bridged to bexis_key()
  # through the option, scoped to this run.
  if (!is.null(config$bexis_passphrase)) {
    old_pw <- getOption("mebr.bexis_passphrase")
    options(mebr.bexis_passphrase = config$bexis_passphrase)
    on.exit(options(mebr.bexis_passphrase = old_pw), add = TRUE)
  }

  # Submitter-confirmed lat/lon swap (app flow): bridged to phase_clean via the
  # option, scoped to this run so a reused worker never leaks it into later runs.
  old_gs <- getOption("mebr.geo_apply_swap")
  options(mebr.geo_apply_swap = isTRUE(config$geo_apply_swap))
  on.exit(options(mebr.geo_apply_swap = old_gs), add = TRUE)
  old_gc <- getOption("mebr.geo_apply_crs4326")
  options(mebr.geo_apply_crs4326 = isTRUE(config$geo_apply_crs4326))
  on.exit(options(mebr.geo_apply_crs4326 = old_gc), add = TRUE)
  old_gd <- getOption("mebr.geo_apply_decimal_restore")
  options(mebr.geo_apply_decimal_restore = isTRUE(config$geo_apply_decimal_restore))
  on.exit(options(mebr.geo_apply_decimal_restore = old_gd), add = TRUE)
  old_sr <- getOption("mebr.sheet_reclassify")
  options(mebr.sheet_reclassify = config$sheet_reclassify)  # NULL clears
  on.exit(options(mebr.sheet_reclassify = old_sr), add = TRUE)
  # Confirmed sensor-height unit conversions, so detect_height_confirmations
  # knows which unit bands (unit_mm, unit_m) were already applied and does not
  # re-offer them (a converted 15000->1500 becomes a range confirmation, not a
  # second mm suggestion). It ignores all_mm and all_m, the conversions the app
  # uses.
  old_shc <- getOption("mebr.sensor_height_convert")
  options(mebr.sensor_height_convert = config$sensor_height_convert)  # NULL clears
  on.exit(options(mebr.sensor_height_convert = old_shc), add = TRUE)

  # "Review my data as submitted" (app flow): the submitter declined the swap,
  # so the range and country checks are not deferred to the hypothetical
  # post-swap result. Coordinates that are impossible as submitted are reported
  # at face value. The export builds no archive for such a run, so the result is
  # a review report and workbook but no submittable package. The option is
  # scoped like the option above. It is read by .geo_defer_to_post_swap, by the
  # coordinate repairs in clean, which it turns off, and by the export.
  old_ras <- getOption("mebr.geo_review_as_submitted")
  options(mebr.geo_review_as_submitted = isTRUE(config$geo_review_as_submitted))
  on.exit(options(mebr.geo_review_as_submitted = old_ras), add = TRUE)
  # Build the report and workbook without an archive; the data is otherwise
  # built as normal. Only the export reads this option, so it changes nothing a
  # check produces.
  old_ro <- getOption("mebr.review_only")
  options(mebr.review_only = isTRUE(config$review_only))
  on.exit(options(mebr.review_only = old_ro), add = TRUE)

  # Per-run dated output sub-folder (<output>/<tag>) so a re-run never merges
  # into a prior run.
  output_dir <- .dated_output_dir(config$output_dir, config$run_tag)
  if (!dir.exists(output_dir) &&
      !dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)) {
    stop(sprintf(paste0("Cannot create the run output directory:\n  %s\n",
                        "Check permissions or choose a writable output_dir."),
                 output_dir), call. = FALSE)
  }
  message(sprintf("Run output directory: %s", output_dir))

  # Stamp the version first, so a crash mid-run still records which version ran.
  write_run_info_start(output_dir, config$data_dir)

  if (config$validate_only) {
    message("\n", strrep("*", 60))
    message("VALIDATE-ONLY MODE: load -> clean -> validate (no export/report)")
    message(strrep("*", 60))
  }

  t0 <- Sys.time()

  state <- phase_load(config$data_dir, config$file_filter,
                      sheet_copies = config$sheet_copies)
  state <- phase_clean(state, config$columns)
  # Keep the state as clean left it, before the answers are applied below.
  # run_revalidate() resumes from this copy, so a submitter who answers a
  # question and re-checks pays only for validation. Load and clean together are
  # the large majority of a check, and they do not run again. Only a
  # validate-only run keeps the copy, because only that run is ever resumed.
  clean_snapshot <- if (config$validate_only) .mdb_clean_snapshot(state, config) else NULL
  # The sheet removals the submitter confirmed in the app (a redundant duplicate
  # sheet) are applied here, after clean and before validate. The sheet is then
  # gone from detection, every validator, assembly and export, and not merely
  # left out of the BEXIS slots at assembly.
  if (length(config$sheet_drop))
    state <- .apply_sheet_drop(state, config$sheet_drop)
  # If the submitter confirmed that one logger was used in several campaigns,
  # each campaign gets its own identifier here (campaign_split.R), before any
  # validator reads the identifiers. This comes after the sheet removals, so
  # nothing in a dropped sheet is renamed. A logger with measurements on a day
  # that two campaigns share is split only when the submitter also answered what
  # to do with that day (campaign_shared_day).
  if (length(config$campaign_split))
    state <- .apply_campaign_split(state, config$campaign_split, config$campaign_shared_day)
  # Submitter-confirmed sensor-height unit conversions (mm/m -> cm), applied here
  # so the corrected values reach detection, validation, assembly and export.
  if (length(config$sensor_height_convert))
    state <- .apply_sensor_height_convert(state, config$sensor_height_convert)
  # Units the submitter confirmed, written in before the validators read them.
  if (length(config$unit_answers))
    state <- .apply_unit_answers(state, config$unit_answers)
  # The licence the submitter chose, for a LICENCE value MDB does not accept.
  if (length(config$licence_answers))
    state <- .apply_licence_answers(state, config$licence_answers)
  # The height the submitter entered for the sensors that have none. It is
  # always applied after the height conversions above: it is in centimetres
  # already, and if it were written first it would be converted along with the
  # heights in the file.
  if (length(config$height_answer))
    state <- .apply_height_answer(state, config$height_answer)
  # The pairs of sensors with the same measurements that the submitter confirmed
  # are not copies. The duplicate-series check in phase_validate reads them;
  # they are not written into the data.
  state$dup_series_not_copies <- config$dup_series_not_copies
  state <- phase_validate(state, config$columns, output_dir)
  if (!config$validate_only) {
    state <- phase_assemble(state, config$columns)
    state <- phase_export(state, output_dir)
    state <- phase_report(state, config$rmd_path, config$rejection_rmd_path, output_dir,
                          submitter_confirmations = config$submitter_confirmations)
  }
  state$state_after_clean <- clean_snapshot
  # The answers this state was produced under. run_build() refuses to build when
  # the answers in its config differ from these.
  state$run_inputs <- .mdb_resume_inputs(config, state$paths)
  # A check can stop with an error without stopping the run (check_errors.R).
  # The errors from this run are put on state$check_errors_new, and printed here
  # unless this is the app's worker.
  state <- .check_errors_finish_run(state, 0L)

  print_run_summary(state, config$data_dir, output_dir, t0,
                    validate_only = config$validate_only,
                    file_filter = config$file_filter)

  invisible(state)
}


# =============================================================================
# Resuming: what a resumed run is allowed to differ in
# =============================================================================
# Two resumes exist. run_revalidate() re-runs validation on the end-of-clean
# state, so only the answers phase_clean reads have to match. run_build()
# re-runs nothing before assembly, so every answer that shaped the state has to
# match.
#
# Both refuse to resume when something differs. Otherwise, a package or a
# verdict built on a clean that the submitter's latest answer would have changed
# would look entirely normal, and nothing downstream would catch it.

# Every config value that changes what load, clean or validate produce, named as
# a submitter would recognise it. Anything absent from this list is free to
# differ: the output folder, the report templates, the passphrase, and
# submitter_confirmations, which phase_report takes as an argument rather than
# baking into the state.
.MDB_RESUME_LABELS <- c(
  inputs         = "the submitted files",
  columns        = "the column reference",
  reference_year = "the reference year",
  geo_swap       = "the confirmed latitude/longitude swap",
  geo_crs4326    = "the confirmed WGS84 coordinate system",
  geo_restore    = "the confirmed projected-coordinate decimal restore",
  geo_review     = "the review-as-submitted choice",
  sheet_drop     = "the confirmed sheet removals",
  height_convert = "the confirmed sensor-height conversions",
  unit_answers   = "the confirmed units",
  licence_answers = "the chosen licences",
  height_answer  = "the sensor height you entered",
  campaign_split = "the confirmed campaign identifiers",
  campaign_shared_day = "where the measurements of a day shared between two campaigns go",
  # "you confirmed", never "you told us".
  dup_series_not_copies = "the sensors you confirmed are not copies",
  reclassify     = "the confirmed sheet roles",
  sheet_copies   = "the copy you chose of a sheet given twice")

# The subset of answers phase_clean itself reads: the geolocation rewrites at
# its steps 10b to 10d, the schema it canonicalises against (the column
# reference), the reference year its date window uses, and the files. For the
# files, the copy chosen of a sheet given twice decides what is loaded. Every
# other answer is applied after clean has finished (e.g., sheet_drop,
# height_convert) or read inside validation (reclassify), which is why a
# re-check can resume across a change in them.
.MDB_CLEAN_KEYS <- c("inputs", "columns", "reference_year",
                     "geo_swap", "geo_crs4326", "geo_restore", "geo_review",
                     "sheet_copies")

#' @noRd
.mdb_resume_inputs <- function(config, paths = NULL) {
  if (is.null(paths)) paths <- .mdb_input_paths(config$data_dir, config$file_filter)
  rc <- config$sheet_reclassify
  list(
    inputs         = .mdb_input_signature(paths),
    columns        = config$columns,
    reference_year = config$reference_year,
    geo_swap       = isTRUE(config$geo_apply_swap),
    geo_crs4326    = isTRUE(config$geo_apply_crs4326),
    geo_restore    = isTRUE(config$geo_apply_decimal_restore),
    geo_review     = isTRUE(config$geo_review_as_submitted),
    sheet_drop     = sort(as.character(config$sheet_drop %||% character(0))),
    height_convert = sort(as.character(config$sensor_height_convert %||% character(0))),
    unit_answers   = { ua <- config$unit_answers
                       if (!length(ua)) character(0)
                       else sort(stats::setNames(as.character(ua), names(ua))) },
    licence_answers = { la <- config$licence_answers
                        if (!length(la)) character(0)
                        else la[order(names(la))] },
    height_answer  = if (!length(config$height_answer)) numeric(0)
                     else as.numeric(config$height_answer),
    campaign_split = sort(as.character(config$campaign_split %||% character(0))),
    campaign_shared_day = as.character(config$campaign_shared_day %||% character(0)),
    dup_series_not_copies = sort(as.character(config$dup_series_not_copies %||% character(0))),
    # A named vector, so compare it in a fixed order rather than as written.
    reclassify     = if (!length(rc)) character(0)
                     else sort(stats::setNames(as.character(rc), names(rc))),
    sheet_copies   = .sheet_copies_signature(config$sheet_copies)
  )
}

# Stop, naming the answer that changed, when a resume would be built on the
# wrong state. The error has its own class, so a caller that can fall back on a
# full run can catch just this error.
#' @noRd
.mdb_refuse_if_changed <- function(before, config, keys, paths = NULL) {
  now <- .mdb_resume_inputs(config, paths)
  differs <- keys[!vapply(keys, function(k) identical(before[[k]], now[[k]]),
                          logical(1))]
  if (!length(differs)) return(invisible(TRUE))
  why <- if (all(differs %in% c("inputs", "columns")))
    "The state it carries was built from something else"
    else "That answer shaped the state this would resume from"
  stop(structure(
    class = c("mebr_cannot_resume", "error", "condition"),
    list(call = NULL,
         message = paste0(
           "cannot resume: ", paste(.MDB_RESUME_LABELS[differs], collapse = " and "),
           " changed since the check this state came from. ",
           why, ", so re-run run_pipeline()."))))
}

# The resumable end-of-clean state: the state itself, the transformation records
# as they stood at that moment, and the answers clean was run under.
#
# The records matter because phase_clean resets the transformation log at its
# start, and .apply_sheet_drop and .apply_sensor_height_convert add to it. A
# resume skips that reset. Without restoring the saved records, every re-check
# would add its conversions on top of the last one's, and Section 5 of the
# report would gain a duplicate per re-check. explain.R protects the log in the
# same way.
#' @noRd
.mdb_clean_snapshot <- function(state, config) {
  state$transform_records_at_clean <-
    if (is.environment(.transform_env)) .transform_env$records else list()
  state$clean_inputs <- .mdb_resume_inputs(config, state$paths)
  state
}

# A cheap identity for the files a run was built from: their names and sizes, not
# the folder holding them. The app copies the same upload into a fresh run folder
# for every run, so comparing paths would report a difference on every re-check
# and no resume would ever happen.
#' @noRd
.mdb_input_signature <- function(paths) {
  if (!length(paths)) return(character(0))
  sz <- file.size(paths)
  sort(sprintf("%s:%s", basename(paths),
               ifelse(is.na(sz), "?", format(sz, scientific = FALSE))))
}

# Write the units a submitter confirmed in the app into METADATA, before
# validation sees them.
#
# This is applied after clean for the same reason as the height conversion. The
# answer does not change how the file is read or cleaned, only what the
# measurements mean, so a submitter who answers and re-checks does not pay for a
# re-clean.
#
# `answers` is keyed "<MEASUREMENT>|<state>", the grouping
# detect_unit_confirmations() asks in. The state is "blank" (no unit given) or
# "contradiction" (a known unit that does not fit the measurement). The group is
# worked out again here with the same two helpers (.du_key and .du_state)
# instead of being carried over. That way the rows written are exactly the rows
# asked about, even if the submitter fixed some of them in the workbook between
# the question and the answer.
#' @noRd
.apply_unit_answers <- function(state, answers) {
  if (!length(answers)) return(state)
  keep <- !is.na(answers) & nzchar(answers) & !toupper(answers) %in% "UNKNOWN"
  answers <- answers[keep]
  if (!length(answers)) return(state)

  norm <- state$norm
  dl   <- extract_data_list(norm)
  for (id in names(dl)) {
    sheets <- dl[[id]]
    nms <- names(sheets)
    meta_idx <- which(grepl("^metadata$", nms, ignore.case = TRUE))
    if (!length(meta_idx)) next
    sname <- nms[meta_idx[1]]
    md <- sheets[[sname]]
    mi <- find_col(md, "MICROCLIMATE_MEASUREMENT")
    ui <- find_col(md, "UNIT")
    if (is.na(mi)) next
    if (is.na(ui)) { md[["UNIT"]] <- NA_character_; ui <- find_col(md, "UNIT") }

    meas <- .du_key(md[[mi]])
    units <- as.character(md[[ui]])
    changed <- FALSE
    for (k in names(answers)) {
      parts <- strsplit(k, "|", fixed = TRUE)[[1]]
      if (length(parts) != 2L) next
      m <- parts[1]; st <- parts[2]
      allowed <- .MEASUREMENT_UNITS[[m]]
      if (is.null(allowed)) next
      rows <- which(meas == m)
      if (!length(rows)) next
      sel <- rows[vapply(units[rows], .du_state, character(1),
                         allowed = allowed) == st]
      if (!length(sel)) next
      was <- ifelse(is.na(units[sel]) | !nzchar(trimws(units[sel])),
                    "(empty)", units[sel])
      md[[ui]][sel] <- answers[[k]]
      units <- as.character(md[[ui]])
      changed <- TRUE
      record_transformation(id, stage = "unit_answer", kind = "canonicalise",
        sheet = sname, column = "UNIT", n_affected = length(sel),
        original = paste(unique(was), collapse = ", "),
        canonical = answers[[k]],
        note = sprintf(paste0("Set UNIT to '%s' for %d %s sensor(s) where it was ",
                              "%s, confirmed by the submitter in the app."),
                       answers[[k]], length(sel), .du_label(m),
                       if (identical(st, "blank")) "empty"
                       else sprintf("'%s', which cannot measure that quantity",
                                    paste(unique(was), collapse = ", "))))
    }
    if (changed) dl[[id]][[sname]] <- md
  }
  if (inherits(norm, "normalised_data")) norm$data <- dl else norm <- dl
  state$norm <- norm
  state
}

# Write the licence a submitter chose into METADATA, for a LICENCE value MDB
# does not accept (validate_licence.R), before validation sees it.
#
# This is applied after clean for the same reason as the units. The answer
# changes what the cells say, not how the file is read, so a re-check resumes
# from the last clean. `answers` is keyed by the LICENCE value the file gives,
# compared the way validate_licence groups a question (ignoring case and
# surrounding spaces). The key is "(empty)" or "" for the rows that give no
# licence. Each answer is CC-BY, CC0 or C. Only cells that are still not
# accepted are written, so an answer can never overwrite a licence the file
# already gives correctly. A sheet with no LICENCE column gets one.
#' @noRd
.apply_licence_answers <- function(state, answers) {
  if (!length(answers) || is.null(names(answers))) return(state)
  answers <- stats::setNames(.licence_canonical(as.character(answers)), names(answers))
  answers <- answers[!is.na(answers) & answers %in% .LICENCE_ACCEPTED]
  if (!length(answers)) return(state)

  norm <- state$norm
  dl   <- extract_data_list(norm)
  for (id in names(dl)) {
    sheets <- dl[[id]]
    meta_idx <- which(grepl("^metadata$", names(sheets), ignore.case = TRUE))
    if (!length(meta_idx)) next
    sname <- names(sheets)[meta_idx[1]]
    md <- sheets[[sname]]
    if (!is.data.frame(md) || !nrow(md)) next
    li <- find_col(md, .LICENCE_COL)
    if (is.na(li)) { md[[.LICENCE_COL]] <- NA_character_; li <- find_col(md, .LICENCE_COL) }
    changed <- FALSE
    for (i in seq_along(answers)) {
      k <- names(answers)[i]
      vals <- as.character(md[[li]])
      open <- !.licence_accepted(vals)
      blank_q <- is.na(k) ||
        .licence_group_key(k) %in% c("", .licence_group_key(.LICENCE_BLANK_KEY))
      asked <- if (blank_q) .licence_blank(vals)
               else .licence_group_key(vals) == .licence_group_key(k)
      sel <- which(open & asked)
      if (!length(sel)) next
      was <- if (blank_q) "(empty)" else paste(unique(trimws(vals[sel])), collapse = ", ")
      md[[li]] <- as.character(md[[li]])
      md[[li]][sel] <- answers[[i]]
      changed <- TRUE
      record_transformation(id, stage = "licence_answer", kind = "canonicalise",
        sheet = sname, column = .LICENCE_COL, n_affected = length(sel),
        original = was, canonical = answers[[i]],
        note = sprintf(paste0("Set LICENCE to '%s' on %d row(s) where it %s, ",
                              "chosen by the submitter in the app."),
                       answers[[i]], length(sel),
                       if (blank_q) "was empty"
                       else sprintf("read '%s', which MDB does not accept", was)))
    }
    if (changed) dl[[id]][[sname]] <- md
  }
  if (inherits(norm, "normalised_data")) norm$data <- dl else norm <- dl
  state$norm <- norm
  state
}

# Write the sensor height a submitter entered in the app into METADATA, before
# validation sees it. It applies to the sensors whose measurement needs a height
# and that have none (the app's height question, detect_missing_heights in
# detect_height.R). The record of it has the stage "height_answer".
#
# This is applied after clean, like the unit and licence answers, and after any
# height conversion (.apply_sensor_height_convert). The app asks for one number
# in centimetres, the unit of the template's SENSOR_HEIGHT, so the answer must
# never be converted along with the heights in the file. Only the cells the
# question asked about are written, selected with the same helper the question
# uses (.dh_height_gaps). These are an empty height, or one that is not a single
# number (e.g., "from -10 to -20"), which counts as missing and is quoted in the
# record as the text it replaces. A numeric height in the file is never
# overwritten, and neither is the height of a measurement that needs none. A
# sheet with no SENSOR_HEIGHT column gets one. The rows written are kept in
# state$height_answered, so phase_validate can keep them out of the height-unit
# question and the height cards, which are about the heights in the file.
#
# The answer is written only where one height fits, because the question is only
# asked there (detect_missing_heights). Nothing is written when the sensors
# without a height include both a soil type and an air type, or when the height
# is on the wrong side of the surface for any of them (above 0 for soil
# moisture, below 0 for humidity). A warning is raised, and the Critical then
# stands, as it would with no answer.
#' @noRd
.apply_height_answer <- function(state, answer) {
  state$height_answered <- list()
  h <- suppressWarnings(as.numeric(answer))
  if (length(h) != 1L || is.na(h) || !is.finite(h)) return(state)
  norm <- state$norm
  dl   <- extract_data_list(norm)
  for (id in names(dl)) {
    sheets <- dl[[id]]
    meta_idx <- which(grepl("^metadata$", names(sheets), ignore.case = TRUE))
    if (!length(meta_idx)) next
    sname <- names(sheets)[meta_idx[1]]
    md <- sheets[[sname]]
    if (!is.data.frame(md) || !nrow(md)) next
    gaps <- .dh_height_gaps(md)
    sel <- which(gaps$missing)
    if (!length(sel)) next
    gap_meas <- toupper(trimws(as.character(
      md[[find_col(md, "MICROCLIMATE_MEASUREMENT")]][sel])))
    gap_types <- table(gap_meas)
    gap_types <- stats::setNames(as.integer(gap_types), names(gap_types))
    if (identical(.dh_height_side(names(gap_types)), "none") ||
        length(.dh_height_clash(gap_types, h))) {
      warning(sprintf(paste("[%s] the sensor height %s cm was not applied: it does",
                            "not fit every sensor with no height (%s)."),
                      id, .dh_fmt(h), .dh_types_label(gap_types)), call. = FALSE)
      next
    }
    hi <- find_col(md, "SENSOR_HEIGHT")
    no_col <- is.na(hi)
    if (no_col) { md[["SENSOR_HEIGHT"]] <- NA_real_; hi <- find_col(md, "SENSOR_HEIGHT") }
    words <- unique(trimws(as.character(md[[hi]])[gaps$text]))
    # In the column's own type, so a numeric column stays numeric.
    md[[hi]][sel] <- if (is.numeric(md[[hi]]) || is.logical(md[[hi]])) h else .dh_fmt(h)
    meas <- toupper(trimws(as.character(md[[find_col(md, "MICROCLIMATE_MEASUREMENT")]])))
    tab <- table(meas[sel])
    tab <- tab[order(-as.integer(tab), names(tab))]
    quoted <- paste(sprintf("'%s'", words), collapse = ", ")
    record_transformation(id, stage = "height_answer", kind = "coerce_value",
      sheet = sname, column = "SENSOR_HEIGHT", n_affected = length(sel),
      original = if (no_col) "(no column)"
                 else if (!any(gaps$empty)) quoted
                 else if (length(words)) paste("(empty),", quoted)
                 else "(empty)",
      canonical = .dh_fmt(h),
      sample = .format_row_index_sample(sel),
      note = sprintf(paste0("Set SENSOR_HEIGHT to %s cm for %d sensor(s) that had ",
                            "no height (%s), entered by the submitter in the app as ",
                            "the height they all sit at.%s%s"),
                     .dh_fmt(h), length(sel),
                     .dh_types_label(stats::setNames(as.integer(tab), names(tab))),
                     if (length(words))
                       sprintf(paste(" %d of them gave a height that is not a single",
                                     "number (%s); it was replaced."),
                               sum(gaps$text), quoted)
                     else "",
                     if (no_col) " The sheet had no SENSOR_HEIGHT column; it was added."
                     else ""))
    dl[[id]][[sname]] <- md
    state$height_answered[[id]] <- list(sheet = sname, rows = sel)
  }
  if (inherits(norm, "normalised_data")) norm$data <- dl else norm <- dl
  state$norm <- norm
  state
}


# Remove the sheets the submitter confirmed for removal in the app (a duplicate
# of another sheet) from the normalised data, before validation. The sheet is
# dropped from state$norm, so it never reaches detection, the validators,
# assembly or export. Packaging maps sheets to BEXIS slots by name, so a
# duplicate left in would put a malformed sheet in the package. Matching ignores
# case and whitespace in the sheet name; each removal is recorded in the
# transformation log. Nothing happens when no sheet matches.
#' @noRd
.apply_sheet_drop <- function(state, drop_names) {
  if (!length(drop_names)) return(state)
  norm <- state$norm
  dl   <- extract_data_list(norm)
  want <- tolower(trimws(as.character(drop_names)))
  for (id in names(dl)) {
    sheets <- dl[[id]]
    if (!length(sheets)) next
    hit <- tolower(trimws(names(sheets))) %in% want
    if (!any(hit)) next
    for (sh in names(sheets)[hit])
      record_transformation(id, stage = "remove_duplicate_sheet", kind = "drop_sheet",
        sheet = sh, n_affected = 1L,
        note = "Sheet removed by the submitter in the app (a duplicate of another sheet).")
    dl[[id]] <- sheets[!hit]
  }
  if (inherits(norm, "normalised_data")) norm$data <- dl else norm <- dl
  state$norm <- norm
  state
}

# Apply the sensor-height answers the submitter gave in the app: SENSOR_HEIGHT
# values in METADATA are converted to centimetres, or their sign is flipped (the
# cases are explained below). This runs after clean and before validate, so the
# corrected heights reach every validator, assembly and export, and the question
# does not come back on the re-check. The unit_mm and unit_m bands match
# detect_height_confirmations exactly (|h| > 1000 is divided by 10; 0 < |h| < 1
# is multiplied by 100). Each change is recorded in the transformation log.
#' @noRd
.apply_sensor_height_convert <- function(state, cases) {
  # unit_mm and unit_m convert only the heights outside the expected range (the
  # band). The app no longer asks for these; they are kept for callers of the
  # package that convert a band. all_mm and all_m: the submitter answered the
  # question about the unit of all heights with "millimetres" or "metres", so
  # every height is converted. A 2 that means 2 m is not outside the range, so
  # only this case converts it. Of the unit conversions, the app uses only these
  # two. sign_flip: the submitter confirmed that a sensor measuring below ground
  # was recorded with a positive height, so only the sign is wrong. It is not a
  # unit conversion, and it has its own stage in the transformation log.
  cases <- intersect(as.character(cases),
                     c("unit_mm", "unit_m", "all_mm", "all_m", "sign_flip"))
  # When the answer to the unit question (all_mm or all_m) is given, it is the
  # only unit conversion applied, always to the heights as they stand here (as
  # submitted). It covers every height, so a band conversion (unit_mm or unit_m)
  # given with it, or a second answer, is never applied on top of it. Of two
  # answers, the last one given stands. Without it, unit_mm and unit_m may both
  # apply, each to its own band.
  unit_all <- cases[cases %in% c("all_mm", "all_m")]
  if (length(unit_all))
    cases <- c(setdiff(cases, c("unit_mm", "unit_m", "all_mm", "all_m")),
               utils::tail(unit_all, 1L))
  if (!length(cases)) return(state)
  norm <- state$norm
  dl   <- extract_data_list(norm)
  for (id in names(dl)) {
    sheets <- dl[[id]]
    if (!length(sheets)) next
    nms <- names(sheets)
    meta_idx <- which(grepl("^metadata$", nms, ignore.case = TRUE))
    if (!length(meta_idx)) next
    sname <- nms[meta_idx[1]]
    md <- sheets[[sname]]
    h_idx <- find_col(md, "SENSOR_HEIGHT")
    if (is.na(h_idx)) next
    h <- suppressWarnings(as.numeric(md[[h_idx]]))
    convert_band <- function(sel, factor, unit) {
      sel <- sel & !is.na(h)
      if (!any(sel)) return(invisible())
      new <- h[sel] * factor
      md[[h_idx]][sel] <<- new
      record_transformation(id, stage = "sensor_height_convert", kind = "convert_unit",
        sheet = sname, column = "SENSOR_HEIGHT", n_affected = sum(sel),
        note = sprintf(paste0("Converted %d SENSOR_HEIGHT value(s) from %s to cm ",
                              "(confirmed by the submitter in the app): %s."),
                       sum(sel), unit,
                       paste(utils::head(sprintf("%s->%s", h[sel], new), 5L),
                             collapse = ", ")))
    }
    if ("unit_mm" %in% cases) convert_band(abs(h) > .SH_UPPER_CM, 0.1, "millimetres")
    if ("unit_m"  %in% cases) convert_band(abs(h) > 0 & abs(h) < .SH_LOWER_CM, 100, "metres")
    if ("all_mm"  %in% cases) convert_band(rep(TRUE, length(h)), 0.1, "millimetres")
    if ("all_m"   %in% cases) convert_band(rep(TRUE, length(h)), 100, "metres")

    # Sign flip. This deliberately does not negate every height: it selects only
    # the rows whose height has the wrong sign for their own measurement, which
    # is the same test the confirmation card used to raise the question. A
    # sensor at the surface (height 0) is never selected, because 0 is valid on
    # either side, and a row whose measurement has no expected side is left
    # alone. Only the sign changes, not the magnitude.
    if ("sign_flip" %in% cases) {
      m_idx <- find_col(md, "MICROCLIMATE_MEASUREMENT")
      if (!is.na(m_idx)) {
        meas <- as.character(md[[m_idx]])
        # Read the current heights, not the vector captured at the top: a unit
        # conversion may already have rewritten this column in the same Apply,
        # and negating the number from before the conversion would silently undo
        # it. These are also the rows for which clean leaves the shielding open
        # (.mc_wrong_sign_rows), so phase_validate decides their shielding in
        # its step 0b, on the side they are moved to here.
        cur <- suppressWarnings(as.numeric(md[[h_idx]]))
        wrong <- .mc_wrong_sign_rows(meas, cur)
        if (any(wrong)) {
          new <- -cur[wrong]
          md[[h_idx]][wrong] <- new
          record_transformation(id, stage = "sensor_height_sign_flip",
            kind = "flip_sign", sheet = sname, column = "SENSOR_HEIGHT",
            n_affected = sum(wrong),
            note = sprintf(paste0("Flipped the sign of %d SENSOR_HEIGHT value(s) ",
                                  "whose measurement is taken on the other side of ",
                                  "the surface (confirmed by the submitter in the ",
                                  "app; the magnitude is unchanged): %s."),
                           sum(wrong),
                           paste(utils::head(sprintf("%s->%s", cur[wrong], new), 5L),
                                 collapse = ", ")))
        }
      }
    }
    dl[[id]][[sname]] <- md
  }
  if (inherits(norm, "normalised_data")) norm$data <- dl else norm <- dl
  state$norm <- norm
  state
}

#' Build an already-validated submission (resume the pipeline)
#'
#' Runs the build phases (assemble, export, report) on a `state` returned by a
#' validate-only [run_pipeline()], so a check-then-build flow does not re-load,
#' re-clean and re-validate the submission. The output is identical to a full
#' [run_pipeline()] run: phases load/clean/validate produce the same state
#' whether or not `validate_only` was set, so building from that state yields the
#' same assemble/export/report result. Only the build phases emit progress, so a
#' resume genuinely starts at "PHASE: ASSEMBLE".
#'
#' The setup (reference-year pin, per-run passphrase, dated output folder, run-
#' info stamp, summary) mirrors the tail of [run_pipeline()]; the six phase
#' functions are shared, unchanged.
#'
#' A build is only valid if every submitter answer that shaped `state` still
#' holds. `config` is therefore checked against the answers the state was
#' validated under. A different answer is refused with a `mebr_cannot_resume`
#' condition, rather than packaging a submission on the wrong state. What may
#' differ freely is the output folder, the report templates, the passphrase, the
#' review-only switch, and `submitter_confirmations`, which the report takes as
#' an argument rather than reading from the state.
#'
#' @param state A pipeline `state` from `run_pipeline(mdb_config(..., validate_only = TRUE))`
#'   or from [run_revalidate()].
#' @param config The `mdb_config` to build under (columns, output_dir, rmd paths).
#' @return The pipeline `state`, invisibly.
#' @export
run_build <- function(state, config) {
  if (!inherits(config, "mdb_config")) {
    stop("`config` must be an mdb_config object; see mdb_config().", call. = FALSE)
  }
  if (!is.list(state) || is.null(state$run_inputs)) {
    stop("`state` must come from run_pipeline() or run_revalidate(); it carries ",
         "the answers the build has to match.", call. = FALSE)
  }
  .mdb_check_run_inputs(state$run_inputs, config)

  old_ry <- getOption("mdb.reference_year")
  options(mdb.reference_year = config$reference_year)
  on.exit(options(mdb.reference_year = old_ry), add = TRUE)
  if (!is.null(config$bexis_passphrase)) {
    old_pw <- getOption("mebr.bexis_passphrase")
    options(mebr.bexis_passphrase = config$bexis_passphrase)
    on.exit(options(mebr.bexis_passphrase = old_pw), add = TRUE)
  }
  # Two answers are read by the build phases and are not stored in the state.
  # Assembly maps sheets to BEXIS slots through the confirmed roles, and the
  # export builds no submittable archive for a review-as-submitted run.
  # run_pipeline() restores both options when it returns, so a resume that did
  # not set them here would silently package the sheets under their submitted
  # roles instead of the confirmed ones.
  old_sr <- getOption("mebr.sheet_reclassify")
  options(mebr.sheet_reclassify = config$sheet_reclassify)  # NULL clears
  on.exit(options(mebr.sheet_reclassify = old_sr), add = TRUE)
  old_ras <- getOption("mebr.geo_review_as_submitted")
  options(mebr.geo_review_as_submitted = isTRUE(config$geo_review_as_submitted))
  on.exit(options(mebr.geo_review_as_submitted = old_ras), add = TRUE)
  # The report-only switch is read by the build phases too. It is not a resume
  # key. It changes no check result, only whether the export writes an archive,
  # so a report built on the answers the state was checked with resumes like a
  # package build does.
  old_ro <- getOption("mebr.review_only")
  options(mebr.review_only = isTRUE(config$review_only))
  on.exit(options(mebr.review_only = old_ro), add = TRUE)

  output_dir <- .dated_output_dir(config$output_dir, config$run_tag)
  if (!dir.exists(output_dir) &&
      !dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)) {
    stop(sprintf("Cannot create the run output directory:\n  %s", output_dir),
         call. = FALSE)
  }
  message(sprintf("Run output directory: %s", output_dir))
  write_run_info_start(output_dir, config$data_dir)

  t0 <- Sys.time()
  # The errors the state already carries were reported by the check it came from.
  n_errors0 <- length(state$check_errors)
  state <- phase_assemble(state, config$columns)
  state <- phase_export(state, output_dir)
  # The resume path needs the confirmations just as much as the full run: the
  # app takes this path whenever nothing is re-applied, which is the common
  # build.
  state <- phase_report(state, config$rmd_path, config$rejection_rmd_path, output_dir,
                        submitter_confirmations = config$submitter_confirmations)
  state <- .check_errors_finish_run(state, n_errors0)

  print_run_summary(state, config$data_dir, output_dir, t0,
                    validate_only = FALSE, file_filter = config$file_filter)
  invisible(state)
}


#' Re-check a submission after a submitter's answer (resume the pipeline)
#'
#' Runs validation again on the end-of-clean state carried by a validate-only
#' [run_pipeline()], so answering a question and re-checking does not re-read and
#' re-clean the files. Those two phases are the large majority of a check: on one
#' 26 MB submission, load and clean are 89% of the 41 seconds a check takes, so
#' the same re-check costs about 5 seconds here.
#'
#' It is safe because every answer this resume supports takes effect *after*
#' clean has finished. Sheet removals, campaign splits, sensor-height
#' conversions, and the unit, licence and height answers are applied between the
#' two phases, and a confirmed sheet reclassification is read inside validation.
#' The geolocation answers are the exception: they rewrite coordinates inside
#' clean, so a run under different ones needs a different clean and this
#' function refuses it rather than validating stale data. It refuses a different
#' set of input files, or a different copy chosen of a sheet given twice, for
#' the same reason.
#'
#' @param state The `state_after_clean` from a validate-only [run_pipeline()],
#'   or from an earlier [run_revalidate()].
#' @param config The `mdb_config` to re-check under. Its `sheet_drop`,
#'   `campaign_split`, `campaign_shared_day`, `sensor_height_convert`,
#'   `sheet_reclassify`, `unit_answers`, `licence_answers`, `height_answer` and
#'   `dup_series_not_copies` may differ from the run that produced `state`; its
#'   geolocation answers, column reference, reference year, input files and
#'   chosen sheet copies may not.
#' @return The pipeline `state`, invisibly, carrying its own `state_after_clean`
#'   so the next re-check can resume again.
#' @export
run_revalidate <- function(state, config) {
  if (!inherits(config, "mdb_config")) {
    stop("`config` must be an mdb_config object; see mdb_config().", call. = FALSE)
  }
  if (!is.list(state) || is.null(state$clean_inputs)) {
    stop("`state` must be the `state_after_clean` from a validate-only ",
         "run_pipeline() or run_revalidate().", call. = FALSE)
  }
  .mdb_check_clean_inputs(state$clean_inputs, config)

  old_ry <- getOption("mdb.reference_year")
  options(mdb.reference_year = config$reference_year)
  on.exit(options(mdb.reference_year = old_ry), add = TRUE)

  # Only the options phase_validate reads are bridged here. The three
  # geo_apply_* options are deliberately absent: they are read by phase_clean,
  # which this function does not run, and .mdb_check_clean_inputs() has already
  # refused any config whose answers differ from the ones clean ran under.
  old_sr <- getOption("mebr.sheet_reclassify")
  options(mebr.sheet_reclassify = config$sheet_reclassify)  # NULL clears
  on.exit(options(mebr.sheet_reclassify = old_sr), add = TRUE)
  old_shc <- getOption("mebr.sensor_height_convert")
  options(mebr.sensor_height_convert = config$sensor_height_convert)  # NULL clears
  on.exit(options(mebr.sensor_height_convert = old_shc), add = TRUE)
  old_ras <- getOption("mebr.geo_review_as_submitted")
  options(mebr.geo_review_as_submitted = isTRUE(config$geo_review_as_submitted))
  on.exit(options(mebr.geo_review_as_submitted = old_ras), add = TRUE)

  output_dir <- .dated_output_dir(config$output_dir, config$run_tag)
  if (!dir.exists(output_dir) &&
      !dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)) {
    stop(sprintf("Cannot create the run output directory:\n  %s", output_dir),
         call. = FALSE)
  }
  message(sprintf("Run output directory: %s", output_dir))
  write_run_info_start(output_dir, config$data_dir)
  message("\n", strrep("*", 60))
  message("RE-CHECK: validate only (load + clean reused from the last check)")
  message(strrep("*", 60))

  t0 <- Sys.time()
  # The errors the clean state carries were reported by the check it came from.
  n_errors0 <- length(state$check_errors)
  # Rewind the transformation log to where clean left it. The applies below
  # append, and phase_clean's reset is skipped on this path, so a second
  # re-check would otherwise record the same conversion twice.
  if (is.environment(.transform_env))
    .transform_env$records <- state$transform_records_at_clean %||% list()
  snapshot <- state
  if (length(config$sheet_drop))
    state <- .apply_sheet_drop(state, config$sheet_drop)
  # If the submitter confirmed that one logger was used in several campaigns,
  # each campaign gets its own identifier here (campaign_split.R), before any
  # validator reads the identifiers. This comes after the sheet removals, so
  # nothing in a dropped sheet is renamed. A logger with measurements on a day
  # that two campaigns share is split only when the submitter also answered what
  # to do with that day (campaign_shared_day).
  if (length(config$campaign_split))
    state <- .apply_campaign_split(state, config$campaign_split, config$campaign_shared_day)
  if (length(config$sensor_height_convert))
    state <- .apply_sensor_height_convert(state, config$sensor_height_convert)
  if (length(config$unit_answers))
    state <- .apply_unit_answers(state, config$unit_answers)
  if (length(config$licence_answers))
    state <- .apply_licence_answers(state, config$licence_answers)
  # The entered height is applied after the conversions, as in run_pipeline(),
  # so it is never converted.
  if (length(config$height_answer))
    state <- .apply_height_answer(state, config$height_answer)
  state$dup_series_not_copies <- config$dup_series_not_copies
  state <- phase_validate(state, config$columns, output_dir)
  state$state_after_clean <- snapshot
  state$run_inputs <- .mdb_resume_inputs(config, state$paths)
  state <- .check_errors_finish_run(state, n_errors0)

  print_run_summary(state, config$data_dir, output_dir, t0,
                    validate_only = TRUE, file_filter = config$file_filter)
  invisible(state)
}

# The two resume guards, each over the keys its resume actually depends on.
#' @noRd
.mdb_check_clean_inputs <- function(before, config) {
  .mdb_refuse_if_changed(before, config, .MDB_CLEAN_KEYS)
}
#' @noRd
.mdb_check_run_inputs <- function(before, config) {
  .mdb_refuse_if_changed(before, config, names(.MDB_RESUME_LABELS))
}
