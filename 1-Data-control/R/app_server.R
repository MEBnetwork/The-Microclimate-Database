# =============================================================================
# app_server.R
#
# app_server(): the Shiny server for the submission app.
#
# Smart one-button flow, all runs out-of-process in one persistent worker
# (callr::r_session) so the app stays responsive, crashes are isolated, and
# cancel is a clean kill:
#   1. "Check my submission" -> a fast validate_only run. The verdict (PASS, FAIL or REJECTED) appears the moment validation finishes - no waiting through a build just to learn the outcome.
#   2. Next step depends on the verdict:
#        PASS -> "Build submission package" (confirm) runs the build, resuming from the check's state when it can, and yields the package download + the summary views.
#        FAIL -> "Build report and workbook" runs the build on demand and yields the revision files + the summary views.
#
# Each run gets its own directory under a per-session temp dir. Progress is the
# subprocess's own message() stream, written to a log the poller tails; the UI
# renders it as a stage stepper (parsing the "PHASE:" markers), so no engine
# change is needed. The verdict comes from the state the pipeline returns
# (state$verdicts); downloads and views are read from the files the run produced
# (the PASS/FAIL/REJECTED folders). The worker function is self-contained and
# reaches the package's internal helpers through utils::getFromNamespace().
# =============================================================================

#' @noRd
app_server <- function(input, output, session) {
  # All temp for this session lives under one known root (see app_temp.R): the
  # per-session out_dir, and - via worker_tmp, set as the worker's TMPDIR when it
  # spawns below - the worker's scratch too. That keeps an OOM/SIGKILLed worker's
  # files reachable by the boot sweep instead of leaking under an unreachable
  # sibling Rtmp dir. onSessionEnded unlinks out_dir, so worker_tmp goes with it.
  out_dir <- .mebr_session_dir()
  worker_tmp <- file.path(out_dir, "worker")

  max_bytes <- getOption("shiny.maxRequestSize", 100 * 1024^2)
  # The upper bound for validating YEAR values. It can be pinned for
  # reproducibility, so the same file gets the same verdict whatever the date;
  # NULL means the calendar year at run time. Set with
  # mdb_run_app(reference_year=) and passed to every run's mdb_config.
  ref_year <- getOption("mebr.app_reference_year")
  # How many seconds after a check the worker keeps its validated state while
  # the submitter neither builds nor does anything else on the page. After that
  # the state is dropped, so an abandoned session does not hold on to memory.
  # Set with mdb_run_app(resume_idle_minutes=); any interaction restarts the
  # clock (see input$app_active).
  idle_limit_sec <- getOption("mebr.app_resume_idle_min", 30) * 60
  # Safety ceiling on a single run: a check/build that exceeds it is stopped with
  # a clear message + error report, so a hung worker never spins forever. Set via
  # mdb_run_app(max_run_minutes=); Inf disables it.
  max_run_min <- getOption("mebr.app_max_run_min", 45)
  # The "Your file" tab (R/app_your_file.R), on unless mebr.app_your_file is FALSE
  # or MEBR_APP_YOUR_FILE=0. Off: no tab, no card links, nothing computed for it.
  yf_on <- .yf_enabled()
  # The time series plots drawn at the end of every check (R/ts_previews.R), on
  # unless mebr.app_ts_plots_at_check is FALSE or MEBR_APP_TS_PLOTS_AT_CHECK=0. Off:
  # nothing is drawn at a check and the tab shows plots after a build, as it did.
  # Their pictures are kept in this folder for the session (out_dir goes with it).
  plots_on <- .ts_previews_enabled()
  plots_root <- file.path(out_dir, "ts_previews")

  # One persistent worker R session serves this Shiny session. It runs both the
  # check and the build and keeps the validated state in its own memory between
  # them, so the build resumes without ever writing the state to disk (the state
  # of a big dataset can be several GB). The worker is created when first needed
  # and closed when the browser disconnects.
  worker_rs <- NULL
  ensure_worker <- function() {
    if (is.null(worker_rs) || !worker_rs$is_alive()) {
      .app_worker_dispose(worker_rs)   # a worker that died while idle
      # Spawn with the worker's tempdir() steered under worker_tmp, so its scratch
      # (bexis_*, rejection_*, b5a_plots_*, the unencrypted .rds) is reachable for
      # cleanup instead of an orphaned sibling Rtmp dir that leaks on an OOM.
      worker_rs <<- callr::r_session$new(.mebr_worker_options(worker_tmp))
      # The worker's R environment is captured once, right after it starts, so
      # the error report can still include it after a crash (a dead session
      # cannot answer). Only the R version, platform and operating system are
      # kept. A full sessionInfo() would list the exact version of every loaded
      # package and the locale in a file the submitter is asked to email. A bug
      # report does not need that, and it gives away the exact software setup of
      # the server. mebr's own version is reported separately.
      rv$env_info <- tryCatch(
        worker_rs$run(function()
          paste(c(R.version.string,
                  paste0("Platform: ", R.version$platform),
                  paste0("Running under: ", utils::sessionInfo()$running)),
                collapse = "\n")),
        error = function(e) NULL)
      rv$total_mem_bytes <- .app_total_ram()
    }
    worker_rs
  }
  # Drop the retained state but keep the session alive (frees the RAM). Only when
  # the session is idle - never interrupt a running call.
  clear_worker_state <- function() {
    if (!is.null(worker_rs) && worker_rs$is_alive() &&
        identical(worker_rs$get_state(), "idle")) {
      try(worker_rs$run(function() {
        # Both retained states: .mdb_state is what a build resumes from, .mdb_clean
        # what a re-check resumes from. Freeing one and keeping the other would
        # free nothing, since they share their data.
        for (nm in c(".mdb_state", ".mdb_clean"))
          if (exists(nm, envir = globalenv())) rm(list = nm, envir = globalenv())
        invisible(gc())
      }), silent = TRUE)
    }
    rv$state_at <- NULL
  }
  # The quick look at an uploaded file (.app_peek_file reads its sheet names and
  # headers) runs in a short-lived process of its own. Run in this process, a
  # large workbook froze the page for every other visitor for 5 to 7 s and used
  # 2 to 4 GB of this shared process. The size estimate that Check needs
  # (capacity_estimate) is made by the same separate process.
  # With the option mebr.app_async_peek set to FALSE (or MEBR_APP_ASYNC_PEEK=0
  # at launch), both are done in this process instead. The setting is read once,
  # here, like the options above.
  async_peek <- .app_async_peek_enabled()
  # Where a read's own TMPDIR goes: under out_dir, like the worker's, so a killed
  # child's leftovers are reachable. abandon_run leaves this folder alone.
  peek_tmp <- file.path(out_dir, "peek")
  # The state of the quick look at the upload on screen. `job` is the look that
  # is running or waiting for a free place (NULL if none). `peek_result` holds
  # its answer once it is in, with the key of the upload it belongs to.
  # peek_state is an environment, not a variable assigned with <<-, because a
  # testServer() block does not see a rebound local (see helper-app.R).
  peek_state <- new.env(parent = emptyenv())
  peek_state$job <- NULL
  peek_result <- shiny::reactiveVal(NULL)
  # The size estimate Check goes by (capacity_estimate), made by the same process
  # after the headers: list(key, est, budget_gib) for the upload with that key,
  # once the process has ended; `est` is NULL when no estimate came out (it failed
  # or ran over its time). Keyed like the headers, so one for an earlier upload is
  # never used.
  est_result <- shiny::reactiveVal(NULL)
  # Stop the read in flight and delete what it made (safe when there is none).
  peek_drop_job <- function() {
    .app_peek_job_dispose(peek_state$job)
    peek_state$job <- NULL
    invisible(NULL)
  }
  # The reference and the fingerprint of the upload on screen (see
  # run_reference.R), stored with the upload's key so that a new upload gets new
  # ones. The reference identifies the upload: every log line of its quick look,
  # checks, re-checks and builds carries it, so one search in the log for the
  # reference a submitter quotes finds the whole attempt. It is made the first
  # time anything asks for it, which with the separate quick look is when the
  # file arrives.
  # The fingerprint is a hash of the whole file, so it is made by the quick
  # look's own process and handed back (peek_follow_upload). Only with the
  # separate process turned off is it made here, once. This is an environment
  # for the same reason as peek_state.
  upload_ids <- new.env(parent = emptyenv())
  upload_ids$key <- NULL
  upload_ids$ref <- NULL
  upload_ids$fp  <- NULL
  upload_ref <- function() {
    f <- input$file
    if (is.null(f) || !nrow(f)) return(NULL)
    key <- .app_peek_key(f)
    if (!identical(upload_ids$key, key)) {
      upload_ids$key <- key
      upload_ids$ref <- .mdb_new_reference()
      upload_ids$fp  <- NULL
    }
    upload_ids$ref
  }
  upload_fp <- function() {
    if (is.null(upload_ref())) return(NA_character_)
    if (is.null(upload_ids$fp) && !async_peek)
      upload_ids$fp <- .mdb_file_fingerprint(input$file$datapath)
    upload_ids$fp %||% NA_character_
  }

  # The footer promises a submitter's files are deleted when they close the page,
  # so this has to hold however the session got here, a crashed or killed worker
  # included. Three places hold their files: out_dir (the upload copies, the run
  # output and the worker's own scratch), callr's per-call files in this
  # process's temp folder (disposed with the worker), and Shiny's upload folder,
  # which Shiny itself removes when the session ends. A header read still going
  # is stopped the same way (its files are callr's, in this process's temp
  # folder, and its TMPDIR under out_dir).
  session$onSessionEnded(function() {
    shiny::isolate(log_abandoned())   # a run still in flight gets its log line
    peek_drop_job()
    .app_worker_dispose(worker_rs)
    unlink(out_dir, recursive = TRUE, force = TRUE)
  })

  rv <- shiny::reactiveValues(
    proc = NULL, run_dir = NULL, mode = NULL, log_file = NULL, log = character(0), stage_max = 0L,
    verdicts = NULL, flags = NULL,
    # Why a rejected file was rejected (build_rejection_diagnostic's reason
    # codes), so the result can say it plainly. Empty for any other verdict.
    reject_reasons = NULL,
    dl_kind = NULL, dl_dir = NULL, dl_names = NULL, dl_id = NULL,
    # The download as the build zipped it, and its size for the banner. NULL
    # when the build could not zip it, and the button zips on demand instead.
    dl_zip = NULL, dl_bytes = NULL,
    figures_dir = NULL, csv_dir = NULL, review_ts_dir = NULL, copied_ts_dir = NULL,
    # The timeseries plots drawn by the last check (.ts_previews_draw): the
    # folder with the previews of flagged sensors, the pictures of copied pairs,
    # and what could not be drawn. These are kept apart from the four fields
    # above, which belong to a build.
    # The value is replaced by every check (NULL when it drew none). It is
    # cleared by reset_downstream, like the other results of a run, and by a
    # build that re-checks the data itself, and it is rolled back with the rest
    # of a step (.APP_STATE_SNAPSHOT_FIELDS).
    ts_previews = NULL,
    # The submitter opened the section of plots on the copies question's card, so
    # its pictures are sent (until then they are not, and a card is a lighter page).
    dupser_open = FALSE,
    meta_preview = NULL,
    meta_submitted = NULL, geo_transforms = NULL,
    # Whether the location checks ran on the file: list(status, not_run), with
    # the status of .geo_check_status() ("ran", "partial", "error", "none") and
    # the checks that could not be run. Read by the Locations tab.
    geo_check = NULL,
    # Whether the decimal restoration for the "projected coordinates too large
    # to reproject" case (e.g., 5282521,49 read as 528252149) has been applied.
    # "Use the restored coordinates" on the Locations tab only sets it up
    # (decimal_restore_staged); this becomes TRUE when "Apply and re-check"
    # applies it. It stays TRUE so the re-check and the later build restore the
    # decimals the same way. Reset on Check again or a new upload.
    decimal_restore = FALSE,
    # The submitter chose the decimal restoration on the Locations tab but has
    # not applied it yet. It waits to be applied together with any sheet-role
    # corrections in the Review tab's single "Apply and re-check", so the
    # submitter never sits through two re-checks. Cleared once it is applied
    # (decimal_restore is then set).
    decimal_restore_staged = FALSE,
    # Sheet-role mismatch detections for the Sheets tab (mislabel / swap / duplicate
    # / uncertain), and the submitter-confirmed sheet->role corrections they apply.
    sheet_detections = list(),
    sheet_reclassify = NULL,
    # Submitter-confirmed sheet removals (a duplicate dropped in the app, applied on the
    # re-check and the build via mdb_config(sheet_drop=)).
    sheet_drop = NULL,
    # Which copy to use of a sheet that is given twice: the answers to the
    # upload panel's "which copy?" questions, named by question key
    # (.app_copy_questions), each holding the key of the copy picked. These
    # questions are asked before the check, so a check does not clear the
    # answers (reset_downstream leaves them); a new upload does, and its
    # questions have new keys anyway. Every run receives the answers through the
    # upload it runs on (selected_upload), as mdb_config(sheet_copies=).
    sheet_copies = NULL,
    # The coordinate decision: "swapped", "as_submitted", "wgs84", or
    # "confirmed" for the plain tick mark. It is held here, like every other
    # decision, and not only as a Shiny input. Otherwise it would not survive a
    # re-check, would not reach the record of what the submitter confirmed, and
    # the banner's advisory could contradict its own Build button.
    geo_decision = NULL,
    # The answer to the Major findings question in the banner, "as_is" or
    # "correct" (.APP_MAJOR_CHOICES). Held here rather than read off the radio,
    # so it survives a redraw of the banner, rolls back with the other decisions
    # and reaches the record. A check asks it again: the findings may change.
    major_choice = NULL,
    # Submitter-confirmed sensor-height conversions (all_mm / all_m from the unit
    # question, the one route that rescales, sign_flip from a placement card),
    # applied on the re-check and the build via
    # mdb_config(sensor_height_convert=). Each Apply adds to it.
    sensor_height_convert = NULL,
    # Offending values behind each SCHEMA_LEVELS_VIOLATION (sheet, column, submitted),
    # so Findings can show what the submitter entered next to the allowed list.
    levels_info = NULL,
    # Sensor-height detections for the Review tab (sign and range cards). A unit
    # slip gets no card of its own: it is shown as a hint under the unit
    # question (.app_height_unit_hints). Also kept is whether the submission has
    # any sensor height at all, which drives the gate of the mandatory unit
    # question.
    height_detections = list(),
    has_heights = FALSE,
    # Every height the file gives is 0: the unit question is not asked, since
    # no answer could change a value, and the build's record says it was not
    # needed. FALSE when there is no height, or any height other than 0.
    heights_all_zero = FALSE,
    # The unit questions this submission raises (one per group of sensors whose
    # UNIT is blank or cannot measure their declared quantity), and the answers
    # the submitter has given so far. The answers accumulate across steps. An
    # answered group is no longer detected by the next check, so rebuilding the
    # answers from the cards on screen would drop every earlier answer, and the
    # next run would re-open a question the submitter has already settled.
    unit_detections = list(),
    unit_answers = NULL,
    # The licence questions (one per LICENCE value MDB does not accept, an empty
    # licence included) and the licences chosen so far. They accumulate across
    # steps for the same reason as the unit answers. licence_values are the
    # accepted licences the data carries, used for the note on what the licence
    # C (controlled access) means (.licence_c_note).
    licence_detections = list(),
    licence_answers = NULL,
    licence_values = NULL,
    # The DOI question. doi_detection holds the valid DOIs found on the Metadata
    # sheet, with the rows of each. It is a list(dois, columns), empty when
    # there are none. The answer is "no", "yes" or "unsure" (doi_answer) plus,
    # for "yes" with several DOIs, the one picked (doi_which). It changes no
    # cell and has no mdb_config key; a build only prints it in the report's
    # record of what the submitter confirmed.
    # It is held here, like the sensor-height unit, because an Apply re-checks
    # and draws the card again. A step back does not undo it, as it belongs to
    # no applied decision. A new check clears it with every other answer.
    doi_detection = list(),
    doi_answer = NULL,
    doi_which = NULL,
    # The height question (sensors whose measurement needs a height and that
    # have none; detect_missing_heights) and the one height the submitter
    # entered for them, in centimetres. A list of at most one question; once
    # applied the heights are written in before the next check, so the question
    # is no longer detected, and the answer stays here so every later re-check
    # and the build write it again.
    missing_height_detections = list(),
    height_answer = NULL,
    # How many sensors the height answer covers: for the record only, which says
    # "the sensor" for one and "every sensor" for several.
    height_answer_n = NULL,
    # The campaign question (identifiers that are one logger used in several
    # campaigns; detect_campaign_split) and the identifiers the submitter
    # confirmed. One question for all of them; the confirmed identifiers
    # accumulate like the unit answers, since a split identifier is no longer
    # detected on the next check.
    campaign_detections = list(),
    campaign_answers = NULL,
    # Where the measurements of a day that two campaigns share go ("earlier",
    # "later" or "remove"): one answer for the whole file, kept like the
    # identifiers.
    campaign_shared_day = NULL,
    # The pairs of sensors with the same measurements still asked about (one
    # question per pair, TS_DUPLICATE_SERIES), and the pairs the submitter told
    # us are not copies: a named character vector, the pair's key
    # (.dup_pair_key) as names and the two sensors ("A and B") as values, for
    # the record. They accumulate like the campaign answers, since a pair
    # answered is no longer asked about on the next check.
    dup_series_detections = list(),
    dup_series_answers = NULL,
    # Answers on the Review tab that must survive a re-check, held here rather
    # than read off their widgets. "Apply and re-check" redraws the cards, and a
    # redrawn widget comes back empty, so without this the submitter would have
    # to answer again after every Apply.
    # - heights_unit_answer: the sensor-height unit. "cm" and "unsure" change no
    #   data and are kept until the build; "metres" and "mm" are converted by
    #   the next Apply and then cleared.
    # - sheet_acks: sheets the check could not classify that the submitter
    #   ticked to build as named, keyed by .app_sheet_ack_key.
    # - height_picks: the answer on each sensor-height card, "keep" or "fix",
    #   keyed by .app_height_pick_key. A "keep" is kept until the build; a "fix"
    #   is applied by the next Apply and then dropped.
    # - sheet_acks_applied: the ticked sheets that were part of an Apply. Such a
    #   sheet is a decision made, so it is not asked about again
    #   (.app_sheet_acks_settled).
    #
    # Each answer is keyed by what it is about, not by position, so after a
    # re-check it cannot land on another sheet or card. Only sheet_acks_applied
    # is a decision field (.APP_DECISION_FIELDS), so a step back takes it back
    # with its Apply.
    heights_unit_answer = NULL, sheet_acks = character(0), height_picks = NULL,
    sheet_acks_applied = character(0),
    # `height_picks_applied` holds the height cards (same keys as height_picks)
    # that the submitter confirmed as recorded, with a tick mark or by choosing
    # to keep the height on a card that also offers a fix, when an Apply was
    # pressed. That answer counts as a decision made, so the card is not asked
    # again as a live card (.app_height_acks_settled). Like sheet_acks_applied,
    # it is a decision field.
    height_picks_applied = character(0),
    # A small sample of the submission's heights (sensor / measurement / height),
    # computed by the worker (the app-side coords preview carries no height), for
    # the unit question's data table.
    height_sample = NULL,
    # The step-back stack (see .APP_STATE_SNAPSHOT_FIELDS): one entry per applied
    # decision, newest last, so every step of the Review flow can be reversed
    # instantly instead of re-running the pipeline.
    history = list(),
    # What the submitter confirmed, captured at build time (while the answers
    # are still on screen) and shown by the Review tab afterwards. It is the
    # same record that the PDF report's "What you confirmed" section prints.
    confirmations = NULL,
    error = NULL, notice = NULL, build_note = NULL,
    cancelled = FALSE, retry_ok = FALSE, state_at = NULL,
    run_start = NULL, run_secs = NULL,
    # Run clock. run_secs is the elapsed time of the last run only;
    # cumulative_secs is the check and the build added together, which is what
    # the stepper shows. To show the time of each run separately, point the
    # stepper at run_secs instead. stage_starts and run_ends feed the per-stage
    # duration breakdown.
    cumulative_secs = 0, stage_starts = NULL, run_ends = NULL,
    # For the downloadable error report (built only when a run fails).
    # error_died: the worker process itself went away (killed, out of memory,
    # crashed), as opposed to the pipeline stopping on an error. It decides
    # whether the banner may point at the file at all.
    error_id = NULL, env_info = NULL, error_lead = NULL, error_died = FALSE,
    # The reference and the file fingerprint the log lines of the run in flight
    # (or the last run) carry; error_id above is the reference shown to the
    # submitter when that run ends in an error, which is this one.
    run_ref = NULL, run_fp = NULL,
    input_info = NULL, input_roles = NULL, input_sub = NULL,
    # The uploaded files not handed to the run: each holds the copy of a sheet
    # given twice that the submitter chose not to use.
    input_unused = NULL,
    # Memory telemetry: peak worker RSS during a run, and this machine's RAM.
    peak_mem_bytes = NULL, total_mem_bytes = NULL
  )

  # Clear every unit question's radio. Needed in three places - a fresh check, an
  # Apply, and a step back - because the ids are positional and Shiny keeps a
  # removed control's last value, so an unreset radio answers whatever question
  # lands at that index next.
  reset_unit_radios <- function() {
    for (j in seq_along(rv$unit_detections %||% list()))
      shiny::updateRadioButtons(session, sprintf("verify_unit_%d", j),
                                selected = character(0))
  }
  # The licence questions' radios, for the same reason and in the same places.
  reset_licence_radios <- function() {
    for (j in seq_along(rv$licence_detections %||% list()))
      shiny::updateRadioButtons(session, sprintf("verify_licence_%d", j),
                                selected = character(0))
  }
  # The DOI question's two radios (the answer, and the DOI picked under "Yes"), for
  # the same reason: Shiny keeps a removed control's last value, and a new file's
  # question must not start with the last file's answer.
  reset_doi_radios <- function() {
    shiny::updateRadioButtons(session, "verify_doi", selected = character(0))
    shiny::updateRadioButtons(session, "verify_doi_which", selected = character(0))
  }
  # The height question's box and its two-answer radio. One box and one radio
  # rather than one per question, but Shiny keeps their last values all the same,
  # so a height typed for one check, or "I'll add the heights to my file", would
  # answer the next question they are shown beside.
  reset_height_value <- function() {
    shiny::updateTextInput(session, "verify_height_value", value = "")
    shiny::updateRadioButtons(session, "verify_height_choice", selected = character(0))
  }
  # The campaign question's radio, for the same reason.
  reset_campaign_radio <- function() {
    shiny::updateRadioButtons(session, "verify_campaign", selected = character(0))
    shiny::updateRadioButtons(session, "verify_campaign_shared", selected = character(0))
  }
  # The copied-series question's radios, one per pair, for the same reason as
  # the unit radios: the ids are positional.
  reset_dup_series_radios <- function() {
    for (j in seq_along(rv$dup_series_detections %||% list()))
      shiny::updateRadioButtons(session, sprintf("verify_dupser_%d", j),
                                selected = character(0))
  }
  # The same for the sensor-height cards, for the same reason: the confirm box of
  # a card with nothing to fix, and the fix-or-keep choice of one that has.
  reset_height_answers <- function() {
    for (j in seq_along(rv$height_detections %||% list())) {
      shiny::updateCheckboxInput(session, sprintf("verify_hconf_%d", j), value = FALSE)
      shiny::updateRadioButtons(session, sprintf("verify_hpick_%d", j),
                                selected = character(0))
    }
  }

  # Clear the download/figure/table pointers a full run produces (one field list,
  # so a new field can't be forgotten in one of the two callers below).
  reset_downloads <- function() {
    rv$dl_kind <- NULL; rv$dl_dir <- NULL; rv$dl_names <- NULL; rv$dl_id <- NULL
    rv$dl_zip <- NULL; rv$dl_bytes <- NULL
    rv$figures_dir <- NULL; rv$csv_dir <- NULL; rv$build_note <- NULL
    rv$review_ts_dir <- NULL; rv$copied_ts_dir <- NULL
  }

  reset_downstream <- function() {
    rv$verdicts <- NULL; rv$flags <- NULL; rv$mode <- NULL; rv$meta_preview <- NULL
    rv$reject_reasons <- NULL
    rv$meta_submitted <- NULL; rv$geo_transforms <- NULL; rv$check_state <- NULL
    rv$geo_check <- NULL
    # The check's plots are a check's result, not a build's: a Build click
    # clears the build's pointers (reset_downloads) and leaves these. Besides
    # this reset (a new check, a new file or Start over), only a build that ran
    # in full clears them, in the result poller (res$build_full).
    rv$ts_previews <- NULL; rv$dupser_open <- FALSE
    reset_downloads()
    rv$error <- NULL; rv$notice <- NULL; rv$cancelled <- FALSE
    rv$log <- character(0); rv$stage_max <- 0L
    rv$state_at <- NULL; rv$run_start <- NULL; rv$run_secs <- NULL
    # A new check (or upload/abandon) starts a fresh cumulative clock; a build
    # does NOT call this, so its time adds onto the check's.
    rv$cumulative_secs <- 0; rv$stage_starts <- NULL; rv$run_ends <- NULL
    rv$error_id <- NULL; rv$error_lead <- NULL; rv$error_died <- FALSE
    # Clear an earlier geolocation confirmation and choice, so a stale tick mark
    # or a stale Case B selection can never unlock the build for a fresh check
    # (a no-op if the control is not on screen). Shiny keeps an input's last
    # value after its control is removed, so both must be reset explicitly, not
    # just re-rendered.
    shiny::updateCheckboxInput(session, "geo_confirm", value = FALSE)
    shiny::updateRadioButtons(session, "geo_choice", selected = character(0))
    # A fresh check re-reads the raw upload, so any decimal restoration that was
    # confirmed or is waiting to be applied is dropped. The Review tab's "Apply
    # and re-check" sets it again after this, by calling launch_run directly
    # rather than going through here.
    rv$decimal_restore <- FALSE
    rv$decimal_restore_staged <- FALSE
    rv$geo_decision <- NULL
    # And the answer to the Major findings question, for the same reason.
    rv$major_choice <- NULL
    shiny::updateRadioButtons(session, "major_choice", selected = character(0))
    # The confirmed sheet-role corrections and the detections are cleared for
    # the same reason. So are the indexed tick boxes: their ids are positional
    # and Shiny keeps a removed control's last value, so a fresh check would
    # otherwise inherit a tick mark against whatever detection lands at that
    # index (verify_apply does the same reset).
    for (i in seq_along(.app_verify_units(rv$sheet_detections)))
      shiny::updateCheckboxInput(session, sprintf("verify_stage_%d", i), value = FALSE)
    for (j in seq_along(.app_verify_duplicates(rv$sheet_detections)))
      shiny::updateCheckboxInput(session, sprintf("verify_drop_%d", j), value = FALSE)
    for (j in seq_along(.app_verify_uncertain(rv$sheet_detections)))
      shiny::updateCheckboxInput(session, sprintf("verify_ack_%d", j), value = FALSE)
    rv$sheet_reclassify <- NULL
    rv$sheet_drop <- NULL
    rv$sheet_detections <- list()
    rv$levels_info <- NULL
    rv$flag_context <- NULL
    rv$your_file <- NULL
    # Sensor-height card answers (the confirm boxes and the fix-or-keep radios);
    # the unit question's radio is reset further down. Reset the controls
    # explicitly (Shiny retains a removed control's last value).
    reset_height_answers()
    rv$height_detections <- list()
    rv$has_heights <- FALSE
    rv$heights_all_zero <- FALSE
    rv$height_sample <- NULL
    rv$sensor_height_convert <- NULL
    reset_unit_radios()
    rv$unit_detections <- list()
    rv$unit_answers <- NULL
    reset_licence_radios()
    rv$licence_detections <- list()
    rv$licence_answers <- NULL
    rv$licence_values <- NULL
    reset_doi_radios()
    rv$doi_detection <- list()
    rv$doi_answer <- NULL
    rv$doi_which <- NULL
    reset_height_value()
    rv$missing_height_detections <- list()
    rv$height_answer <- NULL
    rv$height_answer_n <- NULL
    reset_campaign_radio()
    rv$campaign_detections <- list()
    rv$campaign_answers <- NULL
    rv$campaign_shared_day <- NULL
    reset_dup_series_radios()
    rv$dup_series_detections <- list()
    rv$dup_series_answers <- NULL
    rv$history <- list()        # a fresh check starts a fresh step-back stack
    rv$confirmations <- NULL    # ... and a fresh record of what was confirmed
    shiny::updateRadioButtons(session, "heights_unit", selected = character(0))
    # ... and none of the answers held for the last file's questions.
    rv$heights_unit_answer <- NULL
    rv$sheet_acks <- character(0)
    rv$sheet_acks_applied <- character(0)
    rv$height_picks_applied <- character(0)
    rv$height_picks <- NULL
    # With the results gone, no newer file is waiting behind them. Cleared here,
    # with the results, rather than when Check is pressed: a check can still stop
    # at the large-submission question, and "Not now" leaves the old results on
    # screen with the new file waiting, so a build must still take the checked one.
    has_staged_file(FALSE)
  }

  # A run dropped before it finished (the page closed, a new file chosen, Start
  # over) still gets its line in the container log, so a user who gives up on
  # a slow or heavy run leaves a trace, with the memory it had reached by then.
  # Called before the worker is disposed; clears rv$proc so a later session end
  # cannot log the same run twice.
  log_abandoned <- function() {
    if (is.null(rv$proc)) return(invisible(NULL))
    .app_log_run(rv$mode, "ABANDONED", reference = rv$run_ref,
                 fingerprint = rv$run_fp, peak_bytes = rv$peak_mem_bytes,
                 est_gib = rv$preflight$est_peak_gib,
                 secs = if (!is.null(rv$run_start))
                   as.numeric(difftime(Sys.time(), rv$run_start, units = "secs")))
    rv$proc <- NULL
    invisible(NULL)
  }

  # Abandon any run still in flight and wipe downstream state - used when a new
  # file is selected, so no stale result from a prior submission lingers or lands
  # in the freshly reset UI. Also releases the worker's retained state.
  abandon_run <- function() {
    log_abandoned()
    # Close the worker either way rather than clearing its state in place: an idle
    # worker holding a multi-GB retained state would otherwise block the UI for
    # seconds on a synchronous rm + gc round-trip, so the dashboard appears to
    # hang before it resets. Killing the process is near-instant and the OS
    # reclaims the memory; the next check spawns a fresh worker.
    .app_worker_dispose(worker_rs)
    worker_rs <<- NULL
    rv$proc <- NULL
    # Delete the output and worker scratch of earlier runs now (the worker is
    # closed, so nothing is using worker_tmp). Otherwise a submitter who swaps
    # files after a big build would keep several GB per abandoned run under
    # out_dir until the session ends. out_dir itself stays, as it is this
    # session's root.
    # The folder of the quick look at the uploaded file stays too: when "Proceed
    # with the new file" is pressed, abandon_run is reached after the look at
    # the new file has started, so that look may be running in it. A look for an
    # outdated upload is stopped, with its folder, by peek_follow_upload, which
    # is the only moment a look becomes outdated.
    kids <- list.files(out_dir, all.files = TRUE, no.. = TRUE, full.names = TRUE)
    try(unlink(kids[basename(kids) != basename(peek_tmp)],
               recursive = TRUE, force = TRUE), silent = TRUE)
    rv$run_dir <- NULL
    # A different submission is a different size, so neither the estimate nor the
    # submitter's "check it anyway" carries over.
    capacity_cache(NULL); capacity_confirmed(FALSE); rv$preflight <- NULL
    reset_downstream()
  }

  # Delete the output of a run that failed, was cancelled or ended because its
  # worker died, and the worker's scratch when the worker is gone. Deleting the
  # run directory is safe only when no download is being served from it, and the
  # scratch only when no live worker is using worker_tmp. That holds after a
  # failed run, a cancel, a detected worker death or a watchdog kill, never
  # after a successful run (the app serves its outputs). A dead worker is
  # replaced on the next run, which recreates worker_tmp.
  reap_dead_run <- function() {
    if (!is.null(rv$run_dir))
      try(unlink(rv$run_dir, recursive = TRUE, force = TRUE), silent = TRUE)
    rv$run_dir <- NULL
    # Wipe the worker scratch only when the worker is gone: a worker that returned
    # an error but survived still has its tempdir() rooted here, and removing it
    # would break its next tempfile(). A dead worker is rebuilt on the next run,
    # which recreates worker_tmp.
    if (is.null(worker_rs) || !worker_rs$is_alive())
      try(unlink(worker_tmp, recursive = TRUE, force = TRUE), silent = TRUE)
  }

  # Record a finished invocation's time: keep it as run_secs (this run), add it to
  # the cumulative check+build clock, and stamp the invocation end so per-stage
  # durations can be closed off.
  finalize_time <- function(elapsed, mode) {
    rv$run_secs <- elapsed
    add <- if (is.null(elapsed) || is.na(elapsed)) 0 else elapsed
    rv$cumulative_secs <- (rv$cumulative_secs %||% 0) + add
    if (!is.null(mode)) {
      ends <- rv$run_ends %||% list()
      ends[[mode]] <- as.numeric(Sys.time())
      rv$run_ends <- ends
    }
  }

  # What the app understood about the current upload: each file's detected role
  # and a shared id guessed from the file names. NULL when nothing is uploaded.
  #
  # The quick look at each uploaded file (.app_peek_file) reads only the
  # headers, but it is slow for a large or many-sheeted file. If an output read
  # detected() during the upload flush while that look ran in this process, the
  # look would run before the "Reading your file" spinner could be painted. A
  # slow file, which needs feedback most, would then freeze with no spinner,
  # while a fast one would show it. The outputs upload_panel, role_warnings and
  # copy_questions, and the observer that records the "which copy?" answers,
  # therefore wait until showing_spinner() clears, by which time the spinner is
  # on screen.
  #
  # By default the quick look runs in a separate process (R/app_peek.R), started
  # by peek_follow_upload below when the file arrives. Until its answer is in,
  # detected() is NULL and showing_spinner() stays TRUE. The same guards,
  # upload_ready and copy_pending, therefore cover the wait, and the Check path
  # (run_check) does not run. With the option mebr.app_async_peek set to FALSE
  # the look is made in this process, which blocks it: the spinner stays as the
  # last render through the read, then the panel replaces it. The Check path
  # then calls detected() directly, on demand, so it is unaffected and fully
  # testable. This is also the path that the testServer() tests use.
  #
  # The submission id guessed from the file names is kept apart as guess_id: it
  # reads no file, so the name field, current_id() and the rename observer can
  # follow a new upload at once, without waiting for the quick look.
  guess_id <- shiny::reactive({
    f <- input$file
    if (is.null(f) || !nrow(f)) return(NULL)
    .app_sanitize_id(.app_guess_submission_id(f$name))
  })
  # TRUE while the current upload's read has not come back (never with the read
  # in this process). Called inside reactives, so it follows input$file and the
  # answer.
  peek_pending <- function() {
    f <- input$file
    async_peek && !is.null(f) && nrow(f) > 0L &&
      !identical(peek_result()$key, .app_peek_key(f))
  }
  # Start the quick look at each new upload and follow it until it has answered.
  # This is the only place where a look starts, is polled and ends:
  #   * A new upload stops the look at the previous one and starts its own. An answer that arrives for an old upload is never used, because answers are keyed by upload.
  #   * A look waits for a free place (by default at most two run in the whole app).
  #   * Every ending publishes an answer, so the spinner is never left on screen. The answer is the file's headers or, when the look failed, crashed or took over two minutes (the default time limit), the answer the panel words as "could not read which sheets".
  #   * After the headers, the same process makes the size estimate that Check needs. That is the work capacity_estimate does in the app's own process when async_peek is off. The headers are published as soon as the process has written them down, and the estimate when the process ends (est_result). Neither waits for the other, and the app's own process makes neither.
  # The look does not change the files it reads, so this observer runs first
  # (priority 100) and the process starts in the flush that carries the file. It
  # polls every 200 ms until the estimate is in.
  if (async_peek) {
    peek_follow_upload <- shiny::observe({
      f <- input$file
      if (is.null(f) || !nrow(f)) { peek_drop_job(); return() }
      key <- .app_peek_key(f)
      job <- peek_state$job
      if (!is.null(job) && !identical(job$key, key)) {
        peek_drop_job(); job <- NULL        # the upload it was reading is gone
      }
      if (is.null(job)) {
        # Read and sized already: nothing to start.
        if (identical(shiny::isolate(peek_result())$key, key)) return()
        # The budget the estimate is judged against is the main process's option,
        # which a child does not inherit: it is handed over.
        job <- .app_peek_job_new(f, peek_tmp, estimate = TRUE,
                                 budget_gib = getOption("mebr.preflight_budget_gib", 32),
                                 ref = upload_ref())
        peek_state$job <- job
      }
      repeat {
        out <- .app_peek_job_step(job)
        if (is.null(out)) { shiny::invalidateLater(200, session); return() }
        # The files' fingerprint, made by the process that read them, is kept for
        # the log lines of this upload's runs.
        if (.mdb_is_fingerprint(out$fp)) upload_ids$fp <- out$fp
        # The headers are published once: with the first event that has them.
        if (!identical(shiny::isolate(peek_result())$key, key))
          peek_result(list(key = key, peeks = out$peeks))
        if (identical(out$event, "done")) break
      }
      peek_state$job <- NULL                 # disposed of by the step
      .app_log_peek(out)
      est_result(list(key = key, est = out$est, budget_gib = job$budget_gib))
    }, priority = 100)
  }
  detected <- shiny::reactive({
    f <- input$file
    if (is.null(f) || !nrow(f)) return(NULL)
    peeks <- if (async_peek) {
      pr <- peek_result()
      # Not read yet, or an answer that belongs to an earlier upload.
      if (is.null(pr) || !identical(pr$key, .app_peek_key(f))) return(NULL)
      pr$peeks
    } else {
      lapply(seq_len(nrow(f)), function(i) .app_peek_file(f$name[i], f$datapath[i]))
    }
    info <- lapply(seq_len(nrow(f)), function(i) {
      pk <- peeks[[i]]
      list(name = f$name[i], multi = pk$multi, complete = pk$complete,
           missing = pk$missing, role = .app_detect_role(pk),
           roles_inside = pk$roles_inside, besides_ts = pk$besides_ts,
           sheets = pk$sheets, sheet_cols = pk$sheet_cols,
           empty_optional = pk$empty_optional)
    })
    list(n = nrow(f), info = info, guess_id = guess_id())
  })

  # The spinner window: for at least 0.6 s after each upload, the outputs that
  # interpret the file deliberately do not read detected(), so the spinner is
  # painted before the quick look at the file (possibly slow) is triggered.
  # The window opens when something first asks about the new file, not when an
  # observer of input$file happens to run. Shiny runs the observers of one flush
  # in no fixed order. If such an observer opened the window, the one that
  # records the "which copy?" answers could read detected() first, while
  # showing_spinner() is still FALSE. The browser would then hear nothing until
  # the look is over (3 to 7 s on a large workbook). Everything that reads
  # detected() therefore asks showing_spinner() first, and the first to ask
  # starts the clock (read_at).
  read_at <- shiny::reactive({
    if (is.null(input$file)) return(NULL)
    Sys.time()
  })
  # TRUE from the moment the browser reports a file was chosen until Shiny has
  # finalised the upload and input$file appears. That span is invisible to the
  # server otherwise, and its tail (progress bar full, filename shown, server
  # still finalising) is the window submitters read as the app hanging.
  # Held as the START TIME rather than a flag, so a chosen file that never
  # arrives (a failed or rejected upload) cannot strand the button on
  # "Receiving your file..." forever - the state simply lapses.
  # What lapses it: the page's stall watcher (app_ui.R: an upload that fails, or
  # whose progress bar does not move for 60 seconds, reports input$upload_failed),
  # not a clock. While that watcher is on ("live", reported in input$upload_watch)
  # the state has no time limit, so a slow transfer that is moving keeps its label
  # for as long as it takes. Where the watcher cannot run (no progress bar to
  # watch) the long safety cap applies from the start, and after the page reports
  # the transfer complete ("done") the file is expected within the shorter
  # finishing time. .app_upload_pending_lapsed() decides.
  upload_started_at <- shiny::reactiveVal(NULL)
  upload_watch <- shiny::reactiveVal(NULL)   # list(gen, state, at) of the last report
  .UPLOAD_PENDING_MAX_SEC <- 2 * 60 * 60      # the safety cap without a watcher
  .UPLOAD_DONE_MAX_SEC <- 15 * 60             # the finishing time after "Upload complete"
  shiny::observeEvent(input$upload_watch, {
    w <- input$upload_watch
    if (!is.list(w) || !isTRUE(w$state %in% c("live", "done"))) return()
    upload_watch(list(gen = w$gen, state = w$state, at = Sys.time()))
  }, ignoreInit = TRUE)
  # What to tell the submitter about an upload that did not happen, shown under the
  # file box (output$upload_issue): a file over the upload limit that the page
  # refused to send (input$upload_refused), or an upload Shiny reported as failed
  # or that stopped moving for 60 seconds (input$upload_failed). NULL = nothing to
  # say. A new attempt, or a file arriving, clears it.
  upload_issue <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$upload_started, {
    upload_started_at(Sys.time())
    upload_issue(NULL)
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$file, {
    upload_started_at(NULL)   # the file is here; the reading state takes over
    upload_issue(NULL)
  })
  # The page never sets the receiving state for a file over the limit: it keeps the
  # file from Shiny and tells the app instead, which says why in the app's existing
  # words for a file that is too big. Whatever upload was already going is left alone.
  shiny::observeEvent(input$upload_refused, {
    upload_issue(.app_refused_message(input$upload_refused, max_bytes) %||%
                   .app_upload_failed_message())
  })
  # A failed or stalled upload: the button goes back and the message shows. A report
  # that comes after the file has arrived (a slow server answered the page late) is
  # not a failure and is ignored.
  shiny::observeEvent(input$upload_failed, {
    if (is.null(upload_started_at())) return()
    upload_started_at(NULL)
    upload_issue(.app_upload_failed_message())
  })
  upload_pending <- shiny::reactive({
    t0 <- upload_started_at()
    if (is.null(t0)) return(FALSE)
    # The watcher's last report counts for this upload only. The page numbers
    # its uploads (input$upload_started) and sends that number with each report.
    # A report about an earlier upload, or one that arrives before this upload's
    # start has been handled, is therefore not taken as this upload's.
    w <- upload_watch()
    mine <- is.list(w) &&
      isTRUE(as.numeric(w$gen) == as.numeric(input$upload_started))
    watch <- if (mine) w$state else "none"
    if (.app_upload_pending_lapsed(watch, t0, if (mine) w$at, Sys.time(),
                                   cap_sec = .UPLOAD_PENDING_MAX_SEC,
                                   done_cap_sec = .UPLOAD_DONE_MAX_SEC)) return(FALSE)
    # A clock only where one decides: a live watcher ends the state through
    # input$upload_failed or the file arriving, with nothing to count down.
    if (!identical(watch, "live")) shiny::invalidateLater(1000)
    TRUE
  })
  showing_spinner <- shiny::reactive({
    t0 <- read_at()
    if (is.null(t0) || is.null(input$file)) return(FALSE)
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) < 0.6) {
      shiny::invalidateLater(200); TRUE
    } else if (peek_pending()) {
      # The file's headers are being read in their own process (or wait for a
      # place to be read in). The answer ends this by changing peek_result().
      TRUE
    } else FALSE
  })

  # A counter, raised with every new upload, that is part of the role dropdown
  # ids (role_<gen>_<i>). A new upload's dropdowns therefore get fresh ids, and
  # the previous upload's role_* inputs are never read again. This is the same
  # guarantee as for the submission name (typed_name is cleared on every new
  # file), here for the several dropdowns a multi-file submission has. In the
  # brief window before the new panel is drawn, input[[role_<gen>_<i>]] is NULL,
  # so current_roles() falls back to the detected role and never uses a stale
  # one.
  upload_gen <- shiny::reactiveVal(0L)

  # Roles to assemble with: the submitter's dropdown choices for THIS upload,
  # falling back to the detected role for any file left untouched (a workbook /
  # single file has no dropdown, so it uses its detected role).
  current_roles <- function() {
    det <- detected()
    if (is.null(det)) return(character(0))
    g <- upload_gen()
    vapply(seq_len(det$n), function(i) {
      r <- input[[paste0("role_", g, "_", i)]]
      if (is.null(r) || !nzchar(r)) det$info[[i]]$role else r
    }, character(1))
  }

  # A sheet given twice (v0.9.97): the "which copy?" questions for the current
  # upload and roles. What each copy holds is read once per upload and kept
  # (the cache is keyed by the file's path, so a new upload reads afresh); only
  # a role that two places of the upload hold is read at all.
  copy_evidence_cache <- new.env(parent = emptyenv())
  copy_evidence <- function(m) {
    k <- paste(m$path, m$kind, m$sheet, m$role, sep = "\r")
    if (!exists(k, envir = copy_evidence_cache, inherits = FALSE))
      assign(k, list(v = .app_copy_evidence(m)), envir = copy_evidence_cache)
    get(k, envir = copy_evidence_cache, inherits = FALSE)$v
  }
  copy_questions <- shiny::reactive({
    det <- detected()
    if (is.null(det) || det$n < 1L) return(list())
    f <- input$file
    members <- .app_copy_members(det$info, f$datapath, current_roles())
    .app_copy_questions(members, copy_evidence, gen = upload_gen())
  })
  # TRUE while a question has no answer: Check waits for it.
  copy_pending <- function() {
    qs <- copy_questions()
    length(qs) > 0L && is.null(.app_copy_plan(qs, rv$sheet_copies, current_id()))
  }
  # The answers as the run's choices, the files not to stage, and the record.
  copy_plan <- function() {
    qs <- copy_questions()
    if (!length(qs)) return(list(entries = list(), unstaged = integer(0), record = list()))
    .app_copy_plan(qs, rv$sheet_copies, current_id())
  }

  # A rename the submitter typed for the current file (captured in the
  # input$submission_id observer). NULL means "use the current file's guess". It
  # is cleared on every new file selection. This prevents a fast Check from
  # inheriting the previous dataset's name because the name field had not yet
  # re-synced to the new guess.
  typed_name <- shiny::reactiveVal(NULL)

  # The submission id to use: the rename the submitter typed, if there is one,
  # otherwise the guess for the current file. It is derived from the current
  # upload through guess_id(), which reads input$file. It never comes from the
  # value left in the name field, so it is correct as soon as the upload is
  # ready, whether or not the name field has re-synced.
  current_id <- function() {
    raw <- typed_name() %||% guess_id()
    .app_sanitize_id(raw %||% "")
  }

  # What a run is made from: the selected files, their roles and the submission
  # id. A check takes the current selection and remembers it. Every other run
  # (an Apply and re-check, the build, a report-only build) continues from the
  # results that check put on screen. After "Keep current results", the
  # selection is a newer file that those results do not belong to, so while a
  # newer file waits behind the results, a run takes the checked files. This
  # prevents a build from packaging the new file under the old file's answers
  # while the screen still describes the old one.
  selected_upload <- function()
    list(files = input$file, roles = current_roles(), id = current_id(),
         # Which copy of a sheet given twice to use: part of what is uploaded,
         # like the roles, so the check and every later run of it agree.
         copies = copy_plan(),
         # The upload's reference and file fingerprint (run_reference.R): they go
         # with the files, so a run that continues from the checked files after
         # "Keep current results" carries the checked file's, not the new one's.
         ref = upload_ref(), fp = upload_fp())
  checked_upload <- shiny::reactiveVal(NULL)
  upload_for_run <- function() {
    newer_waiting <- isTRUE(has_staged_file()) || isTRUE(awaiting_file_confirm())
    if (newer_waiting && !is.null(checked_upload())) checked_upload()
    else selected_upload()
  }

  # Launch a validate-only ("validate") or full ("generate") run in the persistent
  # worker session. The check keeps its validated state in the worker's memory
  # (.mdb_state); the build reuses it in the SAME session, so there is no disk I/O
  # to resume. The worker appends the pipeline's progress messages to a per-run
  # log file itself, so the stepper can tail it live. A check passes the selection
  # as `upload`; any other run continues with the files of the results on screen.
  # `review` builds the report and workbook without a package: on the data
  # exactly as sent, or with `keep_answers` on the data as a package build would
  # see it, every applied answer included (see do_review_build).
  # `unanswered` is, for "Build the report and workbook anyway", the titles of the
  # questions the Review tab showed as open at the click, and `unapplied` the
  # titles of those answered but not applied, for a report built without them
  # (.app_review_open_titles, .app_review_unapplied_titles; both for the record).
  # `anyway` is TRUE for the "anyway" click itself.
  last_run <- NULL
  launch_run <- function(mode, review = FALSE, upload = NULL, keep_answers = FALSE,
                         unanswered = NULL, unapplied = NULL, anyway = FALSE) {
    upload <- upload %||% shiny::isolate(upload_for_run())
    # Kept so that a run that fails to start is retried as the same run (see the
    # result poller). This prevents a retry as launch_run(mode) alone from
    # turning a report-only build into a package build of the data with every
    # answer applied.
    last_run <<- list(mode = mode, review = review, upload = upload,
                      keep_answers = keep_answers, unanswered = unanswered,
                      unapplied = unapplied, anyway = anyway)
    run_dir <- tempfile("run_", tmpdir = out_dir)
    rv$run_dir <- run_dir   # so a worker death mid-run can reap this run's output
    # Uploaded files go in their own input/ subfolder so the pipeline (which
    # reads a whole folder) never sees the run's log or output. One file or
    # several - the engine merges a correctly-named split submission itself.
    data_dir <- file.path(run_dir, "input")
    res_dir  <- file.path(run_dir, "out")
    dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
    dir.create(res_dir,  recursive = TRUE, showWarnings = FALSE)
    # Every upload is written under the confirmed submission id: a single file
    # becomes <id>.<ext> (or <TOKEN>_<id> for a lone role file); a split gets each
    # file's TOKEN_<id> name so the engine merges them into one dataset <id>.
    files <- upload$files
    # The copy of a sheet given twice that the submitter did not pick, when it is
    # a file of its own, is never handed to the run: it is not checked, not
    # copied into the package and not named in the report as raw data. The
    # record says it was not used (.app_copy_record_entries).
    copies <- upload$copies %||% list(entries = list(), unstaged = integer(0),
                                      record = list())
    staged <- setdiff(seq_len(nrow(files)), copies$unstaged)
    .app_assemble_inputs(files$name[staged], files$datapath[staged],
                         upload$roles[staged], upload$id, data_dir)
    # Remember the run's inputs (names/sizes/roles only, never the data) so the
    # error report can describe what was submitted if the run fails.
    rv$input_info  <- data.frame(name = files$name, size = files$size,
                                 stringsAsFactors = FALSE)
    rv$input_unused <- files$name[copies$unstaged]
    rv$input_roles <- upload$roles
    rv$input_sub   <- upload$id
    log_file <- file.path(run_dir, paste0("_", mode, ".log"))
    file.create(log_file)
    rv$mode      <- mode
    rv$review    <- isTRUE(review)   # a review run skips the archive (stepper marks it)
    rv$log_file  <- log_file
    rv$log       <- character(0)
    rv$error     <- NULL
    # And what explained the last error: a build that fails after a watchdog stop
    # must not inherit the watchdog's wording, or a dead worker's.
    rv$error_lead <- NULL; rv$error_died <- FALSE
    rv$cancelled <- FALSE
    rv$run_start <- Sys.time()
    rv$run_secs  <- NULL
    rv$peak_mem_bytes <- NULL
    # What this run's log lines carry, and the worker with it: the upload's
    # reference (a run that has none makes its own) and the files' fingerprint.
    # The reference is also the one the submitter is shown if the run ends in an
    # error, and the one the worker can quote in a text (.mdb_run_reference()).
    rv$run_ref <- upload$ref %||% .mdb_new_reference()
    rv$run_fp  <- upload$fp
    # Whether this build swaps latitude and longitude is the submitter's choice,
    # taken from the geolocation control in the banner (see .app_geo_build_case
    # and .banner_action). It only matters on a build (mode "generate"):
    #   * swap_impossible (Case A): the swapped coordinates are the only buildable outcome, so a confirmed build applies the swap.
    #   * swap_optional (Case B): the swap is applied only if the submitter picked "swapped"; "as submitted" builds the original coordinates (and keeps the country mismatch as an advisory on them).
    #   * mismatch_only and none: there is nothing to swap.
    # When the swap is applied, the build runs in full and swaps during clean,
    # because resuming would keep the unswapped state. A "Review as submitted"
    # build swaps only when the submitter has already confirmed the swap on the
    # Locations tab (.app_geo_as_sent); otherwise it shows the coordinates as
    # submitted (a FAIL with the review report and workbook, and no package that
    # can be submitted). Any other build follows the geolocation choice above.
    #
    # `as_sent` marks that build: a review that keeps no answers. A review with
    # `keep_answers` resolves every decision below as a package build does, and
    # differs from it only in building no archive.
    as_sent <- isTRUE(review) && !isTRUE(keep_answers)
    # Whether the coordinates are reported as sent (.app_geo_as_sent): while a
    # coordinate decision is still open, and never once the submitter has made
    # it.
    geo_as_sent <- .app_geo_as_sent(rv, review, keep_answers)
    # For the Locations tab once this build is done: a report on the coordinates
    # as sent used none of the check's corrections, so "Adjustments we made" is
    # not shown beside it.
    rv$built_geo_as_sent <- identical(mode, "generate") && geo_as_sent
    geo_case <- .app_geo_build_case(rv$flags, resolve_meta())
    # Read from rv (the session's state), like every other decision. Reading
    # input$geo_choice here would make the build use whatever the widget happens
    # to hold after its last re-render, which a re-check has already cleared.
    apply_swap <- !geo_as_sent && identical(mode, "generate") && switch(geo_case,
      swap_impossible = identical(rv$geo_decision, "confirmed"),
      swap_optional   = identical(rv$geo_decision, "swapped"),
      FALSE)
    # The confident "already WGS84" CRS fix: applied only when the submitter picks
    # it on the crs_wgs84 gate (radio value "wgs84"). Sets EPSG to 4326 in clean.
    apply_crs4326 <- !geo_as_sent && identical(mode, "generate") &&
      identical(geo_case, "crs_wgs84") && identical(rv$geo_decision, "wgs84")
    # The "projected coordinates too large to reproject" case: the submitter
    # confirmed the per-row decimal restoration in the Geolocation tab
    # (rv$decimal_restore). Passed to clean, which restores each coordinate's
    # decimal into the declared country's metric band for the declared EPSG and
    # reprojects to WGS84. Applied on BOTH the re-check and the build so the
    # restored coordinates are what the checks pass on and what gets packaged - a
    # build as sent never applies it (it surfaces the coordinates as submitted).
    apply_decimal_restore <- !geo_as_sent && isTRUE(rv$decimal_restore)
    # Submitter-confirmed sheet-role corrections (a named sheet -> role map from the
    # Sheets tab). Applied on both the re-check (so the resolved sheet stops being
    # flagged) and the build (so it is packaged as the confirmed role). A build as
    # sent keeps the structure exactly as submitted.
    sheet_reclassify <- if (!as_sent) rv$sheet_reclassify else NULL
    # Submitter-confirmed sheet removals (a duplicate dropped in the app).
    # Applied on the re-check (so the duplicate stops being detected) and the
    # build (so it is never packaged); never on a build as sent. They are
    # applied after clean, so a re-check resumes from the end-of-clean state and
    # a build with the same removals resumes from the check's state.
    sheet_drop <- if (!as_sent) rv$sheet_drop else NULL
    # Submitter-confirmed sensor-height unit conversions (mm/m -> cm). A data
    # change, so applied on the re-check and the build; never on a build as sent.
    sensor_height_convert <- if (!as_sent) rv$sensor_height_convert else NULL
    # The units the submitter confirmed for their own sensors, as a named vector
    # keyed by the group each question was asked in. Written into METADATA after
    # clean, so it applies to the re-check and to the build alike; never on a
    # build as sent, which describes the submission exactly as it arrived.
    unit_answers <- if (!as_sent) rv$unit_answers else NULL
    # The licences the submitter chose, keyed by the value each question was
    # asked about. Applied after clean like the units; never on a build as sent.
    licence_answers <- if (!as_sent) rv$licence_answers else NULL
    # The height entered for the sensors with none. Applied after clean and
    # after the height conversions, so it is never converted; never on a build
    # as sent.
    height_answer <- if (!as_sent) rv$height_answer else NULL
    # The identifiers confirmed as one logger used in several campaigns: each
    # campaign gets its own identifier after clean. Never on a build as
    # sent.
    campaign_answers <- if (!as_sent) rv$campaign_answers else NULL
    # Where the measurements of a day that two of those campaigns share go
    # ("earlier", "later" or "remove"): one answer for the whole file. Never
    # applied on a build as sent.
    campaign_shared_day <- if (!as_sent) rv$campaign_shared_day else NULL
    # The pairs of sensors with the same measurements the submitter told us are
    # not copies (keys and words, see rv$dup_series_answers). Never on a build
    # as sent, which reports every pair as the Critical it is in the file.
    dup_series_answers <- if (!as_sent) rv$dup_series_answers else NULL
    # What the submitter confirmed, for the PDF report's "What you confirmed"
    # section. It is built from the values resolved just above (so a build as
    # sent, which applies none of them, records none of them as applied) plus
    # the tick marks currently on screen. Only a build uses it: a validate run
    # returns before the report is rendered.
    confirmations <- if (identical(mode, "generate"))
      .app_submitter_confirmations(rv, ans, review = review,
        keep_answers = keep_answers, geo_as_sent = geo_as_sent,
        geo_case = geo_case, apply_swap = apply_swap, apply_crs4326 = apply_crs4326,
        apply_decimal_restore = apply_decimal_restore,
        sheet_reclassify = sheet_reclassify, sheet_drop = sheet_drop,
        sensor_height_convert = sensor_height_convert,
        unit_answers = unit_answers, licence_answers = licence_answers,
        height_answer = height_answer, height_answer_n = if (!as_sent) rv$height_answer_n,
        campaign_split = campaign_answers,
        campaign_shared_day = campaign_shared_day,
        dup_series_not_copies = dup_series_answers,
        # Where the heights unit would have been asked (a pass) but every height
        # is 0, so it was not.
        heights_not_asked = .app_all_pass(rv$verdicts) &&
          isTRUE(rv$heights_all_zero),
        # The copy picked of a sheet given twice: part of the upload, so applied
        # on every build, a build as sent included.
        sheet_copies = copies$record,
        # The answer to the Major findings question, with the count it was asked
        # about (the last check's findings, which the banner counted too).
        major_choice = if (.app_all_pass(rv$verdicts)) rv$major_choice,
        n_major = .app_major_count(rv$flags),
        # The answer to the DOI question, on any verdict: it is asked on a failing
        # file too, and its report carries the block. It changes no cell, so it
        # is only ever the report's (no mdb_config key).
        doi = .app_doi_pick(rv), doi_asked = length(.app_doi_dois(rv)) > 0L,
        unanswered = unanswered, unapplied = unapplied, anyway = anyway) else NULL
    # A check can change the findings the Major findings question is about, so
    # it is asked again after one; this covers a re-check from Apply as well as
    # a new check. The step-back snapshot was taken before this, and keeps it.
    if (identical(mode, "validate")) rv$major_choice <- NULL
    # Add this build's answers to the record kept in rv$confirmations, then hand
    # the whole record to the pipeline. The build only sees the answers still on
    # screen; anything confirmed in an earlier step was logged when that step
    # was applied.
    if (identical(mode, "generate")) {
      log_confirmations(confirmations, build = TRUE)
      confirmations <- rv$confirmations %||% list()
    }
    rs <- ensure_worker()
    rs$call(
      func = function(data_dir, out_dir, mode, log_file, reference_year, apply_swap,
                      apply_crs4326, apply_decimal_restore, sheet_reclassify, sheet_drop,
                      sensor_height_convert, unit_answers, licence_answers,
                      height_answer, campaign_split, campaign_shared_day, dup_series_not_copies,
                      geo_review, review_only,
                      submitter_confirmations, sheet_copies, contact, dev_pkg,
                      load_mebr, yf_on, run_reference = NULL, plots_root = NULL) {
        # The contact address the PDF reports print. The worker is a separate R
        # process that never saw mdb_run_app()'s options, so the address is
        # handed across with every call and set here, before anything is
        # rendered.
        # The option mebr.submitter_app is set too, to mark that this is the
        # app: its PDF reports then describe the download the app gives and
        # speak to the submitter (.mdb_submitter_app, R/config.R).
        options(mebr.contact = contact, mebr.submitter_app = TRUE)
        # The run's reference, for a text made here that names it (.mdb_run_reference,
        # R/run_reference.R); cleared when the call ends, so a later call of the
        # persistent worker never sees the last one's.
        options(mebr.run_reference = run_reference)
        on.exit(options(mebr.run_reference = NULL), add = TRUE)
        # Where this session keeps the check's plots, for a build to take the copied
        # pairs' pictures from (it draws any that are not there); cleared as the
        # reference is. NULL when the plots at the check are off.
        options(mebr.ts_preview_root = plots_root)
        on.exit(options(mebr.ts_preview_root = NULL), add = TRUE)
        # Load the package into this worker process: the installed package or,
        # during development, the source at dev_pkg, so that pipeline edits take
        # effect without a reinstall. dev_pkg comes from MEBR_DEV_PKG, which is
        # read in the main process below, and is empty in production. load_mebr
        # is .app_child_loader() in R/app_peek.R, the one function that also
        # loads the process that reads an upload's headers. The comments there
        # explain why it loads once per process and not for every rs$call.
        load_mebr(dev_pkg)
        # Reach the package's internal helpers explicitly. pkgload::load_all()
        # attaches every object in the package, internals included, so an
        # unqualified .extract_meta_coords() resolves during development.
        # library(mebr) attaches only the exported names, which is what the
        # installed package and the Docker image use, so the same call would
        # fail there with "could not find function".
        #
        # The call sites below are wrapped in tryCatch() and fall back to NULL,
        # so without this the failure would show only as a line in the run log:
        # the Locations tab would lose its map and the banner its
        # coordinate-decision card, with no error shown. getFromNamespace()
        # works under both loading paths, so this one form is correct for
        # development and production alike.
        .extract_meta_coords <- utils::getFromNamespace(".extract_meta_coords", "mebr")
        get_transformations  <- utils::getFromNamespace("get_transformations",  "mebr")
        .app_add_detected_country <- utils::getFromNamespace(".app_add_detected_country", "mebr")
        # Append each pipeline message to the log file (flushes per write), so the
        # app can stream progress; muffle it so it does not fill the call pipe.
        wl <- function(t) cat(t, "\n", file = log_file, append = TRUE, sep = "")
        emit <- function(expr) withCallingHandlers(expr,
          message = function(m) { wl(sub("\n$", "", conditionMessage(m)))
                                  invokeRestart("muffleMessage") })
        # Whether a build checked the data again itself (no state kept, or answers that
        # moved on since the check, so it ran in full): the app then drops the check's
        # plots, which are no longer the ones for the findings the build wrote.
        build_full <- FALSE
        if (identical(mode, "validate")) {
          # The decimal restoration is applied on the check too, not only on the
          # build. The submitter resolves the "too large to reproject" case by
          # confirming it and re-checking, so the restored coordinates must
          # reach clean here for the CRS mismatch to clear. On an ordinary check
          # it is FALSE and changes nothing.
          vcfg <- mdb_config(data_dir, out_dir,
                        validate_only = TRUE, reference_year = reference_year,
                        geo_apply_decimal_restore = apply_decimal_restore,
                        sheet_reclassify = sheet_reclassify, sheet_drop = sheet_drop,
                        sensor_height_convert = sensor_height_convert,
                        unit_answers = unit_answers,
                        licence_answers = licence_answers,
                        height_answer = height_answer,
                        campaign_split = campaign_split,
                        campaign_shared_day = campaign_shared_day,
                        dup_series_not_copies = dup_series_not_copies,
                        sheet_copies = sheet_copies)
          # Re-check from the last check's end-of-clean state where the answers
          # allow it, which is most of the time: reading and cleaning the files is
          # the large majority of a check, and nothing the submitter answers on the
          # Review tab changes either. run_revalidate() refuses the cases that
          # would need a different clean (a confirmed decimal restore, a different
          # upload) rather than validating stale data, and this falls back to the
          # full run when it does. Only that refusal is caught: a validation error
          # must still surface as one.
          prev <- if (exists(".mdb_clean", envir = globalenv()))
                    get(".mdb_clean", envir = globalenv()) else NULL
          state <- emit(
            if (is.null(prev)) run_pipeline(vcfg)
            else tryCatch(run_revalidate(prev, vcfg),
                          mebr_cannot_resume = function(e) {
                            message("Re-check runs in full: ", conditionMessage(e))
                            run_pipeline(vcfg)
                          }))
          assign(".mdb_state", state, envir = globalenv())   # keep in RAM for Build
          # The end-of-clean state for the NEXT re-check. It shares its data with
          # .mdb_state rather than copying it, so holding both costs almost nothing.
          assign(".mdb_clean", state$state_after_clean, envir = globalenv())
        } else {
          cfg <- mdb_config(data_dir, out_dir, validate_only = FALSE,
                            reference_year = reference_year,
                            geo_apply_swap = apply_swap,
                            geo_apply_crs4326 = apply_crs4326,
                            geo_apply_decimal_restore = apply_decimal_restore,
                            sheet_reclassify = sheet_reclassify, sheet_drop = sheet_drop,
                            sensor_height_convert = sensor_height_convert,
                            unit_answers = unit_answers,
                            licence_answers = licence_answers,
                            height_answer = height_answer,
                            campaign_split = campaign_split,
                            campaign_shared_day = campaign_shared_day,
                            dup_series_not_copies = dup_series_not_copies,
                            geo_review_as_submitted = geo_review,
                            review_only = review_only,
                            submitter_confirmations = submitter_confirmations,
                            sheet_copies = sheet_copies)
          # Build on the state the last check produced, which already reflects
          # everything the submitter had answered at that point. Resuming from
          # it prevents anyone who used the Review tab from paying for a whole
          # second run of load, clean and validate before the build begins,
          # which is the majority of the wait. run_build() compares the answers
          # itself and refuses when they changed since that check (a coordinate
          # correction confirmed on the build, or a review-as-submitted build),
          # which is when the full run is genuinely needed.
          prev_state <- if (exists(".mdb_state", envir = globalenv()))
                          get(".mdb_state", envir = globalenv()) else NULL
          state <- emit(
            if (is.null(prev_state)) { build_full <- TRUE; run_pipeline(cfg) }
            else tryCatch(run_build(prev_state, cfg),
                          mebr_cannot_resume = function(e) {
                            message("Build runs in full: ", conditionMessage(e))
                            build_full <<- TRUE
                            run_pipeline(cfg)
                          }))
        }
        fcsv  <- list.files(out_dir, "_FLAGS[.]csv$",
                            recursive = TRUE, full.names = TRUE)
        flags <- if (length(fcsv)) {
          utils::read.csv(fcsv[[1]], stringsAsFactors = FALSE, check.names = FALSE)
        } else {
          data.frame()
        }
        verdicts <- state$verdicts
        id <- if (length(verdicts)) names(verdicts)[1] else NA_character_
        dl_kind <- NA_character_; dl_dir <- NA_character_; dl_names <- character(0)
        dl_zip <- NA_character_; dl_bytes <- NA_real_
        figures_dir <- NA_character_; csv_dir <- NA_character_
        review_ts_dir <- NA_character_; copied_ts_dir <- NA_character_
        if (!identical(mode, "validate")) {
          alldirs <- list.dirs(out_dir, recursive = TRUE, full.names = TRUE)
          for (vd in alldirs[basename(alldirs) %in% c("PASS", "FAIL", "REJECTED")]) {
            hit <- intersect(list.files(vd), names(verdicts))
            if (length(hit)) verdicts[hit] <- basename(vd)
          }
          subs <- alldirs[basename(alldirs) == "submission"]
          # A review-only run on a passing submission still writes its report
          # and workbook under submission/, but builds no archive, so it is not
          # a package. Otherwise it would be offered as one, read "Your
          # submission package is ready" and zip the source file with them.
          if (length(subs) && !isTRUE(geo_review) && !isTRUE(review_only)) {
            dl_kind <- "package"; dl_dir <- subs[[1]]; dl_names <- list.files(dl_dir)
          } else {
            reports <- list.files(out_dir, "(-report|_REJECTED)[.]pdf$",
                                  recursive = TRUE, full.names = TRUE)
            wbs     <- list.files(out_dir, "_for_review[.]xlsx$",
                                  recursive = TRUE, full.names = TRUE)
            files   <- c(reports, wbs)
            if (length(files)) {
              dl_kind <- "revision"; dl_dir <- dirname(files[[1]])
              # The files in that one folder: a passing review run also keeps a
              # copy of each under submission/, and the zip is built from dl_dir.
              dl_names <- unique(basename(files[dirname(files) == dl_dir]))
            }
          }
          # The download itself is zipped here so the banner can state how big
          # the file is that the submitter gets. Summing the sizes of the files
          # would leave out the csv/ folder (a folder has no size of its own),
          # and the timeseries CSV files make up most of a package: e.g., one
          # package showed "about 6.5 MB" for a 15.6 MB download. The zip is
          # written beside out/, so it is not one of the files zipped. If it
          # cannot be made, the button zips on demand instead.
          if (!is.na(dl_kind) && length(dl_names)) {
            dl_zip <- tryCatch(
              utils::getFromNamespace(".app_zip_download", "mebr")(
                dl_dir, dl_names, file.path(dirname(out_dir), "download.zip")),
              error = function(e) {
                wl(paste0("[app] download zip not prepared: ", conditionMessage(e)))
                NA_character_
              })
            if (!is.na(dl_zip) && file.exists(dl_zip)) dl_bytes <- file.size(dl_zip)
            else dl_zip <- NA_character_
          }
          fd <- alldirs[basename(alldirs) == "figures"]; if (length(fd)) figures_dir <- fd[[1]]
          cd <- alldirs[basename(alldirs) == "csv"];     if (length(cd)) csv_dir <- cd[[1]]
          # The review workbook persists a PNG per flagged sensor under
          # figures/review-ts/static/; the Timeseries tab shows exactly these.
          st <- alldirs[basename(alldirs) == "static" &
                        basename(dirname(alldirs)) == "review-ts"]
          if (length(st)) review_ts_dir <- st[[1]]
          # The review workbook also saves a PNG per copied pair of sensors
          # (copied_plots.R) under review-ts/copied/, beside static/. The copied
          # folder beside the static folder above is used. Only when there is no
          # static folder at all is the first copied folder found used instead;
          # a static folder without a copied folder beside it gives none.
          cp <- alldirs[basename(alldirs) == "copied" &
                        basename(dirname(alldirs)) == "review-ts"]
          if (length(st) && dirname(st[[1]]) %in% dirname(cp))
            copied_ts_dir <- file.path(dirname(st[[1]]), "copied")
          else if (!length(st) && length(cp)) copied_ts_dir <- cp[[1]]
        }
        # The Metadata coordinates and identity columns, taken from the
        # validated state, so the Locations tab can show the map, the
        # coordinates and the checks at check time, before a build writes the
        # canonical CSVs. Column names are normalised to the canonical upper
        # case that the app helpers expect. If this fails, the value falls back
        # to NULL so the run carries on, because the verdict and the flags
        # matter more than the map. NULL also silently removes the map and the
        # coordinate-decision card, so the reason is logged. Otherwise, an empty
        # Locations tab would look like a UI bug.
        meta_preview   <- tryCatch(.extract_meta_coords(state$norm$data, id),
                                   error = function(e) {
                                     wl(paste0("[app] meta_preview unavailable: ",
                                               conditionMessage(e)))
                                     NULL
                                   })
        # The country each site's point falls in, for the site table beside the
        # declared country. Only sites that the country match check found
        # outside their declared country get one, from that check's own result
        # on the coordinates as checked (before any swap). Nothing is added when
        # the check did not run.
        meta_preview <- tryCatch(
          .app_add_detected_country(meta_preview,
            if (!is.na(id)) state$geo_results[[id]] else NULL),
          error = function(e) {
            wl(paste0("[app] detected country unavailable: ", conditionMessage(e)))
            meta_preview
          })
        # The coordinates as submitted, from state$norm_orig (the sheets as
        # loaded, with the template's instruction and example rows removed and
        # nothing canonicalised yet), plus the transformations that changed
        # coordinates. The Locations tab can then show a before and after when a
        # repair changed them.
        meta_submitted <- tryCatch(.extract_meta_coords(state$norm_orig, id),
                                   error = function(e) {
                                     wl(paste0("[app] meta_submitted unavailable: ",
                                               conditionMessage(e)))
                                     NULL
                                   })
        geo_transforms <- tryCatch({
          tr <- get_transformations(id)
          if (!is.null(tr) && nrow(tr)) {
            sub <- tr[tr$stage %in% c("repair_coordinates", "normalise_longitude"),
                      c("stage", "n_affected", "original", "canonical", "note"),
                      drop = FALSE]
            if (nrow(sub)) sub else NULL
          }
        }, error = function(e) {
          wl(paste0("[app] geo_transforms unavailable: ", conditionMessage(e)))
          NULL
        })
        # Whether the location checks ran, which of them could not be run, and
        # the status that section 7 of the PDF report uses. This prevents the
        # Locations tab from listing every check as clear for a file whose
        # checks never ran. The state of a resumed build still carries the
        # check's location results.
        geo_check <- tryCatch({
          gcs <- utils::getFromNamespace(".geo_check_status", "mebr")
          gnr <- utils::getFromNamespace(".geo_checks_not_run", "mebr")
          gcn <- utils::getFromNamespace(".geo_country_not_checked", "mebr")
          gon <- utils::getFromNamespace(".geo_outlier_not_checked", "mebr")
          if (!is.na(id))
            list(status = gcs(state$geo_results, id),
                 not_run = gnr(state$geo_results[[id]]),
                 # Why the country match compared no site, or NULL.
                 country_not_checked = gcn(state$geo_results[[id]]),
                 # The outlier check's sentence when it was skipped for too few
                 # places, or NULL.
                 outlier_not_checked = gon(state$geo_results[[id]]))
        }, error = function(e) {
          wl(paste0("[app] geo_check unavailable: ", conditionMessage(e)))
          NULL
        })
        # The sheet-role mismatches detected for this dataset (a mislabelled
        # sheet, a swap, a duplicate or an uncertain case), for the question
        # cards on the Review tab. An empty list when there are none.
        sheet_detections <- tryCatch({
          sd <- state$sheet_role_detections
          if (!is.null(sd) && !is.na(id) && id %in% names(sd)) sd[[id]] else list()
        }, error = function(e) list())
        # Sensor-height confirmations for this dataset (unit slip / sign / range),
        # for the Verify cards. Empty list when none. has_sensor_heights drives
        # the mandatory "heights are in centimetres" confirmation.
        height_detections <- tryCatch({
          hd <- state$height_detections
          if (!is.null(hd) && !is.na(id) && id %in% names(hd)) hd[[id]] else list()
        }, error = function(e) list())
        has_sensor_heights <- tryCatch({
          hs <- state$has_sensor_heights
          isTRUE(!is.null(hs) && !is.na(id) && id %in% names(hs) && isTRUE(hs[[id]]))
        }, error = function(e) FALSE)
        # Every height the file gives is 0, so the unit question was not asked
        # (phase_validate): the record says it was not needed.
        sensor_heights_all_zero <- tryCatch({
          hz <- state$sensor_heights_all_zero
          isTRUE(!is.null(hz) && !is.na(id) && id %in% names(hz) && isTRUE(hz[[id]]))
        }, error = function(e) FALSE)
        # The unit questions this submission raises (a blank UNIT, or one that
        # cannot measure the declared quantity), for the Review cards. Each
        # carries the submitter's own values and our suggested answer. Empty list
        # when nothing needs asking, and empty again once it has been answered -
        # the answer is written into METADATA before validation re-runs.
        unit_detections <- tryCatch({
          ud <- state$unit_detections
          if (!is.null(ud) && !is.na(id) && id %in% names(ud)) ud[[id]] else list()
        }, error = function(e) list())
        # The licence questions, built like the unit questions above: one for
        # each LICENCE value MDB does not accept, empty once answered.
        # licence_values holds the accepted licences in the data (CC-BY, CC0 or
        # C), so the banner can say what C means before anything is sent.
        licence_detections <- tryCatch({
          ld <- state$licence_detections
          if (!is.null(ld) && !is.na(id) && id %in% names(ld)) ld[[id]] else list()
        }, error = function(e) list())
        licence_values <- tryCatch({
          lv <- state$licence_values
          if (!is.null(lv) && !is.na(id) && id %in% names(lv))
            as.character(lv[[id]]) else character(0)
        }, error = function(e) character(0))
        # The DOI question: the valid DOIs in the cleaned Metadata sheet, with
        # their rows (see R/dataset_doi.R). They are read from the state the
        # worker keeps, on every run, because they are a fact of the data and
        # not a finding, so no check has to carry them. NULL when they could not
        # be read; the question then keeps what it had.
        doi_detection <- tryCatch(
          utils::getFromNamespace(".app_doi_detection", "mebr")(state, id),
          error = function(e) {
            wl(paste0("[app] doi_detection unavailable: ", conditionMessage(e)))
            NULL
          })
        # The height question, the same way: the sensors whose measurement needs
        # a height and that have none, empty once the height is entered.
        missing_height_detections <- tryCatch({
          md <- state$missing_height_detections
          if (!is.null(md) && !is.na(id) && id %in% names(md)) md[[id]] else list()
        }, error = function(e) list())
        # The campaign question, built like the ones above: the identifiers that
        # are one logger used in several campaigns, empty once confirmed. The
        # attribute n_repeated counts all the keys (identifier and Sensor_code)
        # that repeat, so the app can tell whether answering the question clears
        # the finding.
        campaign_detections <- tryCatch({
          cd <- state$campaign_detections
          if (!is.null(cd) && !is.na(id) && id %in% names(cd)) cd[[id]] else list()
        }, error = function(e) list())
        # The copied-series question, the same way: the pairs of sensors with the
        # same measurements not yet answered "not a copy".
        dup_series_detections <- tryCatch({
          dd <- state$dup_series_detections
          if (!is.null(dd) && !is.na(id) && id %in% names(dd)) dd[[id]] else list()
        }, error = function(e) list())
        # A small sample of the sensor heights (sensor, measurement and height)
        # from the validated Metadata sheet, for the table shown with the height
        # unit question. The app's coordinates preview has no height column, so
        # the sample is built here in the worker, where the full Metadata sheet
        # is available.
        height_sample <- tryCatch({
          hsf <- utils::getFromNamespace(".app_metadata_height_sample", "mebr")
          if (!is.na(id)) hsf(state, id) else NULL
        }, error = function(e) NULL)
        # The actual out-of-vocabulary values behind each SCHEMA_LEVELS_VIOLATION, so
        # Findings can show "You submitted: ..." next to the allowed list. Recomputed
        # from the run's data + schema (the _FLAGS manifest does not carry them).
        levels_info <- tryCatch({
          lo <- utils::getFromNamespace(".levels_offenders_for", "mebr")
          if (!is.na(id)) lo(state, id) else NULL
        }, error = function(e) NULL)
        # Per-flag context ("what we found") for the Findings tab: the offending
        # unit + range, the invalid email, etc. Gated on a supported code actually
        # firing, so the (cheap, sl/schema-only) gather runs only when it can help.
        flag_context <- tryCatch({
          fc    <- utils::getFromNamespace(".flag_context_for", "mebr")
          codes <- utils::getFromNamespace(".APP_CONTEXT_CODES", "mebr")
          if (!is.na(id) && is.data.frame(flags) && nrow(flags) &&
              "flag_code" %in% names(flags) && any(flags$flag_code %in% codes))
            fc(state, id) else NULL
        }, error = function(e) NULL)
        # The "Your file" tab (R/app_your_file.R) shows the sheets as submitted
        # and the per-row records of the review workbook. It is built from the
        # state the worker keeps, and only when the tab is switched on. If
        # building it fails, the tab is left out and the run carries on.
        your_file <- if (isTRUE(yf_on) && !is.na(id)) tryCatch(
          utils::getFromNamespace(".yf_payload", "mebr")(state, id),
          error = function(e) {
            wl(paste0("[app] your_file unavailable: ", conditionMessage(e)))
            NULL
          }) else NULL
        # A finding whose line could not be built keeps the review workbook's
        # text (see R/your_file_lines.R). These are counted in the run log, so
        # a flag code that falls back on real files is noticed.
        fb <- attr(your_file, "fallbacks")
        if (is.data.frame(fb) && any(fb$fallbacks > 0L)) {
          z <- fb[fb$fallbacks > 0L, , drop = FALSE]
          wl(sprintf("[app] your_file: %d finding line(s) kept the old text (%s)", sum(z$fallbacks),
                     paste(sprintf("%s x%d", z$code, z$fallbacks), collapse = ", ")))
        }
        # The timeseries plots of this check (see R/ts_previews.R), drawn at the
        # end of every check from the state the worker keeps: the plots of the
        # flagged sensors (at 150 dpi) and of the copied pairs. The plots are an
        # extra: if one cannot be drawn, or the whole step fails, only plots are
        # left out and the check is not affected. The main process writes the
        # step's own log line, [mebr-plot], from `ts_plot_stats`.
        ts_drawn <- if (identical(mode, "validate") && !is.null(plots_root) && !is.na(id))
          tryCatch(utils::getFromNamespace(".ts_previews_draw", "mebr")(state, id, plots_root),
                   error = function(e)
                     list(previews = NULL,
                          stats = list(flagged = 0L, copied = 0L, reused = 0L,
                                       failed = NA_integer_, secs = NA_real_, cache = "none",
                                       error = "the plot step could not start")))
        if (!is.null(ts_drawn$stats) && isTRUE(ts_drawn$stats$failed > 0L))
          wl(sprintf("[app] time series plots: %d could not be drawn", ts_drawn$stats$failed))
        # Why a rejected file was rejected, for the result banner: the reason
        # codes of the same diagnostic the rejection report is written from.
        # Empty when it was not rejected; NULL (keep the last ones) when they
        # could not be worked out.
        reject_reasons <- tryCatch({
          if (!is.na(id) && identical(unname(verdicts[id]), "REJECTED")) {
            brd <- utils::getFromNamespace("build_rejection_diagnostic", "mebr")
            edl <- utils::getFromNamespace("extract_data_list", "mebr")
            as.character(brd(edl(state$norm)[[id]], id)$reason_codes)
          } else character(0)
        }, error = function(e) {
          wl(paste0("[app] reject_reasons unavailable: ", conditionMessage(e)))
          NULL
        })
        list(verdicts = verdicts, flags = flags, reject_reasons = reject_reasons,
             dl_kind = dl_kind, dl_dir = dl_dir, dl_names = dl_names, id = id,
             dl_zip = dl_zip, dl_bytes = dl_bytes,
             figures_dir = figures_dir, csv_dir = csv_dir,
             review_ts_dir = review_ts_dir, copied_ts_dir = copied_ts_dir,
             meta_preview = meta_preview,
             meta_submitted = meta_submitted, geo_transforms = geo_transforms,
             geo_check = geo_check,
             sheet_detections = sheet_detections, levels_info = levels_info,
             flag_context = flag_context, your_file = your_file,
             ts_previews = ts_drawn$previews, ts_plot_stats = ts_drawn$stats,
             build_full = build_full,
             height_detections = height_detections,
             has_sensor_heights = has_sensor_heights,
             sensor_heights_all_zero = sensor_heights_all_zero,
             height_sample = height_sample,
             unit_detections = unit_detections,
             licence_detections = licence_detections,
             licence_values = licence_values,
             doi_detection = doi_detection,
             missing_height_detections = missing_height_detections,
             campaign_detections = campaign_detections,
             dup_series_detections = dup_series_detections,
             # The checks of this run that stopped with an error (check_errors.R);
             # the main process writes them to the container log.
             check_errors = if (is.null(state$check_errors_new)) list()
                            else state$check_errors_new)
      },
      args = list(data_dir = data_dir, out_dir = res_dir, mode = mode,
                  log_file = log_file, reference_year = ref_year,
                  apply_swap = apply_swap, apply_crs4326 = apply_crs4326,
                  apply_decimal_restore = apply_decimal_restore,
                  sheet_reclassify = sheet_reclassify, sheet_drop = sheet_drop,
                  sensor_height_convert = sensor_height_convert,
                  unit_answers = unit_answers,
                  licence_answers = licence_answers,
                  height_answer = height_answer,
                  campaign_split = campaign_answers,
                  campaign_shared_day = campaign_shared_day,
                  # Only the pair keys are passed (the pairs answered "not a
                  # copy"); the two sensor names held with each key are for the
                  # record.
                  dup_series_not_copies = names(dup_series_answers),
                  # Whether the coordinates are left as submitted, without
                  # repair (.app_geo_as_sent): in a report that keeps no answers
                  # unless the coordinate decision is made, and in a report that
                  # keeps them only while that decision is open.
                  geo_review = geo_as_sent,
                  review_only = isTRUE(review),
                  submitter_confirmations = confirmations,
                  sheet_copies = if (length(copies$entries)) copies$entries else NULL,
                  contact = .mdb_contact(),
                  # Dev-only: load_all the package source in the worker (read here
                  # in the main process, where the env var is set). Empty in prod.
                  dev_pkg = Sys.getenv("MEBR_DEV_PKG"),
                  load_mebr = .app_child_loader(),
                  yf_on = yf_on,
                  run_reference = rv$run_ref,
                  # Where the check's plots are kept. NULL when plots are
                  # switched off, or when the size estimate said the file may
                  # not fit. Drawing adds little memory (at most 0.4 GB
                  # measured), but a run near its limit should not take even
                  # that.
                  plots_root = if (plots_on && is.null(.app_capacity_note(rv$preflight)))
                    plots_root))
    rv$proc <- TRUE   # a run is in flight (the worker session is busy)
  }

  # ---- upload ---------------------------------------------------------------
  # A newly selected file starts a clean slate. But a finished run is expensive to
  # reproduce (minutes), so when results are already on screen we confirm before
  # discarding them: show a modal and only reset on the submitter's OK. input$file
  # fires only on a successful upload; input$file_changed (a JS change listener on
  # the file input) fires as soon as a file is picked, so a stale result never
  # lingers while it uploads. A file over the upload limit is stopped in the
  # browser before that listener (input$upload_refused): it is refused, not
  # switched to, so the file and results on screen stay as they were.
  awaiting_file_confirm <- shiny::reactiveVal(FALSE)
  # After the submitter chooses "Keep current results", the new file stays
  # selected, but the results on screen, and the Check button hidden once a
  # check is done, belong to the old run. This flag keeps a live Check button
  # available, so the new file can still be checked without starting over. It is
  # cleared together with the results (reset_downstream), which happens once the
  # submitter checks the new file or abandons the old run.
  has_staged_file <- shiny::reactiveVal(FALSE)
  output$has_staged_file <- shiny::reactive(isTRUE(has_staged_file()))
  shiny::outputOptions(output, "has_staged_file", suspendWhenHidden = FALSE)
  .file_reset_modal <- function() shiny::modalDialog(
    title = "Switch to a new file?",
    shiny::p("You selected a new file. Switching clears the results you're ",
             "looking at now, which take a while to reproduce. You'll check the ",
             "new file after."),
    footer = shiny::tagList(
      shiny::actionButton("cancel_new_file", "Keep current results"),
      shiny::actionButton("confirm_new_file", "Proceed with the new file",
                          class = "btn-primary")),
    easyClose = FALSE)
  # Shows the confirmation dialog (once) when results are on screen. It is
  # called from both file signals, so it appears whether the file was picked in
  # the browser's file dialog (input$file_changed) or dragged onto the drop zone
  # (where only input$file fires).
  .maybe_confirm_new_file <- function() {
    if (!is.null(rv$verdicts) && !isTRUE(awaiting_file_confirm())) {
      awaiting_file_confirm(TRUE)          # gate the reset behind the modal
      shiny::showModal(.file_reset_modal())
      TRUE
    } else isTRUE(awaiting_file_confirm())
  }
  shiny::observeEvent(input$file_changed, {
    if (.maybe_confirm_new_file()) return()
    abandon_run(); typed_name(NULL)        # no results to protect - clean slate
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$file, {
    # Fresh role dropdown ids are made in any case, so the old dropdowns are
    # dead. The reset is held while the confirmation dialog is open, because its
    # "Proceed" button does it. The same goes for the "which copy?" answers: a
    # new upload asks its own questions afresh, while the results on screen keep
    # theirs, in the upload they were checked with.
    upload_gen(upload_gen() + 1L)
    rv$sheet_copies <- NULL
    if (.maybe_confirm_new_file()) return()
    abandon_run(); typed_name(NULL)
  })
  shiny::observeEvent(input$confirm_new_file, {
    abandon_run(); typed_name(NULL); upload_gen(upload_gen() + 1L)
    awaiting_file_confirm(FALSE); has_staged_file(FALSE); shiny::removeModal()
  })
  shiny::observeEvent(input$cancel_new_file, {
    awaiting_file_confirm(FALSE); has_staged_file(TRUE); shiny::removeModal()
  })

  output$upload_note <- shiny::renderUI({
    f <- input$file
    total <- sum(f$size %||% numeric(0))
    if (is.null(f) || total <= 0.5 * max_bytes) return(NULL)
    shiny::div(class = "text-warning small",
               sprintf("Large upload (%s); the check may take a while.",
                       .app_fmt_mb(total)))
  })

  # An upload that did not happen (see upload_issue), in the same box as the other
  # upload problems (upload_panel).
  output$upload_issue <- shiny::renderUI({
    msg <- upload_issue()
    if (is.null(msg)) return(NULL)
    shiny::div(class = "alert alert-warning py-2 small mt-1 mb-0", role = "alert", msg)
  })

  # The "What we understood" panel is output$upload_panel (below). Every upload
  # gets a Submission name field, pre-filled from the file name and editable.
  # For one file the panel adds a note; for several files it adds a role
  # dropdown per file, also pre-filled and editable, so the app can combine
  # them.
  #
  # This output is a soft warning that blocks nothing, shown when an assigned
  # role disagrees with the file's detected structure, e.g., a Metadata sheet
  # tagged as a timeseries. It is its own output, so changing a role dropdown
  # does not redraw (and reset) the other dropdowns.
  output$role_warnings <- shiny::renderUI({
    # Wait while the "Reading your file" spinner is showing. When
    # mebr.app_async_peek is off, detected() runs the quick look at the uploaded
    # file (the peek) in this process, which blocks the app before the spinner
    # is painted. This output is drawn again once the spinner clears.
    if (isTRUE(showing_spinner())) return(NULL)
    det <- detected()
    if (is.null(det) || det$n <= 1L) return(NULL)
    roles <- current_roles()
    mismatch <- Filter(Negate(is.null), lapply(seq_len(det$n), function(i)
      .app_role_mismatch_note(det$info[[i]]$name, det$info[[i]]$role, roles[i])))
    overlap  <- .app_container_overlap_notes(det$info, roles)
    notes <- c(mismatch, overlap)
    if (!length(notes)) return(NULL)
    shiny::div(class = "alert alert-warning py-2 small mt-2 mb-0",
      shiny::icon("triangle-exclamation"), " Please double-check:",
      shiny::tags$ul(class = "mb-0 mt-1 ps-3", lapply(notes, shiny::tags$li)))
  })

  # The question for a sheet given twice: "which copy should we use?", asked
  # before the check. No copy is ticked in advance, so the submitter has to
  # choose, and Check waits for the choice (output$upload_ready). This output
  # follows the upload and the roles but not its own radio buttons: the answer
  # is read from rv (the session's state) with isolate(), so picking a copy does
  # not draw the question again. When a role change draws the question again,
  # its held answer is put back on its radio button.
  output$copy_questions <- shiny::renderUI({
    if (isTRUE(showing_spinner())) return(NULL)
    qs <- copy_questions()
    if (!length(qs)) return(NULL)
    held <- shiny::isolate(rv$sheet_copies) %||% list()
    shiny::tagList(lapply(qs, function(q) {
      vals <- vapply(q$options, `[[`, character(1), "value")
      labs <- vapply(q$options, `[[`, character(1), "label")
      sel <- held[[q$key]]
      shiny::div(class = "alert alert-info py-2 small mt-1 mb-2",
        shiny::div(class = "mb-1", q$text),
        shiny::radioButtons(q$input_id, NULL, choiceNames = as.list(labs),
                            choiceValues = as.list(vals),
                            selected = if (!is.null(sel) && sel %in% vals) sel
                                       else character(0)),
        shiny::div(class = "text-muted",
                   "We use only the copy you pick, and your report says which one."))
    }))
  })
  # The answer, the moment it is given, held on rv. Only a value that is one of
  # its own question's copies is taken: a radio's id can be reused by another
  # question after a role change, and Shiny keeps a removed radio's last value.
  shiny::observe({
    # Not while the reading spinner is up: copy_questions() reads detected(), and
    # that peek would run before the browser has been told the file is being read.
    if (isTRUE(showing_spinner())) return()
    qs <- copy_questions()
    if (!length(qs)) return()
    held <- shiny::isolate(rv$sheet_copies) %||% list()
    changed <- FALSE
    for (q in qs) {
      v <- input[[q$input_id]]
      vals <- vapply(q$options, `[[`, character(1), "value")
      if (is.null(v) || !length(v) || !v %in% vals || identical(held[[q$key]], v)) next
      held[[q$key]] <- v
      changed <- TRUE
    }
    if (changed) rv$sheet_copies <- held
  })

  output$upload_panel <- shiny::renderUI({
    if (is.null(input$file)) return(NULL)
    # While the deferred quick look at the file (the peek) runs, the panel stays
    # empty and does not call detected(). "Reading your file..." is shown once,
    # on the blue Check button (app_ui, output$reading), so the panel does not
    # repeat it under the button. The button's states cover every moment the
    # panel's own line did (see output$reading).
    if (isTRUE(showing_spinner())) return(NULL)
    det <- detected()
    if (is.null(det)) return(NULL)
    # An upload blocker (unsupported type / empty / too big) is shown right here
    # instead of a misleading "you can still check it"; no name field yet.
    prob <- .app_upload_problem(input$file, max_bytes)
    if (!is.null(prob)) {
      return(shiny::div(class = "alert alert-warning py-2 small mt-1 mb-0", prob))
    }
    # Its own output (below), so it can lock after a check without this panel
    # drawing again, and a name typed here is never reset by a redraw of it.
    name_field <- shiny::uiOutput("name_field")

    if (det$n == 1) {
      fi <- det$info[[1]]
      note <- if (isTRUE(fi$complete)) {
        # Not "ready" when a sheet is given twice (two timeseries sheets of one
        # workbook): the note asks for the copy to be chosen, and keeps asking
        # after it is chosen, since this panel does not follow the answer. A
        # single file has no role dropdown, so reading the questions here cannot
        # redraw a dropdown.
        shiny::div(class = "alert alert-success py-2 small mt-1",
          shiny::icon("circle-check"),
          if (length(copy_questions()))
            " This file has everything we need. Choose which copy to use below, then check."
          else " This file has everything we need. Ready to check.")
      } else if (isTRUE(fi$multi)) {
        # What the file lacks, by the rules the check rejects on (no longer
        # always "no timeseries": a workbook or parquet without People is told so).
        shiny::div(class = "alert alert-warning py-2 small mt-1",
          .app_missing_parts_note(fi$missing %||% "timeseries"))
      } else if (identical(fi$role, "unknown")) {
        shiny::div(class = "alert alert-secondary py-2 small mt-1",
          "We could not tell what this file is. If it is a submission file, ",
          "please check it against ", .app_template_link(), ".")
      } else {
        shiny::div(class = "alert alert-warning py-2 small mt-1", sprintf(
          paste("This looks like only the %s. If your submission is split across",
                "files, add the others before checking."),
          tolower(.APP_ROLES[[fi$role]]$label)))
      }
      chip <- shiny::div(
        class = "d-flex align-items-center gap-2 border rounded p-2 mb-2 mt-1",
        shiny::icon("file-lines", class = "text-secondary"),
        shiny::div(class = "flex-grow-1", style = "min-width:0;",
          shiny::div(class = "small fw-semibold text-truncate",
                     title = input$file$name[1], input$file$name[1]),
          shiny::div(class = "text-muted", style = "font-size:.72rem;",
                     .app_fmt_bytes(input$file$size[1]))))
      return(shiny::div(chip, note, .app_empty_sheets_note(fi$empty_optional), name_field))
    }
    # Several files: a role control per file, constrained by its structure - a
    # multi-sheet workbook can only be the metadata workbook (shown, not chosen);
    # single tables get the single-role choices (no confusing "workbook" option).
    single_choices <- c(setNames("", "Choose a role..."),
      setNames(names(.APP_ROLES)[-1],
               vapply(.APP_ROLES[-1], `[[`, character(1), "label")))
    rows <- lapply(seq_len(det$n), function(i) {
      fi <- det$info[[i]]
      name_lab <- shiny::div(class = "small fw-semibold text-truncate",
                             title = fi$name, fi$name)
      if (isTRUE(fi$multi)) {
        # An empty sheet that another file of the upload fills is not left out.
        # This is judged from the roles as detected, never from the dropdowns,
        # so choosing a role does not redraw this.
        others <- vapply(det$info[-i], function(o) .APP_ROLES[[o$role]]$token %||% NA_character_,
                         character(1))
        empty <- fi$empty_optional[!toupper(fi$empty_optional) %in% others]
        shiny::div(class = "mb-2", name_lab,
          shiny::div(class = "small text-muted",
                     shiny::icon("book"), " Metadata file (all sheets)"),
          .app_empty_sheets_note(empty, class = "small text-muted"))
      } else {
        sel <- fi$role; if (identical(sel, "unknown")) sel <- ""
        shiny::div(class = "mb-2", name_lab,
          shiny::selectInput(paste0("role_", upload_gen(), "_", i), NULL,
                             choices = single_choices, selected = sel,
                             width = "100%"))
      }
    })
    # A timeseries workbook with another sheet that has content cannot join a
    # split that also has another multi-sheet file (the Check refuses it,
    # run_check); say so here, naming the sheet. Depends on the upload only,
    # never on a role dropdown in this panel.
    sheets_note <- .app_split_sheets_problem(det$info)
    shiny::div(class = "border rounded p-2 mb-2 mt-1",
      shiny::div(class = "small text-muted mb-2",
        "Several files. We guessed what each one is; please confirm, then give ",
        "the submission a name."),
      rows,
      if (!is.null(sheets_note))
        shiny::div(class = "alert alert-warning py-2 small mt-1 mb-2", sheets_note),
      name_field)
  })

  # The submission name, locked once a check has used it: an open box after the
  # check read as something still to fill in. "Change the name" opens it again;
  # a new name is used from the next check or build. Locked again by each
  # result, which then carries the name it used.
  name_unlocked <- shiny::reactiveVal(FALSE)
  shiny::observeEvent(rv$verdicts, name_unlocked(FALSE), ignoreNULL = FALSE)
  shiny::observeEvent(input$name_change, name_unlocked(TRUE))
  output$name_field <- shiny::renderUI({
    # The name comes from the file names alone (guess_id), not from detected(): on
    # a second upload this field is still bound and follows the new file, and
    # reading the new file's headers here would come before the reading spinner.
    gid <- guess_id()
    if (is.null(gid)) return(NULL)
    checked <- length(rv$verdicts) > 0 && !isTRUE(has_staged_file())
    help <- "Used to name your report and package files."
    if (checked && !isTRUE(name_unlocked()))
      return(shiny::div(class = "mb-2",
        shiny::tags$label(class = "form-label", `for` = "submission_name_locked",
                          "Submission name"),
        shiny::tags$input(id = "submission_name_locked", type = "text",
                          class = "form-control", value = current_id(), readonly = NA),
        shiny::div(class = "small text-muted mt-1", paste0(help, " "),
                   shiny::actionLink("name_change", "Change the name"))))
    # A new upload starts from its file's guess, as before; a box opened again
    # after a check, from the name in use. Isolated, so a keystroke never redraws it.
    shiny::tagList(
      shiny::textInput("submission_id", "Submission name",
        value = if (checked) shiny::isolate(current_id()) else gid,
        placeholder = "e.g. JohnDoe"),
      shiny::div(class = "small text-muted mt-n2 mb-2",
        if (checked) paste(help, "A new name is used the next time you check or build.")
        else help))
  })

  # ---- capacity ---------------------------------------------------------------
  # A submission that is too big for the server does not fail fast: it fills the
  # memory cap, makes no progress for most of an hour and is then killed. The
  # run-time watchdog cannot help, because it is starved along with everything
  # else. So the size is estimated before the run, when the submitter asks for
  # the check.
  #
  # Estimating the size is cheap for most files: reading a parquet footer takes
  # 0.01 s and a typical xlsx about 1.4 s. Only a very large file (117 MB) took
  # about 17 s. That slow case is exactly the one worth measuring, and its check
  # takes minutes anyway. The estimate is cached per upload, so a re-check does
  # not pay for it twice.
  capacity_cache     <- shiny::reactiveVal(NULL)   # list(key, value)
  capacity_confirmed <- shiny::reactiveVal(FALSE)

  # This makes the size estimate as it always was, and is used only when the
  # option `mebr.app_async_peek` is FALSE. With the estimate made in the
  # upload's own process (async_peek, the default; see app_peek.R), this is not
  # run: the number comes from est_result, and a Check pressed before it is in
  # waits for it (est_wait_open, below) and never reaches this code.
  capacity_estimate <- function() {
    f <- input$file
    if (is.null(f) || !nrow(f)) return(NULL)
    key <- paste(f$datapath, f$size, collapse = "|")
    cc  <- capacity_cache()
    if (!is.null(cc) && identical(cc$key, key)) return(cc$value)
    n <- nrow(f)
    est <- shiny::withProgress(
      message = "Working out the size of your submission", value = 0, {
        lapply(seq_len(n), function(i) {
          on.exit(shiny::incProgress(1 / n), add = TRUE)
          # `name` carries the real extension: an upload is stored under a
          # temporary path that need not keep it, and the format decides which
          # reader is used. Never let a sizing failure stop a submission.
          tryCatch(mdb_preflight_estimate(f$datapath[i], name = f$name[i]),
                   error = function(e) NULL)
        })
      })
    val <- .app_capacity_worst(est)
    capacity_cache(list(key = key, value = val))
    val
  }

  # Returns the size estimate of the upload on screen once its process has made
  # it, and NULL until then. It is the same number capacity_estimate gives (the
  # worst case over the files, against the budget now), wrapped as list(value =
  # <that number or NULL>). Only used with async_peek.
  est_ready <- function() {
    f <- input$file
    er <- est_result()
    if (is.null(f) || !nrow(f) || is.null(er) || !identical(er$key, .app_peek_key(f)))
      return(NULL)
    list(value = .app_peek_capacity(er$est, er$budget_gib))
  }
  # When Check is pressed before the estimate is in, the app waits. It shows the
  # same message that the estimate shows when it is made here ("Working out the
  # size of your submission"), without a progress bar, because there is no
  # telling how long the wait takes. The key identifies the upload the press was
  # made for. When the estimate arrives, the check goes on from the start,
  # passing every gate again, so an answer given in the meantime counts. If the
  # upload changes first, the press is dropped, because it was not made for the
  # new file. A second press while waiting changes nothing.
  est_wait <- new.env(parent = emptyenv())
  est_wait$progress <- NULL
  check_waiting <- shiny::reactiveVal(NULL)
  est_wait_close <- function() {
    if (!is.null(est_wait$progress)) try(est_wait$progress$close(), silent = TRUE)
    est_wait$progress <- NULL
    check_waiting(NULL)
  }
  est_wait_open <- function(key) {
    if (!is.null(shiny::isolate(check_waiting()))) return(invisible(NULL))
    est_wait$progress <- shiny::Progress$new(session, min = 0, max = 1)
    est_wait$progress$set(message = "Working out the size of your submission")
    check_waiting(key)
    invisible(NULL)
  }
  if (async_peek) {
    shiny::observe({
      key <- check_waiting()
      if (is.null(key)) return()
      f <- input$file
      if (is.null(f) || !nrow(f) || !identical(.app_peek_key(f), key)) {
        est_wait_close(); return()
      }
      if (is.null(est_ready())) return()
      est_wait_close()
      shiny::isolate(run_check())
    })
  }

  # Big-submission confirmation. Not a refusal: "beyond measured" means the
  # estimator has nothing comparable to reason from, not that the run will fail,
  # and refusing on it would turn away submissions that run perfectly well.
  shiny::observeEvent(input$confirm_large_run, {
    capacity_confirmed(TRUE)
    shiny::removeModal()
    run_check()
  })
  shiny::observeEvent(input$cancel_large_run, shiny::removeModal())

  # ---- run controls ---------------------------------------------------------
  # Validate the upload (fast, validate-only). Bound to both the static "Check"
  # button and the split's "Re-check", so the logic lives in one place.
  run_check <- function() {
    shiny::req(input$file)
    if (!is.null(rv$proc)) return()          # a run is already in flight
    # The file's headers are not back yet (their own process is reading them):
    # Check is not offered until they are (upload_ready), so this is a click on
    # its way from before the file changed. Nothing reads the file in this
    # process to answer it.
    if (peek_pending()) return()
    problem <- .app_upload_problem(input$file, max_bytes)
    if (!is.null(problem)) { reset_downstream(); rv$notice <- problem; return() }
    # Every submission needs a valid name (single or split). Use the same robust
    # source as current_id() (a rename if any, else the current file's guess), never
    # the possibly-stale field value.
    id_raw <- (typed_name() %||% guess_id()) %||% ""
    np <- .app_name_problem(.app_sanitize_id(id_raw), id_raw)
    if (!is.null(np)) {
      reset_downstream(); rv$notice <- np
      session$sendCustomMessage("mark_name", TRUE); return()
    }
    # A sheet given twice needs its copy chosen first (Check is held back until
    # then; this covers a click already on its way).
    if (copy_pending()) {
      reset_downstream()
      rv$notice <- paste("Your upload gives one sheet twice. Choose which copy to use,",
                         "below your files, then check again.")
      return()
    }
    # An upload of several files also needs a role for every file, no role used
    # twice (.app_roles_problem) and at most one workbook; a timeseries workbook
    # with another sheet that has content is refused first, naming that sheet.
    # Two files with the same role are fine when one is the copy the submitter
    # chose not to use, because only the files handed to the run count.
    if (nrow(input$file) > 1) {
      staged <- setdiff(seq_len(nrow(input$file)), copy_plan()$unstaged)
      rp <- .app_split_sheets_problem(detected()$info) %||%
        .app_roles_problem(current_roles()[staged])
      if (!is.null(rp)) { reset_downstream(); rv$notice <- rp; return() }
    }
    # The last gate before committing to the check: how big is the file, and
    # does it fit? The size is checked here, not at upload, so the file card
    # appears instantly and any wait comes when the submitter has already asked
    # for a check. By default the estimate is made in the upload's own process
    # when the file arrives, and that one is used here. If it is not in yet, the
    # check waits for it (est_wait_open) and goes on when it arrives, so the
    # estimate is never made here.
    pf <- if (async_peek) {
      er <- est_ready()
      if (is.null(er)) { est_wait_open(.app_peek_key(input$file)); return() }
      er$value
    } else capacity_estimate()
    rv$preflight <- pf
    cap_note <- .app_capacity_note(pf)
    if (!is.null(cap_note) && !isTRUE(capacity_confirmed())) {
      shiny::showModal(shiny::modalDialog(
        title = "This is a large submission",
        shiny::p(cap_note),
        footer = shiny::tagList(
          shiny::actionButton("cancel_large_run", "Not now"),
          shiny::actionButton("confirm_large_run", "Check it anyway",
                              class = "btn-primary")),
        easyClose = FALSE))
      return()
    }
    reset_downstream()
    rv$retry_ok <- TRUE
    checked_upload(selected_upload())
    # The role of each file in an upload of several files, and the copy chosen
    # for a sheet given twice, start the record of answers (what the submitter
    # has confirmed). Both were asked before this check and decide what it
    # checks. Every later step adds to this record, and the merge keeps these
    # entries in it up to the build.
    up <- checked_upload()
    log_confirmations(c(
      .app_role_record_entries(detected()$info, up$roles, up$files$name,
                               up$copies$unstaged),
      .app_copy_record_entries(up$copies$record)))
    launch_run("validate", upload = checked_upload())
  }
  shiny::observeEvent(input$check, run_check())
  shiny::observeEvent(input$recheck, run_check())

  # Capture a real rename and clear the name-field highlight. A value that differs
  # from the current file's guess is a rename (used by current_id()); a value equal
  # to the guess or empty means "use the guess" (NULL). The programmatic pre-fill
  # sets the field to the guess, so it is correctly not treated as a rename.
  shiny::observeEvent(input$submission_id, {
    v <- input$submission_id
    g <- guess_id()
    typed_name(if (is.null(v) || !nzchar(v) || identical(.app_sanitize_id(v), g))
               NULL else v)
    if (.app_valid_id(.app_sanitize_id(v)))
      session$sendCustomMessage("mark_name", FALSE)
  }, ignoreInit = TRUE)

  # The full run, reached by "Build submission package" (after a pass) or "Build
  # report and workbook" (after a fail). Both start the same run, only the
  # wording differs. stage_max is not reset here, so the stepper continues from
  # the check into the build.
  shiny::observeEvent(input$generate, {
    shiny::req(input$file, rv$verdicts)
    if (!is.null(rv$proc)) return()          # a run is already in flight
    # The server checks every gate the banner would ask about, because a Build
    # button that is live on screen is not permission to build. The coordinate
    # gates swap their button in on the client side, without redrawing the
    # banner, so a submitter could otherwise tick one and build straight past a
    # question still waiting behind it. The build is refused here rather than
    # trusting the UI.
    if (.app_build_gate_open(rv, ans)) return()
    # "Build the report and workbook anyway" is this same button. When it is
    # clicked, the record of answers lists the titles of the questions that the
    # Review tab showed as open. For any report built from a failing file, the
    # record also lists the answers that were picked but not applied, which are
    # not in the report.
    anyway <- .app_anyway_offered(rv)
    report_only <- !.app_all_pass(rv$verdicts)
    unanswered <- if (anyway) .app_review_open_titles(rv, ans)
    unapplied <- if (report_only) .app_review_unapplied_titles(rv, ans)
    reset_downloads()
    # The build is itself a step, so it is pushed: "back" from a built package
    # returns to these build options with every decision intact.
    rv$history <- c(rv$history, list(.app_snapshot_state(rv, "build options")))
    rv$state_at <- NULL                       # building now - stop the idle clock
    rv$retry_ok <- TRUE
    launch_run("generate", unanswered = unanswered, unapplied = unapplied,
               anyway = anyway)
  })

  # The banner's "Back to build options" and the Review tab's "Undo my last
  # decision" are the same operation: leave the built result and return to the
  # step before it. So this link goes through the step-back flow
  # (.app_confirm_step_back) instead of doing its own work. This prevents the
  # two routes from behaving differently, e.g., one asking before discarding the
  # build while the other did not, and only one being able to step back further.
  #
  # After confirmation, the built files are discarded and the verdicts, findings
  # and decisions saved before the build are restored without a new check, so
  # the submitter lands on the decision card and can pick a different option.
  # The Build button then runs again from the upload, because the worker's kept
  # state was freed after the build.
  shiny::observeEvent(input$build_back, {
    if (!is.null(rv$proc)) return()          # never mid-run
    .app_confirm_step_back()
  })

  shiny::observeEvent(input$geo_decision_undo, {
    rv$geo_decision <- NULL
    shiny::updateRadioButtons(session, "geo_choice", selected = character(0))
    shiny::updateCheckboxInput(session, "geo_confirm", value = FALSE)
  })

  # The coordinate decision is stored on rv (the session's state) as soon as it
  # is made. The widget is where the submitter acts, but the answer lives on rv,
  # so it survives the redraw that a re-check triggers and is rolled back with
  # every other decision. The record of answers and the banner's advisory can
  # read it too, not only the build.
  #
  # The decision is made when the Confirm button is pressed
  # (.app_geo_ok_buttons), not when the radio button or tick mark is picked.
  # Picking would otherwise jump to the Review tab before the submitter had
  # settled on a choice. Each button checks that its answer is still the one
  # picked. The submitter is then sent to the Review tab: the decision is made
  # against the maps on the Locations tab, but the remaining questions are
  # listed on the Review tab.
  for (v in c("swapped", "as_submitted", "wgs84", "confirmed")) local({
    answer <- v
    shiny::observeEvent(input[[paste0("geo_ok_", answer)]], {
      picked <- if (identical(answer, "confirmed")) isTRUE(input$geo_confirm)
                else identical(input$geo_choice, answer)
      if (!picked) return()
      rv$geo_decision <- answer
      bslib::nav_select("details_tabs", "Verify", session = session)
      session$sendCustomMessage("mebr_scroll_to", "verify_anchor")
    }, ignoreInit = TRUE)
  })

  # The answer to the Major findings question, the moment it is given, held on
  # rv like the coordinate decision. The banner swaps its button client-side on
  # the radio and reads this only when it is drawn again, isolated, so choosing
  # does not redraw the question (see output$verdict_banner). A radio drawn with
  # no choice reports NULL, which is no answer and leaves rv alone.
  shiny::observeEvent(input$major_choice, {
    v <- input$major_choice
    if (length(v) == 1L && !is.na(v) && v %in% names(.APP_MAJOR_CHOICES))
      rv$major_choice <- v
  }, ignoreInit = TRUE)

  # "Review as submitted" is offered when the coordinates as submitted are
  # impossible and a latitude/longitude swap would fix them (Case A). It builds
  # the report, the review workbook and the plots on the coordinates as
  # submitted, without applying the swap. The verdict is a FAIL and there is no
  # submission package, but the submitter gets the review outputs to judge for
  # themselves (or to contact us), instead of a dead end.
  #
  # Once an answer has been applied (.app_answers_applied), the report is built
  # with those answers, still without a package. Otherwise, e.g., a unit
  # answered on the Review tab followed by "Not sure" on the sensor heights
  # would bring back the unit Critical that was already resolved. Before any
  # Apply there is nothing to keep, and the data as submitted is what the "Build
  # the report and workbook first" route promises.
  do_review_build <- function() {
    shiny::req(input$file, rv$verdicts)
    if (!is.null(rv$proc)) return()
    reset_downloads()
    rv$history <- c(rv$history, list(.app_snapshot_state(rv, "build options")))
    rv$state_at <- NULL
    rv$retry_ok <- TRUE
    # The answers picked on the Review tab and not applied are not in this
    # report: the record says so.
    launch_run("generate", review = TRUE, keep_answers = .app_answers_applied(rv),
               unapplied = .app_review_unapplied_titles(rv, ans))
  }
  shiny::observeEvent(input$review_as_submitted, do_review_build())
  # The "not sure" path of the sensor-height unit question offers the same
  # review build from the Review tab (next to the choice) as the banner does, so
  # a submitter can act where they are.
  shiny::observeEvent(input$heights_review_only, do_review_build())
  # The same build is also started from the "Build the report and workbook
  # first" link that every question card carries, on the Review tab and the
  # Locations tab alike (.app_question_routes). Several of these links are on
  # screen at once, so they are links with a class and not inputs. One delegated
  # handler in app_ui fires this single input, which can never share an id with
  # the banner's review_as_submitted button. Once an answer is applied
  # (.app_answers_applied), the link is withdrawn through
  # output$answers_applied, and the guard covers a click already on its way.
  shiny::observeEvent(input$route_review_build, {
    if (.app_answers_applied(rv)) return()
    do_review_build()
  })
  output$answers_applied <- shiny::reactive(.app_answers_applied(rv))
  shiny::outputOptions(output, "answers_applied", suspendWhenHidden = FALSE)
  # The same off-ramp from the Review tab's footer when the unit is unknown. The
  # unknown unit has nothing to apply, but answers applied in an earlier step are
  # kept, as on every report build after an Apply (see do_review_build).
  shiny::observeEvent(input$unit_review_only, do_review_build())

  # The "compare the maps" pointer inside a coordinate decision card switches to
  # the Geolocation tab, so the submitter reaches the maps they need to decide
  # with without hunting for the tab.
  shiny::observeEvent(input$show_geo_maps, {
    bslib::nav_select("details_tabs", "Geolocation", session = session)
    session$sendCustomMessage("mebr_scroll_to", "geo_maps_anchor")
  })

  # The "Use the restored coordinates" button on the Locations tab, for the
  # "projected coordinates too large to reproject" case. The panel shows two
  # maps side by side, the coordinates as submitted and the restored ones, so
  # the submitter can compare them with where the sites really are.
  #
  # The choice is staged, not run: it only sets rv$decimal_restore_staged and
  # sends the submitter to the Review tab. There, the single "Apply and
  # re-check" applies it together with any other waiting answers, so there is
  # one re-check instead of one per decision. That re-check restores the
  # decimals, which clears the CRS mismatch, and the choice persists in
  # rv$decimal_restore so the later build restores the coordinates the same way.
  shiny::observeEvent(input$apply_decimal_restore, {
    if (!is.null(rv$proc)) return()          # a run is already in flight
    rv$decimal_restore_staged <- TRUE
    bslib::nav_select("details_tabs", "Verify", session = session)
    session$sendCustomMessage("mebr_scroll_to", "verify_anchor")
  })

  # Cancel kills the worker session outright (a fresh one starts on the next run);
  # the retained state goes with it, which is fine for a cancelled run.
  shiny::observeEvent(input$cancel, {
    if (!is.null(rv$proc) && !is.null(worker_rs) && worker_rs$is_alive()) {
      rv$cancelled <- TRUE
      .app_log_run(rv$mode, "CANCELLED", reference = rv$run_ref,
                   fingerprint = rv$run_fp, peak_bytes = rv$peak_mem_bytes,
                   est_gib = rv$preflight$est_peak_gib,
                   secs = if (!is.null(rv$run_start))
                     as.numeric(difftime(Sys.time(), rv$run_start, units = "secs")))
      .app_worker_dispose(worker_rs)
      worker_rs <<- NULL
      rv$proc <- NULL
      reap_dead_run()   # drop the cancelled run's partial output + worker scratch
    }
  })

  # The "Check" button is static in the UI: it is part of the page HTML, so it
  # is there the moment the page loads. output$checked drives a conditionalPanel
  # that hides it once a verdict exists. A single file then has nothing to
  # re-check (the same file gives the same result, and a different file is a new
  # upload, which resets), so no button shows. An upload of several files keeps
  # a quiet "Re-check" button, so a corrected role can be checked without
  # uploading every file again. That button is rendered here, but it only
  # appears after a check, so its render delay is unnoticeable.
  output$checked <- shiny::reactive(length(rv$verdicts) > 0)
  shiny::outputOptions(output, "checked", suspendWhenHidden = FALSE)
  # Hide the Check button while a run is in flight: a second click is already a
  # no-op (run_check guards on rv$proc), but a still-clickable button reads as if
  # nothing happened. The banner (spinner + elapsed + Cancel) is the live state.
  output$running <- shiny::reactive(!is.null(rv$proc))
  shiny::outputOptions(output, "running", suspendWhenHidden = FALSE)
  # Controls whether the live Check button is shown (see app_ui). It is TRUE
  # once a usable file is uploaded and the brief reading state has passed. A
  # blocking upload problem keeps it FALSE, so Check stays disabled. A "which
  # copy?" question without an answer keeps it FALSE too, because the copy
  # decides what is checked, so it is chosen before the check. A new file that
  # is still arriving also keeps it FALSE. This prevents a click from checking
  # the old file while the new one is still coming in.
  upload_ready <- shiny::reactive(
    !is.null(input$file) && !isTRUE(showing_spinner()) && !isTRUE(upload_pending()) &&
      is.null(.app_upload_problem(input$file, max_bytes)) && !copy_pending())
  output$upload_ready <- upload_ready
  shiny::outputOptions(output, "upload_ready", suspendWhenHidden = FALSE)
  # The two "working on it" messages behind the Check button (see app_ui).
  # Together they cover every moment between choosing a file and being able to
  # check it. Without them, the button would be greyed out silently while real
  # work happens.
  #
  # RECEIVING is switched on by a client-side hook the moment a file is chosen.
  # The app cannot know sooner: Shiny reports an upload only after it has
  # finalised it on the server, and the tail of that, after the browser's
  # progress bar is already full, is dead air the submitter notices. It is
  # cleared when the file has arrived.
  #
  # READING is the quick look at the file's structure (the peek). It is on while
  # showing_spinner is TRUE, on every upload and not only the first. By default
  # the peek runs in its own process, and showing_spinner stays TRUE until the
  # headers are known, so READING clears then. When the peek runs in this
  # process (mebr.app_async_peek is off), READING cannot wait for the peek to
  # finish, because the peek blocks this process and nothing can be repainted
  # meanwhile. READING is painted while showing_spinner is still TRUE and stays
  # on screen for the whole read.
  #
  # READING is the only "Reading your file..." message on the page. It therefore
  # also covers a file the app will refuse (an unsupported type, an empty file),
  # which is still opened briefly, so it says Reading until the problem is
  # shown. A new file that arrives while the last one is still being read shows
  # Receiving in the same place. The one moment READING does not cover is while
  # the "Switch to a new file?" question is open: the whole button group is
  # hidden then, and the question has the page.
  receiving <- shiny::reactive(isTRUE(upload_pending()))
  output$receiving <- receiving
  shiny::outputOptions(output, "receiving", suspendWhenHidden = FALSE)
  reading_now <- shiny::reactive(
    !is.null(input$file) && isTRUE(showing_spinner()) && !isTRUE(upload_pending()))
  output$reading <- reading_now
  shiny::outputOptions(output, "reading", suspendWhenHidden = FALSE)
  output$recheck_ui <- shiny::renderUI({
    # The number of files is the upload's own row count: asking detected() for it
    # would read the new file's headers before the reading spinner is up.
    if (!length(rv$verdicts) || (nrow(input$file) %||% 1L) <= 1L) return(NULL)
    # After "Keep current results", the selected files are the newer ones, and
    # this button checks them, as Check does. Labelled "Re-check", it would read
    # as checking again what is on screen.
    lab <- if (isTRUE(has_staged_file())) "Check the new files"
           else "Re-check my submission"
    shiny::actionButton("recheck", lab,
      icon = shiny::icon("rotate"), class = "btn-outline-primary")
  })

  # "Start over" - clears the upload and all state to begin a fresh submission.
  output$reset_ui <- shiny::renderUI({
    if (is.null(input$file)) return(NULL)
    shiny::actionButton("reset", "Start over", icon = shiny::icon("rotate-left"),
                        class = "btn-outline-secondary btn-sm mb-2")
  })
  # A full page reload is the only reliable reset: a re-rendered fileInput keeps
  # its old input$file value, so we reload to clear the upload, all state, and the
  # session temp files in one go. Close the worker first so it does not leak.
  shiny::observeEvent(input$reset, {
    log_abandoned()
    peek_drop_job()
    .app_worker_dispose(worker_rs)
    session$reload()
  })

  # ---- poll the worker session ----------------------------------------------
  shiny::observe({
    if (is.null(rv$proc)) return(NULL)          # nothing in flight
    rs <- worker_rs
    if (is.null(rs)) { rv$proc <- NULL; return(NULL) }
    # Refresh the stepper from the live log (the worker appends markers itself).
    rv$log <- .app_tail_log(rv$log_file, 200)
    rv$stage_max <- max(rv$stage_max, .app_stage_index(rv$log))  # monotonic across runs
    # Stamp when each stage is first entered (accumulates across check -> build),
    # so a run's per-stage timing can be reported in the error log.
    cur_idx <- .app_stage_index(rv$log)
    if (cur_idx >= 1L) {
      k <- as.character(cur_idx)
      if (is.null(rv$stage_starts[[k]])) {
        ss <- rv$stage_starts %||% list()
        ss[[k]] <- as.numeric(Sys.time())
        rv$stage_starts <- ss
      }
    }
    # Sample the worker's memory each tick and keep the peak, so a failed run's
    # report can say how much it was using (settles the "was it memory?" question).
    rss <- .app_worker_rss(rs)
    if (!is.na(rss)) rv$peak_mem_bytes <- max(rv$peak_mem_bytes %||% 0, rss)
    ps <- tryCatch(rs$poll_process(0), error = function(e) "error")
    if (!identical(ps, "ready")) {
      if (rs$is_alive()) {
        # Watchdog: stop a run that has outlived the safety ceiling so a hung
        # worker never spins forever. The error report (with the memory peak and
        # the log up to here) is what the submitter sends us.
        elapsed <- if (!is.null(rv$run_start))
          as.numeric(difftime(Sys.time(), rv$run_start, units = "secs")) else NA_real_
        wd <- .app_watchdog_message(elapsed, max_run_min)
        if (!is.null(wd)) {
          .app_worker_dispose(rs); worker_rs <<- NULL
          mode_stopped <- rv$mode
          finalize_time(elapsed, mode_stopped)
          rv$proc <- NULL; rv$mode <- NULL
          rv$error <- wd; rv$error_lead <- wd
          rv$error_id <- rv$run_ref %||% .mdb_new_reference()   # quotable reference
          .app_log_run(mode_stopped, "STOPPED", reference = rv$error_id,
                       fingerprint = rv$run_fp,
                       peak_bytes = rv$peak_mem_bytes,
                       est_gib = rv$preflight$est_peak_gib, secs = elapsed)
          reap_dead_run()   # worker was just closed; drop its scratch + partial output
          return(NULL)
        }
        shiny::invalidateLater(500, session); return(NULL)
      }
      ps <- "dead"   # the session ended without a result
    }
    mode_now <- rv$mode
    rv$proc <- NULL
    finalize_time(
      if (!is.null(rv$run_start))
        as.numeric(difftime(Sys.time(), rv$run_start, units = "secs")) else NULL,
      mode_now)
    if (isTRUE(rv$cancelled)) { rv$mode <- NULL; return(NULL) }
    out <- if (identical(ps, "dead")) NULL
           else tryCatch(rs$read(), error = function(e) NULL)
    res <- out$result
    if (is.null(res)) {
      rv$error <- if (!is.null(out) && !is.null(out$error))
                    conditionMessage(out$error)
                  else "The worker stopped before returning a result."
      rv$error_id <- rv$run_ref %||% .mdb_new_reference()  # quotable reference
      # A worker that is gone was killed or crashed (callr reports "R session
      # crashed with exit code -9" for an out-of-memory kill), which is our limit,
      # not the file's. One still alive returned an ordinary pipeline error.
      rv$error_died <- !isTRUE(tryCatch(rs$is_alive(), error = function(e) FALSE))
      if (isTRUE(rv$error_died)) {               # a dead session is rebuilt next run
        .app_worker_dispose(rs); worker_rs <<- NULL
      }
      reap_dead_run()   # reclaim the failed run's output (and scratch, if worker died)
      # Only a transient start-up failure is retried (callr can fail to start R
      # under load). A worker that crashed or was killed mid-run has usually run
      # out of memory on a heavy dataset, so retrying would only waste another
      # long run, and the error is shown instead. The retry repeats the run that
      # failed to start with everything it was given, so a report-only build
      # stays report-only, on the same data and the same files.
      if (isTRUE(rv$retry_ok) && !is.null(last_run) &&
          grepl("could not start|unable to start", rv$error %||% "",
                ignore.case = TRUE)) {
        rv$retry_ok <- FALSE
        rv$error <- NULL
        launch_run(last_run$mode, review = last_run$review, upload = last_run$upload,
                   keep_answers = last_run$keep_answers,
                   unanswered = last_run$unanswered, unapplied = last_run$unapplied,
                   anyway = isTRUE(last_run$anyway))
      } else {
        rv$mode <- NULL
        .app_log_run(mode_now, "ERROR", reference = rv$error_id,
                     fingerprint = rv$run_fp,
                     peak_bytes = rv$peak_mem_bytes,
                     est_gib = rv$preflight$est_peak_gib, secs = rv$run_secs)
      }
      return(NULL)
    }
    # The worker muffles messages into the log; append the little captured stdout
    # (the few cat() lines) so the technical-details log is complete.
    if (!is.null(out$stdout) && nzchar(out$stdout))
      try(cat(out$stdout, file = rv$log_file, append = TRUE), silent = TRUE)
    rv$verdicts <- res$verdicts
    if (!is.null(res$reject_reasons)) rv$reject_reasons <- res$reject_reasons
    # Coordinates for the Locations tab. Both a check and a build return them,
    # so the map and the table can be drawn right after the check. A resumed
    # build may not carry them, and then the check's copy is kept.
    if (!is.null(res$meta_preview)) rv$meta_preview <- res$meta_preview
    if (!is.null(res$sheet_detections)) rv$sheet_detections <- res$sheet_detections
    if (!is.null(res$height_detections)) rv$height_detections <- res$height_detections
    if (!is.null(res$has_sensor_heights)) rv$has_heights <- isTRUE(res$has_sensor_heights)
    if (!is.null(res$sensor_heights_all_zero))
      rv$heights_all_zero <- isTRUE(res$sensor_heights_all_zero)
    if (!is.null(res$unit_detections)) rv$unit_detections <- res$unit_detections
    if (!is.null(res$licence_detections)) rv$licence_detections <- res$licence_detections
    if (!is.null(res$missing_height_detections))
      rv$missing_height_detections <- res$missing_height_detections
    if (!is.null(res$campaign_detections)) {
      cd <- res$campaign_detections
      # The shared-day answer already given is passed along with the detections,
      # so a logger that is only asked about now is answered by it (see
      # .app_campaign_shared_prior).
      if (length(cd) && !is.null(rv$campaign_shared_day))
        attr(cd, "shared_prior") <- rv$campaign_shared_day
      rv$campaign_detections <- cd
    }
    if (!is.null(res$dup_series_detections))
      rv$dup_series_detections <- res$dup_series_detections
    if (!is.null(res$licence_values)) rv$licence_values <- res$licence_values
    if (!is.null(res$doi_detection)) rv$doi_detection <- res$doi_detection
    # Guarded like its siblings: a resume build may not recompute the sample, and
    # clearing it then would blank the unit question's table. reset_downstream wipes
    # it before a fresh run, so a heightless file never keeps a stale table.
    if (!is.null(res$height_sample)) rv$height_sample <- res$height_sample
    rv$levels_info <- res$levels_info
    rv$flag_context <- res$flag_context
    if (was_validate <- identical(mode_now, "validate")) {
      rv$meta_submitted <- res$meta_submitted
      rv$geo_transforms <- res$geo_transforms
    }
    # The "Your file" tab's sheets and marks: a check is authoritative, a build
    # replaces them only with its own (a build that could not make them keeps the
    # check's).
    if (was_validate || !is.null(res$your_file)) rv$your_file <- res$your_file
    # The timeseries plots of the check. A check replaces the plots on screen,
    # with NULL when it drew none, so a plot of an earlier check never stays. A
    # build that ran in full (build_full) checked the data again and has plots
    # of its own for the findings it wrote, so the check's plots are no longer
    # the ones for those findings. A build that resumed the check's state leaves
    # them as they are.
    if (was_validate) rv$ts_previews <- res$ts_previews
    else if (isTRUE(res$build_full)) rv$ts_previews <- NULL
    # Whether the location checks ran. Every check sets it; a build sets it too
    # (a full-run build checks again), and keeps the check's when it has none.
    if (was_validate || !is.null(res$geo_check)) rv$geo_check <- res$geo_check
    # A check is authoritative for the flags. A resumed build writes _FLAGS.csv
    # again from the state the check left, so its flags are the check's own; a
    # build that writes none returns an empty flag data frame, and the nrow()
    # test then keeps the check's flags. A build that ran in full (a confirmed
    # swap, a CRS-to-WGS84 fix or a review as submitted) cleans and validates
    # again and writes a fresh _FLAGS.csv, and those flags are used. Otherwise
    # the Adjusted flag of the applied fix and the now-resolved mismatch would
    # never reach the Findings tab. The findings of a rejected file leave out
    # the sheets it does not have: the run files every column of a missing sheet
    # as empty (.app_screen_flags).
    if (was_validate || (!is.null(res$flags) && nrow(res$flags) > 0L))
      rv$flags <- .app_screen_flags(res$flags, rv$verdicts, rv$reject_reasons)
    if (!length(res$verdicts)) {
      rv$notice <- paste("The file was read but did not contain a dataset to",
                         "check. Please make sure you uploaded the right file.")
    }
    if (identical(mode_now, "generate")) {
      if (!is.na(res$dl_kind)) {
        rv$dl_kind  <- res$dl_kind
        rv$dl_dir   <- res$dl_dir
        rv$dl_names <- res$dl_names
        rv$dl_id    <- res$id
        rv$dl_zip   <- if (!is.null(res$dl_zip) && !is.na(res$dl_zip)) res$dl_zip
        rv$dl_bytes <- if (!is.null(res$dl_bytes) && !is.na(res$dl_bytes)) res$dl_bytes
      } else if (length(res$verdicts)) {
        # The full run finished but wrote nothing to download (e.g. the report
        # toolchain is missing on this server). Say so, rather than silently
        # re-offering the same button as if nothing had happened.
        rv$build_note <- paste("The build finished but could not produce the",
                              "downloadable files on this server. Please try",
                              "again, or contact the MDB team for help.")
      }
      if (!is.na(res$figures_dir)) rv$figures_dir <- res$figures_dir
      if (!is.na(res$csv_dir))     rv$csv_dir     <- res$csv_dir
      if (!is.null(res$review_ts_dir) && !is.na(res$review_ts_dir))
        rv$review_ts_dir <- res$review_ts_dir
      if (!is.null(res$copied_ts_dir) && !is.na(res$copied_ts_dir))
        rv$copied_ts_dir <- res$copied_ts_dir
    }
    rv$mode <- NULL
    # The checks that stopped with an error, one line each, then the run's own
    # line with their count (check_errors.R). A worker that sent no list (an older
    # build) counts as unknown, not as none.
    .app_log_check_errors(res$check_errors, reference = rv$run_ref,
                          fingerprint = rv$run_fp)
    # And the plots' own line when this check drew them (ts_previews.R): their
    # trouble is never a check error, so it is not counted below.
    .app_log_plots(res$ts_plot_stats, reference = rv$run_ref, fingerprint = rv$run_fp)
    # A check whose plots were not tried because the estimate said the file may not
    # fit (launch_run) says so on the same line, so a missing plot has a reason.
    if (was_validate && plots_on && is.null(res$ts_plot_stats) &&
        !is.null(.app_capacity_note(rv$preflight)))
      .app_log_plots(list(flagged = 0L, copied = 0L, reused = 0L, failed = 0L, secs = 0,
                          cache = "skipped", error = NA_character_),
                     reference = rv$run_ref, fingerprint = rv$run_fp)
    .app_log_run(mode_now,
                 if (length(res$verdicts)) .worst_verdict(res$verdicts) else "NONE",
                 reference = rv$run_ref, fingerprint = rv$run_fp,
                 peak_bytes = rv$peak_mem_bytes,
                 est_gib = rv$preflight$est_peak_gib, secs = rv$run_secs,
                 checks_failed = if (is.null(res$check_errors)) NA_real_
                                 else length(res$check_errors))
    if (was_validate) {
      rv$state_at <- Sys.time()   # state is retained in the worker - start idle clock
      # Save the decision state after the check, so "Back" from a later build
      # can restore it. A build that ran in full (a CRS-to-WGS84 fix, a swap or
      # a review) cleans and validates again and overwrites flags and
      # meta_preview with the resolved or rebuilt values. Without this snapshot,
      # that would erase the very decision card the submitter went Back to.
      rv$check_state <- list(verdicts = rv$verdicts, flags = rv$flags,
        meta_preview = rv$meta_preview, meta_submitted = rv$meta_submitted,
        geo_transforms = rv$geo_transforms, geo_check = rv$geo_check)
    } else {
      clear_worker_state()        # the build consumed the state - free the RAM now
    }
    # There is deliberately no automatic build after a passing check: the build
    # is always an explicit click. Every path that needs a human sign-off would
    # have to suppress it, and the mandatory sensor-height unit question is one
    # of those, because it cannot be answered before the submitter has opened
    # the Review tab. Since practically every submission carries sensor heights,
    # an automatic build could never fire for real data.
  })

  # Free the retained validated state if the user checks then walks away without
  # building - keeps the session alive but drops the (possibly multi-GB) state.
  shiny::observe({
    if (is.null(rv$state_at)) return(NULL)
    shiny::invalidateLater(60000, session)   # re-check each minute while retained
    if (as.numeric(Sys.time() - rv$state_at, units = "secs") > idle_limit_sec)
      clear_worker_state()
  })
  # Any user activity (a throttled heartbeat from the browser) resets that clock,
  # so someone still reviewing their results is never timed out - only a genuinely
  # abandoned tab is.
  shiny::observeEvent(input$app_active, {
    if (!is.null(rv$state_at)) rv$state_at <- Sys.time()
  }, ignoreInit = TRUE)

  # ---- outputs: result banner + progress ------------------------------------
  # One hero banner merges the verdict, the severity chips, and the next-step
  # action (it carries the "generate"/"download"/"cancel" controls the observers
  # wire). While a run is in flight the action slot shows a disabled spinner
  # button + Cancel; elapsed lives in the Progress window (the stepper).
  # uncertain_acked keeps the build of a passing file locked until the submitter
  # has ticked the "build as-is" box of each uncertain sheet on the Review tab.
  # It is read here, so the banner is drawn again when a box changes and swaps
  # the locked gate for the live build button, without a re-check. The tick
  # boxes live in verify_cards, a separate output, so reading them here does not
  # redraw (and reset) them.
  output$verdict_banner <- shiny::renderUI({
    unc <- .app_verify_uncertain(rv$sheet_detections)
    unc_on <- .app_verify_ack_flags(unc, ans)
    acked <- !length(unc) || all(unc_on)
    # Height confirmations gate the same way: read the per-card acks + the blanket
    # cm-confirmation here so the banner swaps its locked gate for the live build
    # button when they are all ticked (no re-check). The checkboxes live in
    # verify_cards, a separate output, so reading them here does not reset them.
    heights_open <- .app_heights_open(rv, ans)
    heights_ok <- sum(heights_open) == 0L
    # Which of those wait only for Apply, so the banner does not ask for them.
    attr(heights_open, "staged") <- .app_heights_staged(rv, ans)
    # "Not sure of the unit" for the sensor heights has no outcome that can be
    # submitted, so the banner offers the build of the report and review
    # workbook as the clear action, instead of a locked package button.
    heights_unsure <- .app_all_pass(rv$verdicts) && .app_has_heights(rv) &&
      identical(ans("heights_unit"), "unsure")
    # The unit questions gate the build in the same way, with a stronger reason:
    # without a unit the measurements cannot be published at all. "I don't know"
    # has no outcome that can be submitted, so the banner offers the build of
    # the report and review workbook instead of a locked package button, as it
    # does for an unsure height unit.
    picks <- unit_picks_now()
    units_ok <- !.app_units_gate_open(rv, ans)
    units_unknown <- .app_all_pass(rv$verdicts) && .app_units_unknown(picks)
    # Is a coordinate decision still blocking the package? This is answered from
    # rv$geo_decision, which the observers on the Locations tab write, so the
    # banner is drawn again the moment the submitter decides. For that reason
    # the decision control no longer has to be in the banner: nothing there has
    # to survive a redraw.
    geo_open <- .app_geo_decision_open(rv)
    # The DOI question: read here, not isolated, so answering it on the Review tab
    # swaps the pointer for the build button.
    doi_open <- .app_doi_gate_open(rv, ans)
    .render_verdict_banner(rv, uncertain_acked = acked,
                           heights_confirmed = heights_ok, heights_unsure = heights_unsure,
                           units_confirmed = units_ok, units_unknown = units_unknown,
                           geo_open = geo_open, heights_open = heights_open,
                           doi_open = doi_open,
                           # The Major findings answer, put back on its radio
                           # button when the banner is drawn again. It is read
                           # with isolate(): the radio button swaps the build
                           # button itself, and redrawing on every click could
                           # lose answers to an outdated widget value.
                           major_choice = shiny::isolate(rv$major_choice))
  })
  # The stepper re-renders only on real stage changes, so the current-node spinner
  # spins smoothly. The elapsed clock inside it is ticked client-side (see the
  # .stp-elapsed script in app_ui).
  output$progress <- shiny::renderUI(.render_stepper(rv))

  # The caption is nested inside the stepper and is the only part that follows the
  # run log. The worker poll rewrites rv$log every 500ms, so reading it directly
  # would re-render the caption twice a second and replace the client-side elapsed
  # clock along with it.
  #
  # This holds only the value the caption actually shows. A reactiveVal ignores
  # a set() to an identical value, so re-rendering happens when the displayed
  # text changes - a few times per run - rather than on every log line.
  stepper_substep <- shiny::reactiveVal(NULL)
  shiny::observe({
    stepper_substep(.app_current_step(rv$log))
  })
  output$progress_caption <- shiny::renderUI(
    .render_stepper_caption(rv, stepper_substep()))
  # The live log is its own output inside a static <details> (see app_ui), so it
  # updates in place without collapsing the disclosure the user has opened.
  output$run_log <- shiny::renderText(paste(rv$log, collapse = "\n"))
  output$has_log <- shiny::reactive(length(rv$log) > 0)
  shiny::outputOptions(output, "has_log", suspendWhenHidden = FALSE)

  # Drives conditionalPanel: true once a check is running, finished, errored, or
  # noticed, so the Progress and Details cards stay hidden on the first-use screen.
  output$has_activity <- shiny::reactive(
    !is.null(rv$proc) || !is.null(rv$verdicts) ||
      !is.null(rv$error) || !is.null(rv$notice))
  shiny::outputOptions(output, "has_activity", suspendWhenHidden = FALSE)

  # ---- "Findings" tab -------------------------------------------------------
  # The line that sends a submitter who came to look at their Major findings
  # back to the question in the banner. Its own output, above the findings, so
  # that answering the question takes the line away without drawing the
  # findings again, which would close the groups the question's link opened.
  output$major_note <- shiny::renderUI({
    if (!.app_major_question_open(rv, ans)) return(NULL)
    .app_major_findings_note()
  })
  # Grouped, collapsible accordion with the glossary's plain-language meaning and
  # a "How to fix" per flag.
  # The index of the plots on the Timeseries findings tab, for the links to them
  # and the line above the findings (.app_ts_plot_index). It is only set when
  # its value changes, so a build that leaves the plots as they are does not
  # redraw the findings and close the groups the reader has open. It is defined
  # before output$flags, so that one flush draws the list once.
  ts_plots <- shiny::reactiveVal(.app_ts_plot_index(NULL))
  shiny::observe(ts_plots(tryCatch(
    .app_ts_plot_index(rv$ts_previews, rv$review_ts_dir, rv$copied_ts_dir),
    error = function(e) .app_ts_plot_index(NULL))))   # the plots are an extra: no links, no error
  output$flags <- shiny::renderUI({
    if (is.null(rv$flags) || !nrow(rv$flags))
      return(shiny::helpText(.app_findings_empty_message(rv$proc, rv$verdicts)))
    # The pointer "N things to confirm" to the Review tab is on the result
    # banner, the most prominent call to action. Repeating it here, right below
    # the banner, would only compete for attention, so the Findings tab shows
    # just the how-to-fix text and the list of findings.
    mh <- rv$missing_height_detections %||% list()
    shiny::tagList(.app_findings_howto(rv$flags, rv$verdicts,
                                       answerable = .app_answerable_topics(rv),
                                       n_height = if (length(mh)) mh[[1]]$n %||% NA_integer_
                                                  else NA_integer_,
                                       n_campaign = length(rv$campaign_detections %||% list()),
                                       n_copies = length(rv$dup_series_detections %||% list())),
      .app_adjusted_note(rv$flags),
      .app_ts_findings_line(ts_plots()),
      .render_flags_accordion(rv$flags, rv$levels_info, rv$flag_context,
                              your_file = rv$your_file, ts_plots = ts_plots()))
  })
  # The "Your file" tab and the links under the cards (R/app_your_file.R).
  if (yf_on) .yf_server(input, output, session, rv)

  # The Metadata for the Locations tab: the coordinate preview that a check
  # returns, so the map and the table work before a build, and otherwise the
  # canonical CSV written by a build.
  resolve_meta <- function()
    rv$meta_preview %||% .read_app_table(rv$csv_dir, "metadata")

  # ---- "Geolocation" tab ----------------------------------------------------
  # The Locations tab (internally "Geolocation") shows the location checks
  # (passed or flagged, from the flags), the map with the reprojected
  # coordinates and the coordinates of each site. It is one place to review
  # where the sites are and whether anything about them was flagged.
  output$geo_panel <- shiny::renderUI({
    md <- resolve_meta()
    checked <- !is.null(rv$verdicts) || !is.null(rv$flags)
    if (!checked && is.null(md))
      return(shiny::helpText("Check your submission to see the location checks."))
    # A summary only makes sense once we know coordinates were checked: coords are
    # available, or a geo flag was actually raised.
    have_coords <- !is.null(.app_site_coords(md))
    # Once the coordinate decision is made, the checks below are the evidence for
    # it rather than an open problem. Saying so stops "2 location checks flagged
    # something" reading as work still to do beside a settled choice.
    decided_note <- if (!is.null(rv$geo_decision) && nzchar(rv$geo_decision))
      shiny::div(class = "text-muted small mt-2",
        shiny::icon("circle-info"),
        paste(" These are the checks behind the choice you made above.",
              "They stay listed so you can see what they were."))
    # Checks that could not be run are never shown as clear: the summary puts a
    # note in their place (all five when none ran), so it is shown whenever
    # there is one, coordinates or not.
    not_run <- .app_geo_checks_not_run(rv$geo_check)
    none_ran <- identical(rv$geo_check$status, "error")
    summary_ui <- if (.app_has_geo_flags(rv$flags) || have_coords || length(not_run))
      shiny::tagList(decided_note, .app_geo_checks_summary(rv$flags, rv$geo_check))
    else
      shiny::helpText("No location findings in this submission.")
    wc <- .app_wgs84_coords(md)
    reproj_note <- if (!is.null(wc) && isTRUE(wc$reprojected))
      shiny::helpText(shiny::icon("circle-info"), " ",
        sprintf(paste("Your coordinates are in a projected system (EPSG:%s).",
                      "They have been converted to WGS84 here so the map and the",
                      "table show where the sites actually are. Your submission",
                      "keeps the original coordinates."), wc$epsg))
    # A latitude/longitude swap is in play in two cases. Case A: the app sees
    # out-of-range coordinates that swapping would fix (impossible as given).
    # Case B: the check flagged GEO_LATLON_SWAP (in range, but fits the country
    # only when swapped). The map area then becomes an "as submitted vs swapped"
    # comparison, so the submitter judges it instead of seeing one silently
    # corrected map. Once the package is built (rv$dl_kind is set), the
    # canonical data already carries the chosen coordinates and swapping it
    # again would invert the two maps. So the tab falls back to a single map of
    # the built result.
    #
    # Every operand is forced to a single value (isTRUE, is.null, an nrow
    # guarded by is.data.frame), so a stray non-scalar or length-0 rv value can
    # never trigger the "invalid && operand" error of R 4.3+ and blank the whole
    # tab.
    swap_in_play <- isTRUE(have_coords) && !is.null(wc) && is.null(rv$dl_kind) &&
      (isTRUE(wc$swap_fixes_range) || isTRUE(.app_flag_has(rv$flags, "GEO_LATLON_SWAP")))
    impossible <- !is.null(wc) && isTRUE(wc$n_out_of_range > 0)
    # When cleaning changed the coordinates (decimal recovery, longitude wrap),
    # show an "as submitted vs as we read them" comparison so the submitter sees
    # what we did - the same transparency the swap gets. Pre-decision only.
    coords_changed <- isTRUE(have_coords) && is.null(rv$dl_kind) &&
      .app_transforms_changed_coords(rv$geo_transforms) &&
      !is.null(rv$meta_submitted)
    # The "already WGS84?" case: the coordinate values are in the range of
    # degrees, but the EPSG code declared in the submitted file is a projected
    # system (in metres). The tab shows the sites read as metres next to the
    # sites read as degrees, so the submitter can see which reading is right
    # before deciding on the build control. Only before a build (rv$dl_kind is
    # NULL).
    crs_in_play <- isTRUE(have_coords) && is.null(rv$dl_kind) &&
      identical(.app_geo_build_case(rv$flags, md), "crs_wgs84")
    # The "projected coords too large to reproject" case: show the restored
    # positions on one map so the submitter can confirm. Pre-decision only, and
    # not on a rejected file, which is asked nothing until it can be read.
    restore_in_play <- isTRUE(have_coords) && is.null(rv$dl_kind) &&
      identical(.app_geo_build_case(rv$flags, md), "decimal_restore") &&
      !.app_review_withheld(rv$verdicts)
    map_ui <- if (have_coords && swap_in_play)
      .app_geo_swap_ui(md, impossible)
    else if (have_coords && crs_in_play)
      .app_geo_crs_ui(md)
    else if (have_coords && restore_in_play)
      .app_geo_decimal_restore_ui(md, staged = isTRUE(rv$decimal_restore_staged))
    else if (have_coords && coords_changed)
      .app_geo_change_ui(rv$meta_submitted, md, rv$geo_transforms)
    else if (have_coords) {
      # Post-build, state what was done to the coordinates and label the map/table
      # as the packaged result, so the submitter can verify without the zip.
      built <- !is.null(rv$dl_kind)
      built_note <- if (built) shiny::div(class = "geo-built-note",
        shiny::icon("circle-check"), " ", shiny::tags$b("Built with: "),
        # Nothing is left to confirm there, and there is no spaced hyphen. It is
        # one string, so the full stop follows the note without a space.
        paste0(.app_built_with_note(rv$flags),
               ". The map and table below show where they place your sites."))
      shiny::tagList(
        shiny::tags$h6(class = "mt-4", "Site map"), reproj_note, built_note,
        # Constrained width leaves a scroll gutter (so the page scrolls past the
        # map without the wheel zooming it); margin:0 auto centres it.
        shiny::div(style = "max-width: 820px; margin: 0 auto;",
                   leaflet::leafletOutput("map", height = 440)),
        shiny::div(style = "max-width: 820px; margin: 1rem auto 0;",
          shiny::tags$h6(if (built) "Coordinates in your submission" else "Site coordinates"),
          shiny::div(class = "dt-wrap", DT::DTOutput("tbl_sites"))))
    }
    else if (is.null(md))
      shiny::helpText(class = "mt-3",
        "Check your submission to see the map and site coordinates.")
    else
      shiny::helpText(class = "mt-3",
        "This submission has no site coordinates to map.")
    # When none of the checks ran there is nothing marked clear or flagged to
    # introduce; the note in their place says what happened and points at the map.
    intro <- if (!none_ran) shiny::helpText(class = "mt-1 mb-2",
      paste("These are the checks we ran on your site locations. Each one is",
            "marked as clear or flagged, and a flagged check shows what triggered",
            "it and how to fix it. Below the checks, an interactive map shows where",
            "your sites land, above a table of the coordinates from your",
            "submission."))
    # When cleaning changed a coordinate, a compact "Adjustments" summary sits
    # between the checks and the map so the correction is seen first, not buried
    # in the before/after table under the map. Not after a report on the
    # coordinates as sent, which used none of these corrections.
    adjustments_ui <- if (isTRUE(have_coords) &&
                          !(!is.null(rv$dl_kind) && isTRUE(rv$built_geo_as_sent)) &&
                          .app_transforms_changed_coords(rv$geo_transforms))
      .app_geo_adjustments_table(rv$geo_transforms) else NULL
    checks_block <- shiny::tagList(shiny::tags$h6(class = "mt-3", "Location checks"),
                                   intro, summary_ui, adjustments_ui)
    # The map area carries an id so a decision card's "compare the maps" link can
    # scroll straight to it.
    maps_block <- shiny::div(id = "geo_maps_anchor", map_ui)
    # Order on this tab: the checks that raised the question, then the question
    # itself in a box of its own, then the maps. It has been at the bottom (buried
    # under a paginated twelve-row table) and at the very top (before the checks
    # that explain why it is being asked); between the two is where it belongs,
    # and the box is what stops it reading as one more paragraph among the
    # evidence.
    decision_ui <- .app_geo_decision_ui(rv)
    if (isTRUE(restore_in_play)) {
      # The dropped decimal is the root cause of every geolocation flag in this
      # case (the coordinates are too large to place). So the restore panel
      # comes first and the checks follow it under a note. Otherwise the checks'
      # own advice ("fix your country", "fix your coordinate system") would read
      # as conflicting with the restore, although it is all the same problem.
      shiny::tagList(maps_block, decision_ui,
        shiny::div(class = "text-muted small mt-4 mb-2",
          shiny::icon("circle-info"),
          paste(" These location checks come from the dropped decimal;",
                "restoring it above should clear them.")),
        checks_block)
    } else {
      shiny::tagList(checks_block, decision_ui, maps_block)
    }
  })

  # ---- "Verify" tab ---------------------------------------------------------
  # The Review tab (internally "Verify") is a checklist of what is already
  # confirmed, what still needs a decision here, and what must be fixed in the
  # file. The sheet-role decisions are collected (a checkbox per correctable
  # sheet) and applied together by "Apply and re-check", so the submitter never
  # waits for a re-check per item. There are three outputs
  # (.app_verify_checklist, .app_verify_cards, .app_verify_footer). The
  # checklist follows each tick live, because it reads the checkbox inputs. The
  # cards are drawn once per change of the detections, so their checkboxes keep
  # their state when the coordinate decision is chosen. The footer holds the one
  # Apply button.
  geo_confirmed_now <- function()
    isTRUE(rv$decimal_restore) || .app_transforms_changed_coords(rv$geo_transforms)
  geo_staged_now <- function()
    isTRUE(rv$decimal_restore_staged) && !isTRUE(rv$decimal_restore)
  # The height cards to show now: the placement and range cards. Heights that
  # look like metres or millimetres are said under the unit question instead
  # (.app_height_unit_hints). The cards are advisory, so the list is empty
  # unless the verdict is a PASS. It deliberately does not read the live
  # heights_unit radio button: verify_cards draws these cards, and reacting to
  # the radio button would redraw them on every click, wiping the confirmation
  # ticks and jumping the scroll position. The cards, the checklist and the
  # footer read this list, and the badge builds the same list in
  # .app_review_items, so they agree.
  hd_active <- shiny::reactive({
    if (!.app_all_pass(rv$verdicts)) return(list())
    .app_active_height_detections(rv$height_detections, rv$sensor_height_convert)
  })
  # Unlike the height cards, the unit questions are not limited to a PASS. A
  # missing unit is a blocking finding in its own right, so the submission that
  # most needs the card is the one failing because of it, and hiding the card
  # there would leave no way out.
  unit_picks_now <- function()
    .app_unit_picks(rv$unit_detections, ans)
  # The licence questions likewise show on any verdict: each one is a Critical,
  # so they only ever appear on a failing submission.
  licence_picks_now <- function()
    .app_licence_picks(rv$licence_detections, ans)
  # The height question too: it is a Critical, so it only ever shows on a
  # failing submission. The radio and the box live in verify_cards, which never
  # reads them; the checklist, the footer and the badge read them, as they read
  # the radios. The box counts only while the radio is on "fill it in here".
  height_text_now <- function()
    .app_height_text(rv$missing_height_detections, ans)
  # "fill" (the box), "file" (I'll add the heights to my file), or "" for none.
  height_choice_now <- function()
    .app_height_choice(rv$missing_height_detections, ans)
  # The one height question on screen, or NULL: which sensors the box covers,
  # so a height on the wrong side of the surface for them is refused.
  height_question_now <- function() {
    hq <- rv$missing_height_detections %||% list()
    if (length(hq)) hq[[1]] else NULL
  }
  # The campaign question's answer: "yes", "no" or "" for none yet. It is a
  # Critical, so it only ever shows on a failing submission.
  campaign_pick_now <- function()
    .app_campaign_pick(rv$campaign_detections, ans)
  # The copied-series question's answers, one per pair: "yes", "no" or "". It
  # is a Critical too, so it only ever shows on a failing submission.
  dup_series_picks_now <- function()
    .app_dup_series_picks(rv$dup_series_detections, ans)
  # Some answers are not applied by "Apply and re-check" (the sensor-height
  # unit, the uncertain-sheet ticks, the answers on the height cards). They are
  # held on rv (the session's state), keyed by what they are about (see
  # rv$heights_unit_answer). These two observers are the only code that sets
  # them from what the submitter clicks; an Apply and a step back only clear a
  # chosen conversion (metres, mm, a card's "fix"). Everything else reads them
  # through `ans`, and the cards are drawn with them (output$verify_cards). An
  # empty radio button is never an answer: nobody can unpick one, and it is
  # drawn empty only when nothing is held (or for a new file, which clears it).
  shiny::observeEvent(input$heights_unit, {
    rv$heights_unit_answer <- input$heights_unit
  }, ignoreInit = TRUE)
  # The DOI question's answer and the DOI picked under "Yes", held on rv the
  # moment they are given (see rv$doi_answer). A radio drawn with no choice
  # reports NULL, which is no answer and leaves rv alone.
  shiny::observeEvent(input$verify_doi, {
    v <- input$verify_doi
    if (length(v) == 1L && !is.na(v) && v %in% .DOI_KINDS) rv$doi_answer <- v
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$verify_doi_which, {
    v <- input$verify_doi_which
    if (length(v) == 1L && !is.na(v) && nzchar(v)) rv$doi_which <- v
  }, ignoreInit = TRUE)
  # The tick boxes and card answers have positional ids (verify_ack_1, ...), and
  # the server keeps a widget's last value after the cards are redrawn for
  # another set of detections. So a value is accepted only when it changes, and
  # it is stored for the detection that is on screen at that position now. A
  # value left over from an earlier set never changes, and a redrawn widget
  # reports the value it was drawn with, which is the one held for that
  # detection. A widget that is not drawn yet reports NULL and is ignored.
  answer_seen <- new.env(parent = emptyenv())
  shiny::observe({
    unc <- .app_verify_uncertain(rv$sheet_detections)
    for (j in seq_along(unc)) {
      id <- sprintf("verify_ack_%d", j)
      v <- input[[id]]
      if (!.app_answer_changed(answer_seen, id, v) || is.null(v)) next
      key <- .app_sheet_ack_key(unc[[j]])
      shiny::isolate(rv$sheet_acks <- c(setdiff(rv$sheet_acks %||% character(0), key),
                                        if (isTRUE(v)) key))
    }
    hd <- hd_active()
    for (j in seq_along(hd)) {
      fixable <- isTRUE(hd[[j]]$case %in% .APP_HEIGHT_FIX_CASES)
      id <- sprintf(if (fixable) "verify_hpick_%d" else "verify_hconf_%d", j)
      v <- input[[id]]
      if (!.app_answer_changed(answer_seen, id, v) || is.null(v)) next
      a <- if (fixable && length(v) == 1L && !is.na(v) && v %in% c("fix", "keep")) v
           else if (!fixable && isTRUE(v)) "keep" else NA_character_
      shiny::isolate(rv$height_picks <- .app_pick_set(rv$height_picks,
                                                      .app_height_pick_key(hd[[j]]), a))
    }
  })
  # What the submitter has answered, for every reader: the held answers above,
  # and the live widget for everything an Apply applies (the unit, licence and
  # height questions, the sheet-type and duplicate ticks).
  ans <- function(id) .app_answer(rv, id, function(i) input[[i]])
  output$verify_checklist <- shiny::renderUI({
    if (is.null(rv$verdicts) || !length(rv$verdicts))
      return(shiny::helpText(class = "mt-3",
        "Check your submission to see what needs your confirmation."))
    if (.app_verify_running(rv))
      return(.app_verify_busy_panel(rv$mode, rv$confirmations %||% list(),
                                    building = .app_build_output(rv)))
    # Once the build is done those items are settled history, not a to-do
    # list, so the tab stops presenting them as actionable and shows what was
    # decided plus the way back. The record comes from rv (accumulated as each
    # step was applied), never re-derived from inputs the build has removed.
    if (!is.null(rv$dl_kind))
      return(.app_verify_settled_panel(rv$confirmations %||% list(),
                                       n_back = length(rv$history),
                                       built = .app_build_output(rv),
                                       all_pass = isTRUE(all(rv$verdicts == "PASS"))))
    # A rejected file could not be read in full, so no answer here can change
    # its verdict: it is asked nothing, and told when it will be.
    if (.app_review_withheld(rv$verdicts))
      return(.app_verify_withheld_panel(n_back = length(rv$history),
                                        confirmed = rv$confirmations %||% list()))
    units <- .app_verify_units(rv$sheet_detections)
    sheet_on <- .app_sheet_staged_flags(units, ans)
    unc <- .app_verify_uncertain(rv$sheet_detections)
    unc_on <- .app_verify_ack_flags(unc, ans)
    unc_settled <- .app_sheet_acks_settled(unc, rv, ans)
    dup_on <- .app_verify_drop_flags(.app_verify_duplicates(rv$sheet_detections),
                                     ans)
    # The height confirm layer is advisory, so it shows only on a submittable
    # (PASS) verdict; on a FAIL the height issues stay in Findings. Passing empty
    # height data on a non-PASS keeps every downstream helper unchanged.
    ha <- .app_all_pass(rv$verdicts)
    hd_g <- hd_active()
    height_on <- .app_verify_height_ack_flags(hd_g, ans)
    height_conv <- .app_verify_height_convert_flags(hd_g, ans)
    .app_verify_checklist(rv$sheet_detections,
      geo_case = .app_geo_build_case(rv$flags, rv$meta_preview),
      geo_confirmed = geo_confirmed_now(), geo_staged = geo_staged_now(),
      sheet_on = sheet_on, unc_on = unc_on, unc_settled = unc_settled, dup_on = dup_on,
      height_settled = .app_height_acks_settled(hd_g, rv, ans),
      height_detections = hd_g, has_heights = ha && .app_has_heights(rv),
      height_on = height_on, unit = if (ha) ans("heights_unit") else NULL,
      height_conv = height_conv, all_pass = ha,
      converted = if (ha) .app_applied_unit(rv$sensor_height_convert) else NULL,
      # The way back is offered wherever there is a step to go back TO, not only
      # after a build: a submitter who has just applied one decision and is now
      # looking at the next set of questions must be able to reverse the first.
      n_back = length(rv$history),
      # An answer is left out when its question is open again above it (see
      # .app_earlier_still_settled).
      confirmed = .app_earlier_still_settled(rv$confirmations %||% list(), rv, ans),
      unit_detections = rv$unit_detections, unit_picks = unit_picks_now(),
      licence_detections = rv$licence_detections,
      licence_picks = licence_picks_now(),
      missing_height_detections = rv$missing_height_detections,
      height_text = height_text_now(),
      height_choice = height_choice_now(),
      campaign_detections = rv$campaign_detections,
      campaign_pick = campaign_pick_now(),
      dup_series_detections = rv$dup_series_detections,
      dup_series_picks = dup_series_picks_now(),
      geo_decision = .app_geo_decision_pending(rv),
      doi_detection = rv$doi_detection, doi_pick = .app_doi_pick(rv))
  })
  output$verify_cards <- shiny::renderUI({
    if (is.null(rv$verdicts) || !length(rv$verdicts)) return(NULL)
    if (!is.null(rv$dl_kind)) return(NULL)   # settled: the checklist shows the summary
    # While the re-check runs, the cards are replaced by a busy panel instead of
    # staying on screen. Their tick boxes are reset when the changes are
    # applied, because the ids are positional and a tick must never carry over
    # to whatever detection lands at that index next. Leaving the cards on
    # screen would show a tick clearing itself while the app says
    # "re-validating", which reads as if the change was dropped. Replacing the
    # whole panel also means there is nothing to click, so no half-applied state
    # can build up during the run.
    if (.app_verify_running(rv)) return(NULL)
    if (.app_review_withheld(rv$verdicts)) return(NULL)   # a rejected file: no questions
    ha <- .app_all_pass(rv$verdicts)
    .app_verify_cards(rv$sheet_detections, hd_active(),
      has_heights = ha && .app_has_heights(rv),
      height_table = if (ha) rv$height_sample else NULL,
      # What the check found about heights that look like metres or millimetres.
      # It is shown under the unit question and has no card of its own.
      height_hints = if (ha) .app_height_unit_hints(rv$height_detections) else list(),
      # How many plots of copied series the check drew, for the closed section on
      # the copies question's card.
      dup_series_plots = length(.app_dupser_items(rv$ts_previews)),
      converted = if (ha) .app_applied_unit(rv$sensor_height_convert) else NULL,
      undoable = .app_top_step_converted(rv),
      unit_detections = rv$unit_detections,
      licence_detections = rv$licence_detections,
      missing_height_detections = rv$missing_height_detections,
      campaign_detections = rv$campaign_detections,
      dup_series_detections = rv$dup_series_detections,
      # The answers held so far, so that a card drawn again after a re-check
      # shows what was already answered. They are read inside isolate(): reading
      # them here directly would redraw the cards on every click, and a redrawn
      # widget can show an outdated tick.
      answer = function(id) shiny::isolate(ans(id)),
      # An uncertain sheet is one whose type the check could not confidently
      # tell. If its tick was set when Apply was pressed, it counts as answered
      # and gets no card. It is read inside isolate() for the same reason.
      settled_acks = shiny::isolate(.app_sheet_acks_settled(
        .app_verify_uncertain(rv$sheet_detections), rv, ans)),
      # The Metadata the app holds, for the table of sensors with no height.
      meta = rv$meta_preview,
      # A height card that was confirmed as recorded when Apply was pressed has
      # been answered, so it gets no card. It is read inside isolate() for the
      # same reason.
      settled_heights = shiny::isolate(.app_height_acks_settled(hd_active(), rv, ans)),
      # The DOI question, on any verdict. Its answer is given back through
      # `answer` above, isolated.
      doi_detection = rv$doi_detection)
  })
  output$verify_footer <- shiny::renderUI({
    if (is.null(rv$verdicts) || !length(rv$verdicts)) return(NULL)
    # Once the package is built there is nothing left to apply and the tab is
    # only a record. An "Apply and re-check" button under it would look usable
    # but do nothing.
    if (!is.null(rv$dl_kind)) return(NULL)
    if (.app_review_withheld(rv$verdicts)) return(NULL)   # nothing to apply
    # While a build is running, the busy panel above says so. The footer's
    # running text ("Applied, re-checking...") describes a re-check, so showing
    # it during a build would contradict that panel.
    if (!is.null(rv$proc) && identical(rv$mode, "generate")) return(NULL)
    units <- .app_verify_units(rv$sheet_detections)
    sheet_on <- .app_sheet_staged_flags(units, ans)
    dup_on <- .app_verify_drop_flags(.app_verify_duplicates(rv$sheet_detections),
                                     ans)
    hd_g <- hd_active()
    conv_on <- .app_verify_height_convert_flags(hd_g, ans)
    # Of the height answers, only those that change the data enable the footer's
    # Apply button: a sign flip chosen on a height card, or a metres or
    # millimetres answer to the unit question on a passing file. A tick left
    # over on a RANGE card (the card ids are positions, and that card offers no
    # fix) changes nothing in verify_apply, so it must not enable an Apply
    # button that does nothing.
    has_convert <- length(.app_height_convert_cases(hd_g, conv_on)) > 0L ||
      (.app_all_pass(rv$verdicts) &&
         length(.app_staged_unit_convert(rv$sensor_height_convert,
                                         ans("heights_unit"))) > 0L)
    picks <- unit_picks_now()
    .app_verify_footer(rv$sheet_detections,
      geo_case = .app_geo_build_case(rv$flags, rv$meta_preview),
      geo_confirmed = geo_confirmed_now(), geo_staged = geo_staged_now(),
      sheet_on = sheet_on, dup_on = dup_on, height_convert = has_convert,
      running = !is.null(rv$proc),
      n_units = length(rv$unit_detections %||% list()),
      # "I don't know" sets up no change, so it must not enable Apply: there is
      # no answer to write and the re-check would return the same question. It
      # does change what the footer says, though, so it is passed as its own
      # argument.
      unit_answered = length(.app_unit_answers_vec(rv$unit_detections, picks)) > 0L,
      unit_unknown = .app_units_unknown(picks),
      n_licences = length(rv$licence_detections %||% list()),
      licence_answered = length(.app_licence_answers_vec(
        rv$licence_detections, licence_picks_now())) > 0L,
      n_heights = length(rv$missing_height_detections %||% list()),
      height_text = height_text_now(),
      height_detection = height_question_now(),
      # "I'll add the heights to my file" stages nothing, like "I don't know"
      # for a unit.
      height_declined = identical(height_choice_now(), "file"),
      # "No, leave them" stages nothing, like "I don't know" for a unit.
      n_campaigns = length(rv$campaign_detections %||% list()),
      campaign_answered = identical(campaign_pick_now(), "yes"),
      campaign_declined = identical(campaign_pick_now(), "no"),
      campaign_half = .app_campaign_half(rv$campaign_detections, ans),
      # A "not a copy" is applied; "yes, or not sure" stages nothing, like the
      # campaign question's "no".
      n_dup_series = length(rv$dup_series_detections %||% list()),
      dup_series_answered = any(dup_series_picks_now() == "no"),
      dup_series_declined = .app_dup_series_declined(dup_series_picks_now()))
  })
  # The count badge on the Review tab title: the number of questions still
  # waiting for the submitter, plus one while answers wait for "Apply and
  # re-check" (see .app_review_badge_count). It reads the live input, like the
  # checklist, so it goes down as the submitter answers and does not stay up
  # after an Apply. It is hidden at zero and once the package is built. The tab
  # then only records decisions already made, and counting them as outstanding
  # work would make a finished submission look unfinished.
  output$verify_tab_badge <- shiny::renderUI({
    n <- .app_review_badge_count(rv, ans)
    if (n < 1L) return(NULL)
    shiny::tags$span(class = "mebr-tab-badge", n)
  })
  # The badge lives in the always-visible tab bar, so it must keep rendering even
  # while the Verify panel itself is the hidden (inactive) tab.
  shiny::outputOptions(output, "verify_tab_badge", suspendWhenHidden = FALSE)
  # A matching badge on the Locations tab title. The map-based geolocation
  # decisions (swap, CRS, coordinates changed) are settled on that tab, not in
  # Verify, so without this badge nothing would point the submitter there. It
  # also marks the decimal restoration, whose maps are on this tab too. It shows
  # only while a decision is pending, and not after the build.
  output$geo_tab_badge <- shiny::renderUI({
    if (is.null(rv$verdicts) || !length(rv$verdicts) || !is.null(rv$dl_kind))
      return(NULL)
    if (.app_review_withheld(rv$verdicts)) return(NULL)   # asked once it can be read
    geo_case <- .app_geo_build_case(rv$flags, rv$meta_preview)
    # This counts what is still to decide. Counting only that a geo case exists
    # would keep the badge at 1 for the rest of the session, however the
    # submitter answered.
    show <- .app_geo_decision_pending(rv) ||
      (.app_geo_is_verify_case(geo_case) && !geo_confirmed_now() && !geo_staged_now())
    if (!isTRUE(show)) return(NULL)
    shiny::tags$span(class = "mebr-tab-badge", 1L)
  })
  shiny::outputOptions(output, "geo_tab_badge", suspendWhenHidden = FALSE)
  # Apply every decision waiting on the Review tab in a single re-check: sheet
  # corrections, height fixes, other answers and a decimal restoration (e.g.,
  # 528252149 restored to 5282521.49). Most are read from the cards' widgets at
  # the click; only the restoration waits in rv$decimal_restore_staged. The
  # metres or millimetres height-unit answer needs every verdict to pass.
  #
  # Nothing is applied that the submitter did not choose: sheet tick boxes are
  # drawn unticked, and one that has not reported yet counts as unticked.
  shiny::observeEvent(input$verify_apply, {
    if (!is.null(rv$proc)) return()
    # Guard the disabled-button state server-side too: while a stageable coordinate
    # decision is still unreviewed, the re-check cannot pass, so do not run it.
    if (identical(.app_geo_build_case(rv$flags, rv$meta_preview), "decimal_restore") &&
        !isTRUE(rv$decimal_restore) && !isTRUE(rv$decimal_restore_staged)) return()
    # The sheet-type corrections that are ticked, in the order of the
    # verify_stage_<i> checkboxes. A box the browser has not yet reported to the
    # app counts as unticked, matching how it is drawn (these boxes are unticked
    # by default) and what the checklist shows.
    units <- .app_verify_units(rv$sheet_detections)
    keep <- .app_sheet_staged_flags(units, ans)
    picked <- units[keep]
    mp <- .app_reclassify_map(picked)
    stage_geo <- isTRUE(rv$decimal_restore_staged)
    # Ticked duplicate removals (the verify_drop_<j> boxes), by sheet name.
    dups <- .app_verify_duplicates(rv$sheet_detections)
    drop_keep <- .app_verify_drop_flags(dups, ans)
    drop_names <- if (any(drop_keep))
      vapply(dups[drop_keep], function(d) d$sheet, character(1)) else NULL
    # The height cards answered "fix" (the verify_hpick_<j> radio buttons on the
    # placement card), as the distinct cases to change (sign_flip). Like a
    # sheet-type change or a sheet removal, it changes the data and is applied
    # on this re-check. The answers are read against the cards currently on
    # screen, because their ids are positions in that list.
    conv_on <- .app_verify_height_convert_flags(hd_active(), ans)
    # A metres or millimetres answer to the unit question converts every height,
    # starting from the heights as submitted. It is the only way to convert the
    # unit. Heights that look like metres or millimetres have no card of their
    # own. The answer is read through .app_staged_unit_convert, as in the footer
    # and the badge, so that once a conversion is done the radio button's old
    # answer is not taken for a new one.
    blanket_conv <- if (.app_all_pass(rv$verdicts))
      .app_staged_unit_convert(rv$sensor_height_convert, ans("heights_unit"))
      else character(0)
    picked_conv  <- .app_height_convert_cases(hd_active(), conv_on)
    # A sign flip is independent of the unit question: it moves a value across
    # the surface without rescaling it, so it is passed along beside the unit
    # answer.
    conv_cases <- c(blanket_conv, picked_conv)
    # The units chosen on the cards are merged into the answers given earlier,
    # not substituted for them. An answered group is filled in before the next
    # check, so it is no longer detected and its card disappears. Rebuilding the
    # answers from the cards on screen would silently drop every earlier answer,
    # and the question would reopen on the run after that.
    new_units <- .app_unit_answers_vec(rv$unit_detections, unit_picks_now())
    unit_ans <- c(rv$unit_answers %||% character(0), new_units)
    unit_ans <- unit_ans[!duplicated(names(unit_ans), fromLast = TRUE)]
    # The licences chosen, merged the same way and for the same reason: an
    # answered value is written in before the next check, so its question is gone.
    new_lic <- .app_licence_answers_vec(rv$licence_detections, licence_picks_now())
    lic_ans <- c(rv$licence_answers %||% character(0), new_lic)
    lic_ans <- lic_ans[!duplicated(names(lic_ans), fromLast = TRUE)]
    # The height typed in for the sensors that have none is one number. It is
    # read only while its question is on screen, and only when it is a number
    # that fits every sensor the question covers. Anything else sets up nothing
    # (the footer says so and keeps Apply disabled).
    height_rd <- .app_height_reading(height_text_now(), height_question_now())
    # If something typed cannot be applied, the whole Apply is held back, as the
    # disabled footer button says: applying the rest would silently drop it.
    if (!is.null(height_rd$problem)) return()
    # A "yes" to the campaign question (identifiers that are one logger used in
    # several campaigns, which a yes splits) whose shared-day follow-up is
    # unanswered also holds back Apply (the footer says so): applying the rest
    # would silently clear the yes.
    if (.app_campaign_half(rv$campaign_detections, ans)) return()
    new_height <- height_rd$value
    if (is.na(new_height)) new_height <- NULL
    # How many sensors the height covers, used only for the record of answers:
    # the build writes the same entry again, in the same words, once the
    # question is gone (.app_submitter_confirmations).
    new_height_n <- if (!is.null(new_height))
      as.integer(height_question_now()$n %||% NA_integer_)
    # The identifiers that a "yes" to the campaign question confirms are merged
    # into the ones confirmed earlier. An identifier that has been split is no
    # longer detected, so the earlier ones are no longer on screen.
    new_camp <- .app_campaign_answers_vec(rv$campaign_detections, campaign_pick_now())
    camp_ans <- unique(c(rv$campaign_answers %||% character(0), new_camp))
    # Where the measurements of a shared day go (a day that two campaigns of one
    # logger share). It is asked along with a "yes" when a logger has such
    # measurements, and a "yes" does not count without it (.app_campaign_pick).
    # There is one answer for the file, and a later answer replaces it.
    new_shared <- if (length(new_camp)) .app_campaign_shared_pick(rv$campaign_detections, ans) else ""
    if (!nzchar(new_shared)) new_shared <- NULL
    # The pairs answered "not a copy", merged into those answered before: such a
    # pair is no longer asked about, so the earlier ones are not on screen.
    new_dup <- .app_dup_series_answers_vec(rv$dup_series_detections, dup_series_picks_now())
    dup_ans <- c(rv$dup_series_answers %||% character(0), new_dup)
    dup_ans <- dup_ans[!duplicated(names(dup_ans), fromLast = TRUE)]
    # Nothing staged and nothing ticked: no-op (the button should not have shown).
    if (is.null(mp) && !stage_geo && is.null(drop_names) && !length(conv_cases) &&
        !length(new_units) && !length(new_lic) && is.null(new_height) &&
        !length(new_camp) && !length(new_dup)) return()
    # Save the view as it is before the re-check overwrites it, so this step can
    # be undone at once. Everything applied in this click is one step, whatever
    # it mixes (a sheet-type change, a removal, a coordinate fix, a height
    # conversion), because that is how the submitter sees it: one Apply, one
    # thing to undo. Both the displayed fields and the decisions themselves are
    # saved, so a restore cannot leave the screen and the build settings
    # disagreeing.
    what <- c(if (length(new_units)) "measurement units",
              if (length(new_lic)) "the licence",
              if (!is.null(new_height)) "the missing sensor heights",
              if (length(new_camp)) "campaign identifiers",
              if (length(new_dup)) "copied series",
              if (!is.null(mp)) "sheet types", if (!is.null(drop_names)) "duplicate sheet",
              if (stage_geo) "coordinates", if (length(conv_cases)) "sensor heights")
    rv$history <- c(rv$history, list(
      .app_snapshot_state(rv, paste(what, collapse = ", "))))
    # The uncertain sheets ticked when Apply is pressed are treated as answered
    # by it. The tick is held on rv (the session's state) and is not itself
    # applied, but the sheet is no longer shown as an open card
    # (.app_sheet_acks_settled). This runs after the snapshot above, so stepping
    # back brings the question back.
    unc_now <- .app_verify_uncertain(rv$sheet_detections)
    rv$sheet_acks_applied <- union(rv$sheet_acks_applied %||% character(0),
      vapply(unc_now[.app_verify_ack_flags(unc_now, ans)], .app_sheet_ack_key, character(1)))
    # The same for the height cards confirmed as recorded (a tick, or "correct as
    # recorded" on a card that also offers a fix): a decision made with this
    # Apply, not a question still open.
    hd_now <- hd_active()
    rv$height_picks_applied <- union(rv$height_picks_applied %||% character(0),
      vapply(hd_now[.app_verify_height_ack_flags(hd_now, ans)], .app_height_pick_key,
             character(1)))
    # Added to the sheet types applied earlier, not substituted for them. Each
    # re-check applies the whole map to the data as cleaned, so a map holding
    # only this step's sheets would send the earlier ones back to their old
    # type.
    if (!is.null(mp)) rv$sheet_reclassify <- .app_merge_reclassify(rv$sheet_reclassify, mp)
    # Added to the removals applied earlier, like the sheet types. A sheet
    # removed by an earlier Apply has no card any more, so a set holding only
    # this step's ticks would bring it back.
    if (!is.null(drop_names)) rv$sheet_drop <- union(rv$sheet_drop, drop_names)
    # Added to the conversions already applied, never in place of them: each
    # re-check applies the whole set to the data as cleaned, so a set holding
    # only this step's answer would undo every earlier conversion.
    if (length(conv_cases))
      rv$sensor_height_convert <- .app_merge_height_convert(rv$sensor_height_convert,
                                                            conv_cases)
    if (length(new_units)) rv$unit_answers <- unit_ans
    if (length(new_lic)) rv$licence_answers <- lic_ans
    # One number covers every sensor the question asked about. Once applied
    # those heights are filled before each check, so no second question can
    # arise for the same sensors and there is nothing to merge with.
    if (!is.null(new_height)) {
      rv$height_answer <- new_height
      rv$height_answer_n <- new_height_n
    }
    if (length(new_camp)) rv$campaign_answers <- camp_ans
    if (!is.null(new_shared)) rv$campaign_shared_day <- new_shared
    if (length(new_dup)) rv$dup_series_answers <- dup_ans
    if (stage_geo) {
      rv$decimal_restore <- TRUE            # apply on this re-check and the build
      rv$decimal_restore_staged <- FALSE    # no longer merely staged
    }
    # Add what was decided in this step to the record of answers, before the
    # tick boxes are cleared below. The record has to build up across steps:
    # each Apply resets the tick boxes, so by the time of the build the earlier
    # answers can no longer be read from any input. The coordinate decision made
    # on the Locations tab is left out here: an Apply does not apply it, the
    # build does, and the build records it then, once.
    log_confirmations(.app_submitter_confirmations(rv, ans,
      review = FALSE, geo_case = .app_geo_build_case(rv$flags, rv$meta_preview),
      apply_decimal_restore = stage_geo, sheet_reclassify = mp,
      sheet_drop = drop_names, sensor_height_convert = conv_cases,
      unit_answers = new_units, licence_answers = new_lic,
      height_answer = new_height, height_answer_n = new_height_n,
      campaign_split = new_camp,
      campaign_shared_day = new_shared, dup_series_not_copies = new_dup,
      record_geo = FALSE))
    # A re-check evaluates everything again, so every answer this Apply has
    # applied is cleared: the submitter answers the fresh result, as after a
    # first check. launch_run does not call reset_downstream, so the numbered
    # boxes are reset here. This uses the lists from before the Apply, which rv
    # (the session's state) still holds because the re-check has not returned
    # yet. The ids are positional (verify_stage_1, ...), so a tick left set
    # would be applied again to whichever detection ends up at that position
    # after the re-check.
    reset_boxes <- function(prefix, n) for (i in seq_len(n))
      shiny::updateCheckboxInput(session, sprintf("%s%d", prefix, i), value = FALSE)
    reset_boxes("verify_stage_", length(units))
    reset_boxes("verify_drop_",  length(dups))
    reset_unit_radios()
    reset_licence_radios()
    reset_height_value()
    reset_campaign_radio()
    reset_dup_series_radios()
    # The answers that this Apply does not apply are kept: centimetres (or "not
    # sure") for the sensor-height unit, uncertain sheets ticked to build as
    # named, and height cards confirmed as recorded. They hold until the build.
    # Clearing them would make the submitter give them again after every
    # re-check. They are held on rv (the session's state), keyed by sheet and
    # card, and the cards are drawn with them again after the re-check. A
    # conversion that was chosen ("metres", "mm", a card's "fix") is applied
    # now, so it is cleared.
    rv$height_picks <- .app_pick_drop_fixes(rv$height_picks)
    if (length(blanket_conv)) rv$heights_unit_answer <- NULL
    rv$retry_ok <- TRUE
    launch_run("validate")
    # The page does not scroll to the progress stepper here: the Apply button
    # stays in place and shows an "Applied, re-checking..." spinner (see
    # .app_verify_footer), so the feedback is already where the submitter just
    # clicked. Scrolling up to the stepper would only move them away from where
    # they were working.
  })

  # This is the record of answers: the submitter's confirmations are added to it
  # step by step. It cannot be worked out in one go at the end: each Apply
  # resets the tick boxes and a build removes the form entirely, so an answer
  # given in an earlier step can no longer be read from any input. Entries are
  # de-duplicated on what they say (see .app_merge_confirmations). A build
  # passes `build = TRUE`, so that its scope note replaces any earlier one
  # instead of being dropped in favour of it.
  log_confirmations <- function(new, build = FALSE) {
    rv$confirmations <- .app_merge_confirmations(rv$confirmations, new, build)
    invisible(NULL)
  }

  # Clear every numbered tick and every pending change, so that a restored step
  # is shown as a fresh decision and not with boxes left over from the step
  # being undone. The held answers that change no data (centimetres, a sheet
  # ticked to build as named, a height confirmed as recorded) stay, as they do
  # over an Apply: undoing a decision does not undo them. The pending
  # conversions are cleared, like the pending boxes.
  reset_decision_inputs <- function() {
    shiny::updateCheckboxInput(session, "geo_confirm", value = FALSE)
    shiny::updateRadioButtons(session, "geo_choice", selected = character(0))
    n <- function(f) length(f(rv$sheet_detections))
    reset_boxes <- function(prefix, k) for (i in seq_len(k))
      shiny::updateCheckboxInput(session, sprintf("%s%d", prefix, i), value = FALSE)
    reset_boxes("verify_stage_", n(.app_verify_units))
    reset_boxes("verify_drop_",  n(.app_verify_duplicates))
    reset_unit_radios()
    reset_licence_radios()
    reset_height_value()
    reset_campaign_radio()
    reset_dup_series_radios()
    rv$height_picks <- .app_pick_drop_fixes(rv$height_picks)
    if (isTRUE(rv$heights_unit_answer %in% c("metres", "mm")))
      rv$heights_unit_answer <- NULL
  }

  # Step back one point in the Review flow. This restores the saved view and the
  # decisions it was saved with. It then drops the pipeline state that the
  # worker (the separate R process that runs the check and build) keeps for
  # resuming. That state still has the undone change applied, so keeping it
  # would let a later build with nothing pending resume from it and package data
  # the screen says was reverted. With it dropped, the next build runs in full
  # from the raw file instead of resuming from the last check.
  .app_restore_state <- function() {
    h <- rv$history
    if (!length(h)) return(FALSE)
    snap <- h[[length(h)]]
    rv$history <- h[-length(h)]
    for (f in names(snap$fields))    rv[[f]] <- snap$fields[[f]]
    for (f in names(snap$decisions)) rv[[f]] <- snap$decisions[[f]]
    # A coordinate fix that is chosen but not yet applied is cleared, not
    # restored. Restoring it would leave the decision marked as confirmed with
    # no way to change it, while stepping back is meant to reopen the decision
    # so it can be made again. Only that pending flag is cleared: a restoration
    # that was applied in an earlier step is held in decimal_restore and is left
    # alone.
    rv$decimal_restore_staged <- FALSE
    if (!is.null(worker_rs) && worker_rs$is_alive() &&
        identical(worker_rs$get_state(), "idle"))
      try(worker_rs$run(function()
        if (exists(".mdb_state", envir = globalenv()))
          rm(list = ".mdb_state", envir = globalenv())), silent = TRUE)
    reset_decision_inputs()
    TRUE
  }

  # "Undo the conversion" on the unit card and the Review tab's step-back
  # control do the same thing: return to the state before the last applied
  # decision. It is immediate, with no re-check, which on a large dataset would
  # take minutes. "Undo the conversion" removes the latest step from the
  # history, so it is only correct while the conversion is that latest step. If
  # something else was applied after it, the link would undo that other step
  # instead of what it promises. The card hides the link in that case (see
  # .app_top_step_converted), and this guard refuses the action even if an old
  # click reaches it.
  shiny::observeEvent(input$heights_undo_convert, {
    if (!is.null(rv$proc)) return()
    if (!.app_top_step_converted(rv)) {
      # The conversion is not the latest step, so the submitter is sent to the
      # general step-back instead, which names what it would actually undo.
      if (length(rv$history)) .app_confirm_step_back()
      return()
    }
    if (!.app_restore_state()) {           # nothing snapshotted: fall back
      rv$sensor_height_convert <- NULL
      reset_decision_inputs()
      rv$retry_ok <- TRUE
      launch_run("validate")
    }
  })
  # Stepping back discards work (the built files and the decision itself), so
  # the app asks first. The message names what is being undone (the step's
  # label) instead of saying "changes", so the submitter knows what goes before
  # confirming.
  .app_confirm_step_back <- function() {
    h <- rv$history
    if (!length(h)) return(invisible(NULL))
    lbl <- h[[length(h)]]$label
    what <- if (is.null(lbl) || !nzchar(lbl)) "your last decision"
            else sprintf("your decision about %s", lbl)
    built <- !is.null(rv$dl_kind)
    shiny::showModal(shiny::modalDialog(
      title = "Undo your last decision?",
      shiny::p(sprintf("This undoes %s completely%s.", what,
        if (built) ", and discards the files that were built from it" else "")),
      shiny::p(paste("This takes you back to the point before that decision, so you can",
                     "make it again. It is immediate: your data is not re-checked, and",
                     "the findings from the last check are still there.")),
      footer = shiny::tagList(
        shiny::actionButton("cancel_step_back", "Keep it as it is"),
        shiny::actionButton("confirm_step_back", "Undo it", class = "btn-primary")),
      easyClose = FALSE))
  }
  shiny::observeEvent(input$verify_step_back, {
    if (!is.null(rv$proc)) return()
    .app_confirm_step_back()
  })
  shiny::observeEvent(input$cancel_step_back, shiny::removeModal())
  shiny::observeEvent(input$confirm_step_back, {
    shiny::removeModal()
    if (!is.null(rv$proc)) return()
    reset_downloads()          # leaving a built result discards its files
    rv$review <- FALSE
    .app_restore_state()
    validate_idx <- which(vapply(.APP_STAGES,
      function(s) identical(s$key, "VALIDATE"), logical(1)))
    if (length(validate_idx)) rv$stage_max <- validate_idx
  })

  output$map <- leaflet::renderLeaflet({
    # Build the site map ahead of time only when a geolocation flag is pending
    # (the submitter is likely to open the Locations tab to check it) or the
    # tab is already open. For a submission without geolocation flags that never
    # opens the tab, the heavy leaflet build waits until the tab is shown.
    # Because of suspendWhenHidden = FALSE below, the map for a pending flag is
    # built while the tab is still hidden, so it opens instantly.
    if (!.app_has_geo_flags(rv$flags) &&
        !identical(input$details_tabs, "Geolocation"))
      return(leaflet::addTiles(leaflet::leaflet()))
    m <- .app_leaflet_map(resolve_meta())
    if (is.null(m)) leaflet::addTiles(leaflet::leaflet()) else m
  })
  shiny::outputOptions(output, "map", suspendWhenHidden = FALSE)
  output$tbl_sites <- DT::renderDT(.simple_dt(.app_site_coords(resolve_meta())))
  # The "too large to reproject" case shows coordinates exactly as submitted (the
  # WGS84 reprojection is what fails there), so it uses its own table.
  output$tbl_sites_asis <- DT::renderDT(
    .simple_dt(.app_site_coords(resolve_meta(), reproject = FALSE)))
  # The swap comparison (rendered only when a swap is in play).
  output$map_swapped <- leaflet::renderLeaflet({
    m <- .app_leaflet_map(resolve_meta(), swap = TRUE)
    if (is.null(m)) leaflet::addTiles(leaflet::leaflet()) else m
  })
  output$tbl_swap <- DT::renderDT(.simple_dt(.app_swap_table(resolve_meta())))
  # The CRS comparison (rendered only when a crs_wgs84 case is in play): sites read
  # as metres (reprojected from the declared EPSG) vs read as degrees (as given).
  output$map_crs_metres <- leaflet::renderLeaflet({
    m <- .app_leaflet_map(resolve_meta(),
                          coords = .app_crs_projected_coords(resolve_meta()))
    if (is.null(m)) leaflet::addTiles(leaflet::leaflet()) else m
  })
  output$map_crs_degrees <- leaflet::renderLeaflet({
    m <- .app_leaflet_map(resolve_meta(), raw = TRUE)
    if (is.null(m)) leaflet::addTiles(leaflet::leaflet()) else m
  })
  # "Too large to reproject" case: the per-row decimal restoration for the
  # confirmation map (its summary, in .app_geo_decimal_restore_ui, computes the
  # same preview again). Reprojected to WGS84 and keyed on the declared EPSG
  # (see .app_decimal_restore_preview).
  restore_preview <- shiny::reactive({
    md <- resolve_meta()
    if (is.null(md)) NULL else .app_decimal_restore_preview(md)
  })
  output$map_restore <- leaflet::renderLeaflet({
    p <- restore_preview()
    if (is.null(p)) return(leaflet::addTiles(leaflet::leaflet()))
    m <- .app_leaflet_map(resolve_meta(), coords = list(lat = p$lat, lon = p$lon))
    if (is.null(m)) leaflet::addTiles(leaflet::leaflet()) else m
  })
  # The "as submitted" side of the restore preview: the coordinates exactly as
  # sent (too large to place), so the before/after reads as a pair.
  output$map_restore_submitted <- leaflet::renderLeaflet({
    m <- .app_leaflet_map(resolve_meta(), raw = TRUE)
    if (is.null(m)) leaflet::addTiles(leaflet::leaflet()) else m
  })
  # The coordinate-repair comparison (rendered only when cleaning changed coords).
  output$map_submitted <- leaflet::renderLeaflet({
    m <- .app_leaflet_map(rv$meta_submitted, raw = TRUE)
    if (is.null(m)) leaflet::addTiles(leaflet::leaflet()) else m
  })
  output$map_read <- leaflet::renderLeaflet({
    m <- .app_leaflet_map(resolve_meta())
    if (is.null(m)) leaflet::addTiles(leaflet::leaflet()) else m
  })
  output$tbl_change <- DT::renderDT(
    .simple_dt(.app_change_table(rv$meta_submitted, resolve_meta())))

  # ---- "Visual overview" tab ------------------------------------------------
  output$plots_gallery <- shiny::renderUI({
    g <- .app_figure_gallery(rv$figures_dir)
    if (!is.null(g)) return(shiny::tagList(shiny::tags$h6("Plots"), g))
    if (is.null(rv$csv_dir)) {
      return(shiny::helpText("Build the submission package to see the plots."))
    }
    NULL
  })

  # ---- "Timeseries" tab -----------------------------------------------------
  # Plots that show the submitter what a finding is about: of the sensors with a
  # temperature finding (the flagged measurements are highlighted) and of the
  # pairs of sensors with identical measurements. The check draws them
  # (R/ts_previews.R, kept in rv$ts_previews), so they are available before any
  # build. The plots drawn by a build (rv$review_ts_dir, rv$copied_ts_dir) are
  # shown only when the check drew none, for example when the plots at the check
  # are switched off, the file was too big for them, or a build checked the data
  # again. The layout of the tab, including which plots carry a severity and
  # which are only advice, is in .app_timeseries_panel.
  output$timeseries_panel <- shiny::renderUI(
    .app_timeseries_panel(rv$ts_previews, rv$review_ts_dir, rv$copied_ts_dir, rv$figures_dir))
  # The plots on the card of the copies question are sent when the submitter opens
  # the section (the toggle sets this input, app_ui.R), and not before. Not
  # suspended while the section is closed: the closed section is what hides it.
  shiny::observeEvent(input$dupser_plots_open, rv$dupser_open <- TRUE, ignoreInit = TRUE)
  output$verify_dupser_plots <- shiny::renderUI({
    if (!isTRUE(rv$dupser_open)) return(NULL)
    .app_dupser_plots(rv$ts_previews, length(rv$dup_series_detections %||% list()))
  })
  shiny::outputOptions(output, "verify_dupser_plots", suspendWhenHidden = FALSE)

  # ---- "Data tables" tab ----------------------------------------------------
  output$tables_panel <- shiny::renderUI({
    if (is.null(rv$csv_dir)) {
      return(shiny::helpText("Build the submission package to see the data tables."))
    }
    md <- .read_app_table(rv$csv_dir, "metadata")
    id_col <- .app_metadata_id_col(md)
    ids    <- if (!is.null(md) && !is.na(id_col)) unique(as.character(md[[id_col]]))
              else character(0)
    # The Metadata is shown transposed (fields down the side) to keep it
    # readable. With one row it is a plain list of fields and values. With two
    # or more meta_ids, a group of checkboxes chooses which ones to compare side
    # by side. The first few are ticked by default, so that a submission with
    # many loggers stays readable instead of becoming a very wide table. The
    # filtering happens in the tbl_metadata output.
    meta_head <- if (!is.null(md) && nrow(md) == 1L)
      shiny::helpText("One metadata row, shown as field and value.")
    else if (length(ids) >= 2L)
      # An inline checkbox group is far easier to operate than a multi-select box:
      # each meta_id is one click to show or hide. Defaults to the first few so
      # the transposed table opens readable.
      shiny::div(class = "meta-pick",
        shiny::checkboxGroupInput("meta_id_filter",
          label = if (length(ids) > .APP_KV_MAX_COLS)
            sprintf("Compare meta_ids (tick to show or hide - %d of %d shown):",
                    min(.APP_KV_MAX_COLS, length(ids)), length(ids))
          else "Compare meta_ids (tick to show or hide):",
          choices = ids, selected = utils::head(ids, .APP_KV_MAX_COLS),
          inline = TRUE))
    # A table section, wrapped so the CSS loading state shows until DT binds.
    sect <- function(title, output_id, note = NULL, first = FALSE)
      shiny::tagList(
        shiny::tags$h6(class = if (first) NULL else "mt-3", title), note,
        shiny::div(class = "dt-wrap", DT::DTOutput(output_id)))
    # Vegetation + species sheets are optional - only show a section when the
    # canonical CSV exists for this submission.
    have <- function(suffix) !is.null(.read_app_table(rv$csv_dir, suffix, n = 1L))
    # Identifier key: a searchable lookup of meta_id <-> logger <-> RDI <-> sensor,
    # so a submitter can find which logger or raw-data-identifier belongs to which
    # meta_id. Only when the metadata carries those columns.
    id_key <- if (!is.null(.app_identifier_map(rv$csv_dir)))
      shiny::tagList(
        shiny::tags$h6("Identifier key"),
        shiny::helpText(paste("Which meta_id, logger, and raw-data-identifier go",
          "together. Type in a column's search box to look one up.")),
        shiny::div(class = "dt-wrap", DT::DTOutput("tbl_idmap")))
    shiny::tagList(
      shiny::helpText(shiny::icon("wand-magic-sparkles"), " ",
        paste("These tables show the standardised version of your data after our",
              "cleaning steps - not your original file.")),
      id_key,
      sect("Metadata", "tbl_metadata",
           meta_head, first = is.null(id_key)),
      sect("People", "tbl_people"),
      if (have("vegetation_metadata")) sect("Vegetation metadata", "tbl_veg_meta"),
      if (have("vegetation_data"))     sect("Vegetation data", "tbl_veg_data"),
      if (have("species_details"))     sect("Species details", "tbl_species"),
      sect("Time series", "tbl_ts",
           shiny::helpText("Preview - first 200 rows.")))
  })
  # The Metadata is much more readable transposed (fields down the side). A few
  # rows still become one column each, and only wider tables fall back to the
  # plain (truncated) table.
  output$tbl_metadata <- DT::renderDT({
    md <- .read_app_table(rv$csv_dir, "metadata")
    # Show the meta_ids chosen in the meta_id picker. Before the picker has
    # reported a value, or if it is cleared, use its default (the first
    # .APP_KV_MAX_COLS meta_ids), so that Metadata with many loggers opens as a
    # readable transposed view instead of a wide strip, and is never empty.
    id_col <- .app_metadata_id_col(md)
    if (!is.null(md) && !is.na(id_col)) {
      ids <- unique(as.character(md[[id_col]]))
      sel <- input$meta_id_filter
      if (is.null(sel) || !length(sel)) sel <- utils::head(ids, .APP_KV_MAX_COLS)
      md <- md[as.character(md[[id_col]]) %in% sel, , drop = FALSE]
      # Transpose however many meta_ids the submitter ticked (max_cols = Inf),
      # so that ticking a 9th meta_id adds a column and does not switch to the
      # wide table.
      return(.app_kv_dt(md, max_cols = Inf) %||% .simple_dt(md))
    }
    .app_kv_dt(md) %||% .simple_dt(md)
  })
  output$tbl_idmap    <- DT::renderDT(.app_searchable_dt(.app_identifier_map(rv$csv_dir)))
  output$tbl_people   <- DT::renderDT(.simple_dt(.read_app_table(rv$csv_dir, "people")))
  output$tbl_ts       <- DT::renderDT(.simple_dt(.read_app_table(rv$csv_dir, "timeseries", n = 200)))
  # Vegetation metadata is usually a handful of survey rows, so transpose it like
  # metadata when it fits; vegetation data + species details are row-per-species,
  # shown as plain (truncated) tables.
  output$tbl_veg_meta <- DT::renderDT({
    d <- .read_app_table(rv$csv_dir, "vegetation_metadata"); .app_kv_dt(d) %||% .simple_dt(d)
  })
  output$tbl_veg_data <- DT::renderDT(.simple_dt(.read_app_table(rv$csv_dir, "vegetation_data")))
  output$tbl_species  <- DT::renderDT(.simple_dt(.read_app_table(rv$csv_dir, "species_details")))

  output$download <- shiny::downloadHandler(
    filename = function() .app_download_name(rv),
    content = function(file) {
      shiny::req(rv$dl_dir, rv$dl_names)
      # The build zipped the download already (the banner gives its size), so
      # this hands that file over.
      zf <- rv$dl_zip
      if (length(zf) == 1L && !is.na(zf) && file.exists(zf)) {
        if (!file.copy(zf, file, overwrite = TRUE))
          stop("Could not prepare the download on this server.")
        return(invisible(file))
      }
      # Otherwise the files are zipped now. It says what is happening (zipping
      # the package, which takes a while for a large timeseries) and shows a
      # spinner, so the page does not look stalled.
      note <- shiny::showNotification(
        shiny::tagList(
          shiny::tags$span(class = "spinner-border spinner-border-sm me-2",
                           role = "status", `aria-hidden` = "true"),
          "Packaging your files into a .zip. Your download will start on its own."),
        duration = NULL, closeButton = FALSE, type = "message")
      on.exit(shiny::removeNotification(note), add = TRUE)
      .app_zip_download(rv$dl_dir, rv$dl_names, file)
    }
  )

  # A self-contained error report that the submitter can send us when a run
  # fails. It holds the environment, the shape of the input and the run log,
  # with file paths removed, and no data.
  output$error_report <- shiny::downloadHandler(
    filename = function() paste0("mdb-error-report-", rv$error_id %||% "unknown", ".txt"),
    content = function(file) {
      lines <- .app_build_error_report(
        reference    = rv$error_id,
        mebr_version = as.character(utils::packageVersion("mebr")),
        generated    = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
        env_info     = rv$env_info,
        input_info   = rv$input_info,
        sub_id       = rv$input_sub,
        roles        = rv$input_roles,
        mode         = rv$mode,
        error        = paste(.app_strip_paths(rv$error), collapse = "\n"),
        log          = .app_strip_paths(rv$log),
        memory       = .app_memory_line(rv$peak_mem_bytes, rv$total_mem_bytes),
        timings      = c(
          if (!is.null(rv$cumulative_secs) && rv$cumulative_secs > 0)
            paste0("  Total (check + build): ", .app_fmt_secs(rv$cumulative_secs)),
          .app_stage_timings_lines(rv$stage_starts, rv$run_ends)))
      writeLines(lines, file)
    }
  )
}

# ---- render helpers ---------------------------------------------------------

# The stage stepper (Load / Clean / Check / Assemble / Export / Report) with a
# spinner on the current stage. The stage index comes from the "PHASE:" markers.
#' @noRd
.render_stepper <- function(rv) {
  running <- !is.null(rv$proc)
  smax    <- rv$stage_max %||% 0L
  if (!running && smax == 0L && !isTRUE(rv$cancelled) && is.null(rv$verdicts)) {
    return(shiny::helpText("No check in progress."))
  }
  # Nothing in this function may read rv$log. While a run is in flight, the poll
  # of the worker (the separate R process doing the run) rewrites it twice a
  # second, so reading it here would redraw the whole card at that rate.
  # .render_stepper_caption() exists to avoid this.
  # A build runs the whole pipeline again, but the check is already done. So
  # during a build the first three stages are shown as complete, and the stepper
  # advances from Assembling instead of showing "Checking" as if it were
  # happening for the first time.
  building <- running && identical(rv$mode, "generate")
  eff_max  <- if (building) max(smax, 4L) else smax
  # The Export stage packages and encrypts the archive, which export_bexis_batch
  # builds only for a PASS that is not a review run (a run with rv$review set,
  # which builds only the report and workbook). A review run and a build that is
  # not a PASS both skip it, so the stage is marked skipped, not as a green
  # "Exported", which would imply a package was made. review_build only selects
  # the wording below.
  review_build <- isTRUE(rv$review)
  skip_export  <- review_build || !isTRUE(all(rv$verdicts == "PASS"))

  # Connected horizontal stepper: one node per stage (done check / current spinner
  # / pending hollow) joined by a line that fills green through the done steps.
  nodes <- lapply(seq_along(.APP_STAGES), function(i) {
    st    <- .APP_STAGES[[i]]
    state <- if (running) {
      if (i < eff_max) "done" else if (i == eff_max) "current" else "pending"
    } else {
      if (i <= smax) "done" else "pending"
    }
    if (skip_export && identical(st$key, "EXPORT") &&
        state %in% c("done", "current"))
      state <- "skipped"
    inner <- switch(state,
      done    = shiny::icon("check"),
      current = shiny::div(class = "stp-spin"),
      skipped = shiny::icon("minus"),
      NULL)
    shiny::div(class = paste0("stp ", state),
      shiny::span(class = "stp-node", inner),
      shiny::span(class = "stp-lbl", st$short))
  })
  stepper <- shiny::div(class = "stp-row", nodes)

  # The running caption is a separate (nested) output, not part of this HTML.
  #
  # It is the only part that depends on rv$log, which the worker poll rewrites
  # every 500 ms while a run is in flight. If the caption were inline, the whole
  # card would be rebuilt twice a second. Shiny replaces the whole DOM node, so
  # the current step's spinner element (the .stp-spin div) would be recreated
  # each time and its CSS animation would restart from the beginning, which
  # shows as flicker.
  #
  # As a separate output, the card re-renders only on real stage changes (a
  # handful of times per run), so the spinner turns smoothly.
  caption <- if (running) shiny::uiOutput("progress_caption")
  # The technical-details log is its own output (run_log), inside a static
  # <details> element in the UI, so re-rendering the stepper at a stage change
  # does not collapse it while the submitter is reading it.
  fully_done <- smax >= length(.APP_STAGES)

  # A status line under the stepper shows the state: the running caption,
  # cancelled, finished with the total time, or the check done.
  status <- if (running) {
    caption
  } else if (isTRUE(rv$cancelled)) {
    shiny::div(class = "text-warning small mt-2", shiny::icon("ban"), " Run cancelled.")
  } else if (fully_done) {
    # The total is the time of the check plus the time of the build. A review
    # run also reaches the Report stage but skips the archive, so the message
    # says what was produced instead of "all steps".
    total <- .app_fmt_secs(rv$cumulative_secs)
    # A rejected file may have no Critical finding at all (it can be rejected
    # with only advisory ones), so the message does not tell the submitter to
    # resolve Critical findings.
    done_msg <- if (.app_all_rejected(rv$verdicts))
      "Report ready. No submission package is built for a file that could not be processed."
      else if (review_build)
      "Report and workbook ready. No submission package was built."
      else if (skip_export)
      "No submission package is built until the Critical findings are resolved."
      else "All steps finished."
    shiny::div(class = "text-success small mt-2", shiny::icon("circle-check"),
      " ", done_msg,
      if (!is.null(total)) shiny::span(class = "text-muted ms-1", paste0("(", total, ")")))
  } else if (length(rv$verdicts) && smax > 0) {
    total <- .app_fmt_secs(rv$cumulative_secs)
    lead  <- paste0("Check finished",
                    if (!is.null(total)) paste0(" (", total, ")"), ".")
    tail  <- if (all(rv$verdicts == "PASS"))
      " Build the package to complete the remaining steps." else ""
    shiny::div(class = "small text-muted mt-2 fst-italic", paste0(lead, tail))
  }
  # While running, the live stepper is the point, so show it in full. Once the run
  # has finished (or was cancelled), the full stepper is low-value - collapse it
  # behind its one-line status so the actionable Details below sit closer to the
  # verdict. Expandable for anyone who wants to see the steps.
  finished <- !running && !is.null(status)
  if (finished)
    return(shiny::tags$details(class = "stp-done",
      shiny::tags$summary(class = "stp-done-sum", status),
      shiny::div(class = "stp-done-body", stepper)))
  shiny::tagList(stepper, status)
}

# The run log's "[validate] ..." markers (written in phases.R) are meant for the
# console, so the caption names each one in words a submitter understands.
# Otherwise, the caption would show them raw (e.g., "Checking:
# translate_errors", "verdict tally: PASS=1 FAIL=0 ..."). A marker not listed
# here is shown as "checking your data".
.APP_VALIDATE_LABEL <- c(
  "missing sensor heights"                             = "sensor heights",
  "default sensor shielding -> NO (heights now known)" = "sensor shielding",
  "sensor shield type -> YES / NO / NA"                = "sensor shielding",
  "microclimate vs sensor height"                      = "measurements against sensor heights",
  "sensor length"                                      = "sensor lengths",
  "sensor height"                                      = "sensor heights",
  "sensor shielding"                                   = "sensor shielding",
  "licence"                                            = "licences",
  "elevation vs country"                               = "elevations",
  "habitat type x sub-type"                            = "habitat types",
  "schema"                                             = "columns and values",
  "sheet-role mismatches"                              = "sheet types",
  "sensor-height confirmations"                        = "sensor heights",
  "unit confirmations"                                 = "units",
  "geo"                                                = "site locations",
  "cross-references"                                   = "links between the sheets",
  "timeseries date usability"                          = "timeseries dates",
  "temperature"                                        = "temperature values",
  "value ranges"                                       = "value ranges",
  "ts regime-change (amplitude)"                       = "sudden changes in the timeseries",
  "emit frozen TS conflict + cadence flags"            = "timeseries consistency",
  "soil moisture unit x values"                        = "soil moisture units",
  "END_DATE >= START_DATE"                             = "start and end dates",
  "METADATA dates vs timeseries span"                  = "dates against the timeseries",
  "translate_errors"                                   = "writing up the findings")

#' @noRd
.app_validate_label <- function(substep) {
  key <- trimws(sub("^\\s*\\[validate\\]\\s*", "", substep))
  if (startsWith(key, "verdict tally")) return("the verdict")
  lab <- unname(.APP_VALIDATE_LABEL[key])
  if (length(lab) != 1L || is.na(lab)) "checking your data" else lab
}

#' The live caption under the stepper: stage, sub-step, clock.
#'
#' Split out of [.render_stepper()] on purpose (see the comment on the nested
#' output there). This is the only part of the progress card that follows the
#' run log, so it is the only part that re-renders while a run is in flight. It
#' contains no animation, so re-rendering it is not visible.
#'
#' `substep` is passed in instead of being read from `rv$log` here, so that this
#' output depends on the value it displays and not on the whole log.
#' @noRd
.render_stepper_caption <- function(rv, substep) {
  if (is.null(rv$proc)) return(NULL)   # not running: the stepper owns the status

  smax     <- rv$stage_max %||% 0L
  building <- identical(rv$mode, "generate")
  eff_max  <- if (building) max(smax, 4L) else smax
  review_build <- isTRUE(rv$review)
  skip_export  <- review_build || !isTRUE(all(rv$verdicts == "PASS"))

  cur         <- .APP_STAGES[[min(max(eff_max, 1L), length(.APP_STAGES))]]
  in_validate <- identical(cur$key, "VALIDATE")
  doing       <- cur$doing
  detail      <- if (in_validate && !is.null(substep))
    .app_validate_label(substep) else cur$desc
  # When no archive will be built (a review run, or a non-PASS revision build),
  # say so rather than claiming to package and encrypt while the export phase
  # writes only the review files.
  if (skip_export && identical(cur$key, "EXPORT")) {
    doing  <- "Skipping the package"
    detail <- if (.app_all_rejected(rv$verdicts))
                "no submission package is built for a file that could not be processed"
              else if (review_build) "you asked for the report and workbook only"
              else "no submission package is built until the Critical findings are resolved"
  }
  # The sub-step has no "(check N of ~16)" count, because some messages appear
  # when the count is already at its end, which made it misleading. The message
  # is the stage and what it is doing. The clock is cumulative: the check's time
  # already counted, plus the time elapsed in this run so far. The ticker in the
  # browser keeps counting from this value, so it only needs to be set now and
  # then.
  secs <- if (!is.null(rv$run_start))
    (rv$cumulative_secs %||% 0) +
      as.numeric(difftime(Sys.time(), rv$run_start, units = "secs"))
  # The colon follows the stage name directly ("Checking: site locations"):
  # htmltools writes each child of a tag on a line of its own, which a browser
  # shows as a space before the colon unless the tag says otherwise.
  shiny::div(class = "small text-muted mt-2",
    shiny::strong(doing, .noWS = "after"), ": ", detail,
    if (!is.null(secs)) shiny::span(class = "ms-2 fst-italic stp-elapsed",
      `data-elapsed` = round(secs), .app_fmt_secs(secs)))
}

# Severity levels, worst first, in title case to match the _FLAGS.csv column
# (the core's .SEVERITY_LEVELS in flags.R is in capitals). "Adjusted" is a
# resolved status (something we corrected automatically, such as a coordinate or
# a duplicate row), not a problem level, so it is shown only when present, never
# as a reassuring "0 Adjusted". The banner chips and the count pills use this
# order by default.
.APP_SEVERITY_LEVELS <- c("Critical", "Major", "Minor", "Adjusted")

# Order for the table of findings (the accordion). Adjusted is moved to just
# under Critical here and nowhere else, because a reader skims a list from the
# top and would miss an Adjusted finding (an automatic correction that may still
# need the submitter's confirmation) below the Minor ones. The banner and the
# Excel and worst-severity rankings keep Adjusted last.
.APP_TABLE_ORDER <- c("Critical", "Adjusted", "Major", "Minor")

# The text of the Timeseries findings tab when the check found nothing to plot.
# It says what the tab shows, so the submitter does not wonder whether they were
# meant to choose the sensors. The text was reworded because the plots now come
# with the check, and because a sensor with only a shift in its daily pattern
# gets no plot of its own, while the earlier text said plots appear for every
# sensor "with a finding such as a spike, a flat line or a shift in the daily
# pattern".
.APP_NO_TS_PLOTS <- paste(
  "We did not find any issues in your time series to plot. This tab only shows plots of",
  "sensors with unusual values, spikes or flat lines, and of each sensor pair with identical",
  "measurements.")

#' Whether a code belongs to a location finding: any code starting with GEO_, as
#' emitted by the geolocation checks (.flag_row uses the same test to point a
#' card at the Locations tab). This includes Adjusted coordinate corrections
#' such as GEO_DECIMAL_ADJUSTED.
#' @noRd
.app_is_location_code <- function(code) {
  code <- as.character(code)
  !is.na(code) & grepl("^GEO_", code)
}

# Within each severity the location findings come first, so a Minor location
# finding sits at the top of the Minors. The severities keep their order
# (.APP_TABLE_ORDER), and a finding keeps its place among the others of its kind
# (the sort is stable).
#' @noRd
.sort_by_severity <- function(fl) {
  if (!("severity" %in% names(fl))) return(fl)
  loc <- if ("flag_code" %in% names(fl)) .app_is_location_code(fl$flag_code)
         else rep(FALSE, nrow(fl))
  fl[order(match(fl$severity, .APP_TABLE_ORDER), !loc, na.last = TRUE), , drop = FALSE]
}

# ---- verdict banner --------------------------------------------------------
# The banner at the top of the results: the verdict, the severity chips and the
# next-step action in one block. It reuses the "generate" and "download" input
# ids that the server already handles.

# The part of the banner shown while a run is in progress. It has a disabled
# button in the place where the real action will appear, so the working state
# reads as a control and not as loose text. The button holds a spinner and a
# label ("Checking..." or "Building..."), and a centred Cancel button is below
# it. The elapsed time is shown in the Progress window, not here, to avoid
# showing it twice.
#' @noRd
.app_progress_side <- function(rv, label) {
  shiny::tagList(
    shiny::tags$button(type = "button", class = "btn btn-primary", disabled = NA,
      shiny::icon("spinner", class = "fa-spin"), paste0(" ", label)),
    shiny::div(class = "text-center",
      shiny::actionButton("cancel", "Cancel", icon = shiny::icon("stop"),
                          class = "btn-outline-danger btn-sm")))
}

# The content for each verdict: `kind` sets the colour and `icon` the Font
# Awesome icon.
#' @noRd
.verdict_spec <- function(verdict) {
  switch(verdict,
    PASS = list(kind = "pass", icon = "circle-check", status = "Pass",
      headline = "Ready to package and send",
      subtitle = paste("No Critical findings. A few advisory findings may be worth",
                       "a look, but nothing blocks this dataset.")),
    FAIL = list(kind = "fail", icon = "triangle-exclamation", status = "Needs changes",
      headline = "A few things to fix before this can be submitted",
      subtitle = paste("Correct your file and upload it again. Each Critical",
                       "finding below says what to change and where.")),
    REJECTED = list(kind = "rejected", icon = "circle-xmark", status = "Rejected",
      headline = "This submission couldn't be processed",
      subtitle = paste("The file's structure didn't match the MDB submission format",
                       "(usually implying a missing required sheet or an unreadable",
                       "time-series table).")),
    list(kind = "rejected", icon = "circle-question", status = "Unknown",
      headline = "The verdict could not be determined", subtitle = ""))
}

# Why a file was rejected, in the submitter's words, keyed by the reason codes
# of build_rejection_diagnostic() (REJECTION_REASONS): the same diagnostic the
# rejection report is written from, so the banner and the report cannot give
# different reasons. A code with no wording here gets the general subtitle.
.APP_REJECT_REASON_TEXT <- c(
  missing_metadata = "Your file has no Metadata sheet, which describes your sites and sensors.",
  missing_people   = "Your file has no People sheet, which lists the people behind the data.",
  missing_timeseries = paste("None of your sheets holds measurements we can read: a",
                             "timeseries sheet needs a Raw_data_identifier column and a",
                             "Time column next to its measurements."),
  rdi_candidate_unconfirmed = paste("One of your sheets looks like measurements, but we",
                                    "could not tell which column names each sensor: it",
                                    "needs a Raw_data_identifier column with the same",
                                    "values as your Metadata sheet."),
  timeseries_no_values = paste("Your timeseries sheet has no column of measurements, and a",
                               "dataset cannot be accepted without measurement data."),
  no_sheets = "Your file looks empty or damaged, or is in a format we cannot read.")

#' @noRd
.app_reject_reason_text <- function(code) {
  if (!length(code) || !code[1] %in% names(.APP_REJECT_REASON_TEXT)) return(NA_character_)
  unname(.APP_REJECT_REASON_TEXT[[code[1]]])
}

# The rejected banner's subtitle when the reason is known: each reason, then
# what to do. NULL when none of the codes has wording, so the general subtitle
# stays.
#' @noRd
.app_reject_subtitle <- function(codes) {
  txt <- vapply(unique(as.character(codes %||% character(0))),
                .app_reject_reason_text, character(1), USE.NAMES = FALSE)
  txt <- txt[!is.na(txt)]
  if (!length(txt)) return(NULL)
  paste(c(txt, "Correct your file and upload it again."), collapse = " ")
}

# Severity chips (Critical / Major / Minor counts) for the banner.
#' @noRd
.banner_chips <- function(fl) {
  if (is.null(fl) || !nrow(fl) || !("severity" %in% names(fl))) return(NULL)
  kinds <- c(Critical = "crit", Major = "major", Minor = "minor", Adjusted = "adjusted")
  chips <- Filter(Negate(is.null), lapply(.APP_SEVERITY_LEVELS, function(lv) {
    n <- sum(fl$severity == lv, na.rm = TRUE)
    # A chip with a count of zero says nothing, so it is left out (e.g., "0
    # Adjusted"). This applies to "0 Critical" too, which is the first chip a
    # submitter reads on a passing submission, and which drew the eye on a
    # crowded screen.
    if (n == 0L) return(NULL)
    shiny::span(class = paste0("ab-chip ", kinds[[lv]]),
                shiny::span(class = "dot"), sprintf("%d %s", n, lv))
  }))
  shiny::div(class = "ab-chips", chips)
}

# Worst verdict across datasets (REJECTED > FAIL > PASS), for the banner tone.
#' @noRd
.worst_verdict <- function(v) {
  if (any(v == "REJECTED")) return("REJECTED")
  if (any(v == "FAIL")) return("FAIL")
  if (all(v == "PASS")) "PASS" else "FAIL"
}

# The action shown in the banner side: a download when ready, a spinner while
# building, else the verdict-shaped next-step button.
#' @noRd
# A decision shown on its own white card, set off from the banner colour, so
# that the coordinate choice reads as something to act on and not as more
# advice. `input` is the radioButtons or checkboxInput that captures the answer.
# The question is drawn separately (the input has label = NULL), so that the
# explanation and a pointer to the map can sit between the question and the
# choices.
#' @noRd
.banner_decision_card <- function(q, why = NULL, helper = NULL, input) {
  shiny::div(class = "ab-decision",
    shiny::icon("circle-question", class = "ab-decision-ico"),
    shiny::div(class = "ab-decision-body",
      shiny::div(class = "ab-decision-q", q),
      if (!is.null(why)) shiny::div(class = "ab-decision-why", why),
      helper, input))
}

# What the pipeline did to the coordinates, in numbers, taken from the
# transformation log: e.g., "We moved your longitude from -341.2345 to 18.7655."
# The log rows come from the two automatic coordinate stages (repair_coordinates
# and normalise_longitude) and are picked out once, where the check result is
# put together.
#
# A sentence with numbers can be checked: a submitter who knows their site
# recognises one of the two numbers and not the other. "We adjusted your
# coordinates so they pass the checks" gives nothing to check, so the tick mark
# under it would be a formality.
#
# There is one sentence per kind of change, which also says what was repaired (a
# decimal point, a minus sign). The decimal repair logs a row for every Metadata
# row it changes, so two sensors at one site would print the same sentence
# twice. Rows with the same change are therefore counted together: one location
# gives its before and after values, several give their number and the first one
# as an example. Returns NULL when no log row has both values; the Locations tab
# and the banner then use their own general sentence.
#' @noRd
.app_geo_change_sentence <- function(tr) {
  if (is.null(tr) || !is.data.frame(tr) || !nrow(tr)) return(NULL)
  if (!all(c("stage", "original", "canonical") %in% names(tr))) return(NULL)
  first <- function(x) {
    v <- as.character(x)[1]
    if (is.na(v) || !nzchar(v)) return("")
    trimws(strsplit(v, ";", fixed = TRUE)[[1]][1])
  }
  was   <- vapply(tr$original, first, character(1), USE.NAMES = FALSE)
  now   <- vapply(tr$canonical, first, character(1), USE.NAMES = FALSE)
  stage <- as.character(tr$stage)
  n <- if ("n_affected" %in% names(tr))
    suppressWarnings(as.integer(tr$n_affected)) else rep(1L, nrow(tr))
  n[is.na(n) | n < 1L] <- 1L
  keep <- nzchar(was) & nzchar(now)
  if (!any(keep)) return(NULL)
  was <- was[keep]; now <- now[keep]; stage <- stage[keep]; n <- n[keep]
  kind <- vapply(seq_along(was), function(i)
    if (identical(stage[i], "repair_coordinates"))
      paste(stage[i], .app_coord_change_kind(was[i], now[i])$key)
    else stage[i], character(1))
  out <- character(0)
  for (k in unique(kind)) {
    i <- which(kind == k)
    locs <- !duplicated(paste(was[i], now[i], sep = "\r"))
    n_loc <- sum(locs); n_rows <- sum(n[i])
    ex <- i[1]
    rows <- if (n_loc == 1L && n_rows > 1L) sprintf(", on %d rows", n_rows) else ""
    tail <- if (n_loc == 1L) sprintf(", from %s to %s%s.", was[ex], now[ex], rows)
            else sprintf(", for example from %s to %s.", was[ex], now[ex])
    out <- c(out, switch(stage[ex],
      normalise_longitude = if (n_loc == 1L)
        sprintf("We moved your longitude from %s to %s%s.", was[ex], now[ex], rows)
        else sprintf("We moved the longitude of %d locations, for example from %s to %s.",
                     n_loc, was[ex], now[ex]),
      repair_coordinates = paste0("We ",
        .app_coord_change_clause(.app_coord_change_kind(was[ex], now[ex]), n_loc), tail),
      if (n_loc == 1L) sprintf("We changed a coordinate from %s to %s%s.", was[ex], now[ex], rows)
      else sprintf("We changed the coordinates of %d locations, for example from %s to %s.",
                   n_loc, was[ex], now[ex])))
  }
  paste(out, collapse = " ")
}

# What a logged coordinate repair changed, read from its "(lat, lon)" text
# before and after: which coordinates got their decimal point back, and which
# gained or lost a minus sign. A decimal point counts as put back when the
# absolute value changed by a factor above 1.5. This is a ratio test and not a
# comparison of the numbers, because the log rounds the original value. `key`
# groups repairs of the same kind.
#' @noRd
.app_coord_change_kind <- function(was, now) {
  pair <- function(s) {
    v <- suppressWarnings(as.numeric(trimws(strsplit(gsub("[()]", "", s), ",",
                                                     fixed = TRUE)[[1]])))
    if (length(v) == 2L && all(is.finite(v))) v else NULL
  }
  o <- pair(was); w <- pair(now)
  axes <- c("latitude", "longitude")
  if (is.null(o) || is.null(w))
    return(list(dec = character(0), add = character(0), rem = character(0),
                key = "unknown"))
  nz  <- abs(o) > 0 & abs(w) > 0
  dec <- axes[nz & pmax(abs(o), abs(w)) / pmax(pmin(abs(o), abs(w)), 1e-300) > 1.5]
  add <- axes[o > 0 & w < 0]
  rem <- axes[o < 0 & w > 0]
  list(dec = dec, add = add, rem = rem,
       key = paste(paste(dec, collapse = "+"), paste(add, collapse = "+"),
                   paste(rem, collapse = "+"), sep = "/"))
}

# The words for one kind of coordinate repair, after "We": "put the decimal point
# back into your latitude and longitude and added their missing minus signs", or
# "... into the longitude of 3 locations" when several locations share it.
#' @noRd
.app_coord_change_clause <- function(kind, n_loc = 1L) {
  one <- n_loc == 1L
  obj <- function(a) if (one) paste("your", .oxford(a))
                     else sprintf("the %s of %d locations", .oxford(a), n_loc)
  signs <- function(a) if (length(a) * n_loc > 1L) "signs" else "sign"
  its <- function(a) if (one && length(a) == 1L) "its" else "their"
  poss <- if (one) "your" else "their"
  out <- character(0)
  if (length(kind$dec))
    out <- c(out, sprintf("put the decimal point back into %s", obj(kind$dec)))
  sign_clause <- function(a, first_form, same_form, other_form) {
    if (!length(out)) sprintf(first_form, signs(a), obj(a))
    else if (identical(a, kind$dec)) sprintf(same_form, its(a), signs(a))
    else sprintf(other_form, signs(a), poss, .oxford(a))
  }
  if (length(kind$add))
    out <- c(out, sign_clause(kind$add, "added the missing minus %s to %s",
                              "added %s missing minus %s",
                              "added the missing minus %s to %s %s"))
  if (length(kind$rem))
    out <- c(out, sign_clause(kind$rem, "removed the minus %s from %s",
                              "removed %s minus %s",
                              "removed the minus %s from %s %s"))
  if (!length(out)) return("corrected your coordinates")
  .oxford(out)
}

# A pointer to the Review tab, for the questions the banner has no control for
# (for example a sheet type, an uncertain sheet, a unit, a sensor height or the
# DOI). Each of them holds back the build until it is answered, and the Review
# tab's checklist already lists them in full. The banner stays on screen above
# the tab strip, so it only needs to point to that tab.
#
# The banner does not repeat the question or show a disabled build button with a
# hint: that would be a copy of the real control, one click away on the Review
# tab.
#' @noRd
.app_review_cta <- function(lead) {
  shiny::div(class = "ab-verify-cta",
    shiny::div(class = "ab-verify-cta-text",
      shiny::icon("clipboard-check"), " ", shiny::HTML(lead)),
    .app_tab_link(shiny::tagList("Go to the Review tab ", shiny::icon("arrow-right")),
                  "Verify", class = "ab-verify-go"))
}

# The coordinate decision itself, shown on the Locations tab and not in the
# banner, for two reasons.
#
# First, a checkbox in the banner can be ticked without ever looking at a map,
# which is what this confirmation is meant to make the submitter do. The Review
# tab already says that this decision is settled on the Locations tab, where the
# sites are on a map.
#
# Second, the banner is redrawn whenever anything else on it changes, and a
# redrawn checkboxInput comes back unticked. Otherwise, picking a sensor height
# unit would silently clear a coordinate confirmation that the submitter had
# already given. The Locations tab avoids this because its panel is redrawn
# after a check, not after a tick.
#
# Returns NULL when there is no coordinate decision to make.
#' @noRd
.app_geo_decision_ui <- function(rv) {
  if (is.null(rv$verdicts) || !length(rv$verdicts)) return(NULL)
  if (!is.null(rv$dl_kind)) return(NULL)          # settled once the build is done
  # A rejected file is asked nothing until it can be read (as on the Review
  # tab), so a decision it would have had is named, not offered.
  if (.app_review_withheld(rv$verdicts)) {
    if (!.app_geo_decision_pending(rv) &&
        !identical(.app_geo_build_case(rv$flags, rv$meta_preview), "decimal_restore"))
      return(NULL)
    return(shiny::div(class = "geo-decide geo-decided",
      shiny::div(class = "geo-decide-why", shiny::icon("circle-info"),
        paste(" Your coordinates will need a decision. Any question about them",
              "comes once your file can be read."))))
  }
  # What the check itself changed (a decimal point or minus sign put back, a
  # longitude wrapped), which the tick then approves.
  changed <- .app_transforms_changed_coords(rv$geo_transforms) &&
    !isTRUE(rv$decimal_restore)
  # Already decided: say what was chosen and offer a way to choose again,
  # instead of showing empty radio buttons that look as if the question was
  # never asked.
  if (!is.null(rv$geo_decision) && nzchar(rv$geo_decision)) {
    # The label of the tick says what it builds. When the latitude is
    # impossible, the tick builds the swap, so "as they are" would contradict
    # it.
    confirmed <- if (identical(.app_geo_build_case(rv$flags, rv$meta_preview),
                               "swap_impossible"))
      "Build with latitude and longitude swapped."
      else if (changed) "Build with your coordinates as we corrected them."
      else "Build with your coordinates as they are."
    said <- switch(rv$geo_decision,
      swapped      = "Build with latitude and longitude swapped.",
      as_submitted = "Build with your coordinates exactly as you submitted them.",
      wgs84        = "Build as EPSG:4326, reading your coordinates as degrees.",
      confirmed)
    return(shiny::div(class = "geo-decide geo-decided",
      shiny::div(class = "geo-decide-q",
        shiny::icon("circle-check"), " You chose: ", said),
      shiny::div(class = "geo-decide-why",
        "The rest of what we need is on the Review tab."),
      shiny::actionLink("geo_decision_undo", "Choose again")))
  }
  # Shiny caps every input container at 300px, which would break "Build with the
  # swapped coordinates (recommended)" across two lines in the middle of the
  # phrase. The class mebr-verify-cards removes the cap, as for the Review cards
  # (see the CSS in app_ui.R).
  #
  # Every question offers the same two ways out (.app_question_routes): a
  # submitter who accepts neither reading can build the report and workbook on
  # the data as sent and judge from that, or write to us.
  block <- function(q, why, input)
    shiny::div(class = "geo-decide mebr-verify-cards",
      shiny::div(class = "geo-decide-q", q),
      if (!is.null(why)) shiny::div(class = "geo-decide-why", why),
      input, .app_question_routes("locations"))

  geo_case <- .app_geo_build_case(rv$flags, rv$meta_preview)
  # The dropped decimal point has its own question and button, in
  # .app_geo_decimal_restore_ui. The two predicates .app_geo_decision_pending
  # and .app_geo_decision_open return FALSE for it, so this function must return
  # NULL for it too. Otherwise a file needing the restoration that also carried
  # a major geo flag would fall through to the generic confirmation and get a
  # second control for the same coordinates, which neither predicate counts, so
  # ticking it would change nothing.
  if (identical(geo_case, "decimal_restore")) return(NULL)
  if (.app_has_major_geo_flags(rv$flags)) {
    if (identical(geo_case, "swap_optional"))
      return(block(
        paste("These sites match your declared country only when latitude and",
              "longitude are swapped. Which coordinates should we build?"),
        "Building the wrong orientation would place every site somewhere else.",
        shiny::tagList(
          shiny::radioButtons("geo_choice", label = NULL, choices = stats::setNames(
            c("swapped", "as_submitted"),
            c("Build with the swapped coordinates (recommended)",
              "Build with my coordinates as submitted")), selected = character(0)),
          .app_geo_ok_buttons(c(
            swapped      = "Confirm: build with the swapped coordinates",
            as_submitted = "Confirm: build with my coordinates as submitted")))))
    if (identical(geo_case, "crs_wgs84")) {
      # The same read the maps below use (.app_geo_crs_ui), so the two cannot
      # describe the submitter's declared system differently.
      dec <- tryCatch(.app_wgs84_coords(rv$meta_preview)$epsg,
                      error = function(e) NA_integer_)
      has <- length(dec) && !is.na(dec) && dec > 0L
      # The unit is in bold so the two choices can be told apart at a glance.
      keep <- if (has) shiny::HTML(sprintf("Build as EPSG:%d (<b>metres</b>, as submitted)", dec))
              else "Build with no coordinate system, as submitted"
      q <- if (has)
        sprintf(paste("The declared EPSG:%d is a projected system (metres), but your",
                      "coordinates look like degrees. Which should we build?"), dec)
        else paste("No coordinate system was declared, but your coordinates look",
                   "like degrees. Which should we build?")
      return(block(q,
        "Reading metres as degrees, or the reverse, can place your sites far from where they belong.",
        shiny::tagList(
          shiny::radioButtons("geo_choice", label = NULL,
            choiceNames = list(shiny::HTML("Build as EPSG:4326 (<b>degrees</b>)"), keep),
            choiceValues = c("wgs84", "as_submitted"),
            selected = character(0)),
          .app_geo_ok_buttons(c(
            wgs84        = "Confirm: build as EPSG:4326 (degrees)",
            as_submitted = if (has) sprintf("Confirm: build as EPSG:%d (metres)", dec)
                           else "Confirm: build with no coordinate system")))))
    }
    impossible <- identical(geo_case, "swap_impossible")
    # A file with a geo flag whose coordinates the check also changed. The tick
    # does not build them "exactly as I entered them", so the text says what was
    # changed. It asks the same question as the tick for changed coordinates
    # without a flag (further below).
    ours <- !impossible && changed
    return(block(
      if (impossible)
        paste("These coordinates are out of range as submitted, but valid when",
              "latitude and longitude are swapped.")
      else if (ours) paste("One location check flagged these coordinates.",
                           .app_geo_change_sentence(rv$geo_transforms))
      else "One location check flagged these coordinates. Please review them before building.",
      "The maps below show what each reading means for your sites.",
      shiny::tagList(
        shiny::checkboxInput("geo_confirm", if (impossible)
          paste("Build my submission with latitude and longitude corrected instead",
                "of the data that was submitted.")
          else if (ours) "I've checked the map below and these coordinates are right."
          else paste("I've checked the map and coordinates. Build my submission with",
                     "them exactly as I entered them."), value = FALSE),
        # The button says what it builds, as the buttons for the radio button
        # answers do: on an impossible latitude the tick builds the swap.
        .app_geo_ok_buttons(c(confirmed =
          if (impossible) "Confirm: build with latitude and longitude swapped"
          else if (ours) "Confirm: build with the corrected coordinates"
          else "Confirm: build with my coordinates as I entered them")))))
  }
  if (changed) {
    what <- .app_geo_change_sentence(rv$geo_transforms)
    # The cleaning step has a general note, e.g., "Corrected the coordinate to a
    # location inside the declared country (AR), by fixing the decimal place
    # and/or a missing minus sign." It is left out where the sentence above
    # already describes the repair of the same sites, so the card does not say
    # it twice.
    log_note <- if (is.null(what) && !is.null(rv$geo_transforms) &&
                    "note" %in% names(rv$geo_transforms) && nrow(rv$geo_transforms)) {
      n1 <- as.character(rv$geo_transforms$note)[1]
      if (!is.na(n1) && nzchar(n1)) n1 else NULL
    }
    # When there is no note, nothing is shown in its place: the tick below
    # already asks the submitter to check, and a line such as "Please confirm
    # the adjusted locations are right before building." above it would say the
    # same.
    return(block(
      what %||% "We adjusted your coordinates so they pass the checks.",
      log_note,
      shiny::tagList(
        shiny::checkboxInput("geo_confirm",
          "I've checked the map below and these coordinates are right.", value = FALSE),
        .app_geo_ok_buttons(c(confirmed = "Confirm: build with the corrected coordinates")))))
  }
  NULL
}

# The Confirm buttons of the coordinate decision: one for each answer. `labels`
# is named by the answer ("wgs84", "as_submitted", "swapped", or "confirmed" for
# the tick). Each button is shown only while its answer is picked (a
# conditionalPanel on the radio buttons or the tick), so picking an answer does
# not redraw the question. An answer counts only when its button is pressed (the
# geo_ok_<answer> observers). Otherwise, picking an answer would jump straight
# to the Review tab before the submitter had settled on it.
#' @noRd
.app_geo_ok_buttons <- function(labels) {
  panels <- lapply(names(labels), function(v) {
    cond <- if (identical(v, "confirmed")) "input.geo_confirm"
            else sprintf("input.geo_choice == '%s'", v)
    shiny::conditionalPanel(cond,
      shiny::actionButton(paste0("geo_ok_", v), labels[[v]],
                          icon = shiny::icon("check"), class = "btn-primary btn-sm mt-1"))
  })
  shiny::div(class = "mb-2", panels,
    shiny::div(class = "text-muted small mt-1",
      "Your answer counts once you confirm it. The Review tab then shows what is left."))
}

# The banner's pointer to the coordinate decision on the Locations tab, for a
# passing submission while that decision is open. It starts with "Confirm your
# coordinates." in bold. If the pipeline changed the coordinates, it goes on
# with what changed, in numbers (.app_geo_change_sentence), or "We changed them
# so they pass the checks." if no sentence can be built. When nothing was
# changed (e.g., sites declared as Argentina that fall in Canada), it says "Look
# at them on the map before you build." instead of claiming a change.
#' @noRd
.app_geo_confirm_lead <- function(rv) {
  changed <- .app_transforms_changed_coords(rv$geo_transforms) &&
    !isTRUE(rv$decimal_restore)
  ch <- if (changed)
    .app_geo_change_sentence(rv$geo_transforms) %||% "We changed them so they pass the checks."
  # The text does not name the check that flagged the coordinates (e.g., "The
  # country match check flagged them."), because the line above it already says
  # a location check needs an answer and the Locations tab names the check.
  why <- if (is.null(ch)) "Look at them on the map before you build."
  sprintf("<b>Confirm your coordinates.</b> %s", paste(c(why, ch), collapse = " "))
}

# The banner's side of a coordinate decision: a pointer to the tab that owns it.
# The control itself is on the Geolocation tab, between the location checks and
# the maps.
#' @noRd
.app_geo_cta <- function(lead) {
  shiny::div(class = "ab-verify-cta",
    shiny::div(class = "ab-verify-cta-text",
      shiny::icon("location-dot"), " ", shiny::HTML(lead)),
    shiny::actionLink("show_geo_maps", shiny::tagList(
      "Go to the Locations tab ", shiny::icon("arrow-right")),
      class = "ab-verify-go"))
}

# An inline "Locations tab" link that switches to that tab and scrolls to the
# maps, handled entirely client-side by the delegated .mebr-geo-link handler (see
# app_ui.R) - so it can appear any number of times (banner advisory, Findings)
# without a per-link Shiny input. Two forms: a tag for tagList contexts, and a raw
# HTML string for text built with sprintf()/HTML(). The tab is displayed as
# "Locations"; its value stays "Geolocation", which is what the handler selects.
#' @noRd
.geo_tab_link <- function(text = "Locations tab")
  shiny::tags$a(class = "mebr-geo-link", href = "#", text)
#' @noRd
.geo_tab_link_html <- function(text = "Locations tab")
  sprintf("<a class=\"mebr-geo-link\" href=\"#\">%s</a>", text)

# An inline link that switches to a named detail tab (handled by the delegated
# .mebr-tab-link click handler in app_ui.R). With `button = TRUE` it is drawn as
# a button instead, with the same class and handler (used for the Major findings
# question). It is filled in the colour the app uses for Major (`.btn-major`,
# app_ui.R), so it stands out in the banner. `scroll` is the id of the element
# to bring into view once the tab is shown, instead of the tab's own
# "<tab>_anchor". The handler waits for that element to be drawn.
#' @noRd
.app_tab_link <- function(text, tab, class = NULL, button = FALSE, scroll = NULL) {
  cls <- trimws(paste("mebr-tab-link", class %||% ""))
  if (isTRUE(button))
    shiny::tags$button(type = "button",
                       class = paste("btn btn-major btn-sm", cls),
                       `data-tab` = tab, `data-scroll` = scroll, text)
  else
    shiny::tags$a(class = cls, `data-tab` = tab, `data-scroll` = scroll, href = "#", text)
}

# The submission template is always called by this one name and linked to the
# page that hosts it, so a submitter told to check against it has something to
# click. The link opens in a new browser tab, so the results stay open here.
.APP_TEMPLATE_URL <- "https://meb-network.com/how-to-submit-data/"
#' @noRd
.app_template_link <- function(text = "the submission template")
  shiny::tags$a(href = .APP_TEMPLATE_URL, target = "_blank", text)

# Turns each "the submission template" in text written elsewhere (the glossary's
# meaning and advice for a finding) into the same link, so the Findings tab
# names the template the way the rest of the app does. Text without that phrase
# is returned unchanged.
#' @noRd
.app_link_template_text <- function(text) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) return(text)
  m <- gregexpr("[Tt]he submission template", text)[[1]]
  if (m[1] < 0L) return(text)
  len <- attr(m, "match.length")
  # One HTML string, not a tagList: tags written as separate children render with
  # a line break between them, which the browser shows as a stray space.
  out <- character(0); pos <- 1L
  for (i in seq_along(m)) {
    if (m[i] > pos) out <- c(out, htmltools::htmlEscape(substr(text, pos, m[i] - 1L)))
    out <- c(out, as.character(.app_template_link(substr(text, m[i], m[i] + len[i] - 1L))))
    pos <- m[i] + len[i]
  }
  if (pos <= nchar(text)) out <- c(out, htmltools::htmlEscape(substr(text, pos, nchar(text))))
  shiny::HTML(paste(out, collapse = ""))
}

# The coordinate decisions that are made on the Locations tab (the maps and a
# decision card on the banner), not on the Review checklist. Only the decimal
# restoration is a Review item, as it is staged through "Apply and re-check".
# This list is not read anywhere: the Locations tab badge comes from
# .app_geo_decision_pending and the decimal restore case, and "coords_changed"
# and "crs_interpretations" are not values .app_geo_build_case returns.
#' @noRd
.APP_GEO_DECISION_CASES <- c("swap_optional", "swap_impossible", "crs_wgs84",
                             "coords_changed", "crs_interpretations")

# TRUE when a geo decision belongs on the Review tab (the decimal restore only).
#' @noRd
.app_geo_is_verify_case <- function(geo_case) identical(geo_case, "decimal_restore")

# TRUE when a MAP-BASED coordinate decision (a swap, a CRS reading, coordinates
# the pipeline changed) is still unmade.
# These are resolved on the Locations tab rather than on the
# Review tab, which is why the Review checklist never listed them - and so why
# its badge undercounted what a submitter still had to do. The checklist's
# pointer row and the Locations tab's badge ask this one question, so they
# cannot disagree. The build guard and the banner ask .app_geo_decision_open,
# the same test on a passing submission only. The Review tab's own badge counts
# the questions on that tab only.
#
# The decimal restore is excluded deliberately: it IS a Review-tab item and has
# its own row there, and on a passing submission it has necessarily been
# resolved
# already (its flag is CRITICAL, so nothing still carrying it reaches a PASS).
#' @noRd
# Is there a coordinate decision still to make? ANY verdict.
#
# Split from the build gate for the same reason the unit count was: they answer
# different questions. The gate (.app_geo_decision_open, which the banner also
# reads) asks "does this stop a package", which is only
# meaningful on a submission that would otherwise pass. The badge and the
# checklist
# ask "is there something here for the submitter", and a failing
# submission has exactly the same coordinate decision waiting - it is a choice
# about their data, not something contingent on the other fixes. Asking the
# gate's
# question on their behalf is why the Review tab listed one outstanding item
# while
# the Geolocation tab showed another, with nothing joining them up.
#' @noRd
.app_geo_decision_pending <- function(rv) {
  geo_case <- .app_geo_build_case(rv$flags, rv$meta_preview)
  if (identical(geo_case, "decimal_restore")) return(FALSE)
  made <- !is.null(rv$geo_decision) && nzchar(rv$geo_decision)
  if (.app_has_major_geo_flags(rv$flags)) return(!made)
  isTRUE(.app_transforms_changed_coords(rv$geo_transforms)) &&
    !isTRUE(rv$decimal_restore) && !made
}

.app_geo_decision_open <- function(rv) {
  if (!.app_all_pass(rv$verdicts)) return(FALSE)
  geo_case <- .app_geo_build_case(rv$flags, rv$meta_preview)
  if (identical(geo_case, "decimal_restore")) return(FALSE)
  # rv, not the widget. The widget is reset by the very re-render a re-check
  # causes, so reading it here reopened a decision the submitter had made and
  # told them nothing about why.
  made <- !is.null(rv$geo_decision) && nzchar(rv$geo_decision)
  if (.app_has_major_geo_flags(rv$flags)) return(!made)
  isTRUE(.app_transforms_changed_coords(rv$geo_transforms)) &&
    !isTRUE(rv$decimal_restore) && !made
}

# TRUE once the submitter has made the coordinate decision on the Locations tab
# (the swap, the coordinate system, the tick): the answer held on rv the moment
# its Confirm is pressed. A build applies it, whichever build it is (launch_run).
#' @noRd
.app_geo_decision_made <- function(rv) {
  d <- rv$geo_decision
  !is.null(d) && length(d) == 1L && !is.na(d) && nzchar(d)
}

# Whether a build reports the coordinates as sent, leaving out the check's own
# corrections and any swap or coordinate system (mebr.geo_review_as_submitted).
#
# A report built on the data without the answers still waiting on Apply
# (`review` is TRUE, `keep_answers` is FALSE) reports the coordinates as sent.
# The exception is a coordinate answer that the submitter has confirmed on the
# Locations tab (the tick, the swap or the coordinate system). Such an answer is
# held on rv as soon as its Confirm button is pressed and counts in every build.
# Only an answer still waiting on "Apply and re-check" is left out.
#
# A review that keeps the other answers reports the coordinates as sent only
# while their decision is still open: nothing has been decided about them. If
# the report were built from the check's state instead, coordinates that are out
# of range as sent would stay deferred to a swap nobody had confirmed. A report
# on unswapped coordinates (latitude 105) would then pass. An applied decimal
# restoration is an answer about the coordinates and is kept. A package build,
# and a report for a failing file, never report them as sent.
#' @noRd
.app_geo_as_sent <- function(rv, review = FALSE, keep_answers = FALSE) {
  if (isTRUE(review) && !isTRUE(keep_answers)) return(!.app_geo_decision_made(rv))
  isTRUE(review) && .app_geo_decision_open(rv) && !isTRUE(rv$decimal_restore)
}

# The two kinds of sheet detection that do not propose another sheet type:
# uncertain sheets and duplicate sheets. They guide the submitter to the Review
# tab. An uncertain sheet is packaged under its own name and may be fine, so the
# build is held until the submitter ticks that they have checked it (a tick,
# with no re-check). A duplicate sheet must be removed or fixed; its removal is
# a tick applied through "Apply and re-check" (the verify_drop_<j> boxes).
#' @noRd
.app_verify_uncertain <- function(detections) {
  if (is.null(detections)) return(list())
  Filter(function(d) identical(d$case, "uncertain"), detections)
}
#' @noRd
.app_verify_duplicates <- function(detections) {
  if (is.null(detections)) return(list())
  Filter(function(d) identical(d$case, "duplicate"), detections)
}
#' @noRd
.app_verify_dup_count <- function(detections) length(.app_verify_duplicates(detections))
# TRUE/FALSE per uncertain item: has the submitter ticked "I've checked this, build
# as-is"? Reads the verify_ack_<j> checkbox inputs via `get`; unticked default = FALSE.
#' @noRd
.app_verify_ack_flags <- function(uncertain, get) {
  if (!length(uncertain)) return(logical(0))
  vapply(seq_along(uncertain), function(j) isTRUE(get(sprintf("verify_ack_%d", j))),
         logical(1))
}
# TRUE per uncertain item whose tick is a decision already made: ticked, and
# ticked when an Apply was pressed (rv$sheet_acks_applied, by
# .app_sheet_ack_key). The Review tab then shows it among the earlier answers,
# not as an open card with the box still ticked and open to change: the tick
# still counts for the build, as before, but it is not a question any more. A
# sheet that changed since (another name or type) has another key, so it is
# asked afresh. A step back takes the Apply back, and with it this. The record
# is not touched by this.
#' @noRd
.app_sheet_acks_settled <- function(uncertain, rv, get) {
  if (!length(uncertain)) return(logical(0))
  keys <- vapply(uncertain, .app_sheet_ack_key, character(1))
  keys %in% (rv$sheet_acks_applied %||% character(0)) &
    .app_verify_ack_flags(uncertain, get)
}
# TRUE per height card whose confirmation is a decision already made: answered
# "as recorded" (the tick, or "correct as recorded"), and answered so when an
# Apply was pressed (rv$height_picks_applied, by .app_height_pick_key). The
# Review tab then lists it among the earlier answers, not as an open card with
# the answer still open to change, as it does for an uncertain sheet
# (.app_sheet_acks_settled). The answer still counts for the build and the gate;
# it is no question any more. A card whose heights changed since (converted,
# moved) has another key and is asked afresh. A step back takes the Apply back,
# and with it this.
#' @noRd
.app_height_acks_settled <- function(hd, rv, get) {
  if (!length(hd)) return(logical(0))
  keys <- vapply(hd, .app_height_pick_key, character(1))
  keys %in% (rv$height_picks_applied %||% character(0)) &
    .app_verify_height_ack_flags(hd, get)
}
# The height cards that offer a fix (moving a sensor to the other side of the
# ground surface) as well as a confirmation. Heights that look like a unit
# mistake get no card at all: the general unit question converts all the
# heights, starting from the heights as submitted.
.APP_HEIGHT_FIX_CASES <- "sign"

# A card with a fix asks one question with two answers, "fix them" or "they are
# correct as recorded", as one group of radio buttons, verify_hpick_<j>, with
# the values "fix" and "keep". Two independent checkboxes would let both be
# ticked at once: a conversion would then be applied while the record said the
# same heights were kept as submitted, or, without an Apply, the build would go
# ahead and drop the conversion the submitter had asked for. A card with nothing
# to fix keeps one confirm box, verify_hconf_<j>. Every reader of the answer
# goes through this function, so the gate, the badge, the checklist, the Apply
# and the record all read the same answer.
#' @noRd
.app_height_answer <- function(d, j, get) {
  if (isTRUE(d$case %in% .APP_HEIGHT_FIX_CASES)) {
    a <- get(sprintf("verify_hpick_%d", j))
    if (length(a) == 1L && !is.na(a) && a %in% c("fix", "keep")) a else ""
  } else if (isTRUE(get(sprintf("verify_hconf_%d", j)))) "keep" else ""
}
# --- answers held across a re-check
# --------------------------------------------
# The sensor-height unit, the uncertain-sheet ticks and the answers on the
# height cards have to survive "Apply and re-check": most are not applied by it,
# and "metres", "mm" or a card's "fix" are applied by it and then cleared.
# They are therefore held on rv (the comment on heights_unit_answer in rv
# says why). Below are the keys they are held under, and .app_answer, the one
# function that every gate, count and record reads them through.

# The words of an uncertain sheet's tick, which the record of the tick gives as
# its answer (.app_submitter_confirmations).
#' @noRd
.app_sheet_ack_label <- function(sheet)
  sprintf("I've checked the ‘%s’ sheet and want to build the package as it is", sheet)

# What an uncertain-sheet tick is about: the sheet, by its name and the type it
# is named as. A sheet renamed or retyped since is a different question.
#' @noRd
.app_sheet_ack_key <- function(d)
  paste(d$case %||% "", d$sheet %||% "", d$named %||% "", sep = "|")

# What a height card's answer is about: its case, the sensors and the values it
# shows. A card that comes back the same after a re-check keeps its answer; one
# whose heights have changed (converted, moved) is a new question.
#' @noRd
.app_height_pick_key <- function(d) {
  v <- suppressWarnings(as.numeric(d$values %||% numeric(0)))
  paste(d$case %||% "", d$n %||% NA,
        paste(sort(as.character(d$rdis %||% character(0))), collapse = ","),
        paste(format(sort(v), digits = 15, trim = TRUE), collapse = ","), sep = "|")
}

# The held card answers with `key` set to `a` ("fix" or "keep"), or removed for
# NA.
#' @noRd
.app_pick_set <- function(picks, key, a) {
  p <- picks %||% character(0)
  p <- p[names(p) != key]
  if (length(a) == 1L && !is.na(a) && a %in% c("fix", "keep")) p[[key]] <- a
  if (length(p)) p else NULL
}

# The held card answers without the staged fixes, which an Apply applies and a
# step back throws away.
#' @noRd
.app_pick_drop_fixes <- function(picks) {
  p <- picks %||% character(0)
  p <- p[p != "fix"]
  if (length(p)) p else NULL
}

# TRUE when widget `id` now reports a value other than the one last taken from
# it, and remembers the new value. Ids are positional, and after the cards are
# redrawn the server still holds the old value for each id, so a value that has
# not changed is not a new answer.
#' @noRd
.app_answer_changed <- function(seen, id, v) {
  if (exists(id, envir = seen, inherits = FALSE) &&
      identical(get(id, envir = seen, inherits = FALSE), v)) return(FALSE)
  assign(id, v, envir = seen)
  TRUE
}

# The submitter's answer to widget `id`, as the gates, the counts, the
# checklist, the Apply and the record read it. Held answers are used for the
# sensor-height unit ("heights_unit") and for the DOI question ("verify_doi",
# and "verify_doi_which" for the DOI picked under "Yes"). They are also used for
# an uncertain-sheet tick ("verify_ack_<j>") and a height card
# ("verify_hpick_<j>", "verify_hconf_<j>"), which are read against the sheet or
# card now at position j. Every other widget is read with `live(id)`, and its
# answer is the one an Apply applies.
#' @noRd
.app_answer <- function(rv, id, live = function(id) NULL) {
  if (identical(id, "heights_unit")) return(rv$heights_unit_answer)
  # The DOI question's answer and the DOI picked under "Yes" are held answers as
  # well, like the sensor-height unit answer above.
  if (identical(id, "verify_doi")) return(rv$doi_answer)
  if (identical(id, "verify_doi_which")) return(rv$doi_which)
  m <- regmatches(id, regexec("^verify_(ack|hpick|hconf)_([0-9]+)$", id))[[1]]
  if (length(m) != 3L) return(live(id))
  j <- as.integer(m[3])
  if (identical(m[2], "ack")) {
    unc <- .app_verify_uncertain(rv$sheet_detections)
    return(j <= length(unc) &&
             .app_sheet_ack_key(unc[[j]]) %in% (rv$sheet_acks %||% character(0)))
  }
  hd <- .app_active_height_detections(
    if (.app_all_pass(rv$verdicts)) rv$height_detections else list(),
    rv$sensor_height_convert)
  a <- if (j <= length(hd))
    unname((rv$height_picks %||% character(0))[.app_height_pick_key(hd[[j]])])
    else NA_character_
  if (identical(m[2], "hconf")) return(identical(a, "keep"))
  if (length(a) != 1L || is.na(a)) NULL else a
}

# TRUE/FALSE per height card: has the submitter confirmed the heights are correct
# as recorded? Reads the card's answer via `get`.
#' @noRd
.app_verify_height_ack_flags <- function(hd, get) {
  if (!length(hd)) return(logical(0))
  vapply(seq_along(hd), function(j) identical(.app_height_answer(hd[[j]], j, get), "keep"),
         logical(1))
}
# How many height items are still unconfirmed: each confirmation card without a
# tick mark, plus the unit question for all heights when the submission has
# heights whose unit is not confirmed as centimetres. `unit` is the value of the
# heights_unit radio button, and only "cm" settles the question. "metres" and
# "mm" set up a conversion of all heights, which stays pending until it is
# applied and the re-check confirms cm. "unsure" or no answer also stays
# pending. Zero means the height gate is satisfied.
#' @noRd
.app_height_pending <- function(hd, has_heights, h_on, unit, converted = FALSE) {
  n_cards <- if (!length(hd)) 0L else sum(!h_on)
  # An applied blanket convert answers the unit question (the values are now cm),
  # so it satisfies the unit part exactly like picking "cm".
  unit_ok <- identical(unit, "cm") || isTRUE(converted)
  n_cm    <- if (isTRUE(has_heights) && !unit_ok) 1L else 0L
  n_cards + n_cm
}
# Like .app_unit_unanswered, this counts what the submitter has not answered at
# all, not what is still unresolved. "Not sure, or mixed" is an answer, because
# it leads to the report and workbook, and so are "metres" and "mm". The
# conversion they set up is counted once, as the Apply still to press (see
# .app_review_badge_count). This way, a pending conversion and a ticked sheet
# waiting on the same button do not count as two. `h_on` is TRUE for each card
# that is answered either way.
#' @noRd
.app_height_unanswered <- function(hd, has_heights, h_on, unit, converted = FALSE) {
  n_cards <- if (!length(hd)) 0L else sum(!h_on)
  settled <- isTRUE(unit %in% c("cm", "unsure", "metres", "mm")) || isTRUE(converted)
  n_cm    <- if (isTRUE(has_heights) && !settled) 1L else 0L
  n_cards + n_cm
}
# The conversion that the unit answer asks for: "all_m" for metres or "all_mm"
# for millimetres, both of which convert all the heights and not only one that
# looks wrong, or character(0) for any other answer.
#' @noRd
.app_height_unit_convert <- function(unit) {
  switch(unit %||% "", metres = "all_m", mm = "all_mm", character(0))
}
# The unit that the currently applied conversion of all heights (from
# sensor_height_convert) started from, for the note about undoing the
# conversion. NULL when no such conversion is applied.
#' @noRd
.app_applied_unit <- function(cases) {
  if ("all_m" %in% cases) "metres" else if ("all_mm" %in% cases) "millimetres" else NULL
}
# The conversion of all heights that the height unit answer stages, which the
# badge and the footer's Apply button count. It is read only while no such
# conversion is applied. Once one is, the question leaves the card, but Shiny
# keeps an input's value after its control is gone, so the radio button's last
# answer (e.g., "metres") stays on the server: the reset sent with the Apply
# arrives while the cards are replaced by the busy panel and never reaches the
# radio button. Counting that stale answer would keep the badge at 1 and an
# Apply that does nothing enabled after the conversion was done.
#' @noRd
.app_staged_unit_convert <- function(sensor_height_convert, unit) {
  if (!is.null(.app_applied_unit(sensor_height_convert))) return(character(0))
  .app_height_unit_convert(unit)
}

# --- the unit questions ------------------------------------------------------
# A submission cannot be published with a unit we do not know. The unit is what
# tells a reader what the numbers mean, so a blank one leaves the record
# meaningless and a wrong one has every value read at the wrong scale.
# detect_unit_confirmations works out which groups of sensors need asking about
# and what their own values suggest; the helpers here turn that into a question,
# an answer, and a gate.
#
# Each answer is keyed by the group the question was asked about, which is the
# measurement together with its state. .apply_unit_answers writes against the
# same key, so the card and the pipeline cannot disagree about what a question
# covered.
#' @noRd
.app_unit_key <- function(d) paste0(d$measurement, "|", d$state)

# The live answer to each unit question, in card order: the chosen unit, the
# literal "unknown" for "I don't know", or "" for a question not answered yet.
# The cards, the checklist, the badge and the footer all read this one result,
# so they cannot disagree. The build gate does not read it: there an answer
# counts only once it is applied (see .app_units_gate_open).
#' @noRd
.app_unit_picks <- function(ud, get) {
  if (!length(ud)) return(character(0))
  vapply(seq_along(ud), function(j) {
    a <- get(sprintf("verify_unit_%d", j))
    if (is.null(a) || !length(a)) "" else as.character(a)[1]
  }, character(1))
}
# How many questions the submitter has not answered at all. "I don't know" is a
# real answer with its own outcome (the report and workbook instead of a
# package), so it is not counted as waiting on the submitter.
#
# This is the badge's rule, not the gate's; the badge applies it per question in
# .app_review_items, and only the tests call this function. Using one number for
# both would
# leave a submitter who answered honestly with "1 to resolve" for the rest of
# the session, beside a banner offering a build, because the count could never
# reach zero: the only answer they had is one the pipeline cannot write.
#' @noRd
.app_unit_unanswered <- function(picks) sum(!nzchar(picks))
#' @noRd
.app_units_unknown <- function(picks) any(picks == "unknown")
# The answers as mdb_config(unit_answers=) takes them. "I don't know" is dropped
# because there is no unit to write. It is still recorded:
# .app_submitter_confirmations reads it from the picks, not from this vector.
#' @noRd
.app_unit_answers_vec <- function(ud, picks) {
  keep <- nzchar(picks) & picks != "unknown"
  if (!any(keep)) return(character(0))
  stats::setNames(picks[keep], vapply(ud[keep], .app_unit_key, character(1)))
}
# TRUE while a unit question holds back a submission that would otherwise be
# submittable. Only a PASS is gated: on a FAIL the build produces the review
# files rather than a package, and blocking that would take away the one output
# that shows the submitter what to fix. The cards are shown on either verdict,
# so a failing submission can still answer and re-check, which is the way out
# once a missing unit is itself a blocking finding.
#
# A question that is still detected is still open, whatever its card holds. A
# unit answer changes the data, so like a sheet type or a height conversion it
# takes effect through "Apply and re-check", after which the answered group is
# no longer detected. Counting a picked but unapplied unit as resolved would let
# the build go ahead, but the build uses only applied answers (rv$unit_answers),
# so the package would be made with the unit still blank. `get` is unused and
# kept so every gate takes the same arguments.
#' @noRd
.app_units_gate_open <- function(rv, get = NULL) {
  if (!.app_all_pass(rv$verdicts)) return(FALSE)
  length(rv$unit_detections %||% list()) > 0L
}

# The CRITICAL findings a submitter can clear without touching their file, by
# answering a question on the Review tab: the unit question, the licence one,
# and the missing sensor height.
.APP_UNIT_ANSWERABLE_CRITICALS <- c("MC_UNIT_MISSING", "MC_UNIT_MEASUREMENT_MISMATCH")
.APP_LICENCE_ANSWERABLE_CRITICALS <- "LICENCE_NOT_ACCEPTED"
.APP_HEIGHT_ANSWERABLE_CRITICALS <- "MC_HEIGHT_MISSING"
# The repeated identifiers, answerable only when every one of them is a campaign
# case the question covers: a repeat for any other reason stays in the file.
.APP_CAMPAIGN_ANSWERABLE_CRITICALS <- "CROSSREF_DUPLICATE_KEY"
# Two sensors with the same measurements. The question covers every pair that is
# still Critical, so answering it can always clear the finding for the pairs
# that are not copies. Unlike the other questions, a real copy needs the file to
# be corrected, and the texts that point to this question say so.
.APP_COPY_ANSWERABLE_CRITICALS <- "TS_DUPLICATE_SERIES"

# TRUE when the campaign question covers every repeated identifier of the file,
# so a "yes" clears CROSSREF_DUPLICATE_KEY.
#' @noRd
.app_campaign_covers_all <- function(cd) {
  cd <- cd %||% list()
  length(cd) > 0L && (attr(cd, "n_repeated") %||% length(cd)) <= length(cd)
}
# The two Critical findings raised by a dropped decimal in projected coordinates
# (e.g., 5282521,49 read as 528252149). "Use the restored coordinates" adds the
# restore to the Review tab, and "Apply and re-check" there clears both. They
# count as answerable only while .app_restore_open() is TRUE.
.APP_RESTORE_ANSWERABLE_CRITICALS <- c("GEO_CRS_MISMATCH", "GEO_RANGE_VIOLATION")

# TRUE while the decimal restoration is on offer, is not yet applied, and would
# place every site. A site it cannot place stays as submitted and stays flagged,
# so only when every site can be placed does applying it clear all the Criticals
# it is meant to clear. Always FALSE for a REJECTED file. This is the same test
# as the "decimal_restore" case of .app_geo_build_case, but read from one
# preview of the Metadata (rv$meta_preview).
#' @noRd
.app_restore_open <- function(rv) {
  if (isTRUE(rv$decimal_restore)) return(FALSE)
  v <- rv$verdicts
  if (!length(v) || any(v == "REJECTED", na.rm = TRUE)) return(FALSE)
  if (!.app_flag_has(rv$flags, "GEO_CRS_MISMATCH")) return(FALSE)
  wc <- .app_wgs84_coords(rv$meta_preview)
  if (is.null(wc) || isTRUE(wc$looks_like_degrees)) return(FALSE)
  p <- tryCatch(.app_decimal_restore_preview(rv$meta_preview), error = function(e) NULL)
  !is.null(p) && identical(as.integer(p$n_unresolved), 0L)
}

# Which kinds of question are open ("unit", "licence", "height", "coordinates",
# "campaigns", "copies"), when every Critical finding is one that an open
# question can clear; character(0) otherwise. A REJECTED file always gets
# character(0).
#
# This decides what the banner offers for a failing submission. Offering the
# report and workbook as the headline action is right when the submitter has to
# edit the file, but wrong when the only thing in the way is a question the app
# is about to ask: the banner would say "Correct your file and upload it again"
# over findings the app is offering to resolve. A mixed submission keeps the
# report, because answering will not change its verdict. Answerable does not
# mean the file will then pass: some answers (e.g., "I don't know" for a unit)
# leave the finding Critical.
#
# A finding counts only while its own question is open (a unit finding with no
# unit question has nowhere to be answered). The kinds are:
# - unit: MC_UNIT_MISSING, MC_UNIT_MEASUREMENT_MISMATCH, and SCHEMA_EMPTY_COLUMN
#   on the UNIT column only: a unit blank on every row is dropped on load
#   (clean_ghosts), so it arrives as an empty column. On other columns that
#   finding has to be fixed in the file.
# - licence: LICENCE_NOT_ACCEPTED.
# - height: MC_HEIGHT_MISSING, including a height that is not a single number
#   (e.g., "from -10 to -20"); the question shows the value.
# - coordinates: GEO_CRS_MISMATCH and GEO_RANGE_VIOLATION from a dropped decimal
#   in projected coordinates, only when the restore places every site
#   (.app_restore_open). "Use the restored coordinates" clears both, once "Apply
#   and re-check" applies it.
# - campaigns: CROSSREF_DUPLICATE_KEY, only when the campaign question covers
#   every repeated Raw_data_identifier (.app_campaign_covers_all).
# - copies: TS_DUPLICATE_SERIES. The question covers every pair that is still
#   Critical; a real copy has to be corrected in the file.
#' @noRd
.app_answerable_topics <- function(rv) {
  # A rejected file: no answer changes its verdict until it can be read.
  if (.app_review_withheld(rv$verdicts)) return(character(0))
  has_unit <- length(rv$unit_detections %||% list()) > 0L
  has_lic  <- length(rv$licence_detections %||% list()) > 0L
  has_height <- length(rv$missing_height_detections %||% list()) > 0L
  has_restore <- .app_restore_open(rv)
  has_camp <- .app_campaign_covers_all(rv$campaign_detections)
  has_copy <- length(rv$dup_series_detections %||% list()) > 0L
  # No open question means nowhere to send them, whatever the flags say.
  if (!has_unit && !has_lic && !has_height && !has_restore && !has_camp && !has_copy)
    return(character(0))
  fl <- rv$flags
  if (is.null(fl) || !is.data.frame(fl) || !nrow(fl)) return(character(0))
  if (!all(c("severity", "flag_code") %in% names(fl))) return(character(0))
  crit <- fl[toupper(trimws(as.character(fl$severity))) == "CRITICAL", , drop = FALSE]
  if (!nrow(crit)) return(character(0))
  col <- if ("column" %in% names(crit))
    toupper(trimws(as.character(crit$column))) else rep(NA_character_, nrow(crit))
  unit_ok <- crit$flag_code %in% .APP_UNIT_ANSWERABLE_CRITICALS |
    (crit$flag_code == "SCHEMA_EMPTY_COLUMN" & !is.na(col) & col == "UNIT")
  lic_ok <- crit$flag_code %in% .APP_LICENCE_ANSWERABLE_CRITICALS
  height_ok <- crit$flag_code %in% .APP_HEIGHT_ANSWERABLE_CRITICALS
  restore_ok <- crit$flag_code %in% .APP_RESTORE_ANSWERABLE_CRITICALS
  camp_ok <- crit$flag_code %in% .APP_CAMPAIGN_ANSWERABLE_CRITICALS
  copy_ok <- crit$flag_code %in% .APP_COPY_ANSWERABLE_CRITICALS
  if (!all((has_unit & unit_ok) | (has_lic & lic_ok) | (has_height & height_ok) |
           (has_restore & restore_ok) | (has_camp & camp_ok) | (has_copy & copy_ok)))
    return(character(0))
  c(if (has_unit) "unit", if (has_lic) "licence", if (has_height) "height",
    if (has_restore) "coordinates", if (has_camp) "campaigns", if (has_copy) "copies")
}

# TRUE when every critical finding is a question the app can ask; see
# .app_answerable_topics.
#' @noRd
.app_criticals_all_answerable <- function(rv) length(.app_answerable_topics(rv)) > 0L

# The findings that say a check was not run on the whole file: CHECK_NOT_RUN (a check
# that stopped with an error) and TS_DUPLICATE_TIMEFRAME_NOT_RUN (the 30,000-pair
# limit).
.APP_NOT_RUN_CODES <- c("CHECK_NOT_RUN", "TS_DUPLICATE_TIMEFRAME_NOT_RUN")

# TRUE when the file has Critical findings and all of them are in
# .APP_NOT_RUN_CODES. Then nothing in the file is known to be wrong, so the
# usual FAIL banner ("A few things to fix", "Correct your file") would send the
# submitter to their file over a problem that is not in it. With any other
# Critical finding present, the usual FAIL banner stays.
#' @noRd
.app_criticals_all_not_run <- function(fl) {
  if (is.null(fl) || !is.data.frame(fl) || !nrow(fl) ||
      !all(c("severity", "flag_code") %in% names(fl))) return(FALSE)
  crit <- toupper(trimws(as.character(fl$severity))) %in% "CRITICAL"
  any(crit) && all(fl$flag_code[crit] %in% .APP_NOT_RUN_CODES)
}

# The subtitle of the banner for that case (see .app_criticals_all_not_run). It
# has the contact address, written as the app writes it everywhere with
# .mdb_contact(), and the run reference. The words " and mention reference" are
# left out where the run has no reference.
#' @noRd
.app_not_run_subtitle <- function(contact, reference = NULL) {
  has_ref <- is.character(reference) && length(reference) == 1L && !is.na(reference) &&
    nzchar(trimws(reference))
  paste0("A check could not be run on your whole file, so it has not been fully checked. ",
         "Please contact the MDB team (", contact, ")",
         if (has_ref) paste0(" and mention reference ", trimws(reference)),
         ", so we can look into it.")
}

# How many questions are open on the Review tab whose answer can clear a
# Critical finding. The decimal restoration is counted too: it is listed on the
# Review tab but answered on the Locations tab.
#' @noRd
.app_n_answerable_questions <- function(rv)
  length(rv$unit_detections %||% list()) + length(rv$licence_detections %||% list()) +
    length(rv$missing_height_detections %||% list()) + as.integer(.app_restore_open(rv)) +
    as.integer(length(rv$campaign_detections %||% list()) > 0L) +
    as.integer(length(rv$dup_series_detections %||% list()) > 0L)

# --- the missing-height question ---------------------------------------------
# A sensor whose measurement needs a height but has none gets a Critical
# MC_HEIGHT_MISSING. If all such sensors sit at one height, the submitter can
# enter it on the card: one number in centimetres, with the template's sign
# (negative below the soil surface). If they differ, or the height is not known,
# the submitter says they will add the heights to their file.
#
# The number is handled like a unit answer: typed on the card, stored on rv (the
# session's state) as rv$height_answer once applied, sent as
# mdb_config(height_answer =) and written into the empty heights only, after
# which the re-check no longer asks. A temperature or humidity sensor that then
# sits above 0 goes through the shielding check like any other sensor
# (SENSOR_SHIELDING_MISSING, Critical, when its SENSOR_SHIELDING is empty), so
# the card says beforehand what a height above 0 will ask for.

# The card has one radio button, verify_height_choice, with two answers. "fill"
# means that all the sensors sit at one height, which is typed in the box below
# it. "file" means that the height is not known or differs between sensors, and
# that the submitter will add the heights to the file. "file" changes nothing:
# MC_HEIGHT_MISSING stays Critical and the verdict stays FAIL, but the question
# counts as answered, like "No, or I am not sure: I'll correct my file" on the
# copied-series card. The answer is read live from the radio button, as that one
# is, and recorded the same way (.app_submitter_confirmations).

# The live answer to the question's radio: "fill", "file", or "" when none is
# picked or no question is open (a stale value from an earlier question must not
# count as an answer to nothing).
#' @noRd
.app_height_choice <- function(hq, get) {
  if (!length(hq)) return("")
  v <- get("verify_height_choice")
  if (length(v) == 1L && !is.na(v) && v %in% c("fill", "file")) as.character(v) else ""
}
# The live text in the height box, or "" when no question is open (a stale
# value from an earlier question must not count as an answer to nothing). The
# box is an answer only while the radio is on "fill it in here": text left in it
# after the other answer was picked is nothing the submitter gave.
#' @noRd
.app_height_text <- function(hq, get) {
  if (!length(hq)) return("")
  if (!identical(.app_height_choice(hq, get), "fill")) return("")
  v <- get("verify_height_value")
  if (is.null(v) || !length(v) || is.na(v[1])) "" else trimws(as.character(v[1]))
}
# The height as a number, or NA when the text is not a single number. Units,
# ranges and words are refused, so "5 cm" or "10-20" never becomes a height
# nobody typed. A comma is refused too: "1,000" means a thousand to some people
# and one to others. The check also treats a file's own "15,5" as a height that
# is not a single number (.mc_height_state), so the box must not accept in the
# app what the check refuses in the file.
#' @noRd
.app_parse_height <- function(x) {
  x <- trimws(as.character(x %||% ""))
  if (length(x) != 1L || is.na(x) ||
      !grepl("^[-+]?([0-9]+([.][0-9]*)?|[.][0-9]+)$", x)) return(NA_real_)
  v <- suppressWarnings(as.numeric(x))
  if (is.finite(v)) v else NA_real_
}
# What the height box holds, as Apply would take it: list(value, problem, kind).
# `value` is the height to write, or NA. `problem` is the message for the
# submitter when what was typed cannot be applied (NULL when the box is empty or
# fine), and `kind` says which kind of problem it is ("number" or "side"). A
# height on the wrong side of the soil surface for some of the sensors that the
# question `d` covers is refused like text. One height has to fit all of them
# (.dh_height_clash); e.g., a soil-moisture sensor 150 cm above ground is not a
# height anyone can enter for it. The checklist, the footer, the badge and Apply
# all read this, so they agree.
#' @noRd
.app_height_reading <- function(text, d = NULL) {
  ok <- list(value = NA_real_, problem = NULL, kind = NULL)
  x <- trimws(as.character(text %||% ""))
  if (length(x) != 1L || is.na(x) || !nzchar(x)) return(ok)
  h <- .app_parse_height(x)
  if (is.na(h) && grepl("^[-+]?[0-9.,]+$", x) && grepl(",", x, fixed = TRUE))
    return(list(value = NA_real_, kind = "number", problem = paste(
      "Write the number without a comma, with a point for decimals, such as 15.5",
      "or 1000.")))
  if (is.na(h))
    return(list(value = NA_real_, kind = "number", problem = paste(
      "That is not a number. Enter one number in centimetres, such as -5 or 150.")))
  clash <- .dh_height_clash(d$types %||% integer(0), h)
  if (length(clash)) {
    n <- sum(clash)
    who <- if (n == 1L) sprintf("your %s sensor", names(clash))
           else sprintf("your %s sensors",
                        sub(", ([^,]*)$", " and \\1", .dh_types_label(clash)))
    above <- h > 0
    return(list(value = NA_real_, kind = "side", problem = sprintf(paste(
      "A height %s 0 cannot be right for %s: %s sit %s the soil surface. Enter",
      "0 or %s, or add the heights to your file and upload it again."),
      if (above) "above" else "below", who,
      if (above) "soil sensors" else "air sensors",
      if (above) "at or below" else "at or above",
      if (above) "less" else "more")))
  }
  list(value = h, problem = NULL, kind = NULL)
}
# "15", "-5", "2.5": a height as the record and the checklist print it.
#' @noRd
.app_height_fmt <- function(h) .dh_fmt(h)
# The question as the card asks it, stating only the problem: "{n} sensors have
# no height." or "One sensor has no height." The two ways to answer it are the
# labels of the radio buttons. In the record of answers this text is the
# question given for the answer that changes nothing.
#' @noRd
.app_height_question <- function(d) {
  n <- d$n %||% 0L
  if (n == 1L) return("One sensor has no height.")
  sprintf("%s sensors have no height.", format(n, big.mark = ","))
}
# The two answers of the radio buttons for the `n` sensors the question covers,
# named by their values "fill" and "file".
#' @noRd
.app_height_choice_labels <- function(n) {
  if (identical(as.integer(n %||% 0L), 1L))
    c(fill = "Fill in its height here:",
      file = "I don't know the height: I'll add it to my file")
  else
    c(fill = "If all sensors have the same sensor height, fill it in here:",
      file = paste("I don't know the height, or these sensors have varying heights:",
                   "I'll add the heights to my file"))
}
# What the record and the checklist row under it say for the second answer, for
# the `n` sensors the question covers.
#' @noRd
.app_height_in_file_result <- function(n) {
  if (identical(as.integer(n %||% 0L), 1L))
    "Nothing in your file changed; the height is still missing."
  else "Nothing in your file changed; the heights are still missing."
}
# The footer's line after the second answer, for `n` sensors. When no other
# question is open (`others` is FALSE) there is nothing to apply; when others
# are open, they can still be answered and applied.
#' @noRd
.app_height_footer_line <- function(n, others = FALSE) {
  one <- identical(as.integer(n %||% 0L), 1L)
  what <- if (one) "height" else "heights"
  if (isTRUE(others))
    sprintf(paste("You chose to add the %s to your file. You can still answer the other",
                  "questions above and apply them, or build the report and workbook now."),
            what)
  else
    sprintf(paste("You chose to add the %s to your file, so there is nothing to apply here.",
                  "You can build the report and workbook now, and upload your file again",
                  "once the %s %s in it."),
            what, what, if (one) "is" else "are")
}

# The note on what a height above 0 brings with it. It is about the `shield`
# sensors, the temperature or humidity sensors with no SENSOR_SHIELDING among
# the `n` sensors that have no height. Above ground, a radiation shield changes
# the measurements, so the next check asks whether such a sensor has one
# (SENSOR_SHIELDING_MISSING, Critical), and the submitter answers that in the
# file. The note is shown only on a question that accepts a height above 0,
# which is a question whose side is not "below" (see
# .app_verify_card_missing_height).
#' @noRd
.app_height_shield_note <- function(n, shield) {
  sprintf(paste("%s with no SENSOR_SHIELDING. If you enter a height above 0, %s",
                "above ground, where a radiation shield changes the measurements, so",
                "the next check asks whether %s one. You add that in your file."),
          .app_shield_who(n, shield), if (shield == 1L) "it is" else "they are",
          if (shield == 1L) "it has" else "they have")
}

# "It is a temperature or humidity sensor", "3 of them are ...": which of the `n`
# sensors a shielding note is about.
#' @noRd
.app_shield_who <- function(n, shield) {
  if (shield == n) {
    if (n == 1L) "It is a temperature or humidity sensor"
    else "They are temperature or humidity sensors"
  } else if (shield == 1L) "One of them is a temperature or humidity sensor"
  else sprintf("%s of them are temperature or humidity sensors",
               format(shield, big.mark = ","))
}

# The same kind of note for a card that offers to move heights to the other side
# of the soil surface (the "sign" case), when the move would put `shield` of its
# `n` sensors above ground with no SENSOR_SHIELDING. It is given before the
# move, because the move turns a passing file into one that needs changes until
# the file gives a SENSOR_SHIELDING. NULL when no sensor would be affected.
#' @noRd
.app_sign_shield_note <- function(n, shield) {
  if (!length(shield) || is.na(shield) || shield < 1L) return(NULL)
  sprintf(paste("%s with no SENSOR_SHIELDING. Moved above ground, %s where a",
                "radiation shield changes the measurements, so the next check asks",
                "whether %s one, and your submission needs changes until you add",
                "that in your file."),
          .app_shield_who(n, shield), if (shield == 1L) "it is" else "they are",
          if (shield == 1L) "it has" else "they have")
}

# The sensors the height question covers, as a small table built from their
# Metadata rows (`d$rows`). The rows are read from `meta`, the Metadata preview
# the app holds. The columns are Row, the row number in the Metadata tab of the
# review workbook; meta_id, the template's own name for the column, read from
# the Metadata sheet's meta_id column; Raw_data_identifier; Site (SITE_ID);
# Logger (LOGGER_CODE); Sensor (SENSOR_CODE); and Measurement
# (MICROCLIMATE_MEASUREMENT). A cell is empty where the column is missing or the
# row gives nothing.
#
# Every sensor is listed, in the workbook's row order. Past `scroll_after` rows
# the table sits in a box about that many rows high that scrolls, with its
# header staying in view. Listing only the first rows would hide sensors of
# another type (e.g., if the first ten sensors in a file are all soil moisture
# sensors, the temperature sensors stay out of sight). NULL when there is no
# Metadata to read the rows from, or the rows are not in it.
#' @noRd
.app_height_missing_table <- function(d, meta, scroll_after = 10L) {
  rows <- suppressWarnings(as.integer(d$rows %||% integer(0)))
  if (!length(rows) || !is.data.frame(meta) || !nrow(meta)) return(NULL)
  if (anyNA(rows) || any(rows < 1L) || any(rows > nrow(meta))) return(NULL)
  rows <- sort(rows)
  # The preview's column names are put in the template's form so they can be
  # matched. This means upper case, each run of characters other than letters
  # and digits replaced by one underscore, and any leading or trailing
  # underscore dropped (e.g., one left by a trailing "*").
  canon <- gsub("^_+|_+$", "", toupper(gsub("[^A-Za-z0-9]+", "_", trimws(names(meta)))))
  cell <- function(name) {
    k <- match(name, canon)
    v <- if (is.na(k)) rep("", length(rows)) else as.character(meta[[k]])[rows]
    v[is.na(v)] <- ""
    trimws(v)
  }
  scrolls <- length(rows) > as.integer(scroll_after)
  cols <- list(Row = as.character(rows + .REVIEW_TAB_HEADER_ROW))
  cols[[.META_ID_LABEL]] <- cell("META_ID")
  cols <- c(cols, list(Raw_data_identifier = cell("RAW_DATA_IDENTIFIER"),
               Site = cell("SITE_ID"), Logger = cell("LOGGER_CODE"),
               Sensor = cell("SENSOR_CODE"),
               Measurement = cell("MICROCLIMATE_MEASUREMENT")))
  # A header that stays in view when the box scrolls.
  th <- function(t) shiny::tags$th(t, style = paste0(
    "padding:3px 12px 3px 0;font-weight:600;text-align:left;",
    if (scrolls) "position:sticky;top:0;background:var(--bs-body-bg);"))
  td <- function(t) shiny::tags$td(t, style = "padding:1px 12px 1px 0;text-align:left;white-space:nowrap;")
  # Rows of a fixed height (an 18px line with 1px above and below: 20px), so ten
  # of them and the header (24px) fill 224px. The box is a little taller, so the
  # next row shows and the box reads as one that scrolls.
  tbl <- shiny::tags$table(style = "font-size:12px;line-height:18px;border-collapse:collapse;",
    shiny::tags$thead(shiny::tags$tr(lapply(names(cols), th))),
    shiny::tags$tbody(lapply(seq_along(rows), function(i)
      shiny::tags$tr(lapply(cols, function(v) td(v[i]))))))
  shiny::div(class = paste("mebr-height-missing", if (scrolls) "mebr-height-scroll"),
    style = paste0("margin:2px 0 8px; overflow-x:auto;",
                   if (scrolls) " max-height:234px; overflow-y:auto;"),
    tbl)
}

# The height question's card. It shows the problem ("{n} sensors have no
# height.") and the sensors it covers. Then come the two answers. The first is
# to fill in the height of all of them here, with the box under it, together
# with what the sign means and what a height above 0 brings with it. The second
# is "I'll add the heights to my file". The card also carries the two routes out
# that every question has.
#
# The box is empty when the card is drawn, and this card never reads the box or
# the radio buttons. The checklist, the footer and the badge read them instead,
# so typing or picking never redraws the card, which would reset the box under
# the submitter's cursor. The box and what goes with it sit in a conditional
# panel tied to the radio buttons, as the notes of the unit question do
# (heights_unit). The box appears only once "fill it in here" is picked, so
# whatever is typed in it is always an answer to that choice.
#' @noRd
.app_verify_card_missing_height <- function(d, meta = NULL) {
  border <- "padding-top:12px; border-top:0.5px solid var(--bs-border-color);"
  n <- d$n %||% 0L
  shield <- d$n_shield_open %||% 0L
  text_note <- .app_height_text_note(d)
  several_note <- .app_height_several_note(d)
  # What goes with entering a height: the box and its help line, the warning for
  # loggers with several sensors of one type (T1, T2 and T3 on a TMS-4), and what
  # a height above 0 brings with it.
  enter <- shiny::div(style = "margin:4px 0 4px 26px;",
    shiny::textInput("verify_height_value", label = "Height in centimetres",
                     value = "", placeholder = "for example -5 or 150",
                     width = "220px"),
    shiny::div(class = "text-muted", style = "font-size:12px; margin-top:-6px;",
      paste("One number, in centimetres, as in the submission template: negative",
            "below the soil surface, 0 at the surface, positive above it. We",
            "record it only for the sensors that have no height; nothing else in",
            "your file changes.")),
    if (!is.null(several_note))
      shiny::div(style = "font-size:14px; margin:6px 0 2px;", several_note),
    # A note on what a height above 0 brings with it. Temperature and humidity
    # sensors above ground need a radiation shield, so once such a sensor has a
    # height above 0 and no SENSOR_SHIELDING, the re-check reports the Critical
    # SENSOR_SHIELDING_MISSING. Saying so here means that Critical does not come
    # as a surprise. The note is shown only when the question covers such
    # sensors (d$n_shield_open is above 0), and not when it covers a soil type
    # (side "below"): the app refuses a height above 0 there, so the note would
    # contradict it.
    if (shield > 0L && !identical(d$side, "below"))
      shiny::div(class = "text-muted", style = "font-size:12px; margin-top:6px;",
                 .app_height_shield_note(n, shield)))
  shiny::div(class = "mb-3", style = border,
    shiny::div(style = "font-size:15px; font-weight:500;", .app_height_question(d)),
    if (!is.null(text_note))
      shiny::div(style = "font-size:14px; margin:2px 0;", text_note),
    shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 6px;",
      sprintf("By measurement type: %s.", .dh_types_label(d$types)),
      if (isTRUE(d$no_column)) " Your file has no SENSOR_HEIGHT column."),
    # The sensors that have no height, from their Metadata rows, so they can be
    # found without opening the data.
    .app_height_missing_table(d, meta),
    .app_height_choice_ui(n, shiny::conditionalPanel(
      "input.verify_height_choice == 'fill'", enter)),
    .app_question_routes())
}

# The question's radio buttons, with nothing picked. `under_fill` (the box and
# what goes with it) is placed directly under the first answer and above the
# second, inside the radio buttons' own group. It is inserted after the first
# option's div, not inside it, because the theme's CSS rule for radio buttons
# (`.radio input`, from bslib) applies to every input inside an option and made
# the box a blank the size of a radio button. If the first option's div cannot
# be found, `under_fill` is placed after the whole group instead.
#' @noRd
.app_height_choice_ui <- function(n, under_fill) {
  labels <- .app_height_choice_labels(n)
  rb <- shiny::radioButtons("verify_height_choice", label = NULL,
    choiceNames = unname(as.list(labels)), choiceValues = names(labels),
    selected = character(0))
  placed <- tryCatch(
    htmltools::tagQuery(rb)$find("div.radio")$filter(function(x, i) i == 1L)$after(
      under_fill)$allTags(),
    error = function(e) NULL)
  if (is.null(placed) ||
      !grepl("verify_height_value", paste(as.character(placed), collapse = ""), fixed = TRUE))
    return(shiny::tagList(rb, under_fill))
  placed
}

# The line that names the heights in the file that are not a single number,
# e.g., "2 of them give a height that is not a single number: 'from -10 to -20',
# '-35/-40'." These sensors count as missing a height, so saying "no height"
# about them alone would not be true. NULL when there are none. The values are
# only shown and never read as numbers, so nothing guesses a number from a
# range.
#' @noRd
.app_height_text_note <- function(d) {
  k <- d$n_text %||% 0L
  if (!isTRUE(k > 0L)) return(NULL)
  n <- d$n %||% 0L
  who <- if (k == n) (if (n == 1L) "It gives" else "They give")
         else sprintf("%s of them %s", format(k, big.mark = ","),
                      if (k == 1L) "gives" else "give")
  sprintf("%s a height that is not a single number: %s.", who,
          paste(sprintf("'%s'", d$text_values %||% character(0)), collapse = ", "))
}

# The line the card adds when a logger carries two or more of the sensors the
# question covers of one measurement type (n_loggers_several, from
# detect_missing_heights). Examples are T1, T2 and T3 on a TMS-4, or a depth
# profile, which one number rarely fits. The question stays; this line only says
# when to take the other route, adding the heights to the file. There is a
# one-logger form of the wording for when only one logger qualifies. NULL when
# no logger does. Like the rest of the card, it is read from the question alone,
# so typing in the box never redraws it.
.APP_HEIGHT_SEVERAL_NOTE <- paste(
  "Some loggers have several sensors with no height (such as T1, T2 and T3 on a",
  "TMS-4), which usually sit at different heights; if so, add the heights to",
  "your file instead.")
.APP_HEIGHT_SEVERAL_NOTE_ONE <- paste(
  "One logger has several sensors with no height (such as T1, T2 and T3 on a",
  "TMS-4), which usually sit at different heights; if so, add the heights to",
  "your file instead.")
#' @noRd
.app_height_several_note <- function(d) {
  k <- d$n_loggers_several %||% 0L
  if (!isTRUE(k > 0L)) return(NULL)
  if (k == 1L) .APP_HEIGHT_SEVERAL_NOTE_ONE else .APP_HEIGHT_SEVERAL_NOTE
}

# --- the licence questions ---------------------------------------------------
# MDB accepts the licences CC-BY, CC0 and C (see validate_licence.R). Any other
# licence, an empty one included, gives one Critical finding per distinct value,
# and each of those is one question on the Review tab. The submitter chooses one
# of the three, each shown with a few words on what it means. The nearest one is
# marked as suggested but is never chosen for the submitter.
#
# A licence answer is handled like a unit answer: it is picked on the card, held
# on rv (the session's state) as rv$licence_answers once applied, sent as
# mdb_config(licence_answers =) and written into the LICENCE cells, and the
# re-check no longer asks.

# The live answer to each licence question, in card order: "CC-BY", "CC0", "C",
# or "" for one not answered yet.
#' @noRd
.app_licence_picks <- function(ld, get) {
  if (!length(ld)) return(character(0))
  vapply(seq_along(ld), function(j) {
    a <- get(sprintf("verify_licence_%d", j))
    if (is.null(a) || !length(a)) "" else as.character(a)[1]
  }, character(1))
}
#' @noRd
.app_licence_unanswered <- function(picks) sum(!nzchar(picks))
# The answers as mdb_config(licence_answers =) takes them, keyed by the value
# each question was asked about ("(empty)" for no licence).
#' @noRd
.app_licence_answers_vec <- function(ld, picks) {
  keep <- nzchar(picks) & picks %in% .LICENCE_ACCEPTED
  if (!any(keep)) return(character(0))
  stats::setNames(picks[keep], vapply(ld[keep], function(d) d$key, character(1)))
}
# "CC-BY: open, with credit to the data creators", for the record of what was
# chosen.
#' @noRd
.app_licence_label <- function(lic) {
  m <- unname(.LICENCE_MEANING[lic])
  ifelse(is.na(m), lic, sprintf("%s: %s", lic, m))
}
# The question as the card asks it. For a file that gives no licence, the text
# says why a licence is needed, where the three licences come from and where to
# ask about them (.LICENCE_BLANK_WHY), in the same words the finding uses.
#' @noRd
.app_licence_question <- function(d) {
  rows <- .licence_rows(d$n_rows %||% 0L)
  if (isTRUE(d$blank))
    return(sprintf("Your file gives no licence (%s). %s", rows, .LICENCE_BLANK_WHY))
  paste(sprintf("Your file gives the licence '%s' (%s).", d$value, rows),
        "MDB accepts CC-BY, CC0 or C. Choose the one that fits your data.")
}

# The sentence after the question, saying where the three licences are set out.
# It is NULL, and so not shown at all, while the address of the agreement is not
# set (.mdb_agreement_url). This keeps a half-finished agreement from being
# promised to submitters.
#' @noRd
.app_licence_agreement_note <- function() {
  url <- .mdb_agreement_url()
  if (!nzchar(url)) return(NULL)
  # One HTML string, so no space is drawn before the full stop (the same reason as
  # the options of the licence radios below).
  shiny::HTML(paste0(" The three licences are set out in the ",
    '<a href="', htmltools::htmlEscape(url, attribute = TRUE),
    '" target="_blank" rel="noopener noreferrer">MDB data sharing agreement</a>.'))
}

# The licence on every Metadata row as the file gives it, with the people linked
# to those rows (.licence_overview), so the question can be answered without
# opening the file. It is shown on the first question only. NULL renders
# nothing.
#' @noRd
.app_licence_overview <- function(ov) {
  if (!is.data.frame(ov) || !nrow(ov)) return(NULL)
  cell <- "padding:3px 8px; border:0.5px solid var(--bs-border-color); vertical-align:top;"
  shiny::div(style = "margin:2px 0 10px;",
    shiny::div(class = "text-muted", style = "font-size:12px; margin-bottom:3px;",
               "The licence on each of your Metadata rows, as you submitted it:"),
    shiny::div(style = "overflow:auto; max-height:240px;",
      shiny::tags$table(style = "font-size:12px; border-collapse:collapse;",
        shiny::tags$thead(shiny::tags$tr(lapply(names(ov), function(n)
          shiny::tags$th(style = paste0(cell, "font-weight:500; text-align:left;"), n)))),
        shiny::tags$tbody(lapply(seq_len(nrow(ov)), function(r)
          shiny::tags$tr(lapply(unname(unlist(ov[r, ])), function(v)
            shiny::tags$td(style = cell, as.character(v)))))))))
}

# One licence question: the value the file gives, the three licences with what
# each means, the nearest one marked, and the two routes out.
#
# No radio button is ticked in advance, for the reason the unit card gives: a
# ticked one would answer the question before the submitter has read it. The
# suggestion is only a marker beside an option, not a choice.
#' @noRd
.app_verify_card_licence <- function(d, j) {
  border <- "padding-top:12px; border-top:0.5px solid var(--bs-border-color);"
  sug <- d$suggestion
  marked <- length(sug) == 1L && !is.na(sug) && sug %in% .LICENCE_ACCEPTED
  # One HTML string per option: tags written as separate children render with a
  # line break between them, which the browser shows as a stray space before the
  # colon ("CC-BY : open").
  names_ui <- lapply(.LICENCE_ACCEPTED, function(lic) shiny::HTML(paste0(
    "<b>", htmltools::htmlEscape(lic), "</b>: ",
    htmltools::htmlEscape(.LICENCE_MEANING[[lic]]),
    if (marked && identical(lic, sug))
      paste0('<span class="text-muted" style="font-size:12px;">',
             " - suggested, the nearest to what your file gives</span>"))))
  shiny::div(class = "mb-3", style = border,
    shiny::div(style = "font-size:15px; font-weight:500;", .app_licence_question(d),
               .app_licence_agreement_note()),
    shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 6px;",
      paste("The licence says what others may do with your data. We record the",
            "one you choose on these rows; nothing else in your file changes.")),
    .app_licence_overview(d$overview),
    shiny::radioButtons(sprintf("verify_licence_%d", j), label = NULL,
      choiceNames = names_ui, choiceValues = .LICENCE_ACCEPTED,
      selected = character(0)),
    .app_question_routes())
}

# --- the DOI question ----------------------------------------------------------
# When the Metadata sheet gives a valid DOI, one card per file asks whether one
# of the DOIs is the DOI of the dataset itself. No answer is ticked in advance.
# The answer changes no cell and never changes the verdict. It is not one of the
# Critical questions (.app_answerable_topics and .app_n_answerable_questions do
# not count it), and it is asked on a failing file too. An answer is required
# before the package is built (.app_doi_gate_open, used in .app_build_gate_open)
# but not before the report and workbook, and "I am not sure" counts as an
# answer. The detection and the wording are in R/dataset_doi.R.

# The distinct DOIs the question offers, in the order the file gives them.
#' @noRd
.app_doi_dois <- function(rv) as.character(rv$doi_detection$dois$doi %||% character(0))

# The answer the submitter has given, as list(kind, doi, n). `kind` is "no",
# "yes" or "unsure". `doi` is the DOI said to be the dataset's own, for "yes":
# the only DOI there is, or the one picked. `n` is how many DOIs were offered.
# NULL while there is no question or it is unanswered. A "yes" among several
# DOIs counts only once one is picked, and only while the DOI picked is one the
# file still gives.
#' @noRd
.app_doi_pick <- function(rv) {
  dois <- .app_doi_dois(rv)
  if (!length(dois)) return(NULL)
  kind <- as.character(rv$doi_answer %||% "")[1]
  if (is.na(kind) || !kind %in% .DOI_KINDS) return(NULL)
  doi <- NA_character_
  if (identical(kind, "yes")) {
    if (length(dois) == 1L) doi <- dois[1]
    else {
      w <- as.character(rv$doi_which %||% "")[1]
      if (is.na(w) || !w %in% dois) return(NULL)
      doi <- w
    }
  }
  list(kind = kind, doi = doi, n = length(dois))
}

# TRUE while the question holds the package back: a passing file whose Metadata
# gives a valid DOI and whose DOI question is not answered. Only a passing file
# is gated, as for every question here: a failing file builds the report and
# workbook, which do not depend on the answer. `get` is unused and kept so every
# gate takes the same arguments.
#' @noRd
.app_doi_gate_open <- function(rv, get = NULL)
  .app_all_pass(rv$verdicts) && length(.app_doi_dois(rv)) > 0L &&
    is.null(.app_doi_pick(rv))

# The card: the question, the DOIs with the rows that give each, and the three
# answers. With several DOIs, "Yes" asks which one under it. `kind` and `which` are
# the answer held, given back when the card is drawn again.
#' @noRd
.app_verify_card_doi <- function(det, kind = NULL, which = NULL) {
  border <- "padding-top:12px; border-top:0.5px solid var(--bs-border-color);"
  dois <- det$dois
  n <- nrow(dois)
  labels <- .doi_row_label(dois$doi, dois$n_rows)
  choices <- .doi_choices(n)
  kind <- as.character(kind %||% "")[1]
  sel_kind <- if (!is.na(kind) && kind %in% .DOI_KINDS) kind else character(0)
  which <- as.character(which %||% "")[1]
  sel_which <- if (!is.na(which) && which %in% dois$doi) which else character(0)
  yes_label <- if (n > 1L) shiny::tagList(
    choices[["yes"]],
    shiny::conditionalPanel("input.verify_doi == 'yes'",
      shiny::div(style = "margin:6px 0 2px; font-weight:400;",
        shiny::div(style = "font-weight:500; font-size:14px;", .DOI_WHICH_LABEL),
        shiny::div(style = "max-height:220px; overflow:auto;",
          shiny::radioButtons("verify_doi_which", label = NULL,
            choiceNames = as.list(labels), choiceValues = as.list(dois$doi),
            selected = sel_which)))))
    else choices[["yes"]]
  shiny::div(class = "mb-3", style = border,
    shiny::div(style = "font-size:15px; font-weight:500;", .doi_question_title(n)),
    shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 6px;",
      .doi_question_body(n)),
    shiny::div(style = "font-size:13px; margin:0 0 8px; max-height:220px; overflow:auto;",
      if (n == 1L) labels
      else shiny::tags$ul(style = "margin:0; padding-left:18px;",
                          lapply(labels, shiny::tags$li))),
    shiny::radioButtons("verify_doi", label = NULL,
      choiceNames = list(choices[["no"]], yes_label, choices[["unsure"]]),
      choiceValues = .DOI_KINDS, selected = sel_kind),
    .app_question_routes())
}

# The shared-day question, asked under the campaign question when a logger has
# measurements on a day on which one campaign ends and the next starts. There is
# one answer for the whole file, and no answer is ticked in advance. The value
# of the answer is what mdb_config(campaign_shared_day =) takes, and the record
# repeats the wording used here. The wording says "measurements", not
# "readings", as the campaign card does.
.APP_CAMPAIGN_SHARED_QUESTION <- paste(
  "Some measurements fall on a day on which one campaign ends and the next starts, so their date",
  "cannot tell which campaign they belong to. Where do they go?")
.APP_CAMPAIGN_SHARED_CHOICES <- c(
  earlier = "With the earlier campaign, the one that ends that day",
  later   = "With the later campaign, the one that starts that day",
  remove  = paste("With neither: leave them out, and end the earlier campaign the day before",
                  "and start the later one the day after"))

# TRUE when any logger the campaign question asks about has readings on a day
# two of its campaigns share, so the shared-day question is asked too.
#' @noRd
.app_campaign_needs_shared <- function(cd) {
  any(vapply(cd %||% list(), function(d) isTRUE((d$n_shared %||% 0L) > 0L), logical(1)))
}

# The shared-day answer given in an earlier step, which the app stores on the
# detections it gets back (attribute "shared_prior"). There is one answer for
# the whole file, so a logger whose shared day is asked about only later is
# covered by it instead of being asked again. A second answer would also place
# the shared days of the loggers already split again, because the answer is
# applied to every confirmed identifier on each re-check.
#' @noRd
.app_campaign_shared_prior <- function(cd) {
  p <- attr(cd, "shared_prior")
  if (length(p) == 1L && !is.na(p) && p %in% names(.APP_CAMPAIGN_SHARED_CHOICES)) p else ""
}

# The shared-day answer, read from its radio button: "earlier", "later",
# "remove", or "" while it is unanswered or not asked. Once an answer was given
# in an earlier step, that answer is returned.
#' @noRd
.app_campaign_shared_pick <- function(cd, get) {
  if (!.app_campaign_needs_shared(cd)) return("")
  prior <- .app_campaign_shared_prior(cd)
  if (nzchar(prior)) return(prior)
  a <- get("verify_campaign_shared")
  if (length(a) == 1L && !is.na(a) && a %in% names(.APP_CAMPAIGN_SHARED_CHOICES)) a else ""
}

# TRUE when the campaign question is answered "yes" but its shared-day question
# is still open. Apply is held back then, as it is for a height it cannot read,
# because applying the other answers would silently clear the "yes".
#' @noRd
.app_campaign_half <- function(cd, get) {
  a <- get("verify_campaign")
  length(a) == 1L && identical(as.character(a), "yes") && .app_campaign_needs_shared(cd) &&
    !nzchar(.app_campaign_shared_pick(cd, get))
}

# The campaign question's answer, read from its radio button: "yes", "no", or ""
# while it is unanswered or there is no question. One radio button is used for
# all the cases. A "yes" counts only once the shared-day question is answered
# too, where it is asked, because a yes alone could not be applied to those
# loggers.
#' @noRd
.app_campaign_pick <- function(cd, get) {
  if (!length(cd)) return("")
  a <- get("verify_campaign")
  if (!(length(a) == 1L && !is.na(a) && a %in% c("yes", "no"))) return("")
  if (identical(a, "yes") && .app_campaign_needs_shared(cd) &&
      !nzchar(.app_campaign_shared_pick(cd, get))) return("")
  a
}

# The campaign question's answers, as the card gives them and the record
# repeats them.
.APP_CAMPAIGN_CHOICES <- c(
  yes = "Yes, give each campaign its own Raw_data_identifier",
  no  = "No, leave them as they are (the submission stays blocked)")

# The campaign question for one identifier, as the card asks it when it is the
# only one, and as the record names it for each identifier.
#' @noRd
.app_campaign_question_one <- function(id)
  sprintf(paste("%s is one logger used in several campaigns. Give each campaign its own",
                "Raw_data_identifier?"), id)

# The identifiers a "yes" confirms, as mdb_config(campaign_split =) takes them.
#' @noRd
.app_campaign_answers_vec <- function(cd, pick) {
  if (!identical(pick, "yes") || !length(cd)) return(character(0))
  unique(vapply(cd, function(d) d$id, character(1)))
}

# One question for all the identifiers that each belong to one logger used in
# several campaigns (found by detect_campaign_split). It shows what we would
# rename, campaign by campaign, and asks yes or no. No answer is ticked in
# advance, for the reason the unit card gives. "No" changes nothing, so the
# identifiers stay a Critical finding and the submitter can give each campaign
# its own identifier in the file instead; the answer is recorded all the same.
# The card says that every campaign gets <id>_1, <id>_2, ... in date order, the
# first campaign included.
#' @noRd
.app_verify_card_campaign <- function(cd) {
  border <- "padding-top:12px; border-top:0.5px solid var(--bs-border-color);"
  cell <- "padding:3px 8px; border:0.5px solid var(--bs-border-color); vertical-align:top;"
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  n <- length(cd)
  rows <- unlist(lapply(cd, function(d) {
    cp <- d$campaigns
    lapply(seq_len(nrow(cp)), function(r) shiny::tags$tr(
      shiny::tags$td(style = cell, d$id),
      shiny::tags$td(style = cell, paste(cp$start[r], "to", cp$end[r])),
      shiny::tags$td(style = cell, if (is.na(cp$site[r])) "" else cp$site[r]),
      shiny::tags$td(style = paste0(cell, "text-align:right;"), big(cp$readings[r])),
      shiny::tags$td(style = cell, shiny::tags$b(cp$identifier[r]))))
  }), recursive = FALSE)
  n_rep <- attr(cd, "n_repeated") %||% n
  # Other repeated identifiers, counted as identifiers. n_repeated counts
  # (identifier, Sensor_code) keys, so a logger with four Sensor_codes would be
  # counted as four; the attribute n_other_ids avoids that, and n_repeated minus
  # n is only the fallback when it is missing.
  n_other <- attr(cd, "n_other_ids") %||% (n_rep - n)
  shiny::div(class = "mb-3", style = border,
    shiny::div(style = "font-size:15px; font-weight:500;",
      if (n == 1L) .app_campaign_question_one(cd[[1]]$id)
      else sprintf(paste("%d Raw_data_identifiers are each one logger used in several campaigns. Give each",
                         "campaign its own Raw_data_identifier?"), n)),
    shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 6px;",
      paste(if (n == 1L) "It is" else "Each is",
            "on several Metadata rows whose periods follow each other, and every measurement falls",
            "within those dates, or within a day of them. The measurements link to Metadata by",
            "Raw_data_identifier alone, so each campaign needs its own. We add _1, _2, \u2026 to the",
            "identifier of each campaign, in date order, on its Metadata row and on the measurements",
            "of its dates.",
            # Leaving out the measurements of a shared day is the one answer
            # that removes rows and moves dates, so this sentence does not
            # promise otherwise. It uses the words "a day shared between two
            # campaigns".
            if (.app_campaign_needs_shared(cd))
              paste("Nothing else in your file changes, unless you choose below to leave out the",
                    "measurements of a day shared between two campaigns.")
            else "Nothing else in your file changes, and no row is removed.")),
    # This part comes with examples of the other reasons and where they are
    # given. The plural wording follows the singular wording.
    if (n_other > 0L) shiny::div(class = "text-muted", style = "font-size:13px; margin:0 0 6px;",
      if (n_other == 1L)
        paste("Your file repeats 1 other Raw_data_identifier for another reason, for example on rows whose",
              "periods overlap or that have no complete start or end date; it stays in Findings, where the",
              "reason is given, and to solve it you'll need to settle it in your uploaded file.")
      else sprintf(paste("Your file repeats %d other Raw_data_identifiers for other reasons, for example on",
                         "rows whose periods overlap or that have no complete start or end date; those stay",
                         "in Findings, where the reasons are given, and to solve them you'll need to settle",
                         "them in your uploaded file."), n_other)),
    shiny::div(style = "overflow:auto; max-height:260px; margin:2px 0 10px;",
      shiny::tags$table(style = "font-size:12px; border-collapse:collapse;",
        shiny::tags$thead(shiny::tags$tr(lapply(c("Raw_data_identifier", "Campaign", "Site", "Measurements",
                                                  "Becomes"),
          function(h) shiny::tags$th(style = paste0(cell, "font-weight:500; text-align:left;"), h)))),
        shiny::tags$tbody(rows))),
    shiny::radioButtons("verify_campaign", label = NULL,
      choiceNames = unname(.APP_CAMPAIGN_CHOICES),
      choiceValues = names(.APP_CAMPAIGN_CHOICES), selected = character(0)),
    # Asked only after a "yes": with a "no" nothing is applied, so the question
    # of where the measurements of a shared day go does not arise.
    if (.app_campaign_needs_shared(cd)) shiny::conditionalPanel(
      condition = "input.verify_campaign == 'yes'",
      .app_campaign_shared_block(cd)),
    .app_question_routes())
}

# The shared-day question under the campaign question: which loggers have
# measurements on such a day, how many and on which days, and the three answers.
#' @noRd
.app_campaign_shared_block <- function(cd) {
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  and_list <- function(x) if (length(x) <= 1L) x
                          else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
  days <- function(d) {
    s <- d$shared_days %||% character(0)
    if (length(s) > 3L) paste(paste(s[1:3], collapse = ", "), "and", length(s) - 3L, "other days")
    else and_list(s)
  }
  with_shared <- Filter(function(d) isTRUE((d$n_shared %||% 0L) > 0L), cd)
  lines <- vapply(with_shared, function(d)
    sprintf("%s: %s measurement%s on %s", d$id, big(d$n_shared), if (d$n_shared == 1L) "" else "s", days(d)),
    character(1))
  shown <- utils::head(lines, 5L)
  prior <- .app_campaign_shared_prior(cd)
  shiny::div(style = "margin:8px 0 6px; padding-left:10px; border-left:2px solid var(--bs-border-color);",
    shiny::div(style = "font-size:14px; font-weight:500;", .APP_CAMPAIGN_SHARED_QUESTION),
    shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 4px;",
      paste("A logger read out and set out again on the same day records that day partly in",
            "one campaign, partly in the next, and partly in between. One answer counts for",
            "every logger below; the measurements table above leaves these measurements out.")),
    shiny::tags$ul(style = "font-size:12px; margin:0 0 6px;",
      lapply(shown, shiny::tags$li),
      if (length(lines) > 5L) shiny::tags$li(sprintf("and %d other loggers", length(lines) - 5L))),
    # Answered in an earlier step: that answer counts here too, one for the file.
    if (nzchar(prior))
      shiny::div(style = "font-size:13px;",
        sprintf("You answered this before: %s. That answer counts for these loggers too.",
                sub("^W", "w", .APP_CAMPAIGN_SHARED_CHOICES[[prior]])))
    else shiny::radioButtons("verify_campaign_shared", label = NULL,
      choiceNames = .app_campaign_shared_names(),
      choiceValues = names(.APP_CAMPAIGN_SHARED_CHOICES), selected = character(0)))
}

# The shared-day answers as the radio buttons show them: the earlier campaign is
# marked as suggested, as the licence card marks its suggestion, and no answer
# is ticked in advance. Each option is one HTML string, so no stray space is
# drawn before the marker. The record keeps the plain wording of the answers.
#' @noRd
.app_campaign_shared_names <- function() {
  lapply(names(.APP_CAMPAIGN_SHARED_CHOICES), function(k) shiny::HTML(paste0(
    htmltools::htmlEscape(.APP_CAMPAIGN_SHARED_CHOICES[[k]]),
    if (identical(k, "earlier"))
      '<span class="text-muted" style="font-size:12px;"> - suggested</span>')))
}

# --- the copied-series question ----------------------------------------------
# Two sensors are taken for a copy, which gives a Critical TS_DUPLICATE_SERIES,
# when their measurements are the same at 99% or more of the times they both
# have one. This needs at least 100 shared times and 10 distinct values (see
# validate_duplicate_series.R). Under one snow cover, two real sensors can
# record the same values, and only the submitter can know that, so the submitter
# can say so here, pair by pair. A file can hold a real copy and such a pair at
# once, which is why each pair is asked about separately. A pair answered with
# the radio button "Yes, both sensors really recorded these values" is reported
# as a Major finding instead, through mdb_config(dup_series_not_copies =), which
# validation reads, and the answer is recorded. The other radio button, "No, or
# I am not sure: I'll correct my file", changes nothing and the pair stays
# Critical, as with "No" on the campaign card; that answer is recorded too.
#
# The stored answer values do not match the wording of the radio buttons. The
# value "no" is a pair that is not a copy: both sensors recorded the values, so
# the finding becomes Major. The value "yes" is a pair that is a copy or that
# the submitter is not sure about, so it stays Critical. What an answer says
# therefore reads the other way round from its value.
.APP_DUP_SERIES_CHOICES <- c(
  no  = "Yes, both sensors really recorded these values",
  yes = "No, or I am not sure: I'll correct my file (the submission stays blocked)")
# The body text of the card. Its last sentence is about the plots under the
# pairs, so the card shows that sentence only when it shows the plots
# (.app_dup_series_body). The plots can be missing because they are switched off
# (the option mebr.app_ts_plots_at_check or the environment variable
# MEBR_APP_TS_PLOTS_AT_CHECK, see ts_previews.R) or because the check failed to
# draw them.
.APP_DUP_SERIES_BODY <- paste(
  "Two separate sensors almost never have exactly the same value at 99% or more of the times",
  "they both have a measurement, so we treat each pair as a copy, and that blocks the",
  "submission. If both sensors of a pair really recorded these values, for example under the",
  "same snow cover, please say so below. That pair then becomes Major, which does not block,",
  "and your answer is recorded in the report and workbook. The plots under the pairs show where",
  "the values are the same.")
# The body as the card shows it: the whole text with the plots, and without its last sentence
# (the one about the plots) when there are none.
#' @noRd
.app_dup_series_body <- function(plots = 0L) {
  if (plots > 0L) .APP_DUP_SERIES_BODY
  else sub(" The plots under the pairs show where the values are the same[.]$", "", .APP_DUP_SERIES_BODY)
}

# The question's title for `n` pairs.
#' @noRd
.app_dup_series_title <- function(n) {
  if (identical(as.integer(n), 1L))
    "Two sensors have the same measurements. Did both sensors really record them?"
  else sprintf(paste("%s pairs of sensors have the same measurements. Did both sensors of",
                     "each pair really record them?"),
               format(as.integer(n), big.mark = ",", scientific = FALSE, trim = TRUE))
}

# The answer given for each pair on the card, read from its radio: "yes" (a
# copy, or not sure), "no" (not a copy), or "" while it is unanswered.
#' @noRd
.app_dup_series_picks <- function(dd, get) {
  dd <- dd %||% list()
  vapply(seq_along(dd), function(j) {
    a <- get(sprintf("verify_dupser_%d", j))
    if (length(a) == 1L && !is.na(a) && a %in% names(.APP_DUP_SERIES_CHOICES)) as.character(a)
    else ""
  }, character(1))
}

# The pairs whose stored answer is `answer`, as rv$dup_series_answers holds
# them. The default is "no", a pair that is not a copy. The result is a named
# character vector: the name is the pair's key, which is what
# mdb_config(dup_series_not_copies =) takes, and the value is its two sensors as
# "A and B", the words of the record. With `answer = "yes"` it gives the pairs
# that are a copy or that the submitter is not sure about, in the same way and
# for the record.
#' @noRd
.app_dup_series_answers_vec <- function(dd, picks, answer = "no") {
  dd <- dd %||% list()
  hit <- which(as.character(picks)[seq_along(dd)] %in% answer)
  if (!length(hit)) return(character(0))
  stats::setNames(vapply(dd[hit], function(d) sprintf("%s and %s", d$a, d$b), character(1)),
                  vapply(dd[hit], function(d) d$key, character(1)))
}

# TRUE when every pair has the stored answer "yes" (the radio button "No, or I
# am not sure: I'll correct my file"): an answer, but one that changes nothing,
# so the footer offers the report rather than asking again.
#' @noRd
.app_dup_series_declined <- function(picks)
  length(picks) > 0L && all(as.character(picks) == "yes")

# One question per pair of sensors with the same measurements
# (TS_DUPLICATE_SERIES), each with the finding's line and two answers
# (.APP_DUP_SERIES_CHOICES). Their stored values are the reverse of their
# labels: "no" is "Yes, both sensors really recorded these values" (not a copy),
# "yes" is "No, or I am not sure: I'll correct my file (the submission stays
# blocked)" (a copy, or not sure). Neither answer is ticked in advance, so the
# submitter must make an informed call for every pair. With hundreds of pairs
# possible (e.g., 380), the list scrolls inside the card.
#' @noRd
.app_verify_card_dup_series <- function(dd, plots = 0L) {
  border <- "padding-top:12px; border-top:0.5px solid var(--bs-border-color);"
  pairs <- lapply(seq_along(dd), function(j) shiny::div(style = "margin:6px 0 2px;",
    shiny::div(style = "font-size:13px;", paste0(.BULLET, dd[[j]]$pair)),
    shiny::radioButtons(sprintf("verify_dupser_%d", j), label = NULL,
      choiceNames = unname(.APP_DUP_SERIES_CHOICES),
      choiceValues = names(.APP_DUP_SERIES_CHOICES), selected = character(0))))
  shiny::div(class = "mb-3", style = border,
    shiny::div(style = "font-size:15px; font-weight:500;", .app_dup_series_title(length(dd))),
    shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 6px;",
               .app_dup_series_body(plots)),
    shiny::div(style = "overflow:auto; max-height:520px; margin:2px 0 6px;", pairs),
    # The plots of these pairs, in a closed section (the check drew them,
    # ts_previews.R): they show which sensor jumps at the edges of the shared
    # period, which is what the question is about.
    if (plots > 0L) .app_dupser_plots_section(length(dd)),
    .app_question_routes())
}

# Several spellings of one unit sit in the schema vocabulary (CELSIUS, °C and C
# are one unit, not three), so fold them before offering a choice: a radio listing
# the same answer three times asks the submitter to pick a spelling rather than a
# unit. The kept spelling is the one written into METADATA.
.APP_UNIT_SPELLING <- c("°C" = "CELSIUS", "C" = "CELSIUS")
# Unit tokens as a submitter would read them. Anything not listed is offered
# under its own name, which is already readable (cm, mm, kPa).
.APP_UNIT_LABEL <- c(
  CELSIUS    = "Degrees Celsius",
  FAHRENHEIT = "Degrees Fahrenheit",
  K          = "Kelvin",
  "%"        = "Percent",
  "m3/m3"    = "A fraction (0-1)",
  Count      = "Raw counts from the logger, with no calibration applied",
  cm         = "Centimetres",
  mm         = "Millimetres",
  "mm/h"     = "Millimetres per hour",
  kPa        = "Kilopascals",
  hPa        = "Hectopascals",
  "m/s"      = "Metres per second",
  "W/m2"     = "Watts per square metre")
#' @noRd
.app_unit_label <- function(u) {
  lab <- unname(.APP_UNIT_LABEL[u])
  ifelse(is.na(lab), u, lab)
}
# The unit as written inside the record's sentence ("Set the unit of these
# sensors to X."), on the Review tab and in the PDF. Template values that are
# words would read as codes there, e.g., "CELSIUS" in capitals or "Count" in the
# middle of a sentence, so they are written out in words. The symbols (%, cm,
# m3/m3, kPa) stay as written. The data keeps the template value, and the
# transformations log keeps the exact value stored.
.APP_UNIT_IN_WORDS <- c(CELSIUS = "degrees Celsius", FAHRENHEIT = "degrees Fahrenheit",
                        K = "kelvin", Count = "raw counts")
#' @noRd
.app_unit_in_words <- function(u) {
  w <- unname(.APP_UNIT_IN_WORDS[u])
  ifelse(is.na(w), u, w)
}
# The distinct units a measurement can be reported in, as value = label pairs.
#' @noRd
.app_unit_choices <- function(allowed) {
  pref <- unname(.APP_UNIT_SPELLING[allowed])
  pref[is.na(pref)] <- allowed[is.na(pref)]
  pref <- unique(pref)
  stats::setNames(pref, .app_unit_label(pref))
}
# TRUE while any run is in flight, a re-check or a build. Both make the Review
# form stale. A re-check resets the tick marks as it applies them; their ids are
# positional, so a tick that survived would land on whatever detection appears
# at that position next. A build has already used the answers. A form left on
# screen would invite edits that cannot take effect, so the tab shows a busy
# panel instead.
#' @noRd
.app_verify_running <- function(rv) !is.null(rv$proc)

# What a build makes: "package", "report_and_workbook", or "report" (the report
# alone, for a rejected file). Once the build is done, this is read from what it
# made (rv$dl_kind and the files). While it runs, it is worked out from what was
# asked for: a package only for a package build of a passing file, the report
# alone for a rejected file. NULL when no build is running or done.
#' @noRd
.app_build_output <- function(rv) {
  if (!is.null(rv$dl_kind)) {
    if (identical(rv$dl_kind, "package")) return("package")
    return(if (.app_dl_report_only(rv)) "report" else "report_and_workbook")
  }
  if (!identical(rv$mode, "generate")) return(NULL)
  v <- rv$verdicts
  if (.app_all_rejected(v)) "report"
  else if (!isTRUE(rv$review) && length(v) && isTRUE(all(v == "PASS"))) "package"
  else "report_and_workbook"
}

# What the Review tab shows once the build is done: the submitter's decisions as
# a record rather than a form, plus the way back. `confs` is the same record
# that the PDF's "What you confirmed" section prints, so the app and the report
# cannot tell different stories. `n_back` is the number of steps on the stack.
# `built` is what the build made (.app_build_output), so the lead names that and
# does not say "Your package has been built" over a report built without one.
# `all_pass` chooses the label of the way back, as in the banner: "Back to build
# options" on a PASS, "Back to the result" otherwise.
#
# A rejected file's report prints only the answers given on the upload panel,
# the copy chosen of a sheet given twice and the roles of the files (see
# .rejection_record_entries). Its lead therefore does not say that the decisions
# are in it. With no decisions there is nothing "below" to point to and nothing
# to change, so the lead stops at what was built.
#' @noRd
.app_verify_settled_panel <- function(confs, n_back = 0L, built = "package",
                                      all_pass = FALSE) {
  rows <- .app_confirmation_lines(confs)
  # A question that was not needed is in the record but is no decision: if it is
  # the only entry, there is nothing to change. The note of "Build the report
  # and workbook anyway", which records the questions left unanswered, is no
  # decision either. This prevents the texts "These are the decisions they were
  # built from" and "Go back and change a decision" from appearing over no
  # decision at all.
  decided <- Filter(Negate(.app_is_anyway_entry), .app_decisions(confs))
  some <- length(decided) > 0L
  lead <- switch(built %||% "package",
    report_and_workbook = paste("Your report and workbook have been built.", if (some)
      paste("These are the decisions they were built from; they are also recorded",
            "in your PDF report.")),
    report = paste("Your report has been built.", if (some)
      "These are the decisions you made before it was built."),
    paste("Your package has been built.", if (some)
      paste("These are the decisions it was built from; they are also recorded in",
            "your PDF report.")))
  # The copy chosen of a sheet given twice is a decision too, but it was made on
  # the upload panel, before the check: going back does not reach it.
  some_back <- length(Filter(function(e) !identical(e$stage, "choose_sheet_copy"),
                             decided)) > 0L
  back <- if (some_back)
    c(" Go back and change a decision",
      "Discards the built files and takes you back to your last decision, so you can change it.")
  else
    c(if (isTRUE(all_pass)) " Back to build options" else " Back to the result",
      "Discards the built files.")
  shiny::tagList(
    shiny::tags$h6(id = "verify_anchor", class = "mt-3", "What you confirmed"),
    shiny::helpText(class = "mb-2", trimws(lead)),
    # Only what is known: a failing file's report can be built with its
    # questions still open, so "none were needed" would not always be true.
    if (!some)
      shiny::helpText("No answers were recorded for this submission."),
    if (length(rows))
      shiny::div(style = "border-bottom:0.5px solid var(--bs-border-color);", rows),
    if (n_back > 0L)
      shiny::div(class = "mt-3",
        shiny::actionButton("verify_step_back",
          shiny::tagList(shiny::icon("arrow-left"), back[1]),
          class = "btn-outline-secondary"),
        shiny::span(class = "text-muted ms-2", style = "font-size:12px;", back[2])))
}

# The entries of a record that are decisions: all but a question that was not
# needed (class "not_needed", see .app_submitter_confirmations).
#' @noRd
.app_decisions <- function(confs)
  Filter(function(e) !identical(e$class, "not_needed"), confs %||% list())

# The topic of the record's notes about what was built: the note for a
# report-only build, the "anyway" note, and the note on answers left unapplied.
# They describe the build and are not answers to a question; the PDF's section 6
# ends differently when the record holds nothing else.
.APP_BUILD_TOPIC <- "What you asked us to build"
#' @noRd
.app_is_build_note <- function(e)
  identical(e$class, "scope") && identical(e$topic, .APP_BUILD_TOPIC)

# The answer the record gives for "Build the report and workbook anyway"
# (.app_submitter_confirmations), and TRUE for its entry.
.APP_ANYWAY_ANSWER <- "Build the report and workbook anyway"
#' @noRd
.app_is_anyway_entry <- function(e)
  identical(e$class, "scope") && identical(e$answer, .APP_ANYWAY_ANSWER)

# The decisions of a record, as the earlier steps' decisions for the lists shown
# before a build. The answer to the Major findings question is left out: it is
# asked again before every build and recorded as that build starts. Otherwise,
# after a cancelled or failed build, the list would read "You built the package
# with 5 Major findings as they are." under "Confirmed in an earlier step"
# although no package was built.
#' @noRd
.app_earlier_decisions <- function(confs)
  Filter(Negate(.app_is_major_entry), .app_decisions(confs))

# The Review tab lists answers from before the last re-check under "Confirmed in
# an earlier step". This function decides which of them are shown. An earlier
# answer is hidden when its question is open on the page again and the answer
# given there now is missing or different. This happens when the answer did not
# settle the question, so the re-check asks again with nothing ticked (e.g.,
# "No, or I am not sure" for a pair of sensors, or "I don't know" for a unit),
# or when the submitter has changed it since (a tick mark taken back, another
# unit). Otherwise, the old answer would be listed as settled right under the
# open question it answered.
#
# Only questions that take a single answer (entries with `one_answer = TRUE`,
# e.g., a pair of sensors) are filtered. The saved record of the submitter's
# answers, which goes into the PDF, keeps the earlier answer until a new one is
# given (.app_merge_confirmations); only the list on screen is filtered.
#' @noRd
.app_earlier_still_settled <- function(confs, rv, get) {
  confs <- confs %||% list()
  if (!length(confs)) return(confs)
  live <- tryCatch(.app_submitter_confirmations(rv, get, record_geo = FALSE),
                   error = function(e) NULL)
  if (is.null(live)) return(confs)
  slot <- function(e) .app_answer_slot(e$topic, e$key)
  now <- stats::setNames(vapply(Filter(function(e) isTRUE(e$one_answer), live),
                                function(e) as.character(e$answer %||% ""), character(1)),
                         vapply(Filter(function(e) isTRUE(e$one_answer), live), slot,
                                character(1)))
  pass <- .app_all_pass(rv$verdicts)
  hd <- if (pass) .app_active_height_detections(rv$height_detections,
                                                rv$sensor_height_convert) else list()
  # The slots of the questions on the page, as each is keyed in the record.
  slots <- function(topic, ds, f) {
    k <- vapply(ds %||% list(), function(d) as.character(f(d) %||% ""), character(1))
    if (length(k)) .app_answer_slot(topic, unique(k))
  }
  asked <- c(
    slots("Copied series", rv$dup_series_detections, function(d) d$key),
    slots("Campaigns", rv$campaign_detections, function(d) d$id),
    slots("Measurement units", rv$unit_detections, .app_unit_key),
    # The missing-height question, one slot whatever its sensors.
    slots("Sensor heights", rv$missing_height_detections, function(d) "missing_height"),
    if (pass && .app_has_heights(rv) && is.null(.app_applied_unit(rv$sensor_height_convert)))
      .app_answer_slot("Sensor heights", "heights_unit"),
    # A card confirmed as recorded at an Apply is a decision made, not a question
    # on the page (.app_height_acks_settled).
    slots("Sensor heights", hd[!.app_height_acks_settled(hd, rv, get)],
          .app_height_pick_key),
    # An uncertain sheet whose tick was part of an Apply is a decision made, not
    # a question on the page (.app_sheet_acks_settled).
    slots("Sheet types", {
      unc <- .app_verify_uncertain(rv$sheet_detections)
      unc[!.app_sheet_acks_settled(unc, rv, get)]
    }, .app_sheet_ack_key))
  open <- unique(c(as.character(attr(live, "withdrawn") %||% character(0)), asked))
  Filter(function(e) {
    if (!isTRUE(e$one_answer)) return(TRUE)
    s <- slot(e)
    if (!(s %in% open)) return(TRUE)
    s %in% names(now) && identical(unname(now[[s]]), as.character(e$answer %||% ""))
  }, confs)
}

# One line per confirmation: what was decided, and about what. Shared by the busy
# panel and the settled panel so a decision reads the same wherever it appears.
# A question that was not needed names the question, since nothing was answered.
#' @noRd
.app_confirmation_lines <- function(confs, muted = FALSE) {
  lbl <- c(changed_on_request = "You chose", confirmed_our_change = "You approved",
           confirmed_as_is = "You confirmed as correct", scope = "You asked for",
           settle_in_file = "You chose")
  fld <- function(e, nm) {
    v <- e[[nm]]
    if (is.null(v) || !length(v) || is.na(v[1])) "" else as.character(v[1])
  }
  lapply(confs, function(e) {
    subj <- fld(e, "subject")
    skipped <- identical(fld(e, "class"), "not_needed")
    # A record line that reads complete on its own (e.g., "Copied series · You
    # confirmed that ...") is shown alone, without the lead line above it (`lead
    # = FALSE`, see .app_submitter_confirmations).
    about <- paste0(paste(c(fld(e, "topic"), if (nzchar(subj)) sprintf("(%s)", subj)),
                          collapse = " "), " · ", fld(e, "asked"))
    alone <- isFALSE(e[["lead"]]) && !skipped
    shiny::div(style = sprintf("display:flex; gap:11px; padding:9px 0; border-top:0.5px solid var(--bs-border-color);%s",
                               if (muted) "opacity:.75;" else ""),
      # A green tick means "settled", which is right for the final record. In
      # the live form these entries are earlier answers shown under items that
      # still need an answer, so they get a neutral clock icon instead; a second
      # column of green ticks there would read as if everything were already
      # done.
      if (muted)
        shiny::icon("clock-rotate-left",
          style = "font-size:14px; color:var(--bs-secondary-color); margin-top:4px;")
      else if (skipped)
        shiny::icon("circle-minus",
          style = "font-size:16px; color:var(--bs-secondary-color); margin-top:3px;")
      # What the build left out (questions unanswered, answers not yet applied,
      # coordinates as sent) takes the app's warning sign, the one on its alerts,
      # not the tick of a decision made.
      else if (isTRUE(e[["warn"]]))
        shiny::icon("triangle-exclamation",
          style = "font-size:16px; color:var(--bs-warning); margin-top:3px;")
      else
        shiny::icon("circle-check",
          style = "font-size:16px; color:var(--bs-success); margin-top:3px;"),
      if (alone) shiny::div(style = "flex:1;",
        shiny::div(style = "font-size:14px;", about))
      else shiny::div(style = "flex:1;",
        shiny::div(style = "font-size:14px;",
          if (skipped) sprintf("Not needed: %s", fld(e, "question"))
          else sprintf("%s: %s", lbl[[fld(e, "class")]] %||% "You decided", fld(e, "answer"))),
        shiny::div(class = "text-muted", style = "font-size:13px;", about)))
  })
}

# What the Review tab shows while a run is in flight, worded for which one. It
# lists what has been confirmed so far: a bare spinner leaves the submitter with
# no way to check that the choice they just made is the one being applied.
# `building` is what a build is making (.app_build_output), so a report build
# does not say it is building a package.
#' @noRd
.app_verify_busy_panel <- function(mode = "validate", confs = list(),
                                   building = "package") {
  # Only decisions are listed here; a question that was not needed is left out
  # and shows only in the record.
  confs <- .app_decisions(confs)
  what <- if (identical(mode, "generate")) building %||% "package"
  doing <- switch(what %||% "",
    package = " Building your submission package…",
    report_and_workbook = " Building your report and workbook…",
    report = " Building your report…",
    " Applying your changes and re-checking your submission…")
  shiny::tagList(
    shiny::tags$h6(id = "verify_anchor", class = "mt-3",
      if (identical(what, "package")) "Building your submission"
      else if (!is.null(what)) "Building your report"
      else "Before you can submit"),
    shiny::div(class = "upload-reading",
      shiny::icon("spinner", class = "fa-spin"), doing),
    # A build with nothing confirmed has no confirmations to apply or show.
    shiny::helpText(
      if (is.null(what))
        "Your confirmations have been applied. This page will update when the checks finish."
      else if (length(confs))
        "Your confirmations have been applied. This page will show them when the build finishes."
      else "This page will update when the build finishes."),
    if (length(confs)) shiny::tagList(
      shiny::tags$h6(class = "mt-3", "What you have confirmed so far"),
      shiny::div(style = "border-bottom:0.5px solid var(--bs-border-color);",
                 .app_confirmation_lines(confs))))
}

# Builds the record of what the submitter confirmed in the app, which the PDF
# report prints in its provenance section. It is evidence of what was approved:
# if a submitter later disputes what we published, the report shows the
# questions they were asked and the answers they gave.
#
# The record states what was asked, never what was done. Four of the change
# paths (.apply_sheet_drop, apply_geo_swap_batch, apply_crs_wgs84_batch,
# .apply_sensor_height_convert) silently do nothing when nothing matches, so the
# app cannot know the outcome. Each entry therefore carries the `stage` token of
# the transformations log instead, and the report resolves from the log whether
# the change was applied. Claiming an unverified change in a document used in a
# dispute is the one failure this must avoid.
#
# Every value is a plain character or logical scalar, because the list crosses a
# callr worker and later a PSOCK worker. Each class is one block of the PDF's
# section 6 (.RECORD_CLASSES), and an entry of any other class stops the report
# rather than going missing from it. The record returned carries the attribute
# "withdrawn": the questions on screen whose answer was taken back, either by
# removing a tick or because a held answer is gone. The merge drops their
# earlier entry (.app_merge_confirmations).
#
# `get` reads the submitter's answers (the server's `ans`, which is .app_answer
# over the live input). `at` is the build timestamp. `record_geo` is FALSE for
# an Apply, because the coordinate decision made on the Locations tab takes
# effect in the build, which records it once, from what that build applied
# (.app_geo_record_entry). `geo_as_sent` says whether the build left the
# coordinate decision out (launch_run). It is TRUE only for a report on the data
# without the answers waiting on Apply when no coordinate decision was made; a
# decision that was made is applied in every build. NULL, the default, is a
# review that keeps no answers.
#
# `heights_not_asked` is TRUE for a build of a passing file whose every height
# is 0: the sensor-height unit question was left out (phase_validate), and the
# record says it was not needed (class "not_needed", which is no decision).
# `unanswered` is used only for "Build the report and workbook anyway": the
# titles of the questions the Review tab showed as still to answer when it was
# clicked (.app_review_open_titles); NULL for every other build. `unapplied`
# applies to a report built from a failing file or on the data as sent: it holds
# the titles of the questions answered on the Review tab but not applied
# (.app_review_unapplied_titles), which are not in that report. `anyway` is TRUE
# for the "anyway" click itself, whose question and answer the line then takes.
#
# `doi_asked` is TRUE for a build of a file whose Metadata gives a valid DOI
# (the DOI question was on the Review tab). `doi` is the answer given,
# list(kind, doi, n) (.app_doi_pick), or NULL when it was not answered. The
# record then holds the answer, or has an earlier one taken back. An Apply
# passes neither, so the answer is recorded by the build, once, on any verdict.
#' @noRd
.app_submitter_confirmations <- function(rv, get, review = FALSE, geo_case = "none",
                                         apply_swap = FALSE, apply_crs4326 = FALSE,
                                         apply_decimal_restore = FALSE,
                                         sheet_reclassify = NULL, sheet_drop = NULL,
                                         sensor_height_convert = NULL,
                                         unit_answers = NULL, licence_answers = NULL,
                                         height_answer = NULL, height_answer_n = NULL,
                                         campaign_split = NULL,
                                         campaign_shared_day = NULL,
                                         dup_series_not_copies = NULL,
                                         at = Sys.time(), keep_answers = FALSE,
                                         record_geo = TRUE,
                                         heights_not_asked = FALSE,
                                         sheet_copies = NULL,
                                         major_choice = NULL, n_major = 0L,
                                         doi = NULL, doi_asked = FALSE,
                                         unanswered = NULL, unapplied = NULL,
                                         anyway = FALSE, geo_as_sent = NULL) {
  out <- list()
  # The one-answer questions on screen whose answer was taken back.
  withdrawn <- character(0)
  withdraw <- function(topic, key)
    withdrawn <<- c(withdrawn, .app_answer_slot(topic, key))
  # `key` is used only to match entries (.app_merge_confirmations,
  # .app_earlier_still_settled) and is never shown. It says what an entry is
  # about when its readable subject does not say so alone. A unit answer, for
  # instance, names the measurement, and one measurement can have an empty and a
  # wrong unit. `lead = FALSE` is for an entry whose record line is complete in
  # itself: the app shows that line without the "You confirmed as correct: ..."
  # above it (.app_confirmation_lines).
  #
  # `one_answer = TRUE` is for the one answer to a question asked per `key`.
  # These questions are a copied pair, a campaign identifier, a unit question's
  # group, the sensor height unit, the missing-height question, an uncertain
  # sheet, a height card and the DOI question. Whatever the answer, a later one
  # to the same question replaces it rather than standing beside it, and one
  # taken back removes it (.app_merge_confirmations). There is one slot per
  # question.
  #
  # `warn = TRUE` is for a note on what the build left out: the questions still
  # unanswered, the answers not yet applied, the coordinates shown as sent. The
  # record lists it with a yellow warning sign instead of the green tick of a
  # decision made (.app_confirmation_lines). `extra` is a list of fields that
  # only a block of the PDF reads, e.g., the DOI question's answer for its
  # "Dataset DOI" block. They are carried on the entry as they are.
  add <- function(class, topic, subject, question, answer, asked, stage = NA_character_,
                  key = NULL, lead = TRUE, one_answer = FALSE, warn = FALSE,
                  extra = NULL)
    out[[length(out) + 1L]] <<- c(list(
      class = class, topic = topic, subject = subject, question = question,
      answer = answer, asked = asked, stage = stage),
      if (!is.null(key)) list(key = key),
      if (!isTRUE(lead)) list(lead = FALSE),
      if (isTRUE(one_answer)) list(one_answer = TRUE),
      if (isTRUE(warn)) list(warn = TRUE),
      extra)

  # The coordinate decision's entry. For a review on the data as sent (one that
  # keeps no answers), it is recorded as what that report shows. This does not
  # hold when the build applied the decision (`geo_as_sent` is FALSE, see
  # launch_run): the entry then reads as in every other build. It is worked out
  # here because the scope note below depends on it.
  report_as_sent <- isTRUE(review) && !isTRUE(keep_answers) &&
    (is.null(geo_as_sent) || isTRUE(geo_as_sent))
  geo_entry <- if (isTRUE(record_geo))
    .app_geo_record_entry(rv, geo_case, apply_swap = apply_swap,
                          apply_crs4326 = apply_crs4326,
                          packaged = !isTRUE(review) && .app_all_pass(rv$verdicts),
                          report_as_sent = report_as_sent)
  # A review-only build packages nothing, so the note says that first, as it
  # frames every entry below. On the data as sent none of the corrections are
  # applied. After an Apply the build keeps them (`keep_answers`, see
  # do_review_build), and the note must not claim otherwise. It must not claim
  # that none are applied either where the build applied a coordinate answer
  # that changes the data (a swap, a coordinate system, a correction ticked)
  # without the other answers. The note then takes the words of a report with
  # changes applied, and the entry for the answers waiting on Apply says which
  # are not in it.
  geo_applied <- isTRUE(review) && !isTRUE(keep_answers) && !report_as_sent &&
    !is.null(geo_entry) && geo_entry$class %in% c("changed_on_request", "confirmed_our_change")
  if (isTRUE(review)) {
    add("scope", .APP_BUILD_TOPIC, "",
        "Do you want a submission package, or the report and workbook only?",
        "The report and workbook only",
        if (isTRUE(keep_answers) || geo_applied)
          # The workbook's data sheets keep the cells as submitted, so only the
          # findings follow the applied changes.
          paste("No package was built. The report and workbook give the findings for",
                "your data with the changes you chose applied. The workbook's sheets",
                "still show your data as you sent it.")
        else "No package was built. The report and workbook describe your data as you sent it.")
  }
  # "Build the report and workbook anyway" with questions on the Review tab
  # still open: the report of a failing file is built past them. The entry uses
  # the words of the banner that offered it, "Not ready to build?" above the
  # link. There is an entry only when a question was open, as the plain "Build
  # report and workbook" of a failing file asks nothing. It names the questions
  # by their item titles in the Review tab's checklist, and the number in the
  # sentence is the number of titles, so the two always agree.
  open_titles <- as.character(unanswered %||% character(0))
  n_open <- length(open_titles)
  if (n_open > 0L)
    add("scope", .APP_BUILD_TOPIC, "", "Not ready to build?",
        .APP_ANYWAY_ANSWER,
        sprintf("You built the report and workbook with %d %s on the Review tab still unanswered: %s.",
                n_open, if (n_open == 1L) "question" else "questions",
                .app_titles_phrase(open_titles)),
        lead = FALSE, warn = TRUE)
  # Answers picked on the Review tab but not applied (no Apply) are not in a
  # report built without them, which means a report built on the data as sent or
  # from a failing file, and the record says which. This entry sits beside the
  # scope note of a report-only build, or the "anyway" click, and uses their
  # question and answer.
  unapplied_titles <- as.character(unapplied %||% character(0))
  n_unapplied <- length(unapplied_titles)
  if (n_unapplied > 0L)
    add("scope", .APP_BUILD_TOPIC, "",
        if (isTRUE(anyway)) "Not ready to build?"
        else "Do you want a submission package, or the report and workbook only?",
        if (isTRUE(anyway)) .APP_ANYWAY_ANSWER else "The report and workbook only",
        if (n_unapplied == 1L)
          sprintf(paste("You built the report and workbook with 1 answer on the Review tab not",
                        "yet applied, so it is not in this report: %s."),
                  .app_titles_phrase(unapplied_titles))
        else sprintf(paste("You built the report and workbook with %d answers on the Review tab",
                           "not yet applied, so they are not in this report: %s."),
                     n_unapplied, .app_titles_phrase(unapplied_titles)),
        lead = FALSE, warn = TRUE)

  # --- Changes the submitter asked us to make ------------------------------
  # When a sheet appears twice, the submitter chooses which copy is used, on the
  # upload panel before the check (`sheet_copies` is the record of the copy
  # plan, .app_copy_plan). These entries come first because that choice decides
  # what every question below was asked about.
  for (e in .app_copy_record_entries(sheet_copies))
    add(e$class, e$topic, e$subject, e$question, e$answer, e$asked, e$stage)
  # Sheet types are named as the question card names them (e.g., "Vegetation
  # metadata", never VEGETATION_METADATA). The wording "Treat" holds whether or
  # not a package is built; a report build keeps the answer too.
  # Two sheets that look switched are one question answered with one tick mark:
  # they get one entry in the words of that card, not two in the words of the
  # mislabelled-sheet card. Which sheets were switched travels with the map as
  # its attribute "switched" (set at the Apply, .app_reclassify_map). That way
  # the build records the same entry.
  switched <- Filter(function(p) length(p) == 2L && all(p %in% names(sheet_reclassify)),
                     attr(sheet_reclassify, "switched") %||% list())
  for (p in switched)
    add("changed_on_request", "Sheet types", "", "These two sheets look switched",
        "Switch the two sheets",
        sprintf("Treat the '%s' sheet as %s and the '%s' sheet as %s.",
                p[1], .sheet_role_pretty(sheet_reclassify[[p[1]]]),
                p[2], .sheet_role_pretty(sheet_reclassify[[p[2]]])),
        "reclassify_sheet", key = paste(p, collapse = "|"))
  if (length(sheet_reclassify)) {
    for (i in seq_along(sheet_reclassify)) {
      sh <- names(sheet_reclassify)[i]
      if (sh %in% unlist(switched)) next
      add("changed_on_request", "Sheet types", sh %||% "",
          sprintf(paste("The '%s' sheet looks like a different type than its name.",
                        "Treat it as the type its columns match?"), sh),
          "Yes",
          sprintf("Treat the '%s' sheet as %s.", sh,
                  .sheet_role_pretty(sheet_reclassify[[i]])),
          "reclassify_sheet")
    }
  }
  # Like the sheet type entries, this is worded to hold whether or not a package
  # is built. Otherwise a report build would say "before packaging" although no
  # package is made.
  for (sh in sheet_drop %||% character(0))
    add("changed_on_request", "Duplicate sheet", sh,
        sprintf("The '%s' sheet repeats another sheet. Remove it from this submission?", sh),
        "Yes, remove it",
        sprintf("Remove the '%s' sheet.", sh),
        "remove_duplicate_sheet")
  # The unit the submitter gave for their own measurements. This entry matters
  # most in a dispute: it is the submitter's statement of what their numbers
  # mean, and every published value is read through it. The subject is the
  # measurement by name, e.g., "Measurement units (relative humidity)". The
  # group key (e.g., "RELATIVE_HUMIDITY|contradiction") is internal, so it stays
  # out of what a reader sees and is carried only as the entry's merge key. The
  # unit is named in words where the template value is a word
  # (.app_unit_in_words); the token written into the file stays in the
  # transformations log. Each question has one slot, its group, so a unit given
  # after an earlier "I don't know" replaces it (see below).
  for (k in names(unit_answers %||% character(0))) {
    meas  <- .du_label(sub("[|].*$", "", k))
    state <- sub("^.*[|]", "", k)
    add("changed_on_request", "Measurement units", meas,
        sprintf("What unit are your %s values in?", meas),
        .app_unit_label(unit_answers[[k]]),
        sprintf("Set the unit of these sensors to %s. %s",
                .app_unit_in_words(unit_answers[[k]]),
                if (identical(state, "blank")) "Your file left it empty."
                else sprintf("Your file gave a unit that cannot measure %s.", meas)),
        "unit_answer", key = k, one_answer = TRUE)
  }
  # The licence the submitter chose for a value MDB does not accept. Like the
  # unit, it is their statement about their own data, and it decides where the
  # data can go (C stays in the MDB database), so the record names the value it
  # replaced and the meaning the submitter chose by.
  la <- licence_answers %||% character(0)
  for (i in seq_along(la)) {
    k <- names(la)[i]
    blank <- is.na(k) || k %in% c("", .LICENCE_BLANK_KEY)
    add("changed_on_request", "Licence", if (blank) "no licence given" else k,
        # What was asked, so the record carries why a licence was needed.
        if (blank)
          paste("Your file gives no licence.", .LICENCE_BLANK_WHY,
                "Which of CC-BY, CC0 or C fits your data?")
        else sprintf("Your file gives the licence '%s'. Which of CC-BY, CC0 or C fits your data?", k),
        .app_licence_label(la[[i]]),
        sprintf("Record %s as the licence on the rows that %s.", la[[i]],
                if (blank) "gave none" else sprintf("gave '%s'", k)),
        "licence_answer")
  }
  # The height the submitter entered for the sensors that have none. It is their
  # statement about where the sensors sit, so it is recorded like a unit. The
  # wording does not depend on the question (which sensors, how many). The
  # question is gone by the time of the build, which records the entry again in
  # the same words, and the entry must read the same both times. The
  # transformation log has the count and the types. `height_answer_n` is the
  # number of sensors the height covers, held from the Apply; for one sensor the
  # entry says "the sensor whose height was missing".
  if (length(height_answer) == 1L && !is.na(height_answer)) {
    h <- .app_height_fmt(height_answer)
    n_sens <- suppressWarnings(as.integer(height_answer_n)[1])
    one <- isTRUE(n_sens == 1L)
    # One sensor: its subject and question in the singular.
    add("changed_on_request", "Sensor heights",
        if (one) "the sensor with no height" else "the sensors with no height",
        if (one) "One sensor has no height. What is its height, in centimetres?"
        else paste("Some sensors have no height. If they all sit at the same height,",
                   "what is it, in centimetres?"),
        sprintf("%s cm", h),
        sprintf("Record %s cm as the height of %s whose height was missing.", h,
                if (isTRUE(n_sens == 1L)) "the sensor" else "every sensor"),
        "height_answer")
  }
  # Each identifier the submitter confirmed as one logger used in several
  # campaigns gets its own entry, so the record names every identifier that was
  # renamed. The entry uses the question card's words. It is the one answer for
  # its identifier, so a "Yes" given after an earlier "No" replaces that "No".
  for (cid in unique(as.character(campaign_split %||% character(0))))
    add("changed_on_request", "Campaigns", cid, .app_campaign_question_one(cid),
        "Yes",
        sprintf(paste("Give each campaign of %s its own Raw_data_identifier (%s_1, %s_2, \u2026 in date",
                      "order, and a letter where that name is already taken), on its Metadata row and on",
                      "the measurements of its dates."),
                cid, cid, cid),
        "campaign_split", key = cid, one_answer = TRUE)
  # Where the measurements of a day shared by two campaigns went: one answer for
  # the whole file, asked together with the campaign question above and recorded
  # in the words of its card.
  csd <- as.character(campaign_shared_day %||% character(0))
  if (length(campaign_split) && length(csd) == 1L && csd %in% names(.APP_CAMPAIGN_SHARED_CHOICES))
    # "the day shared between two campaigns".
    add("changed_on_request", "Campaigns", "the day shared between two campaigns",
        .APP_CAMPAIGN_SHARED_QUESTION,
        .APP_CAMPAIGN_SHARED_CHOICES[[csd]],
        # Raw_data_identifier, as the card names it.
        switch(csd,
          earlier = paste("Put the measurements of a day on which one campaign ends and the next starts",
                          "with the earlier campaign, under its Raw_data_identifier."),
          later = paste("Put the measurements of a day on which one campaign ends and the next starts",
                        "with the later campaign, under its Raw_data_identifier."),
          remove = paste("Leave out the measurements of a day on which one campaign ends and the next starts,",
                         "and move the earlier campaign's end date to the day before and the later",
                         "campaign's start date to the day after.")),
        if (identical(csd, "remove")) "campaign_shared_day" else "campaign_split")
  # The sensor height unit question has one slot ("heights_unit"), whatever the
  # answer: "Centimetres" given at an Apply and changed to metres, millimetres
  # or "Not sure" later is replaced, not kept beside it. It is the only question
  # about the unit (the heights that look like metres or millimetres have no
  # card), so one line is all the record holds of it.
  unit_now <- .app_applied_unit(sensor_height_convert)
  if (!is.null(unit_now)) {
    add("changed_on_request", "Sensor heights", "",
        "What unit are your sensor heights in?",
        if (identical(unit_now, "metres")) "Metres" else "Millimetres",
        sprintf("Convert every sensor height from %s to centimetres (%s).", unit_now,
                if (identical(unit_now, "metres")) "value x 100" else "value / 10"),
        "sensor_height_convert", key = "heights_unit", one_answer = TRUE)
  }
  # A sign flip is a different question with a different answer and its own
  # stage in the transformation log, so it gets its own line rather than being
  # folded into "convert them to centimetres", which it is not.
  # The question begins with the card's title (.app_height_card_title).
  if ("sign_flip" %in% sensor_height_convert) {
    add("changed_on_request", "Sensor heights", "",
        paste0(.app_height_card_title(list(case = "sign")), ". ",
               "Move it to the other side of the soil surface?"),
        "Yes, move them",
        paste("Flip the sign of the flagged sensor heights, keeping the",
              "magnitude unchanged."),
        "sensor_height_sign_flip")
  }
  # The coordinate decision made on the Locations tab gives one entry, saying
  # what was packaged. A report built on the data as sent applies none of the
  # decision and says so (`report_as_sent`). The entry says "packaged" only
  # where a package is built. A failing file's report is also a build, without
  # review, but makes no package, so "Swap latitude and longitude before
  # packaging." would be wrong there.
  if (!is.null(geo_entry)) do.call(add, geo_entry)
  if (isTRUE(apply_decimal_restore))
    add("changed_on_request", "Coordinates", "",
        "Your projected coordinates are too large to place. Restore the dropped decimal?",
        "Yes, restore it",
        "Restore the dropped decimal in each site's coordinates.",
        "restore_projected_decimals")

  # --- Confirmations that changed nothing ---------------------------------
  # Every answer a submitter gives is recorded, including those that change
  # nothing in the data, so that if a submitter is later confused about the file
  # they sent in, the record shows what they answered. There is one entry per
  # pair, identifier or question (`key`, `one_answer`): an answer given again
  # later, even in different words, replaces the earlier one
  # (.app_merge_confirmations).
  # Some answers leave the fix to the submitter's file: "No, or I am not sure"
  # on a copied series, "No" on the campaign question, "I don't know" for a
  # unit, and "Not sure, or mixed" for the sensor height unit. They have their
  # own class, "settle_in_file", and their own block in the PDF, "Questions you
  # chose to settle in your file". They do not belong under "Findings you
  # confirmed as correct". Each is in the wording set for the record and is
  # shown alone (`lead = FALSE`).
  #
  # Each pair of sensors with the same measurements that the submitter confirmed
  # is not a copy gets one entry. It is the submitter's statement about their
  # own data: nothing in it changes, and the finding stays Major. The question
  # is the title of the card as it was asked, followed by the pair as the
  # finding words it (`pair`, from .dup_series_findings), so the record shows
  # what each answer was given against.
  # At an Apply, the card on screen is still the one held on rv (the session's
  # state), so a pair answered there takes the title for that card's number of
  # pairs. The build records the entry again in the same words, and the merge
  # keeps the one made at the Apply (.app_merge_confirmations), so the fallback
  # (the pairs recorded here) is only for a record made without the card. The
  # key keeps apart entries that read alike except for the sensors. The entry is
  # shown alone (`lead = FALSE`), as its line already says what was confirmed.
  dn <- dup_series_not_copies %||% character(0)
  dd <- rv$dup_series_detections %||% list()
  card <- vapply(dd, function(d) as.character(d$key %||% ""), character(1))
  asked_about <- function(title, k) {
    p <- if (k %in% card) dd[[match(k, card)]]$pair
    if (length(p) == 1L && !is.na(p) && nzchar(p)) paste(title, p) else title
  }
  for (k in names(dn))
    add("confirmed_as_is", "Copied series", "",
        asked_about(.app_dup_series_title(if (k %in% card) length(card) else length(dn)), k),
        .APP_DUP_SERIES_CHOICES[["no"]],
        sprintf(paste("You confirmed that %s are not a copy: the sensors recorded these values.",
                      "The finding stays as a Major finding."), dn[[k]]),
        key = k, lead = FALSE, one_answer = TRUE)
  # The pairs answered "No, or I am not sure" on the card on screen are read
  # from its radio buttons, like the height cards' answers. This is done at an
  # Apply (before the radio buttons are cleared) and at a build, whatever else
  # is applied. The pair stays a Critical finding and is asked about again after
  # a re-check; the record keeps the answer until the pair is answered
  # otherwise. The record line says "please correct", like the lines for the
  # other answers that leave the fix to the file.
  yes <- .app_dup_series_answers_vec(dd, .app_dup_series_picks(dd, get), "yes")
  for (k in names(yes))
    add("settle_in_file", "Copied series", "",
        asked_about(.app_dup_series_title(length(dd)), k),
        .APP_DUP_SERIES_CHOICES[["yes"]],
        sprintf(paste("You indicated that %s are a copy, or that you are not sure: please",
                      "correct your file. The finding stays as a Critical finding."), yes[[k]]),
        key = k, lead = FALSE, one_answer = TRUE)
  # "No" on the campaign question is read from its radio button like the pairs
  # above and gets one entry per identifier the question asked about. Each
  # identifier stays a Critical repeated-identifier finding, to be split in the
  # file, and the record line says "please give", as above.
  cd <- rv$campaign_detections %||% list()
  if (identical(.app_campaign_pick(cd, get), "no"))
    for (cid in unique(vapply(cd, function(d) as.character(d$id), character(1))))
      add("settle_in_file", "Campaigns", "", .app_campaign_question_one(cid),
          .APP_CAMPAIGN_CHOICES[["no"]],
          sprintf(paste("You chose to leave %s as it is: please give each campaign its own",
                        "Raw_data_identifier in your file. The finding stays as a Critical",
                        "finding."), cid),
          key = cid, lead = FALSE, one_answer = TRUE)
  # "I don't know" on a unit question gets one entry per question, read from its
  # radio button like the answers above. The entry sits in the same slot (the
  # group) as a unit given for that question later. No unit is written, and no
  # package can be built until the file gives one. The answer is read here and
  # not through .app_unit_answers_vec, which feeds mdb_config(unit_answers=) and
  # leaves it out. The topic names the measurement as the card does, and the
  # line names it too, so there is no subject beside the topic.
  ud <- rv$unit_detections %||% list()
  up <- .app_unit_picks(ud, get)
  for (j in which(up == "unknown")) {
    meas <- .du_label(ud[[j]]$measurement)
    add("settle_in_file", "Measurement units", "",
        sprintf("What unit are your %s values in?", meas), "I don't know",
        sprintf(paste("You indicated that you don't know what unit your %s values are in:",
                      "please find out and correct your file. Until then, no submission",
                      "package can be built."), meas),
        key = .app_unit_key(ud[[j]]), lead = FALSE, one_answer = TRUE)
  }
  # "I'll add the heights to my file" on the missing-height question is read
  # from its radio button like the answers above. Nothing in the file changes,
  # the sensors stay a Critical MC_HEIGHT_MISSING, and the file is corrected and
  # uploaded again. The entry is in the question's own slot, so a height entered
  # later (see the height entry above) or another pick takes it over, and a pick
  # taken back leaves no entry. The question is the card's title, the answer is
  # its option, and the result is the sentence that states what was decided; the
  # subject is the one the entered height has.
  hq <- rv$missing_height_detections %||% list()
  hpick <- .app_height_choice(hq, get)
  if (identical(hpick, "file")) {
    n_hq <- hq[[1]]$n %||% NA_integer_
    add("settle_in_file", "Sensor heights",
        if (identical(as.integer(n_hq), 1L)) "the sensor with no height"
        else "the sensors with no height",
        .app_height_question(hq[[1]]), .app_height_choice_labels(n_hq)[["file"]],
        .app_height_in_file_result(n_hq),
        key = "missing_height", one_answer = TRUE)
  } else if (identical(hpick, "fill") ||
             (length(height_answer) == 1L && !is.na(height_answer)) ||
             (length(rv$height_answer) == 1L && !is.na(rv$height_answer))) {
    withdraw("Sensor heights", "missing_height")
  }
  # The unit question answered "cm" confirms that the heights are already right,
  # which only means something when no conversion was applied.
  #
  # After a fix from one of the height cards (a move to the other side of the
  # surface, applied in this step or an earlier one, so also held on rv, the
  # session's state), "no change" holds for the unit, not for every height.
  # Without this, the record would say both "Flip the sign of the flagged sensor
  # heights" and "No change. Your sensor heights were packaged as you submitted
  # them.", each true when given but odd together.
  #
  # These answers change nothing, so they are worded to hold at an Apply, in a
  # package and in a report alike ("kept as you submitted"). Otherwise, "were
  # packaged" would show in the live form before any build and next to a
  # report's "No package was built."
  if (!isTRUE(heights_not_asked) && is.null(unit_now) &&
      identical(get("heights_unit"), "cm")) {
    card_fixed <- intersect(c(as.character(sensor_height_convert %||% character(0)),
                              as.character(rv$sensor_height_convert %||% character(0))),
                            "sign_flip")
    # The same holds after a height was entered for the sensors that had none
    # (in this step, or in an earlier one, so also held on rv). Without this,
    # the record would list that height as applied and then say every height was
    # packaged as submitted.
    entered <- (length(height_answer) == 1L && !is.na(height_answer)) ||
      (length(rv$height_answer) == 1L && !is.na(rv$height_answer))
    apart <- c(if (length(card_fixed)) "the flagged heights you chose to change",
               if (entered) "the heights you entered for the sensors that had none")
    add("confirmed_as_is", "Sensor heights", "",
        "What unit are your sensor heights in?", "Centimetres",
        if (length(apart))
          sprintf(paste("No change to the unit. Apart from %s, your sensor heights",
                        "are kept as you submitted them."),
                  paste(apart, collapse = " and "))
        else "No change. Your sensor heights are kept as you submitted them.",
        key = "heights_unit", one_answer = TRUE)
  } else if (!isTRUE(heights_not_asked) && is.null(unit_now) &&
             identical(get("heights_unit"), "unsure")) {
    # "Not sure, or mixed": nothing is converted, and no package can be built
    # until the file is corrected. Held on rv like "Centimetres", so read at an
    # Apply and at the build alike, in the same slot.
    add("settle_in_file", "Sensor heights", "",
        "What unit are your sensor heights in?", "Not sure, or mixed",
        paste("You indicated that you're not sure what unit your sensor heights are in,",
              "or that your file mixes units: please correct the unit in your file. Until",
              "then, no submission package can be built."),
        key = "heights_unit", lead = FALSE, one_answer = TRUE)
  } else if (is.null(unit_now) && !isTRUE(heights_not_asked) &&
             .app_all_pass(rv$verdicts) && .app_has_heights(rv) &&
             is.null(.app_applied_unit(rv$sensor_height_convert))) {
    # The unit question is on screen, but neither "Centimetres" nor "Not sure,
    # or mixed" is selected. An earlier answer is gone (a step back from a
    # conversion clears metres or millimetres), or it was changed to metres or
    # millimetres, which are not applied yet, so the earlier entry is withdrawn.
    withdraw("Sensor heights", "heights_unit")
  } else if (isTRUE(heights_not_asked) && is.null(unit_now)) {
    # The unit question was not asked: every height the file gives is 0, which
    # is the same in any unit. A sensor with no height can still be among them;
    # it gets the missing-height question instead, whose entered height is
    # already in centimetres.
    add("not_needed", "Sensor heights", "",
        "What unit are your sensor heights in?", "Not needed",
        paste("Every sensor height your file gives is 0, which is the same in any",
              "unit, so we did not ask for their unit."))
  }
  # The tick on each height card is read against the list of cards currently
  # shown, so an index never points at a card the submitter did not see.
  hd <- .app_active_height_detections(
    if (.app_all_pass(rv$verdicts)) rv$height_detections else list(),
    rv$sensor_height_convert)
  h_on <- .app_verify_height_ack_flags(hd, get)
  # Each card in its own slot (its key, .app_height_pick_key): a card kept at
  # one Apply and answered with its fix at the next, or whose tick is taken
  # back, no longer reads as kept (the fix has its own entry above).
  for (j in seq_along(hd)) {
    d <- hd[[j]]
    k <- .app_height_pick_key(d)
    if (!isTRUE(h_on[[j]])) { withdraw("Sensor heights", k); next }
    # The card's own title (.app_height_card_title), as a sentence.
    q <- paste0(.app_height_card_title(d), ".")
    # A placement card's keep is the placement ticked, as the card words it.
    add("confirmed_as_is", "Sensor heights",
        paste(utils::head(d$rdis %||% character(0), 3L), collapse = ", "),
        q,
        if (identical(d$case, "sign")) .app_sign_keep_label(d, html = FALSE)
        else "These heights are correct as recorded",
        "No change. These sensor heights are kept as you submitted them.",
        key = k, one_answer = TRUE)
  }
  # Each uncertain sheet in its own slot, so a tick taken back after an Apply
  # takes its entry with it.
  unc <- .app_verify_uncertain(rv$sheet_detections)
  for (j in seq_along(unc)) {
    k <- .app_sheet_ack_key(unc[[j]])
    if (!isTRUE(get(sprintf("verify_ack_%d", j)))) { withdraw("Sheet types", k); next }
    # The answer is the tick's own words.
    add("confirmed_as_is", "Sheet types", unc[[j]]$sheet %||% "",
        sprintf("The '%s' sheet does not clearly match a type.", unc[[j]]$sheet),
        .app_sheet_ack_label(unc[[j]]$sheet),
        sprintf("No change. The '%s' sheet keeps the name you gave it.",
                unc[[j]]$sheet),
        key = k, one_answer = TRUE)
  }
  # The answer to the DOI question is recorded like the licence answer, in the
  # question's own words. No cell changes for it, so it is a confirmation of the
  # data as sent ("confirmed_as_is"; the lead of that block says these values
  # were left unchanged), with the sentence that the PDF's "Dataset DOI" block
  # carries, shown alone. The file has one slot for it, so a later answer takes
  # over the earlier one; a build with the question unanswered withdraws the
  # entry (`withdraw`), while a build with no DOI left to ask about (`doi_asked`
  # FALSE) leaves an earlier entry as it is. `doi_kind`, `doi` and `doi_n` are
  # what that PDF block is made from. Only a build passes `doi_asked`; an Apply
  # does not record this answer.
  if (isTRUE(doi_asked)) {
    if (!is.null(doi))
      add("confirmed_as_is", .APP_DOI_TOPIC, "", .doi_question_title(doi$n),
          .doi_choices(doi$n)[[doi$kind]], .doi_block_text(doi$kind, doi$doi, doi$n),
          key = "dataset_doi", lead = FALSE, one_answer = TRUE,
          extra = list(doi_kind = doi$kind, doi = as.character(doi$doi %||% NA_character_),
                       doi_n = as.integer(doi$n)))
    else withdraw(.APP_DOI_TOPIC, "dataset_doi")
  }
  # The answer to the Major findings question comes last in the record, because
  # it is the last question asked. The MDB team can see that Major findings were
  # left as they are, and a submitter who chose to correct them first is pointed
  # to the report and workbook. Each answer is recorded only for the build it
  # leads to, so the record never says a package was built when only the report
  # was.
  n_major <- suppressWarnings(as.integer(n_major %||% 0L)[1])
  mc <- as.character(major_choice %||% "")[1]
  if (!is.na(n_major) && n_major > 0L && !is.na(mc)) {
    if (identical(mc, "as_is") && !isTRUE(review))
      add("confirmed_as_is", .APP_MAJOR_TOPIC, "", .app_major_question(n_major),
          .APP_MAJOR_CHOICES[["as_is"]],
          if (n_major == 1L) "You built the package with 1 Major finding as it is."
          else sprintf("You built the package with %d Major findings as they are.", n_major),
          lead = FALSE)
    else if (identical(mc, "correct") && isTRUE(review))
      add("scope", .APP_MAJOR_TOPIC, "", .app_major_question(n_major),
          .APP_MAJOR_CHOICES[["correct"]],
          paste("The report and workbook show where each finding is. Correct your",
                "file and upload it again."),
          lead = FALSE)
  }
  # An answer that was taken back has no entry to add, only an earlier entry to
  # drop. The merge reads these from here, and nothing else sees them.
  if (!length(out)) {
    out <- list()
    if (length(withdrawn)) attr(out, "withdrawn") <- unique(withdrawn)
    return(out)
  }
  attr(out, "recorded_at") <- format(at, "%Y-%m-%d %H:%M:%S %Z")
  if (length(withdrawn)) attr(out, "withdrawn") <- unique(withdrawn)
  out
}

# The record classes, each printed as one block of the PDF's section 6
# (inst/report/pipeline_report.Rmd), in this order. An entry of a class not
# listed here stops the report: the record is the dispute document, and one of
# its answers left out without a word is the failure it must not have.
.RECORD_CLASSES <- c("changed_on_request", "confirmed_our_change", "confirmed_as_is",
                     "settle_in_file", "scope", "not_needed")

# The classes of a record that section 6 has no block for.
#' @noRd
.record_unknown_classes <- function(confs) {
  cls <- vapply(confs %||% list(), function(e) {
    v <- if (is.list(e)) e[["class"]] else NULL
    if (is.null(v) || !length(v) || is.na(v[1])) "" else as.character(v[1])
  }, character(1))
  setdiff(unique(cls), .RECORD_CLASSES)
}

# The slot of a question asked per key (`one_answer`), which a later answer to
# it takes over and an answer taken back empties (.app_merge_confirmations).
#' @noRd
.app_answer_slot <- function(topic, key) paste("one", topic %||% "", key %||% "", sep = "|")

# The record's single entry for the coordinate decision made on the Locations
# tab, given as the arguments of add() in .app_submitter_confirmations. The
# record is the list of the submitter's answers that the PDF report shows. The
# entry is NULL when no decision was made or the build applied none of it,
# except for a build with `report_as_sent` TRUE (described below).
#
# The decision is read only from rv$geo_decision (`rv` is the server's
# reactiveValues), as the build does. This prevents one decision from being
# recorded twice, e.g., a confirmed swap once as "No change" and once as the
# swap. The wording is chosen from what the build applied (`apply_swap`,
# `apply_crs4326`), from the case .app_geo_build_case found, and from what the
# check itself changed (rv$geo_transforms).
#
# `packaged` is TRUE only for a package build of a file that passes. In every
# other build (the report and workbook only, or a failing file's report), no
# answer says it is packaged: the answers that keep the coordinates say they are
# kept as submitted, and the tick mark that approved a correction we made says
# the report and workbook use that correction. Otherwise, the record would say
# "packaged with this correction" next to its own line "No package was built.".
#
# `report_as_sent` is TRUE for a report and workbook built on the data as sent,
# which applies no coordinate decision and none of the check's corrections. A
# swap, a coordinate system, or a tick mark that approved a correction we made
# is then recorded as what that report shows: the coordinates as sent. An "as
# submitted" answer and the tick on coordinates the check did not change use the
# lines further down in this function, which are also true for that report.
#
# In the app, these as-sent lines are never reached: launch_run applies a
# decision in every build, so `report_as_sent` is TRUE only when no decision was
# made. Only a direct call reaches them, as the tests do.
#' @noRd
.app_geo_record_entry <- function(rv, geo_case = "none", apply_swap = FALSE,
                                  apply_crs4326 = FALSE, packaged = TRUE,
                                  report_as_sent = FALSE) {
  d <- rv$geo_decision %||% ""
  if (length(d) != 1L || is.na(d) || !nzchar(d)) return(NULL)
  entry <- function(class, question, answer, asked, stage = NA_character_)
    list(class = class, topic = "Coordinates", subject = "", question = question,
         answer = answer, asked = asked, stage = stage)
  # A decision followed by the report on the data as sent: under "What you chose
  # to build", as it says what that build shows, and replaced like the scope
  # note by the next build (.app_merge_confirmations). The line alone. The same
  # sentence on every route to a report on the data as sent (the "first" link,
  # the Major question's "I'll correct my file first", heights "Not sure", unit
  # "I don't know"): none of them asks for it in those words.
  then_sent <- paste("The report and workbook describe your data as you sent it, so they",
                     "show your coordinates as you sent them.")
  sent_entry <- function(question, answer, chose)
    c(entry("scope", question, answer, paste0(chose, ". ", then_sent)),
      list(lead = FALSE, warn = TRUE))
  swap_q <- if (identical(geo_case, "swap_impossible"))
    paste("These coordinates are out of range as submitted, but valid when latitude",
          "and longitude are swapped. Which coordinates should we build?")
    else paste("These sites match your declared country only when latitude and",
               "longitude are swapped. Which coordinates should we build?")
  crs_q <- paste("Your coordinates look like degrees but the declared coordinate",
                 "system is not WGS84. Which should we build?")
  # The same for every answer below: no "packaged" where no package is built
  # (a swap and a coordinate system once still read "packaged" on a report
  # build with the answers kept).
  as_sent <- if (isTRUE(packaged)) "were packaged as you submitted them"
             else "are kept as you submitted them"
  if (isTRUE(apply_swap))
    return(entry("changed_on_request", swap_q, "Build with the swapped coordinates",
                 if (isTRUE(packaged)) "Swap latitude and longitude before packaging."
                 else "Swap latitude and longitude.", "apply_geo_swap"))
  if (isTRUE(apply_crs4326))
    return(entry("changed_on_request", crs_q, "Build as EPSG:4326 (degrees)",
                 if (isTRUE(packaged)) "Set the coordinate system to WGS84 before packaging."
                 else "Set the coordinate system to WGS84.",
                 "apply_crs_wgs84"))
  swap_chosen <- (identical(d, "swapped") && identical(geo_case, "swap_optional")) ||
    (identical(d, "confirmed") && identical(geo_case, "swap_impossible"))
  if (isTRUE(report_as_sent) && swap_chosen)
    return(sent_entry(swap_q, "Build with the swapped coordinates",
                      "You chose to build with the swapped coordinates"))
  if (isTRUE(report_as_sent) && identical(d, "wgs84") && identical(geo_case, "crs_wgs84"))
    return(sent_entry(crs_q, "Build as EPSG:4326 (degrees)",
                      "You chose to set the coordinate system to WGS84 (degrees)"))
  # A swap or a degrees reading the build did not apply: nothing to record.
  if (d %in% c("swapped", "wgs84") ||
      (identical(d, "confirmed") && identical(geo_case, "swap_impossible")))
    return(NULL)
  if (identical(d, "as_submitted") && identical(geo_case, "crs_wgs84"))
    return(entry("confirmed_as_is", crs_q, "Keep the coordinate system as submitted",
                 if (isTRUE(packaged))
                   "No change. Your coordinate system was packaged as you submitted it."
                 else "No change. Your coordinate system is kept as you submitted it."))
  # What the check changed before anyone was asked: a decimal point or minus
  # sign put back, a longitude wrapped. An entry must not claim the coordinates
  # went out as they were sent when they did not.
  change <- if (.app_transforms_changed_coords(rv$geo_transforms) &&
                !isTRUE(rv$decimal_restore))
    .app_geo_change_sentence(rv$geo_transforms)
  flagged <- "One location check flagged these coordinates."
  # On the data as sent the check's correction is not made either: a tick that
  # approved it says what the report shows instead, and "as submitted" is then
  # simply as submitted.
  if (isTRUE(report_as_sent) && !is.null(change)) {
    if (identical(d, "confirmed"))
      return(sent_entry(
        if (.app_has_major_geo_flags(rv$flags)) paste(flagged, change) else change,
        "Yes, these coordinates are right",
        "You approved the correction we made to your coordinates"))
    change <- NULL
  }
  ours <- if (!is.null(change))
    paste0(tolower(substr(change, 1L, 1L)), substr(change, 2L, nchar(change)))
  if (identical(d, "as_submitted"))
    return(entry("confirmed_as_is", swap_q, "Build with my coordinates as submitted",
      if (is.null(ours)) sprintf("No change. Your coordinates %s.", as_sent)
      else sprintf(paste("Not swapped. Apart from the correction we made, your",
                         "coordinates %s: %s"), as_sent, ours)))
  if (!identical(d, "confirmed")) return(NULL)
  # The tick approved the correction the Locations tab showed.
  if (!is.null(change))
    return(entry("confirmed_our_change",
      if (.app_has_major_geo_flags(rv$flags)) paste(flagged, change) else change,
      "Yes, these coordinates are right",
      if (isTRUE(packaged)) "Your coordinates were packaged with this correction."
      else "Your report and workbook use this correction."))
  entry("confirmed_as_is", paste(flagged, "Please review them before building."),
        "I checked the map and coordinates; build them exactly as entered",
        sprintf("No change. Your coordinates %s.", as_sent))
}

# The running record with the entries in `new` merged in. Entries are
# deduplicated on what they say (class, topic, subject and answer), so a
# decision that stays on rv (the session's state), e.g., a sheet type, is not
# recorded twice when a later step recomputes it. NULL when nothing is recorded.
#
# The scope note is the exception. It says what kind of build the record belongs
# to (e.g., "No package was built. The report and workbook describe your data as
# you sent it.") and is not a decision that accumulates. If it were deduplicated
# like the rest, the note of a report build that never finished (cancelled or
# failed) would stay in the record. The next report build, with the answers
# kept, would then lose its own note to it, so its report would claim to
# describe the data as sent, and a package build after it would say no package
# was built. So a build (`build = TRUE`) replaces any earlier note with its own,
# where the earlier one stood. When the build has no note of its own, it removes
# the earlier note. With no earlier note, the build's own goes after the
# existing entries. An Apply is not a build and leaves the note alone. A build
# can have more than one note (the report on the data as sent, and the
# coordinate decision it left out), and all of them take the place of the
# earlier ones.
#
# A question asked per key has one slot (`one_answer`, .app_answer_slot). A
# later answer takes over the slot where the earlier one stood. An answer taken
# back (the attribute "withdrawn" of `new`, from .app_submitter_confirmations)
# empties the slot, so a tick mark removed after an Apply no longer reads as
# given.
#' @noRd
.app_merge_confirmations <- function(record, new, build = FALSE) {
  record <- record %||% list()
  withdrawn <- as.character(attr(new, "withdrawn") %||% character(0))
  new    <- new %||% list()
  # The answer to the Major findings question is the same kind of entry: it is
  # asked before every build and says what that build was. Otherwise, a build
  # cancelled after "Build as it is" would leave "You built the package" beside
  # a report built after "I'll correct my file first". It is kept apart from the
  # scope note, even though the report route's answer has the same class as the
  # scope note, and a new one goes last, as the question is the last one asked.
  is_scope <- function(e) identical(e$class, "scope") && !.app_is_major_entry(e)
  last <- list()
  if (isTRUE(build)) for (kind in c("scope", "major")) {
    is_note <- if (identical(kind, "scope")) is_scope else .app_is_major_entry
    note <- Filter(is_note, new)
    new  <- Filter(Negate(is_note), new)
    old  <- which(vapply(record, is_note, logical(1)))
    if (length(old)) {
      # This build's notes, all of them, where the first earlier one stood.
      record <- append(record[-old], note, after = old[1] - 1L)
    } else if (identical(kind, "scope")) {
      record <- c(record, note)
    } else {
      last <- note
    }
  }
  # An entry's own `key` (e.g., a unit answer's group) tells apart two entries
  # whose readable fields are the same (see .app_submitter_confirmations). For a
  # question asked per key (`one_answer`: a copied pair, a campaign identifier,
  # a unit question, the sensor height unit, the missing-height question, an
  # uncertain sheet, a height card, the DOI question), the entry is identified
  # by the question alone, whatever the answer says. A later answer therefore
  # replaces the earlier one in the code below, in the place where the earlier
  # one stood. E.g., a pair answered "No, or I am not sure" at one Apply and
  # "Yes, both sensors really recorded these values" at the next is recorded
  # once, with the later answer. An answer given again in the same words adds
  # nothing.
  key  <- function(e) if (isTRUE(e$one_answer)) .app_answer_slot(e$topic, e$key)
                      else paste(e$class, e$topic, e$subject, e$answer, e$key %||% "", sep = "|")
  if (length(withdrawn))
    record <- Filter(function(e) !(isTRUE(e$one_answer) && key(e) %in% withdrawn), record)
  have <- vapply(record, key, character(1))
  # The same decision recorded again in other words takes the newer words, in
  # the place where the older entry stood. For example, "Centimetres" given at
  # an earlier Apply reads "No change. Your sensor heights are kept as you
  # submitted them.", but once a card's fix is applied in a later step it reads
  # differently. Without this, the newer entry would be dropped as a duplicate
  # and the record would say "No change" next to the change. Another answer in a
  # question's slot replaces the earlier one in the same way.
  said <- function(e) list(e$class, e$answer, e$asked)
  for (e in new) {
    i <- match(key(e), have)
    if (!is.na(i) && !identical(said(record[[i]]), said(e))) record[[i]] <- e
  }
  out  <- c(record, Filter(function(e) !(key(e) %in% have), new), last)
  if (length(out)) out else NULL
}

# TRUE when the most recent applied step is the one that introduced the current
# height conversion, i.e., when popping that step off the stack would undo the
# conversion and nothing else. The check compares the decision stored in the
# step's snapshot, not its label, so it does not depend on the label's wording.
# It asks whether the blanket conversion already existed before that step, not
# whether the set of conversions changed: a later sign fix adds to the set, and
# undoing that step would undo the fix.
#' @noRd
.app_top_step_converted <- function(rv) {
  h <- rv$history
  if (!length(h)) return(FALSE)
  if (is.null(.app_applied_unit(rv$sensor_height_convert))) return(FALSE)
  is.null(.app_applied_unit(h[[length(h)]]$decisions$sensor_height_convert))
}

# The height detections that are asked about as cards (the placement and the
# range cards). Heights that look like metres or millimetres get no card. They
# are detected as well, but they are shown as a hint under the general unit
# question (.app_height_unit_hints), so that question is the only one about the
# unit of the sensor heights. The build gate, the cards, the checklist, the
# badge and the record all derive from this function, so they never disagree.
# `sensor_height_convert` is kept in the signature for callers that pass it.
#' @noRd
.app_active_height_detections <- function(hd, sensor_height_convert = NULL) {
  if (!length(hd)) return(hd)
  Filter(function(d) !d$case %in% .APP_HEIGHT_UNIT_CASES, hd)
}

# The cases that read as a unit slip: heights under 1 cm (metres) and over 10 m
# (millimetres). No card of their own (see .app_active_height_detections).
.APP_HEIGHT_UNIT_CASES <- c("unit_mm", "unit_m")

# The unit slips the file shows, for the hint under the general unit question:
# the detections of the cases above, each with its message and device note as
# detect_height_confirmations gave them, and the rows they flag. Empty when there
# is none. Read from the detections of the last check, so it follows a step back
# with them.
#' @noRd
.app_height_unit_hints <- function(hd)
  Filter(function(d) isTRUE(d$case %in% .APP_HEIGHT_UNIT_CASES), hd %||% list())

# TRUE when the submission has heights the unit question is asked about. That is
# the case when the worker reported a height other than 0 in the file, or when a
# height that looks like a unit slip was found. The question must be asked
# wherever its hint is shown, so a file whose heights look like metres or
# millimetres is never left without it. Every check for "has heights" goes
# through this function.
#' @noRd
.app_has_heights <- function(rv)
  isTRUE(rv$has_heights) || length(.app_height_unit_hints(rv$height_detections)) > 0L
# Stepping back through the Review flow.
#
# Every decision the app applies (a sheet type change, a duplicate sheet
# removal, a coordinate restore, a height conversion) changes the data, so the
# obvious way back is to re-run the pipeline without it. That is slow and not
# necessary: after a check, the screen only shows a handful of small display
# objects, never the timeseries. The view from before the decision can therefore
# be saved as a snapshot and swapped back in.
#
# This moves the cost to the next build. The worker keeps the validated pipeline
# state in memory (.mdb_state) so a build can resume from it. That copy still
# has the change applied, so a restore drops it (see .app_restore_state) and the
# next build runs in full from the raw file. A build does that anyway whenever a
# decision is applied, so stepping back costs nothing extra there.
#
# `confirmations`, the record of what the submitter confirmed, is in this list
# because it has to roll back with the state. Otherwise, stepping back would
# reopen a decision at the top of the tab while the same decision still sat
# below it under "already confirmed", so the page would ask for an answer it
# claims to have.
.APP_STATE_SNAPSHOT_FIELDS <- c(
  "verdicts", "reject_reasons", "flags", "meta_preview", "meta_submitted", "geo_transforms",
  "geo_check", "sheet_detections", "levels_info", "flag_context", "your_file", "ts_previews",
  "height_detections",
  "has_heights", "heights_all_zero", "height_sample", "unit_detections",
  "licence_detections",
  "licence_values", "doi_detection", "missing_height_detections", "campaign_detections",
  "dup_series_detections", "check_state", "confirmations")

# The applied decisions themselves. Restored alongside the display fields so the
# UI and the config a build would use can never disagree. Not here: the answers
# held on rv that change nothing (the sensor-height unit, the sheet and height
# ticks, and the DOI question's answer, `doi_answer` and `doi_which`), which a
# step back leaves as they are. The DOI question's detection (`doi_detection`) is
# a display field, above.
.APP_DECISION_FIELDS <- c(
  "sheet_reclassify", "sheet_drop", "decimal_restore", "decimal_restore_staged",
  "sensor_height_convert", "unit_answers", "licence_answers", "height_answer", "height_answer_n",
  "campaign_answers", "campaign_shared_day", "dup_series_answers", "geo_decision",
  "sheet_copies", "major_choice", "sheet_acks_applied", "height_picks_applied")

# One point in the flow the submitter can return to.
#' @noRd
.app_snapshot_state <- function(rv, label) {
  grab <- function(fs) stats::setNames(lapply(fs, function(f) rv[[f]]), fs)
  list(label = label, fields = grab(.APP_STATE_SNAPSHOT_FIELDS),
       decisions = grab(.APP_DECISION_FIELDS))
}
# TRUE/FALSE per height detection: did the submitter choose its fix (move to the
# other side of the surface)? Only the placement card offers one; the others
# always read FALSE.
#' @noRd
.app_verify_height_convert_flags <- function(hd, get) {
  if (!length(hd)) return(logical(0))
  vapply(seq_along(hd), function(j) identical(.app_height_answer(hd[[j]], j, get), "fix"),
         logical(1))
}
# The distinct height CASES the submitter chose to fix (sign_flip), from the
# cards' fix answers. Feeds mdb_config(sensor_height_convert=).
#' @noRd
.app_height_convert_cases <- function(hd, conv_on) {
  if (!length(hd) || !length(conv_on)) return(character(0))
  picked <- which(conv_on)
  if (!length(picked)) return(character(0))
  cases <- vapply(picked, function(j) hd[[j]]$case, character(1))
  # The sign card's fix is a flip rather than a unit conversion, so it travels
  # under its own token; the pipeline keys the two apart when it applies them.
  cases[cases == "sign"] <- "sign_flip"
  unique(cases[cases %in% "sign_flip"])
}
# The conversions a run applies once an Apply has added `new` to those already
# `applied`. They accumulate, because every re-check applies the whole set to
# the data as cleaned. The unit answer converts every height from the heights as
# submitted, so a second unit answer never joins the first: the later one
# replaces the earlier. This is a guard, because the unit question turns into a
# summary with an Undo once an answer is applied. The old per-card "unit_mm" and
# "unit_m" tokens, if they were ever passed, give way to the unit answer.
#' @noRd
.app_merge_height_convert <- function(applied, new) {
  new <- as.character(new %||% character(0))
  out <- unique(c(as.character(applied %||% character(0)), new))
  if (!is.null(.app_applied_unit(out))) out <- setdiff(out, c("unit_mm", "unit_m"))
  unit_all <- intersect(out, c("all_m", "all_mm"))
  if (length(unit_all) > 1L)
    out <- setdiff(out, setdiff(unit_all,
      utils::tail(c(unit_all[1L], intersect(new, unit_all)), 1L)))
  out
}
# TRUE when the active submission's verdict is PASS. Sensor height confirmations
# are advisory, as a height never changes the verdict, so they are shown only
# when the dataset is otherwise submittable. With a FAIL, the height issues stay
# in the Findings tab and the confirmation cards wait until the blocking issues
# are fixed, so the Review tab and its badge do not offer a confirmation the
# submitter cannot act on yet.
#' @noRd
.app_all_pass <- function(verdicts) {
  isTRUE(length(verdicts) > 0L && all(verdicts == "PASS"))
}
# TRUE when any confirmation the banner would ask for is still outstanding, so a
# build must not start.
#
# Each gate already refuses a build by not showing a live Build button, but that
# is not enough. The two geolocation gates swap their locked button for a live
# one in the browser (a conditionalPanel on input.geo_confirm /
# input.geo_choice), and output$verdict_banner does not depend on either input.
# So ticking the coordinate box never re-renders the banner: the live Build
# button appears, the gate that should have come next is never shown, and the
# build runs without it.
#
# That is not cosmetic. If a submission has both a coordinate decision and a
# mislabelled sheet, the build would package it under the sheet name the
# submitter gave it, not the type its columns match. This can silently drop the
# columns that belong only to the right type from the archive the submitter
# sends us.
#
# So whether a build may start is decided in this one function, over the same
# conditions the banner branches on, and not in whichever button is on screen.
# The order mirrors .banner_action on purpose: if the two disagree, a submitter
# sees a live button that does nothing.
#' @noRd
#
# `skip_geo` makes the same function answer a different question: is anything
# other than the coordinate decision outstanding? The coordinate gates are
# resolved by a choice made in the browser, not by a re-check. At that moment
# their branch needs this to decide whether the choice leads to a build or to
# the next question.
#
# `skip_major` leaves out the last gate, the Major findings question, so the
# same function tells whether that question is the one on screen.
#' @noRd
.app_build_gate_open <- function(rv, get, skip_geo = FALSE, skip_major = FALSE) {
  # A duplicate sheet cannot be packaged on any verdict, and while one is
  # present the banner only offers the report and workbook build.
  if (.app_verify_dup_count(rv$sheet_detections) > 0L) return(TRUE)
  # Everything below applies only to a passing file. A failing file builds the
  # report and workbook, which none of these gates can hold back.
  if (!.app_all_pass(rv$verdicts)) return(FALSE)
  if (!isTRUE(skip_geo) && .app_geo_decision_open(rv)) return(TRUE)
  # A sheet-role correction clears only by applying it and re-checking, so its
  # presence in the detections is the pending state.
  if (length(.app_verify_units(rv$sheet_detections)) > 0L) return(TRUE)
  unc <- .app_verify_uncertain(rv$sheet_detections)
  if (length(unc) && !all(.app_verify_ack_flags(unc, get))) return(TRUE)
  if (.app_units_gate_open(rv, get)) return(TRUE)
  if (.app_heights_gate_open(rv, get)) return(TRUE)
  # The DOI question, a Review tab question like the ones above and answered
  # before the Major findings question.
  if (.app_doi_gate_open(rv, get)) return(TRUE)
  if (!isTRUE(skip_major) && .app_major_gate_open(rv)) return(TRUE)
  FALSE
}

# ---- The Major findings question ---------------------------------------------
# On a pass with Major findings, the build waits for one question: look at the
# Major findings first, or build as it is. Major findings never block a build,
# and on a pass they were rarely looked at. The answer goes in the record, so
# the MDB team can see that Major findings were left as they are, and a
# submitter who wants to fix them gets the report and workbook, which show where
# each finding is. This is the last gate: every other question comes first.
.APP_MAJOR_TOPIC <- "Major findings"
.APP_MAJOR_CHOICES <- c(
  as_is   = "Build as it is",
  correct = "I'll correct my file first: build the report and workbook")

# How many Major findings the last check found, as the banner's chip counts them.
#' @noRd
.app_major_count <- function(fl) {
  if (!is.data.frame(fl) || !nrow(fl) || !("severity" %in% names(fl))) return(0L)
  as.integer(sum(toupper(trimws(as.character(fl$severity))) == "MAJOR", na.rm = TRUE))
}

#' @noRd
.app_major_question <- function(n) {
  if (identical(as.integer(n), 1L)) "You have 1 Major finding. Look at it before you build?"
  else sprintf("You have %d Major findings. Look at them before you build?", as.integer(n))
}

# TRUE while the question holds the package back: a pass with a Major finding,
# not answered "Build as it is". "I'll correct my file first" holds it too, and
# offers the report and workbook instead.
#' @noRd
.app_major_gate_open <- function(rv) {
  .app_all_pass(rv$verdicts) && .app_major_count(rv$flags) > 0L &&
    !identical(rv$major_choice, "as_is")
}

# TRUE while the question is on screen and unanswered: nothing else is open, no
# run is in flight and nothing has been built. Drives the line on the Findings
# tab, which only makes sense while the question waits at the top of the page.
#' @noRd
.app_major_question_open <- function(rv, get) {
  is.null(rv$dl_kind) && is.null(rv$proc) && .app_major_gate_open(rv) &&
    is.null(rv$major_choice) && !.app_build_gate_open(rv, get, skip_major = TRUE)
}

# TRUE for the record's entry of this question (.app_submitter_confirmations).
#' @noRd
.app_is_major_entry <- function(e) identical(e$topic, .APP_MAJOR_TOPIC)

# TRUE when the report and workbook were built to correct the file, not to look
# over the data before building a package. That is the case when the answer to
# the Major findings question (rv$major_choice) is "I'll correct my file first".
# A package is never built on that answer, because it keeps the build locked
# (.app_major_gate_open). It is also the case when `settle_in_file` is TRUE.
#
# Both callers (.banner_action and .render_verdict_banner) ask this only for a
# passing file. They pass `settle_in_file` as TRUE while the app holds an answer
# that leaves the fix to the file: "Not sure, or mixed" for the sensor height
# unit, or "I don't know" for a unit. The record line for each of these answers
# asks the submitter to correct the file and ends "Until then, no submission
# package can be built.". The other answers of that kind leave a Critical
# finding in place, so their file does not pass.
#
# When this is TRUE, the banner and the download note use the words for a
# failing file ("Download them to see what to fix, ...") instead of the words
# for looking over the data ("When you are ready, go back to the build options
# to build your submission package."). Otherwise, the banner would tell the
# submitter to build a package next to a record line that says no package can be
# built.
#' @noRd
.app_built_to_correct <- function(major_choice, settle_in_file = FALSE) {
  identical(as.character(major_choice %||% "")[1], "correct") || isTRUE(settle_in_file)
}

# The Major findings question in the banner, with the build below it. The button
# that shows the Major findings is not an answer: it opens the Findings tab and
# leaves the build locked. The live Build button and the report route are in
# panels that depend on the radio button and are swapped in the browser, like
# the locked placeholder, so choosing an answer redraws nothing. This is safe
# because this is the last gate: no later question can be skipped by the swap.
# `choice` is the answer held on rv, given back to the radio button when the
# banner is drawn again.
#' @noRd
.banner_major_gate <- function(n, choice = NULL, locked, live, note) {
  sel <- as.character(choice %||% character(0))
  if (length(sel) != 1L || is.na(sel) || !sel %in% names(.APP_MAJOR_CHOICES))
    sel <- character(0)
  decision <- .banner_decision_card(
    q = .app_major_question(n),
    why = paste("Major findings do not block your submission, but they often point to",
                "something in your file that is worth fixing, such as a value that looks",
                "wrong."),
    # A filled button on a line of its own, right above the choice, so it is not
    # missed.
    helper = shiny::div(class = "ab-decision-show",
      .app_tab_link(if (n == 1L) "Show me the Major finding" else "Show me the Major findings",
                    "Findings", class = "mebr-show-major", button = TRUE)),
    input = shiny::radioButtons("major_choice", label = NULL,
      choiceNames = unname(as.list(.APP_MAJOR_CHOICES)),
      choiceValues = as.list(names(.APP_MAJOR_CHOICES)),
      selected = sel))
  # The anchor the Findings tab's "Back to the question" scrolls to.
  decision <- htmltools::tagAppendAttributes(decision, id = "major_question")
  picked <- function(v) sprintf("input.major_choice == '%s'", v)
  action <- shiny::tagList(
    shiny::div(class = "ab-action-row",
      shiny::conditionalPanel(sprintf("!(%s) && !(%s)", picked("as_is"), picked("correct")),
                              locked),
      shiny::conditionalPanel(picked("as_is"), live)),
    # What the package holds, beside the live button only.
    shiny::conditionalPanel(picked("as_is"), note),
    # The report route, as the "I don't know" and "Not sure" answers offer it.
    shiny::conditionalPanel(picked("correct"),
      shiny::actionButton("review_as_submitted", "Build report and workbook",
        icon = shiny::icon("file-lines"), class = "btn-primary"),
      shiny::span(class = "ab-note",
        "The report and workbook only, no submission package.")))
  .banner_footer(decision, action, gate = "major", action_side = FALSE)
}

# The line at the top of the Findings tab while the Major findings question
# waits, with a way back to the question. The same line serves one finding or
# several. It asks nothing and uses the app's own "When you are ready" wording.
#' @noRd
.app_major_findings_note <- function() {
  shiny::div(class = "mebr-major-note",
    shiny::icon("circle-question"), " ",
    paste("When you are ready, choose how to continue at the top of the page:",
          "build as it is, or correct your file first."),
    " ",
    shiny::tags$a(href = "#", class = "mebr-major-back", "Back to the question"))
}

# The number on the Review tab's badge: every question still waiting on the
# submitter, plus one while answers are waiting for "Apply and re-check".
#
# A sheet type correction and a duplicate sheet removal take effect only through
# Apply and a re-check. Counting each answer as done when it is ticked would
# send the badge to zero while the build is still refused. So the answers
# waiting for Apply count as one item, the Apply: the badge still goes down as
# the submitter works through the cards, and the button they all wait on is
# counted once.
#
# The badge is not the build gate. "I don't know" for a unit and "Not sure, or
# mixed" for the height unit stop a package, but they are answers with their own
# route (the report and workbook), and nothing on the Review tab can resolve
# them. A badge counting them would never reach zero for a submitter who
# answered honestly. Every other state the gate refuses is counted here
# (test-app-build-gate.R checks this), except the coordinate decision settled on
# the Locations tab, which the badge of that tab counts and this one does not,
# and the Major findings question, which is asked in the banner.
#
# Reads the live input via `get`, like the gate; zero once a build has finished.
#' @noRd
.app_review_badge_count <- function(rv, get) {
  n <- .app_review_counts(rv, get)
  as.integer(n[["open"]] + n[["staged"]])
}

# The titles of the questions the Review tab shows as still to answer (an empty
# circle on its checklist), in the checklist's wording and order. The record of
# "Build the report and workbook anyway" lists these titles and uses their
# number as its count (.app_submitter_confirmations). An answer that is given
# but not applied, and an answer that applies nothing ("I don't know", "Not
# sure", "Yes, or not sure", "I'll add the heights to my file", a campaign
# "No"), are not included. The titles come from the same items as the badge
# (.app_review_items), so the count in the record and the titles it lists cannot
# disagree.
#' @noRd
.app_review_open_titles <- function(rv, get) {
  it <- .app_review_items(rv, get)
  vapply(Filter(function(i) i$open > 0L, it), function(i) i$title, character(1))
}

# The titles of the questions answered on the Review tab that still wait for
# "Apply and re-check". A report built now does not contain those answers, and
# its record says so. The answers that apply nothing are not included. The
# record of a build holds them as they stand ("I don't know", "Yes, or not
# sure", "I'll add the heights to my file", a campaign "No", a sheet ticked to
# build as named, a height confirmed as recorded).
#' @noRd
.app_review_unapplied_titles <- function(rv, get) {
  it <- .app_review_items(rv, get)
  vapply(Filter(function(i) isTRUE(i$staged), it), function(i) i$title, character(1))
}

# Joins titles into a list for a sentence of the record, e.g., 'A', or 'A' and
# 'B', or 'A', 'B' and 'C'. A title that has single quotes of its own (e.g.,
# "Choose a licence for the rows that give 'CC-BY-NC'") is put in double quotes
# instead. Otherwise its end would be two single quotes in a row, which the PDF
# sets as a closing double quote.
#' @noRd
.app_titles_phrase <- function(titles) {
  t <- as.character(titles)
  q <- ifelse(grepl("'", t, fixed = TRUE), sprintf("\"%s\"", t), sprintf("'%s'", t))
  n <- length(q)
  if (n < 2L) return(q)
  paste(paste(q[-n], collapse = ", "), "and", q[n])
}

# TRUE where the banner offers "Build the report and workbook anyway": a
# failing file whose every Critical is a question the app asks
# (.banner_action). The same `generate` input as the plain button.
#' @noRd
.app_anyway_offered <- function(rv) {
  v <- rv$verdicts
  length(v) > 0L && !.app_all_pass(v) && is.null(rv$dl_kind) &&
    .app_verify_dup_count(rv$sheet_detections) == 0L && .app_criticals_all_answerable(rv)
}

# The questions of the Review tab, one item each, in the order of its checklist.
# Each item has a `title` (the title the question has while it is unanswered,
# .app_q_title_*). It also has `open`, how many of its parts are unanswered (the
# badge adds these up), and `staged`, TRUE when something in it is answered and
# waits for "Apply and re-check". The badge and the record of a report built
# past a question both use this list, so the number the record gives and the
# titles it names are the same items. The coordinate decision made on the
# Locations tab is not an item: the badge of that tab counts it, and the Review
# tab only points to it.
#' @noRd
.app_review_items <- function(rv, get) {
  if (is.null(rv$verdicts) || !length(rv$verdicts) || !is.null(rv$dl_kind))
    return(list())
  # A rejected file: no questions.
  if (.app_review_withheld(rv$verdicts)) return(list())
  items <- list()
  item <- function(title, open = 0L, staged = FALSE)
    items[[length(items) + 1L]] <<- list(title = title, open = as.integer(open),
                                         staged = isTRUE(staged))
  det <- rv$sheet_detections
  units <- .app_verify_units(det)
  sheet_on <- .app_sheet_staged_flags(units, get)
  unc <- .app_verify_uncertain(det)
  unc_on <- .app_verify_ack_flags(unc, get)
  dups <- .app_verify_duplicates(det)
  dup_on <- .app_verify_drop_flags(dups, get)
  # The decimal restore is the one coordinate decision listed on this tab: it is
  # picked on the Locations tab and applied with this tab's Apply and re-check.
  geo_case <- .app_geo_build_case(rv$flags, rv$meta_preview)
  geo_confirmed <- isTRUE(rv$decimal_restore) ||
    .app_transforms_changed_coords(rv$geo_transforms)
  geo_staged <- isTRUE(rv$decimal_restore_staged) && !isTRUE(rv$decimal_restore)
  restore_open <- .app_geo_is_verify_case(geo_case) && !geo_confirmed && !geo_staged
  # Height items exist only on a PASS (the confirm layer is hidden otherwise), and
  # read the same live card set the cards and the gate do.
  ha <- .app_all_pass(rv$verdicts)
  hd <- if (ha) .app_active_height_detections(rv$height_detections,
                                              rv$sensor_height_convert) else list()
  h_keep <- .app_verify_height_ack_flags(hd, get)
  h_fix  <- .app_verify_height_convert_flags(hd, get)
  h_unit <- if (ha && .app_has_heights(rv)) get("heights_unit") else NULL
  ud <- rv$unit_detections %||% list()
  picks <- .app_unit_picks(ud, get)
  ld <- rv$licence_detections %||% list()
  lic_picks <- .app_licence_picks(ld, get)
  # The height question: open until the box holds one number, or the other
  # answer, "I'll add the heights to my file", is picked (it applies nothing, like
  # "Not sure, or mixed" for the unit). Text that is not a number leaves it open,
  # since there is nothing Apply could write.
  hq <- rv$missing_height_detections %||% list()
  height_typed <- !is.na(.app_height_reading(.app_height_text(hq, get),
                                             if (length(hq)) hq[[1]])$value)
  height_in_file <- identical(.app_height_choice(hq, get), "file")
  # The campaign question: open until it is answered; a "yes" waits on Apply.
  cd <- rv$campaign_detections %||% list()
  camp_pick <- .app_campaign_pick(cd, get)
  # The copied-series question: open while a pair is unanswered; a "No" waits
  # on Apply, and "Yes, or not sure" is an answer that applies nothing.
  dd <- rv$dup_series_detections %||% list()
  dpk <- .app_dup_series_picks(dd, get)

  # The units come first, as on the checklist: "I don't know" is an answer, with
  # its own route, and applies nothing.
  for (j in seq_along(ud))
    item(.app_q_title_unit(ud[[j]]), open = !nzchar(picks[j]),
         staged = nzchar(picks[j]) && picks[j] != "unknown")
  for (j in seq_along(ld))
    item(.app_q_title_licence(ld[[j]]), open = !nzchar(lic_picks[j]),
         staged = lic_picks[j] %in% .LICENCE_ACCEPTED)
  if (length(hq))
    item(.app_q_title_height(hq[[1]]), open = !(height_typed || height_in_file),
         staged = height_typed)
  if (length(cd))
    item(.app_q_title_campaign(cd), open = !nzchar(camp_pick),
         staged = identical(camp_pick, "yes"))
  if (length(dd))
    item(.app_q_title_dup_series(length(dd)), open = any(!nzchar(dpk)),
         staged = any(dpk == "no"))
  if (restore_open || geo_staged)
    item(.app_q_title_coordinates(), open = restore_open, staged = geo_staged)
  if (length(units))
    item(.app_q_title_sheet_types(), open = sum(!sheet_on), staged = any(sheet_on))
  for (j in seq_along(dups))
    item(.app_q_title_duplicate(dups[[j]]), open = !dup_on[j], staged = dup_on[j])
  for (j in seq_along(unc))
    item(.app_q_title_uncertain(unc[[j]]), open = !unc_on[j])
  # A card confirmed as recorded at an Apply is a decision made, not an item
  # (.app_height_acks_settled).
  h_settled <- .app_height_acks_settled(hd, rv, get)
  for (j in seq_along(hd)) {
    if (h_settled[j]) next
    item(.app_q_title_height_card(hd[[j]]), open = !(h_keep[j] || h_fix[j]),
         staged = h_fix[j])
  }
  # The unit question: answered "Centimetres", "Not sure, or mixed" or by a
  # conversion already applied, it is not open; metres and millimetres wait on
  # Apply.
  converted <- !is.null(.app_applied_unit(rv$sensor_height_convert))
  if (ha && .app_has_heights(rv))
    item(.app_q_title_height_unit(),
         open = !(isTRUE(h_unit %in% c("cm", "unsure", "metres", "mm")) || converted),
         staged = length(.app_staged_unit_convert(rv$sensor_height_convert, h_unit)) > 0L)
  # The DOI question, last: it asks about the package, not about the data. On any
  # verdict (a failing file is asked too); an answer applies nothing, so it is
  # never staged.
  if (length(.app_doi_dois(rv)))
    item(.DOI_CHECKLIST_TITLE, open = is.null(.app_doi_pick(rv)))
  items
}

# The badge's two parts: `open`, the questions not answered, and `staged`, 1
# while answers wait on "Apply and re-check".
#' @noRd
.app_review_counts <- function(rv, get) {
  it <- .app_review_items(rv, get)
  c(open = as.integer(sum(vapply(it, function(i) i$open, integer(1)))),
    staged = as.integer(any(vapply(it, function(i) i$staged, logical(1)))))
}

# TRUE when the sensor-height confirmation gate is still open, so the build must
# be blocked. On a passing file with heights, the gate stays open until every
# confirmation card is acknowledged and the sensor-height unit question is
# answered "Centimetres" or a conversion has been applied (.app_height_pending).
# Reads the answers via `get` (the server's `ans`). The Build button's handler
# checks it through .app_build_gate_open, and the banner reads the same counts
# from .app_heights_open, so the two cannot disagree and no path can skip a
# confirmation that is mandatory. The banner alone is not enough: a coordinate
# tick could otherwise authorise the build around it.
#' @noRd
.app_heights_gate_open <- function(rv, get) sum(.app_heights_open(rv, get)) > 0L

# What the height gate still waits for, as counts: `cards`, the height cards not
# yet confirmed as recorded, and `unit`, 1 while the sensor-height unit question
# is open. The gate is their sum; the banner says which one it is, so a single
# unit question is not called "the sensor height questions".
#' @noRd
.app_heights_open <- function(rv, get) {
  ha   <- .app_all_pass(rv$verdicts)
  # Use the SAME live-detection set the cards/badge show, so a detection that has
  # no card (the heights that look like metres or millimetres) is not counted by
  # the gate either (it is not shown, so it could never be acknowledged -
  # counting it would deadlock the build).
  hd_g <- if (ha)
    .app_active_height_detections(rv$height_detections, rv$sensor_height_convert)
    else list()
  height_on <- .app_verify_height_ack_flags(hd_g, get)
  converted <- !is.null(.app_applied_unit(rv$sensor_height_convert))
  cards <- .app_height_pending(hd_g, FALSE, height_on, NULL, converted = converted)
  total <- .app_height_pending(hd_g, ha && .app_has_heights(rv), height_on,
                               get("heights_unit"), converted = converted)
  c(cards = as.integer(cards), unit = as.integer(total - cards))
}
# Of the height answers that .app_heights_open counts as open, the ones that are
# already answered and only wait for "Apply and re-check". It returns the same
# pair of counts, c(cards, unit): the height cards answered with their fix
# (moving a sensor to the other side of the ground surface), and 1 when the unit
# question is answered metres or millimetres. Both are 0 unless the file passes.
#
# The height gate (.app_heights_gate_open) still counts these as open, because
# nothing is converted until Apply. The banner subtracts them
# (.app_heights_left, via the "staged" attribute) so it does not ask for an
# answer the submitter has just given, e.g., "Tell us the unit of your sensor
# heights" right after Metres was picked.
#' @noRd
.app_heights_staged <- function(rv, get) {
  ha <- .app_all_pass(rv$verdicts)
  hd <- if (ha)
    .app_active_height_detections(rv$height_detections, rv$sensor_height_convert)
    else list()
  fix_on <- .app_verify_height_convert_flags(hd, get) &
    !.app_verify_height_ack_flags(hd, get)
  unit_staged <- ha && .app_has_heights(rv) &&
    length(.app_staged_unit_convert(rv$sensor_height_convert, get("heights_unit"))) > 0L
  c(cards = as.integer(sum(fix_on)), unit = as.integer(unit_staged))
}
# What is still to be answered: the open counts less those answered and waiting
# for Apply (the "staged" attribute the server attaches, .app_heights_staged).
#' @noRd
.app_heights_left <- function(open) {
  st <- attr(open, "staged")
  if (is.null(st)) st <- c(cards = 0L, unit = 0L)
  c(cards = max(0L, as.integer(open[["cards"]] - st[["cards"]])),
    unit  = max(0L, as.integer(open[["unit"]] - st[["unit"]])))
}
# TRUE/FALSE per duplicate: is its "remove this sheet" box ticked? Reads the
# verify_drop_<j> checkbox inputs via `get`; unticked default = FALSE.
#' @noRd
.app_verify_drop_flags <- function(dups, get) {
  if (!length(dups)) return(logical(0))
  vapply(seq_along(dups), function(j) isTRUE(get(sprintf("verify_drop_%d", j))),
         logical(1))
}
# The number of "to review" items for the banner pointer: every duplicate sheet
# plus every uncertain sheet. It is a nudge shown before Verify, so it counts
# all of them, as the pointer also counts every unit.
#' @noRd
.app_verify_review_count <- function(detections) {
  .app_verify_dup_count(detections) + length(.app_verify_uncertain(detections))
}

# The number of "to confirm" items on the Review tab that the submitter can act
# on. These are the correctable sheet role decisions, plus the decimal restore
# of the coordinates (picked on the Locations tab, the only coordinate decision
# applied from this tab) when it is not yet confirmed. It drives the banner
# pointer; the tab badge has its own count, .app_review_badge_count.
#' @noRd
.app_verify_pending_count <- function(detections, geo_case = "none",
                                      geo_confirmed = FALSE) {
  length(.app_verify_units(detections)) +
    as.integer(.app_geo_is_verify_case(geo_case) && !isTRUE(geo_confirmed))
}

# A pointer for the banner that says how many things there are to resolve (e.g.,
# "3 things to resolve") and links to the Review tab. NULL when nothing is
# pending (no sheet corrections, no duplicate or uncertain sheets, no coordinate
# decision).
#' @noRd
.app_verify_pointer <- function(detections, geo_case = "none", geo_confirmed = FALSE) {
  confirm <- .app_verify_pending_count(detections, geo_case, geo_confirmed)
  review  <- .app_verify_review_count(detections)
  total   <- confirm + review
  if (total < 1L) return(NULL)
  thing <- function(n) if (n == 1L) "thing" else "things"
  # One combined count: everything the submitter resolves on the Review tab -
  # actionable confirmations (which gate the build) and review-only items
  # (duplicate / uncertain) - all read as "N to resolve".
  lead <- sprintf("%d %s to resolve", total, thing(total))
  shiny::div(class = "ab-verify-cta",
    shiny::div(class = "ab-verify-cta-text",
      shiny::icon("clipboard-check"), " ",
      shiny::HTML(sprintf("<b>%s.</b>", lead))),
    .app_tab_link(shiny::tagList("Go to the Review tab ", shiny::icon("arrow-right")),
                  "Verify", class = "ab-verify-go"))
}

# One "not ready to build?" off-ramp (an alternative to building). It is an
# icon, then the link or lead-in text and a muted explanation on the same line,
# so it reads as one quiet line and not as two stacked grey sentences.
#' @noRd
.banner_offramp_row <- function(icon, ...) {
  shiny::div(class = "ab-offramp-row",
    shiny::icon(icon, class = "ab-offramp-ico"),
    shiny::div(class = "ab-offramp-body", ...))
}

# The secondary "not ready to build?" group of off-ramps (alternatives to
# building) below a decision card's build button. A thin divider and a small
# label set the off-ramps clearly apart from the primary build path above them.
# Renders nothing when there are no off-ramps.
#' @noRd
.banner_offramps <- function(..., label = "Not ready to build?") {
  rows <- Filter(Negate(is.null), list(...))
  if (!length(rows)) return(NULL)
  shiny::tagList(
    shiny::div(class = "ab-offramps-sep"),
    shiny::div(class = "ab-offramps-label", label),
    shiny::div(class = "ab-offramps", rows))
}

# The two ways out of any question the app asks, for every card on the Review
# tab and every coordinate question on the Locations tab. One helper keeps the
# wording the same everywhere. Without it, some questions had both ways out,
# some one and most none, so a submitter who could not answer was stuck or not,
# depending on the question.
#
# 1. Build the report and workbook first: the report-only build
#   (do_review_build). It applies none of the answers waiting for Apply, except
#   a coordinate answer confirmed on the Locations tab, and builds no package.
#   It is a link with a class rather than an input id, because several cards
#   show it at once and an id must be unique; one click handler in app_ui fires
#   the single route_review_build input. It is offered only until an answer is
#   applied (see .app_answers_applied): the row shows while
#   output.answers_applied is false.
# 2. Write to a person: the contact address as a mailto link, also written out
#   for anyone without a mail program. Always offered. The questions ask for the
#   submitter's own knowledge, so the team can explain a question or check a
#   misreading, but cannot answer for the submitter.
#
# `where` picks the words of the second route. "review" is the one shared line
# at the bottom of every Review question. "locations" is the Locations tab's
# own, because the review line names logger manuals and export headers, which do
# not help with a location question. Both end with the address from
# .mdb_contact().
#' @noRd
.app_question_routes <- function(where = c("review", "locations")) {
  where <- match.arg(where)
  contact <- .mdb_contact()
  team_row <- .banner_offramp_row("envelope",
    shiny::span(class = "ab-offramp-lead", "Not sure what to answer?"),
    if (identical(where, "locations"))
      paste(" The maps below show what each reading means for your sites, and your GPS",
            "records or field notes say where they really are. If neither reading fits,",
            "or you think we read your coordinates wrong, please write to the MDB team at ")
    else
      paste(" The answer is usually in the logger's manual, the header of the logger's",
            "export file, your field notes, or with your co-authors. If the question does",
            "not fit your file, or you think we read your file wrong, please write to the",
            "MDB team at "),
    shiny::tags$a(href = .app_mailto(contact,
                    subject = "Question about the MDB submission check"),
                  contact),
    ".")
  .banner_offramps(
    htmltools::tagAppendAttributes(
      .banner_offramp_row("magnifying-glass",
        shiny::tags$a(href = "#", class = "mebr-review-build",
                      "Build the report and workbook first"),
        shiny::span(class = "ab-offramp-note",
          # This leaves out the answers still waiting for Apply, but includes a
          # coordinate answer confirmed on the Locations tab. The text after the
          # link is two whole sentences, in words that do not assume the
          # button's name, so it does not read as a broken sentence.
          paste(": they are made from your file as it is now, without the answers you",
                "have not yet applied. They are not a submission package, but they show",
                "what we found."))),
      # What shiny::conditionalPanel() would write is put on the row itself, so
      # the row keeps its place in the off-ramp layout instead of sitting in a
      # wrapper.
      `data-display-if` = "!output.answers_applied", `data-ns-prefix` = ""),
    team_row,
    label = "Not ready to answer?")
}

# TRUE when any of the answers that a build on the data as sent leaves out (see
# launch_run) has been applied. From then on, "Build the report and workbook
# first" is withdrawn. That build uses the data exactly as sent, so after an
# Apply it would give a report without the answers already given. Its result
# would also replace the screen those answers had produced: a submitter who had
# just reached a pass would be shown "Needs changes" with the Critical they had
# resolved. Stepping back to before the Apply brings the route back. The other
# report-only builds ("Not sure", "I don't know") keep the applied answers
# instead (see do_review_build).
#' @noRd
.app_answers_applied <- function(rv) {
  length(rv$unit_answers) > 0L || length(rv$licence_answers) > 0L ||
    length(rv$height_answer) > 0L || length(rv$sheet_reclassify) > 0L ||
    length(rv$sheet_drop) > 0L || length(rv$sensor_height_convert) > 0L ||
    length(rv$campaign_answers) > 0L || length(rv$dup_series_answers) > 0L ||
    isTRUE(rv$decimal_restore)
}

#' @noRd
# Compose the full-width stacked footer (decision card + action) and tag it so
# .render_verdict_banner renders it below the verdict row rather than in the
# narrow side column.
#' @noRd
.banner_footer <- function(decision, action, gate = "geo", action_side = TRUE) {
  # By default the action is lifted into the banner's top-right side column via
  # the side_action attribute, and only the decision card, if any, stacks below.
  # Only the sheet type and uncertain sheet gates use this, and their action is
  # the pointer to the Review tab (.app_review_cta). The others (Major findings,
  # duplicate sheet, coordinates, units, heights, DOI and the other answerable
  # questions) pass action_side = FALSE and keep their action full-width in the
  # footer.
  out <- if (isTRUE(action_side))
    shiny::div(class = "ab-footer", decision)
  else
    shiny::div(class = "ab-footer", decision,
      if (!is.null(action)) shiny::div(class = "ab-action", action))
  attr(out, "banner_layout") <- "footer"
  # Which kind of confirmation this footer gates on, so the verdict copy above can
  # name it: a coordinate decision ("geo", the default) reads differently from a
  # sheet-type confirmation ("sheet") that lives on the Review tab. Every gate has
  # its own tag, so the subtitle never describes a question that is not open.
  attr(out, "gate") <- gate
  if (isTRUE(action_side)) attr(out, "side_action") <- action
  out
}

# A note on what the build changed about the findings, when it changed any.
#
# A build that applies a confirmed decision re-validates, so the counts change:
# e.g., choosing the coordinate swap resolves the swap and country-mismatch
# findings and leaves an Adjusted one behind. The note tells the submitter that
# their choice fixed something. Without it, the finding counts shown as chips
# would appear to have changed on their own.
#' @noRd
.app_build_resolved_note <- function(rv) {
  before <- rv$check_state$flags; after <- rv$flags
  if (is.null(before) || is.null(after)) return(NULL)
  if (!is.data.frame(before) || !is.data.frame(after)) return(NULL)
  if (!nrow(before) || !("severity" %in% names(before))) return(NULL)
  n <- function(d, s) sum(toupper(as.character(d$severity)) == s, na.rm = TRUE)
  fixed <- (n(before, "CRITICAL") - n(after, "CRITICAL")) +
           (n(before, "MAJOR") - n(after, "MAJOR")) +
           (n(before, "MINOR") - n(after, "MINOR"))
  adj <- n(after, "ADJUSTED") - n(before, "ADJUSTED")
  if (fixed <= 0L && adj <= 0L) return(NULL)
  msg <- if (fixed > 0L && adj > 0L) {
    sprintf("What you confirmed resolved %d finding%s, and %s now listed as Adjusted.",
            fixed, if (fixed == 1L) "" else "s",
            if (adj == 1L) "the change we made is" else
              sprintf("the %d changes we made are", adj))
  } else if (fixed > 0L) {
    sprintf("What you confirmed resolved %d finding%s.", fixed,
            if (fixed == 1L) "" else "s")
  } else {
    sprintf("%s now listed as Adjusted.",
            if (adj == 1L) "The change we made is" else
              sprintf("The %d changes we made are", adj))
  }
  shiny::div(class = "ab-note mt-1", shiny::icon("circle-check"), " ", msg)
}

.banner_action <- function(rv, uncertain_acked = FALSE,
                           heights_confirmed = TRUE, heights_unsure = FALSE,
                           units_confirmed = TRUE, units_unknown = FALSE,
                           geo_open = FALSE, heights_open = NULL,
                           major_choice = NULL, doi_open = FALSE) {
  if (!is.null(rv$dl_kind)) {
    report_only <- .app_dl_report_only(rv)
    lab <- if (identical(rv$dl_kind, "package"))
      "Download submission package (.zip)"
      else if (report_only) "Download report (.zip)"
      else "Download report and workbook (.zip)"
    # The size of the zip file the download button gives, which the build made
    # (rv$dl_bytes). It is shown up front because a package with a large
    # timeseries can run to tens of megabytes, more than many mail systems
    # accept. The size is left out when the build could not zip the package,
    # rather than estimated: summing the files would miss the csv/ folder, and
    # the uncompressed CSVs are many times the size of the zip.
    dl_sz <- .app_fmt_size(rv$dl_bytes %||% NA_real_)
    dl_sz <- if (is.na(dl_sz)) "" else paste0(" · ", dl_sz)
    # The download note next to the button. For a package, it lists what is
    # inside of the zip archive. A passing file's report and workbook have
    # nothing to correct, and are primarily intended for looking over the data
    # before building the package (the "Build the report and workbook first"
    # link on the question cards of the Review and Locations tabs). The
    # exception is a report and workbook built to correct the file first
    # (.app_built_to_correct): after "I'll correct my file first" on the Major
    # findings question, or while an answer that leaves the fix to the file is
    # held ("Not sure, or mixed" for the height unit, "I don't know" for a
    # unit). Those get the failing file's note.
    note <- if (identical(rv$dl_kind, "package"))
      paste0(.oxford(.app_dl_parts(rv$dl_names)), dl_sz)
    else if (!report_only && isTRUE(all(rv$verdicts == "PASS")) &&
             !.app_built_to_correct(major_choice,
                                    isTRUE(heights_unsure) || isTRUE(units_unknown)))
      paste0("look them over before you build your package", dl_sz)
    else
      sprintf("use %s to correct your file, then upload it again%s",
              if (report_only) "it" else "them", dl_sz)
    # A way back from the built result to the verdict + build choices (e.g. to
    # pick a different EPSG, or to build for real after a review run). The
    # validated state is retained, so this just discards the build's files; the
    # Build button re-runs from the upload. Label names what is behind: build
    # choices on a PASS, the plain result on a FAIL.
    back_lbl <- if (isTRUE(all(rv$verdicts == "PASS")))
      "Back to build options" else "Back to the result"
    back <- shiny::div(class = "ab-back",
      shiny::actionLink("build_back",
        shiny::tagList(shiny::icon("arrow-left"), " ", back_lbl)))
    return(shiny::tagList(
      shiny::downloadButton("download", lab, class = "btn-primary"),
      shiny::span(class = "ab-note", note),
      .app_build_resolved_note(rv),
      back))
  }
  if (identical(rv$mode, "generate") && !is.null(rv$proc)) {
    return(.app_progress_side(rv, label = "Building\u2026"))
  }
  v <- rv$verdicts
  if (is.null(v) || !length(v)) return(NULL)
  retry <- !is.null(rv$build_note)
  # A duplicate sheet can be neither packaged nor reclassified, so whatever the
  # verdict, the submitter has to make an explicit choice instead of getting a
  # live build button by default. The choice is to remove the sheet on the
  # Review tab and check again (the file may then pass and be submittable), or
  # to build only the report and workbook with the sheet kept. This check sits
  # before the PASS/FAIL split so that it also replaces the plain FAIL button
  # "Build report and workbook", which would otherwise be live without any such
  # choice.
  if (.app_verify_dup_count(rv$sheet_detections) > 0L) {
    # One card, two choices. The banner subtitle above states the problem, so
    # neither this card nor its call to action repeats it. Otherwise, the
    # subtitle, the card and the call to action would read as three stacked
    # cards saying the same thing.
    choices <- shiny::tagList(
      # Primary path: go to the Review tab to remove it (a re-check then decides the
      # outcome). Styled as the prominent call to action.
      shiny::div(class = "ab-verify-cta",
        shiny::div(class = "ab-verify-cta-text",
          shiny::icon("clipboard-check"), " ",
          shiny::HTML("<b>Remove the duplicate</b> on the Review tab, then check again.")),
        .app_tab_link(shiny::tagList("Go to the Review tab ", shiny::icon("arrow-right")),
                      "Verify", class = "ab-verify-go")),
      # The alternative is to build only the report and workbook, in one click,
      # as the "Build the report and workbook first" link on the duplicate
      # sheet's card does. No confirm tick stands in front of this button, so
      # the build takes one click here as well. The button says "only" and the
      # note beside it says there is no package, so nobody gets a package by
      # accident. The button is outlined, so removing the duplicate stays the
      # primary path.
      shiny::div(class = "mt-3",
        shiny::actionButton("review_as_submitted", "Build report and workbook only",
          icon = shiny::icon("file-lines"), class = "btn-outline-primary"),
        shiny::span(class = "ab-note ms-2",
          "The report and workbook only, no submission package.")))
    decision <- .banner_decision_card(q = "How would you like to continue?",
      why = NULL, helper = NULL, input = choices)
    return(.banner_footer(decision, action = NULL, gate = "duplicate", action_side = FALSE))
  }
  if (all(v == "PASS")) {
    lab  <- if (retry) "Try again" else "Build submission package"
    # The parts the package will hold, as a note beside the button. After the
    # build, the download's note names the same parts in the same words, read
    # from the built files (.app_dl_parts).
    note <- shiny::span(class = "ab-note",
      paste(.app_package_parts(n_sources = .app_n_sources(rv)), collapse = " \u00b7 "))
    # A placeholder that looks locked (grey, with a lock icon) until the
    # submitter has chosen. The browser then swaps it for the live build button
    # without re-rendering, depending on the radio button of the Major findings
    # question (see .banner_major_gate). When nothing gates the build, the live
    # button is used directly.
    locked <- shiny::tags$button(type = "button", class = "btn btn-locked",
      disabled = NA, shiny::icon("lock"), paste0(" ", lab))
    live   <- shiny::actionButton("generate", lab,
      icon = shiny::icon("box-archive"), class = "btn-primary")
    # When a Major geolocation flag fired, or the pipeline changed the
    # coordinates, the submitter has to make an explicit choice about which
    # coordinates are built before the build unlocks. The choice is made on the
    # Locations tab, and each option names its data outcome, so confirming is
    # never ambiguous. Confirming a swap builds the swapped coordinates,
    # confirming the coordinates as submitted builds the originals, and an
    # optional swap (Case B) offers both. A Minor outlier gets only the
    # advisory, not this gate.
    if (isTRUE(geo_open)) {
      # The decision is made on the Locations tab, beside the maps it needs. The
      # banner only names it and links there. If the banner held the control, an
      # unrelated re-render could wipe a tick, and a submitter could confirm
      # coordinates they had never looked at.
      geo_case <- .app_geo_build_case(rv$flags, rv$meta_preview)
      lead <- switch(geo_case,
        swap_optional   = "<b>Choose which coordinates to build.</b> Your sites fit your declared country only when latitude and longitude are swapped.",
        swap_impossible = "<b>Choose which coordinates to build.</b> These are out of range as submitted, and valid when latitude and longitude are swapped.",
        crs_wgs84       = "<b>Choose which coordinate system to build.</b> Your values look like degrees, but the declared system is not.",
        .app_geo_confirm_lead(rv))
      return(.banner_footer(NULL, .app_geo_cta(lead), gate = "geo",
                            action_side = FALSE))
    }
    # A sheet whose columns match a different type than its name is Major, so it
    # does not fail the dataset. But building now would package the sheet under
    # the wrong type, which can drop the columns that belong only to the right
    # one. The build is therefore gated behind confirming the sheet types on the
    # Review tab. Unlike the coordinate decision, this unlocks through a server
    # re-check, not a tick in the browser: the submitter confirms on the Review
    # tab and applies. The banner therefore only shows a pointer to the Review
    # tab (.app_review_cta), not a locked button that is swapped for a live one.
    n_sheets <- length(.app_verify_units(rv$sheet_detections))
    if (n_sheets > 0L) {
      q <- if (n_sheets == 1L)
        "One of your sheets looks like a different type than its name."
      else
        sprintf("%d of your sheets look like a different type than their name.", n_sheets)
      # There is no decision card. The Review tab's own card already says this,
      # with the evidence attached (which columns, and which sheet they belong
      # to), so a thinner version here would only repeat it.
      action <- .app_review_cta(sprintf(
        "<b>Confirm your sheet types.</b> %s", q))
      return(.banner_footer(NULL, action, gate = "sheet"))
    }
    # A duplicate sheet is handled before the PASS/FAIL split above, so it
    # forces the same explicit choice whether the dataset passes or fails.
    # An uncertain sheet (columns are a mix) is packaged as-named. It may be fine, so
    # rather than a re-check it gates on an acknowledgement: the submitter reviews it on
    # the Review tab and ticks "build as-is" (unlocks here, no re-check), or fixes the
    # file. `uncertain_acked` is true once every uncertain sheet has been ticked.
    n_unc <- length(.app_verify_uncertain(rv$sheet_detections))
    if (n_unc > 0L && !isTRUE(uncertain_acked)) {
      q <- if (n_unc == 1L) "One of your sheets doesn't clearly match a type."
           else sprintf("%d of your sheets don't clearly match a type.", n_unc)
      action <- .app_review_cta(sprintf(
        "<b>Review the sheet and confirm</b> you want to submit it as it is. %s", q))
      return(.banner_footer(NULL, action, gate = "uncertain"))
    }
    # The unit questions gate the build before the height questions, because a
    # height we have misread is one column recorded wrongly, whereas a unit we
    # do not know makes every measurement in the series unreadable. Unlike the
    # height cards, the unit questions unlock through a re-check, not a tick:
    # the answer is written into the Metadata sheet and the checks run against
    # it.
    if (!isTRUE(units_confirmed)) {
      # "I don't know" is a real answer, but no package can be submitted after
      # it. The clear action is therefore to build the report and workbook,
      # instead of a locked package button.
      if (isTRUE(units_unknown)) {
        decision <- .banner_decision_card(
          # The text is worded as what the submitter told us, not as a fact
          # about the submitter.
          q = "You indicated that you don't know what unit some of your values are in.",
          why = paste("We can build the report and workbook so you can check your data.",
                      "Find out what the sensor recorded, correct your file and",
                      "upload it again."),
          helper = NULL, input = NULL)
        action <- shiny::tagList(
          shiny::actionButton("review_as_submitted", "Build report and workbook",
            icon = shiny::icon("file-lines"), class = "btn-primary"),
          shiny::span(class = "ab-note",
            "The report and workbook only, no submission package."))
        return(.banner_footer(decision, action, gate = "unit_unknown",
                              action_side = FALSE))
      }
      action <- .app_review_cta(paste(
        "<b>Tell us the unit</b> of some of your values.",
        "Without it they cannot be published."))
      return(.banner_footer(NULL, action, gate = "unit", action_side = FALSE))
    }
    # Sensor-height questions gate the build until they are answered on the
    # Review tab. Keeping a height as recorded, or answering centimetres,
    # unlocks it at once, like the tick for an uncertain sheet, with no
    # re-check. An answer that changes the heights (a fix, metres or
    # millimetres) counts as open until Apply and re-check. This covers both the
    # height cards (one per finding) and the question about the unit of all
    # heights.
    if (!isTRUE(heights_confirmed)) {
      # "Not sure of the unit" leaves no submittable package, so the main action
      # is to build the report and workbook, instead of a locked package button
      # plus a small secondary action.
      if (isTRUE(heights_unsure)) {
        decision <- .banner_decision_card(
          q = "You indicated that you're not sure of the sensor height unit.",
          why = paste("We can build the report and workbook so you can check your data.",
                      "Correct the unit in your file and upload it again for a",
                      "submittable package."),
          helper = NULL, input = NULL)
        action <- shiny::tagList(
          shiny::actionButton("review_as_submitted", "Build report and workbook",
            icon = shiny::icon("file-lines"), class = "btn-primary"),
          shiny::span(class = "ab-note",
            "The report and workbook only, no submission package."))
        return(.banner_footer(decision, action, gate = "height_unsure", action_side = FALSE))
      }
      # heights_open, from .app_heights_open, counts what is still open: the
      # height cards (`cards`) and the unit question (`unit`). .app_heights_left
      # takes off the answers that only wait for Apply. When heights_open is not
      # given, the cards are counted from the height detections instead.
      left <- if (length(heights_open)) .app_heights_left(heights_open)
      n_h <- if (length(heights_open)) left[["cards"]]
             else length(.app_active_height_detections(rv$height_detections))
      # The card this points to asks the unit outright (and can convert metres or
      # millimetres), so the banner must not presuppose centimetres. Answers that
      # wait only for Apply are not asked for again.
      q <- if (length(heights_open) && sum(left) == 0L)
             "Your sensor height answers are ready to apply."
           else if (n_h > 0L) "Some sensor heights need your confirmation."
           else "Confirm the unit of your sensor heights."
      action <- .app_review_cta(sprintf("<b>%s</b>", q))
      return(.banner_footer(NULL, action, gate = "heights", action_side = FALSE))
    }
    # The DOI question is answered on the Review tab like the sensor heights, so
    # the banner shows a pointer to it with a fixed line of text. It is about
    # the package, so it comes after the questions that decide whether the data
    # can be packaged at all, and before the Major findings question.
    if (isTRUE(doi_open)) {
      action <- .app_review_cta(sprintf("<b>%s</b>", htmltools::htmlEscape(.DOI_GATE_LINE)))
      return(.banner_footer(NULL, action, gate = "doi", action_side = FALSE))
    }
    # Last, once nothing else is open: the Major findings question
    # (.banner_major_gate).
    n_major <- .app_major_count(rv$flags)
    if (n_major > 0L)
      return(.banner_major_gate(n_major, major_choice, locked, live, note))
    return(shiny::tagList(live, note))
  }
  # A FAIL now almost always carries an open unit question, because a missing or
  # impossible unit blocks. The fix for THAT one is a question on the Review
  # tab, not an edit to the file - but the FAIL banner says "fix the critical
  # issues and run the check again" and points only at Findings, so a submitter
  # is told to go and correct something the app was about to ask them. The
  # pointer further down names it. Not on a REJECTED one: there the structure
  # itself could not be read, so answering a unit question changes nothing and
  # pointing at it would waste the submitter's time on the wrong problem.
  # When the questions the app can ask (e.g., the unit, the licence, a sensor
  # height) are the ONLY thing blocking this submission, answering them is the
  # action, and the report is the off-ramp rather than the headline. The
  # generate observer asks the same (.app_anyway_offered), to record the
  # questions left open.
  if (.app_anyway_offered(rv)) {
    # The banner has no line naming what is open. Whatever it named would be
    # either one item out of several, which would read as the whole story, or a
    # repeat of the subtitle directly above it. The Review tab lists every
    # outstanding item, including the coordinate decision, which is made on the
    # Locations tab, and that list is the one place that names them.
    action <- shiny::tagList(
      .app_tab_link(shiny::tagList(shiny::icon("clipboard-check"),
                                   " Answer on the Review tab"),
                    "Verify", class = "btn btn-primary"),
      .banner_offramps(
        .banner_offramp_row("file-arrow-down",
          shiny::actionLink("generate", "Build the report and workbook anyway"),
          # The wording is the same as on the usual FAIL build button, so the
          # same files are not described in two ways on two screens.
          shiny::span(class = "ab-offramp-note",
            ". A PDF report and a review workbook showing where each finding is."))))
    return(.banner_footer(NULL, action, gate = "answerable", action_side = FALSE))
  }
  # A FAIL often carries an open question that the app can ask (e.g., a missing
  # or impossible unit, which blocks). Answering it on the Review tab is the
  # fix, not an edit to the file. The FAIL banner says to fix the Critical
  # findings and check again, and points only at the Findings tab, so this
  # pointer is added to stop the submitter from correcting something the app is
  # about to ask. It is left out for a rejected file: its structure could not be
  # read, so answering a question changes nothing.
  rejected_any <- any(rv$verdicts == "REJECTED", na.rm = TRUE)
  n_unit_q <- if (rejected_any) 0L else length(rv$unit_detections %||% list())
  n_lic_q  <- if (rejected_any) 0L else length(rv$licence_detections %||% list())
  n_h_q    <- if (rejected_any) 0L else length(rv$missing_height_detections %||% list())
  n_c_q    <- if (rejected_any) 0L else as.integer(length(rv$campaign_detections %||% list()) > 0L)
  n_d_q    <- if (rejected_any) 0L else as.integer(length(rv$dup_series_detections %||% list()) > 0L)
  n_q <- n_unit_q + n_lic_q + n_h_q + n_c_q + n_d_q
  # The open questions are named after the one kind of question that is open, or
  # "them" when several kinds are open.
  only <- c(unit = n_unit_q, licence = n_lic_q, height = n_h_q, campaigns = n_c_q,
            copies = n_d_q)
  only <- names(only)[only > 0L]
  unit_nudge <- if (n_q > 0L) shiny::div(class = "ab-offramps",
    .banner_offramp_row("clipboard-check",
      shiny::span(class = "ab-offramp-lead",
        if (n_q == 1L) "One of these you can answer here."
        else sprintf("%d of these you can answer here.", n_q)),
      .app_tab_link(if (length(only) > 1L) "Answer them on the Review tab"
                    else switch(only,
                      unit    = "Tell us the unit on the Review tab",
                      licence = "Choose a licence on the Review tab",
                      height  = "Enter the sensor height on the Review tab",
                      campaigns = "Confirm the campaigns on the Review tab",
                      copies  = "Tell us about the copied series on the Review tab"),
                    "Verify"),
      shiny::span(class = "ab-offramp-note", ", then check again.")))
  # A rejected file gets the rejection report and nothing else (see
  # .app_all_rejected), so the button offers that.
  rejected <- .app_all_rejected(v)
  out <- shiny::tagList(
    shiny::actionButton("generate",
      if (retry) "Try again" else if (rejected) "Build report"
      else "Build report and workbook",
      icon = shiny::icon("file-arrow-down"), class = "btn-primary"),
    shiny::span(class = "ab-note",
      if (rejected) "a PDF report on why your file could not be processed"
      else "a PDF report and a review workbook showing where each finding is"))
  # The nudge text is not part of the action in the side column. It goes up into
  # the banner text, under the subtitle, where the submitter reads what to do
  # now (`body_note`, .render_verdict_banner). The words are the same.
  attr(out, "body_note") <- unit_nudge
  out
}

# TRUE when every dataset in the result was rejected. A rejected file gets the
# rejection report only, because the review workbook is made for a file that
# could be read in full. This prevents the app from offering "the report and
# workbook" and promising a file that never comes.
#' @noRd
.app_all_rejected <- function(v) length(v) > 0L && isTRUE(all(v == "REJECTED"))

# TRUE when at least one dataset in the result is rejected, unlike
# .app_all_rejected, which needs every one. A rejected file could not be read in
# full, so no answer given in the app can change its verdict. The Review tab
# therefore asks nothing and the Locations tab offers no coordinate decision.
# The banner shows no pointer to the Review questions and no note about a
# coordinate decision still to come, but can still ask for a double-check of the
# site locations (.app_geo_advisory). Otherwise, such a file would be asked,
# e.g., two unit questions or a coordinate decision.
#' @noRd
.app_review_withheld <- function(v) length(v) > 0L && isTRUE(any(v == "REJECTED"))

# The Review tab of a rejected file: it asks no questions and says when
# questions will come. It still keeps what was already confirmed and the way
# back, in case an earlier step led to the rejection.
#' @noRd
.app_verify_withheld_panel <- function(n_back = 0L, confirmed = list()) {
  # Only the decisions are listed (not the questions that were not needed, nor
  # the answer to the Major findings question), as in the checklist
  # (.app_verify_checklist).
  confirmed <- .app_earlier_decisions(confirmed)
  shiny::tagList(
    shiny::tags$h6(id = "verify_anchor", class = "mt-3", "Before you can submit"),
    shiny::div(class = "mt-2 text-muted", shiny::icon("circle-info"),
      paste(" Nothing to answer here yet. Your file could not be read in full, so",
            "any questions about your data come once your file can be read. Start",
            "with the problem named at the top of the page, then correct your file",
            "and upload it again.")),
    if (length(confirmed)) shiny::tagList(
      shiny::tags$h6(class = "mt-4", "Confirmed in an earlier step"),
      shiny::div(style = "border-bottom:0.5px solid var(--bs-border-color);",
                 .app_confirmation_lines(confirmed, muted = TRUE))),
    if (isTRUE(n_back > 0L))
      shiny::div(class = "mt-3",
        shiny::actionButton("verify_step_back",
          shiny::tagList(shiny::icon("arrow-left"), " Undo my last decision"),
          class = "btn-outline-secondary btn-sm"),
        shiny::span(class = "text-muted ms-2", style = "font-size:12px;",
          "Takes you back to the point before it, so you can decide again.")))
}

# The findings of a rejected file, as listed in the Findings tab. When a
# Metadata or People sheet is missing from the file, or the run does not
# recognise a sheet as one, the run reports every column of that sheet as an
# empty column, so the submitter would see dozens of findings about columns that
# were never checked, listed as if they had been.
#
# So when the reasons for the rejection (rv$reject_reasons) include
# "missing_metadata" or "missing_people", every finding on that sheet is
# replaced by the one finding that says the sheet is missing
# (CROSSREF_MISSING_SHEET). The run knows the sheet is missing (it is one of the
# reasons the file was rejected), but does not always report that finding, so
# the app adds it when it is not there. Everything else, and every file that was
# not rejected, is listed as the run reports it. The findings file the MDB team
# gets (_FLAGS.csv) is not changed.
#' @noRd
.app_screen_flags <- function(flags, verdicts, reasons = NULL) {
  if (!is.data.frame(flags) || !nrow(flags) || !.app_review_withheld(verdicts))
    return(flags)
  if (!all(c("sheet", "flag_code", "severity") %in% names(flags))) return(flags)
  absent <- c(if ("missing_metadata" %in% reasons) "METADATA",
              if ("missing_people" %in% reasons) "PEOPLE")
  if (!length(absent)) return(flags)
  sh <- toupper(trimws(as.character(flags$sheet)))
  missing_row <- flags$flag_code %in% "CROSSREF_MISSING_SHEET"
  out <- flags[!(sh %in% absent) | missing_row, , drop = FALSE]
  have <- toupper(trimws(as.character(out$sheet[out$flag_code %in% "CROSSREF_MISSING_SHEET"])))
  for (s in rev(setdiff(absent, have))) {     # each is put on top, so Metadata comes first, then People
    row <- out[0, , drop = FALSE][NA_integer_, , drop = FALSE]
    row$sheet <- s
    row$severity <- "Critical"
    row$flag_code <- "CROSSREF_MISSING_SHEET"
    if ("identifier" %in% names(row))
      row$identifier <- as.character(flags$identifier[1] %||% names(verdicts)[1])
    # The kind a Critical finding of this run has (the app does not read it).
    if ("kind" %in% names(row))
      row$kind <- flags$kind[match("Critical", as.character(flags$severity))]
    if ("column" %in% names(row)) row$column <- ""
    if ("detail" %in% names(row)) row$detail <- ""
    out <- rbind(row, out)
  }
  rownames(out) <- NULL
  out
}

# TRUE when the build produced a report without a review workbook, as for a
# rejected file. It looks at the files themselves, so the wording follows what
# the download holds. When there is no list of them, it assumes the usual pair
# of report and workbook.
#' @noRd
.app_dl_report_only <- function(rv) {
  nm <- rv$dl_names %||% character(0)
  identical(rv$dl_kind, "revision") && length(nm) > 0L &&
    !any(grepl("_for_review[.]xlsx$", nm))
}

# The name the download is saved under, after what it holds.
#' @noRd
.app_download_name <- function(rv) {
  suffix <- if (identical(rv$dl_kind, "package")) "submission"
            else if (.app_dl_report_only(rv)) "report"
            else "report-and-workbook"
  paste0(rv$dl_id %||% "submission", "-", suffix, ".zip")
}

# Assemble the banner DOM. `id` labels the dataset next to the status.
#' @noRd
.app_banner <- function(kind, icon_name, status, headline, subtitle,
                        chips = NULL, advisory = NULL, side = NULL, id = NULL,
                        spinning = FALSE, footer = NULL, body_note = NULL) {
  ic <- if (spinning) shiny::icon(icon_name, class = "fa-spin") else shiny::icon(icon_name)
  icon_div <- shiny::div(class = "ab-icon", ic)
  body <- shiny::div(class = "ab-body",
    shiny::span(class = "ab-status", status,
      if (!is.null(id) && nzchar(id))
        shiny::span(class = "ms-2 text-muted ab-id", id)),
    shiny::tags$h3(class = "ab-h", headline),
    if (nzchar(subtitle)) shiny::tags$p(class = "ab-p", subtitle),
    # What to do about the questions the app can ask, in the banner text under
    # the subtitle (.banner_action's `body_note`).
    if (!is.null(body_note)) shiny::div(class = "ab-body-note", style = "margin-top:8px;",
                                        body_note),
    chips, advisory)
  # A pending decision stacks below the verdict at full width (see .banner_footer)
  # so the choice reads as the thing to act on; everything else keeps the compact
  # verdict-left / action-right row.
  if (!is.null(footer))
    shiny::div(class = paste0("app-banner b-", kind, " has-footer"),
      # The side column holds the action that .banner_footer lifted out (the
      # Review tab pointer of the sheet type and uncertain sheet gates), and is
      # empty for the other gates; only the full-width decision card stacks
      # below.
      shiny::div(class = "ab-top", icon_div, body,
        if (!is.null(side)) shiny::div(class = "ab-side", side)),
      footer)
  else
    shiny::div(class = paste0("app-banner b-", kind),
      icon_div, body,
      if (!is.null(side)) shiny::div(class = "ab-side", side))
}

# First-use welcome panel: what the app does and its three steps (upload, check,
# get your result). Shown until the first check produces a verdict.
#' @noRd
.render_welcome <- function() {
  step <- function(n, head, body) shiny::div(class = "wel-step",
    shiny::span(class = "wel-num", n),
    shiny::div(shiny::div(class = "wel-step-h", head),
               shiny::tags$p(class = "wel-step-p", body)))
  shiny::div(class = "app-banner b-idle",
    shiny::div(class = "ab-icon", shiny::icon("clipboard-check")),
    shiny::div(class = "ab-body",
      shiny::span(class = "ab-status", "Get started"),
      shiny::tags$h3(class = "ab-h", "Check your submission"),
      shiny::tags$p(class = "ab-p",
        paste("See what needs fixing in your data, and build a submission",
              "package ready for the MDB team.")),
      shiny::div(class = "wel-steps",
        step("1", "Upload", "Choose your data file using the panel on the left."),
        step("2", "Check", "We check it and flag anything that needs attention."),
        # How the package reaches us: .mdb_send_it() (config.R), which lists
        # every place that says it.
        step("3", "Get your result",
             paste0("See your verdict, then build the submission package if it ",
                    "passes, and ", .mdb_send_it(), ".")))))
}

# What to do with a built package, shown under "Your submission package is
# ready". How the package reaches us is worded by .mdb_send_it() in config.R,
# and config.R lists every place that says it. The address comes from a single
# setting and is shown as a mailto link, written out for submitters without a
# mail program set up. The PDF's "What to do next" box says the same. The result
# is one HTML string, because separate tag arguments would render a stray space
# before the closing period.
#' @noRd
.app_package_next_step <- function(contact = .mdb_contact(), id = NULL) {
  has_id <- length(id) == 1L && !is.na(id) && nzchar(id)
  href <- .app_mailto(contact, subject = paste0("MDB submission package",
                                                if (has_id) paste0(": ", id)))
  link <- sprintf('<a href="%s">%s</a>', htmltools::htmlEscape(href, attribute = TRUE),
                  htmltools::htmlEscape(contact))
  shiny::HTML(paste0("Download it and ", .mdb_send_it(at = link), "."))
}

# The single Result-area output: routes checking / notice / error / idle / verdict.
#' @noRd
.render_verdict_banner <- function(rv, uncertain_acked = FALSE,
                                   heights_confirmed = TRUE, heights_unsure = FALSE,
                                   units_confirmed = TRUE, units_unknown = FALSE,
                                   geo_open = FALSE, heights_open = NULL,
                                   major_choice = NULL, doi_open = FALSE) {
  if (identical(rv$mode, "validate") && !is.null(rv$proc)) {
    return(.app_banner("checking", "spinner", "In progress",
      "Checking your submission\u2026",
      # Not "reading and validating": a re-check resumes from the last check's
      # cleaned data and reads nothing, so this has to describe both. "Page",
      # not "tab": the app's own tabs are what "tab" means everywhere else.
      paste("Working through your data. Large datasets can take a few",
            "minutes. You can leave this page open."),
      side = .app_progress_side(rv, "Checking\u2026"), spinning = TRUE))
  }
  if (!is.null(rv$notice)) {
    return(shiny::div(class = "app-banner b-notice",
      shiny::div(class = "ab-icon", shiny::icon("circle-info")),
      shiny::div(class = "ab-body", shiny::tags$p(class = "ab-p mb-0", rv$notice))))
  }
  if (!is.null(rv$error)) {
    # The raw R error is for us, not the submitter: it appears only inside the
    # "Show technical details" disclosure below, never in the lead.
    msg <- paste(.app_strip_paths(rv$error), collapse = "\n")
    lead <- if (!is.null(rv$error_lead)) {
      # A caller-supplied, already-user-facing message (e.g. the watchdog); shown
      # as-is rather than wrapped in the "invalid submission" phrasing.
      rv$error_lead
    } else {
      .app_error_lead(msg, died = isTRUE(rv$error_died), preflight = rv$preflight)
    }
    return(shiny::div(class = "app-banner b-error",
      shiny::div(class = "ab-icon", shiny::icon("circle-exclamation")),
      shiny::div(class = "ab-body",
        shiny::span(class = "ab-status", "Something went wrong"),
        shiny::tags$p(class = "ab-p mt-1", lead),
        shiny::tags$p(class = "mt-2 mb-1",
          shiny::downloadButton("error_report", "Download error report",
            class = "btn-outline-secondary btn-sm"),
          if (!is.null(rv$error_id))
            shiny::span(class = "text-muted small ms-2",
                        paste0("Reference ", rv$error_id))),
        # The address opens a mail already carrying the reference and the app
        # version, so a report reaches us with what we need to look the run up.
        shiny::tags$p(class = "small text-muted mb-0",
          "Send this file to the MDB team at ",
          shiny::tags$a(href = .app_error_mailto(.mdb_contact(), rv$error_id),
                        .mdb_contact()),
          " so we can look into it."),
        shiny::tags$details(class = "mt-2",
          shiny::tags$summary(class = "small text-muted", "Show technical details"),
          shiny::tags$pre(class = "app-log", msg)))))
  }
  v <- rv$verdicts
  if (is.null(v) || !length(v)) return(.render_welcome())
  spec  <- .verdict_spec(.worst_verdict(v))
  # A rejected file is told why when the reason is known, instead of a general
  # guess at it ("usually implying a missing required sheet or ...").
  if (identical(spec$kind, "rejected") && identical(.worst_verdict(v), "REJECTED")) {
    why <- .app_reject_subtitle(rv$reject_reasons)
    if (!is.null(why)) spec$subtitle <- why
  }
  # Once a build has produced files, the banner headline says the files are
  # ready to download, instead of repeating the verdict prompt shown before the
  # build.
  if (!is.null(rv$dl_kind)) {
    if (identical(rv$dl_kind, "package")) {
      spec$headline <- "Your submission package is ready"
      spec$subtitle <- .app_package_next_step(.mdb_contact(),
                                              if (length(v) == 1L) names(v)[1])
    } else if (.app_dl_report_only(rv)) {
      # A rejected file's report, with no review workbook. A rejected result
      # keeps its subtitle, which names what stopped the file: the Findings tab
      # sends the submitter to "the problem named at the top of the page".
      spec$headline <- "Your report is ready"
      if (!identical(spec$kind, "rejected"))
        spec$subtitle <- paste("Download it to see what to fix, then correct your",
                               "file and upload it again.")
    } else if (isTRUE(all(v == "PASS")) &&
               !.app_built_to_correct(major_choice,
                                      isTRUE(heights_unsure) || isTRUE(units_unknown))) {
      # Nothing blocks a passing file, so there is nothing to correct, and the
      # report and workbook are primarily intended for looking over the data.
      # The package is built from the build options ("Back to build options"
      # below). When the report and workbook were built to correct the file
      # first (see .app_built_to_correct), the wording of the failing file in
      # the last branch below is used instead.
      spec$headline <- "Your report and workbook are ready"
      spec$subtitle <- paste("Download them to look over your data. The review",
                             "workbook highlights the flagged cells. When you are",
                             "ready, go back to the build options to build your",
                             "submission package.")
    } else {
      spec$headline <- "Your report and workbook are ready"
      spec$subtitle <- paste("Download them to see what to fix, then correct your",
                             "file and upload it again. The review workbook",
                             "highlights the flagged cells.")
    }
  }
  # The action either stacks below the verdict (a pending decision or question,
  # on its own card) or sits in the compact side column. .banner_action tags the
  # stacked case so we can place it and adjust the verdict copy to match.
  act      <- .banner_action(rv, uncertain_acked, heights_confirmed, heights_unsure,
                             units_confirmed, units_unknown, geo_open, heights_open,
                             major_choice = major_choice, doi_open = doi_open)
  stacked  <- identical(attr(act, "banner_layout"), "footer")
  gate     <- attr(act, "gate")
  # The Major findings question stacks below like the others, but it is about
  # the build, not the verdict: no answer to it changes the pass. So the verdict
  # line, the passing headline and the advisories stay as they would be without
  # this question.
  major_q  <- stacked && identical(gate, "major")
  # The DOI question stacks below too, and likewise leaves the verdict as it is:
  # no answer to it changes the pass, so the status line reads the verdict, not
  # "waiting for your answers".
  doi_q    <- stacked && identical(gate, "doi")
  # For the sheet type and uncertain sheet gates the pointer to the Review tab
  # is pinned to the side column; every other gate keeps its action in the
  # footer.
  side_act <- attr(act, "side_action")
  # The status line gives the verdict in the words of the report and the package
  # (PASS, FAIL, REJECTED) once nothing open in the app can change it. Without
  # this, a submitter could not tell a FAIL from a REJECTED until they had the
  # files. While a question on the Review or Locations tab is open (a stacked
  # decision card), answering it can still change the verdict, so the line says
  # that instead.
  worst <- .worst_verdict(v)
  if (worst %in% c("PASS", "FAIL", "REJECTED"))
    spec$status <- if (!is.null(rv$dl_kind) || !stacked || major_q || doi_q) paste("Verdict:", worst)
                   else "Verdict: waiting for your answers"
  # PASS says the notes are advisory in its subtitle; only FAIL needs this line.
  advisory <- if (identical(spec$kind, "fail"))
    shiny::div(class = "ab-advisory", shiny::HTML(
      "Only <b>Critical</b> findings block a submission. Major and Minor ones are advisory."))
  # A geolocation flag is easy to overlook on a PASS (a wrong country or swapped
  # coordinates does not block acceptance), so the banner shows a nudge to
  # double-check the map and the coordinates. The nudge is meant for before the
  # submitter has decided, so it is left out while a build is running (rv$proc,
  # the running process) and after it has finished (rv$dl_kind, the kind of
  # download). With a Major flag, a build can start only after the coordinate
  # decision is confirmed. Showing the nudge then would only nag. It is also
  # left out when a gate other than the Major findings question is stacked
  # below: that gate already says where to go (for the coordinates, the
  # Locations tab), and the amber advisory would only repeat it.
  buildable <- isTRUE(all(rv$verdicts == "PASS"))
  if (is.null(rv$dl_kind) && is.null(rv$proc) && (!stacked || major_q)) {
    # One pointer, not two. When confirmations are pending, the pointer to the
    # Review tab is the single call to action, and the coordinate decision is
    # one of those confirmations, reachable from the Review tab's checklist. So
    # the separate "double-check your coordinates" advisory that points to the
    # Locations tab is left out. It still shows when it is only advice (e.g., a
    # Minor flag with nothing to confirm). The pointer is not shown for a
    # rejected file, because the Review tab has no question for it yet.
    ptr <- if (!buildable && !.app_review_withheld(rv$verdicts))
      .app_verify_pointer(rv$sheet_detections,
        .app_geo_build_case(rv$flags, rv$meta_preview),
        isTRUE(rv$decimal_restore) || isTRUE(rv$decimal_restore_staged) ||
          .app_transforms_changed_coords(rv$geo_transforms))
      else NULL
    if (is.null(ptr))
      advisory <- shiny::tagList(advisory, .app_geo_advisory(rv$flags, buildable,
        decided = !is.null(rv$geo_decision) && nzchar(rv$geo_decision)))
    if (!buildable)
      advisory <- shiny::tagList(advisory, .app_geo_pending_note(rv), ptr)
  }
  if (stacked && identical(gate, "duplicate")) {
    # The duplicate gate fires whatever the verdict (see .banner_action), so its subtitle
    # is set here, outside the pass-only block. "Almost ready" only when it passes. The
    # subtitle states the problem once; the footer card owns the two ways to continue.
    if (identical(spec$kind, "pass")) spec$headline <- "Almost ready"
    n_dup <- .app_verify_dup_count(rv$sheet_detections)
    lead <- if (n_dup == 1L) "One of your sheets repeats another sheet."
            else sprintf("%d of your sheets repeat another sheet.", n_dup)
    spec$subtitle <- paste(lead, "A duplicate sheet cannot be packaged for submission.")
  } else if (stacked && identical(gate, "answerable")) {
    # A FAIL in which every Critical finding is a question the app asks (e.g.,
    # the unit or the licence). The usual FAIL wording is "fix the critical
    # issues and run the check again", and each finding says what to change and
    # where. It sends the submitter to the file to fix something that is not in
    # the file, so the wording here says what is true instead.
    #
    # The headline says what the submission needs, not what will happen: every
    # "Almost ready" elsewhere is guarded on a passing verdict, and this one is
    # a fail. Answering "I don't know" is a valid answer and leaves the
    # submission blocked, so a headline promising a pass would be wrong for
    # anyone who picks it.
    #
    # The subtitle also must not say that nothing is blocking the submission
    # while the Critical chip (the banner's count of Critical findings) says
    # otherwise. What the subtitle can add is the kind of Critical finding it
    # is: a question the submitter can answer here, rather than an edit to make
    # in the file. Like the passing gates above, it states the Critical
    # findings, what to do and what follows.
    n_u <- .app_n_answerable_questions(rv)
    spec$headline <- if (n_u == 1L) "Your answer is needed"
                     else "Your answers are needed"
    # The subtitle does not say "check the Review tab", because "check" is this
    # app's word for running the validation and would read as an instruction to
    # run something there. It also gives no count. This branch applies when
    # every Critical finding can be answered, but the number of Critical
    # findings is not the number of questions (e.g., one measurement with
    # sensors at several heights raises one question and several findings), so a
    # count would contradict what the Review tab then shows. Each noun is
    # therefore singular or plural by its own count: findings as the Critical
    # chip counts them, questions as the Review tab asks them.
    n_crit <- sum(toupper(trimws(as.character(rv$flags$severity))) == "CRITICAL",
                  na.rm = TRUE)
    spec$subtitle <- sprintf(
      "You can resolve the Critical %s by answering %s on the Review tab.",
      if (n_crit == 1L) "finding" else "findings",
      if (n_u == 1L) "a question" else "the questions")
    # The missing-height question takes one height for all the sensors it
    # covers, so it only fits when those sensors are all at the same height. On
    # the banner of a failing file, the subtitle therefore adds a sentence
    # telling the submitter to add the heights to the file instead if the
    # sensors do not all sit at one height, so it does not promise more than the
    # question can do. One sensor always sits at one height, so the sentence is
    # left out when the question covers a single sensor.
    # TODO: Improve this feature to allow a submitter to enter different heights
    # for different sensors.
    mh <- rv$missing_height_detections %||% list()
    if (length(mh) && !identical(as.integer(mh[[1]]$n %||% 0L), 1L))
      spec$subtitle <- paste(spec$subtitle,
        "If your sensors with no height do not all sit at one height, add the",
        "heights to your file instead.")
    # The same caveat applies to the copied series: answering clears the finding
    # only for sensors that really recorded the same measurements, and a real
    # copy has to be corrected in the file.
    dd <- rv$dup_series_detections %||% list()
    if (length(dd))
      spec$subtitle <- paste(spec$subtitle,
        if (length(dd) == 1L)
          "If the two sensors with the same measurements are copies, correct your file instead."
        else "Where a pair of sensors with the same measurements is a copy, correct your file instead.")
  } else if (stacked && !major_q && identical(spec$kind, "pass")) {
    # Where a subtitle names the step after the answer, it says "then check
    # again", never "then build". These gates are a chain of early returns in
    # .banner_action. Nearly any two of them can be open at once, so the one on
    # screen is rarely the last: practically every submission carries sensor
    # heights, and that gate is tested after all of these. "Then build" would
    # therefore be untrue for almost every submitter. What is true is what the
    # next step does, so the subtitle says that and lets the next check show the
    # rest.
    #
    # There is one branch per gate, each naming its own question. Otherwise, a
    # submitter asked for a unit or a sensor height would go looking for a
    # flagged sheet. And "I don't know" for a unit would fall through to the
    # coordinate wording, although no coordinate decision can be open by then
    # (that gate comes first).
    spec$headline <- "Almost ready"
    spec$subtitle <- switch(gate %||% "",
      sheet = paste("No Critical findings. Confirm your sheet types on the",
                    "Review tab, then check again."),
      # Confirming the sheet unlocks the build at once, with no re-check, and a
      # new check would clear the confirmation, so the subtitle does not tell
      # the submitter to check again.
      uncertain = paste("No Critical findings. Review the flagged sheet on the",
                        "Review tab and confirm it."),
      unit = paste("No Critical findings. Tell us the unit of some of your values",
                   "on the Review tab, then check again."),
      unit_unknown = paste("No Critical findings. You can build the report and",
                           "workbook to check your data, then correct the unit in",
                           "your file and upload it again."),
      # Heights have two kinds of answer: keeping a value as recorded, or
      # answering centimetres, unlocks the build at once, while a fix, metres or
      # millimetres takes effect through Apply and re-check. So the subtitle
      # names the open questions rather than the step after them, in the
      # singular for one and the plural for more, and names the unit question on
      # its own when no card is left open. An answer that only waits for Apply
      # (metres, millimetres, a card's fix) is not asked for again; when nothing
      # else is open, the subtitle names Apply.
      heights = {
        ho <- .app_heights_left(heights_open %||% c(cards = 2L, unit = 0L))
        if (sum(ho) == 0L)
          paste("No Critical findings. Apply your sensor height answers on the",
                "Review tab.")
        else if (ho[["cards"]] == 0L)
          paste("No Critical findings. Tell us the unit of your sensor heights on",
                "the Review tab.")
        else if (sum(ho) == 1L)
          paste("No Critical findings. Answer the sensor height question on the",
                "Review tab.")
        else paste("No Critical findings. Answer the sensor height questions on",
                   "the Review tab.")
      },
      height_unsure = paste("No Critical findings. You can build the report and",
                            "workbook to check your data, then correct the sensor",
                            "height unit in your file and upload it again."),
      # The coordinate decision. It has the same "Almost ready" headline as the
      # other gates, and it does not claim that nothing is blocking, because the
      # gates after it in the chain do block.
      geo = paste("No Critical findings. One location check needs your answer on",
                  "the Locations tab."),
      # The fallback for a gate that has no line of its own here. A vague line
      # is better than naming a question that is not the one open, and the
      # default PASS line ("nothing blocks this dataset") would be untrue.
      paste("No Critical findings. One question still needs your answer before",
            "this can be packaged."))
  } else if (identical(spec$kind, "fail") && .app_criticals_all_not_run(rv$flags)) {
    # A FAIL in which every Critical finding says that a check was not run on
    # the whole file (CHECK_NOT_RUN, TS_DUPLICATE_TIMEFRAME_NOT_RUN) gets its
    # own banner. It is kept after a build too: the report and workbook are for
    # looking at the file, and the usual "correct your file" wording they would
    # be offered with is not what is asked here.
    spec$headline <- "We could not finish checking this file"
    spec$subtitle <- .app_not_run_subtitle(.mdb_contact(), rv$run_ref)
  }
  # Data under licence C passes. The note says what controlled access means and
  # that the data gets no DOI. It is shown on a passing result, before and after
  # the build, because that is when the submitter decides to send the package.
  # It is not a finding, since nothing about it needs changing.
  if (identical(spec$kind, "pass") && is.null(rv$proc)) {
    # Beside the package, the note says why it holds an archive named
    # -BEXIS.zip: before the build (the button lists the archive) and after a
    # build whose download holds it; not after the report and workbook alone.
    c_note <- .licence_c_note(rv$licence_values,
      archive = is.null(rv$dl_kind) ||
        any(grepl("-BEXIS[.]zip$", rv$dl_names %||% character(0))))
    if (!is.null(c_note))
      advisory <- shiny::tagList(advisory,
        shiny::div(class = "ab-advisory ab-licence", shiny::icon("circle-info"), " ",
                   shiny::tags$b("Licence C."), " ", c_note))
  }
  # While a build is running, the chips (the counts of findings by severity)
  # still show the counts of the last check, and a build that applies a decision
  # re-validates, so the counts would change with nothing to explain it. E.g.,
  # watching 7 Major become 5 Major mid-run reads as a glitch. The chips are
  # therefore hidden until the build has finished. In the meantime the page is
  # there for the progress display (the stage stepper) under the banner.
  building <- identical(rv$mode, "generate") && !is.null(rv$proc)
  .app_banner(spec$kind, spec$icon, spec$status, spec$headline, spec$subtitle,
    chips = if (building) NULL else .banner_chips(rv$flags), advisory = advisory,
    side = if (stacked) side_act else act, footer = if (stacked) act else NULL,
    body_note = attr(act, "body_note"),
    id = if (length(v) == 1) names(v)[1] else NULL)
}

# Flag codes the geolocation validator emits.
.APP_GEO_FLAG_CODES <- c("GEO_COUNTRY_MISMATCH", "GEO_CRS_MISMATCH",
                          "GEO_LATLON_SWAP", "GEO_RANGE_VIOLATION",
                          "GEO_SPATIAL_OUTLIER")

# TRUE when any geolocation flag is present (drives the banner advisory).
#' @noRd
.app_has_geo_flags <- function(fl) {
  !is.null(fl) && nrow(fl) > 0L && "flag_code" %in% names(fl) &&
    any(fl$flag_code %in% .APP_GEO_FLAG_CODES, na.rm = TRUE)
}

# TRUE when a Major geolocation flag is present. Apart from coordinates that the
# pipeline changed (see .app_transforms_changed_coords), only these flags lock
# the build behind the confirm tick. A country mismatch or swapped latitude and
# longitude is likely a real error that deserves a deliberate sign-off. A Minor
# spatial outlier gets only the advisory, because a legitimately spread-out
# network can trigger it.
#' @noRd
.app_has_major_geo_flags <- function(fl) {
  !is.null(fl) && nrow(fl) > 0L &&
    all(c("flag_code", "severity") %in% names(fl)) &&
    any(fl$flag_code %in% .APP_GEO_FLAG_CODES &
          toupper(as.character(fl$severity)) == "MAJOR", na.rm = TRUE)
}

# TRUE when the flag table carries a specific flag code.
#' @noRd
.app_flag_has <- function(fl, code) {
  !is.null(fl) && nrow(fl) > 0L && "flag_code" %in% names(fl) &&
    any(fl$flag_code == code, na.rm = TRUE)
}

# TRUE when the pipeline changed the submitted coordinates (a decimal repair or
# a longitude wrap), which shows as a non-empty table of geolocation
# transformations. Coordinates the pipeline altered have to be confirmed by the
# submitter before a build, whatever the flags say, so this drives the confirm
# tick on an otherwise clean PASS. The is.data.frame() test keeps nrow() from
# failing on a value that is not a table. That way the && chains that use this
# function cannot hit the error that R 4.3 and later give for an operand that is
# not a single value.
#' @noRd
.app_transforms_changed_coords <- function(tr) {
  is.data.frame(tr) && nrow(tr) > 0L
}

# TRUE when every recorded coordinate change is a longitude wrap: the same
# meridian written beyond +/-180, so the point lands in the identical place on
# the map. The "as submitted" and "as we read them" maps would look the same, so
# the comparison shows a single map and the table of numbers before and after. A
# decimal repair (repair_coordinates) really moves the point, so it keeps the
# two-map comparison.
#' @noRd
.app_transforms_wrap_only <- function(tr) {
  is.data.frame(tr) && nrow(tr) > 0L && "stage" %in% names(tr) &&
    all(tr$stage == "normalise_longitude")
}

# A prominent "double-check your coordinates" advisory for the banner when any
# geolocation flag fired, or NULL when none did. Surfaced on every verdict - a
# wrong coordinate matters just as much on a PASS, where it is advisory and so
# easy to miss.
#' @noRd
.app_geo_advisory <- function(fl, buildable = TRUE, decided = FALSE) {
  if (!.app_has_geo_flags(fl)) return(NULL)
  # Once the submitter has made the coordinate decision, "review the map before
  # building" is no longer advice, it is a contradiction: the Build button beside
  # it is live precisely because they did.
  if (isTRUE(decided)) return(NULL)
  n <- sum(fl$flag_code %in% .APP_GEO_FLAG_CODES, na.rm = TRUE)
  # A Major geolocation flag gates the build behind the confirm tick; a flag
  # that is only Minor is a nudge and does not block. The examples and the
  # advice on how to fix are on the Locations tab, so the banner points there
  # instead of repeating them. "Before building" and "before you send" only make
  # sense on a PASS: on any other verdict there is nothing to build or send yet,
  # so they are left out.
  gl <- .geo_tab_link_html()
  tail <- if (.app_has_major_geo_flags(fl)) {
    if (buildable)
      sprintf("Review the map and coordinates in the %s before building.", gl)
    else sprintf("Review the map and coordinates in the %s.", gl)
  } else if (buildable) {
    sprintf(paste("It does not block your submission, but it is worth a look in",
                  "the %s before you send."), gl)
  } else {
    sprintf("It does not block your submission, but it is worth a look in the %s.", gl)
  }
  shiny::div(class = "ab-advisory ab-geo",
    shiny::icon("location-dot"), " ",
    shiny::HTML(sprintf(
      "<b>Please double-check your site locations.</b> %d location %s flagged something. %s",
      n, if (n == 1L) "check" else "checks", tail)))
}

# A dataset that does not pass can carry a coordinate decision (a choice about
# the coordinate system or a swap, or confirming an adjustment) that only
# becomes available once it passes. This note flags it in the banner, so the
# control is expected on the re-submit and is not a surprise. It appears because
# the blocking issue was fixed, not because the coordinates changed.
#' @noRd
.app_geo_pending_note <- function(rv) {
  # Not on a rejected file: "once this submission passes" is not what comes
  # next for it, and the Locations tab names the decision there.
  if (.app_review_withheld(rv$verdicts)) return(NULL)
  case <- .app_geo_build_case(rv$flags, rv$meta_preview)
  # The decimal restoration is decided on the Locations tab (restore, then
  # confirm), not by a build choice after the file passes, and nothing is left
  # to decide once the submitter has confirmed it. So this case never shows the
  # "a decision is pending" note: the geo advisory above already points to the
  # tab, and a second note would repeat it and, after the confirmation, be out
  # of date.
  if (identical(case, "decimal_restore") || isTRUE(rv$decimal_restore)) return(NULL)
  choice  <- .app_has_major_geo_flags(rv$flags) && !identical(case, "none")
  confirm <- .app_transforms_changed_coords(rv$geo_transforms)
  if (!choice && !confirm) return(NULL)
  what <- if (choice) "choose how your coordinates are built"
          else "confirm the adjusted coordinates"
  shiny::div(class = "ab-advisory",
    shiny::icon("hourglass-half"), " ",
    sprintf(paste("Your coordinates also need a decision. Once the Critical findings",
                  "are resolved and this submission passes, you'll be asked to %s;",
                  "the coordinates themselves do not need to change."), what))
}

# The geolocation checks in the order the Locations tab lists them, with the
# names the submitter sees. Each has one GEO_ flag code and a name in the result
# of validate_geo(), called `check`, which .geo_checks_not_run() reports. A
# check is shown as flagged when its code is among the flags, and as clear
# otherwise, unless it could not be run.
.APP_GEO_CHECKS <- list(
  list(code = "GEO_RANGE_VIOLATION",  check = "range",
       name = "Coordinate range"),
  list(code = "GEO_CRS_MISMATCH",     check = "crs_plausibility",
       name = "Declared coordinate system (EPSG)"),
  list(code = "GEO_LATLON_SWAP",      check = "latlon_swap",
       name = "Latitude / longitude orientation"),
  list(code = "GEO_COUNTRY_MISMATCH", check = "country_match",
       name = "Country match"),
  list(code = "GEO_SPATIAL_OUTLIER",  check = "spatial_outliers",
       name = "Spatial consistency")
)

# The checks of .APP_GEO_CHECKS that could not be run, from the worker's
# geo_check (list(status, not_run)): all of them when the checks stopped with an
# error, the named ones when only some did, none otherwise.
#' @noRd
.app_geo_checks_not_run <- function(geo_check) {
  st <- if (is.list(geo_check)) geo_check$status else NULL
  if (identical(st, "error"))
    return(vapply(.APP_GEO_CHECKS, `[[`, character(1), "check"))
  if (identical(st, "partial"))
    return(intersect(vapply(.APP_GEO_CHECKS, `[[`, character(1), "check"),
                     as.character(geo_check$not_run)))
  character(0)
}

# The note that stands in for the location checks that could not be run, in the
# words of the PDF's section 7. Not a finding, and it blocks nothing: the map and
# the coordinate table below it stay, and it asks the submitter to look over
# them. NULL when every check ran.
#' @noRd
.app_geo_not_run_note <- function(geo_check) {
  not_run <- .app_geo_checks_not_run(geo_check)
  if (!length(not_run)) return(NULL)
  text <- if (identical(geo_check$status, "error")) {
    paste("The location checks could not be run on your file, so your site",
          "locations have not been checked. Please look over them on the map below.")
  } else {
    # Only the first letter goes to lower case, so "EPSG" keeps its capitals.
    nm <- vapply(Filter(function(ch) ch$check %in% not_run, .APP_GEO_CHECKS),
                 function(ch) paste0(tolower(substr(ch$name, 1L, 1L)),
                                     substring(ch$name, 2L)), character(1))
    sprintf(paste("Some of the location checks (%s) could not be run on your file,",
                  "so your site locations have not been fully checked. Please look",
                  "over them on the map below."), paste(nm, collapse = ", "))
  }
  shiny::div(class = "geo-check notrun",
    shiny::span(class = "geo-ico", shiny::icon("circle-info")),
    shiny::div(class = "geo-check-body", shiny::div(class = "geo-check-note", text)))
}

# The status list of the location checks for the Locations tab. Each check is
# shown as clear or flagged (a flagged one with its explanation from the flag
# glossary and a "How to fix" section), based on the flags the app already
# holds. Checks that could not be run (`geo_check`, from the worker) are not
# listed as clear. One note stands in for all of them, in the place of the first
# one; when none ran, that note is the only entry.
#' @noRd
.app_geo_checks_summary <- function(fl, geo_check = NULL) {
  has <- !is.null(fl) && nrow(fl) > 0L && "flag_code" %in% names(fl)
  not_run <- .app_geo_checks_not_run(geo_check)
  note <- .app_geo_not_run_note(geo_check)
  first_not_run <- TRUE
  rows <- lapply(.APP_GEO_CHECKS, function(ch) {
    if (ch$check %in% not_run) {
      if (!first_not_run) return(NULL)
      first_not_run <<- FALSE
      return(note)
    }
    hit <- if (has) fl[fl$flag_code == ch$code, , drop = FALSE] else NULL
    if (!is.null(hit) && nrow(hit) > 0L) {
      sev <- as.character(hit$severity[1])
      g   <- .flag_glossary_entry(ch$code)
      # A finding that words itself for the file (GEO_SPATIAL_OUTLIER: one site,
      # or several) shows its own sentence and advice, read from its detail.
      det <- if ("detail" %in% names(hit)) hit$detail[1] else NA_character_
      own_s <- .own_sentence(ch$code, det)
      if (!is.null(own_s)) {
        g$description <- own_s
        own_f <- .app_finding_fix(ch$code, det)
        if (length(own_f)) g$suggestion <- paste(own_f, collapse = "\n")
      }
      shiny::div(class = "geo-check flagged",
        shiny::span(class = "geo-ico", shiny::icon("triangle-exclamation")),
        shiny::div(class = "geo-check-body",
          shiny::div(class = "geo-check-name", ch$name,
            shiny::span(class = paste0("mini ", tolower(sev)), sev)),
          shiny::div(class = "geo-check-desc", .app_link_template_text(g$description)),
          if (nzchar(g$suggestion)) shiny::tags$details(class = "fixx",
            shiny::tags$summary("How to fix"),
            shiny::div(class = "fixx-body", .app_link_template_text(g$suggestion)))))
    } else if (identical(ch$check, "country_match") && is.list(geo_check) &&
               length(geo_check$country_not_checked) == 1L) {
      # No site could be compared with its country, so the entry says "Not
      # checked" and why, never "Clear".
      shiny::div(class = "geo-check notrun",
        shiny::span(class = "geo-ico", shiny::icon("circle-info")),
        shiny::div(class = "geo-check-body",
          shiny::span(class = "geo-check-name", ch$name),
          shiny::span(class = "geo-check-status", "Not checked"),
          shiny::div(class = "geo-check-note",
            paste("No site could be compared with its country:", geo_check$country_not_checked))))
    } else if (identical(ch$check, "spatial_outliers") && is.list(geo_check) &&
               length(geo_check$outlier_not_checked) == 1L) {
      # The check was skipped because there are too few places, so the entry
      # says "Not checked" and why, never "Clear".
      shiny::div(class = "geo-check notrun",
        shiny::span(class = "geo-ico", shiny::icon("circle-info")),
        shiny::div(class = "geo-check-body",
          shiny::span(class = "geo-check-name", ch$name),
          shiny::span(class = "geo-check-status", "Not checked"),
          shiny::div(class = "geo-check-note", geo_check$outlier_not_checked)))
    } else {
      shiny::div(class = "geo-check ok",
        shiny::span(class = "geo-ico", shiny::icon("circle-check")),
        shiny::div(class = "geo-check-body",
          shiny::span(class = "geo-check-name", ch$name),
          shiny::span(class = "geo-check-status", "Clear")))
    }
  })
  shiny::div(class = "geo-checks", rows)
}

# The comparison of the coordinates as submitted and with latitude and longitude
# swapped, for the Locations tab, shown when a swap is in play. It has two maps
# side by side (as submitted, and swapped) over a table of both, plus a
# plain-language explanation. When the submitted coordinates are impossible as
# given (Case A, `impossible` is TRUE), a warning says the coordinates cannot be
# accepted as submitted; otherwise (Case B) the explanation is advisory. It only
# displays: it does not change any data (applying the swap is a separate step).
#' @noRd
.app_geo_swap_ui <- function(md, impossible) {
  lat <- suppressWarnings(as.numeric(as.character(md$LATITUDE)))
  oor_lat <- lat[which(is.finite(lat) & abs(lat) > 90)][1]
  intro <- shiny::helpText(class = "mb-2",
    if (isTRUE(impossible))
      paste("Some of your latitude values fall outside the valid range of -90 to",
            "90, so these sites cannot be placed as submitted. Swapping latitude",
            "and longitude brings every site into range. For comparison, both are",
            "shown below.")
    else
      paste("These sites line up with your declared country only when latitude",
            "and longitude are swapped. For comparison, both are shown below."))
  block_msg <- if (isTRUE(impossible))
    shiny::div(class = "alert alert-warning small mt-2 mb-2",
      shiny::icon("triangle-exclamation"), " ",
      shiny::HTML(sprintf(paste0(
        "We can't accept the coordinates as submitted. A latitude of %s is not ",
        "possible: latitude must fall between -90 and 90. Swapping latitude and ",
        "longitude puts every site back in range, which is what the maps below ",
        "compare."),
        if (is.na(oor_lat)) "outside the range" else format(round(oor_lat, 4)))))
  two_maps <- shiny::div(class = "geo-compare",
    shiny::div(class = "geo-compare-col",
      shiny::tags$h6(class = "mb-1", "As submitted"),
      shiny::div(class = "geo-map-frame",
                 leaflet::leafletOutput("map", height = 320))),
    shiny::div(class = "geo-compare-col",
      shiny::tags$h6(class = "mb-1", "With latitude and longitude swapped"),
      shiny::div(class = "geo-map-frame",
                 leaflet::leafletOutput("map_swapped", height = 320))))
  shiny::tagList(
    shiny::tags$h6(class = "mt-4", "Site map"),
    intro, block_msg, two_maps,
    shiny::div(class = "mt-3",
      shiny::tags$h6("Site coordinates"),
      shiny::div(class = "dt-wrap", DT::DTOutput("tbl_swap"))))
}

# The comparison for coordinates that may be in degrees although a projected
# EPSG is declared. Two maps show the sites read as metres (reprojected from the
# declared projected EPSG) and read as degrees (WGS84, EPSG:4326). The submitter
# can see which reading places the sites correctly before answering the question
# above the maps. It only displays; the choice is applied when a build runs.
#' @noRd
.app_geo_crs_ui <- function(md) {
  wc   <- .app_wgs84_coords(md)
  epsg <- if (!is.null(wc)) wc$epsg else NA_integer_
  epsg_lbl <- if (!is.null(epsg) && !is.na(epsg) && epsg > 0L)
    sprintf("EPSG:%d", epsg) else "the declared system"
  intro <- shiny::helpText(class = "mb-2",
    sprintf(paste("Your coordinates are in the degree range, but %s is a projected",
                  "system measured in metres. These maps show where your sites land",
                  "under each reading - as metres (left) and as degrees (right).",
                  "Pick the one that matches where your sites really are, in the",
                  "question above these maps."), epsg_lbl))
  two_maps <- shiny::div(class = "geo-compare",
    shiny::div(class = "geo-compare-col",
      shiny::tags$h6(class = "mb-1", sprintf("Read as metres (%s)", epsg_lbl)),
      shiny::div(class = "geo-map-frame",
                 leaflet::leafletOutput("map_crs_metres", height = 320))),
    shiny::div(class = "geo-compare-col",
      shiny::tags$h6(class = "mb-1", "Read as degrees (EPSG:4326)"),
      shiny::div(class = "geo-map-frame",
                 leaflet::leafletOutput("map_crs_degrees", height = 320))))
  shiny::tagList(
    shiny::tags$h6(class = "mt-4", "Site map"),
    intro, two_maps,
    shiny::div(class = "mt-3",
      shiny::tags$h6("Site coordinates"),
      shiny::div(class = "dt-wrap", DT::DTOutput("tbl_sites"))))
}

# The panel for the "projected coordinates too large to reproject" case (e.g.,
# 5282521,49 read as 528252149), where a decimal separator was dropped. For each
# location, the app puts the decimal separator back where the value falls within
# the declared country's range (its bounding box in the EPSG declared in the
# submitted file, widened a little), and reprojects the result to WGS84. A
# location is restored only when both its easting and its northing fit. Two maps
# side by side show the coordinates as submitted and where the sites land once
# restored, so the submitter can compare them with the real sites and decide
# which version is correct.
#
# The panel has its own button ("Use the restored coordinates") because the
# restoration is the only coordinate decision that needs a re-check. The other
# decisions on this tab are answered with their own "Confirm: build ..." buttons
# and used at build time. Pressing the button sets up the restoration (see
# apply_decimal_restore) and sends the submitter to the Review tab. "Apply and
# re-check" there re-runs the check with the restoration applied. This clears
# the mismatch when every site could be restored; sites that could not be
# restored, or that land outside the country, stay flagged.
#' @noRd
.app_geo_decimal_restore_ui <- function(md, staged = FALSE) {
  p <- .app_decimal_restore_preview(md)
  if (is.null(p)) return(NULL)
  epsg_txt <- sprintf("EPSG:%s", as.character(p$epsg))
  # "Germany (DE)": the plain name plus the code the submitter typed, so it is both
  # readable and unambiguous. Falls back to the bare code if the name is unknown.
  place <- if (!is.null(p$country_name) && nzchar(p$country_name) &&
               !identical(p$country_name, p$country))
    sprintf("%s (%s)", p$country_name, p$country) else p$country
  # A plain-language summary of how the restoration turns out, given as how many
  # sites end up inside the declared country (not merely how many were shifted).
  summary_txt <- if (p$n_in >= p$n_total)
    sprintf("Restoring the decimal puts all %d of your sites inside %s.",
            p$n_total, place)
  else
    sprintf(paste("Restoring the decimal puts %d of your %d sites inside %s. The",
                  "other %d land elsewhere and will stay flagged for you to check."),
            p$n_in, p$n_total, place, p$n_total - p$n_in)
  # Once the submitter has chosen to restore, the choice is waiting to be
  # applied. The panel then shows a confirmation with the route to apply it,
  # instead of offering the button again as if nothing had happened. Otherwise,
  # a return visit to the tab would look out of date.
  confirm <- if (isTRUE(staged))
    shiny::div(class = "geo-interp-pick mt-3",
      shiny::div(style = "color:var(--bs-success); font-weight:500;",
        shiny::icon("circle-check"), " You've chosen to restore the decimal."),
      # The tab is called the Review tab, as everywhere else.
      shiny::div(class = "text-muted small mt-1",
        "It's on the ", .app_tab_link("Review tab", "Verify"),
        ", ready to apply with anything else in one re-check."))
  else
    shiny::div(class = "geo-interp-pick mt-3",
      shiny::actionButton("apply_decimal_restore",
        "Use the restored coordinates",
        icon = shiny::icon("location-dot"), class = "btn-primary"),
      shiny::div(class = "text-muted small mt-2",
        shiny::icon("circle-info"),
        " This adds the fix to the Review tab, where you apply it with",
        " anything else in one re-check."),
      # The same two ways out as every other question, with sentences written
      # for the Locations tab.
      .app_question_routes("locations"))
  shiny::tagList(
    shiny::tags$h6(class = "mt-4", "We think a decimal separator was dropped"),
    shiny::helpText(class = "mb-2",
      sprintf(paste("Your coordinates are far too large for the coordinate system you",
                    "declared (%s), which almost always means the decimal separator was",
                    "removed when the file was saved. We can put it back for each site.",
                    "The map below shows where your sites land once we do. Compare it",
                    "with where your sites really are, then confirm."), epsg_txt)),
    shiny::div(class = "geo-restore-summary mb-2",
      shiny::icon("location-dot"), " ", shiny::tags$b(summary_txt)),
    # Before/after, the same two-map layout the post-restore view uses: what the
    # coordinates do as submitted (too large to land anywhere) next to where they
    # land once the decimal is restored.
    shiny::div(class = "geo-compare",
      shiny::div(class = "geo-compare-col",
        shiny::tags$h6(class = "mb-1", sprintf("As submitted (%s)", epsg_txt)),
        shiny::div(class = "geo-map-frame",
                   leaflet::leafletOutput("map_restore_submitted", height = 320))),
      shiny::div(class = "geo-compare-col",
        shiny::tags$h6(class = "mb-1",
                       sprintf("After restoring the decimal (%s)", epsg_txt)),
        shiny::div(class = "geo-map-frame",
                   leaflet::leafletOutput("map_restore", height = 320)))),
    if (is.finite(p$ex_from) && is.finite(p$ex_to))
      shiny::div(class = "text-muted small mt-1",
        sprintf("For example, %s becomes %s. Your coordinate system stays the same.",
                format(round(p$ex_from), big.mark = ",", scientific = FALSE),
                format(p$ex_to, big.mark = ",", nsmall = 2, scientific = FALSE))),
    confirm,
    shiny::div(class = "mt-3",
      shiny::tags$h6("Coordinates as submitted"),
      shiny::helpText(class = "mb-1",
        "Your raw values, exactly as sent. The map above shows them after restoring."),
      shiny::div(class = "dt-wrap", DT::DTOutput("tbl_sites_asis"))))
}

# The sheet type corrections that are applied together, called "units" in this
# code (not to be confused with the unit of a measurement). A mislabelled sheet
# is one unit (sheet -> type), and a swap of two sheets is one unit (each sheet
# -> the other's type). The checkboxes verify_stage_<i> in the UI and the Apply
# observer both go through these in the same order, so the ticked boxes line up
# with what gets applied.
#' @noRd
.app_verify_units <- function(detections) {
  if (is.null(detections)) return(list())
  seen <- character(0); units <- list()
  for (d in detections) {
    if (!(d$case %in% c("mislabel", "swap")) || is.na(d$detected)) next
    if (d$sheet %in% seen) next
    if (identical(d$case, "swap")) {
      partner <- Filter(function(e) identical(e$case, "swap") &&
        !identical(e$sheet, d$sheet) && identical(e$detected, d$named), detections)
      if (length(partner)) {
        p <- partner[[1]]; seen <- c(seen, d$sheet, p$sheet)
        units[[length(units) + 1L]] <- stats::setNames(
          c(d$detected, p$detected), c(d$sheet, p$sheet))
        next
      }
    }
    seen <- c(seen, d$sheet)
    units[[length(units) + 1L]] <- stats::setNames(d$detected, d$sheet)
  }
  units
}

# The ticked units as one map of sheet name to sheet type, in the form
# mdb_config(sheet_reclassify = ) takes, or NULL. Each pair of sheets ticked as
# switched is kept in the attribute "switched" (the two sheet names of the
# pair), so the record of answers can list the switch as the single answer it
# was (.app_submitter_confirmations). The pipeline reads only the map.
#' @noRd
.app_reclassify_map <- function(units) {
  if (!length(units)) return(NULL)
  mp <- stats::setNames(unlist(units, use.names = FALSE),
                        unlist(lapply(units, names), use.names = FALSE))
  sw <- lapply(Filter(function(u) length(u) == 2L, units), names)
  if (length(sw)) attr(mp, "switched") <- sw
  mp
}

# The sheet types applied so far with the map of one more Apply added: the newer
# answer wins for a sheet in both, and the attribute "switched" is merged the
# same way (a pair of the older map stays unless one of its sheets was answered
# again). NULL when both are empty.
#' @noRd
.app_merge_reclassify <- function(old, new) {
  if (!length(old)) return(if (length(new)) new)
  if (!length(new)) return(old)
  both <- c(stats::setNames(as.character(old), names(old)),
            stats::setNames(as.character(new), names(new)))
  mp <- both[!duplicated(names(both), fromLast = TRUE)]
  keep <- Filter(function(p) !any(p %in% names(new)), attr(old, "switched") %||% list())
  sw <- c(keep, attr(new, "switched") %||% list())
  if (length(sw)) attr(mp, "switched") <- sw
  mp
}

# Shows the columns that point to one sheet type as chips, in Bootstrap's subtle
# tints so they follow the theme. Only discriminating columns reach this
# function (the detector picks columns found in one sheet type only), so a chip
# is never a column shared by several sheet types.
#' @noRd
.app_sheet_chips <- function(chips, variant = "primary", max_show = 6L) {
  if (!length(chips)) return(NULL)
  bg <- sprintf("var(--bs-%s-bg-subtle)", variant)
  fg <- sprintf("var(--bs-%s-text-emphasis)", variant)
  chip <- function(c) shiny::tags$span(c, style = sprintf(paste0(
    "font-size:13px; padding:2px 9px; border-radius:999px; background:%s; ",
    "color:%s; margin:0 5px 5px 0; display:inline-block;"), bg, fg))
  shown  <- utils::head(chips, max_show)
  hidden <- if (length(chips) > max_show) chips[(max_show + 1L):length(chips)]
            else character(0)
  # "and N more" is a clickable toggle: the extra chips render hidden next to it, and
  # a delegated click handler (app_ui.R) reveals them and hides the link. Client-side
  # only, so it needs no per-instance Shiny input.
  shiny::span(
    lapply(shown, chip),
    if (length(hidden)) shiny::tagList(
      shiny::tags$span(class = "mebr-morechips", style = "display:none;",
        lapply(hidden, chip)),
      shiny::tags$a(class = "mebr-morechips-toggle", href = "#",
        style = "font-size:13px;", sprintf("and %d more", length(hidden)))))
}

# A collapsed "see the full column list" for the sheet type cards. It is shown
# only when the list is longer than `threshold` columns, because for a shorter
# list the excerpt and the count sentence already say enough. This keeps the
# card light by default, and the submitter can expand it to see every column.
# NULL for a short list.
#' @noRd
.app_sheet_chips_more <- function(chips, variant = "primary", threshold = 6L) {
  if (length(chips) <= threshold) return(NULL)
  shiny::tags$details(class = "mb-1",
    shiny::tags$summary(style = paste("font-size:12px; cursor:pointer;",
                                      "color:var(--bs-secondary-color);"),
      sprintf("See all %d columns that point to this", length(chips))),
    shiny::div(style = "margin-top:5px;",
      .app_sheet_chips(chips, variant, max_show = length(chips))))
}

# A compact preview of a few rows of the sheet (the excerpt the detector
# attached), so the submitter can recognise the sheet's contents when confirming
# its type. Nothing is rendered when there is no excerpt. It scrolls sideways in
# its own frame, so a wide set of columns never pushes the card out.
#' @noRd
.app_sheet_excerpt <- function(excerpt, sheet = NULL) {
  caption <- if (is.null(sheet)) "A few rows from this sheet, as you submitted them:"
             else sprintf("A few rows from your ‘%s’ sheet, as you submitted them:", sheet)
  if (is.null(excerpt) || !is.data.frame(excerpt) || !nrow(excerpt)) return(NULL)
  cell <- "padding:3px 8px; border:0.5px solid var(--bs-border-color); white-space:nowrap;"
  head_row <- shiny::tags$tr(lapply(names(excerpt), function(n)
    shiny::tags$th(style = paste0(cell, "font-weight:500; text-align:left;"), n)))
  body <- lapply(seq_len(nrow(excerpt)), function(r)
    shiny::tags$tr(lapply(excerpt[r, , drop = FALSE], function(v)
      shiny::tags$td(style = cell, as.character(v)))))
  shiny::div(style = "margin:2px 0 10px;",
    shiny::div(class = "text-muted", style = "font-size:12px; margin-bottom:3px;", caption),
    shiny::div(style = "overflow-x:auto;",
      shiny::tags$table(style = "font-size:12px; border-collapse:collapse;",
        shiny::tags$thead(head_row), shiny::tags$tbody(body))))
}

# A collapsed "what's the difference between these two types?" explainer, so the
# submitter has the definitions to decide without the card carrying a wall of text
# by default. Leads with the detected type, then the named one.
#' @noRd
.app_role_diff_details <- function(named, detected) {
  row <- function(role) shiny::div(style = "margin:5px 0;",
    shiny::span(style = "font-weight:500; font-size:13px;", .sheet_role_pretty(role)),
    shiny::div(class = "text-muted", style = "font-size:13px;",
               .sheet_role_describe(role)))
  shiny::tags$details(class = "mb-2",
    shiny::tags$summary(style = "font-size:13px; cursor:pointer;",
      "What is the difference between these two types?"),
    shiny::div(style = "margin:6px 0 2px 4px;", row(detected), row(named)))
}

#' @noRd
.app_verify_card_mislabel <- function(i, d) {
  n_disc <- length(d$evidence$chips)
  # A concrete contrast with no total: a total would invite the question what
  # the other columns are, and the rest are columns shared across sheet types,
  # which point to no type. The sentence says what matches and what does not.
  lead <- if (n_disc > 0L)
    sprintf(paste("This is based on %d columns that only appear in the %s sheet, and",
                  "none that belong only to %s."),
            n_disc, d$pretty_detected, d$pretty_named)
  else
    sprintf("Its columns match %s, not %s.", d$pretty_detected, d$pretty_named)
  shiny::div(class = "mb-3",
    style = "padding-top:12px; border-top:0.5px solid var(--bs-border-color);",
    shiny::div(style = "font-size:15px; font-weight:500;",
      sprintf("Your ‘%s’ sheet looks like %s", d$sheet, d$pretty_detected)),
    shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 8px;", lead),
    .app_sheet_excerpt(d$excerpt, d$sheet),
    .app_sheet_chips_more(d$evidence$chips, "primary"),
    .app_role_diff_details(d$named, d$detected),
    # Unticked by default so accepting our reading is a conscious decision, not a
    # silent one carried by a pre-ticked box.
    shiny::checkboxInput(sprintf("verify_stage_%d", i),
      sprintf("Treat this as your ‘%s’ sheet", d$pretty_detected), value = FALSE),
    # The wording states what ticking does: every column is kept. Leaving the
    # box unticked does not proceed as-is: the sheet stays flagged and the build
    # stays gated. A line such as "we keep it as X, dropping columns" would
    # therefore be wrong and misleading.
    shiny::div(class = "text-muted mebr-verify-help",
               style = "font-size:12px; margin:-4px 0 6px 24px;",
      "Tick the box to rename the sheet to its correct name, as in ",
      .app_template_link(), "."),
    # The escape hatch for the rare case where the detection is wrong (a sheet layout
    # we don't recognise): keep the data untouched and reach a human, rather than
    # being forced to accept a reclassification or being stuck in the re-check loop.
    .app_question_routes())
}

#' @noRd
.app_verify_card_swap <- function(i, da, db) {
  # One block per sheet: "your 'X' sheet looks like Y", a one-line count, then a few
  # of its rows (the visible evidence). The full column list is dropped from view and
  # only offered as a collapsed expander when it is long - the count sentence and the
  # rows already tell the story for a short one.
  block <- function(d, variant) shiny::tagList(
    shiny::div(style = "font-size:14px; font-weight:500; margin-top:8px;",
      sprintf("Your ‘%s’ sheet looks like %s", d$sheet, d$pretty_detected)),
    shiny::div(class = "text-muted", style = "font-size:13px; margin:1px 0 5px;",
      sprintf("%d of its columns only appear in the %s sheet.",
              length(d$evidence$chips), d$pretty_detected)),
    .app_sheet_excerpt(d$excerpt, d$sheet),
    .app_sheet_chips_more(d$evidence$chips, variant))
  shiny::div(class = "mb-3",
    style = "padding-top:12px; border-top:0.5px solid var(--bs-border-color);",
    shiny::div(style = "font-size:15px; font-weight:500;", "These two sheets look switched"),
    shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 4px;",
      "Each sheet's columns match the other's type. Compare the rows below with your file."),
    block(da, "primary"), block(db, "info"),
    # Unticked by default so accepting the switch is a conscious decision.
    shiny::checkboxInput(sprintf("verify_stage_%d", i), "Switch the two sheets", value = FALSE),
    # The wording states what switching does: each sheet is packaged under the
    # right type and every column is kept. Leaving the box unticked does not
    # proceed as-is: the sheets stay flagged and the build stays gated.
    shiny::div(class = "text-muted mebr-verify-help",
               style = "font-size:12px; margin:-4px 0 6px 24px;",
      "Tick the box to rename the sheets to their respective names, as in ",
      .app_template_link(), "."),
    # The escape hatch for the rare case where the detection is wrong (a sheet layout
    # we don't recognise): keep the data untouched and reach a human, rather than
    # being forced to accept a switch or being stuck in the re-check loop.
    .app_question_routes())
}

#' @noRd
.app_verify_card_dup <- function(d, j = 1L) shiny::div(class = "mb-3",
  style = "padding-top:12px; border-top:0.5px solid var(--bs-border-color);",
  shiny::div(style = "font-size:15px; font-weight:500;",
    sprintf("Your ‘%s’ sheet repeats your %s sheet", d$sheet, d$pretty_detected)),
  shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 8px;",
    sprintf(paste("Its columns only appear in %s, so it is a duplicate. We keep your",
                  "%s sheet as it is."), d$pretty_detected, d$pretty_detected)),
  shiny::div(shiny::span(class = "text-muted", style = "font-size:13px; margin-right:4px;",
    sprintf("Only in %s:", d$pretty_detected)),
    .app_sheet_chips(d$evidence$chips, "primary")),
  .app_sheet_excerpt(d$excerpt, d$sheet),
  # Resolve it in the app: tick to remove the duplicate sheet, then Apply and re-check.
  # (A duplicate can't be packaged safely and can't be reclassified, so removing or
  # fixing it is the only path - unticked by default, a conscious decision.)
  shiny::checkboxInput(sprintf("verify_drop_%d", j),
    sprintf("Remove the ‘%s’ sheet from this submission", d$sheet), value = FALSE),
  shiny::div(class = "text-muted mebr-verify-help",
             style = "font-size:12px; margin:-4px 0 6px 24px;",
    paste("This affects this check only; your uploaded file is untouched.",
          "Or correct the sheet in your file and upload it again.")),
  # If our detection is wrong there is no third answer here, so this card needs
  # the way to a person more than most.
  .app_question_routes())

#' @noRd
.app_verify_card_unc <- function(d, j = 1L, acked = FALSE) {
  # The columns of this sheet are grouped by the sheet type each column points
  # to (by_role in the detector's evidence). This makes the reason for the doubt
  # visible, e.g., LATITUDE and LONGITUDE point to Metadata, and an OBSERVATION
  # DATE points to Vegetation metadata. The type the sheet is already named as
  # is left out, and the other types are ordered by how many columns point to
  # them.
  by_role <- d$evidence$by_role %||% list()
  others  <- by_role[setdiff(names(by_role), d$named)]
  others  <- others[vapply(others, length, integer(1)) > 0L]
  others  <- others[order(-vapply(others, length, integer(1)))]
  groups_ui <- if (length(others))
    shiny::tags$ul(class = "mb-1",
      style = "padding-left:18px; font-size:13px; margin-top:4px;",
      lapply(names(others), function(r) shiny::tags$li(
        shiny::span(style = "font-weight:500;", .sheet_role_pretty(r)), ": ",
        shiny::span(class = "text-muted", paste(others[[r]], collapse = ", ")))))
  lead <- shiny::tagList(
    if (length(others)) "Some of its columns belong to other sheet types."
    else "Its columns do not clearly match any type.",
    " We left it as you named it, so it is worth checking against ",
    .app_template_link(), ".")
  shiny::div(class = "mb-3",
    style = "padding-top:12px; border-top:0.5px solid var(--bs-border-color);",
    shiny::div(style = "font-size:15px; font-weight:500;",
      sprintf("Your ‘%s’ sheet doesn't clearly match a type", d$sheet)),
    shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 4px;", lead),
    groups_ui,
    .app_sheet_excerpt(d$excerpt, d$sheet),
    # An uncertain sheet is packaged as you named it. It may be fine, so the submitter
    # acknowledges they have reviewed it (a tick, no re-check) to unlock the build - or
    # they fix it in the file. Unticked until they tick it, so it is a conscious
    # decision; once ticked it stays ticked when the cards are drawn again (`acked`).
    shiny::checkboxInput(sprintf("verify_ack_%d", j),
      .app_sheet_ack_label(d$sheet), value = isTRUE(acked)),
    shiny::div(class = "text-muted mebr-verify-help",
               style = "font-size:12px; margin:-4px 0 6px 24px;",
      "Not sure? Compare it with ", .app_template_link(),
      ", or correct it in your file and upload it again."),
    .app_question_routes())
}

# The sign card (for heights recorded on the unexpected side of the surface)
# asks the submitter to confirm a specific placement, not a vague "correct as
# recorded". The label names the measurement and the side of the surface the
# entered heights put it on. On the card (`html` = TRUE), "above ground" or
# "below ground" is in bold, because it is the point of the confirmation and is
# easy to skim past in plain text. The record of answers gets plain text, giving
# the answer as it was chosen.
#' @noRd
.app_sign_keep_label <- function(d, html = TRUE) {
  v <- d$values %||% numeric(0)
  place <- if (length(v) && all(v >= 0)) "above ground"
           else if (length(v) && all(v < 0)) "below ground"
           else "where recorded"
  one <- length(d$measurements) == 1L && !is.na(d$measurements[1])
  meas <- if (one) tolower(gsub("_", " ", d$measurements[1]))
  if (!isTRUE(html))
    return(if (one) sprintf("I confirm these %s sensors are %s, as entered", meas, place)
           else sprintf("I confirm these sensors are placed %s, as entered", place))
  place <- sprintf("<b>%s</b>", place)
  if (one)
    shiny::HTML(sprintf("I confirm these %s sensors are %s, as entered",
                        htmltools::htmlEscape(meas), place))
  else
    shiny::HTML(sprintf("I confirm these sensors are placed %s, as entered", place))
}

# A height card's title, which is the question the card asks. The record of
# answers (.app_submitter_confirmations) uses the same words, so each line is in
# the words of the question that was asked. This prevents the record from saying
# "A sensor's placement does not match its measurement." for a card titled
# "doesn't", or "Some sensor heights" for a card about one sensor.
#' @noRd
.app_height_card_title <- function(d) {
  # Counted in sensors, as the count line and the message are (d$n), not in
  # distinct values: three sensors at one height are "some sensor heights".
  many <- isTRUE((d$n %||% d$n_values %||% 1L) > 1L)
  switch(d$case %||% "",
    sign    = "A sensor's placement doesn't match its measurement",
    range   = if (many) "Some sensor heights are outside the usual range"
              else "A sensor height is outside the usual range",
    "A sensor height needs confirming")
}

# A sensor-height confirmation card for the cases sign and range. Like the
# uncertain sheet card, it unlocks the build on an acknowledgement with no
# re-check: the submitter confirms that the heights are correct as recorded, or
# corrects them in the file. It does not ask about the unit; the unit question
# does. The sign card also offers a fix, on the same radio button as the
# confirmation, which takes effect through Apply and re-check. The message and
# the sentence about the logger device come from detect_height_confirmations, so
# the card explains what looks off and what the logger usually is. Heights that
# look like metres or millimetres get no card of their own (see
# .app_active_height_detections); the unit question asks about them.
#' @noRd
.app_verify_card_height <- function(d, j = 1L, converted = NULL, pick = "") {
  title <- .app_height_card_title(d)
  # The confirmations on the cards confirm the placement or the value, not the
  # unit: the question about the unit of all heights owns "these are in
  # centimetres". Repeating it on the cards would read as a second, redundant
  # confirmation of centimetres.
  ack_label <- switch(d$case,
    sign    = .app_sign_keep_label(d),
    "These heights are correct as recorded")

  # The true scale of the flagged set (d$n is the row count; d$message is value-
  # focused and can read singular when many rows share one value). It leads the
  # table so the submitter sees how many sensors this is about.
  n_flagged <- d$n %||% (if (is.data.frame(d$table)) nrow(d$table) else 0L)
  hs <- function(k) if (k == 1L) "sensor height" else "sensor heights"
  count_line <- switch(d$case,
    sign = {
      m1 <- if (length(d$measurements) == 1L && !is.na(d$measurements[1]))
              tolower(gsub("_", " ", d$measurements[1])) else NULL
      v  <- d$values %||% numeric(0)
      # Flagged heights on both sides of the surface (e.g., a humidity sensor
      # below ground and a soil probe above it, in one card) have no single side
      # to name. Otherwise, the card would read "4 sensors are recorded where
      # recorded."
      place <- if (length(v) && all(v >= 0)) "above ground"
               else if (length(v) && all(v < 0)) "below ground"
               else "on the unexpected side of the surface"
      subj <- paste(c(m1, if (n_flagged == 1L) "sensor" else "sensors"), collapse = " ")
      sprintf("%d %s %s recorded %s.", n_flagged, subj,
              if (n_flagged == 1L) "is" else "are", place)
    },
    range   = sprintf("%d %s %s outside the usual range.", n_flagged, hs(n_flagged),
                      if (n_flagged == 1L) "is" else "are"),
    sprintf("%d %s to confirm.", n_flagged, hs(n_flagged)))

  # The classes mebr-hcard and mebr-hcard-detail let a confirmed card fold its
  # evidence away in the browser (see the delegated handler in app_ui.R). Once
  # the submitter has said these values are right, a full table of them is just
  # noise. This has to happen in the browser, because reacting to the tick on
  # the server would re-render the cards and reset every tick on the tab. A card
  # that is drawn again with its answer already "keep" starts folded, as it
  # would have been after the click.
  shiny::div(class = paste("mb-3 mebr-hcard", if (identical(pick, "keep")) "mebr-hcard-done"),
    style = "padding-top:12px; border-top:0.5px solid var(--bs-border-color);",
    shiny::div(style = "font-size:15px; font-weight:500;", title),
    shiny::div(class = "mebr-hcard-detail",
    shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 4px;",
               d$message),
    # The full flagged set (sensor, location, measurement, height in red), scrollable
    # so the submitter can review every one rather than a truncated sample. The
    # Height column names the unit the values are read as: the raw submission when
    # nothing was converted, or the converted centimetres after a blanket convert.
    shiny::div(style = "font-size:13px; font-weight:500; margin:6px 0 2px;", count_line),
    .app_height_table(d$table, n_total = n_flagged,
      height_label = if (is.null(converted)) "Centimetres (as submitted)" else "Centimetres"),
    if (!is.null(d$context) && !is.na(d$context))
      shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 6px;",
                 shiny::icon("circle-info"), " ", d$context)),
    # That ends mebr-hcard-detail. The answer stays outside it, so a confirmed
    # card folds its evidence away but its answer can still be changed.
    # The sign card offers either the fix in the app (moving the flagged values
    # to the other side of the surface, a data change made through Apply and the
    # re-check) or the confirmation that they are already correct. These are
    # radio buttons because the two answers exclude each other. The fix label
    # shows one of the submitter's own values moving, which is the clearest way
    # to say that nothing is rescaled. Neither answer is ticked in advance; when
    # the cards are drawn again, only the submitter's own earlier answer
    # (`pick`, "fix" or "keep") is selected.
    if (d$case %in% .APP_HEIGHT_FIX_CASES)
      shiny::radioButtons(sprintf("verify_hpick_%d", j), label = NULL,
        choiceNames = list(.app_sign_flip_label(d), ack_label),
        choiceValues = c("fix", "keep"),
        selected = if (isTRUE(pick %in% c("fix", "keep"))) pick else character(0))
    else
      shiny::checkboxInput(sprintf("verify_hconf_%d", j), ack_label,
                           value = identical(pick, "keep")),
    shiny::div(class = "text-muted mebr-verify-help",
               style = "font-size:12px; margin:-4px 0 6px 24px;",
      if (identical(d$case, "sign"))
        paste("Only the sign changes, never the number. If neither fits, correct",
              "the value in your file and upload it again.")
      else
        "If a value is wrong, correct it in your file and upload it again."),
    if (identical(d$case, "sign") &&
        !is.null(note <- .app_sign_shield_note(d$n %||% 0L, d$n_shield_open %||% 0L)))
      shiny::div(class = "alert alert-warning py-2 small mt-1 mb-2", note),
    # When this card only exists because of an applied convert, offer the way back
    # right here - so the submitter can undo from the very question the convert
    # triggered, not only the summary further down.
    if (!is.null(converted))
      shiny::div(style = "font-size:13px;", .app_undo_convert_link()),
    .app_question_routes())
}

# A small sample of the submission's heights (sensor, measurement, height) from
# the validated Metadata sheet, for the table in the unit question. It runs in
# the worker, where the full Metadata is available (the coordinates preview in
# the app has no height column). It returns a data frame of at most `n` rows
# with the attribute "n_total" (the full number of rows), or NULL when there is
# no usable height column. The attribute "not_mm" holds the height that shows
# these heights cannot be millimetres (see .dh_not_mm_height), or NA when they
# could be. It is computed from every height, not only the sample, because a
# file can contain that height after its first `n` rows.
#' @noRd
.app_metadata_height_sample <- function(state, id, n = 500L) {
  sheets <- tryCatch(state$norm$data[[id]], error = function(e) NULL)
  if (is.null(sheets) || !length(sheets)) return(NULL)
  nms <- names(sheets)
  mi  <- which(grepl("^metadata$", nms, ignore.case = TRUE))
  if (!length(mi)) return(NULL)
  md <- sheets[[nms[mi[1]]]]
  if (is.null(md) || !is.data.frame(md)) return(NULL)
  h_idx <- find_col(md, "SENSOR_HEIGHT")
  if (is.na(h_idx)) return(NULL)
  h    <- suppressWarnings(as.numeric(md[[h_idx]]))
  # The file's own heights only: one the submitter entered in the app is
  # centimetres already, and this table is what the height-unit question shows.
  h[.height_answered_mask(state$height_answered, id, length(h))] <- NA
  keep <- which(!is.na(h))
  if (!length(keep)) return(NULL)
  # The heights as submitted: as clean left them (state$state_after_clean, to
  # which every re-check applies the answers afresh), before any conversion made
  # by an Apply. What each unit would do to the heights is computed from these.
  # If it were computed from the current heights, an Apply with only card
  # answers, after a conversion had already been made, would let the metres
  # option multiply an already converted -20 into -2000. `Height` keeps the
  # current heights, for the summary of a conversion that was applied.
  sub <- .app_submitted_heights(state, id, nrow(md))
  h_sub <- if (is.null(sub)) h else ifelse(is.na(sub), h, sub)
  r_idx <- find_col(md, "RAW_DATA_IDENTIFIER")
  m_idx <- find_col(md, "MICROCLIMATE_MEASUREMENT")
  l_idx <- .dh_find_first_col(md, .DH_LOC_COLS)
  col <- function(idx) if (is.na(idx)) rep(NA_character_, length(keep))
                       else as.character(md[[idx]])[keep]
  # The logger, as brand and type ("TOMST TMS-4"): the device tells a reader what
  # heights to expect, so the unit can be judged from the card.
  given <- function(x) ifelse(is.na(x) | toupper(x) == "NA", "", trimws(x))
  lg <- trimws(paste(given(col(find_col(md, "LOGGER_BRAND"))),
                     given(col(find_col(md, "LOGGER_TYPE")))))
  # The rows of the Metadata sheet for the sensors the check took for a unit
  # slip (heights under 1 cm, or over 10 m), so the table of the unit question
  # can mark their heights.
  slip_rows <- unlist(lapply(
    .app_height_unit_hints(tryCatch(state$height_detections[[id]], error = function(e) NULL)),
    function(d) d$rows))
  tbl <- data.frame(Sensor = col(r_idx), Logger = lg, Location = col(l_idx),
                    Measurement = col(m_idx), Height = h[keep],
                    Submitted = h_sub[keep], Flagged = keep %in% slip_rows,
                    stringsAsFactors = FALSE)
  # Over the cap, the flagged sensors come first, so none of them is cut off.
  if (nrow(tbl) > n && any(tbl$Flagged))
    tbl <- tbl[order(!tbl$Flagged, seq_len(nrow(tbl))), , drop = FALSE]
  out <- utils::head(tbl, n)
  attr(out, "n_total") <- nrow(tbl)
  attr(out, "not_mm") <- .dh_not_mm_height(ifelse(is.na(h), NA_real_, h_sub))
  out
}

# The SENSOR_HEIGHT values of dataset `id` as clean left them, one per Metadata
# row, before the conversions and answers that are applied after clean (from
# state$state_after_clean). It is NULL when that state is not kept (a full run
# that is not a check). It is also NULL when its Metadata no longer has the same
# number of rows as now (e.g., a sheet was dropped). The current heights are
# then the only ones there are.
#' @noRd
.app_submitted_heights <- function(state, id, n_rows) {
  sheets <- tryCatch(state$state_after_clean$norm$data[[id]], error = function(e) NULL)
  if (is.null(sheets) || !length(sheets)) return(NULL)
  mi <- which(grepl("^metadata$", names(sheets), ignore.case = TRUE))
  if (!length(mi)) return(NULL)
  md <- sheets[[mi[1]]]
  if (!is.data.frame(md) || nrow(md) != n_rows) return(NULL)
  hi <- find_col(md, "SENSOR_HEIGHT")
  if (is.na(hi)) return(NULL)
  suppressWarnings(as.numeric(md[[hi]]))
}

# Compact number formatting for the height examples (no scientific notation, no
# trailing zeros): 2, 15, 0.2.
.app_num_fmt <- function(x)
  vapply(x, function(v) if (is.na(v)) "NA" else
    trimws(format(v, trim = TRUE, scientific = FALSE, drop0trailing = TRUE)),
    character(1))

# The "Undo the conversion" link. It is identified by a class, not by an input
# id, so that it can appear on several cards at once (the range card the
# conversion triggered, and the unit summary) without duplicate ids. A delegated
# handler in app_ui.R fires the input heights_undo_convert.
#' @noRd
.app_undo_convert_link <- function()
  shiny::tags$a(href = "#", class = "mebr-undo-convert",
    shiny::icon("rotate-left"), " Undo the conversion")

# Height with an explicit sign, so above-ground (+) reads as clearly positive and
# below-ground (-) as clearly negative - the distinction that decides whether a
# placement is right. Zero and NA carry no sign.
.app_height_signed <- function(x)
  vapply(x, function(v) {
    if (is.na(v)) return("NA")
    s <- .app_num_fmt(v)
    if (v > 0) paste0("+", s) else s
  }, character(1))

# Label for the sign card's fix box. It shows one of the submitter's own values
# making the move, because the point most worth being unambiguous about is that
# the number keeps its size and only changes side. A height of exactly 0 is
# never part of the flagged set (it is valid on either side), so the direction
# is read from the values that were actually flagged.
#' @noRd
.app_sign_flip_label <- function(d) {
  v <- d$values %||% numeric(0)
  v <- v[!is.na(v) & v != 0]
  side <- .app_sign_flip_side(d)
  move <- if (is.na(side)) "Move each to the other side of the surface instead"
          else sprintf("Record them %s the surface instead", side)
  if (!length(v)) return(paste(move, "and re-check"))
  # With sensors on both sides, one value from each, so both moves are shown.
  ex <- if (is.na(side)) c(v[v < 0][1], v[v > 0][1]) else v[1]
  sprintf("%s (%s) and re-check", move,
          paste(.app_height_signed(ex), "becomes", .app_height_signed(-ex),
                collapse = ", "))
}
# The side a sign card's fix moves its sensors to, "below" or "above", for the
# card's label and its checklist row alike. NA when the flagged values sit on
# both sides of the surface: one card can hold a soil probe recorded above
# ground and a humidity sensor recorded below, and the fix moves each its own way.
#' @noRd
.app_sign_flip_side <- function(d) {
  v <- d$values %||% numeric(0)
  v <- v[!is.na(v) & v != 0]
  if (length(v) && all(v > 0)) "below"
  else if (any(v > 0)) NA_character_
  else "above"
}

# Wrap a height `<table>` for the card. Over 8 rows (`big`) it gets a fixed-height
# scroll box (sticky header) plus a client-side search box that filters the rows
# (the delegated 'mebr-htsearch' listener in app_ui) - pure client-side, so it
# never re-renders the cards or resets a tick. A "first N of M" note shows when a
# hard cap trimmed the data.
#' @noRd
.app_height_scroll_wrap <- function(table_tag, big, n_total, n_shown,
                                    placeholder = "Search by sensor, location, ...") {
  box_style <- if (isTRUE(big))
    paste0("max-height:220px;overflow:auto;padding:0 8px;",
           "border:0.5px solid var(--bs-border-color);border-radius:4px;")
    else "overflow-x:auto;"
  search <- if (isTRUE(big))
    shiny::tags$input(type = "text",
      class = "form-control form-control-sm mebr-htsearch",
      style = "margin:2px 0 5px;max-width:280px;font-size:12px;",
      placeholder = placeholder, `aria-label` = placeholder)
  empty <- if (isTRUE(big))
    shiny::div(class = "mebr-htsearch-empty text-muted",
      style = "display:none;font-size:12px;padding:6px 2px;",
      "No sensors match your search.")
  shiny::tagList(
    shiny::div(class = "mebr-htwrap", style = "margin:2px 0 8px;",
      search,
      shiny::div(style = box_style, table_tag, empty)),
    if (isTRUE(n_total > n_shown))
      shiny::div(class = "text-muted", style = "font-size:11px;margin-top:2px;",
        sprintf("Showing the first %d of %d.", n_shown, n_total)))
}

# A table of flagged heights (sensor, logger, location, measurement, height).
# The Logger, Location and Measurement columns are shown only when present.
# `highlight` puts the height in red, as the value in doubt. A table of more
# than 8 rows becomes a scrollable box of fixed height with a sticky header.
# That way the submitter can review the whole flagged set instead of a truncated
# sample. `n_total` is the full count, used for a "first N of M" note when a
# hard cap trims the table. Heights carry an explicit plus or minus sign.
.app_height_table <- function(tbl, n_total = 0L, highlight = TRUE, scroll = TRUE,
                              height_label = "Height") {
  if (is.null(tbl) || !is.data.frame(tbl) || !nrow(tbl)) return(NULL)
  has_loc  <- "Location" %in% names(tbl) &&
              any(!is.na(tbl$Location) & nzchar(as.character(tbl$Location)))
  has_meas <- "Measurement" %in% names(tbl)
  th <- function(t, r = FALSE) shiny::tags$th(t, style = sprintf(
    paste0("padding:3px 12px 3px 0;font-weight:600;text-align:%s;position:sticky;",
           "top:0;background:var(--bs-body-bg);"), if (r) "right" else "left"))
  td <- function(t, r = FALSE, red = FALSE) shiny::tags$td(t, style = sprintf(
    "padding:1px 12px 1px 0;text-align:%s;%s", if (r) "right" else "left",
    if (red) "color:var(--bs-danger);font-weight:600;" else ""))
  humanise <- function(x) ifelse(is.na(x) | !nzchar(x), "-", tolower(gsub("_", " ", x)))
  txt      <- function(x) ifelse(is.na(x) | !nzchar(as.character(x)), "-", as.character(x))
  has_lg <- "Logger" %in% names(tbl) &&
            any(!is.na(tbl$Logger) & nzchar(as.character(tbl$Logger)))
  sensor <- txt(tbl$Sensor)
  lg     <- if (has_lg) txt(tbl$Logger) else NULL
  loc    <- if (has_loc) txt(tbl$Location) else NULL
  meas   <- if (has_meas) humanise(tbl$Measurement) else NULL
  hgt    <- .app_height_signed(tbl$Height)
  body <- lapply(seq_len(nrow(tbl)), function(i) shiny::tags$tr(
    td(sensor[i]),
    if (has_lg) td(lg[i]),
    if (has_loc) td(loc[i]),
    if (has_meas) td(meas[i]),
    td(hgt[i], r = TRUE, red = isTRUE(highlight))))
  head_row <- shiny::tags$tr(th("Sensor"),
    if (has_lg) th("Logger"),
    if (has_loc) th("Location"),
    if (has_meas) th("Measurement"),
    th(height_label, r = TRUE))
  tbl_tag <- shiny::tags$table(style = "font-size:12px;border-collapse:collapse;width:100%;",
    shiny::tags$thead(head_row), shiny::tags$tbody(body))
  .app_height_scroll_wrap(tbl_tag, isTRUE(scroll) && nrow(tbl) > 8L, n_total, nrow(tbl))
}

# The before and after preview of the unit choices, shown under the unit
# question. For each sampled sensor, labelled with its location, it shows what
# the entered height becomes under each unit: as entered when read as
# centimetres, multiplied by 100 when read as metres, and divided by 10 when
# read as millimetres. This lets the submitter see the effect of each choice on
# their own data before picking. The table is static, with all three columns
# always shown, because reacting to the radio button would re-render the card
# and reset the tick marks. A table of more than 8 rows scrolls with a sticky
# header.
.app_height_unit_preview <- function(tbl, n_total = 0L) {
  if (is.null(tbl) || !is.data.frame(tbl) || !nrow(tbl)) return(NULL)
  has_loc <- "Location" %in% names(tbl) &&
             any(!is.na(tbl$Location) & nzchar(as.character(tbl$Location)))
  th <- function(t, r = FALSE) shiny::tags$th(t, style = sprintf(
    paste0("padding:3px 12px 3px 0;font-weight:600;text-align:%s;position:sticky;",
           "top:0;background:var(--bs-body-bg);"), if (r) "right" else "left"))
  td <- function(t, r = FALSE, strong = FALSE, red = FALSE) shiny::tags$td(t, style = sprintf(
    "padding:1px 12px 1px 0;text-align:%s;%s", if (r) "right" else "left",
    if (red) "color:var(--bs-danger);font-weight:600;"
    else if (strong) "font-weight:600;" else ""))
  txt <- function(x) ifelse(is.na(x) | !nzchar(as.character(x)), "-", as.character(x))
  has_lg <- "Logger" %in% names(tbl) &&
            any(!is.na(tbl$Logger) & nzchar(as.character(tbl$Logger)))
  # From the heights as submitted where the sample has them (`Submitted`), never
  # from heights an earlier Apply has already converted.
  h   <- suppressWarnings(as.numeric(if ("Submitted" %in% names(tbl)) tbl$Submitted else tbl$Height))
  # The heights the check took for a unit slip are red, as the card showed them.
  flagged <- if ("Flagged" %in% names(tbl)) tbl$Flagged %in% TRUE else rep(FALSE, nrow(tbl))
  sensor <- txt(tbl$Sensor); loc <- if (has_loc) txt(tbl$Location) else NULL
  lg <- if (has_lg) txt(tbl$Logger) else NULL
  body <- lapply(seq_len(nrow(tbl)), function(i) shiny::tags$tr(
    td(sensor[i]),
    if (has_lg) td(lg[i]),
    if (has_loc) td(loc[i]),
    td(.app_num_fmt(h[i]), r = TRUE, strong = TRUE, red = flagged[i]),
    td(.app_num_fmt(h[i] * 100), r = TRUE),
    td(.app_num_fmt(h[i] / 10), r = TRUE)))
  # The first column is the submission read as-is (centimetres); the other two are
  # what it would become under each conversion. Naming the unit here is the clearest
  # place a submitter sees "we read your values as centimetres if you submit as is".
  head_row <- shiny::tags$tr(th("Sensor"), if (has_lg) th("Logger"),
    if (has_loc) th("Location"),
    th("Centimetres (as submitted)", r = TRUE), th("Metres ×100", r = TRUE),
    th("Millimetres ÷10", r = TRUE))
  tbl_tag <- shiny::tags$table(style = "font-size:12px;border-collapse:collapse;width:100%;",
    shiny::tags$thead(head_row), shiny::tags$tbody(body))
  .app_height_scroll_wrap(tbl_tag, nrow(tbl) > 8L, n_total, nrow(tbl))
}

# The question that asks the unit of all sensor heights, shown for every
# submission that has sensor heights. Some wrong units cannot be detected: a
# height such as 2 is plausible as centimetres but may really be 2 m. So the
# question asks the unit outright and shows what each answer would do to the
# submitter's own heights (a before and after table), so the submitter can see
# whether "2 cm" is wrong. Answering centimetres proceeds. Metres or millimetres
# set up a conversion of all heights, which is applied on the re-check; the
# millimetres answer shows a warning when the heights cannot be millimetres
# (.app_mm_warning). "Not sure" blocks and nudges the submitter to correct the
# file. `height_table` is a sample data frame (sensor, location, measurement,
# height) from the worker.
#
# When the check took some heights for metres or millimetres (`hints`, see
# .app_height_unit_hints), this question is the only one about them. Their
# message and the device note are shown under the introduction, and their
# heights are red in the table. They have no card of their own.
#' @noRd
.app_verify_cm_confirm_card <- function(height_table = NULL, converted = NULL,
                                        show_table = TRUE, undoable = TRUE,
                                        unit = NULL, hints = list()) {
  has_tbl <- !is.null(height_table) && is.data.frame(height_table) && nrow(height_table)
  border <- "padding-top:12px; border-top:0.5px solid var(--bs-border-color);"

  # Once a conversion has been applied there is no question left to ask, so the
  # card shows what was done (with the arithmetic) and offers to undo it. A
  # radio button would only invite choosing a unit again for heights that are
  # already converted. The applied conversion satisfies the unit gate (see
  # .app_height_pending), so this card is a summary, not a question. Undo
  # restores the state from before the conversion at once.
  if (!is.null(converted)) {
    factor_txt <- if (identical(converted, "metres")) "each submitted value × 100"
                  else "each submitted value ÷ 10"
    # The resulting heights are shown only when no other height card is on
    # screen: a card that the conversion triggered (e.g., one for out-of-range
    # heights) already lists them, so a table here would duplicate it.
    result <- if (isTRUE(show_table) && isTRUE(has_tbl))
      .app_height_table(height_table,
        n_total = attr(height_table, "n_total") %||% nrow(height_table),
        highlight = FALSE, height_label = "Centimetres")
    lead <- if (!is.null(result))
      sprintf("Converted from %s to centimetres (%s). These are the heights now:",
              converted, factor_txt)
      else sprintf("Converted from %s to centimetres (%s).", converted, factor_txt)
    return(shiny::div(class = "mb-3", style = border,
      shiny::div(style = "font-size:15px; font-weight:500;", "Sensor height unit"),
      shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 6px;", lead),
      result,
      # Undo is offered only while the conversion is the most recent step.
      # Otherwise, undo would take the most recent step off the stack, and that
      # would undo something else (see .app_top_step_converted).
      if (isTRUE(undoable))
        shiny::div(style = "font-size:13px;", .app_undo_convert_link())))
  }

  intro <- if (isTRUE(has_tbl))
    "Here is what each unit would do to your heights. Pick the one that is right."
  else
    "Sensor heights are stored in centimetres."
  sample <- if (isTRUE(has_tbl))
    .app_height_unit_preview(height_table,
      n_total = attr(height_table, "n_total") %||% nrow(height_table))
  shiny::div(class = "mb-3", style = border,
    shiny::div(style = "font-size:15px; font-weight:500;",
      "What unit are your sensor heights in?"),
    shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 6px;", intro),
    .app_height_unit_hint_lines(hints),
    sample,
    shiny::radioButtons("heights_unit", label = NULL,
      choices = c(
        "Centimetres: correct, keep as entered"      = "cm",
        "Metres: convert for me (multiply by 100)"   = "metres",
        "Millimetres: convert for me (divide by 10)" = "mm",
        "Not sure, or mixed: I'll correct my file" = "unsure"),
      # The answer already given (`unit`), when the card is drawn again after a
      # re-check; nothing before the first answer.
      selected = if (length(unit) == 1L && isTRUE(unit %in% c("cm", "metres", "mm", "unsure")))
        unit else character(0)),
    .app_mm_warning(height_table),
    # If the submitter is not sure of the unit, no submittable package is
    # possible, so the build of the review files is offered right here, next to
    # the choice, together with the option of fixing the file.
    # `heights_review_only` shares the review build with the banner's button.
    shiny::conditionalPanel("input.heights_unit == 'unsure'",
      shiny::div(class = "mt-2",
        shiny::div(class = "text-muted", style = "font-size:12px; margin-bottom:6px;",
          paste("You can build the report and workbook to check your data with the",
                "button below, then correct the unit in your file and upload it",
                "again.")),
        shiny::actionButton("heights_review_only", "Build report and workbook",
          icon = shiny::icon("file-lines"), class = "btn-primary btn-sm"))),
    .app_question_routes())
}

# What the check found about heights that look like metres or millimetres, shown
# under the introduction of the unit question: the message of the detection and,
# under it, the device note. A file with both sorts (some heights under 1 cm and
# some over 10 m) shows both messages, and a device note that has already been
# shown is not repeated. NULL when there are no hints.
#' @noRd
.app_height_unit_hint_lines <- function(hints) {
  hints <- hints %||% list()
  if (!length(hints)) return(NULL)
  seen <- character(0)
  lines <- list()
  for (d in hints) {
    if (length(d$message) == 1L && !is.na(d$message) && nzchar(d$message))
      lines[[length(lines) + 1L]] <- shiny::div(class = "text-muted mebr-unit-hint",
        style = "font-size:13px; margin:2px 0 4px;", d$message)
    ctx <- d$context
    if (length(ctx) == 1L && !is.na(ctx) && nzchar(ctx) && !(ctx %in% seen)) {
      seen <- c(seen, ctx)
      lines[[length(lines) + 1L]] <- shiny::div(class = "text-muted mebr-unit-hint",
        style = "font-size:13px; margin:2px 0 6px;",
        shiny::icon("circle-info"), " ", ctx)
    }
  }
  if (length(lines)) shiny::tagList(lines) else NULL
}

# The warning under the answers to the unit question while "Millimetres: convert
# for me" is picked, when the heights cannot be millimetres. That is the case
# when one of them (from 1 to under 10, ignoring the sign) would end up under 1
# cm. The app finds that height with .dh_not_mm_height and keeps it as the
# `not_mm` attribute of the sample of heights shown with the unit question
# (.app_metadata_height_sample).
#
# Without this warning, a height that is clearly in centimetres (e.g.,
# "Soil_temp_5_cm" at -5) could be divided by 10 with one click, with nothing on
# the card to say what that would do. The app only warns: the choice stays the
# submitter's. The browser shows the warning while the radio button is on "mm"
# (a conditionalPanel), so the submitter sees it before applying the answer, and
# picking an answer never redraws the card; a redrawn card would come back
# without the answer a submitter just picked. NULL when the heights could be
# millimetres.
#' @noRd
.app_mm_warning <- function(height_table) {
  x <- if (is.data.frame(height_table)) attr(height_table, "not_mm") else NULL
  if (length(x) != 1L || !is.numeric(x) || is.na(x)) return(NULL)
  shiny::conditionalPanel("input.heights_unit == 'mm'",
    shiny::div(class = "alert alert-warning py-2 small mt-1 mb-2",
      shiny::icon("triangle-exclamation"), " ",
      sprintf("Your heights look like centimetres: %s would become %s cm.",
              .app_num_fmt(x), .app_num_fmt(x / 10))))
}

# The affected sensors and the unit each one declares, so a submitter with a
# mixed workbook can see which sensors the question covers. The detector caps it
# at a handful of rows, and `n_total` is the real count, which the "first N of
# M" note uses.
#' @noRd
.app_unit_table <- function(tbl, n_total = 0L) {
  if (is.null(tbl) || !is.data.frame(tbl) || !nrow(tbl)) return(NULL)
  th <- function(t) shiny::tags$th(t, style = paste0(
    "padding:3px 12px 3px 0;font-weight:600;text-align:left;",
    "position:sticky;top:0;background:var(--bs-body-bg);"))
  td <- function(t) shiny::tags$td(t, style = "padding:1px 12px 1px 0;")
  humanise <- function(x) if (is.na(x) || !nzchar(x)) "-" else tolower(gsub("_", " ", x))
  txt <- function(x) if (is.na(x) || !nzchar(as.character(x))) "-" else as.character(x)
  # The Recorded column gives each sensor's own range of measurements and their
  # average, when the check that raised this question could work it out. Without
  # it, the only numbers on the card describe the whole group, and a submitter
  # checking their own rows has nothing on the row to compare with.
  has_rec <- "Recorded" %in% names(tbl)
  # The logger, when the file names one (.du_table).
  has_log <- "Logger" %in% names(tbl)
  body <- lapply(seq_len(nrow(tbl)), function(i) shiny::tags$tr(
    td(txt(tbl$Sensor[i])), if (has_log) td(txt(tbl$Logger[i])),
    td(humanise(tbl$Measurement[i])), td(txt(tbl$Unit[i])),
    if (has_rec) td(txt(tbl$Recorded[i]))))
  tag <- shiny::tags$table(
    style = "font-size:12px;border-collapse:collapse;width:100%;",
    shiny::tags$thead(shiny::tags$tr(th("Sensor"), if (has_log) th("Logger"),
                                     th("Measurement"),
                                     th("Unit in your file"),
                                     if (has_rec) th("Values recorded"))),
    shiny::tags$tbody(body))
  .app_height_scroll_wrap(tag, nrow(tbl) > 8L, max(n_total, nrow(tbl)), nrow(tbl),
                          placeholder = "Search by sensor, measurement, ...")
}

# Shows what the submitter's own measurements look like: how many there are,
# their range, a typical value (the median) and a few examples. The card leads
# with this on purpose, because a submitter recognises their own numbers long
# before a unit name, and the question is which unit those numbers are in.
#
# The text says "measurements" rather than "values", because "24 values" is
# ambiguous (24 sensors? 24 columns?), and it says "typically around 15" for the
# median instead of "15 in the middle".
#' @noRd
.app_unit_values_line <- function(v, n_sensors = 1L) {
  if (is.null(v) || !isTRUE(v$n > 0L) || is.na(v$max)) return(NULL)
  who <- if (isTRUE(n_sensors > 1L))
    sprintf("These %s sensors recorded", format(n_sensors, big.mark = ","))
    else "This sensor recorded"
  lead <- sprintf("%s %s measurement%s, from %s to %s, typically around %s.",
                  who, format(v$n, big.mark = ","), if (v$n == 1L) "" else "s",
                  .app_num_fmt(v$min), .app_num_fmt(v$max), .app_num_fmt(v$median))
  eg <- if (length(v$sample))
    sprintf("For example: %s.",
            paste(.app_num_fmt(utils::head(v$sample, 5L)), collapse = ", "))
  shiny::tagList(shiny::div(lead),
                 if (!is.null(eg)) shiny::div(class = "text-muted", eg))
}

# Shown on the unit question card instead of the submitter's measurements when
# the app found none it can show for these sensors. The measurements are looked
# up by .du_values in detect_unit.R, which comes back empty in three cases: the
# sensors' Raw_data_identifiers are not in the timeseries (e.g., "L1_Soil
# moisture" in Metadata against "L1_Soil_moisture_raw" in the timeseries); or
# they are there, but the sheet does not have exactly one value column, so the
# app cannot tell which one holds the measurements; or every reading is blank or
# not a number. `found` and `why` say which case it is. Without this line, the
# card would read as if the values had been left out.
#' @noRd
.app_unit_no_values_line <- function(n_sensors = 1L, found = FALSE, why = NA_character_) {
  many <- isTRUE(n_sensors > 1L)
  them <- if (many) "these sensors" else "this sensor"
  # `found` says whether the identifiers are in the timeseries. `why` says what
  # stopped the measurements from being shown (it is set in .du_values): several
  # value columns, or no number among the measurements. The two cases are kept
  # apart so the card does not blame the value columns when the measurements are
  # blank.
  txt <- if (isTRUE(found) && identical(why, "no_numbers"))
    sprintf(paste("Your timeseries has %s, but none of %s measurements is a number, so we",
                  "cannot show what %s recorded."),
            them, if (many) "their" else "its", if (many) "they" else "it")
  else if (isTRUE(found))
    sprintf(paste("Your timeseries has %s, but we could not tell which column holds",
                  "%s measurements, so we cannot show what %s recorded."),
            them, if (many) "their" else "its", if (many) "they" else "it")
  else
    sprintf(paste("We found no measurements for %s in your timeseries: %s",
                  "%s not appear there (see the Findings tab). Once the identifiers",
                  "match, this question shows what %s recorded."),
            them, if (many) "their Raw_data_identifiers" else "its Raw_data_identifier",
            if (many) "do" else "does", if (many) "they" else "it")
  shiny::span(class = "text-muted", txt)
}

# One unit question: what is wrong, what the submitter's own measurements look
# like, what the app thinks the answer is and why, the alternatives, and "I
# don't know".
#
# No radio button is ticked in advance. The suggestion is marked and its
# reasoning is given, but a pre-ticked radio button would satisfy the gate
# before the submitter had chosen anything, which is the one thing this card
# exists to prevent. The measurements are shown above the choices for the same
# reason: the answer should come from the submitter recognising their own data,
# not from accepting the app's guess.
#' @noRd
.app_verify_card_unit <- function(d, j) {
  border <- "padding-top:12px; border-top:0.5px solid var(--bs-border-color);"
  meas   <- .du_label(d$measurement)
  why <- if (identical(d$state, "blank"))
    paste("Your file does not say what unit these values are in. We cannot",
          "publish them without it: the unit is what tells a reader what the",
          "numbers mean.")
  else
    sprintf("Your file records them in %s, which cannot measure %s.",
            paste(d$declared %||% character(0), collapse = " and "), meas)
  choices <- .app_unit_choices(d$allowed)
  vals    <- unname(choices)
  sug     <- d$suggestion
  marked  <- !is.null(sug) && length(sug$unit) == 1L
  # With one allowed unit, the marker only restates the unit of the measurement,
  # and next to a wrong measurement (e.g., soil probes recorded as relative
  # humidity) it reads as confirming the submitter's values. With several units,
  # the marker comes from the submitter's values.
  marker  <- marked && length(vals) > 1L
  names_ui <- lapply(seq_along(vals), function(i)
    if (marker && identical(vals[i], sug$unit))
      shiny::tagList(names(choices)[i],
        shiny::tags$span(class = "text-muted", style = "font-size:12px;",
                         " - this is what your values look like"))
    else names(choices)[i])
  names_ui[[length(names_ui) + 1L]] <- "I don't know"
  shiny::div(class = "mb-3", style = border,
    shiny::div(style = "font-size:15px; font-weight:500;",
      sprintf("What unit are your %s values in?", meas)),
    shiny::div(class = "text-muted", style = "font-size:13px; margin:2px 0 6px;", why),
    shiny::div(style = "font-size:13px; margin:2px 0 6px;",
               .app_unit_values_line(d$values, d$n_sensors %||% 1L) %||%
                 .app_unit_no_values_line(d$n_sensors %||% 1L,
                                          found = isTRUE(d$values$found),
                                          why = d$values$why %||% NA_character_)),
    .app_unit_table(d$table, d$n_sensors %||% 0L),
    if (marked) shiny::div(class = "text-muted",
      style = "font-size:13px; margin:2px 0 6px;", sug$why),
    shiny::radioButtons(sprintf("verify_unit_%d", j), label = NULL,
      choiceNames = names_ui, choiceValues = c(vals, "unknown"),
      selected = character(0)),
    # The card can only change the unit, and the other half of the pair may be
    # what is actually wrong: sensors labelled temperature that really recorded
    # soil moisture would be "fixed" here into a unit that matches a measurement
    # they never took. Say so, in the same terms the finding itself uses.
    #
    # What "I don't know" means is deliberately NOT repeated here. The footer
    # explains it right above its own button, and the checklist row says it at
    # the top of the tab; a third copy a few lines from the second turned the
    # answer into a wall of text.
    shiny::div(class = "text-muted", style = "font-size:12px; margin-top:-4px;",
      sprintf(paste("This only changes the unit. If these sensors did not measure",
                    "%s at all, correct that in your file instead."), meas)),
    .app_question_routes())
}

# The "Verify" tab is built from three outputs: the checklist at the top, the
# detail cards (which hold the sheet-type checkboxes) and the footer with the
# one Apply button. The cards are their own output, so they are drawn once per
# change in the detections and not again when the coordinate decision is set up
# for Apply. Redrawing a checkbox inside a renderUI makes Shiny restore its old
# client value, which silently dropped a submitter's tick; keeping the cards in
# their own output prevents that. The checklist follows each tick live by
# reading the checkbox inputs.

# For each item of the sheet-type question (a mislabelled sheet, or a pair of
# swapped sheets), TRUE if the submitter has ticked its checkbox and FALSE
# otherwise. `get` reads the live checkbox inputs. The boxes start unticked,
# because accepting the app's reading of a sheet should be a conscious decision,
# so a box the browser has not yet reported reads as FALSE, as the submitter
# sees it. This prevents the checklist from showing "confirmed" before the
# submitter has ticked.
#' @noRd
.app_sheet_staged_flags <- function(units, get) {
  if (!length(units)) return(logical(0))
  vapply(seq_along(units), function(i) {
    isTRUE(get(sprintf("verify_stage_%d", i)))
  }, logical(1))
}

# The title of each question while it is still unanswered. The titles are
# defined here once, so that the checklist rows below and the record of answers
# for a report built without an answer (.app_review_items) use the same wording.
#' @noRd
.app_q_title_unit <- function(d)
  sprintf("Tell us the unit of your %s values", .du_label(d$measurement))
#' @noRd
.app_q_title_licence <- function(d)
  sprintf("Choose a licence for %s",
          if (isTRUE(d$blank)) "the rows that give no licence"
          else sprintf("the rows that give '%s'", d$value))
#' @noRd
.app_q_title_height <- function(d) {
  n <- d$n %||% 0L
  sprintf("Enter the height of %s",
          if (n == 1L) "the sensor with no height"
          else sprintf("the %s sensors with no height", format(n, big.mark = ",")))
}
# The title writes out Raw_data_identifier in full, as the card does, and not
# RDI.
#' @noRd
.app_q_title_campaign <- function(cd)
  sprintf("Confirm the campaigns of %s",
          if (length(cd) == 1L) cd[[1]]$id
          else sprintf("the %d Raw_data_identifiers", length(cd)))
#' @noRd
.app_q_title_dup_series <- function(n) {
  # The checklist line asks the same question as the card, worded like the other
  # lines (none starts with "Please"). For several pairs, the line asks it for
  # each pair.
  if (n == 1L) return("Tell us whether both sensors with the same measurements really recorded them")
  "Tell us, for each pair of sensors with the same measurements, whether both sensors really recorded them"
}
#' @noRd
.app_q_title_coordinates <- function() "Confirm your coordinates"
#' @noRd
.app_q_title_sheet_types <- function() "Confirm your sheet types"
#' @noRd
.app_q_title_duplicate <- function(d) sprintf("Resolve the ‘%s’ sheet", d$sheet)
#' @noRd
.app_q_title_uncertain <- function(d) sprintf("Confirm the ‘%s’ sheet", d$sheet)
#' @noRd
.app_q_title_height_card <- function(d)
  switch(d$case,
    sign    = "Confirm a sensor's placement",
    range   = "Confirm the out-of-range heights",
    "Confirm a sensor height")
#' @noRd
.app_q_title_height_unit <- function() "Confirm the sensor height unit"

# The checklist at the top of the Review tab: the introduction, the rows for the
# questions on this tab, then the decisions settled in an earlier step and the
# undo button. A sheet or height already confirmed at an Apply gets no row here;
# it is listed with the earlier decisions. `sheet_on` is the tick state of each
# sheet-type checkbox, so the sheet types row shows live progress.
#' @noRd
.app_verify_checklist <- function(detections, geo_case = "none", geo_confirmed = FALSE,
                                  geo_staged = FALSE, sheet_on = logical(0),
                                  unc_on = logical(0), unc_settled = logical(0),
                                  dup_on = logical(0),
                                  height_detections = list(), has_heights = FALSE,
                                  height_on = logical(0), unit = NULL,
                                  height_conv = logical(0), all_pass = TRUE,
                                  converted = NULL, n_back = 0L,
                                  confirmed = list(), unit_detections = list(),
                                  unit_picks = character(0),
                                  licence_detections = list(),
                                  licence_picks = character(0),
                                  missing_height_detections = list(),
                                  height_text = "", height_choice = "",
                                  campaign_detections = list(),
                                  campaign_pick = "",
                                  dup_series_detections = list(),
                                  dup_series_picks = character(0),
                                  geo_decision = FALSE,
                                  height_settled = logical(0),
                                  doi_detection = list(), doi_pick = NULL) {
  detections <- if (is.null(detections)) list() else detections
  units <- .app_verify_units(detections)
  dups  <- Filter(function(d) identical(d$case, "duplicate"), detections)
  unc   <- Filter(function(d) identical(d$case, "uncertain"), detections)

  crow <- function(icon, col, title, sub, right = NULL) shiny::div(
    style = "display:flex; align-items:flex-start; gap:11px; padding:10px 0; border-top:0.5px solid var(--bs-border-color);",
    shiny::icon(icon, style = sprintf(
      "font-size:18px; color:%s; margin-top:2px; width:20px; text-align:center;", col)),
    shiny::div(style = "flex:1;",
      shiny::div(style = "font-size:14px;", title),
      if (!is.null(sub)) shiny::div(class = "text-muted", style = "font-size:13px;", sub)),
    if (!is.null(right)) shiny::div(
      style = "white-space:nowrap; font-size:13px; margin-top:2px;", right))

  rows <- list()
  # The unit questions come first: if the unit stays unknown, no submission
  # package can be built, only the report and workbook.
  ud <- if (is.null(unit_detections)) list() else unit_detections
  for (j in seq_along(ud)) {
    what <- sprintf("your %s values", .du_label(ud[[j]]$measurement))
    pick <- if (length(unit_picks) >= j) unit_picks[[j]] else ""
    rows[[length(rows) + 1L]] <- if (identical(pick, "unknown"))
      crow("circle-dot", "var(--bs-warning)",
        sprintf("You don't know the unit of %s", what),
        "We can build the report and workbook, but not a submission package.")
    else if (nzchar(pick))
      crow("circle-check", "var(--bs-success)",
        sprintf("Unit confirmed for %s", what),
        # The token, not the readable label: this is what will be written into
        # the metadata, and the submitter should recognise it in their own file.
        sprintf("We'll record it as %s when you apply below.", pick))
    else
      crow("circle", "var(--bs-secondary-color)",
        .app_q_title_unit(ud[[j]]),
        if (identical(ud[[j]]$state, "blank"))
          "Your file leaves it empty. Choose the unit below."
        else "Your file gives a unit that cannot measure it. Choose the unit below.")
  }
  # The licence questions come next, for the same reason: the data cannot be
  # submitted without one of the three licences.
  ld <- if (is.null(licence_detections)) list() else licence_detections
  for (j in seq_along(ld)) {
    what <- if (isTRUE(ld[[j]]$blank)) "the rows that give no licence"
            else sprintf("the rows that give '%s'", ld[[j]]$value)
    pick <- if (length(licence_picks) >= j) licence_picks[[j]] else ""
    rows[[length(rows) + 1L]] <- if (nzchar(pick))
      crow("circle-check", "var(--bs-success)",
        sprintf("Licence chosen for %s", what),
        sprintf("We'll record it as %s when you apply below.", pick))
    else
      crow("circle", "var(--bs-secondary-color)",
        .app_q_title_licence(ld[[j]]),
        "MDB accepts CC-BY, CC0 or C. Choose one below.")
  }
  # The missing sensor heights come next: a sensor with no height cannot be
  # submitted either. The row follows the height box live, and says so when what
  # is typed is not a number, so the submitter does not wonder why Apply stays
  # grey. The other answer, "I'll add the heights to my file", applies nothing.
  # The row says that nothing changed and the heights are still missing, in the
  # same words as the card and the record of answers.
  mh <- if (is.null(missing_height_detections)) list() else missing_height_detections
  if (length(mh)) {
    n_mh <- mh[[1]]$n %||% 0L
    whom <- if (n_mh == 1L) "the sensor with no height"
            else sprintf("the %s sensors with no height", format(n_mh, big.mark = ","))
    rd <- .app_height_reading(height_text, mh[[1]])
    h <- rd$value
    rows[[length(rows) + 1L]] <- if (!is.na(h))
      crow("circle-check", "var(--bs-success)",
        sprintf("Height entered for %s", whom),
        sprintf("We'll record it as %s cm when you apply below.", .app_height_fmt(h)))
    else if (!is.null(rd$problem))
      crow("circle-dot", "var(--bs-warning)",
        .app_q_title_height(mh[[1]]), rd$problem)
    else if (identical(height_choice, "file"))
      crow("circle-dot", "var(--bs-warning)",
        .app_height_choice_labels(n_mh)[["file"]], .app_height_in_file_result(n_mh))
    else
      crow("circle", "var(--bs-secondary-color)",
        .app_q_title_height(mh[[1]]), "Choose an answer below.")
  }
  # The campaign question: one row for all its identifiers.
  cd <- if (is.null(campaign_detections)) list() else campaign_detections
  if (length(cd)) {
    # The full name Raw_data_identifier is used, as on the campaign card.
    whom <- if (length(cd) == 1L) cd[[1]]$id
            else sprintf("the %d Raw_data_identifiers", length(cd))
    rows[[length(rows) + 1L]] <- if (identical(campaign_pick, "yes"))
      crow("circle-check", "var(--bs-success)",
        sprintf("Each campaign of %s gets its own Raw_data_identifier", whom),
        "We'll rename them as shown below when you apply.")
    else if (identical(campaign_pick, "no"))
      crow("circle-dot", "var(--bs-warning)",
        sprintf("You leave %s as %s", whom, if (length(cd) == 1L) "it is" else "they are"),
        # In the singular for one Raw_data_identifier, as the line above.
        paste(if (length(cd) == 1L) "The repeated Raw_data_identifier stays"
              else "The repeated Raw_data_identifiers stay",
              "a Critical finding until each campaign has its own Raw_data_identifier in your file."))
    else
      crow("circle", "var(--bs-secondary-color)",
        .app_q_title_campaign(cd),
        "One logger used in several campaigns needs a Raw_data_identifier per campaign. Choose below.")
  }
  # The copied-series question: one row for the pairs still to answer, one for
  # those answered "No" (applied below) and one for "Yes, or not sure" (they
  # stay Critical), each only when it has a pair.
  dd <- if (is.null(dup_series_detections)) list() else dup_series_detections
  if (length(dd)) {
    pk <- as.character(dup_series_picks)[seq_along(dd)]
    pk[is.na(pk)] <- ""
    n <- length(dd)
    big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
    two <- function(d) sprintf("%s and %s", d$a, d$b)
    k_open <- sum(!nzchar(pk)); k_no <- sum(pk == "no"); k_yes <- sum(pk == "yes")
    if (k_open > 0L)
      rows[[length(rows) + 1L]] <- crow("circle", "var(--bs-secondary-color)",
        .app_q_title_dup_series(n),
        if (n == 1L) "Choose below."
        else if (k_open < n) sprintf("%s of %s pairs answered. Choose below for each pair.",
                                     big(n - k_open), big(n))
        else "Choose below for each pair.")
    if (k_no > 0L)
      rows[[length(rows) + 1L]] <- crow("circle-check", "var(--bs-success)",
        if (k_no == 1L) sprintf("%s are not a copy", two(dd[pk == "no"][[1]]))
        else sprintf("%s pairs are not copies", big(k_no)),
        if (k_no == 1L) "The finding becomes Major for this pair when you apply below."
        else "The finding becomes Major for these pairs when you apply below.")
    if (k_yes > 0L)
      rows[[length(rows) + 1L]] <- crow("circle-dot", "var(--bs-warning)",
        if (k_yes == 1L) sprintf("You'll correct %s in your file", two(dd[pk == "yes"][[1]]))
        else sprintf("You'll correct %s pairs in your file", big(k_yes)),
        if (k_yes == 1L) "This pair stays a Critical finding until you correct your file."
        else "These pairs stay a Critical finding until you correct your file.")
  }
  # Only the restored-decimal coordinate fix is confirmed on this tab (it is
  # staged until Apply and re-check). The swap, CRS and other coordinate
  # decisions are made on the Locations tab, so they get no confirmation row
  # here. The row below, for an open map-based decision, only points to that
  # tab.
  if (.app_geo_is_verify_case(geo_case)) {
    rows[[length(rows) + 1L]] <- if (isTRUE(geo_confirmed))
      crow("circle-check", "var(--bs-success)", "Coordinates confirmed",
           "You've confirmed your site coordinates.")
    else if (isTRUE(geo_staged))
      crow("circle-check", "var(--bs-success)", "Coordinate fix confirmed",
           shiny::tagList("We'll restore the decimal when you apply below. ",
             .geo_tab_link("Review again on the Locations tab"), "."))
    else
      crow("circle", "var(--bs-secondary-color)", .app_q_title_coordinates(),
           shiny::tagList("Review your site coordinates on the ",
             .geo_tab_link(), "."))
  }
  # Coordinate decisions that are made against the maps are settled elsewhere,
  # on the Locations tab, so this row offers no control. It only keeps the
  # checklist from looking complete while such a decision is still open. Without
  # this row, a submitter could tick everything here and still not be able to
  # build.
  if (isTRUE(geo_decision)) {
    rows[[length(rows) + 1L]] <- crow("circle", "var(--bs-secondary-color)",
      "Decide about your coordinates",
      shiny::tagList("This one is settled on the ",
        .geo_tab_link(), ", where you can see them on a map."))
  }
  if (length(units)) {
    n <- length(units); n_on <- sum(sheet_on)
    rows[[length(rows) + 1L]] <- if (n_on >= n)
      crow("circle-check", "var(--bs-success)", "Sheet types confirmed",
           if (n == 1L) "We'll apply this below."
           else sprintf("All %d will be applied below.", n))
    else
      crow("circle", "var(--bs-secondary-color)", .app_q_title_sheet_types(),
           sprintf("%d of %d confirmed below.", n_on, n))
  }
  for (j in seq_along(dups)) {
    d <- dups[[j]]
    ticked <- length(dup_on) >= j && isTRUE(dup_on[[j]])
    rows[[length(rows) + 1L]] <- if (ticked)
      crow("circle-check", "var(--bs-success)",
        sprintf("Will remove the ‘%s’ sheet", d$sheet),
        "We'll remove it when you apply below.")
    else
      crow("circle", "var(--bs-secondary-color)",
        .app_q_title_duplicate(d),
        paste("It repeats another sheet. Tick to remove it below, or correct it in",
              "your file and upload it again."))
  }
  for (j in seq_along(unc)) {
    d <- unc[[j]]
    # A sheet ticked at an Apply is a decision made, listed with the earlier
    # decisions below.
    if (length(unc_settled) >= j && isTRUE(unc_settled[[j]])) next
    acked <- length(unc_on) >= j && isTRUE(unc_on[[j]])
    rows[[length(rows) + 1L]] <- if (acked)
      crow("circle-check", "var(--bs-success)",
        sprintf("You've confirmed the ‘%s’ sheet", d$sheet),
        "We'll build the package with it as you named it.")
    else
      crow("circle", "var(--bs-secondary-color)",
        .app_q_title_uncertain(d),
        paste("Its columns are a mix. Review it below and tick to confirm, or correct",
              "it in your file and upload it again."))
  }
  # A row for each card; the heights that look like metres or millimetres have
  # none (the unit question's row is their one row).
  hd <- .app_active_height_detections(height_detections)
  for (j in seq_along(hd)) {
    d <- hd[[j]]
    # A height confirmed as recorded at an Apply is a decision made, listed with
    # the earlier decisions below.
    if (length(height_settled) >= j && isTRUE(height_settled[[j]])) next
    acked      <- length(height_on) >= j && isTRUE(height_on[[j]])
    converting <- length(height_conv) >= j && isTRUE(height_conv[[j]])
    to_confirm <- .app_q_title_height_card(d)
    # A sign card's fix moves the sensors across the surface and converts nothing,
    # so its row says that rather than the unit card's conversion.
    side <- if (identical(d$case, "sign")) .app_sign_flip_side(d) else NULL
    rows[[length(rows) + 1L]] <- if (converting && identical(d$case, "sign"))
      crow("circle-check", "var(--bs-success)",
        if (is.na(side)) "Will move these sensors to the other side of the surface"
        else sprintf("Will record these sensors %s the surface", side),
        "We'll change the sign of their heights, not the number, and re-check when you apply below.")
    else if (converting)
      crow("circle-check", "var(--bs-success)", "Will convert to centimetres",
        "We'll convert these and re-check when you apply below.")
    else if (acked)
      crow("circle-check", "var(--bs-success)", "Sensor height confirmed",
        "We'll build the package with the value as recorded.")
    else
      crow("circle", "var(--bs-secondary-color)", to_confirm,
        # "Confirm", not "tick": a card that offers a fix asks with a radio.
        paste("Review it below and confirm, or correct it in your file and upload",
              "it again."))
  }
  if (isTRUE(has_heights)) {
    rows[[length(rows) + 1L]] <-
      if (!is.null(converted))
        crow("circle-check", "var(--bs-success)", "Sensor heights converted to centimetres",
          sprintf("Converted from %s. You can undo this below.", converted))
      else if (identical(unit, "cm"))
        crow("circle-check", "var(--bs-success)", "Sensor height unit confirmed",
          "You've confirmed your sensor heights are in centimetres.")
      else if (identical(unit, "metres") || identical(unit, "mm"))
        crow("circle-dot", "var(--bs-warning)", "Sensor heights will be converted",
          "Apply and re-check below to convert them to centimetres.")
      # Answered, if not settled: the same amber dot as a unit the submitter does
      # not know, rather than an empty circle that reads as not answered yet.
      else if (identical(unit, "unsure"))
        crow("circle-dot", "var(--bs-warning)", "You're not sure of the sensor height unit",
          paste("We can build the report and workbook, but not a submission",
                "package. Correct the unit in your file and upload it again."))
      else
        crow("circle", "var(--bs-secondary-color)", .app_q_title_height_unit(),
          "Choose the unit below.")
  }
  # The DOI question comes last. Its answer applies nothing, so the row stays
  # open until the submitter answers and is settled afterwards. The open row's
  # title and the line under it (the same words as the missing-height row's) and
  # the settled row's two lines are defined in R/dataset_doi.R.
  if (nrow(doi_detection$dois %||% data.frame()) > 0L) {
    rows[[length(rows) + 1L]] <- if (!is.null(doi_pick))
      crow("circle-check", "var(--bs-success)", .DOI_CHECKLIST_DONE_TITLE,
           .DOI_CHECKLIST_DONE_SUB)
    else
      crow("circle", "var(--bs-secondary-color)", .DOI_CHECKLIST_TITLE,
           .DOI_CHECKLIST_OPEN_SUB)
  }

  # The decisions that are already settled, and the way back to them. They are
  # shown next to the open items, so the submitter can see (and undo) an earlier
  # answer while working through what is left, and not only after a build. They
  # are defined before the empty-state branch because both returns use them.
  #
  # Only decisions are listed, since a question that was not needed was never
  # answered. A build adds its entry to the record of answers before its worker
  # starts, so without this filter a cancelled or failed build would leave that
  # entry here as "Confirmed in an earlier step". The same holds for the answer
  # to the Major findings question (see .app_earlier_decisions).
  confirmed <- .app_earlier_decisions(confirmed)
  done_block <- if (length(confirmed)) shiny::tagList(
    shiny::tags$h6(class = "mt-4", "Confirmed in an earlier step"),
    shiny::div(style = "border-bottom:0.5px solid var(--bs-border-color);",
               .app_confirmation_lines(confirmed, muted = TRUE)))
  back_block <- if (isTRUE(n_back > 0L))
    shiny::div(class = "mt-3",
      shiny::actionButton("verify_step_back",
        shiny::tagList(shiny::icon("arrow-left"), " Undo my last decision"),
        class = "btn-outline-secondary btn-sm"),
      shiny::span(class = "text-muted ms-2", style = "font-size:12px;",
        "Takes you back to the point before it, so you can decide again."))

  if (!length(rows)) {
    # Nothing to resolve on this tab. Two very different reasons, so the message
    # must not claim "looks good" when the dataset is actually failing: on a PASS
    # there is genuinely nothing left, but on a FAIL the blocking issues are all
    # fix-in-your-file ones that live in Findings, not here.
    empty <- if (isTRUE(all_pass))
      shiny::div(class = "mt-2 text-muted", shiny::icon("circle-check"),
        " Your submission looks good. Nothing here needs your confirmation.")
    else
      shiny::div(class = "mt-2 text-muted", shiny::icon("circle-info"),
        paste(" Nothing to confirm here. The Critical findings are in the Findings",
              "tab; correct your file and upload it again."))
    return(shiny::tagList(
      shiny::tags$h6(id = "verify_anchor", class = "mt-3", "Before you can submit"),
      empty, done_block, back_block))
  }

  # The intro says "then re-check" only when something on this tab is settled by
  # Apply and re-check: a unit, licence, missing-height, campaign or
  # copied-series question, a sheet type, a duplicate sheet, the restored
  # decimal or a chosen conversion. Centimetres, a sheet ticked to be built as
  # named and a height confirmed as recorded need no re-check, and this keeps
  # the intro from asking for one.
  recheck <- length(ud) > 0L || length(ld) > 0L || length(mh) > 0L || length(cd) > 0L ||
    length(dd) > 0L || length(units) > 0L || length(dups) > 0L ||
    (.app_geo_is_verify_case(geo_case) && !isTRUE(geo_confirmed)) ||
    any(height_conv) || isTRUE(unit %in% c("metres", "mm"))
  shiny::tagList(
    shiny::tags$h6(id = "verify_anchor", class = "mt-3", "Before you can submit"),
    shiny::helpText(class = "mb-2",
      paste(if (recheck) "Confirm the items below, then re-check."
            else "Confirm the items below.",
            "Where an item needs a change in your file, correct your file and",
            "upload it again.")),
    shiny::div(style = "border-bottom:0.5px solid var(--bs-border-color);", rows),
    done_block, back_block)
}

# The detail cards of the Review tab, in the same order as the checklist. A
# sheet or height confirmed at an earlier Apply gets no card. They are their own
# output, so they are not redrawn when the coordinate decision is chosen, which
# keeps the checkbox state intact. Returns NULL when there is nothing to show.
#' @noRd
.app_verify_cards <- function(detections, height_detections = list(),
                              has_heights = FALSE, height_table = NULL,
                              converted = NULL, undoable = TRUE,
                              unit_detections = list(),
                              licence_detections = list(),
                              missing_height_detections = list(),
                              campaign_detections = list(),
                              dup_series_detections = list(),
                              answer = function(id) NULL,
                              settled_acks = logical(0),
                              meta = NULL,
                              settled_heights = logical(0),
                              height_hints = NULL,
                              dup_series_plots = 0L,
                              doi_detection = list()) {
  detections <- if (is.null(detections)) list() else detections
  cd    <- if (is.null(campaign_detections)) list() else campaign_detections
  dd    <- if (is.null(dup_series_detections)) list() else dup_series_detections
  hd    <- if (is.null(height_detections)) list() else height_detections
  # Heights that look like metres or millimetres get no card of their own. They
  # are mentioned under the unit question. The hints are taken from
  # `height_hints` or, when that is not given, from among the detections passed
  # in, and they do not depend on the list the card positions are counted in.
  if (is.null(height_hints)) height_hints <- .app_height_unit_hints(hd)
  hd    <- .app_active_height_detections(hd)
  ud    <- if (is.null(unit_detections)) list() else unit_detections
  ld    <- if (is.null(licence_detections)) list() else licence_detections
  mh    <- if (is.null(missing_height_detections)) list() else missing_height_detections
  units <- .app_verify_units(detections)
  dups  <- Filter(function(d) identical(d$case, "duplicate"), detections)
  unc   <- Filter(function(d) identical(d$case, "uncertain"), detections)
  show_cm <- isTRUE(has_heights)
  show_doi <- nrow(doi_detection$dois %||% data.frame()) > 0L
  if (!length(units) && !length(dups) && !length(unc) && !length(hd) &&
      !length(ud) && !length(ld) && !length(mh) && !length(cd) && !length(dd) && !show_cm &&
      !show_doi)
    return(NULL)
  by_sheet <- stats::setNames(detections,
    vapply(detections, function(d) d$sheet, character(1)))
  cards <- list()
  # First, in the same order as the checklist above.
  for (j in seq_along(ud))
    cards[[length(cards) + 1L]] <- .app_verify_card_unit(ud[[j]], j)
  for (j in seq_along(ld))
    cards[[length(cards) + 1L]] <- .app_verify_card_licence(ld[[j]], j)
  # One question at most: one number answers it.
  if (length(mh))
    cards[[length(cards) + 1L]] <- .app_verify_card_missing_height(mh[[1]], meta)
  # One question for all the campaign cases of the file.
  if (length(cd))
    cards[[length(cards) + 1L]] <- .app_verify_card_campaign(cd)
  # One card for the copied series, with a question per pair.
  if (length(dd))
    cards[[length(cards) + 1L]] <- .app_verify_card_dup_series(dd, plots = dup_series_plots)
  for (i in seq_along(units)) {
    unit <- units[[i]]
    cards[[length(cards) + 1L]] <- if (length(unit) == 2L)
      .app_verify_card_swap(i, by_sheet[[names(unit)[1]]], by_sheet[[names(unit)[2]]])
    else .app_verify_card_mislabel(i, by_sheet[[names(unit)[1]]])
  }
  for (j in seq_along(dups)) cards[[length(cards) + 1L]] <- .app_verify_card_dup(dups[[j]], j)
  # The answers held from before (`answer`, which is read in the same way as
  # `ans` in the server) are used to draw the uncertain-sheet ticks, the height
  # cards and the unit question, so an answer survives the re-check that redraws
  # them.
  # A sheet whose tick was part of an earlier Apply (`settled_acks`) is a
  # decision already made, not an open card. It is skipped but still counts for
  # the position j, which the input ids of the other cards are built from.
  for (j in seq_along(unc)) {
    if (length(settled_acks) >= j && isTRUE(settled_acks[[j]])) next
    cards[[length(cards) + 1L]] <- .app_verify_card_unc(unc[[j]], j,
      acked = isTRUE(answer(sprintf("verify_ack_%d", j))))
  }
  # The sensor height confirmations come first, then the question on the unit of
  # all heights, which is last because it applies to every submission that has
  # heights. Once a conversion is applied, each triggered card carries the
  # Height unit label and its own Undo, and the unit summary leaves out its
  # table, which is now a duplicate. A card confirmed as recorded at an earlier
  # Apply (`settled_heights`) is a decision already made, not an open card. It
  # is skipped but still counts for the position j, which the input ids of the
  # other cards use.
  h_settled <- function(j) length(settled_heights) >= j && isTRUE(settled_heights[[j]])
  for (j in seq_along(hd)) {
    if (h_settled(j)) next
    cards[[length(cards) + 1L]] <- .app_verify_card_height(hd[[j]], j, converted = converted,
      pick = .app_height_answer(hd[[j]], j, answer))
  }
  if (show_cm)
    cards[[length(cards) + 1L]] <- .app_verify_cm_confirm_card(height_table, converted,
      show_table = !any(!vapply(seq_along(hd), h_settled, logical(1))),
      undoable = undoable, unit = answer("heights_unit"), hints = height_hints)
  # The DOI question, last, drawn with the answer held.
  if (show_doi)
    cards[[length(cards) + 1L]] <- .app_verify_card_doi(doi_detection,
      kind = answer("verify_doi"), which = answer("verify_doi_which"))
  # Nothing left to ask: every card was a sheet whose tick is already a decision.
  if (!length(cards)) return(NULL)
  # The class mebr-verify-cards lifts the 300px width limit that Shiny puts on
  # every .shiny-input-container. Otherwise the longer sheet-type checkbox
  # labels wrapped narrower than the card (see the CSS in app_ui.R).
  shiny::div(class = "mt-3 mebr-verify-cards", cards)
}

# The footer with the one "Apply and re-check" button. The button is disabled
# while a re-check is running, while a coordinate decision that can be applied
# with it has not been reviewed yet (the re-check could not pass then), and
# while nothing is actually staged: a box or question is shown, but no box is
# ticked, no question is answered and no coordinate fix is staged. It is also
# disabled while the height box holds something that cannot be applied, or while
# a "Yes" to the campaign question still waits on its shared-day answer. This
# way the button is never active while doing nothing. `sheet_on` is the live
# tick state of each box, so the footer is redrawn as boxes are ticked. The
# footer holds no checkboxes itself, so redrawing it is safe. Returns NULL when
# there is nothing to apply.
#' @noRd
.app_verify_footer <- function(detections, geo_case = "none", geo_confirmed = FALSE,
                               geo_staged = FALSE, sheet_on = logical(0),
                               dup_on = logical(0), height_convert = FALSE,
                               running = FALSE, n_units = 0L,
                               unit_answered = FALSE, unit_unknown = FALSE,
                               n_licences = 0L, licence_answered = FALSE,
                               n_heights = 0L, height_text = "",
                               height_detection = NULL, height_declined = FALSE,
                               n_campaigns = 0L, campaign_answered = FALSE,
                               campaign_declined = FALSE, campaign_half = FALSE,
                               n_dup_series = 0L, dup_series_answered = FALSE,
                               dup_series_declined = FALSE) {
  detections <- if (is.null(detections)) list() else detections
  # The height question is answered when its box holds one number that fits
  # every sensor it covers (.app_height_reading, as the checklist reads it).
  height_rd <- .app_height_reading(height_text, height_detection)
  height_answered <- n_heights > 0L && !is.na(height_rd$value)
  height_bad <- n_heights > 0L && !is.null(height_rd$problem)
  # A re-check is in flight: lock the Apply button so a second click cannot fire
  # (the observer guards this server-side too, but the button should not look
  # clickable), and show the running state where the button was.
  if (isTRUE(running))
    return(shiny::div(class = "mt-3",
      shiny::tags$button(type = "button", class = "btn btn-primary", disabled = NA,
        shiny::tags$span(class = "spinner-border spinner-border-sm me-1",
                         role = "status", `aria-hidden` = "true"),
        "Applied, re-checking…"),
      shiny::span(class = "text-muted small ms-2",
        "Re-running the checks with your changes.")))
  units  <- .app_verify_units(detections)
  n_dups <- .app_verify_dup_count(detections)
  geo_pending <- identical(geo_case, "decimal_restore") &&
    !isTRUE(geo_confirmed) && !isTRUE(geo_staged)
  if (geo_pending)
    return(shiny::div(class = "mt-3",
      shiny::tags$button(type = "button", class = "btn btn-secondary", disabled = NA,
        shiny::icon("rotate-right"), " Apply and re-check"),
      shiny::span(class = "text-muted small ms-2",
        "Review your coordinates above before re-checking.")))
  # The footer is for the answers that are applied together with a re-check:
  # ticked sheet types, duplicate removals and a coordinate fix that has been
  # chosen. It is also for the questions answered with a control other than a
  # tick mark: the radio buttons for units, licences, campaigns and copied
  # series, and the height box. It holds no checkboxes itself, so reading the
  # tick state to enable or disable it never resets a tick.
  n_radio <- n_units + n_licences + n_heights + (n_campaigns > 0L) + (n_dup_series > 0L)
  n_boxes <- length(units) + n_dups + n_radio
  # A copied-series question in which some pair is not answered "Yes, or not
  # sure". Such a question can still be answered "No" and applied.
  dup_series_open <- n_dup_series > 0L && !isTRUE(dup_series_declined)
  # The height question is still open unless it has been answered "I'll add the
  # heights to my file". That answer applies nothing, like "Yes, or not sure" on
  # every copied pair and "No" on the campaign question.
  height_open <- n_heights > 0L && !isTRUE(height_declined)
  if (n_boxes > 0L || isTRUE(geo_staged) || isTRUE(height_convert)) {
    # The submitter has answered "I don't know", so there is nothing to apply
    # and never will be. This prevents a greyed-out Apply button saying "choose
    # the unit above" to a submitter who has already chosen, with no way
    # forward. The message below explains why the process stops here and offers
    # the one build that is still possible.
    if (isTRUE(unit_unknown) && !isTRUE(unit_answered) && !any(sheet_on) &&
        !any(dup_on) && !isTRUE(geo_staged) && !isTRUE(height_convert) &&
        !isTRUE(licence_answered) && !height_answered && !isTRUE(campaign_answered) &&
        !isTRUE(dup_series_answered))
      return(shiny::div(class = "mt-3",
        shiny::div(class = "text-muted", style = "font-size:13px; margin-bottom:8px;",
          # A licence, height, campaign or copied-series question that is still
          # open can be answered and applied first (the Apply button comes back
          # once one is answered), so the report then carries those answers.
          # Saying only "build the report" would hide that.
          if (n_licences > 0L || height_open || (n_campaigns > 0L && !isTRUE(campaign_declined)) ||
              dup_series_open)
            paste("We can't package a submission without the unit. You can still",
                  "answer the other questions above and apply them, or build the",
                  "report and workbook now, then correct the unit in your file and",
                  "upload it again.")
          else
            paste("We can't package a submission without the unit. You can still",
                  "build the report and workbook, then correct the unit in your file",
                  "and upload it again.")),
        shiny::actionButton("unit_review_only", "Build report and workbook",
          icon = shiny::icon("file-lines"), class = "btn-primary"),
        shiny::span(class = "text-muted small ms-2",
          "No submission package.")))
    # "No, leave them as they are" is an answer too, but it changes nothing: the
    # repeated identifiers stay a Critical finding. This prevents a message
    # saying "choose yes" to a submitter who has already answered. The message
    # explains why the process stops here and offers the build that is still
    # possible. It names Raw_data_identifier as the card does, in the singular
    # when the question was about one.
    left <- if (identical(as.integer(n_campaigns), 1L))
      "You chose to leave the Raw_data_identifier as it is"
      else "You chose to leave the Raw_data_identifiers as they are"
    if (isTRUE(campaign_declined) && !isTRUE(unit_answered) && !any(sheet_on) &&
        !any(dup_on) && !isTRUE(geo_staged) && !isTRUE(height_convert) &&
        !isTRUE(licence_answered) && !height_answered && !isTRUE(dup_series_answered))
      return(shiny::div(class = "mt-3",
        shiny::div(class = "text-muted", style = "font-size:13px; margin-bottom:8px;",
          if (n_units > 0L || n_licences > 0L || height_open || dup_series_open)
            paste0(left, paste(". You can still answer",
                  "the other questions above and apply them, or build the report and",
                  "workbook now, then give each campaign its own Raw_data_identifier in your file",
                  "and upload it again."))
          else
            paste0(left, paste(", so there is nothing",
                  "to apply. You can build the report and workbook now, then give each",
                  "campaign its own Raw_data_identifier in your file and upload it again."))),
        shiny::actionButton("unit_review_only", "Build report and workbook",
          icon = shiny::icon("file-lines"), class = "btn-primary"),
        shiny::span(class = "text-muted small ms-2",
          "No submission package.")))
    # "Yes, or not sure" for every pair of the copied-series question, the same
    # way as the campaign card's "No": an answer that applies nothing, so say
    # why it stops here and give the build that is still possible.
    if (isTRUE(dup_series_declined) && !isTRUE(unit_answered) && !any(sheet_on) &&
        !any(dup_on) && !isTRUE(geo_staged) && !isTRUE(height_convert) &&
        !isTRUE(licence_answered) && !height_answered && !isTRUE(campaign_answered))
      return(shiny::div(class = "mt-3",
        shiny::div(class = "text-muted", style = "font-size:13px; margin-bottom:8px;",
          if (n_units > 0L || n_licences > 0L || height_open ||
              (n_campaigns > 0L && !isTRUE(campaign_declined)))
            paste("You chose to correct your file. You can still answer the other questions",
                  "above and apply them, or build the report and workbook now, then correct",
                  "the copied series in your file and upload it again.")
          else
            paste("You chose to correct your file, so there is nothing to apply. You can",
                  "build the report and workbook now, then correct the copied series in your",
                  "file and upload it again.")),
        shiny::actionButton("unit_review_only", "Build report and workbook",
          icon = shiny::icon("file-lines"), class = "btn-primary"),
        shiny::span(class = "text-muted small ms-2",
          "No submission package.")))
    # "I'll add the heights to my file" for the missing-height question works
    # the same way: it applies nothing, so the one build that is still possible
    # is offered. Otherwise the disabled Apply button would ask the submitter to
    # enter the height they have just said they will not enter. The line says
    # what the submitter chose and that there is nothing to apply, or, if other
    # questions are still open, that those can still be answered and applied.
    if (isTRUE(height_declined) && !isTRUE(unit_answered) &&
        !any(sheet_on) &&
        !any(dup_on) && !isTRUE(geo_staged) && !isTRUE(height_convert) &&
        !isTRUE(licence_answered) && !height_answered && !isTRUE(campaign_answered) &&
        !isTRUE(dup_series_answered))
      return(shiny::div(class = "mt-3",
        shiny::div(class = "text-muted", style = "font-size:13px; margin-bottom:8px;",
          .app_height_footer_line(height_detection$n, others = n_boxes > n_heights)),
        shiny::actionButton("unit_review_only", "Build report and workbook",
          icon = shiny::icon("file-lines"), class = "btn-primary"),
        shiny::span(class = "text-muted small ms-2",
          "No submission package.")))
    # Nothing has been answered yet: no box is ticked, no question is answered
    # and no coordinate fix is chosen, so there is nothing to apply. The button
    # is shown disabled, with a hint on what to do.
    if (!any(sheet_on) && !any(dup_on) && !isTRUE(geo_staged) &&
        !isTRUE(height_convert) && !isTRUE(unit_answered) &&
        !isTRUE(licence_answered) && !height_answered && !isTRUE(campaign_answered) &&
        !isTRUE(dup_series_answered))
      return(shiny::div(class = "mt-3",
        shiny::tags$button(type = "button", class = "btn btn-primary", disabled = NA,
          shiny::icon("rotate-right"), " Apply and re-check"),
        shiny::span(class = "text-muted small ms-2",
          # Something typed in the height box that is not a number: say that,
          # not "enter the height", which they believe they have done.
          if (height_bad && n_boxes == n_radio)
            (if (identical(height_rd$kind, "side"))
               "Enter a height that fits all of those sensors to apply it."
             else "Enter the height as one number in centimetres to apply it.")
          # Unit, licence, campaign and copied-series questions are answered
          # with radio buttons and the height with a number, not with a tick
          # mark. A tab that holds only those must not tell the submitter to
          # tick a box that is not there.
          else if (n_radio > 0L && n_boxes == n_radio) {
            kinds <- c(n_units > 0L, n_licences > 0L, n_heights > 0L, n_campaigns > 0L,
                       n_dup_series > 0L)
            sprintf("%s to apply %s.",
                    if (sum(kinds) > 1L) "Answer the questions above"
                    else if (n_units > 0L) "Choose the unit above"
                    else if (n_licences > 0L) "Choose a licence above"
                    else if (n_campaigns > 0L || n_dup_series > 0L) "Answer the question above"
                    else "Answer the question above",
                    if (n_radio > 1L) "your answers" else "your answer")
          } else sprintf("Tick the %s above to confirm and apply the proposed changes.",
                         if (n_boxes > 1L) "boxes" else "box"))))
    # Other answers are ready, but the height box holds something that cannot be
    # applied. This prevents an active Apply button from applying the rest and
    # silently dropping the height (the box is cleared afterwards), which would
    # leave the submitter believing it was recorded. Apply stays disabled until
    # the box is correct or empty, and the message says why.
    if (height_bad)
      return(shiny::div(class = "mt-3",
        shiny::tags$button(type = "button", class = "btn btn-primary", disabled = NA,
          shiny::icon("rotate-right"), " Apply and re-check"),
        shiny::span(class = "text-muted small ms-2",
          "Correct the height above, or clear the box, to apply your answers.")))
    # The same applies to a "Yes" to the campaign question whose shared-day
    # answer is still open. This prevents Apply from applying the rest and
    # silently clearing the "Yes".
    if (isTRUE(campaign_half))
      return(shiny::div(class = "mt-3",
        shiny::tags$button(type = "button", class = "btn btn-primary", disabled = NA,
          shiny::icon("rotate-right"), " Apply and re-check"),
        shiny::span(class = "text-muted small ms-2",
          paste("Choose where the measurements of the shared day go, or answer No, to apply",
                "your answers."))))
    return(shiny::div(class = "mt-3",
      shiny::actionButton("verify_apply", "Apply and re-check",
        icon = shiny::icon("rotate-right"), class = "btn-primary"),
      shiny::span(class = "text-muted small ms-2",
        if (isTRUE(geo_staged) && (any(sheet_on) || any(dup_on)))
          "Applies your ticked changes and the coordinate fix, then re-checks once."
        else if (isTRUE(geo_staged))
          "Applies the coordinate fix, then re-checks once."
        # "Chosen" rather than "ticked": a unit question is answered with a
        # radio, and this same line serves a tab that holds only those.
        else "Applies what you've chosen, then re-checks once.")))
  }
  NULL
}

# A post-build note stating what happened to the coordinates, derived from the
# ADJUSTED flags in the built result, so the submitter has a record of the choice
# and can verify the packaged coordinates without opening the encrypted archive.
#' @noRd
.app_built_with_note <- function(fl) {
  has <- function(code) .app_flag_has(fl, code)
  if (has("GEO_CRS_ADJUSTED"))    "the coordinate system set to WGS84 (EPSG 4326)"
  else if (has("GEO_SWAP_ADJUSTED")) "latitude and longitude swapped"
  else if (has("GEO_DECIMAL_ADJUSTED") && has("GEO_LONGITUDE_ADJUSTED"))
    "a coordinate decimal point recovered and a longitude normalised"
  else if (has("GEO_DECIMAL_ADJUSTED")) "a coordinate decimal point recovered"
  else if (has("GEO_LONGITUDE_ADJUSTED"))
    "a longitude normalised to the standard range"
  else "your coordinates as submitted"
}

# A short "Adjustments" summary for the Locations tab, with one row per kind
# of correction. It is built from the same transformation records that feed the
# ADJUSTED flag. It sits between the Location checks and the map, so the change
# is seen first and not buried in the before/after table under the map. Returns
# NULL when nothing was adjusted.
#' @noRd
.app_geo_adjustments_table <- function(geo_transforms) {
  if (is.null(geo_transforms) || !nrow(geo_transforms)) return(NULL)
  spec <- c(
    repair_coordinates  = "Recovered a misplaced decimal point in a coordinate",
    normalise_longitude = "Wrapped a longitude into the standard -180 to 180 range")
  body <- list()
  for (stage in names(spec)) {
    tx <- geo_transforms[geo_transforms$stage == stage, , drop = FALSE]
    if (!nrow(tx)) next
    na <- tx$n_affected; na[is.na(na)] <- 1L
    n_sites <- sum(pmax(1L, as.integer(na)))
    from <- tx$original[nzchar(tx$original)][1]
    to   <- tx$canonical[nzchar(tx$canonical)][1]
    example <- if (!is.na(from) && !is.na(to))
      sprintf("%s → %s", from, to) else "-"
    body[[length(body) + 1L]] <- shiny::tags$tr(
      shiny::tags$td(unname(spec[[stage]])),
      shiny::tags$td(class = "text-center", n_sites),
      shiny::tags$td(shiny::tags$code(class = "geo-adj-ex", example)))
  }
  if (!length(body)) return(NULL)
  shiny::div(class = "geo-adjustments mt-3",
    shiny::tags$h6(class = "mb-1",
      shiny::icon("wand-magic-sparkles"), " Adjustments we made"),
    # There is no contact line here: this note sits right above the coordinate
    # question, which ends with the shared contact options
    # (.app_question_routes), and the page footer gives the address once the
    # question is settled.
    shiny::helpText(class = "mb-2",
      paste("We corrected these coordinates during cleaning so they fall inside",
            "your declared country. Check them on the map and table below.")),
    shiny::tags$table(class = "table table-sm geo-adj-table mb-0",
      shiny::tags$thead(shiny::tags$tr(
        shiny::tags$th("What we changed"),
        shiny::tags$th(class = "text-center", "Sites"),
        shiny::tags$th("Example (as submitted → as processed)"))),
      shiny::tags$tbody(body)))
}

# The comparison of the coordinates as submitted and as processed, shown when
# cleaning changed them (decimal recovery or longitude wrap). It is display
# only: the change has already been applied and will be exported, and the
# Adjustments summary above says what changed, so this is purely the visual
# check.
#
# A longitude wrap writes the same meridian past +/-180, so the submitted and
# corrected points land in the same place on a web map (Leaflet wraps the
# world), and two maps would look identical. For a wrap-only change the app
# therefore shows one map plus the table of values before and after. It keeps
# the two-map comparison for a decimal repair, which really moves the point
# (from a meaningless location to the recovered degrees).
#' @noRd
.app_geo_change_ui <- function(md_submitted, md_cleaned, transforms) {
  wrap_only <- .app_transforms_wrap_only(transforms)
  intro <- shiny::helpText(class = "mt-2 mb-2",
    if (wrap_only)
      paste("The map and table below show where your submission places these",
            "sites. A longitude past +/-180 lands in the same spot on the map",
            "(the same meridian wrapped around the globe); the table shows the",
            "exact values before and after.")
    else
      paste("Compare what you sent (left) with the values your submission will",
            "carry (right); the table below lists both."))
  # Name the coordinate system on each side (and, for a decimal repair, say so), so
  # the before/after states what changed - a projected metres declaration becomes
  # WGS84 degrees with the decimal restored.
  epsg_of <- function(md) {
    if (is.null(md) || !("EPSG" %in% names(md))) return(NA_integer_)
    suppressWarnings(as.integer(as.character(md$EPSG))[1])
  }
  e_sub <- epsg_of(md_submitted); e_cln <- epsg_of(md_cleaned)
  lbl_sub <- if (!is.na(e_sub)) sprintf("As submitted (EPSG:%d)", e_sub) else "As submitted"
  did_decimal <- is.data.frame(transforms) && "stage" %in% names(transforms) &&
    any(transforms$stage == "repair_coordinates")
  lbl_cln <- paste0(if (!is.na(e_cln)) sprintf("As corrected (EPSG:%d)", e_cln) else "As corrected",
                    if (isTRUE(did_decimal)) ", decimal restored" else "")
  map_area <- if (wrap_only)
      shiny::div(style = "max-width: 820px; margin: 0 auto;",
                 leaflet::leafletOutput("map_read", height = 440))
  else
    shiny::div(class = "geo-compare",
      shiny::div(class = "geo-compare-col",
        shiny::tags$h6(class = "mb-1", lbl_sub),
        shiny::div(class = "geo-map-frame",
                   leaflet::leafletOutput("map_submitted", height = 320))),
      shiny::div(class = "geo-compare-col",
        shiny::tags$h6(class = "mb-1", lbl_cln),
        shiny::div(class = "geo-map-frame",
                   leaflet::leafletOutput("map_read", height = 320))))
  shiny::tagList(
    shiny::tags$h6(class = "mt-4", "Site map"),
    intro, map_area,
    shiny::div(class = "mt-3",
      shiny::tags$h6("Site coordinates"),
      shiny::div(class = "dt-wrap", DT::DTOutput("tbl_change"))))
}

# ---- findings list (grouped by sheet) -------------------------------------
# The findings list, grouped by sheet with native <details> elements (no
# JavaScript). Each finding shows its location, its code and the glossary's
# plain-language meaning, with a nested "How to fix" section taken from the
# glossary's advice.

# What "Adjusted" means, as opposed to a transformation, shown above the
# findings when one is Adjusted. The PDF's "Automatic corrections" section says
# the same (.ADJUSTED_MEANING).
#' @noRd
.app_adjusted_note <- function(fl) {
  if (is.null(fl) || !nrow(fl) || !any(fl$severity %in% "Adjusted")) return(NULL)
  shiny::div(class = "small text-muted mb-2",
    shiny::tags$b("Adjusted: "), .ADJUSTED_MEANING)
}

# The "How to fix your submission" box at the top of the Findings tab. For a
# file with a Critical finding it names the review workbook as the tool that
# shows which cells to change, and spells out the fix loop (build, correct,
# upload again). A rejected file and a file whose Criticals are all questions on
# the Review tab get their own steps. A file with only Major or Minor findings
# gets a short optional pointer instead. Nothing is shown when there is no
# Critical, Major or Minor finding, or when every Critical is a check that was
# not run. `n_height`, `n_campaign` and `n_copies` are how many sensors,
# identifiers and pairs the matching question covers, so a single one is worded
# in the singular.
#' @noRd
.app_findings_howto <- function(fl, verdicts = NULL, answerable = FALSE,
                                n_height = NA_integer_, n_campaign = NA_integer_,
                                n_copies = NA_integer_) {
  if (is.null(fl) || !nrow(fl) || !("severity" %in% names(fl))) return(NULL)
  if (!any(fl$severity %in% c("Critical", "Major", "Minor"), na.rm = TRUE))
    return(NULL)
  # A rejected file is handled first. What blocks it is its structure, which
  # need not be a Critical finding at all (e.g., a timeseries sheet with no
  # column of measurements is rejected with only advisory findings). Going by
  # the severities would tell the submitter of a rejected file that nothing
  # blocks it and that it is fine to build and send. The fix loop further down
  # does not fit either, because the file was not checked in full.
  if (length(verdicts) && identical(.worst_verdict(verdicts), "REJECTED")) {
    return(shiny::div(class = "findings-howto",
      shiny::div(class = "findings-howto-head",
        shiny::icon("wrench"), " How to fix your submission"),
      shiny::tags$ol(class = "mb-0 mt-1",
        shiny::tags$li(paste("Your file could not be processed, so it was not checked",
                             "in full. Start with the problem named at the top of",
                             "the page.")),
        shiny::tags$li(paste("The findings below are what could be checked. More may",
                             "follow once the file can be processed.")),
        shiny::tags$li("Correct your file and upload it again."))))
  }
  # A FAIL where every Critical finding is a question the app asks. `answerable`
  # lists the topics of those questions (from .app_answerable_topics), and TRUE
  # means the unit question alone. The banner sends the submitter to the Review
  # tab to answer it. Otherwise, the fix loop further down would tell them to
  # edit their file over something that is not in their file.
  topics <- if (isTRUE(answerable)) "unit"
            else intersect(c("unit", "licence", "height", "coordinates", "campaigns", "copies"),
                           as.character(answerable))
  if (length(topics) && any(fl$severity == "Critical", na.rm = TRUE)) {
    # A single sensor and a single finding are worded in the singular. Otherwise
    # one Critical finding on one sensor would read "These Critical findings are
    # about the height of some of your sensors", followed by "You can enter its
    # height there".
    one_sensor <- identical(as.integer(n_height), 1L)
    one_crit <- sum(fl$severity == "Critical", na.rm = TRUE) == 1L
    about <- c(unit    = "the unit of some of your values",
               licence = "the licence of your data",
               height  = if (one_sensor) "the height of one of your sensors"
                         else "the height of some of your sensors",
               coordinates = "the decimal separator missing from your coordinates",
               # The full name Raw_data_identifier is used, as on the campaign
               # card.
               campaigns = if (identical(as.integer(n_campaign), 1L))
                             "a Raw_data_identifier that is one logger used in several campaigns"
                           else "Raw_data_identifiers that are each one logger used in several campaigns",
               copies = if (identical(as.integer(n_copies), 1L))
                          "two sensors that have exactly the same measurements"
                        else "pairs of sensors that have exactly the same measurements")[topics]
    about <- if (length(about) > 1L)
      paste(paste(about[-length(about)], collapse = ", "), "and", about[length(about)])
      else unname(about)
    lead <- c(if (length(topics) > 1L) "Answer the questions on the "
              else switch(topics,
                unit    = "Tell us the unit on the ",
                licence = "Choose a licence on the ",
                height  = "Enter the sensor height on the ",
                coordinates = "Confirm the restored coordinates on the ",
                campaigns = "Confirm the campaigns on the ",
                copies  = "Answer the question on the "),
              about)
    # The height question fits only when the sensors all sit at one height, and
    # its card says "if not, add the heights to your file". So for the heights
    # this text does not say that nothing in the file needs to change. The same
    # holds for the copied series: a real copy has to be corrected in the file,
    # and the question is only to be answered for sensors that really recorded
    # those values.
    in_file <- intersect(c("height", "copies"), topics)
    rest <- if (!length(in_file))
      sprintf(" so nothing in your file needs to change for %s.",
              if (one_crit) "it" else "them")
    else {
      other <- c(unit = "the unit", licence = "the licence",
                 coordinates = "the coordinates",
                 campaigns = "the campaigns")[setdiff(topics, in_file)]
      paste0(
        if (length(other))
          sprintf(" Nothing in your file needs to change for %s.",
                  paste(other, collapse = " and ")),
        if ("copies" %in% topics)
          paste(if (identical(as.integer(n_copies), 1L))
                  " If they really recorded these values, you can tell us there;"
                else " If the sensors of a pair really recorded these values, you can tell us there;",
                "if they are copies, correct your file and upload it again."),
        # One sensor with no height has one height to give.
        if (!"height" %in% topics) NULL
        else if (one_sensor)
          " You can enter its height there, or add it to your file and upload it again."
        else paste(" If the sensors with no height all sit at one height, you can enter",
                   "it there; if not, add the heights to your file and upload it again."))
    }
    return(shiny::div(class = "findings-howto",
      shiny::div(class = "findings-howto-head",
        shiny::icon("wrench"), " How to fix your submission"),
      shiny::tags$ol(class = "mb-0 mt-1",
        shiny::tags$li(lead[1], .app_tab_link("Review tab", "Verify"),
          sprintf(". %s about %s%s",
                  if (one_crit) "This Critical finding is" else "These Critical findings are",
                  lead[2], if (length(in_file)) "." else ","),
          rest),
        shiny::tags$li(if (length(topics) > 1L)
          "Your submission is then checked again with your answers."
          else "Your submission is then checked again with your answer."))))
  }
  # A FAIL where every Critical finding says that a check was not run on the
  # whole file (.app_criticals_all_not_run, the same rule the banner uses) gets
  # no strip. The strip's three steps (build the workbook, correct the cells,
  # upload again) do not fit when nothing in the file is known to be wrong, and
  # the banner says what to do. With any other Critical finding beside them, the
  # strip stays.
  if (.app_criticals_all_not_run(fl)) return(NULL)
  # A FAIL (a Critical blocks) gets the imperative fix loop. A PASS with only
  # advisory Major/Minor notes gets a soft, optional pointer instead - nothing
  # blocks, but the same tools are there if the submitter wants to look.
  if (any(fl$severity == "Critical", na.rm = TRUE)) {
    return(shiny::div(class = "findings-howto",
      shiny::div(class = "findings-howto-head",
        shiny::icon("wrench"), " How to fix your submission"),
      shiny::tags$ol(class = "mb-0 mt-1",
        shiny::tags$li(paste("Build and download the report and workbook with the",
                             "button at the top of this page.")),
        # Step 2 points to the Timeseries findings tab for the plots of the
        # timeseries findings.
        shiny::tags$li(paste("The review workbook highlights the exact cells to",
                             "correct in your metadata and people sheets. Time-series",
                             "findings are described in the report and in the list",
                             "below, and their plots are on the Timeseries findings tab",
                             "(the workbook does not carry the time-series rows).")),
        shiny::tags$li("Correct your file and upload it again."))))
  }
  shiny::div(class = "findings-howto findings-howto-soft",
    shiny::icon("circle-info"), " ",
    shiny::tags$b("Worth a look, but nothing here blocks your submission."),
    paste(" Take a moment to review the advisory findings below. The report and",
          "workbook cover them too. If they all look right, you're good to build",
          "and send."))
}

# The schema that comes with the package, parsed once and cached for the
# session, so a SCHEMA_LEVELS_VIOLATION finding can show its column's allowed
# values without parsing the workbook again for every row. NA marks a failed
# parse, so the app does not retry it at every render. The rule overrides that a
# run applies in code are applied here too, so the allowed values shown agree
# with what a run validates against.
.app_schema_cache <- new.env(parent = emptyenv())
#' @noRd
.app_schema <- function() {
  if (is.null(.app_schema_cache$schema)) {
    path <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
    .app_schema_cache$schema <- tryCatch(
      .apply_schema_overrides(parse_schema(path)), error = function(e) NA)
  }
  s <- .app_schema_cache$schema
  if (identical(s, NA)) NULL else s
}

# The allowed (canonical) values for a schema column, or NULL when the column has no
# LEVELS rule. Keyed the same way the schema is: canonical sheet, normalised column.
#' @noRd
.app_allowed_values <- function(sheet, column) {
  if (is.null(sheet) || is.null(column) || is.na(column) || !nzchar(column))
    return(NULL)
  sch <- .app_schema()
  if (is.null(sch) || is.null(sch$rules)) return(NULL)
  rule <- sch$rules[[.canonical_sheet_name(sheet)]][[normalise_colname(column)]]
  if (is.null(rule$values) || !length(rule$values)) return(NULL)
  as.character(rule$values)
}

# The offending values behind a levels finding, looked up in the worker-computed
# levels_info by (sheet, canonical column). NULL when none / not available.
#' @noRd
.app_levels_offenders <- function(levels_info, sheet, column) {
  if (is.null(levels_info) || !is.data.frame(levels_info) || !nrow(levels_info) ||
      is.null(column) || is.na(column)) return(NULL)
  hit <- levels_info[levels_info$sheet == sheet &
    normalise_colname(levels_info$column) == normalise_colname(column), , drop = FALSE]
  if (!nrow(hit) || is.na(hit$submitted[1]) || !nzchar(hit$submitted[1])) return(NULL)
  trimws(strsplit(hit$submitted[1], ",", fixed = TRUE)[[1]])
}

# The "Allowed values" section of a SCHEMA_LEVELS_VIOLATION finding. It lists
# what the submitter entered that is not allowed (`offenders`, from the worker)
# and the full list of allowed values from the packaged schema, capped so that a
# long list such as the country codes stays readable. NULL when neither is
# available.
#' @noRd
.app_levels_expander <- function(sheet, column, offenders = NULL, max_allowed = 40L,
                                 open = FALSE) {
  allowed <- .app_allowed_values(sheet, column)
  if ((is.null(allowed) || !length(allowed)) && !length(offenders)) return(NULL)
  submitted_ui <- if (length(offenders))
    shiny::div(shiny::tags$b("You submitted: "),
      paste(sprintf("‘%s’", offenders), collapse = ", "))
  allowed_ui <- if (!is.null(allowed) && length(allowed)) {
    shown <- utils::head(allowed, max_allowed)
    txt <- paste(shown, collapse = ", ")
    if (length(allowed) > max_allowed)
      txt <- sprintf("%s, … (%d allowed in total)", txt, length(allowed))
    shiny::div(class = if (length(offenders)) "mt-2" else NULL,
      shiny::div(shiny::tags$b("Allowed: ")), shiny::div(class = "mt-1", txt))
  }
  # `open`: the card shown inside the Your file tab has the list open, since the line
  # under "What we found" sends the reader to it ("They are listed under How to fix").
  shiny::tags$details(class = "fixx",
    open = if (isTRUE(open)) NA,
    shiny::tags$summary("Allowed values"),
    shiny::div(class = "fixx-body", submitted_ui, allowed_ui))
}

# The "What we found" details of one finding, taken from `flag_context`, a table
# the worker computes. Rows are matched by sheet and code, because the examples
# are recorded per code and not per aggregated column. Returns list(n, examples,
# note), or NULL when there are none.
#' @noRd
.app_flag_context <- function(flag_context, sheet, code) {
  if (is.null(flag_context) || !is.data.frame(flag_context) || !nrow(flag_context) ||
      is.null(code) || is.na(code) || !nzchar(code)) return(NULL)
  # The finding's sheet (from _FLAGS.csv) is canonical (e.g. METADATA); the context's
  # sheet is the raw sheet name (Metadata). Match on the canonical form of both.
  csn <- function(x) vapply(x, .canonical_sheet_name, character(1), USE.NAMES = FALSE)
  hit <- flag_context[flag_context$code == code &
                        csn(flag_context$sheet) == .canonical_sheet_name(sheet), ,
                      drop = FALSE]
  if (!nrow(hit) || is.na(hit$examples[1]) || !nzchar(hit$examples[1])) return(NULL)
  note <- if ("note" %in% names(hit)) hit$note[1] else NA_character_
  list(n = hit$n[1],
       examples = strsplit(hit$examples[1], .CTX_SEP, fixed = TRUE)[[1]],
       note = if (is.na(note) || !nzchar(note)) NULL else note)
}

# A "What we found" disclosure for a finding whose validator recorded per-row detail
# (the offending unit + observed value range, the invalid email). Shows a few
# examples, and how many more when the validator found more than are shown. NULL when
# there is no context for this finding.
#' @noRd
.app_context_expander <- function(context) {
  if (is.null(context) || !length(context$examples)) return(NULL)
  items <- lapply(context$examples, function(e) shiny::tags$li(e))
  more <- if (!is.null(context$n) && context$n > length(context$examples))
    shiny::div(class = "text-muted mt-1",
      sprintf("…and %d more.", context$n - length(context$examples)))
  # A long list (every identifier without readings, say) scrolls in its own box
  # rather than pushing the other findings far down.
  list_ui <- shiny::tags$ul(class = "mb-0", style = "padding-left:18px;", items)
  if (length(items) > 12L)
    list_ui <- shiny::div(style = "overflow:auto; max-height:260px;", list_ui)
  shiny::tags$details(class = "fixx",
    shiny::tags$summary(if (!is.null(context$n) && context$n > 1L)
                          sprintf("What we found (%d)", as.integer(context$n)) else "What we found"),
    shiny::div(class = "fixx-body",
      # What the list's numbers mean, said once above it (row numbers).
      if (!is.null(context$note)) shiny::div(class = "text-muted mb-1", context$note),
      list_ui, more))
}

# The findings whose card shows only their own text at the listed severities: no
# general line above it and no glossary example under "How to fix". The glossary
# tables keep the general lines. The reasons are:
# - Major TS_DUPLICATE_SERIES lists the pairs the submitter confirmed are not
#   copies, so the general line and the example would repeat the copy suspicion
#   as if it were unanswered.
# - Critical TS_DUPLICATE_SERIES and Major TS_DUPLICATE_TIMEFRAME: the general
#   paragraph and the finding's opening said nearly the same thing one above the
#   other, which readers took for two findings or a mistake.
# - The two findings that say a check was not run
#   (TS_DUPLICATE_TIMEFRAME_NOT_RUN and CHECK_NOT_RUN): the general line and the
#   finding's first sentences say the same thing, one above the other.
.APP_CARD_OWN_TEXT_ONLY <- list(TS_DUPLICATE_SERIES = c("CRITICAL", "MAJOR"),
                                TS_DUPLICATE_TIMEFRAME = "MAJOR",
                                TS_DUPLICATE_TIMEFRAME_NOT_RUN = "CRITICAL",
                                CHECK_NOT_RUN = "CRITICAL")

# The findings whose card shows the finding's own sentence, the part of its
# detail before the " Fix: " tail, in place of the glossary's general line, in
# addition to those of .OWN_SENTENCE_FLAGS (GEO_SPATIAL_OUTLIER). The species
# finding names the sheet that is empty and the answer in Metadata ("... answers
# YES to SPECIES_COMPOSITION, but the 'Vegetation data' sheet, which holds ...,
# has no records ..."), which the general line cannot. Its general line stays in
# the glossary, and the card's "How to fix" stays as it is.
.APP_CARD_OWN_SENTENCE <- c("CROSSREF_SPECIES_DATA_DECLARED_MISSING")

# The sentence a finding's card shows in place of the general line, or NULL for
# the general line itself: the finding's own for the codes of .OWN_SENTENCE_FLAGS
# and .APP_CARD_OWN_SENTENCE, when its detail gives one.
#' @noRd
.app_card_sentence <- function(code, detail) {
  s <- .own_sentence(code, detail)
  if (!is.null(s)) return(s)
  if (!length(code) || is.na(code[1L]) || !(code[1L] %in% .APP_CARD_OWN_SENTENCE))
    return(NULL)
  if (!length(detail) || is.na(detail[1L])) return(NULL)
  x <- .flag_detail_issue(detail[1L])
  if (nzchar(x)) x else NULL
}

# The glossary's meaning and advice for a flag code, with a fallback for a code
# that has no glossary entry. Where the glossary gives a different meaning for
# each severity (e.g., SCHEMA_EMPTY_COLUMN), the one for the finding's severity
# is used. A finding whose card shows its own text alone
# (.APP_CARD_OWN_TEXT_ONLY) gets no meaning and no example.
#' @noRd
.flag_glossary_entry <- function(code, column = NULL, severity = NULL) {
  ex <- if (is.character(code) && code %in% names(.FLAG_EXAMPLES))
    .FLAG_EXAMPLES[[code]] else NULL
  g <- if (is.character(code) && nzchar(code)) .FLAG_GLOSSARY[[code]] else NULL
  if (is.null(g)) return(list(
    description = "There is a finding in this column.",
    suggestion  = paste("See the report and the review workbook for the details",
                        "behind this finding."),
    example = ex))
  # A column whose values need more than the generic advice says so here too,
  # from the same table the flag's own suggestion uses. The advice is the one
  # for the finding's severity where the glossary gives one per severity
  # (SCHEMA_EMPTY_COLUMN).
  sugg <- .glossary_suggestion(code, severity) %||% ""
  extra <- .column_value_advice(column)
  if (nzchar(extra)) sugg <- .with_column_advice(sugg, extra)
  own_only <- length(code) == 1L && length(severity) == 1L && !is.na(severity) &&
    toupper(trimws(as.character(severity))) %in% .APP_CARD_OWN_TEXT_ONLY[[code]]
  if (isTRUE(own_only)) return(list(description = "", suggestion = sugg, example = NULL))
  list(description = .glossary_description(code, severity) %||% "",
       suggestion = sugg, example = ex)
}

# Severity count pills for a group header.
#' @noRd
.flag_count_chips <- function(sub) {
  kinds <- c(Critical = "crit", Major = "major", Minor = "minor", Adjusted = "adjusted")
  chips <- lapply(.APP_SEVERITY_LEVELS, function(lv) {
    n <- sum(sub$severity == lv, na.rm = TRUE)
    if (n > 0) shiny::span(class = paste0("mini ", kinds[[lv]]),
                           sprintf("%d %s", n, lv))
  })
  shiny::span(class = "fgroup-counts", chips)
}

# One flag row (.flag_row, further down): severity pill + location + code +
# meaning + a "How to fix" disclosure (only when there is advice to show).
#' @noRd
#' Trim the " Fix: ..." tail a validator appends to its detail string. The
#' glossary's own suggestion already fills the "How to fix" block, so repeating
#' it inside the finding reads as the same advice twice.
#' @noRd
.flag_detail_issue <- function(detail) {
  if (is.null(detail) || is.na(detail) || !nzchar(detail)) return("")
  trimws(sub("\\s+Fix:\\s.*$", "", detail))
}

# The sheets a TS_TIME_MISSING finding is about, read from its detail ("...
# without a Time column: <sheet>, <sheet>. ..."). The finding is one per dataset,
# on the timeseries section rather than on a sheet, so the detail is the only
# place the names are. character(0) when they cannot be read from it.
#' @noRd
.app_time_missing_sheets <- function(detail) {
  if (is.null(detail) || !length(detail) || is.na(detail[1])) return(character(0))
  m <- regmatches(detail[1], regexec("without a Time column: (.+?)[.]( |$)",
                                     detail[1], ignore.case = TRUE, perl = TRUE))[[1]]
  if (length(m) < 2L || !nzchar(trimws(m[2]))) return(character(0))
  trimws(strsplit(m[2], ", ", fixed = TRUE)[[1]])
}

# The line a finding's row shows under its meaning, or NULL for none. A finding
# gets one in these cases:
# - TS_TIME_MISSING's advice is to add a Time column "to the named sheet(s)",
#   and its glossary text, which is the same for every file, cannot name them.
#   So the row names them. When the names cannot be read, it shows the detail as
#   written, so the advice does not point at a name nobody was given.
# - Findings that would otherwise be twins (same column, same code) carry their
#   own detail, so they can be told apart.
# - TEMPLATE_EXAMPLE_ROWS_REMOVED says which sheet lost how many of the
#   template's example rows, and which, e.g., "3 rows on the Vegetation data
#   sheet are the submission template's own example rows (Plot3, ...); they were
#   left out." The glossary text cannot say this, so the row always shows it.
# - The codes of .APP_DETAIL_CODES, among them the repeated and unmatched
#   identifier findings, TS_VALUE_CONFLICT and TS_DUPLICATE_SERIES, say which
#   identifiers, rows or values are involved, and the likely reason. The general
#   text alone does not say where to look.
#' @noRd
.app_finding_detail <- function(code, detail, twin = FALSE) {
  # TS_EMPTY_ROWS_REMOVED likewise says how many rows on which sheet were left out.
  # TS_HEADERLESS_TEXT_COLUMNS_REMOVED says how many columns on which sheet.
  if (isTRUE(code %in% c("TEMPLATE_EXAMPLE_ROWS_REMOVED", "TS_EMPTY_ROWS_REMOVED",
                         "TS_HEADERLESS_TEXT_COLUMNS_REMOVED"))) twin <- TRUE
  if (isTRUE(code %in% .APP_DETAIL_CODES)) twin <- TRUE
  # A sentence the general text, shown just above it, already says.
  if (identical(code, "TS_VALUE_CONFLICT") && length(detail) && !is.na(detail[1]))
    detail <- sub("^A sensor can only record one value at a given moment, [^.]*[.][[:space:]]*", "",
                  detail)
  # The card gives the glossary's general line above, so only the lines for this
  # file are left (SENSOR_SHIELDING_TYPE_ADJUSTED: one per kind of rewrite;
  # SCHEMA_ALIAS_ADJUSTED: the value, or a bullet for each; SCHEMA_ORCID_ADJUSTED:
  # how many ORCIDs).
  if (isTRUE(code %in% c("SENSOR_SHIELDING_TYPE_ADJUSTED", "SCHEMA_ALIAS_ADJUSTED",
                         "SCHEMA_ORCID_ADJUSTED")) &&
      length(detail) && !is.na(detail[1])) {
    general <- .FLAG_GLOSSARY[[code]]$description
    if (startsWith(detail[1], general))
      detail <- sub("^[[:space:]]+", "", substring(detail[1], nchar(general) + 1L))
  }
  # CROSSREF_DUPLICATE_KEY keeps both sentences of its opening, although the
  # general text above it says much the same. The texts of the findings built
  # with .advice_lines() (own_advice.R) are shown as they are.
  if (identical(code, "TS_TIME_MISSING")) {
    sheets <- .app_time_missing_sheets(detail)
    if (length(sheets))
      return(sprintf("%s without a Time column: %s",
                     if (length(sheets) == 1L) "Sheet" else "Sheets",
                     paste(sheets, collapse = ", ")))
    twin <- TRUE
  }
  if (isTRUE(twin)) .flag_detail_issue(detail) else NULL
}

# The advice the check wrote for this file (.OWN_FIX_FLAGS), taken from the "
# Fix: ..." tail that the error table adds to the finding's detail. It returns
# one element per line (one per case found), or NULL for any other finding or
# when there is no tail.
#' @noRd
.app_finding_fix <- function(code, detail) {
  if (!isTRUE(.is_own_fix(code)[1])) return(NULL)
  f <- .split_own_fix(detail)$fix
  if (is.null(f) || is.na(f) || !nzchar(trimws(f))) return(NULL)
  l <- trimws(strsplit(f, "\n", fixed = TRUE)[[1]])
  l[nzchar(l)]
}

# The "How to fix" text of GEO_CRS_ADJUSTED with the EPSG code declared in the
# submitted file. build_error_table() writes the code into the " Fix: ..." tail
# of the finding's detail (.crs_adjusted_fix) and this function reads it back
# for the card. It returns NULL for any other finding, or when the tail names no
# EPSG code (the card then keeps the glossary's general text, where three dots
# stand for the code).
#' @noRd
.app_crs_adjusted_fix <- function(code, detail) {
  if (!identical(as.character(code)[1], "GEO_CRS_ADJUSTED")) return(NULL)
  if (is.null(detail) || !length(detail) || is.na(detail[1])) return(NULL)
  f <- .split_own_fix(detail)$fix
  if (is.null(f) || is.na(f) || !grepl("EPSG:[0-9]+", f)) return(NULL)
  trimws(f)
}

.APP_DETAIL_CODES <- c("CROSSREF_DUPLICATE_KEY", "CROSSREF_RDI_NOT_IN_METADATA",
                       "CROSSREF_RDI_NOT_IN_TIMESERIES", "CROSSREF_RDI_MULTISENSOR_UNRESOLVED",
                       "TS_VALUE_CONFLICT", "TS_TIME_NOT_DISTINCT", "TS_DUPLICATE_SERIES",
                       "TS_DUPLICATE_TIMEFRAME", "TS_DUPLICATE_TIMEFRAME_NOT_RUN", "CHECK_NOT_RUN",
                       # Their own line under the general one: how many sensors and which
                       # rows (SENSOR_LENGTH_UNDETERMINED), or what was written as what
                       # (SENSOR_SHIELDING_TYPE_ADJUSTED, SCHEMA_ALIAS_ADJUSTED). How
                       # many ORCIDs got their hyphens (SCHEMA_ORCID_ADJUSTED).
                       "SENSOR_LENGTH_UNDETERMINED", "SENSOR_SHIELDING_TYPE_ADJUSTED",
                       "SCHEMA_ALIAS_ADJUSTED", "SCHEMA_ORCID_ADJUSTED")

# A finding's text as the card shows it. Where the text has line breaks (e.g.,
# an opening, group headings, "• " bullets and numbered advice lines), each line
# becomes its own block, so the browser does not run them together. A bullet or
# numbered line wraps under its own text rather than under its marker. Text
# without a line break is not split.
#' @noRd
.app_text_lines <- function(text, class = "fline") {
  if (!is.character(text) || length(text) != 1L || is.na(text) ||
      !grepl("\n", text, fixed = TRUE))
    return(.app_link_template_text(text))
  l <- sub("[[:space:]]+$", "", strsplit(text, "\n", fixed = TRUE)[[1]])
  l <- l[nzchar(trimws(l))]
  shiny::tagList(lapply(l, function(x) {
    # The lines of a pair's timeframes ("First timeframe: ...") are indented under
    # their pair's bullet in the card, the PDF and the workbook keep plain lines.
    kind <- if (startsWith(x, .BULLET)) " fline-b"
            else if (grepl("^[0-9]+[.] ", x)) " fline-n"
            else if (grepl("^(First|Second|Third) timeframe: ", x)) " fline-sub" else ""
    shiny::div(class = paste0(class, kind), .app_link_template_text(x))
  }))
}

.flag_row <- function(sheet, column, severity, code, offenders = NULL,
                      context = NULL, detail = NULL, fix = NULL, sentence = NULL,
                      rows_link = NULL, ts_link = NULL, fix_open = FALSE,
                      suggestion = NULL) {
  kinds <- c(Critical = "crit", Major = "major", Minor = "minor", Adjusted = "adjusted")
  kind  <- kinds[[severity]] %||% "minor"
  g <- .flag_glossary_entry(code, column, severity)
  # The finding's own sentence in place of the general line (.app_card_sentence:
  # GEO_SPATIAL_OUTLIER, one site or several, and
  # CROSSREF_SPECIES_DATA_DECLARED_MISSING).
  if (length(sentence)) g$description <- sentence
  # The general advice with this file's facts put in (.app_crs_adjusted_fix: the EPSG
  # number), the example staying.
  if (length(suggestion)) g$suggestion <- suggestion
  # Advice the check wrote for this file (.app_finding_fix), one line per case,
  # in place of the general advice.
  if (length(fix)) g$suggestion <- paste(fix, collapse = "\n")
  # For a levels violation, surface the offending + allowed values right on the row.
  levels_ui <- if (is.character(code) && identical(code, "SCHEMA_LEVELS_VIOLATION"))
    .app_levels_expander(sheet, column, offenders, open = fix_open) else NULL
  # For a flag the validator recorded per-row detail on, surface what we found.
  context_ui <- .app_context_expander(context)
  is_geo <- is.character(code) && length(code) == 1L && grepl("^GEO_", code)
  where <- shiny::tagList(shiny::tags$b(sheet),
    # The column name has its own class (fcol, darker and bold; see .flagx-where
    # .fcol), so it stands out from the grey line around it.
    if (!is.null(column) && !is.na(column) && nzchar(column))
      shiny::span(" \u00b7 ", shiny::span(class = "fcol", column)),
    if (is.character(code) && nzchar(code)) shiny::span(class = "fcode", code),
    # A geolocation flag lives on METADATA but is really about the map, so point
    # the reader at the Geolocation tab where it is shown in full.
    if (isTRUE(is_geo)) shiny::span(class = "fgeo-ptr",
      shiny::icon("location-dot"), " see the ", .geo_tab_link()))
  shiny::div(class = "flagx",
    shiny::div(class = "flagx-top",
      shiny::span(class = paste0("sev ", kind), shiny::span(class = "dot"), severity),
      shiny::div(class = "flagx-main",
        shiny::div(class = "flagx-where", where),
        # No general line for a finding whose card shows its own text alone
        # (.APP_CARD_OWN_TEXT_ONLY).
        if (nzchar(g$description))
          shiny::div(class = "flagx-issue", .app_link_template_text(g$description)),
        # The glossary text is the same for every finding with a given code, so
        # when a code is raised more than once on the same column the findings
        # would look identical. In that case the caller passes each finding's
        # own detail.
        if (!is.null(detail) && nzchar(detail))
          shiny::div(class = "flagx-detail", .app_text_lines(detail)))),
    levels_ui,
    context_ui,
    # `fix_open`: the card shown inside the Your file tab (R/app_your_file.R) has its
    # advice open, since the reader asked for it with "How to fix" there.
    if (nzchar(g$suggestion)) shiny::tags$details(class = "fixx",
      open = if (isTRUE(fix_open)) NA,
      shiny::tags$summary("How to fix"),
      shiny::div(class = "fixx-body",
        .app_text_lines(g$suggestion, class = "fixx-line"),
        # The file's own advice brings its own examples.
        if (!length(fix) && !is.null(g$example) && nzchar(g$example))
          shiny::div(class = "fixx-example",
            shiny::tags$b("Example: "), .app_link_template_text(g$example)))),
    # When the finding has rows in the file, the link to them on the "Your file"
    # tab, beside "How to fix" (R/app_your_file.R). NULL otherwise.
    rows_link,
    # And when the check drew a plot for it, the link to the plot on the Timeseries
    # findings tab, beside that one (.app_ts_card_link). NULL otherwise.
    ts_link)
}

# The message shown when there are no findings, adapted to the run state. A
# plain "No findings" reads as "all clear", which is wrong while a check is
# still running (the findings have not been computed yet) and for a submission
# that was rejected before it could be checked in full. Only a finished,
# non-rejected result with no findings is genuinely clean.
#' @noRd
.app_findings_empty_message <- function(proc, verdicts) {
  if (!is.null(proc))
    "Checking your submission. Findings will appear here when it finishes."
  else if (!length(verdicts))
    "Check your submission to see the findings."
  else if (identical(.worst_verdict(verdicts), "REJECTED"))
    paste("This submission could not be processed, so it was not checked in full.",
          "Start with the problem named at the top of the page; the report has",
          "the details.")
  else
    "No findings for this submission. Nothing needs fixing."
}

# Which findings of one section would otherwise be twins: same column, same code,
# more than one row. Only those carry their own detail, so a section with one
# finding per code stays as terse as it is today. `sub` is the section's findings.
#' @noRd
.flag_twins <- function(sub) {
  twin_key <- paste(sub$column, sub$flag_code, sep = "")
  twin_key %in% twin_key[duplicated(twin_key)]
}

# One card of the Findings tab: finding `i` of the section `sub`, built from
# everything the app knows about it (the accepted values, what we found, the
# advice written for the file). The Findings tab and the Your file tab's "How to
# fix" both make it here, so the two say the same.
#' @noRd
.flag_card <- function(sub, i, twin = FALSE, levels_info = NULL, flag_context = NULL,
                       rows_link = NULL, ts_link = NULL, fix_open = FALSE) {
  detail <- if ("detail" %in% names(sub)) sub$detail[i] else NA_character_
  .flag_row(sub$sheet[i], sub$column[i], sub$severity[i], sub$flag_code[i],
            offenders = if (identical(sub$flag_code[i], "SCHEMA_LEVELS_VIOLATION"))
              .app_levels_offenders(levels_info, sub$sheet[i], sub$column[i])
              else NULL,
            context = .app_flag_context(flag_context, sub$sheet[i], sub$flag_code[i]),
            detail = .app_finding_detail(sub$flag_code[i], detail, twin = isTRUE(twin)),
            fix = .app_finding_fix(sub$flag_code[i], detail),
            sentence = .app_card_sentence(sub$flag_code[i], detail),
            rows_link = rows_link, ts_link = ts_link, fix_open = fix_open,
            suggestion = .app_crs_adjusted_fix(sub$flag_code[i], detail))
}

# The findings list, grouped by sheet with native <details> elements, all
# collapsed by default. The sheet headers, each showing its counts per severity,
# give the overview: the reader sees which sheet holds what, then opens one to
# read its findings and their "How to fix". Sheets are ordered with the worst
# severity first (.APP_TABLE_ORDER, so Critical then Adjusted lead). Geolocation
# findings are listed under METADATA and each row points to the Locations tab.
#' @noRd
.render_flags_accordion <- function(fl, levels_info = NULL, flag_context = NULL,
                                    your_file = NULL, ts_plots = NULL) {
  if (is.null(fl) || !nrow(fl) || !("severity" %in% names(fl))) {
    return(shiny::helpText("No findings for this submission."))
  }
  if (!("sheet" %in% names(fl)))     fl$sheet <- "Findings"
  if (!("column" %in% names(fl)))    fl$column <- NA_character_
  if (!("flag_code" %in% names(fl))) fl$flag_code <- ""
  sev_rank <- match(fl$severity, .APP_TABLE_ORDER)
  sheets <- unique(fl$sheet)
  worst  <- vapply(sheets, function(s) min(sev_rank[fl$sheet == s], na.rm = TRUE),
                   numeric(1))
  sheets <- sheets[order(worst, sheets)]
  groups <- lapply(sheets, function(s) {
    sub  <- .sort_by_severity(fl[fl$sheet == s, , drop = FALSE])
    is_twin <- .flag_twins(sub)
    rows <- lapply(seq_len(nrow(sub)), function(i)
      .flag_card(sub, i, is_twin[i], levels_info, flag_context,
                 rows_link = .yf_card_link(your_file, sub$sheet[i], sub$flag_code[i],
                                           sub$column[i], sub$severity[i]),
                 # `ts_plots`: the plots on the Timeseries findings tab (.app_ts_plot_index).
                 ts_link = .app_ts_card_link(ts_plots, sub$flag_code[i], sub$severity[i])))
    # No `open` attribute: every section starts collapsed, so the headers alone
    # give the overview and no flag hides in an auto-opened section. A section
    # holding a Major finding is marked, so the banner's "Show me the Major
    # findings" can open those sections in the browser (app_ui).
    shiny::tags$details(class = "fgroup",
      `data-major` = if (any(toupper(trimws(as.character(sub$severity))) == "MAJOR",
                             na.rm = TRUE)) "true",
      shiny::tags$summary(class = "fgroup-head",
        shiny::span(class = "fgroup-name", s), .flag_count_chips(sub)),
      shiny::div(class = "fgroup-body", rows))
  })
  shiny::div(class = "flags-accordion", groups)
}

# One gallery figure: the image (click-to-enlarge via the lightbox) + a caption.
# NULL when the file cannot be embedded, so callers can drop it.
#' @noRd
.app_figure_item <- function(path, label) {
  uri <- .app_img_datauri(path)
  if (is.na(uri)) return(NULL)
  shiny::tags$figure(class = "text-center m-0",
    shiny::img(src = uri, alt = label, class = "app-figure",
               title = "Enlarge", tabindex = "0", role = "button",
               style = "max-width:100%;max-height:320px;height:auto;object-fit:contain;"),
    shiny::tags$figcaption(class = "text-muted small", label))
}

# Humanise an overview-timeseries filename ("ts_01_soil-temperature_tms-4_t1.png")
# into a caption ("Soil temperature - Tms 4 - T1"). The engine builds the name as
# ts_<NN>_<measurement>_<logger>_<sensor-code> where each slug part uses "-"
# internally and "_" as the separator, so we drop the ts_NN_ prefix, split the
# rest on "_", and sentence-case each part.
#' @noRd
.app_ts_overview_caption <- function(basename_png) {
  stem <- sub("[.]png$", "", basename_png)
  stem <- sub("^ts_[0-9]+_", "", stem)
  parts <- strsplit(stem, "_", fixed = TRUE)[[1]]
  parts <- parts[nzchar(parts)]
  if (!length(parts)) return("Time series")
  human <- vapply(parts, function(s) {
    s <- gsub("-", " ", s, fixed = TRUE)
    if (nzchar(s)) paste0(toupper(substr(s, 1L, 1L)), substr(s, 2L, nchar(s))) else s
  }, character(1), USE.NAMES = FALSE)
  paste(human, collapse = " - ")
}

# The run's overview panels (biome distribution, sensor variables, heights) and
# the whole-dataset timeseries plots (one per measurement/logger/sensor combo),
# each embedded as a data: URI. The site map is a separate interactive leaflet,
# and the flagged-sensor plots live in their own tab. NULL when absent.
#' @noRd
.app_figure_gallery <- function(figures_dir) {
  if (is.null(figures_dir) || is.na(figures_dir) || !dir.exists(figures_dir)) {
    return(NULL)
  }
  cap  <- c(biomes.png = "Biome distribution", type.png = "Sensor variables",
            height.png = "Sensor heights")
  pngs <- list.files(figures_dir, pattern = "[.]png$", full.names = TRUE)
  panels <- pngs[basename(pngs) %in% names(cap)]
  panels <- panels[order(match(basename(panels), names(cap)))]
  ts     <- sort(pngs[grepl("^ts_[0-9]+_", basename(pngs))])
  labels <- c(cap[basename(panels)],
              vapply(basename(ts), .app_ts_overview_caption, character(1),
                     USE.NAMES = FALSE))
  paths  <- c(panels, ts)
  if (!length(paths)) return(NULL)
  items <- Map(function(p, l) .app_figure_item(p, l), paths, labels)
  do.call(bslib::layout_column_wrap, c(list(width = "360px"), unname(items)))
}

# The flagged-sensor timeseries plots the review workbook persists (one PNG per
# flagged RDI + sensor). A sidecar _manifest.csv (file, rdi, sensor, height) lets
# us label each with its identifier and placement; without it we fall back to the
# filename. NULL when the folder is absent or holds no plots.
#' @noRd
.app_flagged_ts_gallery <- function(dir) {
  if (is.null(dir) || is.na(dir) || !dir.exists(dir)) return(NULL)
  pngs <- sort(list.files(dir, pattern = "[.]png$", full.names = TRUE))
  if (!length(pngs)) return(NULL)
  man <- tryCatch({
    mf <- file.path(dir, "_manifest.csv")
    # colClasses = "character" prevents a sensor column that is all "T" (e.g.,
    # the temperature channel of a TMS-4 logger) from being read as the logical
    # TRUE, which would make the caption say "RDI ... - TRUE".
    if (file.exists(mf)) utils::read.csv(mf, stringsAsFactors = FALSE,
                                         check.names = FALSE,
                                         colClasses = "character") else NULL
  }, error = function(e) NULL)
  # In a long-format submission every series is its own RDI and the values sit
  # in one generic column (e.g. "clim_ts_values"), so naming that column adds
  # nothing - the RDI already identifies the sensor. In wide format the sensor
  # column (T1/T2/T3) is the real discriminator and is kept.
  generic_value_col <- function(s) {
    tolower(trimws(as.character(s))) %in%
      c("clim_ts_values", "climate_ts_values", "ts_values", "ts_value",
        "cts_values", "value", "values", "measurement_value")
  }
  label_for <- function(p) {
    b <- basename(p)
    if (!is.null(man) && !is.null(man$file) && b %in% man$file) {
      r <- man[man$file == b, , drop = FALSE][1, ]
      h <- suppressWarnings(as.numeric(r$height))
      place <- if (!is.na(h)) {
        band <- if (h > 0) "air" else if (h == 0) "surface" else "buried"
        sprintf(" (%+g cm, %s)", h, band)
      } else ""
      sensor <- if (generic_value_col(r$sensor)) "" else sprintf(" - %s", r$sensor)
      return(sprintf("RDI %s%s%s", r$rdi, sensor, place))
    }
    gsub("[-_]+", " ", tools::file_path_sans_ext(b))   # fallback
  }
  items <- lapply(pngs, function(p) .app_figure_item(p, label_for(p)))
  do.call(bslib::layout_column_wrap, c(list(width = "360px"), items))
}

# The Timeseries findings tab's section for the pairs of sensors with identical
# measurements (TS_DUPLICATE_SERIES and TS_DUPLICATE_TIMEFRAME; copied_plots.R). The
# heading, the line under it, and the line that says how many pairs are left out (at
# most .COPIED_PLOT_CAP are drawn). The captions and the alt texts are made with the
# plots (.copied_caption, .copied_alt) and read from the manifest.
#' @noRd
.APP_COPIED_HEADING <- "Sensors showing identical measurements"
#' @noRd
.APP_COPIED_INTRO <- paste(
  "The shaded area is where the two sensors have identical measurements at the same",
  "times. The two small plots below zoom in on its start (left) and its end (right).",
  "They are meant to help you find out which sensor's measurements may have been",
  "copied, but they may not show enough to tell.")
#' @noRd
.app_copied_cap_line <- function(n) {
  n <- format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
  paste0(n, " more ", if (identical(n, "1")) "pair" else "pairs", " of sensors with identical ",
         "measurements ", if (identical(n, "1")) "is" else "are", " not plotted here. The Identical ",
         "measurements sheet of the review workbook lists all the pairs.")
}

# The lines of the Timeseries findings tab on what blocks and what does not. The
# copied pairs come first, each plot with the severity of its finding as the
# Findings tab shows it (Critical for a copied series not yet answered, Major
# otherwise), and the line below says what the two mean. The flagged sensors
# follow under a heading of their own, and the advisory sentence belongs to them
# alone.
.APP_TS_COPIED_BLOCKS <- paste(
  "A sensor pair marked as Critical blocks your submission until you answer the question on",
  "the Review tab or correct your file. A pair marked as Major does not block submission.")
.APP_TS_FLAGGED_HEADING <- "Flagged sensors"
# The line under the flagged sensors when the cap of 30 left some out, as the line under
# the copied pairs does for its cap.
.app_ts_flagged_cap_line <- function(n) {
  n <- format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
  paste0(n, " more flagged ", if (identical(n, "1")) "sensor is" else "sensors are",
         " not plotted here. The Temperature findings sheet of the review workbook lists ",
         if (identical(n, "1")) "it" else "them all", ".")
}
# When the check could not draw some plots, or any: the plots are an extra, so this is a
# line under the tab and nothing else changes.
.app_ts_not_drawn_line <- function(failed, drawn) {
  what <- if (drawn == 0L) "The plots"
          else if (is.na(failed)) "Some plots"
          else paste(format(failed, big.mark = ",", scientific = FALSE, trim = TRUE),
                     if (failed == 1L) "plot" else "plots")
  paste0(what, " could not be drawn here. The Findings tab lists every finding.")
}
# The label of the closed section of plots on the card of the copies question.
.app_dupser_plots_label <- function(n)
  if (identical(as.integer(n), 1L)) "Show the plot of this pair" else "Show the plots of these pairs"

# ---- the links to the Timeseries findings tab ---------------------------------------------
# Three places point to the Timeseries findings tab: the Findings cards that
# have a plot there, one line above the findings list, and the sentence on the
# Your file tab (.yf_with_ts_link, app_your_file.R). The tab's name has no count
# and nothing is red, because a number on a tab reads as something to resolve
# there, and not every plot needs or allows an action.

# The tab's value, which nav_select() and the tab links use, and the ids of the
# headings of its two sections, where a card's link lands. The value is the
# tab's old name; the name shown is "Timeseries findings". The ids are set in
# .app_copied_block and .app_timeseries_panel.
#' @noRd
.APP_TS_TAB_VALUE <- "Flagged timeseries"
#' @noRd
.APP_TS_COPIED_ANCHOR <- "ts_copied_anchor"
#' @noRd
.APP_TS_FLAGGED_ANCHOR <- "ts_flagged_anchor"

# The findings that have a plot on the tab: the pairs of sensors with the same measurements,
# and the temperature findings (a plot for each sensor with one; the regime finding is not
# here, because its sensor has a plot only when it also has a temperature finding).
#' @noRd
.APP_TS_COPIED_CODES <- c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME")
#' @noRd
.APP_TS_FLAGGED_CODES <- c("TEMP_RANGE_UNUSUAL", "TEMP_FAILURE_SENTINEL",
                           "TEMP_FLATLINE_SUSPECTED", "TEMP_SPIKE_SUSPECTED")

# A link that switches to the tab, at the top of the tab strip unless it names a place.
#' @noRd
.app_ts_tab_link <- function(text, scroll = "details_anchor")
  .app_tab_link(text, .APP_TS_TAB_VALUE, scroll = scroll)

# The plots the tab shows, as the links need them. `flagged` has one row per
# sensor plotted, with the columns rdi, sensor and codes (the codes of its
# findings, separated by spaces). `copied` has one row per pair plotted, with
# the columns code, severity, name_a and name_b. Like .app_timeseries_panel, it
# uses the plots the last check drew if it drew any, and otherwise those of a
# build. Both data frames have no rows when the check's plots are switched off
# and no build has run, and a plot whose file is not on disk is left out.
#' @noRd
.app_ts_plot_index <- function(pv, flagged_dir = NULL, copied_dir = NULL) {
  rd <- function(path) tryCatch(
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                    colClasses = "character", fileEncoding = "UTF-8"),
    error = function(e) NULL)
  col <- function(x, nm) if (is.data.frame(x) && nm %in% names(x)) x[[nm]] else rep(NA_character_, NROW(x))
  have_dir <- function(d) length(d) == 1L && !is.na(d) && dir.exists(d)
  fdir <- if (!is.null(pv)) pv$flagged_dir else flagged_dir
  flagged <- data.frame(rdi = character(0), sensor = character(0), codes = character(0),
                        stringsAsFactors = FALSE)
  if (have_dir(fdir)) {
    man <- rd(file.path(fdir, "_manifest.csv"))
    if (is.data.frame(man) && nrow(man) && "file" %in% names(man))
      flagged <- data.frame(rdi = col(man, "rdi"), sensor = col(man, "sensor"),
                            codes = col(man, "codes"), stringsAsFactors = FALSE)[
                              file.exists(file.path(fdir, man$file)), , drop = FALSE]
  }
  copied <- data.frame(code = character(0), severity = character(0), name_a = character(0),
                       name_b = character(0), stringsAsFactors = FALSE)
  if (!is.null(pv)) {
    its <- Filter(function(x) file.exists(as.character(x$path)[1L]), pv$copied %||% list())
    one <- function(nm) vapply(its, function(x) as.character(x[[nm]] %||% NA_character_)[1L], "")
    if (length(its))
      copied <- data.frame(code = one("code"), severity = one("severity"), name_a = one("name_a"),
                           name_b = one("name_b"), stringsAsFactors = FALSE)
  } else if (have_dir(copied_dir)) {
    man <- rd(file.path(copied_dir, "_manifest.csv"))
    if (is.data.frame(man) && nrow(man) && "file" %in% names(man))
      copied <- data.frame(code = col(man, "code"), severity = col(man, "severity"),
                           name_a = col(man, "name_a"), name_b = col(man, "name_b"),
                           stringsAsFactors = FALSE)[file.exists(file.path(copied_dir, man$file)), , drop = FALSE]
  }
  list(flagged = flagged, copied = copied)
}

# How many plots on the tab belong to a card (its code, and for a copied pair its severity: a
# copied series not yet answered is Critical and the others Major, each on a card of its own).
#' @noRd
.app_ts_link_n <- function(idx, code, severity = NA_character_) {
  if (is.null(idx) || !length(code) || is.na(code[1L])) return(0L)
  code <- code[1L]
  if (code %in% .APP_TS_FLAGGED_CODES)
    return(sum(vapply(strsplit(idx$flagged$codes, " ", fixed = TRUE), function(z) code %in% z, TRUE)))
  if (code %in% .APP_TS_COPIED_CODES) {
    cp <- idx$copied
    ok <- is.na(cp$severity) | is.na(severity[1L]) | tolower(cp$severity) %in% tolower(severity[1L])
    return(sum(cp$code %in% code & ok))
  }
  0L
}

# The number of distinct sensors in the plots on the tab: the flagged sensors (a sensor is its
# identifier and column), and the two sensors of each copied pair, a pair naming them as the
# finding does ("X" or "X, column c"). A sensor in a pair and in a flagged plot counts once.
#' @noRd
.app_ts_sensor_n <- function(idx) {
  if (is.null(idx)) return(0L)
  fl <- idx$flagged
  nm <- unique(stats::na.omit(c(idx$copied$name_a, idx$copied$name_b)))
  also_flagged <- function(x) x %in% fl$rdi || x %in% paste0(fl$rdi, ", column ", fl$sensor)
  nrow(unique(fl[, c("rdi", "sensor"), drop = FALSE])) + sum(!vapply(nm, also_flagged, TRUE))
}

# The link under a Findings card whose finding has a plot on the tab: "Show the plot on the
# Timeseries findings tab", "Show the plots on the Timeseries findings tab" for several.
#' @noRd
.app_ts_card_link_text <- function(n)
  paste("Show the", if (identical(as.integer(n), 1L)) "plot" else "plots", "on the", .YF_TS_TAB, "tab")

# The link itself, beside "Show these N rows in your file" (the same line, and the same look); NULL
# when the check drew no plot for this finding. It lands on the section the plots are in.
#' @noRd
.app_ts_card_link <- function(idx, code, severity = NA_character_) {
  n <- .app_ts_link_n(idx, code, severity)
  if (n < 1L) return(NULL)
  .app_tab_link(shiny::tagList(shiny::icon("chart-line"), " ", .app_ts_card_link_text(n)),
                .APP_TS_TAB_VALUE, class = "ts-link",
                scroll = if (code[1L] %in% .APP_TS_COPIED_CODES) .APP_TS_COPIED_ANCHOR
                         else .APP_TS_FLAGGED_ANCHOR)
}

# The line above the findings list when the tab has plots: "The plots of 6 sensors are on the
# Timeseries findings tab.", "The plot of 1 sensor is on the Timeseries findings tab.", the tab's
# name the link. NULL when there is no plot.
#' @noRd
.app_ts_findings_line <- function(idx) {
  n <- .app_ts_sensor_n(idx)
  if (n < 1L) return(NULL)
  lead <- if (n == 1L) "The plot of 1 sensor is on the "
          else sprintf("The plots of %s sensors are on the ", format(n, big.mark = ",", trim = TRUE))
  # One HTML string: as separate children, the tag writer puts a line break between the link
  # and the full stop, which the page shows as a space before it.
  shiny::div(class = "small text-muted mb-2",
    shiny::HTML(paste0(htmltools::htmlEscape(lead),
                       as.character(.app_ts_tab_link(paste(.YF_TS_TAB, "tab"))), ".")))
}

# The pill of a severity, the one the Findings tab puts at the start of a finding
# (.flag_row).
#' @noRd
.app_sev_pill <- function(severity) {
  kinds <- c(Critical = "crit", Major = "major", Minor = "minor", Adjusted = "adjusted")
  kind <- unname(kinds[severity])
  shiny::span(class = paste0("sev ", if (is.na(kind)) "minor" else kind),
              shiny::span(class = "dot"), severity)
}

# One plot of a pair of sensors with the same measurements: the image (click to
# enlarge, as the other figures) and its caption. The PNG has a white background,
# as the other plots have, so it reads the same in the light and the dark theme; the
# caption is text and follows the theme. With a `severity`, the pill of the finding
# and its code above the image, as the Findings tab writes them.
#' @noRd
.app_copied_figure_item <- function(path, caption, alt, severity = NULL, code = NULL) {
  uri <- .app_img_datauri(path)
  if (is.na(uri)) return(NULL)
  has <- function(x) length(x) == 1L && !is.na(x) && nzchar(x)
  shiny::tags$figure(class = "m-0",
    if (has(severity))
      shiny::div(class = "d-flex align-items-center gap-2 mb-1",
                 .app_sev_pill(severity),
                 if (has(code)) shiny::span(class = "fcode", code)),
    shiny::img(src = uri, alt = alt, class = "app-figure", title = "Enlarge",
               tabindex = "0", role = "button",
               style = paste0("max-width:100%;height:auto;background:#fff;",
                              "border:1px solid var(--bs-border-color);border-radius:4px;")),
    shiny::tags$figcaption(class = "text-muted small mt-1", caption))
}

# The figures of a list of copied pairs (path, caption, alt, severity, code each),
# without the heading: the section of the tab and the section on the card are made
# of these. NULL when none can be shown.
#' @noRd
.app_copied_figures <- function(items) {
  figs <- Filter(Negate(is.null), lapply(items, function(x)
    .app_copied_figure_item(x$path, x$caption, x$alt, x$severity, x$code)))
  if (length(figs)) unname(figs)
}

# The tab's section for the pairs of sensors with identical measurements: the
# heading, the line under it, the line on what blocks, the plots and the line on the
# pairs left out. `items` is a list of (path, caption, alt, severity, code), `more`
# how many pairs are not plotted. NULL when there is no plot to show. The line on
# what blocks is only there when the plots carry their severity.
#' @noRd
.app_copied_block <- function(items, more = 0L) {
  figs <- .app_copied_figures(items)
  if (is.null(figs)) return(NULL)
  marked <- any(vapply(items, function(x) length(x$severity) == 1L && !is.na(x$severity), TRUE))
  shiny::tagList(
    shiny::tags$h6(class = "mt-4", id = .APP_TS_COPIED_ANCHOR, .APP_COPIED_HEADING),
    shiny::tags$p(class = "text-muted small", .APP_COPIED_INTRO),
    if (marked) shiny::tags$p(class = "small", .APP_TS_COPIED_BLOCKS),
    do.call(bslib::layout_column_wrap, c(list(width = "760px"), figs)),
    if (more > 0L) shiny::tags$p(class = "text-muted small mt-2", .app_copied_cap_line(more)))
}

#' @param dir The folder the build wrote (`figures/review-ts/copied`).
#' @return The section, or NULL when the folder is absent or holds no plot.
#' @noRd
.app_copied_ts_section <- function(dir) {
  if (is.null(dir) || is.na(dir) || !dir.exists(dir)) return(NULL)
  rd <- function(f) tryCatch(
    utils::read.csv(file.path(dir, f), stringsAsFactors = FALSE, check.names = FALSE,
                    colClasses = "character", fileEncoding = "UTF-8"),
    error = function(e) NULL)
  man <- rd("_manifest.csv")
  if (is.null(man) || !nrow(man)) return(NULL)
  col <- function(nm) if (nm %in% names(man)) man[[nm]] else rep(NA_character_, nrow(man))
  items <- lapply(seq_len(nrow(man)), function(i)
    list(path = file.path(dir, man$file[i]), caption = man$caption[i], alt = man$alt[i],
         severity = col("severity")[i], code = col("code")[i]))
  shown <- sum(file.exists(vapply(items, `[[`, "", "path")))
  total <- suppressWarnings(as.integer(rd("_summary.csv")$pairs_total[1L]))
  more <- if (length(total) == 1L && !is.na(total)) total - shown else 0L
  .app_copied_block(items, more)
}

# The whole Timeseries findings tab. `pv` is what the last check drew (rv$ts_previews;
# NULL when it drew none: the switch is off, the file was too big to try, or the step
# stopped), `flagged_dir` and `copied_dir` the folders a build drew (rv$review_ts_dir,
# rv$copied_ts_dir) and `built` whether a build has run (rv$figures_dir). The check's
# plots are shown when there are some, and a build's otherwise (a build that checked
# the data again has cleared the check's). The copied pairs come first, each with the
# severity of its finding; the flagged sensors follow under their own heading, and the
# advisory sentence is theirs alone.
#' @noRd
.app_timeseries_panel <- function(pv, flagged_dir, copied_dir, built) {
  if (!is.null(pv)) {
    flagged <- .app_flagged_ts_gallery(pv$flagged_dir)
    more_fl <- pv$flagged_more %||% 0L
    copied <- .app_copied_block(pv$copied,
                                max(0L, (pv$copied_total %||% 0L) - length(pv$copied)))
    undrawn <- pv$failed %||% 0L
  } else {
    flagged <- .app_flagged_ts_gallery(flagged_dir)
    more_fl <- 0L
    copied <- .app_copied_ts_section(copied_dir)
    undrawn <- 0L
  }
  if (!is.null(flagged)) {
    flagged <- shiny::tagList(
      shiny::tags$h6(class = if (!is.null(copied)) "mt-4", id = .APP_TS_FLAGGED_ANCHOR,
                     .APP_TS_FLAGGED_HEADING),
      shiny::tags$p(class = "text-muted small",
        paste("These are the sensors a check flagged. The flagged measurements",
              "are highlighted on each plot (for example the run of values",
              "that flatlined, or a shift in the daily pattern). Click a plot",
              "to enlarge it.")),
      shiny::tags$p(class = "text-muted small fst-italic",
        paste("These timeseries checks are advisory: they never block your",
              "submission, and we are still refining them. Use them as a prompt",
              "to look at the sensor, not as a verdict on the data.")),
      flagged,
      if (more_fl > 0L) shiny::tags$p(class = "text-muted small mt-2", .app_ts_flagged_cap_line(more_fl)))
  }
  # Some plots the check meant to draw are missing: say so under what there is.
  gap <- if (is.na(undrawn) || undrawn > 0L)
    shiny::tags$p(class = "text-muted small mt-3",
                  .app_ts_not_drawn_line(undrawn, as.integer(!is.null(flagged)) + as.integer(!is.null(copied))))
  if (!is.null(flagged) || !is.null(copied)) return(shiny::tagList(copied, flagged, gap))
  # Nothing to show. A check that drew its plots and found nothing to draw says
  # so. A check that drew none, or not all, does not claim there is nothing.
  # When the check's plots are switched off and no build has run, the message
  # points to the build.
  if (!is.null(pv)) {
    if (!is.null(gap)) return(shiny::tagList(gap))
    return(shiny::helpText(.APP_NO_TS_PLOTS))
  }
  if (is.null(built)) {
    return(shiny::helpText(paste("Build the report and workbook, or the package,",
      "to see plots of any flagged sensors.")))
  }
  shiny::helpText(.APP_NO_TS_PLOTS)
}

# The copied-pair plots of the copies question (TS_DUPLICATE_SERIES) among those a
# check drew: the pairs of a copied series only, the ones not yet answered first.
#' @noRd
.app_dupser_items <- function(pv) {
  its <- Filter(function(x) identical(x$code, "TS_DUPLICATE_SERIES"), pv$copied %||% list())
  if (!length(its)) return(list())
  its[order(vapply(its, function(x) !identical(x$severity, "Critical"), TRUE))]
}

# The closed section of plots on the card of the copied-series question. It
# holds the plots of the pairs, the unanswered ones (Critical) first and then
# the answered ones (Major), and the line on the pairs left out when the cap of
# 20 left some. The section itself is only the <details> element; its pictures
# come from the output named in it, which is sent once the section has been
# opened (data-open-input, see app_ui.R).
#' @noRd
.app_dupser_plots_section <- function(n_pairs) {
  shiny::tags$details(class = "fixx mebr-dupser-plots", `data-open-input` = "dupser_plots_open",
    shiny::tags$summary(.app_dupser_plots_label(n_pairs)),
    shiny::div(class = "fixx-body", shiny::uiOutput("verify_dupser_plots")))
}

# What the section holds once opened.
#' @noRd
.app_dupser_plots <- function(pv, n_unanswered) {
  its <- .app_dupser_items(pv)
  figs <- .app_copied_figures(its)
  if (is.null(figs)) return(NULL)
  shown <- sum(vapply(its, function(x) identical(x$severity, "Critical"), TRUE))
  more <- max(0L, as.integer(n_unanswered) - shown)
  shiny::tagList(
    shiny::div(class = "d-flex flex-column gap-3", figs),
    if (more > 0L) shiny::tags$p(class = "text-muted small mt-2", .app_copied_cap_line(more)))
}
