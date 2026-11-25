# A check that stops with an error leaves a trace that outlives the session.
# Every place that catches such an error records it, the app's worker hands the
# list back, and the main process writes one "[mebr-check]" line each to the
# container log and counts them on the "[mebr-run]" line (checks_failed=). The
# recording changes no finding and no verdict. For some checks, check_not_run.R
# also turns a stopped check into a Critical CHECK_NOT_RUN finding
# (test-check-not-run.R).

# ---- the message is made safe for a log -------------------------------------

test_that("the message is scrubbed of addresses, long numbers and paths", {
  s <- .scrub_check_message(paste0(
    "Cannot read jane.doe@example.org (ORCID 0000-0002-1825-0097, phone +12 3 456 78 90, ",
    "id 20261025123) in /tmp/RtmpAB12/run_x/input/JaneDoe.xlsx"))
  expect_false(grepl("jane", s, ignore.case = TRUE))
  expect_false(grepl("@", s, fixed = TRUE))
  expect_false(grepl("[0-9]{7}", s))
  expect_false(grepl("1825", s, fixed = TRUE))
  expect_false(grepl("456", s, fixed = TRUE))
  expect_false(grepl("Doe", s, fixed = TRUE))
  expect_false(grepl("/tmp", s, fixed = TRUE))
  expect_match(s, "^Cannot read <removed>", perl = TRUE)
  expect_match(s, "<removed>", fixed = TRUE)
  expect_match(s, "<path>", fixed = TRUE)

  # An address is taken for one whatever its letters, and a quoted one goes too.
  expect_identical(.scrub_check_message("no such user 'josé@exämple.org' here"),
                   "no such user <removed> here")
  # A drive path with spaces in it is cut off up to the next quote or the end.
  expect_false(grepl("Doe", .scrub_check_message("cannot open C:\\Users\\Jane Doe\\x.xlsx"),
                     fixed = TRUE))
})

test_that("short numbers and ordinary messages are left alone", {
  for (m in c("object 'FIRSTNAME' not found", "subscript out of bounds",
              "row 12 of 1043 failed, version 4.3.1", "m/s and TMS-4/TMS-NB differ",
              "missing value where TRUE/FALSE needed"))
    expect_identical(.scrub_check_message(m), m)
})

test_that("the message is its first line, cut at 200 characters", {
  expect_identical(.scrub_check_message("first line\nsecond line\nthird"), "first line")
  expect_identical(.scrub_check_message("first line\r\nsecond"), "first line")
  long <- strrep("abcdefghij", 40)
  cut <- .scrub_check_message(long)
  expect_identical(nchar(cut), 200L)
  expect_identical(cut, paste0(substr(long, 1L, 197L), "..."))
  # Exactly 200 is not cut; 201 is.
  expect_identical(.scrub_check_message(strrep("x", 200L)), strrep("x", 200L))
  expect_identical(nchar(.scrub_check_message(strrep("x", 201L))), 200L)
  # Scrubbed first: an address that straddles the cut is not left half-visible.
  straddle <- paste0(strrep("x", 190L), " jane.doe@example.org and more words here")
  out <- .scrub_check_message(straddle)
  expect_lte(nchar(out), 200L)
  expect_false(grepl("jane|@|example", out))
  # An empty or missing message becomes "no message".
  expect_identical(.scrub_check_message(""), "no message")
  expect_identical(.scrub_check_message(NA), "no message")
  expect_identical(.scrub_check_message(character(0)), "no message")
  # Tabs and runs of spaces do not break the key=value line.
  expect_identical(.scrub_check_message("a\tb   c"), "a b c")
})

test_that("the check name and the dataset id are one token each", {
  expect_identical(.check_log_token("validate_habitat", 60L), "validate_habitat")
  expect_identical(.check_log_token("My Dataset 1", 80L), "My_Dataset_1")
  expect_identical(.check_log_token(NULL), "-")
  expect_identical(.check_log_token(NA), "-")
  expect_identical(.check_log_token(""), "-")
  expect_identical(.check_log_token("jane@example.org"), "<removed>")
  expect_lte(nchar(.check_log_token(strrep("a", 300L), 80L)), 80L)
})

# ---- recording ---------------------------------------------------------------

test_that("an error is recorded once, scrubbed, and recording can never fail", {
  .check_errors_reset()
  withr::defer(.check_errors_reset())
  e <- simpleError("boom for jane@example.org\nsecond line")
  expect_null(.note_check_error("validate_habitat", "DS 1", e))
  .note_check_error("validate_habitat", "DS 1", e)            # the same error: once
  .note_check_error("validate_habitat", "DS 2", e)            # another dataset: again
  .note_check_error("cadence_probe", NA, "plain text, no condition")
  # Nothing here may raise, whatever it is handed.
  expect_no_error(.note_check_error(NULL, NULL, NULL))
  expect_no_error(.note_check_error(function() 1, list(1, 2), quote(x)))
  recs <- .check_errors_take()
  expect_length(recs, 5L)
  expect_identical(recs[[1]]$check, "validate_habitat")
  expect_identical(recs[[1]]$id, "DS_1")
  expect_identical(recs[[1]]$message, "boom for <removed>")
  expect_identical(recs[[1]]$class[1], "simpleError")
  expect_identical(recs[[2]]$id, "DS_2")
  expect_identical(recs[[3]]$id, "-")
  expect_s3_class(recs[[1]]$time, "POSIXct")
  # Taken means emptied.
  expect_length(.check_errors_take(), 0L)
})

test_that("the line is the agreed one, with the run's reference and the file's fingerprint and no dataset id", {
  t0 <- as.POSIXct("2026-10-25 09:30:00", tz = "UTC")
  rec <- list(check = "validate_habitat", id = "Jane Doe 1",
              message = "boom for <removed>", time = t0)
  ln <- .check_error_log_line(rec, version = "9.9.9",
                              reference = "MDB-20261025-093000-ab12",
                              fingerprint = "0123456789ab")
  expect_identical(ln, paste(
    "[mebr-check] time=2026-10-25T09:30:00+0000 ref=MDB-20261025-093000-ab12",
    "fp=0123456789ab check=validate_habitat error=boom for <removed> version=9.9.9"))
  # The dataset id is the submission's name, often a person's: it is not printed
  # (the record keeps it).
  expect_false(grepl("Jane|Doe|id=", ln))
  expect_identical(rec$id, "Jane Doe 1")
  # No reference or fingerprint to give: the placeholders of the run line.
  expect_identical(
    .check_error_log_line(rec, version = "9.9.9"),
    paste("[mebr-check] time=2026-10-25T09:30:00+0000 ref=- fp=-",
          "check=validate_habitat error=boom for <removed> version=9.9.9"))
  # One line, in the style of the run line, and a message that was not scrubbed
  # when the record was made is scrubbed here too.
  rec$message <- "x@y.org\nsecond"
  ln <- .check_error_log_line(rec, version = "9.9.9")
  expect_false(grepl("\n", ln, fixed = TRUE))
  expect_false(grepl("@", ln, fixed = TRUE))
  # Inside the worker the line takes the run's reference when it is not given one.
  withr::local_options(mebr.run_reference = "MDB-20261025-093000-cd34")
  expect_match(.check_error_log_line(rec), " ref=MDB-20261025-093000-cd34 fp=- ", fixed = TRUE)
})

test_that("the main process writes one line each to stderr", {
  recs <- list(
    list(check = "validate_habitat", id = "DS", message = "boom", time = Sys.time()),
    list(check = "cadence_probe", id = "DS", message = "bang", time = Sys.time()))
  err <- capture.output(
    out <- capture.output(lines <- .app_log_check_errors(
      recs, reference = "MDB-20261025-093000-ab12", fingerprint = "0123456789ab")),
    type = "message")
  expect_identical(out, character(0))
  expect_length(err, 2L)
  expect_match(err, paste0("^\\[mebr-check\\] time=[^ ]+ ref=MDB-20261025-093000-ab12 ",
                           "fp=0123456789ab check=[^ ]+ error=.* version=[^ ]+$"))
  expect_false(any(grepl("DS", err, fixed = TRUE)))
  expect_identical(err, lines)
  # Nothing to write is nothing written.
  err0 <- capture.output(.app_log_check_errors(list()), type = "message")
  expect_identical(err0, character(0))
  err1 <- capture.output(.app_log_check_errors(NULL), type = "message")
  expect_identical(err1, character(0))
})

# ---- through the pipeline -----------------------------------------------------

example_dir <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  file.copy(test_path("fixtures", "ExamplePass.xlsx"), file.path(dir, "ExamplePass.xlsx"))
  dir
}

# The messages a run prints that are [mebr-check] lines, with the run itself.
run_check <- function(dir, ...) {
  out <- withr::local_tempdir()
  msgs <- character(0)
  state <- withCallingHandlers(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE, ...)),
    message = function(m) {
      msgs <<- c(msgs, sub("\n$", "", conditionMessage(m)))
      invokeRestart("muffleMessage")
    })
  list(state = state, lines = grep("^\\[mebr-check\\]", msgs, value = TRUE))
}

# What a run decided, to set one run against another.
decided <- function(state)
  list(verdicts = state$verdicts, report = state$batch_tr$report,
       errors = state$batch_tr$errors, sl = state$sl_results,
       hb = state$hb_results, ts = state$ts_validate_results)

test_that("a clean run records nothing and prints no [mebr-check] line", {
  r <- run_check(example_dir())
  expect_length(r$state$check_errors, 0L)
  expect_length(r$state$check_errors_new, 0L)
  expect_length(r$lines, 0L)
  expect_identical(unname(r$state$verdicts), "PASS")
})

test_that("a validator that stops is recorded, printed once, and moves no finding", {
  dir <- example_dir()
  base <- run_check(dir)
  testthat::local_mocked_bindings(
    validate_habitat = function(...) stop("boom: write to jane@example.org, id 20261025123"))

  r <- run_check(dir)
  expect_length(r$state$check_errors, 1L)
  rec <- r$state$check_errors[[1]]
  expect_identical(rec$check, "validate_habitat")
  expect_identical(rec$id, "ExamplePass")
  expect_identical(rec$message, "boom: write to <removed> id <removed>")
  # One line for it, in the format of .check_error_log_line(), and nothing of
  # the address or the number.
  expect_length(r$lines, 1L)
  expect_match(r$lines, paste0(
    "^\\[mebr-check\\] time=[^ ]+ ref=- fp=- check=validate_habitat ",
    "error=boom: write to <removed> id <removed> version=", as.character(utils::packageVersion("mebr")), "$"))
  expect_false(grepl("jane|20261025", r$lines))
  expect_false(grepl("ExamplePass", r$lines, fixed = TRUE))   # no dataset id
  expect_identical(r$state$check_errors_new, r$state$check_errors)

  # The verdict is the one the file had, and nothing in what was decided moves
  # because the error was recorded: the same run with the recorder switched off
  # decides exactly the same.
  expect_identical(unname(r$state$verdicts), unname(base$state$verdicts))
  testthat::local_mocked_bindings(.note_check_error = function(...) invisible(NULL))
  quiet <- run_check(dir)
  expect_length(quiet$state$check_errors, 0L)
  expect_length(quiet$lines, 0L)
  expect_identical(decided(r$state), decided(quiet$state))
})

test_that("the copied-series check that stops is recorded with its dataset", {
  dir <- example_dir()
  testthat::local_mocked_bindings(.dup_series_table = function(...) stop("boom"))
  r <- run_check(dir)
  expect_length(r$state$check_errors, 1L)
  expect_identical(r$state$check_errors[[1]]$check, "duplicate_series")
  expect_identical(r$state$check_errors[[1]]$id, "ExamplePass")
  expect_length(r$lines, 1L)
})

test_that("the copied-timeframe check that stops is recorded with its dataset", {
  # When the check stops with an error, it gives CHECK_NOT_RUN (Critical), not
  # TS_DUPLICATE_TIMEFRAME_NOT_RUN. It is recorded too, so the container log
  # shows it.
  .check_errors_reset()
  withr::defer(.check_errors_reset())
  a <- round(10 + 5 * sin(seq_len(3000) / 20), 4)
  t <- as.POSIXct("2021-11-04", tz = "UTC") + (seq_along(a) - 1L) * 900
  ts <- do.call(rbind, lapply(c("A", "B"), function(id)
    data.frame(Raw_data_identifier = id, Year = as.integer(format(t, "%Y")),
               Month = as.integer(format(t, "%m")), Day = as.integer(format(t, "%d")),
               `Time (24H)` = format(t, "%H:%M:%S"), clim_ts_values = a,
               check.names = FALSE, stringsAsFactors = FALSE)))
  md <- data.frame(meta_id = 1:2, Raw_data_identifier = c("A", "B"),
                   Logger_code = c("A", "B"), Microclimate_measurement = "TEMPERATURE",
                   Sensor_height = c(100, 15), stringsAsFactors = FALSE)
  testthat::local_mocked_bindings(.dup_timeframe_pairs = function(...) stop("boom"))
  res <- suppressMessages(
    .dup_series_findings(list(Metadata = md, Timeseries = ts), timeframe = TRUE, id = "DS"))
  expect_true("CHECK_NOT_RUN" %in% res$flags$flag)
  expect_false("TS_DUPLICATE_TIMEFRAME_NOT_RUN" %in% res$flags$flag)
  recs <- .check_errors_take()
  expect_length(recs, 1L)
  expect_identical(recs[[1]]$check, "duplicate_timeframe")
  expect_identical(recs[[1]]$id, "DS")
})

test_that("a clean step that stops is recorded once, and a re-check does not repeat it", {
  dir <- example_dir()
  testthat::local_mocked_bindings(canonicalise_meta_id = function(...) stop("boom"))
  out <- withr::local_tempdir()
  cfg <- mdb_config(dir, out, validate_only = TRUE)
  s1 <- suppressMessages(run_pipeline(cfg))
  expect_length(s1$check_errors_new, 1L)
  expect_identical(s1$check_errors_new[[1]]$check, "canonicalise_meta_id")
  # It is part of the clean the re-check resumes from.
  expect_length(s1$state_after_clean$check_errors, 1L)

  # Clean is not run again, so its error is not reported again: the re-check
  # reports what it did itself, and the state still carries the whole account.
  s2 <- suppressMessages(run_revalidate(s1$state_after_clean, cfg))
  expect_length(s2$check_errors_new, 0L)
  expect_length(s2$check_errors, 1L)

  # And a check of its own that stops in the re-check is reported by it alone.
  testthat::local_mocked_bindings(validate_habitat = function(...) stop("bang"))
  s3 <- suppressMessages(run_revalidate(s1$state_after_clean, cfg))
  expect_length(s3$check_errors_new, 1L)
  expect_identical(s3$check_errors_new[[1]]$check, "validate_habitat")
  expect_length(s3$check_errors, 2L)
})

test_that("the app's worker prints no line of its own; the main process does", {
  dir <- example_dir()
  testthat::local_mocked_bindings(validate_habitat = function(...) stop("boom"))
  withr::local_options(mebr.submitter_app = TRUE)
  r <- run_check(dir)
  expect_length(r$state$check_errors_new, 1L)
  expect_length(r$lines, 0L)
})

# ---- the location checks -----------------------------------------------------

test_that("a location check that could not be run is recorded as it is noted", {
  skip_if_not_installed("sf")
  skip_if_not_installed("rnaturalearth")
  .check_errors_reset()
  withr::defer(.check_errors_reset())
  testthat::local_mocked_bindings(
    get_country_sf = function(...) stop("Loop 0 edge 43 crosses loop 127 edge 290"),
    get_country_sf_buffered = function(...) stop("Loop 0 edge 43 crosses loop 127 edge 290"),
    .package = "mebr")
  fd <- list(DS = list(Metadata = data.frame(Latitude = 0, Longitude = 0,
                                            Country_code = "RU", EPSG = 4326L,
                                            stringsAsFactors = FALSE)))
  g <- suppressMessages(mebr:::validate_geo_batch(fd))
  expect_identical(mebr:::.geo_checks_not_run(g$DS), c("latlon_swap", "country_match"))
  recs <- .check_errors_take()
  expect_identical(sort(vapply(recs, `[[`, "", "check")),
                   c("geo_country_match", "geo_latlon_swap"))
  expect_true(all(vapply(recs, `[[`, "", "id") == "DS"))
  expect_true(all(grepl("Loop 0 edge 43", vapply(recs, `[[`, "", "message"), fixed = TRUE)))
})

test_that("a location check that stops altogether is recorded with its dataset", {
  .check_errors_reset()
  withr::defer(.check_errors_reset())
  testthat::local_mocked_bindings(validate_geo = function(...) stop("boom"), .package = "mebr")
  fd <- list(DS = list(Metadata = data.frame(Latitude = 1, Longitude = 1)))
  g <- suppressMessages(suppressWarnings(mebr:::validate_geo_batch(fd)))
  expect_identical(g$DS$error, "boom")
  recs <- .check_errors_take()
  expect_length(recs, 1L)
  expect_identical(recs[[1]]$check, "validate_geo")
  expect_identical(recs[[1]]$id, "DS")
})

# ---- the batch steps that warn ---------------------------------------------

test_that("every step that carries on after an error records it", {
  # A tripwire: the handler of each of these steps calls .note_check_error().
  # Refactor one away and the container log goes quiet again for that step.
  wired <- c(
    # load
    "load_files",
    # clean
    "normalise_na_sentinels_batch", "normalise_mojibake_batch",
    "recover_ymd_from_excel_date_batch", "recover_metadata_date_components_batch",
    "derive_date_components_batch", "canonicalise_time_batch",
    "recover_ts_date_components_batch", "canonicalise_levels_batch",
    "drop_na_ghost_rows_batch", "drop_empty_timeseries_rows_batch",
    "owner_linkage_autofill_batch", "owner_linkage_recover_batch",
    "default_veg_trait_no_batch", "canonicalise_logger_type_batch",
    "canonicalise_meta_id_batch", "collapse_duplicate_timeseries_rows_batch",
    "recover_decimal_comma_values_batch", "repair_coordinate_decimals_batch",
    "repair_projected_coordinate_decimals_batch", "repair_coordinate_decimals",
    "repair_projected_coordinate_decimals", "normalise_country_code_batch",
    "normalise_longitude_batch", "apply_geo_swap_batch", "apply_crs_wgs84_batch",
    "default_sensor_shielding_batch", "normalise_sensor_shielding_type_batch",
    "cadence_probe_batch", "ts_conflict_step_batch", "ts_conflict_step_dataset",
    # validate
    "phase_validate", "validate_microclimate_batch", "validate_sensor_length_batch",
    "validate_soil_moisture_unit_batch", "validate_temperature_batch",
    "validate_ts_regime_batch", "validate_date_order_batch", "validate_elevation_batch",
    "validate_habitat_batch", "validate_licence_batch", "validate_timeseries_batch",
    "validate_schema_batch", "validate_crossref_batch", "validate_geo_batch",
    ".geo_outline_check", ".dup_series_findings", "validate_metadata_date_span_batch",
    "translate_errors_batch", ".reject_unassemblable_verdicts",
    # assemble, export
    "assemble_bexis_batch", "export_bexis")
  ns <- asNamespace("mebr")
  for (f in wired) {
    fn <- get(f, envir = ns)
    expect_true(any(grepl(".note_check_error(", deparse(fn), fixed = TRUE)), info = f)
  }
})

# Run `batch` on two datasets, DS first, with `inner` (what the batch calls for
# each dataset) stopping on its first call and real after that. Returns what the
# batch warned.
run_stopping_step <- function(batch, inner, data) {
  real <- get(inner, envir = asNamespace("mebr"))
  n <- 0L
  stopper <- function(...) {
    n <<- n + 1L
    if (n == 1L) stop("boom")
    real(...)
  }
  do.call(testthat::local_mocked_bindings,
          c(stats::setNames(list(stopper), inner), list(.package = "mebr")))
  warned <- character(0)
  withCallingHandlers(
    suppressMessages(get(batch, envir = asNamespace("mebr"))(data)),
    warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  warned
}

test_that("a step that stops records its error, warns as it did, and carries on", {
  # DS stops, OK goes through the real function: the other dataset is untouched,
  # the warning is the one the step always gave, and the record names the step
  # and the dataset.
  sheets <- function() list(Metadata = data.frame(x = 1), Timeseries = data.frame(y = 1))
  two <- list(DS = sheets(), OK = sheets())
  # step as recorded = c(the batch function, the function it calls per dataset)
  table <- list(
    validate_microclimate = c("validate_microclimate_batch", "validate_microclimate"),
    validate_sensor_length = c("validate_sensor_length_batch", "validate_sensor_length"),
    validate_soil_moisture_unit = c("validate_soil_moisture_unit_batch", "validate_soil_moisture_unit"),
    validate_temperature = c("validate_temperature_batch", "validate_temperature"),
    validate_habitat = c("validate_habitat_batch", "validate_habitat"),
    validate_licence = c("validate_licence_batch", "validate_licence"),
    validate_date_order = c("validate_date_order_batch", "validate_date_order"),
    normalise_na_sentinels = c("normalise_na_sentinels_batch", "normalise_na_sentinels_one"),
    normalise_mojibake = c("normalise_mojibake_batch", "normalise_mojibake_one"),
    derive_date_components = c("derive_date_components_batch", "derive_date_components"),
    canonicalise_time = c("canonicalise_time_batch", "canonicalise_time_sheet"),
    canonicalise_meta_id = c("canonicalise_meta_id_batch", "canonicalise_meta_id"),
    canonicalise_logger_type = c("canonicalise_logger_type_batch", "canonicalise_logger_type"),
    collapse_duplicate_timeseries_rows = c("collapse_duplicate_timeseries_rows_batch",
                                           "collapse_duplicate_timeseries_rows"),
    drop_empty_timeseries_rows = c("drop_empty_timeseries_rows_batch",
                                   "drop_empty_timeseries_rows"),
    recover_ymd_from_excel_date = c("recover_ymd_from_excel_date_batch",
                                    "recover_ymd_from_excel_date"))
  for (step in names(table)) {
    .check_errors_reset()
    warned <- run_stopping_step(table[[step]][1], table[[step]][2], two)
    recs <- .check_errors_take()
    expect_length(recs, 1L)
    if (length(recs) != 1L) next
    expect_identical(recs[[1]]$check, step, info = step)
    expect_identical(recs[[1]]$id, "DS", info = step)
    expect_identical(recs[[1]]$message, "boom", info = step)
    expect_true(any(grepl("boom", warned, fixed = TRUE) & grepl("DS", warned, fixed = TRUE)),
                info = step)
  }
})

test_that("a stopped conflict step is still the Critical it was, and is recorded", {
  .check_errors_reset()
  withr::defer(.check_errors_reset())
  testthat::local_mocked_bindings(
    ts_conflict_step_dataset = function(...) stop("boom"), .package = "mebr")
  sheets <- list(Metadata = data.frame(x = 1), Timeseries = data.frame(y = 1))
  out <- suppressWarnings(suppressMessages(
    mebr:::ts_conflict_step_batch(list(DS = sheets), verbose = FALSE)))
  expect_identical(out$results$DS$flag$flag, "TS_VALUE_CONFLICT")
  expect_identical(out$results$DS$flag$severity, "CRITICAL")
  recs <- .check_errors_take()
  expect_length(recs, 1L)
  expect_identical(recs[[1]]$check, "ts_conflict_step")
  expect_identical(recs[[1]]$id, "DS")
})

# ---- in the app: the container log -------------------------------------------

# A copy of the package with `code` added at the end of R/<file>, which the app's
# worker loads (it loads whatever MEBR_DEV_PKG names). The worker is another
# process, so a mock in this one cannot reach it.
local_patched_pkg <- function(file, code, env = parent.frame()) {
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  skip_if_not(file.exists(file.path(root, "DESCRIPTION")))
  dst <- withr::local_tempdir(.local_envir = env)
  for (d in c("R", "inst")) file.copy(file.path(root, d), dst, recursive = TRUE)
  file.copy(file.path(root, c("DESCRIPTION", "NAMESPACE")), dst)
  cat("\n", code, "\n", sep = "", file = file.path(dst, "R", file), append = TRUE)
  withr::local_envvar(MEBR_DEV_PKG = dst, .local_envir = env)
  dst
}

app_check <- function(fx) {
  got <- new.env()
  got$err <- capture.output(type = "message", shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = basename(fx), size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "validate run did not finish before the timeout")
    got$verdicts <- rv$verdicts
    got$flags <- rv$flags
  }))
  got
}

test_that("a check that stops: one [mebr-check] line in the log, checks_failed=1, nothing else moves", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  local_app_worker()

  # The file as it is: no line, a count of 0.
  base <- app_check(fx)
  expect_length(grep("[mebr-check]", base$err, fixed = TRUE), 0L)
  run0 <- grep("[mebr-run]", base$err, fixed = TRUE, value = TRUE)
  expect_length(run0, 1L)
  expect_match(run0, " checks_failed=0 version=", fixed = TRUE)

  # The same file, with one validator that stops in the worker.
  local_patched_pkg("validate_habitat.R", paste0(
    "validate_habitat <- function(...) stop(\"boom for jane@example.org, id 20261025123\")"))
  hit <- app_check(fx)

  chk <- grep("[mebr-check]", hit$err, fixed = TRUE, value = TRUE)
  expect_length(chk, 1L)
  fp <- .mdb_file_fingerprint(fx)
  expect_match(chk, paste0(
    "^\\[mebr-check\\] time=[^ ]+ ref=MDB-[0-9]{8}-[0-9]{6}-[0-9a-f]{4} fp=", fp,
    " check=validate_habitat error=boom for <removed> id <removed> version=",
    as.character(utils::packageVersion("mebr")), "$"))
  # (The reference holds today's date, so look for the number in the error's own
  # part of the line.)
  expect_false(grepl("jane", chk))
  expect_false(grepl("error=.*20261025", chk))
  expect_false(grepl("ExamplePass|id=", chk))        # no dataset id, no file name

  run1 <- grep("[mebr-run]", hit$err, fixed = TRUE, value = TRUE)
  expect_length(run1, 1L)
  expect_match(run1, " run=check verdict=PASS ", fixed = TRUE)
  expect_match(run1, " checks_failed=1 version=", fixed = TRUE)
  # The same reference and fingerprint on the error line and on the run's line.
  tok <- function(x, k) sub(paste0(".* ", k, "=([^ ]+) .*"), "\\1", x)
  expect_identical(tok(chk, "ref"), tok(run1, "ref"))
  expect_identical(tok(chk, "fp"), tok(run1, "fp"))
  # The error line comes before the run's own line.
  expect_lt(grep("[mebr-check]", hit$err, fixed = TRUE),
            grep("[mebr-run]", hit$err, fixed = TRUE))

  # Same verdict, same findings: recording the error moved nothing.
  expect_identical(hit$verdicts, base$verdicts)
  expect_identical(hit$flags, base$flags)
})

# ---- the reference: one for each upload, on every line of its attempt ----------

test_that("a reference is MDB-YYYYMMDD-HHMMSS-xxxx, and two made in the same second differ", {
  t0 <- as.POSIXct("2026-10-25 09:30:05", tz = "UTC")
  r <- .mdb_new_reference(t0)
  expect_match(r, "^MDB-20261025-093005-[0-9a-f]{4}$")
  expect_true(.mdb_is_reference(r))
  # A few hundred in one second: all different (four hex characters alone would
  # collide now and then, so the process keeps the ones it made in that second).
  many <- vapply(1:500, function(i) .mdb_new_reference(t0), "")
  expect_true(all(grepl("^MDB-20261025-093005-[0-9a-f]{4}$", many)))
  expect_false(anyDuplicated(c(r, many)) > 0)
  # And the clock decides the rest: another second, another stamp.
  expect_match(.mdb_new_reference(t0 + 1), "^MDB-20261025-093006-[0-9a-f]{4}$")
  # Without a time, the reference takes the server's local time. A string in
  # another format, e.g., ERR-20261025-093005, is not a reference.
  expect_match(.mdb_new_reference(), "^MDB-[0-9]{8}-[0-9]{6}-[0-9a-f]{4}$")
  expect_false(.mdb_is_reference("ERR-20261025-093005"))
  expect_false(.mdb_is_reference(NA_character_))
})

test_that("making a reference leaves the random number stream alone", {
  # A caller who set a seed relies on the stream; the reference must not use it.
  set.seed(42); a <- stats::runif(3)
  set.seed(42); .mdb_new_reference(); .mdb_new_reference(); b <- stats::runif(3)
  expect_identical(a, b)
})

test_that(".mdb_run_reference() is the reference the worker was handed, or NULL", {
  expect_null(.mdb_run_reference())
  withr::with_options(list(mebr.run_reference = "MDB-20261025-093005-ab12"),
                      expect_identical(.mdb_run_reference(), "MDB-20261025-093005-ab12"))
  for (bad in list(NA_character_, "", "  ", c("a", "b"), 1L, NULL))
    withr::with_options(list(mebr.run_reference = bad), expect_null(.mdb_run_reference()))
  expect_null(.mdb_run_reference())
})

test_that("the worker is handed the run's reference, and a text made there can quote it", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  local_app_worker()
  seen <- withr::local_tempfile(fileext = ".txt")
  # A check, in the worker's copy of the package, that writes the reference it
  # sees (to a file the test names) and then stops, so the run leaves its
  # [mebr-check] line too.
  local_patched_pkg("validate_habitat.R", paste0(
    "validate_habitat <- function(...) {\n",
    "  cat(format(.mdb_run_reference()), \"\\n\", file = ", deparse(seen), ", append = TRUE)\n",
    "  stop(\"boom\")\n",
    "}"))
  got <- new.env()
  got$err <- capture.output(type = "message", shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = basename(fx), size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "validate run did not finish before the timeout")
    # The persistent worker is still there: it holds no reference between calls.
    got$between <- ensure_worker()$run(function() getOption("mebr.run_reference"))
    got$run_ref <- rv$run_ref
  }))
  run <- grep("[mebr-run]", got$err, fixed = TRUE, value = TRUE)
  chk <- grep("[mebr-check]", got$err, fixed = TRUE, value = TRUE)
  expect_length(run, 1L)
  expect_length(chk, 1L)
  ref <- sub(".* ref=([^ ]+) .*", "\\1", run)
  expect_match(ref, "^MDB-[0-9]{8}-[0-9]{6}-[0-9a-f]{4}$")
  # What the worker saw is what the main process logs.
  expect_identical(trimws(readLines(seen, warn = FALSE)), ref)
  expect_identical(got$run_ref, ref)
  expect_match(chk, paste0(" ref=", ref, " "), fixed = TRUE)
  expect_null(got$between)
})

# ---- the fingerprint of the uploaded file(s) -----------------------------------

test_that("the fingerprint is the first 12 characters of the SHA-256 of the bytes", {
  d <- withr::local_tempdir()
  a <- file.path(d, "a.bin"); writeBin(charToRaw("hello world\n"), a)
  # sha256 of "hello world\n" is a948904f2f0f479b8f8197694b30184b0d2ed1c1cd2a1ec0fb85d299a192a447
  expect_identical(.mdb_file_fingerprint(a), "a948904f2f0f")
  expect_true(.mdb_is_fingerprint(.mdb_file_fingerprint(a)))
  # An empty file has the well-known hash of nothing.
  e <- file.path(d, "empty.bin"); file.create(e)
  expect_identical(.mdb_file_fingerprint(e), "e3b0c44298fc")
  # The bytes, not the name: a copy under another name has the same fingerprint,
  # and one byte different has another.
  b <- file.path(d, "Jane Doe \u00e9.xlsx"); file.copy(a, b)
  expect_identical(.mdb_file_fingerprint(b), "a948904f2f0f")
  c1 <- file.path(d, "c.bin"); writeBin(charToRaw("hello world!"), c1)
  expect_false(identical(.mdb_file_fingerprint(c1), "a948904f2f0f"))
})

test_that("the fingerprint of several files does not depend on their order", {
  d <- withr::local_tempdir()
  p <- file.path(d, c("one.bin", "two.bin", "three.bin"))
  writeBin(charToRaw("first file"), p[1])
  writeBin(charToRaw("second file"), p[2])
  writeBin(charToRaw("third file"), p[3])
  fp <- .mdb_file_fingerprint(p)
  expect_true(.mdb_is_fingerprint(fp))
  expect_identical(.mdb_file_fingerprint(p[c(3, 1, 2)]), fp)
  expect_identical(.mdb_file_fingerprint(rev(p)), fp)
  # Defined as: the SHA-256 of the per-file hashes, sorted and joined with no
  # separator, first 12 characters (worked out here with another implementation).
  hs <- vapply(p, function(f) digest::digest(f, algo = "sha256", file = TRUE), "",
               USE.NAMES = FALSE)
  want <- substr(digest::digest(paste(sort(hs, method = "radix"), collapse = ""),
                                algo = "sha256", serialize = FALSE), 1L, 12L)
  expect_identical(fp, want)
  # Different files give a different one, and so does a different number of them.
  expect_false(identical(.mdb_file_fingerprint(p[1:2]), fp))
  expect_false(identical(.mdb_file_fingerprint(p[1]), .mdb_file_fingerprint(p[1:2])))
})

test_that("a file that cannot be read gives no fingerprint, and the line says '-'", {
  d <- withr::local_tempdir()
  a <- file.path(d, "a.bin"); writeBin(charToRaw("x"), a)
  expect_true(is.na(.mdb_file_fingerprint(file.path(d, "missing.bin"))))
  expect_true(is.na(.mdb_file_fingerprint(c(a, file.path(d, "missing.bin")))))
  expect_true(is.na(.mdb_file_fingerprint(character(0))))
  expect_true(is.na(.mdb_file_fingerprint(NA_character_)))
  expect_identical(.mdb_log_fp_token(NA_character_), "-")
  expect_identical(.mdb_log_fp_token("ABCDEF123456"), "-")      # only lower-case hex
  expect_identical(.mdb_log_fp_token("0123456789ab"), "0123456789ab")
})

# ---- the log file ---------------------------------------------------------------
# Every [mebr-run], [mebr-check] and [mebr-peek] line is also appended to the file
# MEBR_APP_LOG_FILE names, so it outlives a container that is replaced
# (R/app_logfile.R).

test_that("the file is named by the variable, else the option, else there is none", {
  expect_null(.app_log_file_setting(env = "", opt = NULL))
  expect_null(.app_log_file_setting(env = "  ", opt = NA_character_))
  expect_identical(.app_log_file_setting(env = "/logs/a.log", opt = NULL), "/logs/a.log")
  expect_identical(.app_log_file_setting(env = "", opt = "/logs/b.log"), "/logs/b.log")
  # The variable wins, as MEBR_APP_ASYNC_PEEK does over its option.
  expect_identical(.app_log_file_setting(env = "/logs/a.log", opt = "/logs/b.log"),
                   "/logs/a.log")
  withr::with_envvar(c(MEBR_APP_LOG_FILE = "/logs/c.log"),
                     expect_identical(.app_log_file_setting(), "/logs/c.log"))
  # mdb_run_app() reads it where it reads its other settings, and hands it on.
  src <- paste(deparse(mdb_run_app), collapse = "\n")
  expect_match(src, "mebr.app_log_file = .app_log_file_setting()", fixed = TRUE)
})

test_that("with a file named, every line goes to stderr and to the file, one line each, in UTF-8", {
  d <- withr::local_tempdir()
  f <- file.path(d, "app.log")
  withr::local_options(mebr.app_log_file = f)
  t0 <- as.POSIXct("2026-10-25 09:30:00", tz = "UTC")
  err <- capture.output(type = "message", {
    .app_log_run("validate", "PASS", reference = "MDB-20261025-093000-ab12",
                 fingerprint = "0123456789ab", version = "9.9.9", time = t0)
    .app_log_check_errors(list(list(check = "validate_habitat", id = "DS",
                                    message = "boom \u00e9", time = t0)),
                          reference = "MDB-20261025-093000-ab12",
                          fingerprint = "0123456789ab")
    .app_log_peek(list(outcome = "ok", n = 1L, bytes = 2 * 1024^2, secs = 1.5,
                       peak_bytes = NA_real_, est_outcome = "off",
                       ref = "MDB-20261025-093000-ab12", fp = "0123456789ab"))
  })
  expect_length(err, 3L)
  # The file holds the same three lines, in order, nothing else.
  got <- readLines(f, encoding = "UTF-8", warn = FALSE)
  expect_identical(got, err)
  expect_match(got[1], "^\\[mebr-run\\] ")
  expect_match(got[2], "^\\[mebr-check\\] ")
  expect_match(got[3], "^\\[mebr-peek\\] ")
  expect_true(all(grepl(" ref=MDB-20261025-093000-ab12 fp=0123456789ab ", got, fixed = TRUE)))
  # UTF-8 bytes, whatever the locale: the e-acute is the two bytes c3 a9.
  bytes <- readBin(f, "raw", file.size(f))
  expect_true(any(bytes[-length(bytes)] == as.raw(0xc3) & bytes[-1] == as.raw(0xa9)))
  expect_identical(bytes[length(bytes)], as.raw(0x0a))
  # Appended, not replaced.
  capture.output(type = "message", .app_log_run("generate", "FAIL", version = "9.9.9"))
  expect_length(readLines(f, warn = FALSE), 4L)
})

test_that("a line is one line in the file whatever it is given", {
  f <- withr::local_tempfile(fileext = ".log")
  withr::local_options(mebr.app_log_file = f)
  capture.output(type = "message", .app_log_write("[mebr-run] first\nsecond\r\nthird"))
  expect_identical(readLines(f, warn = FALSE), "[mebr-run] first second third")
})

test_that("with no file named nothing is written beyond stderr", {
  d <- withr::local_tempdir()
  withr::local_options(mebr.app_log_file = NULL)
  before <- list.files(d, all.files = TRUE, recursive = TRUE)
  err <- capture.output(type = "message", {
    .app_log_run("validate", "PASS", version = "9.9.9")
    .app_log_peek(list(outcome = "ok", n = 1L, bytes = 1, secs = 1, peak_bytes = NA_real_,
                       est_outcome = "off"))
  })
  expect_length(err, 2L)
  expect_identical(list.files(d, all.files = TRUE, recursive = TRUE), before)
  # And launching without one says nothing about a file.
  expect_null(.app_log_file_announce(NULL))
  expect_silent(.app_log_file_announce(NULL))
})

test_that("the file is renamed to .1 when it is over the limit, replacing an older one", {
  d <- withr::local_tempdir()
  f <- file.path(d, "app.log")
  withr::local_options(mebr.app_log_file = f, mebr.app_log_max_bytes = 100)
  n <- 0L
  put <- function() {
    n <<- n + 1L
    capture.output(type = "message", .app_log_write(sprintf("[mebr-run] line %02d %s", n, strrep("x", 20))))
  }
  # Each line is 40 bytes with its newline: the third takes the file to 120, over
  # the limit, and the fourth finds it so and starts a new file.
  for (i in 1:3) put()
  expect_identical(list.files(d), "app.log")
  expect_identical(file.size(f), 3 * 40)
  put()
  expect_setequal(list.files(d), c("app.log", "app.log.1"))
  expect_identical(readLines(f, warn = FALSE), paste0("[mebr-run] line 04 ", strrep("x", 20)))
  expect_length(readLines(paste0(f, ".1"), warn = FALSE), 3L)
  expect_match(readLines(paste0(f, ".1"), warn = FALSE)[1], "line 01", fixed = TRUE)
  # The next rotation replaces the older .1: only the newest two files remain.
  for (i in 1:6) put()
  expect_setequal(list.files(d), c("app.log", "app.log.1"))
  expect_match(readLines(paste0(f, ".1"), warn = FALSE)[1], "line 0[4-9]", perl = TRUE)
  expect_false(any(grepl("line 01", readLines(paste0(f, ".1"), warn = FALSE), fixed = TRUE)))
  # No line is lost between the two files, bar the ones the older .1 held.
  all_lines <- c(readLines(paste0(f, ".1"), warn = FALSE), readLines(f, warn = FALSE))
  expect_identical(all_lines, sprintf("[mebr-run] line %02d %s", sort(as.integer(
    sub(".* line ([0-9]+) .*", "\\1", all_lines))), strrep("x", 20)))
})

test_that("the limit is 20 MB unless the option says otherwise", {
  expect_identical(.APP_LOG_MAX_BYTES, 20 * 1024^2)
  d <- withr::local_tempdir()
  f <- file.path(d, "app.log")
  withr::local_options(mebr.app_log_file = f)
  capture.output(type = "message", .app_log_write("[mebr-run] a"))
  # A file just over 20 MB is started afresh.
  con <- file(f, "ab"); writeBin(raw(21 * 1024^2), con); close(con)
  capture.output(type = "message", .app_log_write("[mebr-run] b"))
  expect_setequal(list.files(d), c("app.log", "app.log.1"))
  expect_identical(readLines(f, warn = FALSE), "[mebr-run] b")
  # A nonsense limit falls back to the default rather than failing.
  withr::local_options(mebr.app_log_max_bytes = "lots")
  expect_no_error(capture.output(type = "message", .app_log_write("[mebr-run] c")))
  expect_identical(readLines(f, warn = FALSE), c("[mebr-run] b", "[mebr-run] c"))
})

test_that("a log file that cannot be written never reaches the session", {
  d <- withr::local_tempdir()
  # A folder that is not there, a folder where the file should be, and a file
  # where a folder should be.
  dir.create(file.path(d, "isdir.log"))
  writeLines("x", file.path(d, "blocker"))
  for (bad in c(file.path(d, "no", "such", "dir", "app.log"), file.path(d, "isdir.log"),
                file.path(d, "blocker", "app.log"))) {
    withr::local_options(mebr.app_log_file = bad)
    got <- NULL
    expect_no_error(expect_no_warning(
      err <- capture.output(type = "message", got <- .app_log_run("validate", "PASS", version = "9.9.9"))))
    # The line still went to stderr, and the run line was returned as ever.
    expect_length(err, 1L)
    expect_match(err, "^\\[mebr-run\\] ")
    expect_identical(got, err)
    expect_no_error(expect_no_warning(capture.output(type = "message",
      .app_log_check_errors(list(list(check = "c", id = "i", message = "m", time = Sys.time()))))))
    expect_no_error(expect_no_warning(capture.output(type = "message",
      .app_log_peek(list(outcome = "ok", n = 1L, bytes = 1, secs = 1, peak_bytes = NA_real_,
                         est_outcome = "off")))))
  }
  # The folder that is not there was not made for it.
  expect_false(dir.exists(file.path(d, "no")))
})

test_that("launching with a file says where it goes, and whether it can be written", {
  d <- withr::local_tempdir()
  f <- file.path(d, "app.log")
  msg <- testthat::capture_messages(ok <- .app_log_file_announce(f))
  expect_true(ok)
  expect_match(msg, "also written to", fixed = TRUE)
  expect_true(file.exists(f))                       # made, empty, to prove the folder
  expect_identical(file.size(f), 0)
  msg2 <- testthat::capture_messages(
    ok2 <- .app_log_file_announce(file.path(d, "no", "app.log")))
  expect_false(ok2)
  expect_match(msg2, "cannot write to the run log file", fixed = TRUE)
  expect_match(msg2, "container log only", fixed = TRUE)
})
