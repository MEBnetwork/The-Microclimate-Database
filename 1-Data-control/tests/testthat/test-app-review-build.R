# The report-only builds after an answer has been applied.
#
# "Not sure" on the sensor height unit and "I don't know" on a unit both offer
# the report and workbook instead of a package. Once an answer is applied, they
# build the report on the data with those answers, still without a package;
# before any Apply, they build it on the data as sent. Otherwise, after an Apply
# the report would leave out the answers already given, and its result would
# replace the screen those answers produced: e.g., a submitter who had answered
# the unit question and reached a pass would be shown the unit Critical again.

skip_if_not_installed("shiny")

# The record's scope line for a report built with changes applied (the answers
# kept after an Apply, or a coordinate answer confirmed without an Apply), and
# for a report on the data as sent. The workbook's data sheets keep the cells as
# submitted, so only the findings follow the applied changes.
SCOPE_APPLIED <- paste("No package was built. The report and workbook give the findings for",
                       "your data with the changes you chose applied. The workbook's sheets",
                       "still show your data as you sent it.")
SCOPE_AS_SENT <- "No package was built. The report and workbook describe your data as you sent it."

# The worker loads the package source when it is there, like the app in
# development, so these runs exercise this checkout rather than an older install.
local_review_worker <- function(env = parent.frame()) {
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  if (file.exists(file.path(root, "DESCRIPTION")))
    withr::local_envvar(MEBR_DEV_PKG = root, .local_envir = env)
  else skip_if_not("mebr" %in% rownames(installed.packages()))
  withr::local_options(mebr.temp_root = withr::local_tempdir(.local_envir = env),
                       .local_envir = env)
}

criticals <- function(fl) if (is.data.frame(fl) && nrow(fl))
  sort(unique(fl$flag_code[toupper(fl$severity) == "CRITICAL"])) else character(0)

# ExamplePass with its one temperature sensor's unit left empty. The check fails
# on the empty unit and asks for it; answering Celsius makes it pass.
blank_unit_fixture <- function() {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  wb <- openxlsx::loadWorkbook(fx)
  j  <- which(names(readxl::read_excel(fx, sheet = "Metadata",
                                       col_types = "text")) == "Unit")
  openxlsx::writeData(wb, "Metadata", x = "", startCol = j, startRow = 2,
                      colNames = FALSE)
  p <- tempfile(fileext = ".xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}

# The same with a second sensor, a soil moisture probe declared in Celsius, so
# the check asks two unit questions: one the submitter can answer, one they
# cannot.
two_units_fixture <- function() {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  wb <- openxlsx::loadWorkbook(fx)
  md <- openxlsx::read.xlsx(wb, sheet = "Metadata", check.names = FALSE,
                            sep.names = " ")
  ts <- openxlsx::read.xlsx(wb, sheet = "Raw time series data",
                            check.names = FALSE, sep.names = " ")
  md$Unit <- NA_character_
  sm <- md
  sm$Raw_data_identifier <- "DemoPlot1_SoilMoisture"
  sm$Sensor_code <- "Moisture"
  sm$Microclimate_measurement <- "Soil_moisture"
  sm$Unit <- "CELSIUS"
  sm$Sensor_height <- -6
  ts2 <- ts
  ts2$Raw_data_identifier <- "DemoPlot1_SoilMoisture"
  ts2[[ncol(ts2)]] <- as.numeric(ts2[[ncol(ts2)]]) * 100
  openxlsx::writeData(wb, "Metadata", rbind(md, sm), startRow = 1, colNames = TRUE)
  openxlsx::writeData(wb, "Raw time series data", rbind(ts, ts2), startRow = 1,
                      colNames = TRUE)
  p <- tempfile(fileext = ".xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}

upload <- function(session, p, name)
  session$setInputs(file = data.frame(name = name, size = file.size(p), type = "",
                                      datapath = p, stringsAsFactors = FALSE))


test_that("the report-only build says whether the answers were applied", {
  rec <- function(...) {
    r <- mebr:::.app_submitter_confirmations(list(), function(id) NULL,
                                             review = TRUE, ...)
    Filter(function(e) identical(e$class, "scope"), r)[[1]]$asked
  }
  expect_identical(rec(), SCOPE_AS_SENT)
  kept <- rec(keep_answers = TRUE,
              unit_answers = c("TEMPERATURE|blank" = "CELSIUS"))
  expect_identical(kept, SCOPE_APPLIED)
  expect_false(grepl("describe your data", kept, fixed = TRUE))
})

test_that("the report-only switch skips the archive and nothing else", {
  # It must not be a resume key: it changes no check result, so a report built
  # on the answers the state was checked with resumes like a package build.
  dir <- withr::local_tempdir(); out <- withr::local_tempdir()
  file.copy(testthat::test_path("fixtures", "ExamplePass.xlsx"),
            file.path(dir, "ExamplePass.xlsx"))
  before <- mebr:::.mdb_resume_inputs(mdb_config(dir, out, validate_only = TRUE))
  cfg <- mdb_config(dir, out, review_only = TRUE)
  expect_true(cfg$review_only)
  expect_false(cfg$geo_review_as_submitted)
  expect_true(mebr:::.mdb_check_run_inputs(before, cfg))

  # And a resumed build hands it to the export, then restores it.
  seen <- new.env()
  testthat::local_mocked_bindings(
    phase_assemble = function(state, columns) state,
    phase_export = function(state, output_dir) {
      seen$review_only <- getOption("mebr.review_only")
      seen$as_sent <- getOption("mebr.geo_review_as_submitted")
      state
    },
    phase_report = function(state, ...) state,
    print_run_summary = function(...) invisible(NULL),
    .package = "mebr")
  suppressMessages(run_build(list(run_inputs = before), cfg))
  expect_true(seen$review_only)
  expect_false(seen$as_sent)
  expect_false(isTRUE(getOption("mebr.review_only")))
})

test_that("'Not sure' on the height unit keeps a unit answer already applied (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "readxl", "withr"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_review_worker()
  p <- blank_unit_fixture()
  got <- new.env()
  shiny::testServer(app_server, {
    upload(session, p, "ExamplePass.xlsx")
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the check did not finish")
    got$checked <- unname(rv$verdicts)
    session$setInputs(verify_unit_1 = "CELSIUS")
    session$setInputs(verify_apply = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the re-check did not finish")
    got$applied <- unname(rv$verdicts)
    got$has_heights <- rv$has_heights
    session$setInputs(heights_unit = "unsure")
    session$setInputs(heights_review_only = 1)
    expect_true(pump_until(session, function() run_finished(rv) && !is.null(rv$dl_kind),
                           max_real_secs = 400),
                info = "the report build did not finish")
    got$built <- unname(rv$verdicts)
    got$criticals <- criticals(rv$flags)
    got$dl_kind <- rv$dl_kind
    got$archives <- list.files(rv$run_dir, "-BEXIS[.]zip$", recursive = TRUE)
    got$log <- rv$log
    got$record <- rv$confirmations
    session$close()
  })
  expect_identical(got$checked, "FAIL")
  expect_identical(got$applied, "PASS")
  expect_true(got$has_heights)
  # The report describes the pass the screen showed, not the file as sent: the
  # unit Critical the answer resolved does not come back.
  expect_identical(got$built, "PASS")
  expect_identical(got$criticals, character(0))
  # Still no package.
  expect_identical(got$dl_kind, "revision")
  expect_length(got$archives, 0L)
  expect_true(any(grepl("review-only - no submittable archive", got$log, fixed = TRUE)))
  # And the record says so.
  topics <- vapply(got$record, `[[`, "", "topic")
  expect_true("Measurement units" %in% topics)
  scope <- Filter(function(e) identical(e$class, "scope"), got$record)
  expect_identical(scope[[1]]$asked, SCOPE_APPLIED)
})

test_that("'I don't know' on a unit keeps the unit answered in an earlier step (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "readxl", "withr"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_review_worker()
  p <- two_units_fixture()
  got <- new.env()
  shiny::testServer(app_server, {
    upload(session, p, "TwoUnits.xlsx")
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the check did not finish")
    got$checked <- criticals(rv$flags)
    meas <- vapply(rv$unit_detections, `[[`, "", "measurement")
    # The temperature unit is answered; the soil moisture one is not known.
    do.call(session$setInputs, stats::setNames(list("CELSIUS", "unknown"),
      sprintf("verify_unit_%d", c(which(meas == "TEMPERATURE"),
                                  which(meas == "SOIL_MOISTURE")))))
    session$setInputs(verify_apply = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the re-check did not finish")
    got$applied <- criticals(rv$flags)
    got$left <- vapply(rv$unit_detections, `[[`, "", "measurement")
    session$setInputs(verify_unit_1 = "unknown")
    got$footer <- paste(unlist(output$verify_footer), collapse = " ")
    session$setInputs(unit_review_only = 1)
    expect_true(pump_until(session, function() run_finished(rv) && !is.null(rv$dl_kind),
                           max_real_secs = 400),
                info = "the report build did not finish")
    got$built <- criticals(rv$flags)
    got$dl_kind <- rv$dl_kind
    session$close()
  })
  expect_true(all(c("MC_UNIT_MISSING", "MC_UNIT_MEASUREMENT_MISMATCH") %in% got$checked))
  expect_false("MC_UNIT_MISSING" %in% got$applied)
  expect_identical(got$left, "SOIL_MOISTURE")
  expect_match(got$footer, "unit_review_only")
  # The answer given in the earlier step is still in the report's data; only the
  # question nobody could answer is left.
  expect_false("MC_UNIT_MISSING" %in% got$built)
  expect_true("MC_UNIT_MEASUREMENT_MISMATCH" %in% got$built)
  expect_identical(got$dl_kind, "revision")
})

# Stand in for the worker. launch_run() hands every run to whatever
# ensure_worker() returns, so a stand-in that keeps the arguments shows what a
# run was given without running it. The poller then finds no worker and clears
# the run.
local_args_worker <- function(launch_run, got) {
  assign("ensure_worker", function() list(call = function(func, args) {
    got$args <- args
    invisible(NULL)
  }), envir = environment(launch_run))
}

# Fire one report-only build and return what the run was handed.
fire_review <- function(session, rv, got, id, n = 1) {
  got$args <- NULL
  do.call(session$setInputs, stats::setNames(list(n), id))
  session$flushReact()
  got$args
}

test_that("before any Apply the report-only builds leave the answers waiting on Apply out", {
  # Nothing to keep yet, and the data without the answers waiting on Apply is what
  # the "Build the report and workbook first" route promises. A coordinate
  # decision is made without an Apply, and counts in every build, these ones too:
  # it is applied in them, and the record says so. With none made, the coordinates
  # stay as sent.
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  ids <- c("review_as_submitted", "heights_review_only", "unit_review_only",
           "route_review_build")
  shiny::testServer(app_server, {
    upload(session, fx, "ExamplePass.xlsx")
    local_args_worker(launch_run, got)
    rv$verdicts <- c(ExamplePass = "PASS")
    rv$flags <- data.frame(sheet = "Metadata", flag_code = "GEO_LATLON_SWAP",
                           severity = "Major", stringsAsFactors = FALSE)
    # No decision made: the coordinates are reported as sent, as before.
    for (id in ids)
      got[[paste0("open_", id)]] <- fire_review(session, rv, got, id)
    # The decision made: the report applies it.
    rv$geo_decision <- "swapped"
    for (id in ids)
      got[[id]] <- fire_review(session, rv, got, id, 2)
    # Once an answer is applied, the same build keeps it, the coordinate choice
    # included.
    rv$unit_answers <- c("TEMPERATURE|blank" = "CELSIUS")
    got$kept <- fire_review(session, rv, got, "heights_review_only", 3)
    session$close()
  })
  for (id in ids) {
    # The decision made: applied; the answers waiting on Apply are not.
    a <- got[[id]]
    expect_false(is.null(a), info = id)
    expect_false(a$geo_review, info = id)
    expect_true(a$review_only, info = id)
    expect_true(a$apply_swap, info = id)
    expect_null(a$unit_answers, info = id)
    expect_null(a$sensor_height_convert, info = id)
    scope <- Filter(function(e) identical(e$class, "scope"),
                    a$submitter_confirmations)
    expect_identical(scope[[1]]$asked, SCOPE_APPLIED, info = id)
    expect_false(grepl("describe your data", scope[[1]]$asked, fixed = TRUE), info = id)
    geo <- Filter(function(e) identical(e$topic, "Coordinates"), a$submitter_confirmations)
    expect_length(geo, 1L)
    expect_identical(geo[[1]]$class, "changed_on_request", info = id)
    expect_false(any(grepl("as you sent them", unlist(geo), fixed = TRUE)), info = id)
    # None made: as sent.
    b <- got[[paste0("open_", id)]]
    expect_true(b$geo_review, info = id)
    expect_false(b$apply_swap, info = id)
    scope <- Filter(function(e) identical(e$class, "scope"),
                    b$submitter_confirmations)
    expect_identical(scope[[1]]$asked, SCOPE_AS_SENT, info = id)
    expect_length(Filter(function(e) identical(e$topic, "Coordinates"),
                         b$submitter_confirmations), 0L)
  }
  expect_false(got$kept$geo_review)
  expect_true(got$kept$review_only)
  expect_true(got$kept$apply_swap)
  expect_identical(got$kept$unit_answers, c("TEMPERATURE|blank" = "CELSIUS"))
})

# The record handed to a build says what kind of build it is. Only one scope
# note may stand in it, the one for the build in hand. Otherwise, the note of an
# earlier report build that never finished (cancelled, or failed) would stay
# behind, and since the record is deduplicated on class, topic, subject and
# answer, a later report build with the answers kept would lose its own note to
# the stale "as you sent it".
scope_notes <- function(a) vapply(Filter(function(e) identical(e$class, "scope"),
                                         a$submitter_confirmations),
                                  `[[`, "", "asked")

test_that("a report build after an unfinished one carries its own scope note", {
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    upload(session, fx, "ExamplePass.xlsx")
    local_args_worker(launch_run, got)
    rv$verdicts <- c(ExamplePass = "PASS")
    # Before any Apply: the report on the data as sent. The stand-in worker
    # returns nothing, so this build never finishes.
    got$as_sent <- fire_review(session, rv, got, "heights_review_only")
    got$unfinished <- is.null(rv$dl_kind) && is.null(rv$proc)
    # An answer applied, then the report again: now with the answers kept.
    rv$unit_answers <- c("TEMPERATURE|blank" = "CELSIUS")
    got$kept <- fire_review(session, rv, got, "heights_review_only", 2)
    # And a package build after that, which is no report-only build at all.
    rv$geo_decision <- NULL
    session$setInputs(heights_unit = "cm")
    got$args <- NULL
    session$setInputs(generate = 1)
    session$flushReact()
    got$package <- got$args
    session$close()
  })
  expect_true(got$unfinished)
  expect_identical(scope_notes(got$as_sent),
    "No package was built. The report and workbook describe your data as you sent it.")
  expect_identical(length(scope_notes(got$kept)), 1L)
  expect_identical(scope_notes(got$kept), SCOPE_APPLIED)
  expect_false(is.null(got$package))
  expect_false(got$package$review_only)
  expect_length(scope_notes(got$package), 0L)
})

test_that("merging a build's record keeps one scope note, in place", {
  e <- function(cls, ans, asked = ans)
    list(class = cls, topic = cls, subject = "", answer = ans, asked = asked)
  sent <- e("scope", "The report and workbook only", "as you sent it")
  kept <- e("scope", "The report and workbook only", SCOPE_APPLIED)
  unit <- e("changed_on_request", "Degrees Celsius")
  merge <- mebr:::.app_merge_confirmations
  rec <- merge(NULL, list(sent, unit), build = TRUE)
  expect_identical(rec, list(sent, unit))
  # The same build again (a retry) changes nothing, order included.
  expect_identical(merge(rec, list(sent, unit), build = TRUE), rec)
  # A later report build replaces the note where it stood.
  expect_identical(merge(rec, list(kept, unit), build = TRUE), list(kept, unit))
  # A package build has no note, so the stale one goes.
  expect_identical(merge(rec, list(unit), build = TRUE), list(unit))
  # An Apply is not a build: it leaves the note alone and adds its answers.
  sheet <- e("changed_on_request", "Yes")
  expect_identical(merge(rec, list(sheet)), list(sent, unit, sheet))
  # Nothing recorded stays nothing.
  expect_null(merge(NULL, list()))
  expect_null(merge(list(sent), list(), build = TRUE))
})

# A worker that fails to start the first run it is handed, as callr can under
# load, and fails the retry with an ordinary error, so the poller stops there.
# It keeps the arguments of every run it was handed.
local_flaky_worker <- function(launch_run, got) {
  env <- environment(launch_run)
  got$runs <- list()
  fake <- list(
    call = function(func, args) {
      got$runs[[length(got$runs) + 1L]] <- args
      invisible(NULL)
    },
    poll_process = function(timeout) "ready",
    read = function() list(result = NULL, error = simpleError(
      if (length(got$runs) < 2L) "could not start R session" else "stopped")),
    is_alive = function() TRUE,
    get_state = function() "idle",
    get_pid = function() NA_integer_,
    run = function(...) NULL, close = function() NULL, finalize = function() NULL)
  assign("ensure_worker", function() {
    assign("worker_rs", fake, envir = env)
    fake
  }, envir = env)
}

test_that("a report build that fails to start is retried as the same report build", {
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    upload(session, fx, "ExamplePass.xlsx")
    local_flaky_worker(launch_run, got)
    rv$verdicts <- c(ExamplePass = "PASS")
    rv$unit_answers <- c("TEMPERATURE|blank" = "CELSIUS")
    session$setInputs(heights_unit = "unsure")
    session$setInputs(heights_review_only = 1)
    pump_until(session, function() length(got$runs) >= 2L && is.null(rv$proc),
               max_real_secs = 30)
    got$error <- rv$error
    session$close()
  })
  expect_length(got$runs, 2L)
  expect_identical(got$error, "stopped")
  first <- got$runs[[1]]; retry <- got$runs[[2]]
  expect_true(first$review_only)
  # Everything but the run's own folders is the same run again.
  own <- c("data_dir", "out_dir", "log_file")
  expect_identical(retry[setdiff(names(retry), own)], first[setdiff(names(first), own)])
  expect_identical(scope_notes(retry), scope_notes(first))
})

test_that("a report built while a coordinate decision is open keeps the coordinates as sent", {
  # The other answers are kept, but nothing has been decided about the
  # coordinates, so they are reported at face value, as before any Apply.
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    upload(session, fx, "ExamplePass.xlsx")
    local_args_worker(launch_run, got)
    rv$verdicts <- c(ExamplePass = "PASS")
    rv$flags <- data.frame(sheet = "Metadata", flag_code = "GEO_LATLON_SWAP",
                           severity = "Major", stringsAsFactors = FALSE)
    rv$unit_answers <- c("TEMPERATURE|blank" = "CELSIUS")
    got$open <- fire_review(session, rv, got, "heights_review_only")
    # An applied decimal restore is an answer about the coordinates: kept.
    rv$decimal_restore <- TRUE
    got$restored <- fire_review(session, rv, got, "heights_review_only", 2)
    rv$decimal_restore <- FALSE
    # Decided: the build follows the decision.
    rv$geo_decision <- "swapped"
    got$decided <- fire_review(session, rv, got, "heights_review_only", 3)
    session$close()
  })
  expect_true(got$open$geo_review)
  expect_false(got$open$apply_decimal_restore)
  expect_identical(got$open$unit_answers, c("TEMPERATURE|blank" = "CELSIUS"))
  expect_true(got$open$review_only)
  expect_false(got$restored$geo_review)
  expect_true(got$restored$apply_decimal_restore)
  expect_false(got$decided$geo_review)
  expect_true(got$decided$apply_swap)
})

# ExamplePass placed in China with its coordinates swapped (latitude 105, out of
# range; swapped they fall inside China), and its sensor turned into a relative
# humidity sensor 50 cm below ground. The check passes, since a swap that fixes
# the range is left to the submitter, and asks about the swap and the placement.
swap_case_fixture <- function() {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  wb <- openxlsx::loadWorkbook(fx)
  md <- openxlsx::read.xlsx(wb, sheet = "Metadata", check.names = FALSE,
                            sep.names = " ")
  put <- function(col, value)
    openxlsx::writeData(wb, "Metadata", value, startCol = which(names(md) == col),
                        startRow = 2)
  put("Country_code", "CN")
  put("Latitude", 105)
  put("Longitude", 30)
  put("Microclimate_measurement", "Relative_humidity")
  put("Unit", "%")
  put("Sensor_height", -50)
  p <- tempfile(fileext = ".xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}

test_that("'Not sure' after an Apply does not pass coordinates nobody has swapped (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "readxl", "withr"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_review_worker()
  p <- swap_case_fixture()
  got <- new.env()
  shiny::testServer(app_server, {
    upload(session, p, "SwapCase.xlsx")
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the check did not finish")
    got$checked <- unname(rv$verdicts)
    got$geo_case <- .app_geo_build_case(rv$flags, rv$meta_preview)
    got$cases <- vapply(rv$height_detections, `[[`, "", "case")
    # The placement fix, applied. The swap is left undecided.
    session$setInputs(verify_hpick_1 = "fix")
    session$setInputs(verify_apply = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the re-check did not finish")
    got$applied <- rv$sensor_height_convert
    got$open <- .app_geo_decision_open(rv)
    session$setInputs(heights_unit = "unsure")
    session$setInputs(heights_review_only = 1)
    expect_true(pump_until(session, function() run_finished(rv) && !is.null(rv$dl_kind),
                           max_real_secs = 400),
                info = "the report build did not finish")
    got$built <- unname(rv$verdicts)
    got$criticals <- criticals(rv$flags)
    got$dl_kind <- rv$dl_kind
    session$close()
  })
  expect_identical(got$checked, "PASS")
  expect_identical(got$geo_case, "swap_impossible")
  expect_identical(got$cases, "sign")
  expect_identical(got$applied, "sign_flip")
  expect_true(got$open)
  # Latitude 105 is impossible as sent, and nothing swapped it.
  expect_identical(got$built, "FAIL")
  expect_true("GEO_RANGE_VIOLATION" %in% got$criticals)
  expect_identical(got$dl_kind, "revision")
})
