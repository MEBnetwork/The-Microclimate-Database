# Helpers for the end-to-end shiny::testServer drives of the app, used by
# test-app.R and many other test files.

#' Advance the reactive clock until a condition holds.
#'
#' The end-to-end app tests start a run in a `callr` worker and then need to
#' wait for it. They wait on reactive state, because the worker itself cannot be
#' reached from the test block.
#'
#' `testServer()` evaluates its code block against a data mask built from the
#' server function's environment. `rv` is a `reactiveValues` object, so it has
#' reference semantics and the server's changes are visible through it. But
#' `worker_rs` is a plain local that `ensure_worker()` rebinds with `<<-`, and a
#' data mask does not track rebinding: the block keeps seeing the value captured
#' when the mask was built, which is `NULL`. So a test that called
#' `worker_rs$poll_process(180000)` would evaluate `NULL(180000)` and fail with
#' "attempt to apply non-function", with no hint that the run had in fact
#' started normally.
#'
#' Waiting on `rv` also keeps the tests from depending on a private local of
#' `app_server()`, a coupling that would let them break without anyone noticing.
#'
#' The poller is an `observe()` on a timer, so the clock has to be advanced for
#' it to run at all; flushing alone is not enough.
#'
#' @param session   The `session` object from inside `testServer()`.
#' @param cond      A zero-argument function returning TRUE when done. Define it
#'   inside the `testServer()` block so it closes over `rv`.
#' @param max_ticks Virtual seconds to advance before giving up.
#' @param max_real_secs Wall-clock bound, so a genuinely stuck worker cannot
#'   hang the suite for the full tick budget.
#' @return TRUE if the condition held, FALSE on timeout.
#' @noRd
#' Has the run actually FINISHED, as opposed to merely produced a verdict?
#'
#' `rv$proc` is TRUE while a run is in flight and NULL once the poller has
#' collected the result. `rv$verdicts` stays set from an earlier check while a
#' later run, such as a build, is still in flight, so "a verdict exists" is not
#' the same as "the worker is free".
#'
#' Both the Check and Build observers open with `if (!is.null(rv$proc))
#' return()`, so a test that fires a second action while a run is still in
#' flight hits that guard and the action silently never starts. The test then
#' fails on its later assertions with no indication that its own timing caused
#' it. Waiting for `rv$proc` to clear is what makes a second action safe to
#' fire.
#' @noRd
run_finished <- function(rv) is.null(rv$proc) && !is.null(rv$verdicts)

pump_until <- function(session, cond, max_real_secs = 300,
                       max_ticks = 20000L, sleep = 0.05) {
  t0 <- Sys.time()
  for (i in seq_len(max_ticks)) {
    session$elapse(1000)
    session$flushReact()
    if (isTRUE(tryCatch(cond(), error = function(e) FALSE))) return(TRUE)

    # The sleep is needed. session$elapse() advances virtual time instantly, so
    # a tick loop without it would spin through its whole budget in a few real
    # seconds while the worker, an actual subprocess, has barely started. The
    # test would then fail as if the build produced nothing, when in fact the
    # test did not wait long enough.
    #
    # So the budget is real time (max_real_secs), and max_ticks is only a
    # runaway backstop.
    Sys.sleep(sleep)
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > max_real_secs) break
  }
  FALSE
}

#' Make the app's worker load this checkout, as the app does in development, so
#' an end-to-end run exercises the source under test rather than an older
#' install; and keep the run's files in a temporary root.
#' @noRd
local_app_worker <- function(env = parent.frame()) {
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  if (file.exists(file.path(root, "DESCRIPTION")))
    withr::local_envvar(MEBR_DEV_PKG = root, .local_envir = env)
  else testthat::skip_if_not("mebr" %in% rownames(utils::installed.packages()))
  withr::local_options(mebr.temp_root = withr::local_tempdir(.local_envir = env),
                       .local_envir = env)
}

#' ExamplePass with its timeseries sheet passed through `edit_timeseries`, and,
#' with `second_without_time`, a second sensor whose readings sit on a second
#' timeseries sheet of that name with no Time column. Returns the file's path.
#' @noRd
example_pass_variant <- function(edit_timeseries = identity,
                                 second_without_time = NULL) {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  ts_sheet <- "Raw time series data"
  md <- as.data.frame(readxl::read_excel(fx, sheet = "Metadata"))
  ts <- as.data.frame(readxl::read_excel(fx, sheet = ts_sheet))
  wb <- openxlsx::loadWorkbook(fx)
  openxlsx::deleteData(wb, ts_sheet, cols = 1:10, rows = 1:60, gridExpand = TRUE)
  openxlsx::writeData(wb, ts_sheet, edit_timeseries(ts))
  if (!is.null(second_without_time)) {
    row2 <- md[1, , drop = FALSE]
    row2$meta_id <- 2
    row2$Raw_data_identifier <- "DemoPlot1_TemperatureB"
    row2$Sensor_code <- "TemperatureB"
    openxlsx::writeData(wb, "Metadata", row2, startRow = 3L, colNames = FALSE)
    phdr <- names(openxlsx::read.xlsx(wb, "People", rows = 1:2))
    openxlsx::writeData(wb, "People", "1-2", startCol = which(phdr == "meta_id"),
                        startRow = 2L, colNames = FALSE)
    b <- ts
    b$Raw_data_identifier <- "DemoPlot1_TemperatureB"
    openxlsx::addWorksheet(wb, second_without_time)
    openxlsx::writeData(wb, second_without_time,
                        b[, names(b) != "Time (24H)", drop = FALSE])
  }
  p <- tempfile(fileext = ".xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}

#' Upload `p` in the app, press Check, wait for the result, and return what the
#' screen then shows: the verdict, the rejection reasons, the findings'
#' severities, and the Findings tab and result banner as HTML. With `build`, it
#' then presses the banner's build button and also returns what the screen shows
#' once the build is done (`built_*`), the files built and the download's name.
#' @noRd
check_in_app <- function(p, name = "ExamplePass.xlsx", build = FALSE) {
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = name, size = file.size(p), type = "",
                                        datapath = p, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    testthat::expect_true(pump_until(session, function() run_finished(rv)),
                          info = "the check did not finish")
    got$verdict <- unname(rv$verdicts)
    got$reasons <- rv$reject_reasons
    got$severities <- rv$flags$severity
    got$findings <- paste(unlist(output$flags), collapse = " ")
    got$banner <- paste(unlist(output$verdict_banner), collapse = " ")
    if (isTRUE(build)) {
      session$setInputs(generate = 1)
      testthat::expect_true(pump_until(session, function()
        run_finished(rv) && !is.null(rv$dl_kind)), info = "the build did not finish")
      got$dl_names <- rv$dl_names
      got$download_name <- mebr:::.app_download_name(rv)
      got$built_banner <- paste(unlist(output$verdict_banner), collapse = " ")
      got$built_findings <- paste(unlist(output$flags), collapse = " ")
      got$built_progress <- paste(unlist(output$progress), collapse = " ")
      got$built_review <- paste(unlist(output$verify_checklist), collapse = " ")
    }
    session$close()
  })
  as.list(got)
}

#' The inputs a rendered fragment holds, as a browser binds them when it draws
#' it: a radio group by its name (the checked value, or NULL when none is), a
#' checkbox by its id (checked or not), a text box by its id (its value).
#' @noRd
bound_inputs <- function(html) {
  h <- paste(as.character(html), collapse = " ")
  attr_of <- function(tag, nm) {
    m <- regmatches(tag, regexec(paste0(nm, "=\"([^\"]*)\""), tag))[[1]]
    if (length(m) == 2L) m[2] else NA_character_
  }
  tags <- regmatches(h, gregexpr("<input[^>]*>", h))[[1]]
  out <- list()
  for (tg in tags) {
    type <- attr_of(tg, "type")
    checked <- grepl("[[:space:]]checked([[:space:]=/>]|$)", tg)
    if (identical(type, "radio")) {
      nm <- attr_of(tg, "name")
      if (is.na(nm)) next
      if (!nm %in% names(out)) out[nm] <- list(NULL)
      if (checked) out[[nm]] <- attr_of(tg, "value")
    } else if (identical(type, "checkbox")) {
      id <- attr_of(tg, "id")
      if (!is.na(id)) out[[id]] <- checked
    } else if (identical(type, "text")) {
      id <- attr_of(tg, "id")
      if (!is.na(id)) out[[id]] <- if (is.na(attr_of(tg, "value"))) "" else attr_of(tg, "value")
    }
  }
  out
}

#' What a browser does when the Review cards are drawn again (after a re-check,
#' or a step back): every input in them is bound with the value the HTML gives
#' it, and sends that value when it differs from the last one the server has.
#' testServer has no browser, so without this a widget keeps whatever the test
#' last set, which no submitter would see. Call it inside testServer().
#' @noRd
bind_like_browser <- function(session, input, html) {
  b <- bound_inputs(html)
  if (!length(b)) return(invisible(character(0)))
  cur <- lapply(names(b), function(id) input[[id]])
  diff <- !mapply(identical, cur, b)
  if (any(diff)) do.call(session$setInputs, b[diff])
  invisible(names(b)[diff])
}
