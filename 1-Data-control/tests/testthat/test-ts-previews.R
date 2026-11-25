# The time series plots drawn at the end of a check: the flagged-sensor plots at 150
# dpi and the copied-pair plots, drawn in the worker from the state the check keeps,
# shown on the Timeseries findings tab and on the Review card of the copies question
# before any build. A plot is an extra: whatever goes wrong with it leaves it out and
# changes nothing in the check. The workbook keeps its own full-resolution images
# (drawn by the build), and the interactive versions are not made unless the option
# is on.

skip_if_not_installed("ggplot2")
skip_if_not_installed("cowplot")
skip_if_not_installed("png")
skip_if_not_installed("digest")

html_of <- function(x) paste(as.character(x), collapse = " ")
# The same with the white space between tags taken out, to match a tag as written.
tight <- function(x) gsub("\\s+<", "<", gsub(">\\s+", ">", html_of(x)))
png_wh <- function(path) {
  d <- dim(png::readPNG(path, native = TRUE))
  c(w = d[2], h = d[1])
}
# TRUE when a ggplot object is anywhere in x.
has_ggplot <- function(x) inherits(x, "ggplot") || (is.list(x) && any(vapply(x, has_ggplot, TRUE)))
fake_png <- function(path) { writeBin(as.raw(c(137, 80, 78, 71)), path); path }

# ---- a submission with a flagged sensor and copied pairs ---------------------------

pv_wave <- function(n, shift = 0) round(15 + 5 * sin((seq_len(n) + shift) / 6), 2)
# Four sensors of 1,000 hourly measurements. The first has a value of 80 (a spike, out
# of range), the second is a copy of it when `series` (a copied series, Critical), the
# third and fourth share a stretch of 320 (a copied timeframe, Major).
pv_files <- function(dir, series = TRUE) {
  md <- .ex_sheet("Metadata")
  ids <- c(md$Raw_data_identifier[1], paste0("DemoPlot", 2:4, "_Temperature"))
  rows <- md[rep(1L, 4L), , drop = FALSE]
  rows$meta_id <- 1:4; rows$Raw_data_identifier <- ids
  rows$Logger_code <- paste0("DemoPlot", 1:4)
  n <- 1000L; t <- as.POSIXct("2023-06-01", tz = "UTC") + (seq_len(n) - 1L) * 3600
  mk <- function(id, v) data.frame(Raw_data_identifier = id,
    Year = as.integer(format(t, "%Y")), Month = as.integer(format(t, "%m")),
    Day = as.integer(format(t, "%d")), `Time (24H)` = format(t, "%H:%M:%S"),
    clim_ts_values = v, check.names = FALSE)
  v1 <- pv_wave(n); v1[700] <- 80
  v2 <- if (series) v1 else pv_wave(n, 20)
  v3 <- pv_wave(n, 40); v4 <- pv_wave(n, 90); v4[301:620] <- v3[301:620]
  .wb(dir, set = list(Metadata = rows,
    `Raw time series data` = rbind(mk(ids[1], v1), mk(ids[2], v2), mk(ids[3], v3), mk(ids[4], v4))))
}
# The state of a validate-only check of that submission, made once for the file.
pv_checked <- local({
  memo <- list()
  function(series = TRUE) {
    key <- as.character(series)
    if (is.null(memo[[key]])) {
      skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
      dir <- tempfile("pv_in_"); dir.create(dir)
      out <- tempfile("pv_out_"); dir.create(out)
      pv_files(dir, series)
      st <- NULL
      utils::capture.output(st <- suppressWarnings(suppressMessages(
        run_pipeline(mdb_config(dir, out, validate_only = TRUE, reference_year = 2026L)))))
      memo[[key]] <<- list(state = st, id = names(st$verdicts)[1])
    }
    memo[[key]]
  }
})
# A call counter on the two drawing functions, which still draw.
count_renders <- function(env = parent.frame()) {
  n <- new.env(); n$flagged <- 0L; n$copied <- 0L
  of <- mebr:::.render_flagged_ts_plot; oc <- mebr:::.copied_render_pair
  testthat::local_mocked_bindings(
    .render_flagged_ts_plot = function(...) { n$flagged <- n$flagged + 1L; of(...) },
    .copied_render_pair = function(...) { n$copied <- n$copied + 1L; oc(...) },
    .package = "mebr", .env = env)
  n
}
sheet_name <- function(sheets, nm) names(sheets)[grepl(paste0("^", nm, "$"), names(sheets), ignore.case = TRUE)][1]

# ---- the switches --------------------------------------------------------------

test_that("the plots at the check are on unless switched off, like the Your file tab", {
  withr::local_options(mebr.app_ts_plots_at_check = NULL)
  withr::local_envvar(MEBR_APP_TS_PLOTS_AT_CHECK = NA)
  expect_true(.ts_previews_enabled())
  for (v in c("0", "false", "No", "OFF", " 0 ")) {
    withr::local_envvar(MEBR_APP_TS_PLOTS_AT_CHECK = v)
    expect_false(.ts_previews_enabled(), info = v)
  }
  # Anything else is on, so a typo cannot switch them off by accident.
  for (v in c("1", "true", "yes", "on", "", "banana")) {
    withr::local_envvar(MEBR_APP_TS_PLOTS_AT_CHECK = v)
    expect_true(.ts_previews_enabled(), info = v)
  }
  # The option wins over the variable, both ways.
  withr::local_envvar(MEBR_APP_TS_PLOTS_AT_CHECK = "0")
  withr::local_options(mebr.app_ts_plots_at_check = TRUE)
  expect_true(.ts_previews_enabled())
  withr::local_envvar(MEBR_APP_TS_PLOTS_AT_CHECK = "1")
  withr::local_options(mebr.app_ts_plots_at_check = FALSE)
  expect_false(.ts_previews_enabled())
})

test_that("the interactive versions are off unless the option is on", {
  withr::local_options(mebr.review_ts_widgets = NULL)
  expect_false(.review_ts_widgets())
  withr::local_options(mebr.review_ts_widgets = TRUE)
  expect_true(.review_ts_widgets())
  withr::local_options(mebr.review_ts_widgets = "yes")   # only TRUE is on
  expect_false(.review_ts_widgets())
})

# ---- drawing at the check -------------------------------------------------------

test_that("a check's plots are drawn from its state: the flagged sensors at 150 dpi, the copied pairs with their severity", {
  fx <- pv_checked(); st <- fx$state; id <- fx$id
  root <- withr::local_tempdir()
  r <- .ts_previews_draw(st, id, root)
  pv <- r$previews
  expect_false(is.null(pv))
  tb <- st$temp_out$results[[id]]
  nsens <- nrow(unique(tb$per_row[, c("rdi", "sensor_col")]))
  expect_gte(nsens, 1L)
  # One picture a flagged sensor, in a folder the tab reads like a build's.
  pngs <- list.files(pv$flagged_dir, "[.]png$", full.names = TRUE)
  expect_length(pngs, nsens)
  expect_identical(pv$flagged_n, nsens)
  expect_true(file.exists(file.path(pv$flagged_dir, "_manifest.csv")))
  # 150 dpi on the workbook's canvas (9 by 3 inches for a span under 90 days) ...
  expect_identical(unname(png_wh(pngs[1])), c(1350L, 450L))
  # ... where the workbook's own image of the same plot keeps its resolution (350 dpi).
  big <- .build_flagged_ts_plots(tb, st$norm_orig[[id]], withr::local_tempdir(),
                                 regime_shifts = st$regime_out$results[[id]]$shifts,
                                 cleaned_sheets = st$norm$data[[id]])
  expect_identical(unname(png_wh(big[[1]]$path)), c(3150L, 1050L))
  expect_lt(file.size(pngs[1]), file.size(big[[1]]$path) / 2)
  # The copied pairs: the series that blocks first, then the timeframe.
  cp <- pv$copied
  expect_identical(vapply(cp, `[[`, "", "severity"), c("Critical", "Major"))
  expect_identical(vapply(cp, `[[`, "", "code"), c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME"))
  expect_true(all(file.exists(vapply(cp, `[[`, "", "path"))))
  expect_true(all(vapply(cp, function(x) nzchar(x$caption) && nzchar(x$alt), TRUE)))
  expect_identical(pv$copied_total, 2L)
  # What the log line says.
  expect_identical(r$stats$flagged, nsens)
  expect_identical(r$stats$copied, 2L)
  expect_identical(r$stats$failed, 0L)
  expect_identical(r$stats$reused, 0L)
  expect_identical(r$stats$cache, "miss")
  expect_true(is.na(r$stats$error))
  # No ggplot object is kept anywhere (each holds a copy of the sensor's rows).
  expect_false(has_ggplot(r))
})

test_that("a flagged plot keeps its ggplot object only when asked, and an identifier's rows are found once", {
  fx <- pv_checked(); st <- fx$state; id <- fx$id
  tb <- st$temp_out$results[[id]]; ds <- st$norm_orig[[id]]; cl <- st$norm$data[[id]]
  expect_false(has_ggplot(.build_flagged_ts_plots(tb, ds, withr::local_tempdir(), cleaned_sheets = cl)))
  expect_true(has_ggplot(.build_flagged_ts_plots(tb, ds, withr::local_tempdir(), cleaned_sheets = cl,
                                                 keep_plot = TRUE)))
  # The renderer itself still gives its object unless told not to (its tests read it).
  ts_name <- .find_ts_sheet_name(ds)
  raw_ts <- cl[[ts_name]]; cols <- .resolve_ts_columns(raw_ts)
  pr <- tb$per_row[1, , drop = FALSE]
  d <- withr::local_tempdir()
  expect_true(inherits(.render_flagged_ts_plot(pr$rdi, pr$sensor_col, raw_ts, cols, pr, d)$ggplot, "ggplot"))
  expect_null(.render_flagged_ts_plot(pr$rdi, pr$sensor_col, raw_ts, cols, pr, d, keep_plot = FALSE)$ggplot)
  # Given the rows of the identifier, it draws the same line as when it finds them itself.
  rows <- which(as.character(raw_ts[[cols$rdi]]) == pr$rdi)
  a <- .render_flagged_ts_plot(pr$rdi, pr$sensor_col, raw_ts, cols, pr, d, rows = rows)
  b <- .render_flagged_ts_plot(pr$rdi, pr$sensor_col, raw_ts, cols, pr, d)
  expect_identical(a$ggplot$data, b$ggplot$data)
  expect_null(.render_flagged_ts_plot(pr$rdi, pr$sensor_col, raw_ts, cols, pr, d, rows = integer(0)))
})

# ---- the cache -------------------------------------------------------------------

test_that("a re-check whose answers change nothing that is plotted reuses the plots (the copies answer, a licence)", {
  fx <- pv_checked(); st <- fx$state; id <- fx$id
  root <- withr::local_tempdir()
  r1 <- .ts_previews_draw(st, id, root)
  paths1 <- vapply(r1$previews$copied, `[[`, "", "path")
  # Nothing is drawn from here on: a drawing function that runs is an error.
  boom <- function(...) stop("drawn again")
  testthat::local_mocked_bindings(.render_flagged_ts_plot = boom, .copied_render_pair = boom,
                                  .package = "mebr")
  r2 <- .ts_previews_draw(st, id, root)
  expect_identical(r2$stats$cache, "hit")
  expect_identical(r2$stats$failed, 0L)
  expect_identical(r2$stats$reused, r1$stats$flagged + 2L)
  expect_identical(r2$previews$flagged_dir, r1$previews$flagged_dir)
  expect_identical(vapply(r2$previews$copied, `[[`, "", "path"), paths1)
  # The copies answer: the pair becomes Major in the table. Its picture is the same;
  # its severity is read again.
  st_a <- st
  tb <- st_a$ts_validate_results[[id]]$dup_table
  tb$Finding <- sub("TS_DUPLICATE_SERIES, Critical", "TS_DUPLICATE_SERIES, Major", tb$Finding, fixed = TRUE)
  st_a$ts_validate_results[[id]]$dup_table <- tb
  r3 <- .ts_previews_draw(st_a, id, root)
  expect_identical(r3$stats$cache, "hit")
  expect_identical(vapply(r3$previews$copied, `[[`, "", "severity"), c("Major", "Major"))
  expect_identical(vapply(r3$previews$copied, `[[`, "", "path"), paths1)
  # A licence is written into the cleaned Metadata and plotted nowhere.
  st_b <- st
  mname <- sheet_name(st_b$norm$data[[id]], "metadata")
  md <- st_b$norm$data[[id]][[mname]]
  li <- find_col(md, "LICENCE")
  skip_if(is.na(li), "no licence column in the example")
  md[[li]] <- "CC0"
  st_b$norm$data[[id]][[mname]] <- md
  expect_identical(.ts_previews_draw(st_b, id, root)$stats$cache, "hit")
})

test_that("the plots are drawn again when something plotted changes, and only those", {
  fx <- pv_checked(); st <- fx$state; id <- fx$id
  root <- withr::local_tempdir()
  n <- count_renders()
  r1 <- .ts_previews_draw(st, id, root)
  nsens <- r1$stats$flagged
  expect_identical(c(n$flagged, n$copied), c(nsens, 2L))
  draw <- function(s) { before <- c(n$flagged, n$copied); r <- .ts_previews_draw(s, id, root)
                        list(r = r, drawn = c(n$flagged, n$copied) - before) }
  # A temperature record changes: the flagged plots again, the copied pairs kept.
  s <- st; s$temp_out$results[[id]]$per_row$value[1] <- 99
  a <- draw(s)
  expect_identical(a$drawn, c(nsens, 0L))
  expect_identical(a$r$stats$cache, "partial")
  expect_false(identical(a$r$previews$flagged_dir, r1$previews$flagged_dir))
  # A regime shift appears on a plotted sensor.
  pr <- st$temp_out$results[[id]]$per_row
  s <- st
  s$regime_out$results[[id]]$shifts <- data.frame(rdi = pr$rdi[1], sensor_col = pr$sensor_col[1],
                                                  shift_date = as.Date("2023-06-20"))
  expect_identical(draw(s)$drawn, c(nsens, 0L))
  # The heights the titles carry (the sheets as sent).
  s <- st
  mname <- sheet_name(s$norm_orig[[id]], "metadata")
  md <- s$norm_orig[[id]][[mname]]
  md[[find_col(md, "SENSOR_HEIGHT")]] <- 33
  s$norm_orig[[id]][[mname]] <- md
  expect_identical(draw(s)$drawn, c(nsens, 0L))
  # The table's words for one pair: that pair's picture only.
  s <- st
  tb <- s$ts_validate_results[[id]]$dup_table
  w <- "Measurement and height (Metadata)"
  tb[[w]][tb$Pair == 1L] <- "Temperature, +5 cm"
  s$ts_validate_results[[id]]$dup_table <- tb
  expect_identical(draw(s)$drawn, c(0L, 1L))
  # A unit in the cleaned Metadata is the axis title of the copied pairs.
  s <- st
  mname <- sheet_name(s$norm$data[[id]], "metadata")
  md <- s$norm$data[[id]][[mname]]
  ui <- find_col(md, "UNIT")
  skip_if(is.na(ui), "no unit column in the example")
  md[[ui]] <- "FAHRENHEIT"
  s$norm$data[[id]][[mname]] <- md
  expect_identical(draw(s)$drawn, c(0L, 2L))
  # Rows go from the time series sheet while the records stay the same: the row counts
  # are in the keys, so this cannot pass as unchanged.
  s <- st
  ts_name <- .find_ts_sheet_name(s$norm_orig[[id]])
  s$norm$data[[id]][[ts_name]] <- s$norm$data[[id]][[ts_name]][1:3990, ]
  b <- draw(s)
  expect_identical(b$drawn, c(nsens, 2L))
  expect_identical(b$r$stats$cache, "miss")
  # And the first state is still there to be reused.
  expect_identical(draw(st)$drawn, c(0L, 0L))
})

test_that("a pair answered 'not a copy' makes room under the cap for a pair that still blocks, which is the only one drawn", {
  ser <- list()
  for (k in 1:3) {
    v <- round(10 + 5 * sin((seq_len(c(300L, 500L, 400L)[k]) + 37L * k) / 20), 4)
    ser[[sprintf("P%da", k)]] <- v; ser[[sprintf("P%db", k)]] <- v
  }
  ts <- do.call(rbind, lapply(names(ser), function(i) {
    v <- ser[[i]]; t <- as.POSIXct("2021-11-04", tz = "UTC") + (seq_along(v) - 1L) * 900
    data.frame(Raw_data_identifier = i, Year = as.integer(format(t, "%Y")),
               Month = as.integer(format(t, "%m")), Day = as.integer(format(t, "%d")),
               `Time (24H)` = format(t, "%H:%M:%S"), clim_ts_values = v,
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
  sheets <- list(Metadata = data.frame(meta_id = seq_along(ser), Raw_data_identifier = names(ser),
                                       Logger_code = names(ser), Microclimate_measurement = "TEMPERATURE",
                                       Sensor_height = 10, stringsAsFactors = FALSE),
                 Timeseries = ts)
  r1 <- .dup_series_findings(sheets, timeframe = FALSE)
  who <- function(tbl, cap) {
    fr <- .copied_frames(tbl)
    p <- .copied_pick(fr, cap)$pairs
    fr$name_a[match(p, fr$pair)]
  }
  # P2 is the largest, then P3, then P1: the cap of 2 takes P2 and P3.
  expect_identical(who(r1$table, 2L), c("P2a", "P3a"))
  # P2 answered "not a copy" (Major): the two that still block come first, though P2 is larger.
  k2 <- r1$question[[which(vapply(r1$question, function(q) q$a == "P2a", TRUE))]]$key
  r2 <- .dup_series_findings(sheets, not_copies = k2, timeframe = FALSE)
  expect_identical(who(r2$table, 2L), c("P3a", "P1a"))
  expect_identical(who(r2$table, 3L), c("P3a", "P1a", "P2a"))
  # The pictures are kept by pair: the second time only the one that is new is drawn.
  k <- new.env(); k$n <- 0L
  testthat::local_mocked_bindings(
    .copied_render_pair = function(fr, sa, sb, png_path, ylab) { k$n <- k$n + 1L; fake_png(png_path) },
    .package = "mebr")
  cache <- withr::local_tempdir()
  res1 <- .build_copied_pair_plots(r1$table, sheets, NULL, cap = 2L, cache = cache)
  expect_identical(k$n, 2L)
  res2 <- .build_copied_pair_plots(r2$table, sheets, NULL, cap = 2L, cache = cache)
  expect_identical(k$n, 3L)
  expect_identical(vapply(res2, `[[`, "", "name_a"), c("P3a", "P1a"))
  expect_identical(vapply(res2, `[[`, "", "severity"), c("Critical", "Critical"))
  expect_identical(vapply(res2, function(x) x$reused, TRUE), c(TRUE, FALSE))
  # The build takes a pair from the pictures kept, and draws the others itself; with
  # none kept it draws all, and needs nothing from the check.
  out <- withr::local_tempdir()
  res3 <- .build_copied_pair_plots(r2$table, sheets, out, cap = 2L, cache = cache)
  expect_identical(k$n, 3L)
  expect_identical(list.files(out, "[.]png$"), c("copied_01.png", "copied_02.png"))
  man <- utils::read.csv(file.path(out, "_manifest.csv"), stringsAsFactors = FALSE)
  expect_identical(man$severity, c("Critical", "Critical"))
  expect_identical(man$code, rep("TS_DUPLICATE_SERIES", 2L))
  res4 <- .build_copied_pair_plots(r2$table, sheets, withr::local_tempdir(), cap = 2L)
  expect_identical(k$n, 5L)
  expect_length(res4, 2L)
  # Only a folder that exists is a cache for a build.
  withr::local_options(mebr.ts_preview_root = NULL)
  expect_null(.ts_preview_copied_cache())
  withr::local_options(mebr.ts_preview_root = file.path(withr::local_tempdir(), "none"))
  expect_null(.ts_preview_copied_cache())
  root <- withr::local_tempdir(); dir.create(file.path(root, "copied"))
  withr::local_options(mebr.ts_preview_root = root)
  expect_identical(.ts_preview_copied_cache(), file.path(root, "copied"))
})

# ---- a plot is an extra -----------------------------------------------------------

test_that("a plot that fails is left out and counted, and is a warning only when nobody is counting", {
  fx <- pv_checked(); st <- fx$state; id <- fx$id
  testthat::local_mocked_bindings(.render_flagged_ts_plot = function(...) stop("boom"), .package = "mebr")
  tb <- st$temp_out$results[[id]]; ds <- st$norm_orig[[id]]; cl <- st$norm$data[[id]]
  e <- new.env()
  expect_warning(res <- .build_flagged_ts_plots(tb, ds, withr::local_tempdir(), cleaned_sheets = cl,
                                                stats = e), NA)
  expect_null(res)
  expect_gte(e$planned, 1L)
  expect_identical(e$failed, e$planned)
  expect_identical(e$errors[1], "boom")
  # As it always was, for the workbook: a warning, and the workbook is written.
  expect_warning(.build_flagged_ts_plots(tb, ds, withr::local_tempdir(), cleaned_sheets = cl),
                 "plot failed")
})

test_that("a plot failing, or the whole step failing, changes nothing in the check and is no check error", {
  fx <- pv_checked(); st <- fx$state; id <- fx$id
  verdicts <- st$verdicts; flags <- st$ts_validate_results[[id]]$flags
  .check_errors_reset()
  # Every flagged plot fails: the copied pairs are still drawn.
  testthat::local_mocked_bindings(.render_flagged_ts_plot = function(...) stop("boom"), .package = "mebr")
  r <- .ts_previews_draw(st, id, withr::local_tempdir())
  expect_false(is.null(r$previews))
  expect_true(is.na(r$previews$flagged_dir))
  expect_length(r$previews$copied, 2L)
  expect_gte(r$stats$failed, 1L)
  expect_identical(r$stats$error, "boom")
  # Every copied plot fails as well.
  testthat::local_mocked_bindings(.copied_render_pair = function(...) stop("bang"), .package = "mebr")
  r2 <- .ts_previews_draw(st, id, withr::local_tempdir())
  expect_length(r2$previews$copied, 0L)
  expect_identical(r2$stats$failed, r$stats$failed + 2L)
  # Half of the step stops altogether: the other half stands, the failure is NA.
  testthat::local_mocked_bindings(.ts_previews_flagged = function(...) stop("flagged part"),
                                  .package = "mebr")
  r3 <- .ts_previews_draw(st, id, withr::local_tempdir())
  expect_true(is.na(r3$stats$failed))
  expect_identical(r3$stats$error, "flagged part")
  # The whole step stops: no previews, an error text, no error raised.
  testthat::local_mocked_bindings(find_ts_sheets = function(...) stop("kaboom"), .package = "mebr")
  r4 <- .ts_previews_draw(st, id, withr::local_tempdir())
  expect_null(r4$previews)
  expect_identical(r4$stats$error, "kaboom")
  expect_true(is.na(r4$stats$failed))
  # None of it is a check error (no [mebr-check] line, no checks_failed=), and the
  # state the check kept is as it was.
  expect_length(.check_errors_take(), 0L)
  expect_identical(st$verdicts, verdicts)
  expect_identical(st$ts_validate_results[[id]]$flags, flags)
  expect_false("CHECK_NOT_RUN" %in% st$ts_validate_results[[id]]$flags$flag)
})

test_that("a step that runs out of time stops starting plots, and the rest are left out", {
  fx <- pv_checked(); st <- fx$state; id <- fx$id
  nsens <- nrow(unique(st$temp_out$results[[id]]$per_row[, c("rdi", "sensor_col")]))
  r <- .ts_previews_draw(st, id, withr::local_tempdir(), budget = -1)
  expect_false(is.null(r$previews))
  expect_identical(r$stats$flagged + r$stats$copied, 0L)
  expect_identical(r$stats$failed, nsens + 2L)
  expect_match(r$stats$error, "no time left")
})

test_that("a check with nothing to plot draws nothing, and says so", {
  fx <- pv_checked(); st <- fx$state; id <- fx$id
  s <- st
  s$temp_out$results[[id]]$per_row <- s$temp_out$results[[id]]$per_row[0, ]
  s$ts_validate_results[[id]]$dup_table <- NULL
  root <- withr::local_tempdir()
  r <- .ts_previews_draw(s, id, root)
  expect_identical(r$previews$flagged_n, 0L)
  expect_true(is.na(r$previews$flagged_dir))
  expect_length(r$previews$copied, 0L)
  expect_identical(r$previews$planned, 0L)
  expect_identical(r$previews$failed, 0L)
  expect_identical(r$stats$cache, "none")
})

# ---- the log line -------------------------------------------------------------------

test_that("the [mebr-plot] line has the counts, the reference and the scrubbed message, and nothing of the submission", {
  t0 <- as.POSIXct("2026-10-26 10:00:00", tz = "UTC")
  st <- list(flagged = 3L, copied = 2L, reused = 5L, failed = 0L, secs = 2.34, cache = "hit",
             error = NA_character_)
  expect_identical(
    .app_plot_log_line(st, reference = "MDB-20261026-100000-a1b2", fingerprint = "0123456789ab",
                       version = "9.9.9", time = t0),
    paste("[mebr-plot] time=2026-10-26T10:00:00+0000 ref=MDB-20261026-100000-a1b2 fp=0123456789ab",
          "flagged=3 copied=2 reused=5 failed=0 secs=2.3 cache=hit version=9.9.9"))
  # The step stopped: failed is NA, never 0, and the message is scrubbed like a check's.
  st2 <- list(flagged = 0L, copied = 0L, reused = 0L, failed = NA_integer_, secs = 0.4, cache = "none",
              error = "jane@example.org rang 1234567890 about C:/Users/jane/data.xlsx")
  l2 <- .app_plot_log_line(st2, version = "9.9.9", time = t0)
  expect_match(l2, " ref=- fp=- flagged=0 copied=0 reused=0 failed=NA secs=0.4 cache=none ", fixed = TRUE)
  expect_match(l2, " error=<removed> rang <removed> about <path> version=9.9.9", fixed = TRUE)
  expect_false(grepl("jane", l2, fixed = TRUE))
  # Nothing is written for a check that drew nothing (the switch is off).
  expect_null(.app_log_plots(NULL))
  # It goes to stderr, with the other lines, and is no part of the [mebr-run] line.
  err <- capture.output(.app_log_plots(st, reference = "MDB-20261026-100000-a1b2"), type = "message")
  expect_length(grep("^\\[mebr-plot\\] ", err), 1L)
  expect_false(grepl("[mebr-run]", err, fixed = TRUE))
})

# ---- the tab ---------------------------------------------------------------------------

pv_tab_fixture <- function(dir = withr::local_tempdir(.local_envir = parent.frame())) {
  fl <- file.path(dir, "flagged"); dir.create(fl)
  fake_png(file.path(fl, "a.png"))
  utils::write.csv(data.frame(file = "a.png", rdi = "R1", sensor = "T1", height = 15,
                              stringsAsFactors = FALSE), file.path(fl, "_manifest.csv"), row.names = FALSE)
  item <- function(p, sev, code, cap) list(path = fake_png(file.path(dir, paste0("c", p, ".png"))),
    pair = p, caption = cap, alt = paste("Alt", p), severity = sev, code = code,
    name_a = paste0("A", p), name_b = paste0("B", p))
  list(dir = dir, pv = list(flagged_dir = fl, flagged_n = 1L, flagged_more = 0L,
    copied = list(item(1L, "Critical", "TS_DUPLICATE_SERIES", "First caption."),
                  item(2L, "Major", "TS_DUPLICATE_TIMEFRAME", "Second caption.")),
    copied_total = 2L, planned = 3L, failed = 0L))
}

test_that("the tab puts the copied pairs first with the severity of each, then the flagged sensors under their own heading", {
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  f <- pv_tab_fixture()
  h <- tight(.app_timeseries_panel(f$pv, NULL, NULL, NULL))
  at <- function(x) regexpr(x, h, fixed = TRUE)[[1L]]
  # The order: the copied heading, what blocks, the first (Critical) picture, the second
  # (Major), then the flagged heading and the advisory sentence.
  pos <- c(at("Sensors showing identical measurements"), at("A sensor pair marked as Critical blocks your submission"),
           at("First caption."), at("Second caption."), at(">Flagged sensors<"),
           at("These are the sensors a check flagged."), at("These timeseries checks are advisory"))
  expect_false(any(pos < 0))
  expect_false(is.unsorted(pos, strictly = TRUE))
  # The severity as the Findings tab writes it, before the picture, with the finding's code.
  crit <- '<span class="sev crit"><span class="dot"></span>Critical</span>'
  major <- '<span class="sev major"><span class="dot"></span>Major</span>'
  expect_match(h, crit, fixed = TRUE)
  expect_match(h, major, fixed = TRUE)
  expect_lt(at(crit), at("First caption."))
  expect_lt(at(major), at("Second caption."))
  expect_lt(at(crit), at(major))
  expect_match(h, '<span class="fcode">TS_DUPLICATE_SERIES</span>', fixed = TRUE)
  expect_match(h, '<span class="fcode">TS_DUPLICATE_TIMEFRAME</span>', fixed = TRUE)
  # The advisory sentence is said once, and it is the flagged sensors' alone.
  expect_identical(lengths(regmatches(h, gregexpr("These timeseries checks are advisory", h, fixed = TRUE))), 1L)
  expect_lt(at(">Flagged sensors<"), at("These timeseries checks are advisory"))
  # Copied pairs alone: no flagged heading, no advisory sentence, nothing about flagged sensors.
  only <- f$pv; only$flagged_dir <- NA_character_; only$flagged_n <- 0L
  h2 <- html_of(.app_timeseries_panel(only, NULL, NULL, NULL))
  expect_match(h2, "Sensors showing identical measurements", fixed = TRUE)
  expect_false(grepl("advisory|Flagged sensors", h2))
  # Flagged sensors alone: their heading and the advisory sentence, no line on what blocks.
  alone <- f$pv; alone$copied <- list(); alone$copied_total <- 0L
  h3 <- html_of(.app_timeseries_panel(alone, NULL, NULL, NULL))
  expect_match(h3, ">Flagged sensors<", fixed = TRUE)
  expect_match(h3, "These timeseries checks are advisory", fixed = TRUE)
  expect_false(grepl("pair marked as Critical|identical measurements", h3))
})

test_that("the tab says what is left out: the cap lines, a plot that could not be drawn, and nothing to plot", {
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  f <- pv_tab_fixture()
  cap <- f$pv; cap$flagged_more <- 136L; cap$copied_total <- 22L
  h <- html_of(.app_timeseries_panel(cap, NULL, NULL, NULL))
  expect_match(h, "136 more flagged sensors are not plotted here. The Temperature findings sheet of the review workbook lists them all.", fixed = TRUE)
  expect_match(h, "20 more pairs of sensors with identical measurements are not plotted here.", fixed = TRUE)
  expect_identical(.app_ts_flagged_cap_line(1L), paste(
    "1 more flagged sensor is not plotted here. The Temperature findings sheet of the review",
    "workbook lists it."))
  # Some plots could not be drawn: the others stand, and the line says how many.
  part <- f$pv; part$failed <- 2L
  hp <- html_of(.app_timeseries_panel(part, NULL, NULL, NULL))
  expect_match(hp, "2 plots could not be drawn here. The Findings tab lists every finding.", fixed = TRUE)
  expect_match(hp, "First caption.", fixed = TRUE)
  expect_match(html_of(.app_timeseries_panel(modifyList(f$pv, list(failed = 1L)), NULL, NULL, NULL)),
               "1 plot could not be drawn here.", fixed = TRUE)
  expect_match(html_of(.app_timeseries_panel(modifyList(f$pv, list(failed = NA_integer_)), NULL, NULL, NULL)),
               "Some plots could not be drawn here.", fixed = TRUE)
  # None could be drawn: not "nothing to plot".
  none <- list(flagged_dir = NA_character_, flagged_n = 0L, flagged_more = 0L, copied = list(),
               copied_total = 0L, planned = 3L, failed = 3L)
  hn <- html_of(.app_timeseries_panel(none, NULL, NULL, NULL))
  expect_match(hn, "The plots could not be drawn here. The Findings tab lists every finding.", fixed = TRUE)
  expect_false(grepl(.APP_NO_TS_PLOTS, hn, fixed = TRUE))
  # A check that drew its plots and had none to draw: the line .APP_NO_TS_PLOTS,
  # before any build.
  nothing <- modifyList(none, list(planned = 0L, failed = 0L))
  expect_match(html_of(.app_timeseries_panel(nothing, NULL, NULL, NULL)), .APP_NO_TS_PLOTS, fixed = TRUE)
  # No previews (switched off, a file too big to try, or the step stopped): the build's
  # line before a build, as it was; and the build's own plots after it.
  expect_match(html_of(.app_timeseries_panel(NULL, NULL, NULL, NULL)),
               "Build the report and workbook, or the package, to see plots of any flagged sensors.", fixed = TRUE)
  expect_match(html_of(.app_timeseries_panel(NULL, NULL, NULL, "figures")), .APP_NO_TS_PLOTS, fixed = TRUE)
  hb <- html_of(.app_timeseries_panel(NULL, file.path(f$dir, "flagged"), NULL, "figures"))
  expect_match(hb, ">Flagged sensors<", fixed = TRUE)
  expect_match(hb, "These timeseries checks are advisory", fixed = TRUE)
})

test_that("a build's own copied plots carry their severity too (a build that checked the data again)", {
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  d <- withr::local_tempdir()
  fake_png(file.path(d, "copied_01.png"))
  utils::write.csv(data.frame(file = "copied_01.png", pair = 1L, caption = "A caption.", alt = "An alt.",
                              severity = "Critical", code = "TS_DUPLICATE_SERIES", stringsAsFactors = FALSE),
                   file.path(d, "_manifest.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  utils::write.csv(data.frame(pairs_total = 1L, pairs_shown = 1L), file.path(d, "_summary.csv"),
                   row.names = FALSE)
  h <- tight(.app_copied_ts_section(d))
  expect_match(h, '<span class="sev crit"><span class="dot"></span>Critical</span>', fixed = TRUE)
  expect_match(h, "A sensor pair marked as Critical blocks your submission", fixed = TRUE)
  # An older manifest (no severity) shows no pill and no line about pills.
  utils::write.csv(data.frame(file = "copied_01.png", pair = 1L, caption = "A caption.", alt = "An alt.",
                              stringsAsFactors = FALSE), file.path(d, "_manifest.csv"), row.names = FALSE,
                   fileEncoding = "UTF-8")
  h2 <- html_of(.app_copied_ts_section(d))
  expect_false(grepl("sev crit|blocks your submission", h2))
  expect_match(h2, "A caption.", fixed = TRUE)
})

# ---- the Review card --------------------------------------------------------------------

test_that("the copies card has a closed section of plots when the check drew some, the unanswered pairs first", {
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  dd <- list(list(key = "A|c|B|c", a = "A", b = "B", pair = "A and B: 300 measurements"),
             list(key = "C|c|D|c", a = "C", b = "D", pair = "C and D: 500 measurements"))
  # Without plots, the card is as it was.
  expect_false(grepl("<details", html_of(.app_verify_card_dup_series(dd)), fixed = TRUE))
  expect_false(grepl("<details", html_of(.app_verify_card_dup_series(dd, plots = 0L)), fixed = TRUE))
  # With them: a closed <details> after the pairs, which opens its output on the first opening.
  h <- html_of(.app_verify_card_dup_series(dd, plots = 2L))
  expect_match(h, "<details", fixed = TRUE)
  expect_false(grepl("<details[^>]* open", h))
  expect_match(h, 'data-open-input="dupser_plots_open"', fixed = TRUE)
  expect_match(h, "<summary>Show the plots of these pairs</summary>", fixed = TRUE)
  expect_match(h, 'id="verify_dupser_plots"', fixed = TRUE)
  expect_lt(regexpr("verify_dupser_2", h, fixed = TRUE)[[1L]], regexpr("<details", h, fixed = TRUE)[[1L]])
  expect_lt(regexpr("<details", h, fixed = TRUE)[[1L]], regexpr("Not ready to answer?", h, fixed = TRUE)[[1L]])
  expect_match(html_of(.app_verify_card_dup_series(dd[1], plots = 1L)),
               "<summary>Show the plot of this pair</summary>", fixed = TRUE)
  # The script that sends the input when it opens is on the page.
  js <- html_of(app_ui())
  expect_match(js, "addEventListener('toggle'", fixed = TRUE)
  expect_match(js, "data-open-input", fixed = TRUE)
})

test_that("the plots on the card are the copied series only, those not yet answered first, with the pairs left out counted", {
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  d <- withr::local_tempdir()
  item <- function(p, sev, code) list(path = fake_png(file.path(d, paste0("c", p, ".png"))), pair = p,
    caption = paste("Caption", p), alt = paste("Alt", p), severity = sev, code = code,
    name_a = paste0("A", p), name_b = paste0("B", p))
  pv <- list(copied = list(item(1L, "Major", "TS_DUPLICATE_SERIES"), item(2L, "Major", "TS_DUPLICATE_TIMEFRAME"),
                           item(3L, "Critical", "TS_DUPLICATE_SERIES")))
  its <- .app_dupser_items(pv)
  expect_identical(vapply(its, `[[`, 0L, "pair"), c(3L, 1L))     # the timeframe is not this question's
  h <- html_of(.app_dupser_plots(pv, n_unanswered = 1L))
  expect_lt(regexpr("Caption 3", h, fixed = TRUE)[[1L]], regexpr("Caption 1", h, fixed = TRUE)[[1L]])
  expect_lt(regexpr("sev crit", h, fixed = TRUE)[[1L]], regexpr("sev major", h, fixed = TRUE)[[1L]])
  expect_false(grepl("Caption 2", h, fixed = TRUE))
  expect_false(grepl("more pair", h, fixed = TRUE))
  # Three pairs still ask for an answer and one is drawn: a line says the other
  # two are not plotted.
  expect_match(html_of(.app_dupser_plots(pv, n_unanswered = 3L)),
               "2 more pairs of sensors with identical measurements are not plotted here.", fixed = TRUE)
  expect_null(.app_dupser_plots(list(copied = list(item(2L, "Major", "TS_DUPLICATE_TIMEFRAME"))), 1L))
  expect_null(.app_dupser_plots(NULL, 1L))
  expect_identical(length(.app_dupser_items(NULL)), 0L)
})

test_that("the card's pictures are sent once the section is opened, and not before", {
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib"); skip_if_not_installed("DT")
  skip_if_not_installed("callr")
  f <- pv_tab_fixture()
  dd <- list(list(key = "A|c|B|c", a = "A", b = "B", pair = "A and B: 300 measurements"))
  got <- new.env()
  shiny::testServer(app_server, {
    rv$ts_previews <- f$pv
    rv$dup_series_detections <- dd
    session$flushReact()
    got$before <- tryCatch(html_of(output$verify_dupser_plots$html), error = function(e) "")
    session$setInputs(dupser_plots_open = 1)
    session$flushReact()
    got$after <- html_of(output$verify_dupser_plots$html)
    got$opened <- rv$dupser_open
    # A new check closes it again.
    reset_downstream()
    got$reset <- list(rv$dupser_open, rv$ts_previews)
  })
  expect_false(grepl("<img", got$before, fixed = TRUE))
  expect_identical(lengths(regmatches(got$after, gregexpr("<img ", got$after, fixed = TRUE))), 1L)
  expect_match(got$after, "First caption.", fixed = TRUE)
  expect_true(got$opened)
  expect_identical(got$reset, list(FALSE, NULL))
})

# ---- the pointers ---------------------------------------------------------------------------

test_that("the check's plots are in the Back snapshot, apart from a build's", {
  expect_true("ts_previews" %in% .APP_STATE_SNAPSHOT_FIELDS)
  expect_false(any(c("review_ts_dir", "copied_ts_dir") %in% .APP_STATE_SNAPSHOT_FIELDS))
  rv <- list(ts_previews = list(flagged_dir = "x"), verdicts = c(A = "FAIL"))
  snap <- .app_snapshot_state(rv, "a decision")
  expect_identical(snap$fields$ts_previews, list(flagged_dir = "x"))
  # The app keeps the two apart and clears the check's with the other results of a run.
  src <- paste(deparse(app_server), collapse = "\n")
  src <- gsub("[[:space:]]+", " ", src)
  expect_match(src, "ts_previews = NULL", fixed = TRUE)
  expect_match(src, "rv$ts_previews <- NULL rv$dupser_open <- FALSE", fixed = TRUE)
  expect_match(src, "if (was_validate) rv$ts_previews <- res$ts_previews else if (isTRUE(res$build_full)) rv$ts_previews <- NULL",
               fixed = TRUE)
})

# ---- the workbook ------------------------------------------------------------------------------

pv_workbook <- function(path, ...) {
  fx <- pv_checked(); st <- fx$state; id <- fx$id
  suppressMessages(suppressWarnings(.write_for_review_xlsx_styled(
    path, summary_df = .build_summary_df(data.frame()), augmented_sheets = list(),
    temperature_bundle = st$temp_out$results[[id]], regime_bundle = st$regime_out$results[[id]],
    dataset_sheets = st$norm_orig[[id]], cleaned_sheets = st$norm$data[[id]],
    dup_table = st$ts_validate_results[[id]]$dup_table, verdict = "FAIL", ...)))
}

test_that("the workbook keeps its full-resolution images, makes no interactive plots by default, and draws what it needs itself", {
  skip_if_not_installed("openxlsx"); skip_if_not_installed("plotly")
  withr::local_options(mebr.review_ts_widgets = NULL, mebr.ts_preview_root = NULL)
  testthat::local_mocked_bindings(ggplotly = function(...) stop("ggplotly was called"), .package = "plotly")
  p <- file.path(withr::local_tempdir(), "X_for_review.xlsx")
  pv_workbook(p)
  rt <- file.path(dirname(p), "figures", "review-ts")
  expect_false(dir.exists(file.path(rt, "dynamic")))
  pngs <- list.files(file.path(rt, "static"), "[.]png$", full.names = TRUE)
  expect_gte(length(pngs), 1L)
  expect_identical(unname(png_wh(pngs[1])[["w"]]), 3150L)    # 350 dpi, not the preview's 150
  expect_length(list.files(file.path(rt, "copied"), "[.]png$"), 2L)
  expect_true("Timeseries findings" %in% openxlsx::getSheetNames(p))
  # A folder of an earlier run goes with the option off.
  dir.create(file.path(rt, "dynamic")); writeLines("old", file.path(rt, "dynamic", "old.html"))
  pv_workbook(p)
  expect_false(dir.exists(file.path(rt, "dynamic")))
})

test_that("the interactive plots come back with the option", {
  skip_if_not_installed("openxlsx"); skip_if_not_installed("plotly"); skip_if_not_installed("htmltools")
  withr::local_options(mebr.review_ts_widgets = TRUE, mebr.ts_preview_root = NULL)
  p <- file.path(withr::local_tempdir(), "Y_for_review.xlsx")
  pv_workbook(p)
  html <- list.files(file.path(dirname(p), "figures", "review-ts", "dynamic"), "_review-ts[.]html$")
  expect_identical(html, "Y_review-ts.html")
})

test_that("a build in the app takes the copied pictures the check kept, and a flagged plot is never taken", {
  skip_if_not_installed("openxlsx")
  fx <- pv_checked(); st <- fx$state; id <- fx$id
  root <- withr::local_tempdir()
  .ts_previews_draw(st, id, root)
  withr::local_options(mebr.ts_preview_root = root, mebr.review_ts_widgets = NULL)
  # The copied pairs come from the kept pictures; the flagged plots are drawn.
  k <- new.env(); k$copied <- 0L; k$flagged <- 0L
  of <- mebr:::.render_flagged_ts_plot; oc <- mebr:::.copied_render_pair
  testthat::local_mocked_bindings(
    .render_flagged_ts_plot = function(...) { k$flagged <- k$flagged + 1L; of(...) },
    .copied_render_pair = function(...) { k$copied <- k$copied + 1L; oc(...) },
    .package = "mebr")
  p <- file.path(withr::local_tempdir(), "Z_for_review.xlsx")
  pv_workbook(p)
  expect_identical(k$copied, 0L)
  expect_gte(k$flagged, 1L)
  expect_length(list.files(file.path(dirname(p), "figures", "review-ts", "copied"), "[.]png$"), 2L)
  # The root gone: the build draws them itself.
  unlink(root, recursive = TRUE)
  p2 <- file.path(withr::local_tempdir(), "W_for_review.xlsx")
  pv_workbook(p2)
  expect_identical(k$copied, 2L)
})

# ---- the texts -----------------------------------------------------------------------------------

test_that("the new texts are as approved them, keep the house style, and are marked in the source", {
  txt <- c(.APP_TS_COPIED_BLOCKS, .APP_TS_FLAGGED_HEADING,
           .app_ts_flagged_cap_line(1L), .app_ts_flagged_cap_line(2L), .app_ts_flagged_cap_line(1234L),
           .app_ts_not_drawn_line(3L, 0L), .app_ts_not_drawn_line(1L, 1L), .app_ts_not_drawn_line(2L, 2L),
           .app_ts_not_drawn_line(NA_integer_, 2L), .app_dupser_plots_label(1L), .app_dupser_plots_label(2L))
  dash <- paste(intToUtf8(c(0x2014L, 0x2013L), multiple = TRUE), collapse = "|")
  for (t in txt) {
    expect_false(grepl(dash, t))
    expect_false(grepl("reading|\\bfire[sd]?\\b", t, ignore.case = TRUE))
    expect_false(grepl("(?<!submission )\\btemplate", t, perl = TRUE))
    # Sentence case: a capital to begin, and a capital after every full stop.
    expect_true(grepl("^[A-Z0-9]", t))
    expect_false(grepl("[.] [a-z]", t))
  }
  expect_match(.app_ts_flagged_cap_line(1234L), "^1,234 more flagged sensors are not plotted here")
  # Word for word.
  expect_identical(.APP_TS_COPIED_BLOCKS, paste(
    "A sensor pair marked as Critical blocks your submission until you answer the question on the",
    "Review tab or correct your file. A pair marked as Major does not block submission."))
  expect_identical(.APP_TS_FLAGGED_HEADING, "Flagged sensors")
  expect_identical(.app_ts_flagged_cap_line(136L), paste(
    "136 more flagged sensors are not plotted here. The Temperature findings sheet of the review",
    "workbook lists them all."))
  expect_identical(.app_ts_flagged_cap_line(1L), paste(
    "1 more flagged sensor is not plotted here. The Temperature findings sheet of the review",
    "workbook lists it."))
  expect_identical(.app_ts_not_drawn_line(3L, 0L),
                   "The plots could not be drawn here. The Findings tab lists every finding.")
  expect_identical(.app_ts_not_drawn_line(NA_integer_, 2L),
                   "Some plots could not be drawn here. The Findings tab lists every finding.")
  expect_identical(.app_ts_not_drawn_line(2L, 2L),
                   "2 plots could not be drawn here. The Findings tab lists every finding.")
  expect_identical(.app_ts_not_drawn_line(1L, 1L),
                   "1 plot could not be drawn here. The Findings tab lists every finding.")
  expect_identical(.app_dupser_plots_label(2L), "Show the plots of these pairs")
  expect_identical(.app_dupser_plots_label(1L), "Show the plot of this pair")
})

test_that("the earlier texts are reworded: the empty tab, the How to fix strip, the copies body", {
  skip_if_not_installed("shiny")
  expect_identical(.APP_NO_TS_PLOTS, paste(
    "We did not find any issues in your time series to plot. This tab only shows plots of",
    "sensors with unusual values, spikes or flat lines, and of each sensor pair with identical",
    "measurements."))
  # The FAIL strip: step 2 says where the plots are; steps 1 and 3 are as they were.
  fail <- data.frame(severity = c("Critical", "Major"), flag_code = c("A", "B"), stringsAsFactors = FALSE)
  h <- gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(.app_findings_howto(fail))))
  expect_match(h, paste(
    "The review workbook highlights the exact cells to correct in your metadata and people sheets.",
    "Time-series findings are described in the report and in the list below, and their plots are on",
    "the Timeseries findings tab (the workbook does not carry the time-series rows)."), fixed = TRUE)
  expect_match(h, "Build and download the report and workbook with the button at the top of this page.",
               fixed = TRUE)
  expect_match(h, "Correct your file and upload it again.", fixed = TRUE)
  # The tab name in the strip is the tab's display name.
  expect_match(html_of(app_ui()), "Timeseries findings", fixed = TRUE)
  # The copies body, word for word; the card drops its last sentence when it has no plots.
  expect_identical(.APP_DUP_SERIES_BODY, paste(
    "Two separate sensors almost never have exactly the same value at 99% or more of the times they both",
    "have a measurement, so we treat each pair as a copy, and that blocks the submission. If both sensors",
    "of a pair really recorded these values, for example under the same snow cover, please say so below.",
    "That pair then becomes Major, which does not block, and your answer is recorded in the report and",
    "workbook. The plots under the pairs show where the values are the same."))
  expect_false(grepl("plots", .app_dup_series_body(0L), fixed = TRUE))
  expect_identical(.app_dup_series_body(1L), .APP_DUP_SERIES_BODY)
})

# ---- the app, end to end --------------------------------------------------------------------------

# Four loggers in two copied pairs (DemoPlot1 and 2, DemoPlot3 and 4), 300 hourly
# measurements each, within Metadata's dates, and a value of 80 in the first pair so
# that a sensor is flagged. Nothing else in it blocks.
pv_two_pairs_xlsx <- function(dir) {
  md <- .ex_sheet("Metadata")
  md$End_date_day <- 13
  rows <- lapply(1:4, function(k) {
    r <- md[1, , drop = FALSE]
    r$meta_id <- k; r$Raw_data_identifier <- sprintf("DemoPlot%d_Temperature", k)
    r$Logger_code <- sprintf("DemoPlot%d", k)
    r
  })
  n <- 300L; t <- as.POSIXct("2023-06-01", tz = "UTC") + (seq_len(n) - 1L) * 3600
  mk <- function(k, v) data.frame(Raw_data_identifier = sprintf("DemoPlot%d_Temperature", k),
    Year = as.integer(format(t, "%Y")), Month = as.integer(format(t, "%m")),
    Day = as.integer(format(t, "%d")), `Time (24H)` = format(t, "%H:%M:%S"),
    clim_ts_values = v, check.names = FALSE)
  v1 <- round(15 + 5 * sin(seq_len(n) / 6), 2); v1[200] <- 80
  v2 <- round(12 + 3 * cos(seq_len(n) / 5), 2)
  .wb(dir, id = "Copies", set = list(Metadata = do.call(rbind, rows),
    `Raw time series data` = rbind(mk(1, v1), mk(2, v1), mk(3, v2), mk(4, v2))))
}
plot_lines <- function(err) grep("^\\[mebr-plot\\]", err, value = TRUE)

test_that("a check draws the plots, the tab and the card show them before any build, an answer reuses them, and Back restores them (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- pv_two_pairs_xlsx(withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Copies.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    got$err <- capture.output(type = "message", {
      session$setInputs(check = 1)
      got$checked <- pump_until(session, function() run_finished(rv))
    })
    got$verdict <- unname(rv$verdicts)
    got$pv1 <- rv$ts_previews
    got$build_dirs1 <- list(rv$review_ts_dir, rv$copied_ts_dir, rv$figures_dir)
    got$tab1 <- html_of(output$timeseries_panel$html)
    got$cards1 <- html_of(output$verify_cards$html)
    got$findings1 <- html_of(output$flags$html)
    got$yf1 <- html_of(output$yf_panel$html)
    got$man1 <- utils::read.csv(file.path(rv$ts_previews$flagged_dir, "_manifest.csv"),
                                stringsAsFactors = FALSE, colClasses = "character")
    got$dir_exists <- dir.exists(file.path(out_dir, "ts_previews"))
    # The section is closed until it is opened; then it holds the two pairs, unanswered first.
    got$before_open <- tryCatch(html_of(output$verify_dupser_plots$html), error = function(e) "")
    session$setInputs(dupser_plots_open = 1)
    session$flushReact()
    got$opened <- html_of(output$verify_dupser_plots$html)

    # The first pair is not a copy, the second is or the submitter is not sure: a re-check.
    got$err2 <- capture.output(type = "message", {
      session$setInputs(verify_dupser_1 = "no", verify_dupser_2 = "yes")
      session$setInputs(verify_apply = 1)
      pump_until(session, function() !is.null(rv$proc), max_real_secs = 30)
      got$rechecked <- pump_until(session, function() run_finished(rv))
    })
    got$pv2 <- rv$ts_previews
    got$opened2 <- html_of(output$verify_dupser_plots$html)

    # Back restores the plots of the check before the answer, with the rest of that step.
    session$setInputs(verify_step_back = 1)
    session$setInputs(confirm_step_back = 1)
    got$pv3 <- rv$ts_previews
  })
  expect_true(got$checked)
  expect_identical(got$verdict, "FAIL")
  # The plots are the check's, and no build has run.
  pv <- got$pv1
  expect_false(is.null(pv))
  expect_gte(pv$flagged_n, 1L)
  expect_identical(vapply(pv$copied, `[[`, "", "severity"), c("Critical", "Critical"))
  expect_true(got$dir_exists)
  expect_true(all(vapply(got$build_dirs1, is.null, TRUE)))
  # The tab: the copied pairs first, with their severity, then the flagged sensors.
  expect_match(got$tab1, "Sensors showing identical measurements", fixed = TRUE)
  expect_match(got$tab1, "sev crit", fixed = TRUE)
  expect_match(got$tab1, ">Flagged sensors<", fixed = TRUE)
  expect_false(grepl("Build the report and workbook, or the package", got$tab1, fixed = TRUE))
  expect_lt(regexpr("Sensors showing identical measurements", got$tab1, fixed = TRUE)[[1L]],
            regexpr(">Flagged sensors<", got$tab1, fixed = TRUE)[[1L]])
  # The Findings tab points at them: a line above the list with the number of distinct sensors
  # plotted (the flagged ones and the two of each pair, a sensor in both once), a link on the card
  # of the copied series and on the cards of the flagged sensors, and the words on the Your file
  # tab are a link.
  expect_true("codes" %in% names(got$man1))
  sensors <- unique(c(got$man1$rdi, unlist(lapply(pv$copied, function(x) c(x$name_a, x$name_b)))))
  expect_match(got$findings1, sprintf("The plots of %d sensors are on the", length(sensors)), fixed = TRUE)
  expect_lt(regexpr("sensors are on the", got$findings1, fixed = TRUE)[[1L]],
            regexpr("flags-accordion", got$findings1, fixed = TRUE)[[1L]])
  expect_match(got$findings1, "Show the plots on the Timeseries findings tab", fixed = TRUE)
  expect_match(got$findings1, "data-tab=\"Flagged timeseries\" data-scroll=\"ts_copied_anchor\"", fixed = TRUE)
  expect_match(got$findings1, "data-tab=\"Flagged timeseries\" data-scroll=\"ts_flagged_anchor\"", fixed = TRUE)
  expect_match(got$yf1, "<a class=\"mebr-tab-link\" data-tab=\"Flagged timeseries\" data-scroll=\"details_anchor\" href=\"#\">Timeseries findings tab</a>.", fixed = TRUE)
  # The card has its closed section, with no picture in it until it is opened.
  expect_match(got$cards1, "Show the plots of these pairs", fixed = TRUE)
  expect_false(grepl("<img", got$before_open, fixed = TRUE))
  expect_identical(lengths(regmatches(got$opened, gregexpr("<img ", got$opened, fixed = TRUE))), 2L)
  # The log line: the plots' own, counted apart from the check, before the run's.
  pl <- plot_lines(got$err)
  expect_length(pl, 1L)
  expect_match(pl, paste0(" ref=MDB-[0-9]{8}-[0-9]{6}-[0-9a-f]{4} fp=[0-9a-f]{12} flagged=", pv$flagged_n,
                          " copied=2 reused=0 failed=0 secs=[0-9.]+ cache=miss version="))
  runs <- grep("^\\[mebr-run\\]", got$err, value = TRUE)
  expect_length(runs, 1L)
  expect_match(runs, " checks_failed=0 ", fixed = TRUE)
  expect_lt(grep("^\\[mebr-plot\\]", got$err), grep("^\\[mebr-run\\]", got$err))
  # The answer changed nothing that is plotted: the same pictures, a new severity, and
  # the pair that still blocks first on the card.
  expect_true(got$rechecked)
  pl2 <- plot_lines(got$err2)
  expect_length(pl2, 1L)
  expect_match(pl2, " reused=[1-9][0-9]* failed=0 .* cache=hit ")
  pv2 <- got$pv2
  expect_identical(pv2$flagged_dir, pv$flagged_dir)
  expect_identical(vapply(pv2$copied, `[[`, "", "severity"), c("Critical", "Major"))
  expect_identical(sort(vapply(pv2$copied, `[[`, "", "path")), sort(vapply(pv$copied, `[[`, "", "path")))
  expect_lt(regexpr("sev crit", got$opened2, fixed = TRUE)[[1L]], regexpr("sev major", got$opened2, fixed = TRUE)[[1L]])
  # And Back: the plots of the check before the answer (both Critical, as drawn first).
  expect_identical(got$pv3, pv)
})

test_that("a check whose plots cannot be drawn is the same check: the verdict and the findings stand, the plots are left out, and the line says so (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- pv_two_pairs_xlsx(withr::local_tempdir())
  run <- function(spoil) {
    got <- new.env()
    shiny::testServer(app_server, {
      session$setInputs(file = data.frame(name = "Copies.xlsx", size = file.size(fx), type = "",
                                          datapath = fx, stringsAsFactors = FALSE))
      # A file where the plots' folder should be: nothing can be written there. After the
      # upload, which clears the session's folder.
      if (spoil) file.create(file.path(out_dir, "ts_previews"))
      got$err <- capture.output(type = "message", {
        session$setInputs(check = 1)
        got$checked <- pump_until(session, function() run_finished(rv))
      })
      got$verdict <- unname(rv$verdicts)
      got$flags <- rv$flags[, c("flag_code", "severity")]
      got$error <- rv$error
      got$pv <- rv$ts_previews
      got$tab <- html_of(output$timeseries_panel$html)
      got$cards <- html_of(output$verify_cards$html)
      got$findings <- html_of(output$flags$html)
    })
    got
  }
  bad <- run(TRUE)
  ok <- run(FALSE)
  expect_true(bad$checked)
  expect_null(bad$error)
  # The check is the one it is without the trouble.
  expect_identical(bad$verdict, ok$verdict)
  expect_identical(bad$flags, ok$flags)
  # The plots are left out, and the tab says that some could not be drawn, not that there is nothing to plot.
  expect_gt(bad$pv$failed, 0L)
  # And nothing on the Findings tab points at plots that are not there.
  expect_false(grepl("ts-link|The plots? of [0-9]+ sensors? (is|are) on the", bad$findings))
  expect_identical(bad$pv$flagged_n, 0L)
  expect_length(bad$pv$copied, 0L)
  expect_match(bad$tab, "The plots could not be drawn here. The Findings tab lists every finding.", fixed = TRUE)
  expect_false(grepl(.APP_NO_TS_PLOTS, bad$tab, fixed = TRUE))
  expect_false(grepl("Show the plots of these pairs", bad$cards, fixed = TRUE))
  # The line counts the failure on its own, and the run's line does not.
  pl <- plot_lines(bad$err)
  expect_length(pl, 1L)
  expect_match(pl, " flagged=0 copied=0 reused=0 failed=[1-9][0-9]* ", perl = TRUE)
  runs <- grep("^\\[mebr-run\\]", bad$err, value = TRUE)
  expect_match(runs, " checks_failed=0 ", fixed = TRUE)
  expect_length(grep("[mebr-check]", bad$err, fixed = TRUE), 0L)
  # The same file without the trouble drew them.
  expect_gt(length(ok$pv$copied), 0L)
})

test_that("with the switch off nothing is drawn at the check, no line is written, and the tab is as it was (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  withr::local_options(mebr.app_ts_plots_at_check = FALSE)
  fx <- pv_two_pairs_xlsx(withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Copies.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    got$err <- capture.output(type = "message", {
      session$setInputs(check = 1)
      got$checked <- pump_until(session, function() run_finished(rv))
    })
    got$verdict <- unname(rv$verdicts)
    got$pv <- rv$ts_previews
    got$dir <- dir.exists(file.path(out_dir, "ts_previews"))
    got$tab <- html_of(output$timeseries_panel$html)
    got$cards <- html_of(output$verify_cards$html)
    got$findings <- html_of(output$flags$html)
    got$yf <- html_of(output$yf_panel$html)
  })
  expect_true(got$checked)
  expect_identical(got$verdict, "FAIL")
  expect_null(got$pv)
  expect_false(got$dir)
  expect_length(plot_lines(got$err), 0L)
  # No plots, no links to them: none on the cards, no line over the list. The words on the
  # Your file tab are a link all the same, since the tab is there.
  expect_false(grepl("ts-link|The plots? of [0-9]+ sensors? (is|are) on the", got$findings))
  expect_false(grepl("Show the plots? on the Timeseries findings tab", got$findings))
  expect_match(got$yf, "<a class=\"mebr-tab-link\" data-tab=\"Flagged timeseries\" data-scroll=\"details_anchor\" href=\"#\">Timeseries findings tab</a>.", fixed = TRUE)
  expect_match(got$tab, "Build the report and workbook, or the package, to see plots of any flagged sensors.",
               fixed = TRUE)
  expect_false(grepl("<img|Flagged sensors|identical measurements", got$tab))
  expect_false(grepl("Show the plots of these pairs", got$cards, fixed = TRUE))
})

test_that("a file the estimate says may not fit is not tried: no plots, and the line says why (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- pv_two_pairs_xlsx(withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Copies.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    # The estimate made for the upload says it may not fit (the "large" answer).
    rv$preflight <- list(decision = "warn", est_peak_gib = 1)
    got$err <- capture.output(type = "message", {
      launch_run("validate")
      got$checked <- pump_until(session, function() run_finished(rv))
    })
    got$verdict <- unname(rv$verdicts)
    got$pv <- rv$ts_previews
    got$dir <- dir.exists(file.path(out_dir, "ts_previews"))
    got$tab <- html_of(output$timeseries_panel$html)
  })
  expect_true(got$checked)
  expect_identical(got$verdict, "FAIL")
  expect_null(got$pv)
  expect_false(got$dir)
  pl <- plot_lines(got$err)
  expect_length(pl, 1L)
  expect_match(pl, " flagged=0 copied=0 reused=0 failed=0 secs=0.0 cache=skipped ", fixed = TRUE)
  expect_match(got$tab, "Build the report and workbook, or the package", fixed = TRUE)
})

test_that("a build that runs in full has plots of its own, and the check's are dropped; one that resumes keeps them (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "readxl")) skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_app_worker()
  dir <- withr::local_tempdir()
  fx <- pv_files(dir, series = FALSE)
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Demo.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)), info = "the check did not finish")
    got$verdict <- unname(rv$verdicts)
    got$pv <- rv$ts_previews
    # The worker's state is gone, so the build has to run the check again itself.
    clear_worker_state()
    session$setInputs(heights_unit = "cm")
    session$setInputs(major_choice = "as_is")
    session$setInputs(generate = 1)
    got$during <- rv$ts_previews
    expect_true(pump_until(session, function() identical(rv$dl_kind, "package"), max_real_secs = 400),
                info = "the build did not finish")
    got$after <- rv$ts_previews
    got$static <- rv$review_ts_dir
    got$copied <- rv$copied_ts_dir
    # What is read from the files has to be read before the session ends and takes its folder.
    png1 <- list.files(rv$review_ts_dir, "[.]png$", full.names = TRUE)[1]
    got$png_w <- png_wh(png1)[["w"]]
    got$png_b64 <- substr(base64enc::base64encode(png1), 1, 200)
    session$flushReact()
    got$tab <- html_of(output$timeseries_panel$html)
    got$findings <- html_of(output$flags$html)
  })
  expect_identical(got$verdict, "PASS")
  expect_false(is.null(got$pv))
  # Until the build has plots of its own, the check's stay.
  expect_identical(got$during, got$pv)
  # After a build that ran in full the check's are dropped and the build's are shown.
  expect_null(got$after)
  expect_false(is.null(got$static))
  expect_false(is.null(got$copied))
  expect_match(got$tab, ">Flagged sensors<", fixed = TRUE)
  expect_match(got$tab, "Sensors showing identical measurements", fixed = TRUE)
  expect_match(got$tab, 'class="sev major"', fixed = TRUE)
  # The Findings tab links to the build's plots as it did to the check's: the flagged sensor and
  # the two of the copied timeframe (a build's manifests carry the sensors and the findings).
  expect_match(got$findings, "The plots of 3 sensors are on the", fixed = TRUE)
  expect_match(got$findings, "Show the plot on the Timeseries findings tab", fixed = TRUE)
  expect_true(grepl(got$png_b64, got$tab, fixed = TRUE))
  # The check's plots were at 150 dpi, the build's are the workbook's own.
  expect_gt(got$png_w, 1350L)
})
