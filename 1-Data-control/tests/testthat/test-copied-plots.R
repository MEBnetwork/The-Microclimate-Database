# The plots of the copied pairs on the app's Timeseries findings tab: for each
# pair of sensors of TS_DUPLICATE_SERIES or TS_DUPLICATE_TIMEFRAME, the two
# sensors over the period they share with the timeframe(s) shaded, and the start
# and the end of the timeframe zoomed. Made by the build, and as previews by the
# app's check (ts_previews.R), from the table of the "Identical measurements"
# tab, never by a second detection; shown in a section of their own before the
# flagged-sensor plots.

skip_if_not_installed("ggplot2")
skip_if_not_installed("cowplot")

# ---- fixtures: the shapes of test-duplicate-timeframe.R -------------------------

cp_ts <- function(series, start = as.POSIXct("2021-11-04", tz = "UTC"), step = 900) {
  do.call(rbind, lapply(names(series), function(id) {
    v <- series[[id]]; t <- start + (seq_along(v) - 1L) * step
    data.frame(Raw_data_identifier = id, Year = as.integer(format(t, "%Y")),
               Month = as.integer(format(t, "%m")), Day = as.integer(format(t, "%d")),
               `Time (24H)` = format(t, "%H:%M:%S"), clim_ts_values = v,
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
}
cp_wave <- function(n, shift = 0) round(10 + 5 * sin((seq_len(n) + shift) / 20), 4)
cp_md <- function(ids, height = seq(100, by = -85, length.out = length(ids)))
  data.frame(meta_id = seq_along(ids), Raw_data_identifier = ids, Logger_code = ids,
             Microclimate_measurement = "TEMPERATURE", Sensor_height = height,
             stringsAsFactors = FALSE)
cp_sheets <- function(series, ...)
  list(Metadata = cp_md(names(series)), Timeseries = cp_ts(series, ...))
cp_find <- function(sheets) .dup_series_findings(sheets, timeframe = TRUE)
# Metadata with a measurement and a unit for the two sensors, for the title of the y axis.
cp_md_units <- function(meas = "TEMPERATURE", unit = "CELSIUS", ids = c("A", "B"))
  data.frame(meta_id = seq_along(ids), Raw_data_identifier = ids, Microclimate_measurement = meas,
             Unit = unit, stringsAsFactors = FALSE)
png_size <- function(path) {
  d <- dim(png::readPNG(path, native = TRUE))
  c(w = d[2], h = d[1])
}
# Two sensors with a wave of their own that agree in the timeframes starting at the places
# in `at`, each as long as the same place in `len`, in `n` measurements.
cp_multi <- function(at, len, n = 6000L) {
  a <- cp_wave(n); b <- cp_wave(n, 9)
  for (k in seq_along(at)) { i <- at[k] + seq_len(len[k]) - 1L; b[i] <- a[i] }
  list(A = a, B = b)
}
# What the plot builder called a panel with, in order: top, start, end of each pair.
capture_panels <- function(env = parent.frame()) {
  calls <- new.env(); calls$all <- list()
  orig <- mebr:::.copied_panel
  testthat::local_mocked_bindings(
    .copied_panel = function(a, b, rects, xlim, title, legend = FALSE, lw = 1, edge = NULL,
                             ylab = .COPIED_TXT_YAXIS) {
      calls$all[[length(calls$all) + 1L]] <- list(a = a, b = b, rects = rects, xlim = xlim,
                                                  title = title, legend = legend, edge = edge,
                                                  ylab = ylab)
      orig(a, b, rects, xlim, title, legend, lw, edge, ylab)
    },
    .package = "mebr", .env = env)
  calls
}

test_that("a copied series and a copied timeframe each get one plot, with the findings' words", {
  n <- 3000L
  a <- cp_wave(n); b <- cp_wave(n, 9); d <- cp_wave(n, 40)
  b[1001:1300] <- d[1001:1300]
  sheets <- cp_sheets(list(A = a, C = a, B = b, D = d))
  r <- cp_find(sheets)
  expect_identical(r$flags$flag, c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME"))
  out <- withr::local_tempdir()
  res <- .build_copied_pair_plots(r$table, sheets, out)
  # One plot for the copied series (pair 1) and one for the timeframe (pair 2).
  expect_length(res, 2L)
  expect_identical(vapply(res, `[[`, 0L, "pair"), c(1L, 2L))
  for (x in res) {
    expect_true(file.exists(x$path))
    expect_true(all(png_size(x$path) > c(w = 900, h = 600)))
  }
  man <- utils::read.csv(file.path(out, "_manifest.csv"), stringsAsFactors = FALSE,
                         colClasses = "character", fileEncoding = "UTF-8")
  expect_identical(names(man), c("file", "pair", "caption", "alt", "severity", "code", "name_a", "name_b"))
  # The two sensors of each pair, for the Findings tab's count of the sensors plotted.
  expect_identical(man$name_a, vapply(res, `[[`, "", "name_a"))
  expect_identical(man$name_b, vapply(res, `[[`, "", "name_b"))
  expect_identical(man$severity, c("Critical", "Major"))
  expect_identical(man$code, c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME"))
  expect_identical(man$file, c("copied_01.png", "copied_02.png"))
  expect_true(all(file.exists(file.path(out, man$file))))
  sm <- utils::read.csv(file.path(out, "_summary.csv"))
  expect_identical(c(sm$pairs_total, sm$pairs_shown), c(2L, 2L))
  # The captions name the two sensors with Metadata's words, as the findings do,
  # and write the dates as they do (.dup_when_phrase).
  expect_identical(man$caption[1], paste(
    "A (Temperature, +100 cm) and C (Temperature, +15 cm): identical measurements at every",
    "time both sensors have a measurement, from 4 November 2021 at 00:00 to 5 December 2021",
    "at 05:45."))
  expect_identical(man$caption[2], paste(
    "B (Temperature, -70 cm) and D (Temperature, -155 cm): identical measurements at 300",
    "consecutive times, from 14 November 2021 at 10:00 to 17 November 2021 at 12:45."))
  # Alt text: what the lines are, what the plots show, the caption.
  expect_identical(man$alt[2], paste(
    "Line plot of B (solid line) and D (dashed line) over the period both have measurements, with",
    "their identical measurements shaded. Below it, two zoomed plots: where the identical",
    "measurements begin (left) and where they end (right).", man$caption[2]))
  expect_false(anyNA(c(man$caption, man$alt)))
})

test_that("several timeframes of a pair are all shaded in one top plot, the zooms on the longest", {
  s <- cp_multi(at = c(501L, 2501L, 4501L), len = c(260L, 420L, 300L))
  sheets <- cp_sheets(s)
  r <- cp_find(sheets)
  # Three timeframes of one pair, on the tab as "1 of 3" ... "3 of 3".
  expect_identical(r$table$Timeframe, rep(c("1 of 3", "2 of 3", "3 of 3"), each = 2L))
  expect_identical(unique(r$table$Pair), 1L)
  calls <- capture_panels()
  out <- withr::local_tempdir()
  res <- .build_copied_pair_plots(r$table, sheets, out)
  expect_length(res, 1L)                       # one plot for the pair, not three
  expect_length(calls$all, 3L)                 # top, start, end
  top <- calls$all[[1L]]; start <- calls$all[[2L]]; end <- calls$all[[3L]]
  # The top plot: all three timeframes shaded.
  expect_identical(nrow(top$rects), 3L)
  expect_identical(sort(top$rects$xmax - top$rects$xmin) / 900 + 1, c(260, 300, 420))
  # The zooms: the longest, timeframe 2 of 3, 420 measurements, at its own edges.
  expect_identical(start$title, "Where the identical measurements begin (timeframe 2 of 3)")
  expect_identical(end$title, "Where the identical measurements end (timeframe 2 of 3)")
  # The top panel is titled with the two sensors, and is the only one with the key of the shading.
  expect_identical(top$title, "A (solid blue line) and B (dashed orange line)")
  expect_true(top$legend)
  expect_false(start$legend || end$legend)
  longest <- top$rects[which.max(top$rects$xmax - top$rects$xmin), ]
  expect_equal(start$edge, longest$xmin)
  expect_equal(end$edge, longest$xmax)
  # Said in the caption.
  cap <- res[[1L]]$caption
  expect_match(cap, "3 timeframes of consecutive measurements that are the same in both sensors, all shaded in the top plot.", fixed = TRUE)
  expect_match(cap, "The two zoomed plots show the longest, timeframe 2 of 3: 420 consecutive measurements, from ", fixed = TRUE)
})

test_that("the zoomed panels hold every measurement near the edge: nothing is decimated there", {
  # 40,000 measurements at 15 minutes: the top line is thinned to the plot cap, the zooms are not.
  n <- 40000L
  s <- cp_multi(at = 20001L, len = 400L, n = n)
  sheets <- cp_sheets(s)
  r <- cp_find(sheets)
  calls <- capture_panels()
  res <- .build_copied_pair_plots(r$table, sheets, withr::local_tempdir())
  expect_length(res, 1L)
  top <- calls$all[[1L]]; start <- calls$all[[2L]]; end <- calls$all[[3L]]
  expect_lte(nrow(top$a), .TS_PLOT_SAMPLE_CAP + 2L)
  expect_gt(40000L, nrow(top$a))
  # 3 days either side at 15 minutes: 6 x 96 measurements, plus the one just past each end.
  expect_gte(nrow(start$a), 6L * 96L)
  expect_lte(nrow(start$a), 6L * 96L + 4L)
  expect_gte(nrow(end$b), 6L * 96L)
  expect_identical(nrow(start$a), nrow(start$b))
})

test_that("at most 20 pairs are plotted, the largest first, and the rest are counted", {
  # 22 copied series of 200 + 25 k measurements each: the two smallest are left out.
  ks <- 1:22
  ser <- list()
  for (k in ks) {
    v <- cp_wave(200L + 25L * k, shift = 37L * k)
    ser[[sprintf("P%02da", k)]] <- v; ser[[sprintf("P%02db", k)]] <- v
  }
  sheets <- cp_sheets(ser)
  r <- .dup_series_findings(sheets, timeframe = FALSE)
  expect_identical(max(r$table$Pair), 22L)
  # The drawing is not what is tested here: a stand-in writes the file.
  testthat::local_mocked_bindings(
    .copied_render_pair = function(fr, sa, sb, png_path, ylab) { writeBin(as.raw(c(137, 80, 78, 71)), png_path); png_path },
    .package = "mebr")
  out <- withr::local_tempdir()
  res <- .build_copied_pair_plots(r$table, sheets, out)
  expect_identical(.COPIED_PLOT_CAP, 20L)
  expect_length(res, 20L)
  expect_identical(attr(res, "total"), 22L)
  # The largest first: P22, P21, ..., P03; P01 and P02 are not plotted.
  shown <- vapply(res, `[[`, "", "caption")
  expect_true(startsWith(shown[1L], "P22a (") && startsWith(shown[20L], "P03a ("))
  expect_false(any(grepl("P01a|P02a", shown)))
  sm <- utils::read.csv(file.path(out, "_summary.csv"))
  expect_identical(c(sm$pairs_total, sm$pairs_shown), c(22L, 20L))
  expect_length(list.files(out, "[.]png$"), 20L)
  # A smaller cap is a parameter, not a number written in the loop.
  res2 <- .build_copied_pair_plots(r$table, sheets, withr::local_tempdir(), cap = 3L)
  expect_length(res2, 3L)
  expect_identical(attr(res2, "total"), 22L)
})

test_that("the tab says how many more pairs there are, and that the Identical measurements sheet lists them", {
  skip_if_not_installed("bslib")
  d <- withr::local_tempdir()
  for (i in 1:2) writeBin(as.raw(c(137, 80, 78, 71)), file.path(d, sprintf("copied_%02d.png", i)))
  utils::write.csv(data.frame(file = c("copied_01.png", "copied_02.png"), pair = 1:2,
                              caption = c("First caption.", "Second caption."),
                              alt = c("First alt.", "Second alt."), stringsAsFactors = FALSE),
                   file.path(d, "_manifest.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  utils::write.csv(data.frame(pairs_total = 22L, pairs_shown = 2L),
                   file.path(d, "_summary.csv"), row.names = FALSE)
  h <- paste(as.character(.app_copied_ts_section(d)), collapse = " ")
  expect_match(h, ">Sensors showing identical measurements<", fixed = TRUE)
  expect_match(h, .APP_COPIED_INTRO, fixed = TRUE)
  expect_match(h, "20 more pairs of sensors with identical measurements are not plotted here. The Identical measurements sheet of the review workbook lists all the pairs.", fixed = TRUE)
  expect_identical(.app_copied_cap_line(1L), paste(
    "1 more pair of sensors with identical measurements is not plotted here. The Identical",
    "measurements sheet of the review workbook lists all the pairs."))
  expect_identical(.app_copied_cap_line(1234L), paste(
    "1,234 more pairs of sensors with identical measurements are not plotted here. The Identical",
    "measurements sheet of the review workbook lists all the pairs."))
  # An image each, with its alt text and its caption beneath.
  expect_identical(lengths(regmatches(h, gregexpr("<img ", h, fixed = TRUE))), 2L)
  expect_match(h, "alt=\"First alt.\"", fixed = TRUE)
  expect_match(h, "<figcaption class=\"text-muted small mt-1\">Second caption.</figcaption>", fixed = TRUE)
  # No line when nothing is left out.
  utils::write.csv(data.frame(pairs_total = 2L, pairs_shown = 2L),
                   file.path(d, "_summary.csv"), row.names = FALSE)
  h2 <- paste(as.character(.app_copied_ts_section(d)), collapse = " ")
  expect_false(grepl("more pair", h2, fixed = TRUE))
  # Nothing to show: no section.
  expect_null(.app_copied_ts_section(NULL))
  expect_null(.app_copied_ts_section(NA_character_))
  expect_null(.app_copied_ts_section(file.path(d, "none")))
  expect_null(.app_copied_ts_section(withr::local_tempdir()))
})

test_that("no copied pair, no plot, and no plot of an earlier run is left", {
  sheets <- cp_sheets(list(A = cp_wave(500), B = cp_wave(500, 9)))
  r <- cp_find(sheets)
  expect_null(r$table)
  out <- file.path(withr::local_tempdir(), "figures", "review-ts", "copied")
  expect_null(.build_copied_pair_plots(r$table, sheets, out))
  expect_false(dir.exists(out))                  # nothing made for nothing
  expect_null(.build_copied_pair_plots(NULL, sheets, out))
  expect_null(.build_copied_pair_plots(data.frame(), sheets, out))
  # The files of an earlier run go, and only those.
  dir.create(out, recursive = TRUE)
  for (f in c("copied_01.png", "copied_02.png", "_manifest.csv", "_summary.csv", "keep.txt"))
    writeLines("x", file.path(out, f))
  expect_null(.build_copied_pair_plots(NULL, sheets, out))
  expect_identical(list.files(out), "keep.txt")
  # And a table of another shape is not read as the checks' table.
  expect_null(.copied_frames(data.frame(x = 1:2)))
})

test_that("a pair whose dates cannot be placed, or whose sensor is not in the sheets, is left out and counted", {
  n <- 3000L
  a <- cp_wave(n); b <- cp_wave(n, 9); d <- cp_wave(n, 40)
  b[1001:1300] <- d[1001:1300]
  sheets <- cp_sheets(list(A = a, C = a, B = b, D = d))
  r <- cp_find(sheets)
  # The copied series of the table is not in the sheets given (they hold B and D only).
  only_bd <- sheets
  only_bd$Timeseries <- sheets$Timeseries[sheets$Timeseries$Raw_data_identifier %in% c("B", "D"), ]
  out <- withr::local_tempdir()
  res <- .build_copied_pair_plots(r$table, only_bd, out)
  expect_length(res, 1L)
  expect_identical(attr(res, "total"), 2L)
  expect_identical(utils::read.csv(file.path(out, "_summary.csv"))$pairs_shown, 1L)
  # A pair of the table with no date: nothing can be placed.
  tb <- r$table
  tb$From[tb$Pair == 1L] <- ""; tb$To[tb$Pair == 1L] <- ""
  res2 <- .build_copied_pair_plots(tb, sheets, withr::local_tempdir())
  expect_length(res2, 1L)
  expect_identical(attr(res2, "total"), 2L)
})

test_that("nothing is detected again: the plots come from the table the checks left", {
  n <- 3000L
  a <- cp_wave(n); b <- cp_wave(n, 9); d <- cp_wave(n, 40)
  b[1001:1300] <- d[1001:1300]
  sheets <- cp_sheets(list(A = a, C = a, B = b, D = d))
  r <- cp_find(sheets)
  boom <- function(...) stop("the detection was run again")
  testthat::local_mocked_bindings(
    .dup_series_findings = boom, .dup_series_findings_of = boom, .dup_series_pairs = boom,
    .dup_timeframe_findings = boom, .dup_timeframe_pairs = boom, .timeframe_pair_runs = boom,
    .timeframe_candidates = boom, .dup_merge_timeframe = boom,
    .package = "mebr")
  res <- .build_copied_pair_plots(r$table, sheets, withr::local_tempdir())
  expect_length(res, 2L)
})

test_that("the plots are made where the review workbook is written, under figures/review-ts/copied", {
  skip_if_not_installed("openxlsx")
  n <- 3000L
  a <- cp_wave(n); b <- cp_wave(n, 9); d <- cp_wave(n, 40)
  b[1001:1300] <- d[1001:1300]
  sheets <- cp_sheets(list(A = a, C = a, B = b, D = d))
  r <- cp_find(sheets)
  sdf <- data.frame(
    `Flag code` = "TS_DUPLICATE_SERIES", Severity = "CRITICAL", Kind = "issue", Source = "",
    Description = "", Sheet = "TIMESERIES", Column = "RAW_DATA_IDENTIFIER", `Example value` = "",
    `Rows affected` = "Sheet-level", `Sample rows` = "", `Suggested action` = "",
    check.names = FALSE, stringsAsFactors = FALSE)
  boom <- function(...) stop("the detection was run again")
  testthat::local_mocked_bindings(.dup_series_findings = boom, .dup_series_pairs = boom,
                                  .dup_timeframe_pairs = boom, .package = "mebr")
  path <- file.path(withr::local_tempdir(), "X_for_review.xlsx")
  .write_for_review_xlsx_styled(path, sdf, augmented_sheets = list(), verdict = "FAIL",
                                dataset_sheets = sheets, cleaned_sheets = sheets,
                                dup_table = r$table)
  dd <- file.path(dirname(path), "figures", "review-ts", "copied")
  expect_identical(list.files(dd, "[.]png$"), c("copied_01.png", "copied_02.png"))
  expect_true(all(file.exists(file.path(dd, c("_manifest.csv", "_summary.csv")))))
  # The workbook is as before: its Identical measurements tab lists the pairs.
  expect_true("Identical measurements" %in% openxlsx::getSheetNames(path))
  # The cleaned sheets are the ones drawn when there are some; the sheets as submitted otherwise.
  p2 <- file.path(withr::local_tempdir(), "Y_for_review.xlsx")
  .write_for_review_xlsx_styled(p2, sdf, augmented_sheets = list(), verdict = "FAIL",
                                dataset_sheets = sheets, dup_table = r$table)
  expect_length(list.files(file.path(dirname(p2), "figures", "review-ts", "copied"), "[.]png$"), 2L)
  # No table, no folder.
  p3 <- file.path(withr::local_tempdir(), "Z_for_review.xlsx")
  .write_for_review_xlsx_styled(p3, sdf, augmented_sheets = list(), verdict = "FAIL",
                                dataset_sheets = sheets)
  expect_false(dir.exists(file.path(dirname(p3), "figures", "review-ts", "copied")))
  # A plot that cannot be drawn is a warning, never a workbook that is not written.
  testthat::local_mocked_bindings(.build_copied_pair_plots = function(...) stop("no plot"),
                                  .package = "mebr")
  p4 <- file.path(withr::local_tempdir(), "W_for_review.xlsx")
  expect_warning(.write_for_review_xlsx_styled(p4, sdf, augmented_sheets = list(),
                                               verdict = "FAIL", dataset_sheets = sheets,
                                               dup_table = r$table), "copied plots")
  expect_true(file.exists(p4))
})

test_that("a build's plots are the tab's when the check drew none: the copied pairs first, alone when no sensor is flagged", {
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  d <- withr::local_tempdir()
  cp <- file.path(d, "copied"); dir.create(cp)
  writeBin(as.raw(c(137, 80, 78, 71)), file.path(cp, "copied_01.png"))
  utils::write.csv(data.frame(file = "copied_01.png", pair = 1L, caption = "A caption.", alt = "An alt.",
                              stringsAsFactors = FALSE), file.path(cp, "_manifest.csv"), row.names = FALSE,
                   fileEncoding = "UTF-8")
  utils::write.csv(data.frame(pairs_total = 1L, pairs_shown = 1L), file.path(cp, "_summary.csv"),
                   row.names = FALSE)
  st <- file.path(d, "static"); dir.create(st)
  writeBin(as.raw(c(137, 80, 78, 71)), file.path(st, "a.png"))
  fig <- file.path(d, "figures"); dir.create(fig)
  got <- new.env()
  shiny::testServer(app_server, {
    # Before a build: the line that asks for a build.
    got$before <- paste(output$timeseries_panel$html, collapse = "")
    rv$figures_dir <- fig
    # A build with the plots of the copied pairs only.
    rv$copied_ts_dir <- cp
    session$flushReact()
    got$only_copied <- paste(output$timeseries_panel$html, collapse = "")
    # With flagged-sensor plots too: the copied section first, then the two lines
    # about the flagged sensors, then their plots.
    rv$review_ts_dir <- st
    session$flushReact()
    got$both <- paste(output$timeseries_panel$html, collapse = "")
    # With neither: the line.
    rv$review_ts_dir <- NULL; rv$copied_ts_dir <- NULL
    session$flushReact()
    got$neither <- paste(output$timeseries_panel$html, collapse = "")
    session$close()
  })
  expect_match(got$before, "Build the report and workbook, or the package", fixed = TRUE)
  expect_match(got$only_copied, "Sensors showing identical measurements", fixed = TRUE)
  expect_false(grepl(.APP_NO_TS_PLOTS, got$only_copied, fixed = TRUE))
  expect_false(grepl("These timeseries checks are advisory", got$only_copied, fixed = TRUE))
  expect_match(got$both, "These are the sensors a check flagged.", fixed = TRUE)
  expect_match(got$both, "These timeseries checks are advisory", fixed = TRUE)
  # The copied pairs come first (they can block); the advisory sentence is the flagged
  # sensors' alone, under their own heading.
  expect_lt(regexpr("Sensors showing identical measurements", got$both, fixed = TRUE)[1L],
            regexpr(">Flagged sensors<", got$both, fixed = TRUE)[1L])
  expect_lt(regexpr(">Flagged sensors<", got$both, fixed = TRUE)[1L],
            regexpr("These timeseries checks are advisory", got$both, fixed = TRUE)[1L])
  pos <- function(s) regexpr(s, got$both, fixed = TRUE)[1L]
  # The flagged sensors' plot (the last figure on the tab) follows the two lines, and
  # the copied pair's figure comes before them.
  figs <- gregexpr("app-figure", got$both, fixed = TRUE)[[1L]]
  expect_length(figs, 2L)
  expect_lt(pos("These timeseries checks are advisory"), max(figs))
  expect_lt(min(figs), pos("These are the sensors a check flagged."))
  expect_match(got$neither, .APP_NO_TS_PLOTS, fixed = TRUE)
  expect_false(grepl("Sensors showing identical measurements", got$neither, fixed = TRUE))
})

test_that("a review-only run of a file with a copied timeframe draws its plot (from the file to the folder)", {
  skip_on_cran()
  skip_if_not_installed("openxlsx"); skip_if_not_installed("readxl")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  dir <- withr::local_tempdir()
  md <- .ex_sheet("Metadata")
  row2 <- md[1, , drop = FALSE]
  row2$meta_id <- 2; row2$Raw_data_identifier <- "DemoPlot2_Temperature"
  row2$Logger_code <- "DemoPlot2"
  n <- 1000L; t <- as.POSIXct("2023-06-01", tz = "UTC") + (seq_len(n) - 1L) * 3600
  mk <- function(id, v) data.frame(Raw_data_identifier = id,
    Year = as.integer(format(t, "%Y")), Month = as.integer(format(t, "%m")),
    Day = as.integer(format(t, "%d")), `Time (24H)` = format(t, "%H:%M:%S"),
    clim_ts_values = v, check.names = FALSE)
  first <- md$Raw_data_identifier[1]
  v1 <- round(15 + 5 * sin(seq_len(n) / 6), 2)
  v2 <- round(15 + 5 * sin(seq_len(n) / 6 + 1), 2)
  v2[301:620] <- v1[301:620]
  .wb(dir, set = list(Metadata = rbind(md, row2),
                      `Raw time series data` = rbind(mk(first, v1), mk("DemoPlot2_Temperature", v2))))
  out <- withr::local_tempdir()
  utils::capture.output(suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, reference_year = 2026L, review_only = TRUE)))))
  png <- list.files(out, "^copied_01[.]png$", recursive = TRUE, full.names = TRUE)
  expect_length(png, 1L)
  expect_match(png, "figures/review-ts/copied/copied_01[.]png$")
  man <- utils::read.csv(file.path(dirname(png), "_manifest.csv"), stringsAsFactors = FALSE,
                         colClasses = "character", fileEncoding = "UTF-8")
  expect_match(man$caption, paste0(first, " ("), fixed = TRUE)
  expect_match(man$caption, ": identical measurements at 320 consecutive times, from 13 June 2023 at 12:00 to 26 June 2023 at 19:00.", fixed = TRUE)
})

test_that("the texts keep the house style: no dash, no 'fires' or 'readings', no bare 'template'", {
  n <- 3000L
  a <- cp_wave(n); b <- cp_wave(n, 9); d <- cp_wave(n, 40)
  b[1001:1300] <- d[1001:1300]
  sheets <- cp_sheets(list(A = a, C = a, B = b, D = d))
  r <- cp_find(sheets)
  res <- .build_copied_pair_plots(r$table, sheets, withr::local_tempdir())
  txt <- c(.APP_COPIED_HEADING, .APP_COPIED_INTRO, .app_copied_cap_line(1L), .app_copied_cap_line(2L),
           .app_copied_cap_line(1234L), .COPIED_TXT_SHADE, .COPIED_TXT_YAXIS, .copied_txt_top("A", "B"),
           .copied_txt_zoom("Start"), .copied_txt_zoom("End", 2L, 3L),
           .copied_yaxis(cp_md_units("TEMPERATURE", "CELSIUS"), "A", "clim_ts_values", "B", "clim_ts_values"),
           unlist(lapply(res, function(x) c(x$caption, x$alt))))
  # A file that gives dates only has its own note in the caption.
  txt <- c(txt, .copied_caption(data.frame(series = TRUE, nth = 1L, of = 1L, name_a = "A", name_b = "B",
                                            words_a = "Temperature, +10 cm", words_b = "Temperature, +10 cm",
                                            run = 500, day0 = as.Date("2024-01-01"), sec0 = NA_real_,
                                            day1 = as.Date("2024-03-01"), sec1 = NA_real_), 1L))
  dash <- paste(intToUtf8(c(0x2014L, 0x2013L), multiple = TRUE), collapse = "|")
  for (t in txt) {
    expect_false(grepl(dash, t))
    expect_false(grepl("reading|\\bfire[sd]?\\b", t, ignore.case = TRUE))
    expect_false(grepl("(?<!submission )\\btemplate", t, perl = TRUE))
  }
  # Sentence case: the heading and the first word of every sentence of the lines.
  expect_identical(.APP_COPIED_HEADING, "Sensors showing identical measurements")
  expect_identical(.APP_COPIED_INTRO, paste(
    "The shaded area is where the two sensors have identical measurements at the same times. The",
    "two small plots below zoom in on its start (left) and its end (right). They are meant to help",
    "you find out which sensor's measurements may have been copied, but they may not show enough",
    "to tell."))
  expect_match(txt[length(txt)], "from 1 January 2024 to 1 March 2024 (your file gives dates only, no time of day).",
               fixed = TRUE)
})

test_that("the y axis names the measurement and unit the two sensors have in common", {
  ax <- function(md, ...) .copied_yaxis(md, "A", "clim_ts_values", "B", "clim_ts_values")
  # The measurement in words as the findings write it, the unit as the app writes it.
  expect_identical(ax(cp_md_units("TEMPERATURE", "CELSIUS")), "Temperature (\u00b0C)")
  expect_identical(ax(cp_md_units("TEMPERATURE", "C")), "Temperature (\u00b0C)")
  expect_identical(ax(cp_md_units("TEMPERATURE", "\u00b0C")), "Temperature (\u00b0C)")
  expect_identical(ax(cp_md_units("TEMPERATURE", c("CELSIUS", "C"))), "Temperature (\u00b0C)")
  expect_identical(ax(cp_md_units("SOIL_MOISTURE", "%")), "Soil moisture (%)")
  expect_identical(ax(cp_md_units("SOIL_MOISTURE", "m3/m3")), "Soil moisture (m\u00b3/m\u00b3)")
  expect_identical(ax(cp_md_units("SOIL_MOISTURE", "Count")), "Soil moisture (Count)")
  # Any other unit as the file gives it.
  expect_identical(ax(cp_md_units("ATMOSPHERIC_PRESSURE", "hPa")), "Atmospheric pressure (hPa)")
  # No unit for either: the measurement alone.
  expect_identical(ax(cp_md_units("TEMPERATURE", NA_character_)), "Temperature")
  expect_identical(ax(cp_md_units("TEMPERATURE", "")), "Temperature")
  md0 <- cp_md_units("TEMPERATURE", "CELSIUS")
  md0$Unit <- NULL
  expect_identical(ax(md0), "Temperature")                      # no Unit column at all
  # "Value" when they differ in measurement or unit, or Metadata does not say.
  expect_identical(ax(cp_md_units(c("TEMPERATURE", "SOIL_MOISTURE"), "%")), "Value")
  expect_identical(ax(cp_md_units("SOIL_MOISTURE", c("%", "m3/m3"))), "Value")
  expect_identical(ax(cp_md_units("TEMPERATURE", c("CELSIUS", NA))), "Value")   # one has a unit, one not
  expect_identical(ax(cp_md_units("TEMPERATURE", "CELSIUS", ids = c("A", "Z"))), "Value")  # B is not in Metadata
  expect_identical(ax(NULL), "Value")
  expect_identical(ax(data.frame()), "Value")
  # A sensor whose rows disagree is no single measurement.
  two <- rbind(cp_md_units("TEMPERATURE", "CELSIUS"), cp_md_units("SOIL_MOISTURE", "%", ids = "A"))
  expect_identical(ax(two), "Value")
  # A measurement not written as a template value is shown as written.
  expect_identical(ax(cp_md_units("Air temp", "CELSIUS")), "Air temp (\u00b0C)")
  # Two columns of one identifier: the rows of the column's own sensor (Sensor_code) count.
  md2 <- data.frame(meta_id = 1:2, Raw_data_identifier = "X", Sensor_code = c("T1", "M1"),
                    Microclimate_measurement = c("TEMPERATURE", "SOIL_MOISTURE"),
                    Unit = c("CELSIUS", "%"), stringsAsFactors = FALSE)
  expect_identical(.copied_yaxis(md2, "X", "T1", "X", "T1"), "Temperature (\u00b0C)")
  expect_identical(.copied_yaxis(md2, "X", "T1", "X", "M1"), "Value")
})

test_that("each plot's panels carry the axis title of its pair", {
  n <- 3000L
  a <- cp_wave(n); b <- cp_wave(n, 9); d <- cp_wave(n, 40)
  b[1001:1300] <- d[1001:1300]
  sheets <- cp_sheets(list(A = a, C = a, B = b, D = d))
  sheets$Metadata$Unit <- c("CELSIUS", "CELSIUS", "CELSIUS", "%")
  r <- cp_find(sheets)
  calls <- capture_panels()
  res <- .build_copied_pair_plots(r$table, sheets, withr::local_tempdir())
  expect_length(res, 2L)
  # Pair 1 (A and C) share the measurement and the unit; pair 2 (B and D) differ in unit.
  ylab <- vapply(calls$all, `[[`, "", "ylab")
  expect_identical(ylab, c(rep("Temperature (\u00b0C)", 3L), rep("Value", 3L)))
})

test_that("the colours are colour-blind safe and the lines differ in more than colour", {
  # Okabe and Ito's blue and vermillion; solid and thick for A, dashed and thinner for B.
  expect_identical(unname(.COPIED_COLOURS), c("#0072B2", "#D55E00"))
  expect_false(identical(.COPIED_LINETYPES[["A"]], .COPIED_LINETYPES[["B"]]))
  expect_gt(.COPIED_LINEWIDTHS[["A"]], .COPIED_LINEWIDTHS[["B"]])
  # No legend for the lines (the title of the top panel names them), only the key of the shading,
  # and only in the top panel.
  panel <- function(legend)
    .copied_panel(data.frame(t = 0:9 * 3600, v = 1:10), data.frame(t = 0:9 * 3600, v = 10:1),
                  data.frame(xmin = 3600, xmax = 7200), c(0, 9 * 3600), "T", legend = legend)
  p <- panel(TRUE)
  for (aes in c("colour", "linetype", "linewidth"))
    expect_identical(p$scales$get_scales(aes)$guide, "none")
  expect_false(identical(p$scales$get_scales("fill")$guide, "none"))
  expect_identical(p$theme$legend.position, "top")
  expect_identical(panel(FALSE)$scales$get_scales("fill")$guide, "none")
  expect_identical(panel(FALSE)$theme$legend.position, "none")
  expect_identical(unique(p$layers[[1L]]$data$shade), "Identical measurements in both sensors")
  b <- ggplot2::ggplot_build(p)
  # The layers: the shading, then the line of A, then the line of B.
  lines <- rbind(b$data[[2L]][, c("colour", "linetype", "linewidth")],
                 b$data[[3L]][, c("colour", "linetype", "linewidth")])
  expect_identical(sort(unique(lines$colour)), sort(unname(.COPIED_COLOURS)))
  expect_identical(length(unique(lines$linetype)), 2L)
  expect_identical(length(unique(lines$linewidth)), 2L)
})

# ---- gaps: no line across a stretch without measurements, shading only where both have them ----

# The times of a sensor that measures every `step` seconds over the stretches in `runs` (each
# c(first index, last index), counted in steps from 0).
cp_times <- function(runs, step = 900) unlist(lapply(runs, function(r) seq(r[1L], r[2L]) * step))

test_that("a gap is a step longer than 3 of the sensor's own median steps, and splits the series into stretches", {
  # Two runs of 10 measurements with 90 steps missing between them.
  t <- cp_times(list(c(0, 9), c(100, 109)))
  expect_identical(.copied_segments(t), rep(1:2, each = 10L))
  # Exactly 3 median steps is no gap, a little more is.
  t2 <- c(0, 900, 1800, 4500, 5400, 6300, 9450)
  expect_identical(.copied_segments(t2), c(1L, 1L, 1L, 1L, 1L, 1L, 2L))
  expect_identical(.copied_segments(t2, steps = 2), c(1L, 1L, 1L, 2L, 2L, 2L, 3L))
  # The sensor's own steps decide: daily data with a gap of two weeks, 15-minute data with one of 2 hours.
  expect_identical(.copied_segments(c(0:4, 20:24) * 86400), rep(1:2, each = 5L))
  expect_identical(.copied_segments(c(0:3 * 900, 3 * 900 + 7200 + 0:3 * 900)), rep(1:2, each = 4L))
  # Three stretches, and the ids follow the times whatever the order they are given in.
  t3 <- cp_times(list(c(0, 19), c(60, 79), c(200, 219)))
  expect_identical(.copied_segments(t3), rep(1:3, each = 20L))
  expect_identical(.copied_segments(rev(t3)), rev(rep(1:3, each = 20L)))
  # No gap: one stretch. Too short to have a step: one stretch, nothing for none.
  expect_identical(.copied_segments(cp_times(list(c(0, 50)))), rep(1L, 51L))
  expect_identical(.copied_segments(5), 1L)
  expect_identical(.copied_segments(numeric(0)), integer(0))
  expect_identical(.copied_segments(c(0, 7200)), c(1L, 1L))
})

test_that("a stretch is covered from its first measurement to its last", {
  t <- cp_times(list(c(0, 9), c(100, 109), c(300, 305)))
  cov <- .copied_covered(t, .copied_segments(t))
  expect_identical(names(cov), c("xmin", "xmax"))
  expect_identical(cov$xmin, c(0, 100, 300) * 900)
  expect_identical(cov$xmax, c(9, 109, 305) * 900)
  one <- .copied_covered(0:5 * 900, rep(1L, 6L))
  expect_identical(c(one$xmin, one$xmax), c(0, 4500))
  expect_identical(nrow(.copied_covered(numeric(0), integer(0))), 0L)
})

test_that("each timeframe is shaded where both sensors have measurements, in as many pieces as that takes", {
  day <- 86400
  # Sensor A has a gap from day 10 to day 20, sensor B one from day 30 to day 40.
  ta <- c(seq(0, 10 * day, by = 3600), seq(20 * day, 50 * day, by = 3600))
  tb <- c(seq(0, 30 * day, by = 3600), seq(40 * day, 50 * day, by = 3600))
  ca <- .copied_covered(ta, .copied_segments(ta)); cb <- .copied_covered(tb, .copied_segments(tb))
  one <- data.frame(t0 = 0, t1 = 50 * day)
  sh <- .copied_shade(one, ca, cb)
  expect_identical(names(sh), c("xmin", "xmax"))
  expect_identical(sh$xmin, c(0, 20, 40) * day)
  expect_identical(sh$xmax, c(10, 30, 50) * day)
  # A timeframe inside a stretch of both is shaded whole; one across a gap loses the gap.
  fr <- data.frame(t0 = c(2, 8, 27) * day, t1 = c(5, 25, 45) * day)
  sh2 <- .copied_shade(fr, ca, cb)
  expect_identical(sh2$xmin, c(2, 8, 20, 27, 40) * day)
  expect_identical(sh2$xmax, c(5, 10, 25, 30, 45) * day)
  # No gap in either sensor: the timeframes as they are.
  full <- .copied_covered(seq(0, 50 * day, by = 3600), rep(1L, 50 * 24 + 1L))
  expect_identical(.copied_shade(fr, full, full)$xmin, fr$t0)
  expect_identical(.copied_shade(fr, full, full)$xmax, fr$t1)
  expect_identical(nrow(.copied_shade(fr[0, ], ca, cb)), 0L)
})

test_that("a timeframe with no measurements of both left in it is shaded whole", {
  day <- 86400
  # A is measured on days 0 to 10 only, B on days 20 to 30 only: they never overlap.
  ca <- data.frame(xmin = 0, xmax = 10 * day); cb <- data.frame(xmin = 20 * day, xmax = 30 * day)
  expect_identical(.copied_shade(data.frame(t0 = 0, t1 = 30 * day), ca, cb)$xmax, 30 * day)
  # Only the timeframe without a piece falls back; the other keeps its piece.
  ca2 <- data.frame(xmin = c(0, 20) * day, xmax = c(10, 30) * day)
  fr <- data.frame(t0 = c(2, 15) * day, t1 = c(14, 18) * day)
  sh <- .copied_shade(fr, ca2, data.frame(xmin = 0, xmax = 30 * day))
  expect_identical(sh$xmin, c(2, 15) * day)
  expect_identical(sh$xmax, c(10, 18) * day)
  # No stretches at all for a sensor: the whole timeframe.
  none <- data.frame(xmin = numeric(0), xmax = numeric(0))
  expect_identical(.copied_shade(fr, none, cb)$xmin, fr$t0)
})

test_that("a panel draws one line for each stretch, so a gap stays open", {
  seg <- rep(1:2, each = 5L)
  a <- data.frame(t = c(0:4, 40:44) * 900, v = rep(1:5, 2), seg = seg)
  b <- data.frame(t = c(0:4, 40:44) * 900, v = rep(5:1, 2), seg = seg)
  p <- .copied_panel(a, b, data.frame(xmin = 0, xmax = 44 * 900), c(0, 44 * 900), "T")
  expect_warning(bd <- ggplot2::ggplot_build(p), NA)
  for (k in 2:3) {                                   # the lines of A and of B
    d <- bd$data[[k]]
    expect_identical(length(unique(d$group)), 2L)
    for (g in unique(d$group)) expect_lt(diff(range(d$x[d$group == g])), 5 * 900)
  }
  # Without stretches a sensor is one line, as before.
  p1 <- .copied_panel(a[c("t", "v")], b[c("t", "v")], data.frame(xmin = 0, xmax = 1), c(0, 44 * 900), "T")
  expect_identical(length(unique(ggplot2::ggplot_build(p1)$data[[2L]]$group)), 1L)
})

test_that("the plot of a pair with gaps: stretches carried to every panel, shading only where both have measurements", {
  # Two sensors every 15 minutes with the same values; A has no measurements for steps 3001 to 3300,
  # B for steps 5001 to 5500. Their timeframe runs from step 2900 to step 6000.
  step <- 900; n <- 8000L
  v <- cp_wave(n)
  at <- function(i) (i - 1) * step
  sa <- data.frame(t = at(seq_len(n)[-(3001:3300)]), v = v[-(3001:3300)])
  sb <- data.frame(t = at(seq_len(n)[-(5001:5500)]), v = v[-(5001:5500)])
  fr <- data.frame(t0 = at(2900), t1 = at(6000), run = 2000, nth = 1L, of = 1L,
                   name_a = "A", name_b = "B", stringsAsFactors = FALSE)
  calls <- capture_panels()
  png <- file.path(withr::local_tempdir(), "gaps.png")
  expect_warning(res <- .copied_render_pair(fr, sa, sb, png), NA)
  expect_identical(res, png)
  expect_true(file.exists(png))
  expect_length(calls$all, 3L)
  top <- calls$all[[1L]]; start <- calls$all[[2L]]; end <- calls$all[[3L]]
  # Three shaded blocks, the two gaps left out; the zooms use the same blocks.
  expect_identical(top$rects$xmin, at(c(2900, 3301, 5501)))
  expect_identical(top$rects$xmax, at(c(3000, 5000, 6000)))
  expect_identical(start$rects, top$rects)
  expect_identical(end$rects, top$rects)
  # The top panel is thinned (A has 7,700 measurements in it), yet no stretch of
  # either sensor spans its sensor's gap, and both stretches are still there.
  expect_lt(nrow(top$a), 3000L)
  expect_lt(nrow(top$a), nrow(sa))
  expect_identical(sort(unique(top$a$seg)), 1:2)
  expect_identical(sort(unique(top$b$seg)), 1:2)
  spans <- function(s, from, to)
    any(tapply(s$t, s$seg, function(x) min(x) <= from && max(x) >= to))
  expect_false(spans(top$a, at(3000), at(3301)))
  expect_false(spans(top$b, at(5000), at(5501)))
  # Every stretch keeps its first and last measurement after the thinning.
  ends <- function(s) tapply(s$t, s$seg, range)
  expect_identical(unname(ends(top$a)[["1"]]), range(sa$t[sa$t < at(3001)]))
  expect_identical(unname(ends(top$b)[["2"]]), range(sb$t[sb$t > at(5500)]))
  # The zoomed panel at the start of the timeframe holds A's gap: the measurement before it and
  # the one after it are in different stretches, so no line joins them.
  expect_identical(sort(unique(start$a$seg)), 1:2)
  cut_at <- which(diff(start$a$seg) != 0L)
  expect_identical(c(start$a$t[cut_at], start$a$t[cut_at + 1L]), at(c(3000, 3301)))
  # B has none there.
  expect_identical(unique(start$b$seg), 1L)
})

test_that("from the sheets to the plot: a copied timeframe over long gaps is three timeframes, shaded in three blocks", {
  # The same values from step 501 to 2500; A has no measurements for steps 1001 to 1200, B for 1901 to 2200.
  # A timeframe ends at a gap of either sensor longer than 24 of its steps (these are 201 and 301), so
  # these are three timeframes (500, 700 and 300 measurements), each shaded whole.
  n <- 3000L
  a <- cp_wave(n); b <- cp_wave(n, 9)
  b[501:2500] <- a[501:2500]
  ts <- cp_ts(list(A = a, B = b))
  sheets <- list(Metadata = cp_md(c("A", "B")), Timeseries = ts[-c(1000 + 1:200, n + 1900 + 1:300), ])
  r <- cp_find(sheets)
  expect_identical(r$flags$flag, "TS_DUPLICATE_TIMEFRAME")
  expect_identical(r$table$`Same value as the other sensor`[c(TRUE, FALSE)], c(500L, 700L, 300L))
  calls <- capture_panels()
  expect_warning(res <- .build_copied_pair_plots(r$table, sheets, withr::local_tempdir()), NA)
  expect_length(res, 1L)
  top <- calls$all[[1L]]
  at <- function(i) as.numeric(as.POSIXct("2021-11-04", tz = "UTC")) + (i - 1) * 900
  expect_identical(top$rects$xmin, at(c(501, 1201, 2201)))
  expect_identical(top$rects$xmax, at(c(1000, 1900, 2500)))
  expect_identical(sort(unique(top$a$seg)), 1:2)
  expect_identical(sort(unique(top$b$seg)), 1:2)
  # The words are the findings' words: three timeframes, the zoomed plots on the longest.
  expect_match(res[[1L]]$caption, paste(
    ": 3 timeframes of consecutive measurements that are the same in both sensors, all shaded in",
    "the top plot. The two zoomed plots show the longest, timeframe 2 of 3: 700 consecutive",
    "measurements, from "), fixed = TRUE)
})

test_that("from the sheets to the plot: a copied timeframe over short holes is one timeframe, shaded in blocks that match the holes", {
  # The same values from step 501 to 2500; A has no measurements for steps 1101 to 1110, B for 1801 to 1810.
  # Their steps are 11 times the median: a gap for the plot (3), not for the check (24). So it is one
  # timeframe of 1,980 measurements (2,000 less the 20 places one of them lacks), and the plot, which
  # draws a gap at 3 steps, shades it in three blocks that leave the holes out.
  n <- 3000L
  a <- cp_wave(n); b <- cp_wave(n, 9)
  b[501:2500] <- a[501:2500]
  ts <- cp_ts(list(A = a, B = b))
  sheets <- list(Metadata = cp_md(c("A", "B")), Timeseries = ts[-c(1100 + 1:10, n + 1800 + 1:10), ])
  r <- cp_find(sheets)
  expect_identical(r$flags$flag, "TS_DUPLICATE_TIMEFRAME")
  expect_identical(r$table$`Same value as the other sensor`[c(TRUE, FALSE)], 1980L)
  calls <- capture_panels()
  expect_warning(res <- .build_copied_pair_plots(r$table, sheets, withr::local_tempdir()), NA)
  expect_length(res, 1L)
  top <- calls$all[[1L]]
  at <- function(i) as.numeric(as.POSIXct("2021-11-04", tz = "UTC")) + (i - 1) * 900
  expect_identical(top$rects$xmin, at(c(501, 1111, 1811)))
  expect_identical(top$rects$xmax, at(c(1100, 1800, 2500)))
  expect_identical(sort(unique(top$a$seg)), 1:2)
  expect_identical(sort(unique(top$b$seg)), 1:2)
  expect_match(res[[1L]]$caption, ": identical measurements at 1,980 consecutive times, from ", fixed = TRUE)
})

test_that("from the sheets to the plot: a copied series over gaps is one finding, shaded in three blocks", {
  # A copied series is the whole period the two share, gaps and all (only a copied timeframe ends
  # at a gap of more than 24 steps). The same values at every shared time; A has no measurements for steps 1001 to 1200,
  # B for 1901 to 2200.
  n <- 3000L
  a <- cp_wave(n)
  ts <- cp_ts(list(A = a, B = a))
  sheets <- list(Metadata = cp_md(c("A", "B")), Timeseries = ts[-c(1000 + 1:200, n + 1900 + 1:300), ])
  r <- cp_find(sheets)
  expect_identical(r$flags$flag, "TS_DUPLICATE_SERIES")
  calls <- capture_panels()
  expect_warning(res <- .build_copied_pair_plots(r$table, sheets, withr::local_tempdir()), NA)
  expect_length(res, 1L)
  top <- calls$all[[1L]]
  at <- function(i) as.numeric(as.POSIXct("2021-11-04", tz = "UTC")) + (i - 1) * 900
  expect_identical(top$rects$xmin, at(c(1, 1201, 2201)))
  expect_identical(top$rects$xmax, at(c(1000, 1900, 3000)))
  expect_identical(sort(unique(top$a$seg)), 1:2)
  expect_identical(sort(unique(top$b$seg)), 1:2)
})

test_that("a pair without a gap is drawn as before: one stretch each, the timeframes shaded whole", {
  s <- cp_multi(at = c(501L, 2501L, 4501L), len = c(260L, 420L, 300L))
  sheets <- cp_sheets(s)
  r <- cp_find(sheets)
  calls <- capture_panels()
  res <- .build_copied_pair_plots(r$table, sheets, withr::local_tempdir())
  expect_length(res, 1L)
  top <- calls$all[[1L]]
  expect_identical(unique(top$a$seg), 1L)
  expect_identical(unique(top$b$seg), 1L)
  expect_identical(nrow(top$rects), 3L)
  expect_identical(sort(top$rects$xmax - top$rects$xmin) / 900 + 1, c(260, 300, 420))
})

test_that("the app's check draws the copied plots for the tab, and a build hands over its own folder of them (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "readxl")) skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  if (file.exists(file.path(root, "DESCRIPTION"))) withr::local_envvar(MEBR_DEV_PKG = root)
  else skip_if_not("mebr" %in% rownames(utils::installed.packages()))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  # Two sensors with the same measurements for 320 hours, in a submission that passes.
  dir <- withr::local_tempdir()
  md <- .ex_sheet("Metadata")
  row2 <- md[1, , drop = FALSE]
  row2$meta_id <- 2; row2$Raw_data_identifier <- "DemoPlot2_Temperature"
  row2$Logger_code <- "DemoPlot2"
  n <- 1000L; t <- as.POSIXct("2023-06-01", tz = "UTC") + (seq_len(n) - 1L) * 3600
  mk <- function(id, v) data.frame(Raw_data_identifier = id,
    Year = as.integer(format(t, "%Y")), Month = as.integer(format(t, "%m")),
    Day = as.integer(format(t, "%d")), `Time (24H)` = format(t, "%H:%M:%S"),
    clim_ts_values = v, check.names = FALSE)
  first <- md$Raw_data_identifier[1]
  v1 <- round(15 + 5 * sin(seq_len(n) / 6), 2)
  v2 <- round(15 + 5 * sin(seq_len(n) / 6 + 1), 2)
  v2[301:620] <- v1[301:620]
  p <- .wb(dir, set = list(Metadata = rbind(md, row2),
                           `Raw time series data` = rbind(mk(first, v1), mk("DemoPlot2_Temperature", v2))))
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Demo.xlsx", size = file.size(p), type = "",
                                        datapath = p, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the check did not finish")
    got$before <- rv$copied_ts_dir
    got$tab_before <- paste(output$timeseries_panel$html, collapse = "")
    got$prev_before <- rv$ts_previews
    session$setInputs(heights_unit = "cm")
    session$setInputs(major_choice = "as_is")
    session$setInputs(generate = 1)
    # The Build click clears a build's pointers and leaves the check's plots on the tab until
    # the build has plots of its own.
    session$flushReact()
    got$prev_during <- rv$ts_previews
    got$dir_during <- rv$copied_ts_dir
    got$tab_during <- paste(output$timeseries_panel$html, collapse = "")
    expect_true(pump_until(session, function() identical(rv$dl_kind, "package"), max_real_secs = 400),
                info = "the build did not finish")
    got$dir <- rv$copied_ts_dir
    got$prev_after <- rv$ts_previews
    got$files <- if (!is.null(got$dir)) list.files(got$dir)
    session$flushReact()
    got$tab <- paste(output$timeseries_panel$html, collapse = "")
    session$close()
  })
  # The check's own plots are on the tab before any build (ts_previews.R), and the build
  # has no folder yet; after it, the build's folder of the dataset's plots is there too
  # and the tab still shows the check's, the same pictures.
  expect_null(got$before)
  expect_match(got$tab_before, "Sensors showing identical measurements", fixed = TRUE)
  expect_match(got$tab_before, "identical measurements at 320 consecutive times", fixed = TRUE)
  expect_false(grepl("Build the report and workbook, or the package", got$tab_before, fixed = TRUE))
  expect_false(is.null(got$prev_before))
  expect_identical(got$prev_during, got$prev_before)
  expect_null(got$dir_during)
  expect_match(got$tab_during, "identical measurements at 320 consecutive times", fixed = TRUE)
  # A build that resumes the check's state leaves the check's plots as they are.
  expect_identical(got$prev_after, got$prev_before)
  expect_false(is.null(got$dir))
  expect_match(got$dir, "figures/review-ts/copied$")
  expect_true(all(c("copied_01.png", "_manifest.csv", "_summary.csv") %in% got$files))
  expect_match(got$tab, "Sensors showing identical measurements", fixed = TRUE)
  expect_match(got$tab, "identical measurements at 320 consecutive times", fixed = TRUE)
  expect_match(got$tab, "alt=\"Line plot of ", fixed = TRUE)
  expect_false(grepl("more pair", got$tab, fixed = TRUE))
})
