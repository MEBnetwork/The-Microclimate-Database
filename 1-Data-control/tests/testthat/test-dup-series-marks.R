# The review workbook marks the Metadata rows of the sensors with the same
# measurements (TS_DUPLICATE_SERIES): "On the time series sheet, '{a}' has the same
# value as '{b}' at all 1,000 times they both have a measurement, from 1 June 2023 at
# 00:00 to 12 July 2023 at 15:00.", at the severity of the pair's finding. The text of
# the finding itself is in test-duplicate-series.R.

dm_ts <- function(series, start = as.POSIXct("2021-11-04", tz = "UTC"), step = 900) {
  do.call(rbind, lapply(names(series), function(id) {
    v <- series[[id]]; t <- start + (seq_along(v) - 1L) * step
    data.frame(Raw_data_identifier = id, Year = as.integer(format(t, "%Y")),
               Month = as.integer(format(t, "%m")), Day = as.integer(format(t, "%d")),
               `Time (24H)` = format(t, "%H:%M:%S"), clim_ts_values = v,
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
}
dm_wave <- function(n, shift = 0) round(10 + 5 * sin((seq_len(n) + shift) / 20), 4)
dm_md <- function(ids, logger = ids)
  data.frame(meta_id = seq_along(ids), Raw_data_identifier = ids, Logger_code = logger,
             Microclimate_measurement = "TEMPERATURE", Sensor_height = 100,
             stringsAsFactors = FALSE)
# A wide sheet: a column per sensor, `cols` a list of column = list(id = values).
dm_wide <- function(cols) {
  do.call(rbind, lapply(names(cols[[1]]), function(id) {
    w <- dm_ts(stats::setNames(list(cols[[1]][[id]]), id))
    w$clim_ts_values <- NULL
    for (cn in names(cols)) w[[cn]] <- cols[[cn]][[id]]
    w
  }))
}
# A pair the submitter confirmed carries the answer.
dm_mark <- function(a, b, n = 500L, when = ", from 4 November 2021 at 00:00 to 9 November 2021 at 04:45",
                    confirmed = FALSE)
  sprintf("On the time series sheet, '%s' has the same value as '%s' at all %s times they both have a measurement%s%s.",
          a, b, n, when,
          if (confirmed) "; you confirmed on the Review tab that both sensors really recorded these values" else "")

test_that("each sensor of a pair is marked with the sensor it has the same measurements as", {
  a <- dm_wave(500); b <- dm_wave(500, 9)
  # A copy: both rows are marked, each naming the other.
  m <- .dup_series_findings(list(Metadata = dm_md(c("A", "B", "C")),
                                 Timeseries = dm_ts(list(A = a, B = b, C = a))))$marks
  expect_identical(m$rdi, c("A", "C"))
  expect_identical(m$text, c(dm_mark("A", "C"), dm_mark("C", "A")))
  expect_identical(m$severity, c("CRITICAL", "CRITICAL"))
  # The same sensor entered twice (Metadata the same apart from the identifier)
  # is marked in the same words.
  m2 <- .dup_series_findings(list(Metadata = dm_md(c("A", "B", "C"), logger = c("L1", "L2", "L1")),
                                  Timeseries = dm_ts(list(A = a, B = b, C = a))))$marks
  expect_identical(m2, m)
  # No pair, no marks.
  expect_null(.dup_series_findings(list(Metadata = dm_md(c("A", "B")),
                                        Timeseries = dm_ts(list(A = a, B = b))))$marks)
})

test_that("a sensor with several partners has a mark for each pair, with the count and period of its own", {
  a <- dm_wave(500)
  sh <- function(ids) list(Metadata = dm_md(ids),
                           Timeseries = dm_ts(stats::setNames(rep(list(a), length(ids)), ids)))
  # Three copies: three pairs, a mark on each side of each.
  m <- .dup_series_findings(sh(c("A", "C", "D")))$marks
  expect_identical(m$rdi, c("A", "C", "A", "D", "C", "D"))
  expect_identical(m$text, c(dm_mark("A", "C"), dm_mark("C", "A"), dm_mark("A", "D"),
                             dm_mark("D", "A"), dm_mark("C", "D"), dm_mark("D", "C")))
  # Four copies: six pairs, twelve marks, three on each row.
  m4 <- .dup_series_findings(sh(c("A", "B", "C", "D")))$marks
  expect_identical(nrow(m4), 12L)
  expect_identical(m4$text[m4$rdi == "A"], c(dm_mark("A", "B"), dm_mark("A", "C"), dm_mark("A", "D")))
  expect_identical(m4$text[m4$rdi == "D"], c(dm_mark("D", "A"), dm_mark("D", "B"), dm_mark("D", "C")))
})

test_that("two columns of one identifier are one mark on its row, naming both columns", {
  a <- dm_wave(500); b <- dm_wave(500, 9)
  w <- dm_wide(list(T1 = list(X = a, Y = b), T2 = list(X = a, Y = dm_wave(500, 4))))
  f <- .dup_series_findings(list(Metadata = dm_md(c("X", "Y")), Timeseries = w))
  # Each column has its mark, the second as the first's twin.
  expect_identical(f$marks$rdi, c("X", "X"))
  expect_identical(f$marks$text, c(dm_mark("X, column T1", "X, column T2"),
                                   dm_mark("X, column T2", "X, column T1")))
  expect_identical(f$marks$severity, c("CRITICAL", "CRITICAL"))
  expect_identical(f$marks$twin, c(FALSE, TRUE))
  # Metadata with one row per identifier cannot say which row is which column: one
  # mark on the identifier's row, the first column naming the second.
  lead <- .flag_rows_to_per_row("D", f$flags, "TIMESERIES")
  pr <- .dup_series_locate_rows("D", lead, f$marks, list(Metadata = dm_md(c("X", "Y"))))
  expect_identical(pr$row[!is.na(pr$row)], 1L)
  expect_identical(pr$detail[!is.na(pr$row)], dm_mark("X, column T1", "X, column T2"))
  # A pair of two identifiers in a file with several value columns is named by
  # its columns too, and each row names the other.
  w2 <- dm_wide(list(T1 = list(X = a, Y = a), T2 = list(X = b, Y = dm_wave(500, 4))))
  m2 <- .dup_series_findings(list(Metadata = dm_md(c("X", "Y")), Timeseries = w2))$marks
  expect_identical(m2$text, c(dm_mark("X, column T1", "Y, column T1"),
                              dm_mark("Y, column T1", "X, column T1")))
  # The line under the pairs names the columns when every pair is two columns of one
  # identifier, says "and columns" when some are, and not otherwise.
  expect_match(f$flags$description, "in the columns named above; each sensor is described", fixed = TRUE)
  expect_false(grepl("Raw_data_identifiers", f$flags$description, fixed = TRUE))
  d2 <- .dup_series_findings(list(Metadata = dm_md(c("X", "Y")), Timeseries = w2))$flags$description
  expect_match(d2, "under the Raw_data_identifiers listed above; each sensor", fixed = TRUE)
})

test_that("in a file with a column per sensor, only the rows of the sensors in the pair are marked", {
  a <- dm_wave(500); b <- dm_wave(500, 9)
  sc <- function(ids, codes) data.frame(
    meta_id = seq_along(ids), Raw_data_identifier = ids, Sensor_code = codes,
    Microclimate_measurement = "TEMPERATURE", Sensor_height = 100, stringsAsFactors = FALSE)
  marked <- function(md, w) {
    f <- .dup_series_findings(list(Metadata = md, Timeseries = w))
    lead <- .flag_rows_to_per_row("D", f$flags, "TIMESERIES")
    pr <- .dup_series_locate_rows("D", lead, f$marks, list(Metadata = md))
    list(marks = f$marks, rows = pr[!is.na(pr$row), c("row", "detail")], pr = pr)
  }
  # W has three sensors, T3 a copy of T1: the rows of T1 and T3 are marked, each
  # naming the other, and the row of T2 (not in the pair) is not.
  m <- marked(sc(rep("W", 3), c("T1", "T2", "T3")),
              dm_wide(list(T1 = list(W = a), T2 = list(W = b), T3 = list(W = a))))
  expect_identical(m$rows$row, c(1L, 3L))
  expect_identical(m$rows$detail, c(dm_mark("W, column T1", "W, column T3"),
                                    dm_mark("W, column T3", "W, column T1")))
  # The same when the rows are not in the sheet's order.
  m2 <- marked(sc(rep("W", 3), c("T3", "T2", "T1")),
               dm_wide(list(T1 = list(W = a), T2 = list(W = b), T3 = list(W = a))))
  expect_setequal(m2$rows$row, c(1L, 3L))
  # Two identifiers: only the rows of the columns that are the same.
  w2 <- dm_wide(list(T1 = list(X = a, Y = a), T2 = list(X = b, Y = dm_wave(500, 4))))
  m3 <- marked(sc(c("X", "X", "Y", "Y"), c("T1", "T2", "T1", "T2")), w2)
  expect_identical(m3$rows$row, c(1L, 3L))
  expect_identical(m3$rows$detail, c(dm_mark("X, column T1", "Y, column T1"),
                                     dm_mark("Y, column T1", "X, column T1")))
  # The finding itself is still one record, and stays on the time series sheet.
  expect_identical(sum(is.na(m3$pr$row)), 1L)
  expect_identical(m3$pr$sheet[is.na(m3$pr$row)], "TIMESERIES")
  # Rows that cannot be told apart (no Sensor_code, one measurement) are all marked,
  # as a repeated identifier is.
  m4 <- marked(sc(rep("W", 3), c(NA, NA, NA)),
               dm_wide(list(T1 = list(W = a), T2 = list(W = b), T3 = list(W = a))))
  expect_identical(m4$rows$row, 1:3)
  expect_identical(unique(m4$rows$detail), dm_mark("W, column T1", "W, column T3"))
})

test_that("the Summary stays one row per finding when another finding follows the lead record", {
  # Before the records are grouped, .build_summary_df leaves out the marks of
  # the copied-sensor findings on the Metadata rows, and takes out the lead
  # record (the record with no row) of a finding with its own text when its rows
  # are on the same sheet. The severity key is then computed from the records
  # that are left. Otherwise, the keys would no longer line up with the records,
  # and a finding of another code that follows the lead record would be split
  # over two Summary rows, with a warning from split(). The copied-sensor
  # finding keeps its record on the time series sheet (Sheet-level), and its
  # marks make no row of their own.
  a <- dm_wave(500); b <- dm_wave(500, 9)
  f <- .dup_series_findings(list(Metadata = dm_md(c("A", "B", "C")),
                                 Timeseries = dm_ts(list(A = a, B = b, C = a))))
  lead <- .flag_rows_to_per_row("D", f$flags, "TIMESERIES")
  pr <- .dup_series_locate_rows("D", lead, f$marks, list(Metadata = dm_md(c("A", "B", "C"))))
  other <- data.frame(identifier = "D", sheet = "Metadata", row = 6:10, column = "Sensor_length",
                      flag_code = "SCHEMA_RANGE_VIOLATION", severity = "MAJOR",
                      detail = "Values out of range: 99", stringsAsFactors = FALSE)
  recs <- rbind(pr[is.na(pr$row), ], other[, names(pr)], pr[!is.na(pr$row), ])
  expect_no_warning(sm <- .build_summary_df(recs))
  expect_identical(nrow(sm), 2L)
  expect_identical(sm[["Rows affected"]][sm[["Flag code"]] == "SCHEMA_RANGE_VIOLATION"], "5")
  expect_identical(sm[["Rows affected"]][sm[["Flag code"]] == "TS_DUPLICATE_SERIES"], "Sheet-level")
  expect_identical(sm[["Severity"]][sm[["Flag code"]] == "SCHEMA_RANGE_VIOLATION"], "MAJOR")
})

test_that("a pair answered not a copy is marked at Major, the others at Critical", {
  a <- dm_wave(500); b <- dm_wave(500, 9)
  sh <- list(Metadata = dm_md(c("A", "B", "C", "D")),
             Timeseries = dm_ts(list(A = a, B = b, C = a, D = b)))
  m <- .dup_series_findings(sh, not_copies = "A|C")$marks
  expect_identical(m$rdi, c("A", "C", "B", "D"))
  expect_identical(m$severity, c("MAJOR", "MAJOR", "CRITICAL", "CRITICAL"))
  # The confirmed pair's mark carries the answer, the Critical one does not.
  expect_identical(m$text, c(dm_mark("A", "C", confirmed = TRUE), dm_mark("C", "A", confirmed = TRUE),
                             dm_mark("B", "D"), dm_mark("D", "B")))
  # A sensor in a Critical and a Major pair has a mark of each: A=C answered
  # No, A=E not.
  sh2 <- list(Metadata = dm_md(c("A", "B", "C", "E")),
              Timeseries = dm_ts(list(A = a, B = b, C = a, E = a)))
  m2 <- .dup_series_findings(sh2, not_copies = "A|C")$marks
  expect_identical(m2$text[m2$rdi == "A"], c(dm_mark("A", "C", confirmed = TRUE), dm_mark("A", "E")))
  expect_identical(m2$severity[m2$rdi == "A"], c("MAJOR", "CRITICAL"))
})

# The sheets as the workbook writes them: a repeated identifier (two Metadata
# rows), an identifier with stray spaces, and a column named as submitted.
dm_orig <- function() {
  md <- dm_md(c("A", "B", " C ", "A", "Z"))
  list(Metadata = md, `Raw time series data` = data.frame(x = 1))
}

test_that("the Metadata rows are found in the sheet as submitted, every row of a repeated identifier", {
  a <- dm_wave(500); b <- dm_wave(500, 9)
  f <- .dup_series_findings(list(Metadata = dm_md(c("A", "B", "C")),
                                 Timeseries = dm_ts(list(A = a, B = b, C = a))))
  lead <- .flag_rows_to_per_row("D", f$flags, "TIMESERIES")
  expect_identical(lead$sheet, "TIMESERIES")
  expect_true(is.na(lead$row))
  pr <- .dup_series_locate_rows("D", lead, f$marks, dm_orig())
  marks <- pr[!is.na(pr$row), ]
  # Rows 1 and 4 hold A, row 3 holds C (found despite the spaces).
  expect_setequal(marks$row, c(1L, 4L, 3L))
  expect_identical(sort(marks$detail[marks$row %in% c(1L, 4L)]), rep(dm_mark("A", "C"), 2L))
  expect_identical(marks$detail[marks$row == 3L], dm_mark("C", "A"))
  expect_true(all(marks$sheet == "Metadata"))
  expect_true(all(marks$column == "Raw_data_identifier"))
  expect_true(all(marks$flag_code == "TS_DUPLICATE_SERIES"))
  expect_true(all(marks$severity == "CRITICAL"))
  expect_true(all(marks$identifier == "D"))
  # The finding's own record stays on the time series sheet, as every other time
  # series finding is recorded.
  expect_identical(pr$sheet[is.na(pr$row)], "TIMESERIES")
  expect_identical(pr$column[is.na(pr$row)], lead$column)
  expect_identical(names(pr), names(lead))
  # Nothing to mark: the records are left as they were.
  expect_identical(.dup_series_locate_rows("D", lead, NULL, dm_orig()), lead)
  expect_identical(.dup_series_locate_rows("D", lead, f$marks, NULL), lead)
  expect_identical(.dup_series_locate_rows("D", lead, f$marks,
                                           list(`Raw time series data` = data.frame(x = 1))), lead)
  # An identifier the Metadata sheet does not hold is not marked, and the
  # finding stays on the time series sheet.
  none <- .dup_series_locate_rows("D", lead, f$marks, list(Metadata = dm_md("Q")))
  expect_identical(none, lead)
})

test_that("the Summary has one row for the finding, filed like every other time series finding", {
  a <- dm_wave(500); b <- dm_wave(500, 9)
  f <- .dup_series_findings(list(Metadata = dm_md(c("A", "B", "C")),
                                 Timeseries = dm_ts(list(A = a, B = b, C = a))))
  lead <- .flag_rows_to_per_row("D", f$flags, "TIMESERIES")
  pr <- .dup_series_locate_rows("D", lead, f$marks, dm_orig())
  sm <- .build_summary_df(pr)
  expect_identical(nrow(sm), 1L)
  expect_identical(sm[["Flag code"]], "TS_DUPLICATE_SERIES")
  expect_identical(sm$Severity, "CRITICAL")
  # Sheet TIMESERIES, column RAW_DATA_IDENTIFIER, "Sheet-level" and "(see Description)":
  # the marks on the three Metadata rows make no Summary row of their own and no "3 rows
  # to fix".
  expect_identical(sm$Sheet, "TIMESERIES")
  expect_identical(sm$Column, "RAW_DATA_IDENTIFIER")
  expect_identical(sm[["Rows affected"]], "Sheet-level")
  expect_identical(sm[["Sample rows"]], "(see Description)")
  # The finding's own text and advice.
  expect_identical(sm$Description, f$flags$description)
  expect_match(sm$Description, "These measurements are on the time series sheet, under the", fixed = TRUE)
  expect_identical(sm[["Suggested action"]], f$flags$suggestion)
  # The marks are still on the three Metadata rows.
  expect_identical(sum(!is.na(pr$row)), 3L)
})

test_that("a Critical and a Major finding are two Summary rows, each Sheet-level", {
  a <- dm_wave(500); b <- dm_wave(500, 9)
  sh <- list(Metadata = dm_md(c("A", "B", "C", "D")),
             Timeseries = dm_ts(list(A = a, B = b, C = a, D = b)))
  f <- .dup_series_findings(sh, not_copies = "A|C")
  expect_identical(f$flags$severity, c("CRITICAL", "MAJOR"))
  lead <- .flag_rows_to_per_row("D", f$flags, "TIMESERIES")
  orig <- list(Metadata = dm_md(c("A", "B", "C", "D")))
  pr <- .dup_series_locate_rows("D", lead, f$marks, orig)
  sm <- .build_summary_df(pr)
  expect_identical(nrow(sm), 2L)
  expect_identical(sm$Severity, c("CRITICAL", "MAJOR"))
  expect_identical(sm$Sheet, c("TIMESERIES", "TIMESERIES"))
  expect_identical(sm[["Sample rows"]], c("(see Description)", "(see Description)"))
  expect_identical(sm[["Rows affected"]], c("Sheet-level", "Sheet-level"))
  expect_identical(sm$Description, f$flags$description)
  expect_identical(sm[["Suggested action"]], f$flags$suggestion)
  expect_identical(sm[["Suggested action"]][2], .DUP_MAJOR_FIX)
  # The marks keep their severities on the Metadata rows: B and D (Excel rows 3 and
  # 5) Critical, A and C (rows 2 and 4) Major.
  expect_identical(pr$row[!is.na(pr$row)], c(1L, 3L, 2L, 4L))
  expect_identical(pr$severity[!is.na(pr$row)], c("MAJOR", "MAJOR", "CRITICAL", "CRITICAL"))
})

test_that("gather_per_row_issues marks the rows from the time series channel's result", {
  a <- dm_wave(500); b <- dm_wave(500, 9)
  f <- .dup_series_findings(list(Metadata = dm_md(c("A", "B", "C")),
                                 Timeseries = dm_ts(list(A = a, B = b, C = a))))
  res <- list(D = list(flags = f$flags, dup_marks = f$marks,
                       per_row = .flag_rows_to_per_row("D", f$flags, "TIMESERIES")))
  pr <- gather_per_row_issues("D", ts_results = res, norm_orig = list(D = dm_orig()))
  expect_identical(sum(!is.na(pr$row)), 3L)
  expect_identical(sum(is.na(pr$row)), 1L)
  # Without the sheets as submitted, nothing is marked: the finding is one
  # record on the time series sheet.
  pr0 <- gather_per_row_issues("D", ts_results = res)
  expect_identical(nrow(pr0), 1L)
  expect_identical(pr0$sheet, "TIMESERIES")
})

test_that("a long Summary cell keeps the line saying where the measurements are", {
  # Excel holds 32,767 characters in a cell; the list of pairs is cut and the
  # last line stays under the note.
  bullets <- sprintf("• pair %d: 500 shared measurements, all equal", 1:3000)
  txt <- paste(c("2,000 pairs of sensors ...:", bullets,
                 "These measurements are on the time series sheet, under the Raw_data_identifiers listed above; each sensor is described on its Metadata row."),
               collapse = "\n")
  out <- .xlsx_cut_cell(txt)
  expect_lte(nchar(out), 32767L)
  l <- strsplit(out, "\n", fixed = TRUE)[[1]]
  expect_identical(l[length(l)], "These measurements are on the time series sheet, under the Raw_data_identifiers listed above; each sensor is described on its Metadata row.")
  expect_match(l[length(l) - 1L], "^and [0-9,]+ more, all listed under this finding[.]$")
  expect_identical(l[1], "2,000 pairs of sensors ...:")
  # A cell that fits is left as it is.
  short <- paste(c("opening:", "• a", "• b", "the last line"), collapse = "\n")
  expect_identical(.xlsx_fit_cells(short), short)
  cut_lines <- strsplit(.xlsx_cut_cell(short, 40L), "\n", fixed = TRUE)[[1]]
  expect_identical(cut_lines[length(cut_lines)], "the last line")
})

# End to end: run_pipeline checks a file with review_only = TRUE, which builds
# the report and the review workbook but no submittable archive, and the test
# opens the review workbook.
test_that("in a real package the workbook marks the Metadata rows of the copied sensors", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  # The report's LaTeX is kept, to read section 4's heading: "Findings to
  # resolve" on a FAIL, "Findings to look at" on a PASS.
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  dir <- withr::local_tempdir()
  md <- .ex_sheet("Metadata")
  row2 <- md[1, , drop = FALSE]
  row2$meta_id <- 2; row2$Raw_data_identifier <- "DemoPlot2_Temperature"
  row2$Logger_code <- "DemoPlot2"
  n <- 300L; t <- as.POSIXct("2023-06-01", tz = "UTC") + (seq_len(n) - 1L) * 3600
  mk <- function(id, v) data.frame(Raw_data_identifier = id,
    Year = as.integer(format(t, "%Y")), Month = as.integer(format(t, "%m")),
    Day = as.integer(format(t, "%d")), `Time (24H)` = format(t, "%H:%M:%S"),
    clim_ts_values = v, check.names = FALSE)
  v <- round(15 + 5 * sin(seq_len(n) / 6), 2)
  first <- md$Raw_data_identifier[1]
  .wb(dir, set = list(Metadata = rbind(md, row2),
                      `Raw time series data` = rbind(mk(first, v), mk("DemoPlot2_Temperature", v))))
  cells <- function(path, sheet) as.data.frame(suppressMessages(readxl::read_excel(
    path, sheet = sheet, col_names = FALSE, col_types = "text",
    range = readxl::cell_limits(c(1L, 1L), c(NA, NA)), .name_repair = "minimal")))
  built <- function(no = NULL) {
    out <- withr::local_tempdir(.local_envir = parent.frame())
    utils::capture.output(suppressWarnings(suppressMessages(
      run_pipeline(mdb_config(dir, out, reference_year = 2026L, review_only = TRUE,
                              dup_series_not_copies = no)))))
    list.files(out, "_for_review[.]xlsx$", recursive = TRUE, full.names = TRUE)[1]
  }
  tex_of <- function(wbk) {
    p <- list.files(dirname(wbk), "-report[.]tex$", full.names = TRUE)
    paste(readLines(p[1], warn = FALSE), collapse = "\n")
  }
  for (no in list(NULL, paste(first, "clim_ts_values", "DemoPlot2_Temperature",
                              "clim_ts_values", sep = "|"))) {
    sev <- if (is.null(no)) "CRITICAL" else "MAJOR"
    wbk <- built(no)
    s <- cells(wbk, "Summary")
    h <- which(s[[1]] == "Code")[1]
    sm <- s[(h + 1L):nrow(s), , drop = FALSE]
    names(sm) <- unlist(s[h, ], use.names = FALSE)
    sm <- sm[!is.na(sm$Code) & sm$Code == "TS_DUPLICATE_SERIES", , drop = FALSE]
    expect_identical(nrow(sm), 1L)
    expect_identical(sm$Severity, sev)
    expect_identical(sm$Sheet, "TIMESERIES")
    expect_identical(sm$Column, "RAW_DATA_IDENTIFIER")
    # Filed like every other time series finding: the marks on the Metadata rows
    # make no Summary row of their own and no count of rows to fix.
    expect_identical(sm[["Rows affected"]], "Sheet-level")
    expect_identical(sm[["Sample rows"]], "(see Description)")
    expect_match(sm$Description, "These measurements are on the time series sheet, under the",
                 fixed = TRUE)
    tab <- cells(wbk, "METADATA")
    hdr <- unlist(tab[1, ], use.names = FALSE)
    fl <- tab[[which(hdr == "_FLAGS_")]]
    when_all <- ", from 1 June 2023 at 00:00 to 13 June 2023 at 11:00"
    expect_match(fl[2], dm_mark(first, "DemoPlot2_Temperature", 300L, when_all, confirmed = !is.null(no)),
                 fixed = TRUE)
    expect_match(fl[3], dm_mark("DemoPlot2_Temperature", first, 300L, when_all, confirmed = !is.null(no)),
                 fixed = TRUE)
    # The Identical measurements tab: two rows for the pair, one for each sensor,
    # with how many measurements each has, how many have the same value as its
    # pair's, what share that is, and the day and time of the first and last.
    cm <- cells(wbk, "Identical measurements")
    expect_identical(cm[[1]][1], paste(
      "Each pair of sensors with identical measurements takes two rows, one for each sensor,",
      "with the same pair number; a pair with several timeframes takes two rows for each,",
      "numbered in the Timeframe column. The Finding column says which kind it is: the same",
      "value at 99% or more of the times both sensors have a measurement",
      "(TS_DUPLICATE_SERIES), or the same value for part of the time only, with different",
      "values at other shared times (TS_DUPLICATE_TIMEFRAME). For each sensor: how many",
      "measurements it has, how many of them have the same value as the other sensor's (for a",
      "timeframe, those in the timeframe), what share of its measurements that is (100% when",
      "all of them do), and the day and time of the first and last of them."))
    hr <- which(cm[[1]] == "Pair")[1]
    expect_identical(unlist(cm[hr, ], use.names = FALSE),
                     c("Pair", "Finding", "Timeframe", "Raw_data_identifier",
                       "Measurement and height (Metadata)", "Its measurements",
                       "Same value as the other sensor",
                       "Share of its measurements", "From", "To"))
    lab <- if (is.null(no)) "TS_DUPLICATE_SERIES, Critical: the same value at 99% or more of the shared times"
           else paste("TS_DUPLICATE_SERIES, Major: the same value at 99% or more of the shared times;",
                      "you confirmed both sensors recorded it")
    expect_identical(unlist(cm[hr + 1L, c(1:2, 4, 6:10)], use.names = FALSE),
                     c("1", lab, first, "300", "300", "100%", "2023-06-01 00:00",
                       "2023-06-13 11:00"))
    expect_identical(unlist(cm[hr + 2L, c(1:2, 4, 6:10)], use.names = FALSE),
                     c("1", lab, "DemoPlot2_Temperature", "300", "300", "100%",
                       "2023-06-01 00:00", "2023-06-13 11:00"))
    # No timeframe number for a copied series.
    expect_true(all(is.na(cm[[3]][hr + 1:2]) | cm[[3]][hr + 1:2] == ""))
    expect_true(all(is.na(cm[[1]][-(1:(hr + 2L))])))
    # Section 4: a Critical finding fails the file; the Major one after a No
    # does not block it.
    tex <- gsub("[[:space:]]+", " ", tex_of(wbk))
    if (identical(sev, "CRITICAL")) {
      expect_match(tex, "Findings to resolve", fixed = TRUE)
      expect_match(tex, "These need your attention; the values they concern were left as you sent them.",
                   fixed = TRUE)
      expect_false(grepl("Findings to look at", tex, fixed = TRUE))
    } else {
      expect_match(tex, "Findings to look at", fixed = TRUE)
      expect_match(tex, "None of these blocks your submission; the values they concern were left as you sent them.",
                   fixed = TRUE)
      expect_false(grepl("Findings to resolve", tex, fixed = TRUE))
    }
  }
})
