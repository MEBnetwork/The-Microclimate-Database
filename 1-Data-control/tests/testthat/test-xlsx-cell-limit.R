# Excel holds at most 32,767 characters in a cell, and a longer cell makes Excel
# open the workbook with its repair prompt (e.g., a TS_DUPLICATE_SERIES finding
# that lists 380 pairs of sensors, over 50,000 characters). Only the review
# workbook cuts such a cell, at the last line end that fits, and closes it with
# "and {N} more, all listed under this finding." (.xlsx_cut_cell). The app,
# _FLAGS.csv and the PDF keep every line.
#
# {N} counts the bullet lines left out, or every line left out when none of them
# is a bullet. A timeframe line is never cut from the bullet above it. A last
# line under the bullets that is not a bullet is kept after the closing line.

# A TS_DUPLICATE_SERIES description of 380 pairs (over 50,000 characters), with
# the finding's own opening for copies.
xl_desc <- function(n = 380L) {
  lead <- .dup_series_text(n, "copy")
  pairs <- sprintf(paste0("%sSITE01_plot%03d_soil_temperature_logger (Temperature, -5 cm) and ",
                          "SITE01_plot%03d_soil_temperature_logger (Temperature, -5 cm): ",
                          "20,904 shared measurements, all equal"),
                   .BULLET, seq_len(n), seq_len(n) + 400L)
  paste(c(lead, pairs), collapse = "\n")
}

test_that("a cell over Excel's limit is cut at the last line end that fits, with the closing line", {
  expect_identical(.XLSX_CELL_MAX, 32767L)
  expect_identical(.XLSX_CELL_CUT_LINE, "and %s more, all listed under this finding.")
  d <- xl_desc()
  expect_gt(nchar(d), 50000L)
  orig <- strsplit(d, "\n", fixed = TRUE)[[1]]
  out <- .xlsx_fit_cells(d)
  expect_lte(nchar(out), .XLSX_CELL_MAX)
  l <- strsplit(out, "\n", fixed = TRUE)[[1]]
  k <- length(l) - 1L
  # The lines kept are the first ones, whole, in order.
  expect_identical(l[seq_len(k)], orig[seq_len(k)])
  # The closing line counts the pairs left out.
  left <- 380L - (k - 1L)
  expect_identical(l[k + 1L], sprintf("and %d more, all listed under this finding.", left))
  # It is the last line end that fits: one more line would not.
  more <- paste(c(orig[seq_len(k + 1L)], sprintf("and %d more, all listed under this finding.", left - 1L)),
                collapse = "\n")
  expect_gt(nchar(more), .XLSX_CELL_MAX)
  # A thousands separator, as the description's own count has it.
  expect_match(.xlsx_fit_cells(xl_desc(1500L)), "\nand 1,[0-9]{3} more, all listed under this finding[.]$")
})

test_that("cells within the limit, and cells that are not text, are left as they are", {
  df <- data.frame(Description = c("short", NA, xl_desc()), n = c(1L, 2L, 3L),
                   stringsAsFactors = FALSE)
  out <- .xlsx_fit_cells(df)
  expect_identical(out$Description[1:2], c("short", NA))
  expect_identical(out$n, df$n)
  expect_lte(nchar(out$Description[3]), .XLSX_CELL_MAX)
  expect_identical(.xlsx_fit_cells(c(a = "x")), c(a = "x"))
  expect_identical(.xlsx_fit_cells(1:3), 1:3)
  # A first line longer than the room is cut inside it.
  one <- .xlsx_fit_cells(strrep("x", 40000L))
  expect_lte(nchar(one), .XLSX_CELL_MAX)
  expect_match(one, "^x+\nand 1 more, all listed under this finding[.]$")
})

test_that("a finding's text over 10,000 bytes still makes its Summary row", {
  # Each row of the Summary sheet comes from one group of findings. The group's
  # name is a key joined from the flag code, the sheet, the column and a few
  # other parts, and for a finding with no row number it includes the finding's
  # whole text. The names are dropped before the rows are bound, because
  # do.call(rbind) takes them as argument names, which R limits to 10,000 bytes.
  # Otherwise, a finding longer than that (e.g., a TS_DUPLICATE_SERIES finding
  # that lists 380 pairs of sensors) would stop the review workbook from being
  # made at all.
  d <- xl_desc()
  pr <- data.frame(identifier = "D", sheet = "TIMESERIES", row = NA_integer_,
                   column = "RAW_DATA_IDENTIFIER", flag_code = "TS_DUPLICATE_SERIES",
                   severity = "CRITICAL", detail = paste(d, "Fix: Keep one."),
                   stringsAsFactors = FALSE)
  pr <- rbind(pr, transform(pr, flag_code = "TS_TIME_NOT_DISTINCT", detail = "Short. Fix: Add times."))
  s <- .build_summary_df(pr)
  expect_identical(nrow(s), 2L)
  expect_identical(s$Description[s[["Flag code"]] == "TS_DUPLICATE_SERIES"], d)
})

test_that("the review workbook writes every cell through the fitting, and reads back whole", {
  skip_if_not_installed("openxlsx")
  # One openxlsx::writeData in the review workbook's writer: the wrapper's own.
  src <- testthat::test_path("..", "..", "R", "review_workbook.R")
  skip_if_not(file.exists(src), "package R/ sources not available")
  code <- readLines(src, warn = FALSE)
  code <- code[!grepl("^[[:space:]]*#", code)]
  expect_identical(sum(grepl("openxlsx::writeData(", code, fixed = TRUE)), 1L)
  expect_true(any(grepl("^[.]wb_write_data <- function", code)))
  # Written and read back: no cell over the limit, the cut cell closed.
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Summary")
  .wb_write_data(wb, "Summary", data.frame(Description = xl_desc(), Sheet = "TIMESERIES",
                                           stringsAsFactors = FALSE))
  .wb_write_data(wb, "Summary", xl_desc(), startRow = 4L)
  p <- file.path(withr::local_tempdir(), "x_for_review.xlsx")
  openxlsx::saveWorkbook(wb, p)
  back <- openxlsx::read.xlsx(p, sheet = "Summary", colNames = FALSE, skipEmptyRows = FALSE)
  cells <- unlist(lapply(back, as.character))
  cells <- cells[!is.na(cells)]
  expect_true(all(nchar(cells) <= .XLSX_CELL_MAX))
  expect_identical(sum(grepl("more, all listed under this finding.", cells, fixed = TRUE)), 2L)
  if (requireNamespace("readxl", quietly = TRUE)) {
    rx <- readxl::read_excel(p, sheet = "Summary", col_names = FALSE, .name_repair = "minimal")
    expect_true(all(nchar(stats::na.omit(unlist(lapply(rx, as.character)))) <= .XLSX_CELL_MAX))
  }
})
