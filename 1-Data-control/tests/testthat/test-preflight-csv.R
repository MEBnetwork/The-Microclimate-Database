# The memory pre-check for a CSV timeseries (a split upload's timeseries file).
# CSV has its own measured bound in .PREFLIGHT_ENVELOPE, and an estimate that is
# NA is "unknown" rather than an error. Otherwise, the comparison against the
# budget would error, the app would take the error for "no estimate", and a
# large CSV split would never be warned about.

example_ts <- function() {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  as.data.frame(readxl::read_excel(fx, sheet = "Raw time series data"))
}

test_that("the rows are counted with or without a final line break", {
  d <- withr::local_tempdir()
  hdr <- "Raw_data_identifier,Year,Month,Day,Time,value"
  rows <- c("S1,2020,1,1,00:00,1.5", "S1,2020,1,1,01:00,1.6", "S2,2020,1,1,00:00,2.1")
  p <- file.path(d, "TIMESERIES_Demo.csv")
  writeLines(c(hdr, rows), p)                                      # ends with a line break
  expect_identical(.preflight_ts_rows(p)$ts_rows, 3)
  cat(paste(c(hdr, rows), collapse = "\n"), file = p)             # does not
  expect_identical(.preflight_ts_rows(p)$ts_rows, 3)
  cat(paste0(paste(c(hdr, rows), collapse = "\r\n"), "\r\n"), file = p)   # Windows line ends
  expect_identical(.preflight_ts_rows(p)$ts_rows, 3)
})

test_that("a CSV timeseries gets an estimate from its row count", {
  d <- withr::local_tempdir()
  ts <- example_ts()
  p <- file.path(d, "logger.csv")
  utils::write.csv(ts, p, row.names = FALSE, na = "")
  e <- mdb_preflight_estimate(p, name = "logger.csv")
  expect_identical(e$format, "csv")
  expect_identical(e$ts_rows, as.numeric(nrow(ts)))
  expect_true(is.finite(e$est_peak_gib))
  expect_identical(e$decision, "ok")
  expect_identical(mdb_preflight_estimate(p, name = "logger.csv", budget_gib = 0.5)$decision,
                   "warn")
  # A semicolon file with decimal commas is read the same way.
  p2 <- file.path(d, "TIMESERIES_Demo.csv")
  utils::write.csv2(ts, p2, row.names = FALSE, na = "")
  expect_identical(mdb_preflight_estimate(p2, name = "TIMESERIES_Demo.csv")$ts_rows,
                   as.numeric(nrow(ts)))
})

test_that("a CSV that is not a timeseries is 'unknown', not an error", {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  d <- withr::local_tempdir()
  p <- file.path(d, "People_Demo.csv")
  utils::write.csv(readxl::read_excel(fx, sheet = "People"), p, row.names = FALSE)
  e <- mdb_preflight_estimate(p, name = "People_Demo.csv")
  expect_identical(e$decision, "unknown")
  expect_true(is.na(e$ts_rows))
  # Named for Metadata, a sheet with Raw_data_identifier and a time column is
  # still not the timeseries (the same name guard as an xlsx sheet).
  pm <- file.path(d, "Metadata_Demo.csv")
  utils::write.csv(readxl::read_excel(fx, sheet = "Metadata"), pm, row.names = FALSE)
  expect_identical(mdb_preflight_estimate(pm, name = "Metadata_Demo.csv")$decision, "unknown")
})

test_that("a row count with no bound to look it up in is 'unknown', never an error", {
  testthat::local_mocked_bindings(
    .preflight_ts_rows = function(path, name = path)
      list(format = "ods", ts_sheets = NA_character_, ts_rows = 1000))
  p <- withr::local_tempfile(fileext = ".ods")
  file.create(p)
  e <- mdb_preflight_estimate(p)
  expect_identical(e$decision, "unknown")
  expect_true(is.na(e$est_peak_gib))
  expect_null(.app_capacity_note(e))
})

test_that("the CSV bound is a measured, monotone envelope with a ceiling", {
  pb <- function(r) .preflight_step_bound("csv", r)
  env <- .PREFLIGHT_ENVELOPE$csv
  expect_false(is.null(env))
  fac <- .PREFLIGHT_SAFETY[["csv"]]
  expect_gt(fac, 1)
  expect_false(is.unsorted(env$rows))
  expect_false(is.unsorted(env$bound))
  expect_equal(pb(1)$est_peak_gib, env$bound[1] * fac)
  ceiling_rows <- env$rows[length(env$rows)]
  expect_false(pb(ceiling_rows)$beyond_measured)
  expect_true(pb(ceiling_rows + 1)$beyond_measured)
})

test_that("a large CSV split asks before it runs", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  d <- withr::local_tempdir()
  wb <- openxlsx::createWorkbook()
  for (s in setdiff(readxl::excel_sheets(fx), "Raw time series data")) {
    openxlsx::addWorksheet(wb, s)
    openxlsx::writeData(wb, s, readxl::read_excel(fx, sheet = s))
  }
  meta <- file.path(d, "meta.xlsx"); openxlsx::saveWorkbook(wb, meta)
  tsp <- file.path(d, "logger.csv")
  utils::write.csv(example_ts(), tsp, row.names = FALSE, na = "")
  # A tiny budget makes the small CSV read as large, as in test-capacity.R.
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = c("meta.xlsx", "logger.csv"), size = file.size(c(meta, tsp)),
      type = "", datapath = c(meta, tsp), stringsAsFactors = FALSE))
    session$setInputs(submission_id = "Demo")
    withr::with_options(list(mebr.preflight_budget_gib = 0.5), session$setInputs(check = 1))
    expect_null(rv$proc)
    expect_null(rv$verdicts)
    expect_identical(rv$preflight$decision, "warn")
    expect_identical(rv$preflight$format, "csv")
    expect_identical(rv$preflight$ts_rows_total, as.numeric(nrow(example_ts())))
  })
})
