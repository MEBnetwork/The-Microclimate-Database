# Row numbers must be unambiguous. The review workbook's Summary gives "Sample
# rows" as the tab's row numbers as Excel shows them, the row with the column
# names being row 1, and the licence overview numbers rows the same way when the
# meta_ids cannot name a row. This prevents a reader who goes to the row given
# from landing on the row above the finding, as happens when data rows are
# counted from 1.

# Every cell of one sheet, row i being Excel row i (readxl anchored at A1, so
# no leading row is skipped).
.cells <- function(path, sheet) {
  as.data.frame(suppressMessages(readxl::read_excel(
    path, sheet = sheet, col_names = FALSE, col_types = "text",
    range = readxl::cell_limits(c(1L, 1L), c(NA, NA)), .name_repair = "minimal")))
}
# The Summary table of a written workbook, under its own header row.
.summary_table <- function(path) {
  s <- .cells(path, "Summary")
  h <- which(s[[1]] == "Code")[1]
  tab <- s[(h + 1L):nrow(s), , drop = FALSE]
  names(tab) <- unlist(s[h, ], use.names = FALSE)
  tab[!is.na(tab$Code) & grepl("^[A-Z_]+$", tab$Code), , drop = FALSE]
}
.pr <- function(sheet, row, code = "SCHEMA_RANGE_VIOLATION", column = "ELEVATION")
  data.frame(identifier = "DS", sheet = sheet, row = as.integer(row), column = column,
             flag_code = code, severity = "MAJOR", detail = "Values out of range: '9000'",
             stringsAsFactors = FALSE)

test_that("Sample rows are the tab's row numbers, the column names being row 1", {
  # Data rows 1 to 3 are on the tab's rows 2 to 4.
  sdf <- mebr:::.build_summary_df(.pr("Metadata", 1:3))
  expect_identical(sdf[["Sample rows"]], "2, 3, 4")
  # Eight are shown and the rest counted.
  sdf <- mebr:::.build_summary_df(.pr("Metadata", c(10:1, 3L)))
  expect_identical(sdf[["Sample rows"]], "2, 3, 4, 5, 6, 7, 8, 9 (+2 more)")
  # A finding with no row at all still points to its description.
  expect_identical(mebr:::.build_summary_df(.pr("Metadata", NA))[["Sample rows"]],
                   "(see Description)")
})

test_that("each tab counts from its own column-name row, and a sheet with no tab gets no numbers", {
  tabs <- c(METADATA = 1L, PEOPLE = 3L)
  sdf <- mebr:::.build_summary_df(rbind(
    .pr("Metadata", 2L), .pr("People", 1L, column = "EMAIL"),
    .pr("Raw time series data", c(5L, 6L), column = "clim_ts_values")), tabs = tabs)
  rows <- stats::setNames(sdf[["Sample rows"]], sdf$Sheet)
  expect_identical(rows[["METADATA"]], "3")
  expect_identical(rows[["PEOPLE"]], "4")
  expect_identical(rows[["RAW_TIME_SERIES_DATA"]], "(sheet not in this workbook)")
  # The tabs a workbook writes: every sheet with rows, keyed as the Summary
  # names them, the column names on row 1.
  md <- data.frame(meta_id = 1:2, Licence = "CC-BY")
  expect_identical(mebr:::.review_tab_header_rows(list(Metadata = md, People = md[0, ],
                                                       `Vegetation data` = md)),
                   c(METADATA = 1L, VEGETATION_DATA = 1L))
  expect_identical(mebr:::.REVIEW_TAB_HEADER_ROW, 1L)
})

test_that("a written workbook's Sample row is the row of the tab that carries the finding", {
  skip_if_not_installed("openxlsx")
  md <- data.frame(meta_id = 1:3, Raw_data_identifier = c("L1", "L2", "L3"),
                   Licence = c("CC-BY", "CC-BY", "CC-BY-NC"), stringsAsFactors = FALSE)
  ts <- .ex_sheet("Raw time series data")
  pr <- data.frame(
    identifier = "Demo", sheet = c("Metadata", "Raw time series data"), row = c(3L, 5L),
    column = c("Licence", "clim_ts_values"),
    flag_code = c("LICENCE_NOT_ACCEPTED", "SCHEMA_NUMERIC_INVALID"),
    severity = c("CRITICAL", "MAJOR"),
    detail = c("Licence 'CC-BY-NC' is not one MDB accepts (CC-BY, CC0 or C).",
               "Not a number: 'x'"),
    stringsAsFactors = FALSE)
  path <- mebr:::export_annotated_one("Demo", list(Metadata = md, `Raw time series data` = ts),
                                      pr, withr::local_tempdir(), verdict = "FAIL")
  expect_true(file.exists(path))
  sm <- .summary_table(path)
  at <- sm[["Sample rows"]][sm$Code == "LICENCE_NOT_ACCEPTED"]
  expect_identical(at, "4")
  tab <- .cells(path, "METADATA")
  hdr <- unlist(tab[1, ], use.names = FALSE)
  expect_identical(hdr[1:3], c("meta_id", "Raw_data_identifier", "Licence"))
  r <- as.integer(at)
  expect_identical(tab[r, which(hdr == "Licence")], "CC-BY-NC")
  expect_match(tab[r, which(hdr == "_FLAGS_")], "LICENCE_NOT_ACCEPTED", fixed = TRUE)
  expect_identical(tab[r, which(hdr == "_MAX_SEVERITY_")], "CRITICAL")
  # The timeseries sheet is left out of the workbook, so no numbers for it.
  expect_false("RAW_TIME_SERIES_DATA" %in% readxl::excel_sheets(path))
  expect_identical(sm[["Sample rows"]][sm$Code == "SCHEMA_NUMERIC_INVALID"],
                   "(sheet not in this workbook)")
  # The About note says once how the numbers count.
  about <- grep("About this file", unlist(.cells(path, "Summary")), fixed = TRUE, value = TRUE)
  expect_match(about, paste("The numbers under Sample rows are those of the tabs in this",
                            "workbook, as Excel shows them on the left"), fixed = TRUE)
  expect_false(grepl("—", about, fixed = TRUE))
  # The column widths follow the columns by name. Otherwise, a list of widths
  # written by position would leave Description at 20 once a column such as Kind
  # is added.
  wbo <- openxlsx::loadWorkbook(path)
  cw <- wbo$colWidths[[which(names(wbo) == "Summary")]]
  width_of <- function(nm) as.numeric(cw[[as.character(which(names(sm) == nm))]])
  expect_identical(width_of("Description"), 50)
  expect_identical(width_of("Suggested action"), 50)
  expect_identical(width_of("Sample rows"), 28)
})

test_that("the About note says nothing about row numbers when the Summary gives none", {
  skip_if_not_installed("openxlsx")
  sdf <- mebr:::.build_summary_df(.pr("Metadata", NA))
  path <- file.path(withr::local_tempdir(), "X_for_review.xlsx")
  mebr:::.write_for_review_xlsx_styled(path, sdf, augmented_sheets = list(), verdict = "FAIL")
  about <- grep("About this file", unlist(.cells(path, "Summary")), fixed = TRUE, value = TRUE)
  expect_length(about, 1L)
  expect_false(grepl("Sample rows", about, fixed = TRUE))
})

test_that("the licence overview names a row as Excel numbers it when meta_ids cannot", {
  md <- data.frame(meta_id = c("a", "b", "c"), Raw_data_identifier = c("L1", "L2", "L3"),
                   Licence = c("CC-BY", "x", "x"), stringsAsFactors = FALSE)
  ov <- .licence_overview(md)
  expect_identical(names(ov)[2], "Metadata rows (Excel row numbers)")
  expect_identical(ov[[2]], c("2", "3-4"))
  # Usable meta_ids are given as they are.
  md$meta_id <- c(7, 8, 9)
  expect_identical(.licence_overview(md)[[2]], c("7", "8-9"))
})

# End to end: a file checked and packaged by run_pipeline, its workbook opened,
# and the row each number names read back from the workbook's tab and from the
# file as submitted.
test_that("in a real package, the numbers given lead to the row with the finding", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  sh <- .ex_sheets()
  md <- sh$Metadata[c(1, 1, 1), , drop = FALSE]
  # A meta_id that is not a number, so the licence overview names rows by number.
  md$meta_id <- c("1", "2", "x")
  md$Raw_data_identifier <- c(sh$Metadata$Raw_data_identifier[1], "Ghost_A", "Ghost_B")
  lc <- grep("^licen", names(md), ignore.case = TRUE)[1]
  md[[lc]][3] <- "CC-BY-NC"
  sh$Metadata <- md
  submitted <- .write_xlsx(file.path(dir, "Demo.xlsx"), sh)
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, reference_year = 2026L, review_only = TRUE)))))
  wbk <- list.files(out, "_for_review[.]xlsx$", recursive = TRUE, full.names = TRUE)
  expect_length(wbk, 1L)
  sm <- .summary_table(wbk[[1]])
  at <- sm[["Sample rows"]][sm$Code == "LICENCE_NOT_ACCEPTED"]
  expect_identical(at, "4")
  tab <- .cells(wbk[[1]], "METADATA")
  hdr <- unlist(tab[1, ], use.names = FALSE)
  expect_identical(tab[as.integer(at), which(hdr == names(md)[lc])], "CC-BY-NC")
  expect_match(tab[as.integer(at), which(hdr == "_FLAGS_")], "LICENCE_NOT_ACCEPTED",
               fixed = TRUE)
  # The licence overview: the row it names in the file as submitted.
  ov <- st$licence_detections$Demo[[1]]$overview
  expect_identical(names(ov)[2], "Metadata rows (Excel row numbers)")
  r <- as.integer(ov[[2]][ov[[1]] == "CC-BY-NC"])
  file <- .cells(submitted, "Metadata")
  expect_identical(file[r, which(unlist(file[1, ], use.names = FALSE) == names(md)[lc])],
                   "CC-BY-NC")
  expect_identical(file[r, which(unlist(file[1, ], use.names = FALSE) == "Raw_data_identifier")],
                   "Ghost_B")
})
