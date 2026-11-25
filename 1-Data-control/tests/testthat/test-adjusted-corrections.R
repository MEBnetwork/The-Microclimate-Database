# Every automatic correction carries the Adjusted status, at its producer and in
# the glossary, and from there in _FLAGS.csv, the app's chips and Findings tab,
# the PDF and the review workbook. This prevents a correction from being counted
# as Major, which would tell a submitter there is more to fix than there is.
# Only Critical blocks, so the verdict does not move.

adj_ts <- function() data.frame(
  Raw_data_identifier = c("R1", "R1", "R1"),
  Year = 2020L, Month = 1L, Day = c(1L, 1L, 2L),
  Time = "12:00:00", T1 = c(5.1, 5.1, 6.2),
  stringsAsFactors = FALSE)

test_that("every automatic correction is Adjusted in the glossary", {
  for (code in mebr:::.FLAG_ADVISORY_KINDS) {
    expect_identical(mebr:::.FLAG_GLOSSARY[[code]]$severity, "ADJUSTED",
                     info = code)
  }
})

test_that("the timeseries conflict corrections are emitted as Adjusted", {
  fl <- mebr:::ts_conflict_advisory_flags(
    list(n_sentinel_resolved = 2L, n_na_collapsed = 1L))
  expect_setequal(fl$flag, c("TS_CONFLICT_SENTINEL_DROPPED",
                             "TS_CONFLICT_NA_COLLAPSED"))
  expect_true(all(fl$severity == "ADJUSTED"))
})

test_that("a removed duplicate timeseries row is emitted as Adjusted", {
  res <- suppressMessages(mebr:::collapse_duplicate_timeseries_rows(
    list(Metadata = data.frame(Raw_data_identifier = "R1"), Data = adj_ts())))
  expect_identical(res$rows_removed, 1L)
  expect_identical(res$flags$severity, "ADJUSTED")
})

test_that("two identical Metadata rows are never removed, only reported", {
  # A copy may stand for a sensor whose readings did not make it into the file.
  meta <- data.frame(meta_id = c(1, 1), Raw_data_identifier = c("R1", "R1"),
                     Sensor_code = c("T1", "T1"), Logger_type = "TMS4",
                     stringsAsFactors = FALSE)
  expect_false(exists("collapse_duplicate_metadata_rows", envir = asNamespace("mebr"), inherits = FALSE))
  expect_false("METADATA_DUPLICATE_ROW_COLLAPSED" %in% names(mebr:::.FLAG_GLOSSARY))
  res <- mebr:::validate_crossref(list(Metadata = meta, Data = adj_ts()[c(1, 3), ]), "D")
  f <- res$flags[res$flags$flag == "duplicate_key", , drop = FALSE]
  expect_identical(f$severity, "CRITICAL")
  expect_match(f$description, paste0("Different meta_ids with otherwise identical metadata (1):\n", .BULLET,
                                     "Raw_data_identifier R1: 2 Metadata rows"), fixed = TRUE)
})

test_that("a standardised logger type is Adjusted, in the flag and per row", {
  meta <- data.frame(Raw_data_identifier = c("R1", "R2"),
                     Logger_type = c("TMS4", "TMS5"), stringsAsFactors = FALSE)
  res <- suppressMessages(mebr:::canonicalise_logger_type(list(Metadata = meta)))
  expect_identical(res$flags$flag, "LOGGER_TYPE_CANONICALISED")
  expect_identical(res$flags$severity, "ADJUSTED")
  expect_true(nrow(res$per_row) > 0L)
  expect_true(all(res$per_row$severity == "ADJUSTED"))
})

test_that("a correction alone does not sort a row above the blocking ones", {
  # The PDF tells a submitter to sort the review workbook's sheets by
  # _MAX_SEVERITY_ to surface the urgent rows. CRITICAL, MAJOR and MINOR sort in
  # that order, but ADJUSTED would sort above all three. So a row whose only
  # entry is a correction, such as a standardised logger type, gets an empty
  # _MAX_SEVERITY_ and does not come first.
  sheet <- data.frame(LOGGER_TYPE = c("TMS4", "x", "TMS4"), ELEVATION = 1:3,
                      stringsAsFactors = FALSE)
  pr <- data.frame(sheet = "Metadata", row = c(1L, 2L, 3L, 3L),
                   flag_code = c("LOGGER_TYPE_CANONICALISED", "SCHEMA_EMPTY_COLUMN",
                                 "LOGGER_TYPE_CANONICALISED", "SCHEMA_RANGE_VIOLATION"),
                   column = c("LOGGER_TYPE", "LOGGER_TYPE", "LOGGER_TYPE", "ELEVATION"),
                   severity = c("ADJUSTED", "CRITICAL", "ADJUSTED", "MINOR"),
                   detail = "d", stringsAsFactors = FALSE)
  out <- mebr:::.augment_sheet_with_flags(sheet, "Metadata", pr)
  expect_identical(out[["_MAX_SEVERITY_"]], c("", "CRITICAL", "MINOR"))
  # The correction is still listed on its row.
  expect_match(out[["_FLAGS_"]][1], "LOGGER_TYPE_CANONICALISED", fixed = TRUE)
  expect_match(out[["_FLAGS_"]][3], "LOGGER_TYPE_CANONICALISED", fixed = TRUE)
})

test_that("a filled or rebuilt owner link is emitted as Adjusted", {
  meta <- data.frame(META_ID = 1:3, Raw_data_identifier = c("R1", "R2", "R3"),
                     stringsAsFactors = FALSE)
  # An empty People META_ID is filled with "all data to all authors".
  ppl <- data.frame(Name = c("A", "B"), META_ID = NA_character_,
                    stringsAsFactors = FALSE)
  af <- suppressMessages(mebr:::owner_linkage_autofill_batch(
    list(D = list(Metadata = meta, People = ppl))))
  expect_identical(af$results$D$flags$flag, "people_linkage_autofilled")
  expect_identical(af$results$D$flags$severity, "ADJUSTED")
  # Two authors who agree on "1-2" while there are three rows co-own them all.
  ppl$META_ID <- "1-2"
  rec <- suppressMessages(mebr:::owner_linkage_recover_batch(
    list(D = list(Metadata = meta, People = ppl))))
  expect_identical(rec$results$D$flags$flag, "people_linkage_recovered")
  expect_identical(rec$results$D$flags$severity, "ADJUSTED")
})

test_that("a recovered or filled-in metadata date is emitted as Adjusted", {
  meta <- data.frame(Raw_data_identifier = "R1",
                     START_DATE_YEAR = NA_integer_, START_DATE_MONTH = NA_integer_,
                     START_DATE_DAY = NA_integer_,
                     END_DATE_YEAR = 2020L, END_DATE_MONTH = 1L, END_DATE_DAY = 2L,
                     stringsAsFactors = FALSE)
  res <- suppressMessages(mebr:::recover_metadata_date_components(meta, adj_ts()))
  expect_true(nrow(res$flags) > 0L)
  expect_true(all(res$flags$severity == "ADJUSTED"))
})

test_that("an Adjusted correction reaches the error table as Adjusted, not Major", {
  sl <- list(flags = mebr:::make_flag("ADJUSTED", "ts_duplicate_row_collapsed",
                                      NA_character_, "1 duplicate row removed.",
                                      "Check it."),
             per_row = data.frame())
  empty <- list(MISSING = character(0), ERRORS = list())
  report <- list(METADATA = list(Critical = empty, Major = empty, Minor = empty))
  # Route it the way translate_errors routes the validators' merged results
  # (sl_results).
  level <- mebr:::.to_level_word(sl$flags$severity[1])
  expect_identical(level, "Adjusted")
  report[["TIMESERIES"]][[level]]$ERRORS[["ts_duplicate_row_collapsed__1"]] <-
    list(errors = data.frame(row = NA_integer_, column = NA_character_,
                             value = NA_character_,
                             description = sl$flags$description,
                             suggestion = sl$flags$suggestion,
                             stringsAsFactors = FALSE),
         reference = "adjusted")
  et <- build_error_table(report)
  row <- et[et$Flag == "TS_DUPLICATE_ROW_COLLAPSED", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row$Severity, "Adjusted")
  expect_identical(row$Kind, "advisory")
  expect_false(any(et$Severity == "Major"))
  expect_false(bexis_eval(report))
})

test_that("a run lists its corrections in _FLAGS.csv as Adjusted, not Major", {
  # The test above routes a correction by hand, so it passes whatever
  # translate_errors does. This one runs the pipeline: _FLAGS.csv is what the
  # app's chips, Findings tab and verdict banner read.
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  wb <- openxlsx::loadWorkbook(fx)
  put <- function(sheet, col, value) {
    hdr <- names(openxlsx::read.xlsx(wb, sheet, rows = 1:2))
    openxlsx::writeData(wb, sheet, value, startCol = which(hdr == col),
                        startRow = 2L, colNames = FALSE)
  }
  put("Metadata", "Logger_type", "TMS5")   # standardised to a known model
  put("People", "meta_id", NA_character_)  # filled with "all data to all authors"
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  f <- list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  expect_length(f, 1L)
  fl <- utils::read.csv(f[[1]], stringsAsFactors = FALSE)
  for (code in c("LOGGER_TYPE_CANONICALISED", "PEOPLE_LINKAGE_AUTOFILLED")) {
    rows <- fl[fl$flag_code == code, , drop = FALSE]
    expect_gt(nrow(rows), 0L, label = code)
    expect_true(all(rows$severity == "Adjusted"), info = code)
    expect_true(all(rows$kind == "advisory"), info = code)
  }
  expect_equal(unname(st$verdicts), "PASS")
})

test_that("the PDF draws a table for Adjusted rows", {
  skip_if_not_installed("knitr")
  skip_if_not_installed("kableExtra")
  # Section 5's "Automatic corrections" table. Without Adjusted as a tier here,
  # every correction, the coordinate ones included, would be left out of the PDF
  # without a word.
  df <- data.frame(Sheet = "METADATA", Severity = "Adjusted", Kind = "advisory",
                   Flag = "LOGGER_TYPE_CANONICALISED", Column = "LOGGER_TYPE",
                   Issue = "Standardised.", stringsAsFactors = FALSE)
  out <- paste(capture.output(mebr:::render_sev_tables(df)), collapse = "\n")
  expect_match(out, "### Adjusted", fixed = TRUE)
  expect_match(out, "LOGGER\\_\\allowbreak{}TYPE\\_\\allowbreak{}CANONICALISED",
               fixed = TRUE)
})

test_that("the review workbook overview counts findings in one unit", {
  sdf <- data.frame(
    `Flag code` = c("A", "B", "C", "D", "E"),
    Severity = c("CRITICAL", "MAJOR", "MAJOR", "MINOR", "ADJUSTED"),
    Kind = c("issue", "issue", "issue", "issue", "advisory"),
    Sheet = c("METADATA", "METADATA", "PEOPLE", "METADATA", "TIMESERIES"),
    `Rows affected` = c("12", "Sheet-level", "3", "40", "Sheet-level"),
    check.names = FALSE, stringsAsFactors = FALSE)
  # The automatic correction (E) is not a finding: it is counted apart, as many
  # as the corrections block on the same sheet lists, the way the PDF's tally
  # keeps issues and automatic corrections apart.
  line <- mebr:::.review_overview_line(sdf, n_corrections = 2L)
  expect_identical(line,
    "4 findings across 2 sheets: 1 Critical, 2 Major, 1 Minor; 2 automatic corrections")
  # No row totals and no "flag types": this prevents the line from adding up
  # rows beside column-level findings and calling the table's row count flag
  # types.
  expect_false(grepl("row|flag type", line))
  expect_identical(mebr:::.review_overview_line(sdf[1, , drop = FALSE]),
                   "1 finding across 1 sheet: 1 Critical")
  expect_identical(mebr:::.review_overview_line(sdf[5, , drop = FALSE], 1L),
                   "No findings to report; 1 automatic correction.")
})

test_that("the workbook's overview and its corrections block name the same count", {
  skip_if_not_installed("openxlsx")
  # What a run produced: a standardised logger type marks the cells it changed,
  # so it has a row in the Summary table, while an owner-link fill has none;
  # both are in the corrections block. This prevents the line from saying "1
  # Adjusted" above a block headed "(2)".
  sdf <- data.frame(
    `Flag code` = c("SCHEMA_RANGE_VIOLATION", "LOGGER_TYPE_CANONICALISED"),
    Severity = c("MAJOR", "ADJUSTED"), Kind = c("issue", "advisory"),
    Source = "", Description = "", Sheet = "METADATA",
    Column = c("ELEVATION", "LOGGER_TYPE"), `Example value` = "",
    `Rows affected` = c("1", "2"), `Sample rows` = "1", `Suggested action` = "",
    check.names = FALSE, stringsAsFactors = FALSE)
  adv <- mebr:::.build_advisories_df(data.frame(
    Sheet = c("METADATA", "PEOPLE"), Severity = "Adjusted",
    Flag = c("LOGGER_TYPE_CANONICALISED", "PEOPLE_LINKAGE_AUTOFILLED"),
    Column = c("LOGGER_TYPE", "META_ID"), Issue = "Changed.",
    stringsAsFactors = FALSE))
  path <- file.path(withr::local_tempdir(), "X_for_review.xlsx")
  mebr:::.write_for_review_xlsx_styled(path, sdf, augmented_sheets = list(),
                                       advisories_df = adv, verdict = "PASS")
  cells <- unlist(openxlsx::read.xlsx(path, "Summary", colNames = FALSE,
                                      skipEmptyRows = FALSE)[[1]])
  expect_true("1 finding across 1 sheet: 1 Major; 2 automatic corrections" %in% cells)
  expect_true(any(grepl("Automatic corrections (2) - please verify", cells,
                        fixed = TRUE)))
})

# The PDF and the review workbook are only written by a build. The glossary's
# hint for a coordinate correction is written for the app's check, before the
# build ("Open the Locations tab and confirm ..."). The tests below check that a
# build uses a hint of its own, which prevents the check's hint from reaching
# Section 5 of the PDF and the workbook's corrections block word for word.
.geo_adjusted_report <- function(id) {
  mebr:::record_transformation(id, stage = "repair_coordinates", kind = "coerce_value",
    column = "LATITUDE/LONGITUDE", original = "(4234.5, 1121.9)",
    canonical = "(42.345, 11.219)", n_affected = 1L)
  mebr:::record_transformation(id, stage = "normalise_longitude", kind = "coerce_value",
    column = "LONGITUDE", original = "-212.7", canonical = "147.3", n_affected = 3L)
  mebr:::record_transformation(id, stage = "apply_geo_swap", kind = "coerce_value",
    column = "LATITUDE/LONGITUDE", original = "(4.35, 50.8)",
    canonical = "(50.8, 4.35)", n_affected = 1L)
  mebr:::record_transformation(id, stage = "apply_crs_wgs84", kind = "coerce_value",
    column = "EPSG", original = "3035", canonical = "4326", n_affected = 1L)
  empty <- list(MISSING = character(0), ERRORS = list())
  mebr:::.route_geo_adjustments(
    list(METADATA = list(Critical = empty, Major = empty, Minor = empty)), id)
}

test_that("after a build, a coordinate correction's hint does not point back at the check", {
  id <- "ADJ_AFTER_BUILD/ds"
  on.exit(mebr:::flush_transformations(id), add = TRUE)
  report <- .geo_adjusted_report(id)
  codes <- c("GEO_DECIMAL_ADJUSTED", "GEO_LONGITUDE_ADJUSTED",
             "GEO_SWAP_ADJUSTED", "GEO_CRS_ADJUSTED")
  before <- build_error_table(report)
  after  <- build_error_table(report, after_build = TRUE)
  expect_setequal(after$Flag[after$Severity == "Adjusted"], codes)
  for (code in setdiff(codes, "GEO_CRS_ADJUSTED")) {
    issue <- after$Issue[after$Flag == code]
    expect_false(grepl("Locations tab", issue, fixed = TRUE), info = code)
    expect_false(grepl("keep your original", issue, fixed = TRUE), info = code)
    expect_false(grepl("re-check", issue, fixed = TRUE), info = code)
    expect_match(issue, "Fix: Check that", fixed = TRUE, info = code)
    # What a check writes (_FLAGS.csv) keeps the glossary's hint.
    expect_match(before$Issue[before$Flag == code],
                 mebr:::.FLAG_GLOSSARY[[code]]$suggestion, fixed = TRUE, info = code)
  }
  # The coordinates set to degrees: the Locations tab's choice is named in both, with the EPSG
  # the file declared (3035 in this record). The check says "choose ... on the Locations tab
  # instead"; after a build the PDF and the workbook say "upload your file again and choose
  # ...", as the choice is made on a new check.
  crs_before <- before$Issue[before$Flag == "GEO_CRS_ADJUSTED"]
  crs_after  <- after$Issue[after$Flag == "GEO_CRS_ADJUSTED"]
  expect_match(crs_before, "please choose \"Build as EPSG:3035 (metres)\" on the Locations tab instead.",
               fixed = TRUE)
  expect_match(crs_after, "please upload your file again and choose \"Build as EPSG:3035 (metres)\" on the Locations tab.",
               fixed = TRUE)
  expect_false(grepl("re-check|keep your original|MDB team", crs_after))
  expect_false(grepl("upload your file again", crs_before, fixed = TRUE))
  # Every other flag reads the same either way.
  expect_identical(before[!before$Flag %in% codes, ], after[!after$Flag %in% codes, ])
})

test_that("a built PDF and workbook list a coordinate correction with the after-build hint", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  # A longitude that lost its decimal point (4.42 sent as 442): cleaning puts the
  # point back, inside the declared country, and records the correction.
  wb  <- openxlsx::loadWorkbook(fx)
  md  <- openxlsx::read.xlsx(wb, "Metadata")
  openxlsx::writeData(wb, "Metadata", as.numeric(md$Longitude) * 100,
                      startCol = which(names(md) == "Longitude"), startRow = 2L,
                      colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  # Keep the .tex next to the PDF so the rendered text can be read back.
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, reference_year = 2026L)))))
  tex <- list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE)
  expect_length(tex, 1L)
  row <- grep("GEO\\_\\allowbreak{}DECIMAL", readLines(tex[[1]], warn = FALSE),
              fixed = TRUE, value = TRUE)
  expect_length(row, 1L)
  expect_match(row, "Fix: Check that the adjusted location", fixed = TRUE)
  expect_false(grepl("Locations tab", row, fixed = TRUE))
  wbk <- list.files(out, "_for_review[.]xlsx$", recursive = TRUE, full.names = TRUE)
  expect_true(length(wbk) >= 1L)
  # The full text is on this sheet; the Summary shortens it.
  cells <- unlist(openxlsx::read.xlsx(wbk[[1]], "Automatic corrections",
                                      colNames = FALSE))
  hit <- grep("misplaced decimal point", cells, fixed = TRUE, value = TRUE)
  expect_length(hit, 1L)
  expect_match(hit, "Fix: Check that the adjusted location", fixed = TRUE)
  expect_false(grepl("Locations tab", hit, fixed = TRUE))
})
