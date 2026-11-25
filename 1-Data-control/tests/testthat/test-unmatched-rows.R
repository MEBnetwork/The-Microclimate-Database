# Identifiers on one side only: which rows. A Metadata row whose identifier has
# no readings, and readings whose identifier has no Metadata row, are listed one
# by one under their finding in the app, with their rows in the submitted file;
# the review workbook marks the Metadata rows.

test_that("row numbers read as stretches", {
  expect_identical(.row_stretches(18), "row 18")
  expect_identical(.row_stretches(c(5, 9, 13, 17:29)), "rows 5, 9, 13 and 17 to 29")
  expect_identical(.row_stretches(c(2:1153, 1200)), "rows 2 to 1,153 and 1,200")
  expect_identical(.row_stretches(c(1, 3, 5, 7, 9)), "rows 1, 3, 5, 7 and 1 more stretch")
  expect_identical(.row_stretches(integer(0)), "")
  # A long count of stretches is written as every other count is: 17,282.
  expect_identical(.row_stretches(seq(1L, 2L * 17286L, by = 2L)),
                   "rows 1, 3, 5, 7 and 17,282 more stretches")
})

# ExamplePass with its Metadata header on row 3 (two blank rows above it), two
# Metadata rows without readings (Ghost_A, Ghost_B) and three readings without a
# Metadata row (Orphan_X) at the end of the timeseries.
unmatched_fixture <- function(dir) {
  sh <- .ex_sheets()
  md <- sh$Metadata
  g <- md[c(1, 1), , drop = FALSE]
  g$meta_id <- c(2, 3); g$Raw_data_identifier <- c("Ghost_A", "Ghost_B")
  sh$Metadata <- rbind(md, g)
  ts <- sh$`Raw time series data`
  o <- ts[1:3, , drop = FALSE]; o$Raw_data_identifier <- "Orphan_X"
  sh$`Raw time series data` <- rbind(ts, o)
  wb <- openxlsx::createWorkbook()
  for (s in names(sh)) {
    openxlsx::addWorksheet(wb, s)
    openxlsx::writeData(wb, s, sh[[s]], startRow = if (s == "Metadata") 3L else 1L)
  }
  p <- file.path(dir, "Demo.xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  list(path = p, n_ts = nrow(ts))
}

test_that("every unmatched identifier is listed with its rows in the submitted file", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  fx <- unmatched_fixture(dir)
  st <- suppressWarnings(suppressMessages(run_pipeline(mdb_config(dir, withr::local_tempdir(),
          validate_only = TRUE, reference_year = 2026L))))
  u <- st$crossref_results$Demo$unmatched
  expect_setequal(u$meta_not_in_ts, c("Ghost_A", "Ghost_B"))
  expect_identical(u$ts_not_in_meta, "Orphan_X")
  ctx <- .unmatched_context_for(st, "Demo")
  ex_of <- function(code) strsplit(ctx$examples[ctx$code == code], .CTX_SEP, fixed = TRUE)[[1]]
  # The Metadata header is on Excel row 3 and the example sensor on row 4, so
  # Ghost_A and Ghost_B are on rows 5 and 6. Each line gives the meta_id the
  # submitter gave beside the row number, and starts with the identifier as the
  # finding's bullet gives it.
  expect_setequal(ex_of("CROSSREF_RDI_NOT_IN_TIMESERIES"),
                  c("Ghost_A: Metadata sheet, row 5 (meta_id 2)",
                    "Ghost_B: Metadata sheet, row 6 (meta_id 3)"))
  # The note above the list, given once (.ROWS_NOTE), says the rows are those of
  # the submitted file, where the row with the column names is row 1.
  expect_identical(unique(ctx$note), .ROWS_NOTE)
  expect_match(.ROWS_NOTE, "your file as you submitted it", fixed = TRUE)
  expect_match(.ROWS_NOTE, "the row with the column names is row 1", fixed = TRUE)
  first <- fx$n_ts + 2L
  o <- .ex_sheet("Raw time series data")[1:3, , drop = FALSE]
  d <- range(as.Date(sprintf("%04d-%02d-%02d", as.integer(o$Year), as.integer(o$Month), as.integer(o$Day))))
  span <- if (d[1] == d[2]) paste0(", on ", format(d[1])) else sprintf(", from %s to %s", d[1], d[2])
  # "measurements", not "readings".
  expect_identical(ex_of("CROSSREF_RDI_NOT_IN_METADATA"),
                   sprintf("Orphan_X: 3 measurements on the 'Raw time series data' sheet%s, rows %d to %d",
                           span, first, first + 2L))
  expect_true(all(ctx$sheet == "Metadata"))
  # Without the submitted file (a parquet, a csv, or the file gone): no row
  # numbers, but the meta_id and the dates still say where to look.
  st2 <- st; st2$paths <- character(0)
  ctx2 <- .unmatched_context_for(st2, "Demo")
  expect_setequal(strsplit(ctx2$examples[ctx2$code == "CROSSREF_RDI_NOT_IN_TIMESERIES"], .CTX_SEP,
                           fixed = TRUE)[[1]],
                  c("Ghost_A: Metadata sheet, meta_id 2", "Ghost_B: Metadata sheet, meta_id 3"))
  expect_identical(strsplit(ctx2$examples[ctx2$code == "CROSSREF_RDI_NOT_IN_METADATA"], .CTX_SEP,
                            fixed = TRUE)[[1]],
                   sprintf("Orphan_X: 3 measurements on the 'Raw time series data' sheet%s", span))
  expect_true(all(is.na(ctx2$note)))
  # When any meta_id in the sheet cannot name a row (a blank, or one used
  # twice), no meta_id is given for any identifier.
  md <- st$norm_orig$Demo$Metadata
  expect_identical(.submitted_meta_ids(md, "Ghost_A"), list(Ghost_A = "2"))
  md$meta_id[3] <- md$meta_id[2]
  expect_length(.submitted_meta_ids(md, "Ghost_A"), 0L)
  md$meta_id[3] <- NA
  expect_length(.submitted_meta_ids(md, "Ghost_A"), 0L)
  # A file that does not hold the rows the loaded sheet does: no guess.
  loaded <- st$norm_orig$Demo$Metadata
  loaded <- rbind(loaded, loaded[loaded$Raw_data_identifier == "Ghost_A", , drop = FALSE])
  r <- .submitted_rows(fx$path, "Metadata", c("Ghost_A", "Ghost_B"), loaded)
  expect_identical(names(r), "Ghost_B")

  # The review workbook marks the two Metadata rows, next to the finding's
  # sheet-level record; the Findings tab gets the list through the context channel.
  pr <- gather_per_row_issues(identifiers = "Demo", crossref_results = st$crossref_results,
                              norm_orig = st$norm_orig)
  nt <- pr[pr$flag_code == "CROSSREF_RDI_NOT_IN_TIMESERIES", , drop = FALSE]
  located <- nt[!is.na(nt$row), , drop = FALSE]
  expect_identical(sort(located$row), c(2L, 3L))
  expect_true(all(nt$sheet == "Metadata"))
  # Each row's mark names its identifier, quoted for the Summary's Example value.
  expect_setequal(located$detail, c("'Ghost_A' has no measurements in the time series sheet",
                                    "'Ghost_B' has no measurements in the time series sheet"))
  expect_identical(.extract_example_value(located$detail), "Ghost_A, Ghost_B")
  # The sheet-level record carries the finding's own text and advice, and with
  # the rows makes one Summary row: that text, that advice, and the rows' count
  # and numbers.
  lead <- nt$detail[is.na(nt$row)]
  expect_length(lead, 1L)
  sm <- .build_summary_df(pr[pr$flag_code == "CROSSREF_RDI_NOT_IN_TIMESERIES", , drop = FALSE])
  expect_identical(nrow(sm), 1L)
  expect_identical(sm$Description, .split_own_fix(lead)$issue)
  expect_identical(sm$Description, paste("2 identifiers in Metadata have no measurements in the time series sheet.",
                                         "• Ghost_A", "• Ghost_B", sep = "\n"))
  expect_identical(sm[["Suggested action"]],
                   paste("Add these sensors' measurements. If a sensor recorded nothing for this",
                         "submission, remove its Metadata row."))
  expect_identical(sm[["Rows affected"]], "2")
  expect_identical(sm[["Example value"]], "Ghost_A, Ghost_B")
  expect_identical(sm$Sheet, "METADATA")
  expect_true("CROSSREF_RDI_NOT_IN_TIMESERIES" %in% .APP_CONTEXT_CODES)
  fc <- .flag_context_for(st, "Demo")
  expect_true(all(c("CROSSREF_RDI_NOT_IN_TIMESERIES", "CROSSREF_RDI_NOT_IN_METADATA") %in% fc$code))
})

test_that("a long list scrolls, and the finding's own text says where the rest is", {
  skip_if_not_installed("shiny")
  ctx <- list(n = 30L, examples = sprintf("'L%02d'", 1:30), note = .ROWS_NOTE)
  h <- paste(as.character(.app_context_expander(ctx)), collapse = " ")
  expect_match(h, "What we found (30)", fixed = TRUE)
  expect_match(h, "as Excel shows them on the left", fixed = TRUE)
  expect_match(h, "overflow:auto; max-height:260px;", fixed = TRUE)
  md <- data.frame(meta_id = 1:12, Raw_data_identifier = sprintf("M%02d", 1:12), stringsAsFactors = FALSE)
  ts <- data.frame(Raw_data_identifier = "Other", Year = 2021L, Month = 1L, Day = 1:3,
                   Time = "12:00:00", clim_ts_values = 1:3)
  res <- validate_crossref(list(Metadata = md, `Raw time series data` = ts), "D")
  d <- res$flags$description[res$flags$flag == "rdi_meta_not_in_ts"]
  # At most 10 bullets, then a last line that says where the rest are listed.
  expect_identical(d, paste(c("12 identifiers in Metadata have no measurements in the time series sheet.",
                              sprintf("• M%02d", 1:10),
                              "and 2 more, all listed under this finding."), collapse = "\n"))
})

# ---- The texts ---------------------------------------------------------------
# The identifiers grouped by the likely reason, at most 10 bullets, and one
# advice line per reason found, numbered when there are several.

um_ts <- function(ids) {
  data.frame(Raw_data_identifier = rep(ids, each = 2L), Year = 2021L, Month = 1L,
             Day = rep(1:2, length(ids)), Time = "12:00:00", clim_ts_values = 1,
             stringsAsFactors = FALSE)
}
um_check <- function(meta_ids, ts_ids) {
  validate_crossref(list(Metadata = data.frame(meta_id = seq_along(meta_ids),
                                               Raw_data_identifier = meta_ids,
                                               stringsAsFactors = FALSE),
                         `Raw time series data` = um_ts(ts_ids)), "D")
}
um_flag <- function(res, code) as.list(res$flags[res$flags$flag == code, , drop = FALSE])

test_that("every kind found gets its group and its numbered advice line, in the approved words", {
  res <- um_check(c("S1_Soil moisture", "SITEA_T1", "AB01_Temperature"),
                  c("S1_Soil_moisture_raw", "SiteA_T1", "AB01_Temperature", "Lost_T9", "NA_Temperature"))
  a <- um_flag(res, "rdi_ts_not_in_meta")
  expect_identical(a$severity, "CRITICAL")
  expect_identical(a$description, paste(
    "4 identifiers on the time series sheet have no row in Metadata.",
    "Probably written another way in Metadata (1):",
    "• S1_Soil_moisture_raw (Metadata: S1_Soil moisture)",
    "Only the capitals differ from Metadata (1):",
    "• SiteA_T1 (Metadata: SITEA_T1)",
    "Not in Metadata at all (1):",
    "• Lost_T9",
    "Identifiers that were left empty (1):",
    "• NA_Temperature", sep = "\n"))
  expect_identical(a$suggestion, paste(
    "We found four kinds of problem with these identifiers:",
    "1. Written another way: if they are the same sensor, use one identifier for it in both sheets.",
    "2. Only the capitals differ: use the same spelling, capitals included, in both sheets.",
    paste("3. Not in Metadata at all: add a Metadata row describing each of these sensors, or remove",
          "their measurements if they do not belong in this submission."),
    # The fourth line, for identifiers that were left empty ('NA_').
    paste("4. Left empty: an identifier starting with 'NA_' is what remains when an identifier was",
          "missing when measurement data was put together. Give these measurements the identifier",
          "corresponding to the sensor that measured them."), sep = "\n"))
  b <- um_flag(res, "rdi_meta_not_in_ts")
  expect_identical(b$severity, "CRITICAL")
  expect_identical(b$description, paste(
    "2 identifiers in Metadata have no measurements in the time series sheet.",
    "Probably written another way on the time series sheet (1):",
    "• S1_Soil moisture (time series sheet: S1_Soil_moisture_raw)",
    "Only the capitals differ from the time series sheet (1):",
    "• SITEA_T1 (time series sheet: SiteA_T1)", sep = "\n"))
  expect_identical(b$suggestion, paste(
    "We found two kinds of problem with these identifiers:",
    "1. Written another way: if they are the same sensor, use one identifier for it in both sheets.",
    "2. Only the capitals differ: use the same spelling, capitals included, in both sheets.", sep = "\n"))
  # .split_own_fix() in flags.R splits a detail into the issue and the advice at
  # the first " Fix: ", so a description must never hold one; otherwise the
  # advice would start inside the description.
  expect_false(any(grepl(" Fix: ", res$flags$description, fixed = TRUE)))
  # No "readings" in either text.
  expect_false(any(grepl("reading", c(a$description, a$suggestion, b$description, b$suggestion))))
})

test_that("one kind: its sentence or none, its advice alone and capitalised", {
  # Only the capitals differ, in both directions (time series sheet to Metadata,
  # and Metadata to time series sheet).
  res <- um_check(c("SITEA001_Temperature", "SITEA001_Relative_humidity"),
                  c("SiteA001_Temperature", "SiteA001_Relative_humidity"))
  a <- um_flag(res, "rdi_ts_not_in_meta")
  expect_identical(a$description, paste(
    "2 identifiers on the time series sheet have no row in Metadata.",
    "Each matches a Metadata identifier apart from its capitals:",
    "• SiteA001_Temperature (Metadata: SITEA001_Temperature)",
    "• SiteA001_Relative_humidity (Metadata: SITEA001_Relative_humidity)", sep = "\n"))
  expect_identical(a$suggestion, "Use the same spelling, capitals included, in both sheets.")
  b <- um_flag(res, "rdi_meta_not_in_ts")
  expect_identical(b$description, paste(
    "2 identifiers in Metadata have no measurements in the time series sheet.",
    "Each matches an identifier on the time series sheet apart from its capitals:",
    "• SITEA001_Temperature (time series sheet: SiteA001_Temperature)",
    "• SITEA001_Relative_humidity (time series sheet: SiteA001_Relative_humidity)", sep = "\n"))
  expect_identical(b$suggestion, "Use the same spelling, capitals included, in both sheets.")
  # Identifiers with no counterpart on the other sheet: the bullets follow the
  # opening line directly, with no sentence naming the kind of problem in
  # between.
  res <- um_check(c("12345678_T1"), c("12345678_T1", "12345678_T2", "12345678_T3"))
  a <- um_flag(res, "rdi_ts_not_in_meta")
  expect_identical(a$description, paste(
    "2 identifiers on the time series sheet have no row in Metadata.",
    "• 12345678_T2", "• 12345678_T3", sep = "\n"))
  expect_identical(a$suggestion, paste(
    "Add a Metadata row describing each of these sensors, or remove their measurements if they do",
    "not belong in this submission."))
  expect_length(um_flag(res, "rdi_meta_not_in_ts")$description, 0L)
  res <- um_check(c("12345678_T1", "Ghost"), "12345678_T1")
  b <- um_flag(res, "rdi_meta_not_in_ts")
  expect_identical(b$description,
                   "1 identifier in Metadata has no measurements in the time series sheet.\n• Ghost")
  expect_identical(b$suggestion, paste(
    "Add these sensors' measurements. If a sensor recorded nothing for this submission, remove its",
    "Metadata row."))
  # NA_Temperature is what remains of an identifier whose first part was empty:
  # other tools built each identifier as base + "_" + sensor, and an empty base
  # came out as "NA". Its finding lists the bullets right after the opening
  # line, and its advice says what an 'NA_' identifier is.
  res <- um_check(c("Logger28_Temperature", "Logger29_Temperature"),
                  c("Logger28_Temperature", "Logger29_Temperature", "NA_Temperature"))
  a <- um_flag(res, "rdi_ts_not_in_meta")
  expect_identical(a$description,
                   "1 identifier on the time series sheet has no row in Metadata.\n• NA_Temperature")
  # Alone, the line starts with its capital.
  expect_identical(a$suggestion, paste(
    "An identifier starting with 'NA_' is what remains when an identifier was missing when",
    "measurement data was put together. Give these measurements the identifier corresponding to",
    "the sensor that measured them."))
})

test_that("'NA_' is taken only when the rest is a sensor ending another identifier in the file uses", {
  expect_identical(.unmatched_left_empty(
    c("NA_Temperature", "NA_PLOT01", "NA_1", "NA_", "XNA_T1", "NA_T2", "na_Temperature"),
    c("AB01_Temperature", "NA_PLOT02", "Plot_1", "NA_A_T2")),
    c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE))
  # A Namibian plot is not called empty: its own advice is the general one.
  res <- um_check(c("NA_PLOT01", "NA_PLOT02"), c("NA_PLOT01", "NA_PLOT02", "NA_PLOT03"))
  expect_identical(res$unmatched$ts_kinds$kind, "none")
  expect_match(um_flag(res, "rdi_ts_not_in_meta")$suggestion, "^Add a Metadata row")
  # The Metadata side has no 'NA_' kind.
  res <- um_check(c("AB01_Temperature", "NA_Temperature"), "AB01_Temperature")
  expect_identical(res$unmatched$meta_kinds$kind, "none")
})

test_that("past 10 bullets the groups take turns, and the app's list holds every identifier in their order", {
  meta <- c(sprintf("A%d_Soil moisture", 1:3), sprintf("M%02d", 1:12))
  res <- um_check(c(meta, "Kept"), c(sprintf("A%d_Soil_moisture_raw", 1:3), "Kept"))
  b <- um_flag(res, "rdi_meta_not_in_ts")
  expect_identical(b$description, paste(c(
    "15 identifiers in Metadata have no measurements in the time series sheet.",
    "Probably written another way on the time series sheet (3):",
    sprintf("• A%d_Soil moisture (time series sheet: A%d_Soil_moisture_raw)", 1:3, 1:3),
    "No measurements at all (12):",
    sprintf("• M%02d", 1:7),
    "and 5 more, all listed under this finding."), collapse = "\n"))
  expect_identical(b$suggestion, paste(
    "We found two kinds of problem with these identifiers:",
    "1. Written another way: if they are the same sensor, use one identifier for it in both sheets.",
    paste("2. No measurements at all: add these sensors' measurements. If a sensor recorded nothing",
          "for this submission, remove its Metadata row."), sep = "\n"))
  # The fold-out list under the finding: every one, the groups' order, the
  # bullets' words. No submitted file here, so the meta_id says where.
  md <- data.frame(meta_id = seq_along(c(meta, "Kept")), Raw_data_identifier = c(meta, "Kept"),
                   stringsAsFactors = FALSE)
  st <- list(crossref_results = list(D = res), paths = character(0),
             norm_orig = list(D = list(Metadata = md, `Raw time series data` = um_ts("Kept"))))
  ctx <- .unmatched_context_for(st, "D")
  ex <- strsplit(ctx$examples[ctx$code == "CROSSREF_RDI_NOT_IN_TIMESERIES"], .CTX_SEP, fixed = TRUE)[[1]]
  expect_identical(ctx$n[ctx$code == "CROSSREF_RDI_NOT_IN_TIMESERIES"], 15L)
  expect_identical(ex, c(sprintf("A%d_Soil moisture (time series sheet: A%d_Soil_moisture_raw): Metadata sheet, meta_id %d",
                                 1:3, 1:3, 1:3),
                         sprintf("M%02d: Metadata sheet, meta_id %d", 1:12, 4:15)))
  # The other side, kinds first in the groups' order: written, then none.
  res2 <- um_check(c("S1_Soil moisture", "Kept"), c("Zed_T1", "S1_Soil_moisture_raw", "Kept"))
  sh2 <- list(Metadata = data.frame(meta_id = 1:2, Raw_data_identifier = c("S1_Soil moisture", "Kept")),
              `Raw time series data` = um_ts(c("Zed_T1", "S1_Soil_moisture_raw", "Kept")))
  st2 <- list(crossref_results = list(D = res2), paths = character(0),
              norm = list(D = sh2), norm_orig = list(D = sh2))
  ctx2 <- .unmatched_context_for(st2, "D")
  ex2 <- strsplit(ctx2$examples[ctx2$code == "CROSSREF_RDI_NOT_IN_METADATA"], .CTX_SEP, fixed = TRUE)[[1]]
  expect_identical(ex2, paste0(c("S1_Soil_moisture_raw (Metadata: S1_Soil moisture)", "Zed_T1"),
                               ": 2 measurements on the 'Raw time series data' sheet, from 2021-01-01 to 2021-01-02"))
  # A long list (here 2,100 identifiers) is still given whole, because
  # .unmatched_context_for() puts no cap on the list (max_examples = Inf).
  many <- sprintf("G%04d", 1:2100)
  res3 <- um_check(c("Kept", many), "Kept")
  st3 <- list(crossref_results = list(D = res3), paths = character(0),
              norm_orig = list(D = list(Metadata = data.frame(meta_id = 1:2101,
                                          Raw_data_identifier = c("Kept", many)),
                                        `Raw time series data` = um_ts("Kept"))))
  ctx3 <- .unmatched_context_for(st3, "D")
  expect_length(strsplit(ctx3$examples, .CTX_SEP, fixed = TRUE)[[1]], 2100L)
})

test_that("the workbook marks a Metadata row with its likely partner, quoted", {
  md <- data.frame(meta_id = 1:2, Raw_data_identifier = c("S1_Soil moisture", "Kept"),
                   stringsAsFactors = FALSE)
  sh <- list(Metadata = md, `Raw time series data` = um_ts(c("S1_Soil_moisture_raw", "Kept")))
  res <- suppressMessages(validate_crossref_batch(list(D = sh), verbose = FALSE))
  pr <- gather_per_row_issues(identifiers = "D", crossref_results = res,
                              norm_orig = list(D = sh))
  nt <- pr[pr$flag_code == "CROSSREF_RDI_NOT_IN_TIMESERIES", , drop = FALSE]
  located <- nt[!is.na(nt$row), , drop = FALSE]
  expect_identical(located$row, 1L)
  # The partner in a sentence of its own, by its kind.
  expect_identical(located$detail, paste(
    "'S1_Soil moisture' has no measurements in the time series sheet. The time series sheet has",
    "'S1_Soil_moisture_raw', which looks like the same identifier written another way."))
  # The finding's own advice, from its sheet-level record, in the Summary.
  expect_identical(.build_summary_df(nt)[["Suggested action"]],
                   "If they are the same sensor, use one identifier for it in both sheets.")
  # The identifier, not its partner, is the Summary's Example value.
  expect_identical(.extract_example_value(located$detail), "S1_Soil moisture")
  # Only the capitals differ; and without a partner the mark is as before.
  md2 <- data.frame(meta_id = 1:3, Raw_data_identifier = c("SITEA_T1", "Ghost_A", "Kept"),
                    stringsAsFactors = FALSE)
  sh2 <- list(Metadata = md2, `Raw time series data` = um_ts(c("SiteA_T1", "Kept")))
  res2 <- suppressMessages(validate_crossref_batch(list(D = sh2), verbose = FALSE))
  pr2 <- gather_per_row_issues(identifiers = "D", crossref_results = res2, norm_orig = list(D = sh2))
  nt2 <- pr2[pr2$flag_code == "CROSSREF_RDI_NOT_IN_TIMESERIES" & !is.na(pr2$row), , drop = FALSE]
  expect_identical(nt2$detail[nt2$row == 1L], paste(
    "'SITEA_T1' has no measurements in the time series sheet. The time series sheet has",
    "'SiteA_T1', which matches it apart from its capitals."))
  expect_identical(nt2$detail[nt2$row == 2L], "'Ghost_A' has no measurements in the time series sheet")
})
