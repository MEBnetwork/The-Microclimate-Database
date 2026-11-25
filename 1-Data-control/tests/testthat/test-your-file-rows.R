# The findings about specific rows, each with per-row records on the right sheet
# and column and its line as the detail: the findings whose records carry the
# finished line (.YFL_AS_RECORDED; SCHEMA_ORCID_ADJUSTED has its own tests in
# test-orcid-adjusted.R) and the country test of the swap. Also: the repeated
# identifier names its columns and "This finding" shows the ones where its rows
# differ; the date order points at the six date columns; the licence question
# links to the agreement while its address is set; the card in the panel has its
# Allowed values open; and the review workbook keeps one Summary row per
# finding.

skip_if_not_installed("shiny")

yfl_rules_rows <- function() mebr:::.apply_schema_overrides(
  mebr:::parse_schema(mebr:::.mebr_asset("extdata/columns_v3.xlsx")))

# The records of one code (rows only), as a compact frame.
recs <- function(pr, code) {
  r <- pr[pr$flag_code == code & !is.na(pr$row), , drop = FALSE]
  r[order(r$row), c("sheet", "row", "column", "severity", "detail"), drop = FALSE]
}

# ---- the cross-references: the findings validate_crossref() records rows for --------------------

# A file with one of each: a species answer with no data behind it, a reused identifier
# the measurement columns cannot tell apart, a repeated META_ID, a Metadata row nobody
# owns, a People meta_id that points nowhere and a People SURVEY_ID no survey has.
cr_sheets <- function(dup_id = FALSE) {
  meta <- data.frame(
    meta_id = if (dup_id) c(1, 1, 2, 3) else c(1, 2, 3, 4), Raw_data_identifier = c("A", "A", "B", "C"),
    Sensor_code = c("T1", "M1", "T1", "T1"),
    Microclimate_measurement = c("TEMPERATURE", "SOIL_MOISTURE", "TEMPERATURE", "TEMPERATURE"),
    Species_composition = c("YES", "NO", "YES", "NO"), Species_trait = c("YES", "NO", "NO", "NO"),
    stringsAsFactors = FALSE)
  ts <- do.call(rbind, lapply(c("A", "B", "C"), function(i) data.frame(
    Raw_data_identifier = i, Year = 2020L, Month = 1L, Day = 1:3, Time = "12:00:00",
    x1 = c(1, 2, 3), x2 = c(2, 3, 4), stringsAsFactors = FALSE)))
  list(Metadata = meta, `Raw time series data` = ts,
       People = data.frame(Name = c("p1", "p2"), META_ID = c("1-2", "xyz"), SURVEY_ID = c("1", "7"),
                           stringsAsFactors = FALSE),
       `Vegetation metadata` = data.frame(SURVEY_ID = c("1", "2"), stringsAsFactors = FALSE))
}

test_that("validate_crossref keeps the rows of the findings that are about rows", {
  res <- mebr:::validate_crossref(cr_sheets(), "D")
  got <- stats::setNames(res$row_findings, vapply(res$row_findings, `[[`, "", "code"))
  expect_setequal(names(got), c("CROSSREF_SPECIES_DATA_DECLARED_MISSING",
                                "CROSSREF_RDI_MULTISENSOR_UNRESOLVED",
                                "CROSSREF_PEOPLE_META_ID_INVALID", "CROSSREF_PEOPLE_LINKAGE_INCOMPLETE",
                                "CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META"))
  expect_identical(got$CROSSREF_SPECIES_DATA_DECLARED_MISSING$rows, c(1L, 3L))
  expect_identical(got$CROSSREF_SPECIES_DATA_DECLARED_MISSING$column, "Species_composition")
  expect_identical(got$CROSSREF_RDI_MULTISENSOR_UNRESOLVED$rows, c(1L, 2L))
  expect_identical(got$CROSSREF_PEOPLE_META_ID_INVALID$rows, 2L)
  expect_identical(got$CROSSREF_PEOPLE_META_ID_INVALID$sheet, "People")
  expect_identical(got$CROSSREF_PEOPLE_LINKAGE_INCOMPLETE$rows, 3:4)    # meta_ids 3 and 4 are listed by nobody
  expect_identical(got$CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META$rows, 2L)
  expect_identical(got$CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META$sheet, "People")
  expect_identical(got$CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META$column, "SURVEY_ID")
  # Each row carries the sheet\'s size for the check against the submitted sheet.
  expect_identical(got$CROSSREF_PEOPLE_LINKAGE_INCOMPLETE$n, 4L)
  expect_identical(got$CROSSREF_PEOPLE_META_ID_INVALID$n, 2L)
  # A META_ID used twice: its rows (the checks on the People links stand aside then).
  dup <- mebr:::validate_crossref(cr_sheets(dup_id = TRUE), "D")
  expect_identical(dup$row_findings[[which(vapply(dup$row_findings, `[[`, "", "code") ==
                                             "CROSSREF_DUPLICATE_META_ID")]]$rows, c(1L, 2L))
})

test_that("the cross-reference rows become records with the approved line, on the right sheet and column", {
  sheets <- cr_sheets()
  res <- mebr:::validate_crossref_batch(list(D = sheets), verbose = FALSE)$D
  pr <- mebr:::gather_per_row_issues("D", crossref_results = list(D = res), norm_orig = list(D = sheets))
  one <- function(code) { r <- recs(pr, code); r }
  sp_all <- one("CROSSREF_SPECIES_DATA_DECLARED_MISSING")
  expect_identical(sp_all$column[sp_all$row == 1L], c("Species_composition", "Species_trait"))
  sp <- sp_all[sp_all$column == "Species_composition", ]
  expect_identical(sp$row, c(1L, 3L))
  expect_identical(unique(sp$sheet), "Metadata"); expect_identical(unique(sp$column), "Species_composition")
  expect_identical(unique(sp$severity), "MAJOR")
  expect_identical(unique(sp$detail),
                   paste("This answers YES, but the 'Vegetation data' sheet has no records in this",
                         "submission. Either the data was left out of the file, or the answer should be NO."))
  ms <- one("CROSSREF_RDI_MULTISENSOR_UNRESOLVED")
  expect_identical(ms$row, c(1L, 2L)); expect_identical(unique(ms$column), "Raw_data_identifier")
  expect_identical(unique(ms$severity), "CRITICAL")
  expect_identical(unique(ms$detail),
                   paste("This Raw_data_identifier is used for several measurements on one logger, but the",
                         "columns of the time series sheet do not match the Sensor_code values. We cannot",
                         "tell which measurement is which."))
  # A META_ID used twice, on a file of its own.
  dsheets <- cr_sheets(dup_id = TRUE)
  dres <- mebr:::validate_crossref_batch(list(D = dsheets), verbose = FALSE)$D
  dpr <- mebr:::gather_per_row_issues("D", crossref_results = list(D = dres), norm_orig = list(D = dsheets))
  dm <- recs(dpr, "CROSSREF_DUPLICATE_META_ID")
  expect_identical(dm$row, c(1L, 2L)); expect_identical(unique(dm$column), "meta_id")
  expect_identical(unique(dm$severity), "CRITICAL")
  expect_identical(unique(dm$detail), "This META_ID is also on another Metadata row, and each row needs its own.")
  expect_true("CROSSREF_DUPLICATE_META_ID" %in% dpr$flag_code[is.na(dpr$row)])         # the finding's own record stays
  dsm <- mebr:::.build_summary_df(dpr)
  expect_identical(sum(dsm[["Flag code"]] == "CROSSREF_DUPLICATE_META_ID"), 1L)
  expect_identical(dsm[["Rows affected"]][dsm[["Flag code"]] == "CROSSREF_DUPLICATE_META_ID"], "2")
  lk <- one("CROSSREF_PEOPLE_LINKAGE_INCOMPLETE")
  expect_identical(lk$row, 3:4); expect_identical(unique(lk$column), "meta_id")
  expect_identical(unique(lk$detail), "No row of the People sheet lists this row's meta_id, so no one owns it.")
  iv <- one("CROSSREF_PEOPLE_META_ID_INVALID")
  expect_identical(iv$row, 2L); expect_identical(unique(iv$sheet), "People"); expect_identical(unique(iv$column), "META_ID")
  expect_identical(unique(iv$detail), "This meta_id is not a Metadata row number. The rows are numbered 1 to 4.")
  sv <- one("CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META")
  expect_identical(sv$row, 2L); expect_identical(unique(sv$sheet), "People")
  expect_identical(unique(sv$detail), "This SURVEY_ID is not listed in the Vegetation metadata sheet.")
  # The line of the tab is the record\'s own detail.
  yfst <- list(norm_orig = list(D = sheets), paths = character(0))
  yf <- mebr:::.yf_payload(yfst, "D", pr = pr)
  f <- yf$findings
  expect_identical(f$text[f$code == "CROSSREF_PEOPLE_META_ID_INVALID"],
                   "This meta_id is not a Metadata row number. The rows are numbered 1 to 4.")
  expect_true(all(f$built[f$code %in% mebr:::.YFL_AS_RECORDED]))
  # The cards sit in the Metadata section while the People rows are on People.
  expect_identical(nrow(mebr:::.yf_card_findings(yf, "METADATA", "CROSSREF_PEOPLE_META_ID_INVALID", "META_ID", "Critical")), 1L)
  # The finding of the sheet keeps its record, and the workbook\'s Summary keeps one row per finding.
  expect_true(all(c("CROSSREF_PEOPLE_META_ID_INVALID", "CROSSREF_PEOPLE_LINKAGE_INCOMPLETE") %in%
                    pr$flag_code[is.na(pr$row)]))
  sm <- mebr:::.build_summary_df(pr)
  for (code in c("CROSSREF_RDI_MULTISENSOR_UNRESOLVED", "CROSSREF_PEOPLE_LINKAGE_INCOMPLETE",
                 "CROSSREF_PEOPLE_META_ID_INVALID", "CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META"))
    expect_identical(sum(sm[["Flag code"]] == code), 1L, info = code)
  # The species finding is one per column, each with its own text and its own rows.
  sp_rows <- sm[sm[["Flag code"]] == "CROSSREF_SPECIES_DATA_DECLARED_MISSING", ]
  expect_identical(nrow(sp_rows), 2L)
  expect_identical(sp_rows$Column[order(sp_rows$Column)], c("Species_composition", "Species_trait"))
  expect_identical(sp_rows[["Rows affected"]][match(c("Species_composition", "Species_trait"), sp_rows$Column)],
                   c("2", "1"))
  expect_match(sp_rows$Description[sp_rows$Column == "Species_trait"], "SPECIES_TRAIT", fixed = TRUE)
  expect_match(sp_rows$Description[sp_rows$Column == "Species_composition"], "SPECIES_COMPOSITION", fixed = TRUE)
  # The example of the identifier finding is still read from the finding's own text.
  ms_row <- sm[sm[["Flag code"]] == "CROSSREF_RDI_MULTISENSOR_UNRESOLVED", ]
  expect_identical(ms_row[["Rows affected"]], "2")
  expect_true(nzchar(ms_row[["Example value"]]))
  d <- sm[sm[["Flag code"]] == "CROSSREF_PEOPLE_META_ID_INVALID", ]
  expect_identical(d[["Rows affected"]], "1")                       # a count of rows, not "Sheet-level"
  expect_match(d$Description, "not valid references to a Metadata row", fixed = FALSE)   # the finding\'s own text
})

test_that("the rows are used only when the submitted sheet is the one the check read", {
  sheets <- cr_sheets()
  res <- mebr:::validate_crossref_batch(list(D = sheets), verbose = FALSE)$D
  part <- res$per_row
  loc <- function(orig) mebr:::.crossref_locate_finding_rows("D", part, res, orig)
  expect_gt(nrow(loc(sheets)), nrow(part))
  # Another number of rows: nothing is added.
  more <- sheets; more$People <- rbind(more$People, more$People[1, ]); more$Metadata <- rbind(more$Metadata, more$Metadata[1, ])
  expect_identical(nrow(loc(more)), nrow(part))
  # The rows found by their identifier need the same identifier on them.
  other <- sheets; other$Metadata$Raw_data_identifier <- c("Z", "Z", "B", "C")
  without <- loc(other)
  expect_false("CROSSREF_RDI_MULTISENSOR_UNRESOLVED" %in% without$flag_code[!is.na(without$row)])
  expect_true("CROSSREF_SPECIES_DATA_DECLARED_MISSING" %in% without$flag_code[!is.na(without$row)])
  expect_identical(nrow(mebr:::.crossref_locate_finding_rows("D", part, list(), sheets)), nrow(part))
  expect_identical(nrow(mebr:::.crossref_locate_finding_rows("D", part, res, NULL)), nrow(part))
})

# ---- the habitat pair --------------------------------------------------------------------------

test_that("a habitat type without its sub-type, or the reverse, is recorded on the empty cell", {
  df <- data.frame(HABITAT_TYPE = c("4", "4", NA, "1"), HABITAT_SUB_TYPE = c(NA, "2", "3", "1"),
                   stringsAsFactors = FALSE)
  expect_identical(mebr:::.habitat_pair_rows(df)$only_type, c(TRUE, FALSE, FALSE, FALSE))
  expect_identical(mebr:::.habitat_pair_rows(df)$only_sub, c(FALSE, FALSE, TRUE, FALSE))
  expect_null(mebr:::.habitat_pair_rows(df["HABITAT_TYPE"]))
  rules <- yfl_rules_rows()
  res <- mebr:::validate_schema(df, "Metadata", rules)
  expect_identical(res$habitat_pair$only_type, c(TRUE, FALSE, FALSE, FALSE))
  # The records, on the submitted sheet\'s own spelling of the column.
  sent <- stats::setNames(df, c("Habitat_type", "Habitat_sub_type"))
  pr <- mebr:::.schema_to_per_row("D", list(`D/Metadata` = res), list(Metadata = sent))
  h <- pr[pr$flag_code == "HABITAT_PAIR_INCOMPLETE", ]
  expect_identical(h$row, c(1L, 3L))
  expect_identical(h$column, c("Habitat_sub_type", "Habitat_type"))
  expect_identical(h$severity, c("MAJOR", "MAJOR"))
  expect_identical(h$detail, c("HABITAT_TYPE is filled in, but HABITAT_SUB_TYPE is empty.",
                               "HABITAT_SUB_TYPE is filled in, but HABITAT_TYPE is empty."))
  # A sheet submitted with another number of rows: none.
  expect_identical(nrow(mebr:::.schema_to_per_row("D", list(`D/Metadata` = res), list(Metadata = sent[1:2, ]))), 0L)
  expect_identical(nrow(mebr:::.schema_to_per_row("D", list(`D/Metadata` = res), NULL)), 0L)
})

# ---- the metadata dates -------------------------------------------------------------------------

date_sheets <- function(start_year = c(2018, 2020), end_year = c(2021, 2021)) {
  meta <- data.frame(Raw_data_identifier = c("R1", "R2"),
                     Start_date_year = start_year, Start_date_month = 1, Start_date_day = 1,
                     End_date_year = end_year, End_date_month = 12, End_date_day = 31,
                     stringsAsFactors = FALSE)
  ts <- data.frame(Raw_data_identifier = rep(c("R1", "R2"), each = 2), Year = 2020L,
                   Month = c(1L, 12L), Day = c(1L, 31L), Time = "12:00:00", T1 = 1:4,
                   stringsAsFactors = FALSE)
  list(Metadata = meta, `Raw time series data` = ts)
}

test_that("a date the sensor's measurements do not reach is recorded on its date columns, one sentence per date", {
  res <- mebr:::validate_metadata_date_span(date_sheets())
  pr <- res$per_row
  expect_identical(pr$row, c(1L, 2L))
  expect_identical(unique(pr$flag_code), "METADATA_DATE_TS_MISMATCH"); expect_identical(unique(pr$severity), "MAJOR")
  expect_identical(pr$sheet, c("Metadata", "Metadata"))
  expect_identical(pr$column[1], paste("Start_date_year, Start_date_month, Start_date_day,",
                                       "End_date_year, End_date_month, End_date_day"))
  expect_identical(pr$column[2], "End_date_year, End_date_month, End_date_day")
  expect_identical(pr$detail[1],
                   paste("The start date, 2018-01-01, is 730 days before the sensor's first measurement",
                         "(2020-01-01). The end date, 2021-12-31, is 365 days after the sensor's last",
                         "measurement (2020-12-31)."))
  expect_identical(pr$detail[2], "The end date, 2021-12-31, is 365 days after the sensor's last measurement (2020-12-31).")
  expect_identical(pr$rdi, c("R1", "R2"))
  # The finding keeps its text and sample list.
  expect_match(res$flags$description, "2 Metadata row(s) have a Start/End date", fixed = TRUE)
  # Nothing off: no records.
  expect_identical(nrow(mebr:::validate_metadata_date_span(date_sheets(c(2020, 2020), c(2020, 2020)))$per_row), 0L)
  # In the workbook: the Summary keeps one row for the finding, with its own
  # text and its count of rows.
  sl <- mebr:::merge_sh_into_sl(list(), list(D = res))
  sl <- mebr:::.sl_bridge_unrecorded_flags(sl)
  p <- mebr:::gather_per_row_issues("D", sl_results = sl, norm_orig = list(D = date_sheets()))
  expect_identical(sum(is.na(p$row) & p$flag_code == "METADATA_DATE_TS_MISMATCH"), 1L)   # the finding's own record, with no row, is kept
  sm <- mebr:::.build_summary_df(p)
  d <- sm[sm[["Flag code"]] == "METADATA_DATE_TS_MISMATCH", ]
  expect_identical(nrow(d), 1L)
  expect_identical(d[["Rows affected"]], "2")
  expect_match(d$Description, "outside the logger's recorded timeseries span", fixed = TRUE)
})

test_that("dates rebuilt from a full date, or filled from the measurements, are recorded with their lines", {
  ts <- data.frame(Raw_data_identifier = "R1", Year = 2020L, Month = 1L, Day = c(1L, 1L, 2L),
                   Time = "12:00:00", T1 = c(5.1, 5.1, 6.2), stringsAsFactors = FALSE)
  # Backfilled: START empty, taken from the first measurement.
  meta <- data.frame(Raw_data_identifier = "R1",
                     Start_date_year = NA_integer_, Start_date_month = NA_integer_, Start_date_day = NA_integer_,
                     End_date_year = 2020L, End_date_month = 1L, End_date_day = 2L, stringsAsFactors = FALSE)
  res <- suppressMessages(mebr:::recover_metadata_date_components(meta, ts))
  expect_identical(res$per_row$flag_code, "METADATA_DATE_BACKFILLED")
  expect_identical(res$per_row$severity, "ADJUSTED")
  expect_identical(res$per_row$row, 1L)
  expect_identical(res$per_row$column, "Start_date_year, Start_date_month, Start_date_day")
  expect_identical(res$per_row$detail, "This date was empty, so we filled it from the sensor's first measurement (2020-01-01).")
  meta2 <- meta; meta2[c("Start_date_year", "Start_date_month", "Start_date_day")] <- 2020L
  meta2[c("End_date_year", "End_date_month", "End_date_day")] <- NA_integer_
  res2 <- suppressMessages(mebr:::recover_metadata_date_components(meta2, ts))
  expect_identical(res2$per_row$detail, "This date was empty, so we filled it from the sensor's last measurement (2020-01-02).")
  # Recovered: the full date sits in the component cells (an Excel serial, 43831 is 2020-01-01).
  meta3 <- data.frame(Raw_data_identifier = "R1",
                      Start_date_year = 43831, Start_date_month = 43831, Start_date_day = 43831,
                      End_date_year = 2020L, End_date_month = 1L, End_date_day = 2L, stringsAsFactors = FALSE)
  res3 <- suppressMessages(mebr:::recover_metadata_date_components(meta3, ts))
  rec <- res3$per_row[res3$per_row$flag_code == "METADATA_DATE_RECOVERED", ]
  expect_identical(nrow(rec), 1L)
  expect_identical(rec$detail, paste("We changed 43831 to year 2020, month 1 and day 1. The cell held a full date",
                                     "(1 January 2020), so we split it into year, month and day."))
  expect_identical(rec$column, "Start_date_year, Start_date_month, Start_date_day")
  # The batch names the sheet as the file writes it.
  b <- suppressMessages(mebr:::recover_metadata_date_components_batch(list(D = list(`Site data` = meta, Series = ts))))
  expect_identical(unique(b$results$D$per_row$sheet), "Site data")
  # Nothing written: an empty frame the other results merge with.
  none <- suppressMessages(mebr:::recover_metadata_date_components(
    data.frame(Raw_data_identifier = "R1", Start_date_year = 2020L, Start_date_month = 1L, Start_date_day = 1L,
               End_date_year = 2020L, End_date_month = 1L, End_date_day = 2L), ts))
  expect_identical(nrow(none$per_row), 0L)
})

# The line of a recovered date names the cell that held the full date and writes the date
# out: the number once when all three cells hold it, the text when the cell held text, an
# English month name and no leading zero.
test_that("a recovered date names the cell that held the full date, once, and writes the date out", {
  ts <- data.frame(Raw_data_identifier = "R1", Year = 2020L, Month = 12L, Day = c(5L, 5L, 6L),
                   Time = "12:00:00", T1 = c(5.1, 5.1, 6.2), stringsAsFactors = FALSE)
  end <- list(End_date_year = 2020L, End_date_month = 12L, End_date_day = 6L)
  line <- function(y, m, d) {
    meta <- data.frame(Raw_data_identifier = "R1", Start_date_year = y, Start_date_month = m,
                       Start_date_day = d, end, stringsAsFactors = FALSE)
    res <- suppressMessages(mebr:::recover_metadata_date_components(meta, ts))
    expect_identical(res$status, "recovered")
    res$per_row$detail
  }
  tail5 <- "The cell held a full date (5 December 2020), so we split it into year, month and day."
  # All three cells hold the serial: named once.
  expect_identical(line(44170, 44170, 44170),
                   paste("We changed 44170 to year 2020, month 12 and day 5.", tail5))
  # Only the month cell holds it; the year and the day are plain integers: that cell is named.
  expect_identical(line(2020L, 44170, 5L), paste("We changed 44170 to year 2020, month 12 and day 5.", tail5))
  # The day cell holds it.
  expect_identical(line(2020L, 12L, 44170), paste("We changed 44170 to year 2020, month 12 and day 5.", tail5))
  # Text: the text is X.
  expect_identical(line("2020-12-05", "2020-12-05", "2020-12-05"),
                   paste("We changed 2020-12-05 to year 2020, month 12 and day 5.", tail5))
  # Two spellings of the date in one row: each is named once.
  expect_identical(line(44170, "2020-12-05", 5L),
                   paste("We changed 44170 and 2020-12-05 to year 2020, month 12 and day 5.", tail5))
  # Every month is spelled in English whatever the session's locale, and the day has no leading zero.
  ts2 <- ts; ts2$Month <- 1L; ts2$Day <- c(3L, 3L, 4L)
  meta <- data.frame(Raw_data_identifier = "R1", Start_date_year = 43833, Start_date_month = 43833,
                     Start_date_day = 43833, End_date_year = 2020L, End_date_month = 1L, End_date_day = 4L,
                     stringsAsFactors = FALSE)
  res <- suppressMessages(mebr:::recover_metadata_date_components(meta, ts2))
  expect_identical(res$per_row$detail,
                   paste("We changed 43833 to year 2020, month 1 and day 3. The cell held a full date",
                         "(3 January 2020), so we split it into year, month and day."))
})

test_that("the date order finding points at the six date columns", {
  meta <- data.frame(Raw_data_identifier = "D1", Start_date_year = 2021L, Start_date_month = 5L, Start_date_day = 2L,
                     End_date_year = 2021L, End_date_month = 4L, End_date_day = 30L, stringsAsFactors = FALSE)
  res <- mebr:::validate_date_order(list(Metadata = meta))
  expect_identical(res$per_row$column, paste("Start_date_year, Start_date_month, Start_date_day,",
                                             "End_date_year, End_date_month, End_date_day"))
  # The card keeps its column; the cells are found and outlined, and the card finds the record.
  expect_identical(res$flags$column, "START_DATE / END_DATE")
  expect_identical(mebr:::.yf_record_cols(names(meta), res$per_row$column), 2:7)
  pr <- data.frame(identifier = "DS", res$per_row[c("sheet", "row", "column", "flag_code", "severity", "detail")],
                   stringsAsFactors = FALSE)
  yf <- mebr:::.yf_payload(list(norm_orig = list(DS = list(Metadata = meta)), paths = character(0)), "DS", pr = pr)
  expect_setequal(yf$sheets$Metadata$cells$col, 2:7)
  expect_identical(nrow(mebr:::.yf_card_findings(yf, "METADATA", "DATE_ORDER_INVALID", "START_DATE / END_DATE", "Major")), 1L)
})

# ---- the owner links ---------------------------------------------------------------------------------

test_that("an owner link filled in or read another way is recorded on every row it touched", {
  meta <- data.frame(META_ID = 1:3, Raw_data_identifier = c("R1", "R2", "R3"), Logger_code = c("L1", "L2", "L3"),
                     stringsAsFactors = FALSE)
  # Autofilled: the column was empty on both rows.
  ppl <- data.frame(Name = c("A", "B"), META_ID = NA_character_, stringsAsFactors = FALSE)
  af <- suppressMessages(mebr:::owner_linkage_autofill_batch(list(D = list(Metadata = meta, People = ppl))))
  pr <- af$results$D$per_row
  expect_identical(pr$row, 1:2)
  expect_identical(unique(pr$sheet), "People"); expect_identical(unique(pr$column), "META_ID")
  expect_identical(unique(pr$flag_code), "PEOPLE_LINKAGE_AUTOFILLED"); expect_identical(unique(pr$severity), "ADJUSTED")
  expect_identical(unique(pr$detail), "This was empty, so we wrote 1-3, which links all the data to all the authors.")
  # The SURVEY_ID form links the vegetation surveys, not the data, the META_ID form stays.
  ppl_s <- data.frame(Name = c("A", "B"), META_ID = NA_character_, SURVEY_ID = NA_character_, stringsAsFactors = FALSE)
  veg <- data.frame(SURVEY_ID = c("1", "2"), stringsAsFactors = FALSE)
  afs <- suppressMessages(mebr:::owner_linkage_autofill_batch(
    list(D = list(Metadata = meta, People = ppl_s, `Vegetation metadata` = veg))))$results$D$per_row
  expect_identical(afs$column, c("META_ID", "META_ID", "SURVEY_ID", "SURVEY_ID"))
  expect_identical(afs$detail, c(rep("This was empty, so we wrote 1-3, which links all the data to all the authors.", 2L),
                                 rep("This was empty, so we wrote 1-2, which links all the surveys to all the authors.", 2L)))
  # Recovered: each method has its line, the last rewrite of a row stands. The line names
  # the cell as sent and the value written (the five cases are pinned in the next test).
  recover <- function(cells) suppressMessages(mebr:::owner_linkage_recover_batch(
    list(D = list(Metadata = meta, People = data.frame(Name = c("A", "B"), META_ID = cells, stringsAsFactors = FALSE)))))$results$D$per_row
  kw <- recover(c("all", "1-3"))
  expect_identical(kw$row, 1L)
  expect_identical(kw$detail, "We changed 'all' to 1-3, because it means every row.")
  ak <- recover(c("L1; L2; L3", "1-3"))
  expect_identical(ak$detail, paste("We changed L1; L2; L3 to 1-3. It listed logger or time series identifiers",
                                    "instead of row numbers."))
  sh <- recover(c("1-2", "1-2"))
  expect_identical(sh$row, 1:2)
  expect_identical(unique(sh$detail), paste("We changed 1-2 to 1-3. Every author listed the same value, so all rows",
                                            "go to all of them."))
  expect_identical(unique(sh$flag_code), "PEOPLE_LINKAGE_RECOVERED")
  # Excel changed "1-3" into a date: 3 January is the serial 44929 (day 3, month 1).
  ex <- recover(c("44929", "1-3"))
  expect_identical(ex$detail, paste("We changed 44929 to 1-3. Excel stores a date or time as a number like this,",
                                    "which usually means Excel changed a range you typed."))
  # They merge with the other checks\' results (the 7-column shape).
  m <- mebr:::merge_sh_into_sl(af$results, list(D = list(flags = af$results$D$flags[0, ], per_row = sh)))
  expect_identical(nrow(m$D$per_row), 4L)
})

# The lines of a rewritten owner link say what the cell was and what it was
# written as. This prevents a line that gives only the value written (e.g., "We
# read this as 1-4."), which the submitter cannot connect to the cell it is
# about, e.g., 44930.
test_that("a rewritten owner link says 'We changed X to Y' with X the cell as sent, in the five cases", {
  # Four Metadata rows, so the range is 1-4; the serial 44930 is 4 January (day 4, month 1).
  meta <- data.frame(META_ID = 1:4, Raw_data_identifier = paste0("R", 1:4), Logger_code = paste0("T", 1:4),
                     stringsAsFactors = FALSE)
  meta6 <- data.frame(META_ID = 1:6, Raw_data_identifier = paste0("R", 1:6), Logger_code = paste0("T", 1:6),
                      stringsAsFactors = FALSE)
  recover <- function(cells, md = meta) {
    ppl <- data.frame(Name = paste0("P", seq_along(cells)), META_ID = cells, stringsAsFactors = FALSE)
    suppressMessages(mebr:::owner_linkage_recover_batch(list(D = list(Metadata = md, People = ppl))))$results$D$per_row
  }
  num_tail <- "Excel stores a date or time as a number like this, which usually means Excel changed a range you typed."
  txt_tail <- "It looked like a date or time, which usually means Excel changed a range you typed."
  # Excel, the cell is a number: a whole number and one with a fraction, as text ...
  ex <- recover(c("44930", "44930.5"))
  expect_identical(ex$detail, c(paste("We changed 44930 to 1-4.", num_tail), paste("We changed 44930.5 to 1-4.", num_tail)))
  # ... and as a numeric column, as the Your file tab shows it.
  ppl_num <- data.frame(Name = c("P1", "P2"), META_ID = c(44930, 44930.5), stringsAsFactors = FALSE)
  exn <- suppressMessages(mebr:::owner_linkage_recover_batch(
    list(D = list(Metadata = meta, People = ppl_num))))$results$D$per_row
  expect_identical(exn$detail, ex$detail)
  # Excel, the cell is text (the cell is trimmed, its spelling is kept).
  et <- recover(c("4-Jan", " 4-jan ", "1-4"))
  expect_identical(et$row, 1:2)
  expect_identical(et$detail, c(paste("We changed 4-Jan to 1-4.", txt_tail), paste("We changed 4-jan to 1-4.", txt_tail)))
  # The keyword: the word as sent, in single quotes.
  kw <- recover(c("all", " All ", "1-4"))
  expect_identical(kw$detail, c("We changed 'all' to 1-4, because it means every row.",
                                "We changed 'All' to 1-4, because it means every row."))
  # Logger or time series identifiers: the cell as it is.
  ak <- recover(c("T1, T2, T3, T4", "1-4"))
  expect_identical(ak$row, 1L)
  expect_identical(ak$detail, paste("We changed T1, T2, T3, T4 to 1-4. It listed logger or time series identifiers",
                                    "instead of row numbers."))
  # Every author listed the same value.
  sh_tail <- "Every author listed the same value, so all rows go to all of them."
  sh <- recover(c("1", "1"))
  expect_identical(sh$row, 1:2)
  expect_identical(sh$detail, rep(paste("We changed 1 to 1-4.", sh_tail), 2L))
  # The last rewrite of a row stands, and X is still the cell as sent: two authors who
  # both wrote T1, T2 had it read as 1-2 first, then every row went to both of them.
  sh2 <- recover(c("T1, T2", "T1, T2"))
  expect_identical(sh2$detail, rep(paste("We changed T1, T2 to 1-4.", sh_tail), 2L))
  # A cell that could not be read, written by every author: shared as well.
  sh3 <- recover(c("44930", "44930"), meta6)
  expect_identical(sh3$detail, rep(paste("We changed 44930 to 1-6.", sh_tail), 2L))
  # No line of the earlier wording is left, and none holds an em dash or an en dash.
  all <- c(ex$detail, et$detail, kw$detail, ak$detail, sh$detail, sh2$detail, sh3$detail)
  expect_false(any(grepl("We read this as", all, fixed = TRUE)))
  expect_false(any(grepl(paste0("[", intToUtf8(c(0x2014, 0x2013)), "]"), all)))
})

test_that("the new owner link lines reach the Your file tab and the review workbook, and no log or message", {
  tenv <- mebr:::.transform_env; old <- tenv$records; tenv$records <- list()
  withr::defer(tenv$records <- old)
  meta <- data.frame(META_ID = 1:4, Raw_data_identifier = paste0("R", 1:4), stringsAsFactors = FALSE)
  sent <- data.frame(Name = c("P1", "P2", "P3"), META_ID = c("all", "44930", "1-4"), stringsAsFactors = FALSE)
  msgs <- testthat::capture_messages(
    res <- mebr:::owner_linkage_recover_batch(list(D = list(Metadata = meta, People = sent))))
  pr <- res$results$D$per_row
  expect_identical(pr$detail, c("We changed 'all' to 1-4, because it means every row.",
                                paste("We changed 44930 to 1-4. Excel stores a date or time as a number like this,",
                                      "which usually means Excel changed a range you typed.")))
  # The console says how many cells and which methods, never a value of the sheet.
  expect_false(any(grepl("We changed|44930|'all'", msgs)))
  # The transformation log keeps the notes it had (the cell and the value written are its
  # own columns), and not the new line.
  notes <- vapply(tenv$records$D, function(r) r$note, "")
  expect_length(notes, 2L)
  expect_false(any(grepl("We changed", notes, fixed = TRUE)))
  expect_true(all(grepl("^The meta_id '", notes)))
  # The Your file tab: the line under the finding, next to the cell as sent.
  prs <- data.frame(identifier = "D", pr, stringsAsFactors = FALSE)
  yf <- mebr:::.yf_payload(list(norm_orig = list(D = list(People = sent)), paths = character(0)), "D", pr = prs)
  f <- yf$findings
  expect_identical(f$text, pr$detail)
  expect_true(all(f$built))
  expect_identical(yf$sheets$People$data$META_ID[f$row], c("all", "44930"))
  # The review workbook: the row's _FLAGS_ cell, and the Summary's Example value (the word
  # in single quotes is the sent value of the keyword rows; the other line has no quote).
  aug <- mebr:::.augment_sheet_with_flags(sent, "People", pr)
  expect_identical(aug[["_FLAGS_"]],
                   c(paste("PEOPLE_LINKAGE_RECOVERED [META_ID]:", pr$detail[1]),
                     paste("PEOPLE_LINKAGE_RECOVERED [META_ID]:", pr$detail[2]), ""))
  sm <- mebr:::.build_summary_df(pr)
  expect_identical(sm[["Example value"]], "all")
})

# ---- the coordinate and country code corrections --------------------------------------------------------

test_that("the rows of the automatic corrections are worked out from the sheets as submitted and as left", {
  skip_on_cran()
  tenv <- mebr:::.transform_env; old <- tenv$records; tenv$records <- list()
  withr::defer(tenv$records <- old)
  sent <- data.frame(meta_id = 1:4, Raw_data_identifier = paste0("R", 1:4),
                     Latitude = c("51.18", "51.2", "5118", "51.3"), Longitude = c("4.42", "-355.58", "4.4", "4.5"),
                     Country_code = c("BEL", "BE", "BE", "be"), stringsAsFactors = FALSE)
  now <- suppressMessages(mebr:::normalise_country_code_batch(list(D = list(Metadata = sent))))
  now <- suppressMessages(mebr:::normalise_longitude_batch(now))
  now <- suppressMessages(mebr:::repair_coordinate_decimals_batch(now))
  res <- mebr:::.geo_adjusted_results(list(D = list(Metadata = sent)), now)
  pr <- res$D$per_row
  expect_true(all(pr$sheet == "Metadata" & pr$severity == "ADJUSTED"))
  cc <- pr[pr$flag_code == "GEO_COUNTRY_CODE_ADJUSTED", ]
  expect_identical(cc$row, 1L); expect_identical(cc$column, "Country_code")
  expect_identical(cc$detail, "We changed BEL to BE.")
  lon <- pr[pr$flag_code == "GEO_LONGITUDE_ADJUSTED", ]
  expect_identical(lon$row, 2L); expect_identical(lon$column, "Longitude")
  expect_identical(lon$detail, paste("We changed -355.58 to 4.42. It is the same longitude written within -180",
                                     "to 180, and it matches the country in COUNTRY_CODE."))
  dec <- pr[pr$flag_code == "GEO_DECIMAL_ADJUSTED", ]
  expect_identical(dec$row, 3L); expect_identical(dec$column, "Latitude")
  expect_identical(dec$detail, paste("We changed 5118 to 51.18. The decimal point looked misplaced, and 51.18",
                                     "falls inside the country in COUNTRY_CODE."))
  expect_identical(pr$rdi[pr$flag_code == "GEO_DECIMAL_ADJUSTED"], "R3")
  expect_identical(names(pr), c("sheet", "row", "column", "flag_code", "severity", "detail", "rdi"))
  # A dataset with no correction is not in the result.
  tenv$records <- list()
  expect_length(mebr:::.geo_adjusted_results(list(D = list(Metadata = sent)), list(D = list(Metadata = sent))), 0L)
  # The swap the submitter confirmed: the rows that fit their country only when swapped.
  swapped <- data.frame(Latitude = c("4.4", "4.5", "4.6"), Longitude = c("51.2", "51.1", "51.3"),
                        Country_code = "BE", stringsAsFactors = FALSE)
  after <- suppressMessages(mebr:::apply_geo_swap_batch(list(D = list(Metadata = swapped))))
  sw <- mebr:::.geo_adjusted_results(list(D = list(Metadata = swapped)), after)$D$per_row
  expect_identical(sw$row, 1:3)
  expect_identical(unique(sw$flag_code), "GEO_SWAP_ADJUSTED")
  expect_identical(unique(sw$column), "Latitude, Longitude")
  # Each row names its two numbers as sent, latitude then longitude, and the same two the other way round.
  expect_identical(sw$detail,
                   sprintf("We changed (%s, %s) to (%s, %s). We swapped LATITUDE and LONGITUDE, as you confirmed.",
                           c("4.4", "4.5", "4.6"), c("51.2", "51.1", "51.3"),
                           c("51.2", "51.1", "51.3"), c("4.4", "4.5", "4.6")))
  expect_identical(sw$detail[1], "We changed (4.4, 51.2) to (51.2, 4.4). We swapped LATITUDE and LONGITUDE, as you confirmed.")
})

# The repair of a coordinate also flips signs (the sign-flipped candidates of
# repair_coordinate_decimals()), so the line follows what changed. This prevents
# a line that calls a sign change, e.g., -4.42 to 4.42 in Belgium, a misplaced
# decimal point.
test_that("the line of a repaired coordinate follows what the repair changed", {
  tail_ <- function(y) sprintf("and %s falls inside the country in COUNTRY_CODE.", y)
  f <- mebr:::.geo_decimal_line
  # The five kinds, from the number as sent and as written.
  expect_identical(f("5118", 5118, 51.18, "51.18"),
                   paste("We changed 5118 to 51.18. The decimal point looked misplaced,", tail_("51.18")))
  expect_identical(f("-4.42", -4.42, 4.42, "4.42"),
                   paste("We changed -4.42 to 4.42. The minus sign looked wrong,", tail_("4.42")))
  expect_identical(f("4.42", 4.42, -4.42, "-4.42"),
                   paste("We changed 4.42 to -4.42. A minus sign looked missing,", tail_("-4.42")))
  expect_identical(f("41234567", 41234567, -41.234567, "-41.234567"),
                   paste("We changed 41234567 to -41.234567. The decimal point looked misplaced and a minus sign",
                         "looked missing,", tail_("-41.234567")))
  # The decimal point moved and the minus sign taken away.
  expect_identical(f("-5118", -5118, 51.18, "51.18"),
                   paste("We changed -5118 to 51.18. The decimal point looked misplaced and the minus sign",
                         "looked wrong,", tail_("51.18")))
  # A sign is told by the sign of the numbers, not by the text: no sign on either side is the decimal point.
  expect_identical(f("0", 0, 0.5, "0.5"), paste("We changed 0 to 0.5. The decimal point looked misplaced,", tail_("0.5")))

  skip_on_cran()
  tenv <- mebr:::.transform_env; old <- tenv$records; tenv$records <- list()
  withr::defer(tenv$records <- old)
  rows <- function(sent) {
    tenv$records <- list()
    now <- suppressMessages(mebr:::normalise_country_code_batch(list(D = list(Metadata = sent))))
    now <- suppressMessages(mebr:::repair_coordinate_decimals_batch(now))
    mebr:::.geo_adjusted_results(list(D = list(Metadata = sent)), now)$D$per_row
  }
  # Belgium: the latitude's decimal point, the longitude's minus sign taken away, and a latitude
  # with a minus sign and no decimal point (both taken away).
  be <- data.frame(meta_id = 1:5, Raw_data_identifier = paste0("R", 1:5),
                   Latitude = c("51.18", "51.2", "5118", "-5118", "51.3"),
                   Longitude = c("4.42", "4.4", "-4.42", "4.42", "4.5"), Country_code = "BE",
                   stringsAsFactors = FALSE)
  pr <- rows(be)
  expect_identical(paste(pr$row, pr$column), c("3 Latitude", "3 Longitude", "4 Latitude"))
  expect_identical(pr$detail, c(
    paste("We changed 5118 to 51.18. The decimal point looked misplaced,", tail_("51.18")),
    paste("We changed -4.42 to 4.42. The minus sign looked wrong,", tail_("4.42")),
    paste("We changed -5118 to 51.18. The decimal point looked misplaced and the minus sign looked wrong,",
          tail_("51.18"))))
  # Argentina: the decimal point and a minus sign put in; a minus sign put in alone.
  ar <- data.frame(meta_id = 1:5, Raw_data_identifier = paste0("R", 1:5),
                   Latitude = c("-49.70", "-49.71", "-49.72", "4973", "41234567"),
                   Longitude = c("-72.40", "-72.41", "-72.42", "72.43", "70487222"), Country_code = "AR",
                   stringsAsFactors = FALSE)
  pa <- rows(ar)
  expect_identical(paste(pa$row, pa$column), c("4 Latitude", "4 Longitude", "5 Latitude", "5 Longitude"))
  expect_identical(pa$detail[2], paste("We changed 72.43 to -72.43. A minus sign looked missing,", tail_("-72.43")))
  expect_identical(pa$detail[3], paste("We changed 41234567 to -41.234567. The decimal point looked misplaced and a",
                                       "minus sign looked missing,", tail_("-41.234567")))
})

test_that("the country test of the swap names the rows that fit their country only when swapped", {
  skip_on_cran()
  df <- data.frame(Latitude = c(4.4, 4.5, 50.8), Longitude = c(51.2, 51.1, 4.3), Country_code = "BE",
                   stringsAsFactors = FALSE)
  sw <- mebr:::check_latlon_swap(df, "Latitude", "Longitude", "Country_code")
  expect_identical(sw$status, "flag")
  expect_identical(sw$issues$polygon_test$rows, 1:2)
  expect_identical(sw$issues$polygon_test$declared, c("BE", "BE"))
  g <- structure(list(latlon_swap = sw, country_match = list(status = "pass", cc_to_name = c(BE = "Belgium"))),
                 data_sheet = "Metadata", loc_cols = c(lat = "Latitude", lon = "Longitude", cc = "Country_code"))
  pr <- mebr:::.geo_to_per_row("DS", g)
  s <- pr[pr$flag_code == "GEO_LATLON_SWAP", ]
  expect_identical(s$row, 1:2)
  expect_identical(unique(s$column), "Latitude, Longitude, Country_code")
  expect_identical(unique(s$severity), "MAJOR")
  expect_identical(unique(s$detail), paste("This site is inside Belgium (BE), the country in COUNTRY_CODE, only when",
                                           "LATITUDE and LONGITUDE are swapped."))
  # The simple rule still has the check\'s own text.
  df2 <- data.frame(Latitude = c(95.5, 10), Longitude = c(4, 5), Country_code = "BE", stringsAsFactors = FALSE)
  s2 <- mebr:::.geo_to_per_row("DS", structure(list(latlon_swap = mebr:::check_latlon_swap(df2, "Latitude", "Longitude", "Country_code")),
                                               data_sheet = "Metadata", loc_cols = c(lat = "Latitude", lon = "Longitude", cc = NA)))
  expect_identical(s2$row, 1L)
  expect_match(s2$detail, "Latitude values exceed", fixed = TRUE)
})

# ---- the repeated identifier: its columns, and what "This finding" shows -----------------------------------------

test_that("a repeated identifier names its identifier column and its Sensor_code, and the columns its rows differ in", {
  meta <- data.frame(meta_id = 1:4, Site_id = c("S1", "S2", "S3", "S3"), Elevation = c("10", "20", "30", "30"),
                     Raw_data_identifier = c("A", "A", "B", "C"), Sensor_code = c("T1", "T1", "T1", "T1"),
                     Start_date_year = 2020L, Start_date_month = 1L, Start_date_day = 1L,
                     End_date_year = 2020L, End_date_month = 6L, End_date_day = 1L, stringsAsFactors = FALSE)
  ts <- do.call(rbind, lapply(c("A", "B", "C"), function(i) data.frame(
    Raw_data_identifier = i, Year = 2020L, Month = 2L, Day = 1:3, Time = "12:00:00", clim_ts_values = 1:3,
    stringsAsFactors = FALSE)))
  sheets <- list(Metadata = meta, `Raw time series data` = ts)
  res <- mebr:::validate_crossref_batch(list(D = sheets), verbose = FALSE)$D
  expect_length(res$dup_cases, 1L)
  cs <- res$dup_cases[[1]]
  expect_identical(cs$rows, 1:2); expect_identical(cs$group, "same_dates")
  expect_setequal(cs$differ, c("Site_id", "Elevation"))
  pr <- mebr:::gather_per_row_issues("D", crossref_results = list(D = res), norm_orig = list(D = sheets))
  dk <- recs(pr, "CROSSREF_DUPLICATE_KEY")
  expect_identical(dk$row, 1:2)
  expect_identical(unique(dk$column), "Raw_data_identifier, Sensor_code")
  # Without a Sensor_code column: the identifier alone.
  meta2 <- meta[setdiff(names(meta), "Sensor_code")]
  res2 <- mebr:::validate_crossref_batch(list(D = list(Metadata = meta2, `Raw time series data` = ts)), verbose = FALSE)$D
  pr2 <- mebr:::gather_per_row_issues("D", crossref_results = list(D = res2),
                                      norm_orig = list(D = list(Metadata = meta2, `Raw time series data` = ts)))
  expect_identical(unique(recs(pr2, "CROSSREF_DUPLICATE_KEY")$column), "Raw_data_identifier")
  # In the tab: the cells of the key are outlined, the line counts the rows, and "This finding"
  # shows the identifying columns plus the ones where the rows differ.
  st <- list(norm_orig = list(D = sheets), crossref_results = list(D = res), paths = character(0))
  yf <- mebr:::.yf_payload(st, "D", pr = pr)
  f <- yf$findings[yf$findings$code == "CROSSREF_DUPLICATE_KEY", ]
  expect_identical(f$text, rep(paste("This Raw_data_identifier is on 2 Metadata rows, so we cannot tell which row",
                                     "its measurements belong to. The dates are the same, but other columns differ."), 2L))
  nm <- names(meta)
  ce <- yf$sheets$Metadata$cells
  expect_setequal(ce$col, match(c("Raw_data_identifier", "Sensor_code"), nm))
  key <- mebr:::.yf_key("METADATA", "CROSSREF_DUPLICATE_KEY", "", "Critical")
  ctx <- mebr:::.yf_make_ctx(yf, key)
  v <- mebr:::.yf_view(yf, "Metadata", ctx, "this")
  # meta_id (the first column) and Raw_data_identifier lead; the key columns and the two that differ follow.
  expect_setequal(v$cols, match(c("meta_id", "Raw_data_identifier", "Sensor_code", "Site_id", "Elevation"), nm))
  expect_identical(v$cols[1:v$fixed], match(c("meta_id", "Raw_data_identifier"), nm))
  # When the cases are not known, every column.
  yf2 <- mebr:::.yf_payload(list(norm_orig = list(D = sheets), paths = character(0)), "D", pr = pr)
  expect_true(all(yf2$findings$show_all[yf2$findings$code == "CROSSREF_DUPLICATE_KEY"]))
  v2 <- mebr:::.yf_view(yf2, "Metadata", mebr:::.yf_make_ctx(yf2, key), "this")
  expect_identical(sort(v2$cols), seq_along(nm))
})

# ---- the card in the panel, the licence question ---------------------------------------------------------------

test_that("the card folded out in the panel has its Allowed values open; the Findings tab\'s stays closed", {
  html <- function(open) as.character(mebr:::.flag_row("METADATA", "UNIT", "Critical", "SCHEMA_LEVELS_VIOLATION",
                                                       fix_open = open))
  det <- function(h) regmatches(h, regexpr("<details class=\"fixx\"[^>]*>\\s*<summary>Allowed values", h))
  expect_match(det(html(TRUE)), "<details class=\"fixx\" open>", fixed = TRUE)
  expect_false(grepl(" open", det(html(FALSE)), fixed = TRUE))
  # How to fix is open in the same card.
  expect_match(html(TRUE), "<details class=\"fixx\" open>\\s*<summary>How to fix", perl = TRUE)
})

test_that("the licence question links to the data sharing agreement while its address is set", {
  d <- list(value = "MIT", blank = FALSE, n_rows = 2L, key = "MIT", suggestion = "CC-BY", overview = NULL)
  card <- function() as.character(mebr:::.app_verify_card_licence(d, 1L))
  sentence <- "The three licences are set out in the "
  # Empty (the default): the sentence is not shown at all.
  withr::local_options(mebr.data_sharing_agreement_url = NULL)
  expect_identical(mebr:::.mdb_agreement_url(), "")
  expect_null(mebr:::.app_licence_agreement_note())
  expect_false(grepl("data sharing agreement", card(), fixed = TRUE))
  # Filled: the sentence, with the agreement\'s name as the link, after the question.
  withr::local_options(mebr.data_sharing_agreement_url = "https://example.org/mdb-agreement")
  expect_identical(mebr:::.mdb_agreement_url(), "https://example.org/mdb-agreement")
  html <- card()
  expect_match(html, paste0(sentence, "<a href=\"https://example.org/mdb-agreement\" target=\"_blank\" ",
                            "rel=\"noopener noreferrer\">MDB data sharing agreement</a>."), fixed = TRUE)
  expect_true(regexpr("Choose the one that fits your data", html, fixed = TRUE) <
                regexpr(sentence, html, fixed = TRUE))
  # For a file with no licence too.
  d$blank <- TRUE
  expect_match(card(), "MDB data sharing agreement</a>.", fixed = TRUE)
  # Only an http or https address counts; anything else reads as empty.
  for (bad in c("", "  ", "javascript:alert(1)", "example.org/agreement", "https://exa mple.org", NA, 5)) {
    withr::local_options(mebr.data_sharing_agreement_url = bad)
    expect_identical(mebr:::.mdb_agreement_url(), "", info = format(bad))
    expect_null(mebr:::.app_licence_agreement_note())
  }
})

test_that("the licence card no longer names the nearest of the three, and the detection keeps the suggestion", {
  md <- data.frame(Licence = c("CC-BY-NC", "CC-BY-NC"), Raw_data_identifier = c("a", "b"), stringsAsFactors = FALSE)
  res <- mebr:::validate_licence(md)
  expect_match(res$flags$description, "Your file gives the licence 'CC-BY-NC' on 2 rows. MDB accepts CC-BY, CC0 or C.",
               fixed = TRUE)
  expect_false(grepl("nearest", res$flags$description, fixed = TRUE))
  expect_identical(res$detections[[1]]$suggestion, "C")           # the Review tab still marks it
  # The question on the Review tab still marks the suggested licence.
  card <- as.character(mebr:::.app_verify_card_licence(res$detections[[1]], 1L))
  expect_match(card, "suggested, the nearest to what your file gives", fixed = TRUE)
})

# ---- the whole run ------------------------------------------------------------------------------------------------

test_that("a real check records the date, the correction and the repeated-identifier rows and shows their lines", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  dir <- withr::local_tempdir(); out <- withr::local_tempdir()
  wb <- openxlsx::loadWorkbook(fx)
  hdr <- names(openxlsx::read.xlsx(wb, "Metadata", rows = 1:2))
  put <- function(col, v) openxlsx::writeData(wb, "Metadata", v, startCol = which(hdr == col), startRow = 2L,
                                              colNames = FALSE)
  put("Longitude", -355.58)                              # wrapped
  put("Country_code", "BEL")                             # written as BE
  put("Start_date_year", 2030)                           # after the data, and after the end date
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  id <- names(st$verdicts)[1]
  yf <- mebr:::.yf_payload(st, id)
  f <- yf$findings
  one <- function(code) f$text[f$code == code]
  expect_identical(one("GEO_LONGITUDE_ADJUSTED"),
                   paste("We changed -355.58 to 4.42. It is the same longitude written within -180 to 180, and it",
                         "matches the country in COUNTRY_CODE."))
  expect_identical(one("GEO_COUNTRY_CODE_ADJUSTED"), "We changed BEL to BE.")
  expect_match(one("METADATA_DATE_TS_MISMATCH"), "^The start date, 2030-.+ days after the sensor's last measurement \\(.+\\)\\.$")
  expect_true(all(f$built[f$code %in% c("GEO_LONGITUDE_ADJUSTED", "GEO_COUNTRY_CODE_ADJUSTED", "METADATA_DATE_TS_MISMATCH")]))
  # The cards find these rows.
  fl <- utils::read.csv(list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)[1],
                        stringsAsFactors = FALSE)
  for (code in c("GEO_LONGITUDE_ADJUSTED", "GEO_COUNTRY_CODE_ADJUSTED", "METADATA_DATE_TS_MISMATCH")) {
    i <- which(fl$flag_code == code)[1]
    expect_false(is.na(i), info = code)
    expect_gt(nrow(mebr:::.yf_card_findings(yf, fl$sheet[i], code, fl$column[i], fl$severity[i])), 0L)
  }
})

# ---- the values read as another word: every row, not the first five the card lists ---------------------------

# Every row rewritten through the alias table, the licence forms or the species
# answers (e.g., 'Not yet' read as YES) is marked with SCHEMA_ALIAS_ADJUSTED,
# with a line like "We changed 'RH' to RELATIVE_HUMIDITY." (the word as sent in
# single quotes, the template's value bare). This prevents a finding whose card
# counts rows but marks none. A reason the card gives stays on the card.
test_that("the rows read as another word are worked out from the sheets as sent and as left", {
  tenv <- mebr:::.transform_env; old <- tenv$records; tenv$records <- list()
  withr::defer(tenv$records <- old)
  rules <- yfl_rules_rows()
  # Seven rows of 'RH' (the log keeps five), a case-only rewrite (standardised, not Adjusted),
  # a value already in the template's form, and an empty cell.
  sent <- data.frame(Raw_data_identifier = paste0("R", 1:10),
                     Microclimate_measurement = c(rep("RH", 7), "temperature", "TEMPERATURE", NA),
                     stringsAsFactors = FALSE)
  now <- sent
  now$Microclimate_measurement <- suppressMessages(
    mebr:::canonicalise_levels(sent, "Metadata", rules, "D"))$Microclimate_measurement
  expect_identical(now$Microclimate_measurement[1], "RELATIVE_HUMIDITY")
  res <- mebr:::.alias_adjusted_results(list(D = list(Metadata = sent)), list(D = list(Metadata = now)))
  pr <- res$D$per_row
  expect_identical(pr$row, 1:7)
  expect_identical(unique(pr$sheet), "Metadata"); expect_identical(unique(pr$column), "Microclimate_measurement")
  expect_identical(unique(pr$flag_code), "SCHEMA_ALIAS_ADJUSTED"); expect_identical(unique(pr$severity), "ADJUSTED")
  expect_identical(unique(pr$detail), "We changed 'RH' to RELATIVE_HUMIDITY.")
  expect_identical(pr$rdi, paste0("R", 1:7))
  expect_identical(names(pr), c("sheet", "row", "column", "flag_code", "severity", "detail", "rdi"))
  expect_length(res$D$flags$flag, 0L)                            # the finding reaches the report from the log
  # The card and the rows read the same records.
  expect_true("SCHEMA_ALIAS_ADJUSTED" %in% mebr:::.YFL_AS_RECORDED)
  # Nothing rewritten, nothing marked; and no records in the log, no result.
  expect_length(mebr:::.alias_adjusted_results(list(D = list(Metadata = sent)), list(D = list(Metadata = sent))), 0L)
  tenv$records <- list()
  expect_length(mebr:::.alias_adjusted_results(list(D = list(Metadata = sent)), list(D = list(Metadata = now))), 0L)
})

test_that("a real check marks every row read as another word and leaves the card as it was", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  md <- as.data.frame(readxl::read_excel(fx, sheet = "Metadata", col_types = "text", .name_repair = "minimal"),
                      check.names = FALSE)
  w <- md[rep(1, 8), , drop = FALSE]; rownames(w) <- NULL
  w$meta_id <- as.character(1:8)
  w$Sensor_shielding[1:7] <- "Shield"                      # the alias table: 7 rows (the card lists 5)
  w$Licence[c(2, 5)] <- "CC-BY 4.0"                         # a licence form: 2 rows
  w$Species_composition[c(3, 8)] <- "Not yet"               # a species promise: 2 rows, with a reason on the card
  texty <- c("Experimental_manipulation", "Licence", "Sensor_shielding_type", "Unit", "Logger_brand",
             "Logger_type", "Timezone", "Time_difference", "Country_code", "Raw_data_identifier",
             "Logger_code", "Site_id", "Experiment_name", "Logger_serial_number",
             "Microclimate_measurement", "Sensor_code", "Sensor_shielding", "Species_composition",
             "Species_trait", "Experiment_insitu", "Experiment_climate", "Experiment_citizens")
  for (n in setdiff(names(w), texty)) {
    v <- suppressWarnings(as.numeric(w[[n]]))
    if (all(is.na(v) == (is.na(w[[n]]) | w[[n]] == "NA"))) w[[n]] <- v
  }
  wb <- openxlsx::loadWorkbook(fx)
  openxlsx::deleteData(wb, "Metadata", cols = 1:60, rows = 1:30, gridExpand = TRUE)
  openxlsx::writeData(wb, "Metadata", w)
  dir <- withr::local_tempdir(); out <- withr::local_tempdir()
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  id <- names(st$verdicts)[1]

  # The Your file tab: every row, each with the line, the word as sent next to it.
  yf <- mebr:::.yf_payload(st, id)
  f <- yf$findings; a <- f[f$code == "SCHEMA_ALIAS_ADJUSTED", , drop = FALSE]
  expect_true(all(a$built)); expect_true(all(a$sev == "ADJUSTED"))
  rows_of <- function(col) a$row[tolower(a$column) == tolower(col)]
  text_of <- function(col) unique(a$text[tolower(a$column) == tolower(col)])
  expect_identical(rows_of("Sensor_shielding"), 1:7)
  expect_identical(text_of("Sensor_shielding"), "We changed 'Shield' to YES.")
  expect_identical(rows_of("Licence"), c(2L, 5L))
  expect_identical(text_of("Licence"), "We changed 'CC-BY 4.0' to CC-BY.")
  expect_identical(rows_of("Species_composition"), c(3L, 8L))
  expect_identical(text_of("Species_composition"), "We changed 'Not yet' to YES.")   # the reason stays on the card
  expect_identical(yf$sheets$Metadata$data$Sensor_shielding[1:2], c("Shield", "Shield"))
  # The card has its rows, all of them.
  card <- mebr:::.yf_card_findings(yf, "METADATA", "SCHEMA_ALIAS_ADJUSTED", "Sensor_shielding", "Adjusted")
  expect_identical(card$row, 1:7)

  # The card's own text is as it was: it lists the first five rewritten rows,
  # the ones the transformations log keeps, and its "(7 rows)" counts all seven.
  fl <- utils::read.csv(list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)[1],
                        stringsAsFactors = FALSE)
  al <- fl[fl$flag_code == "SCHEMA_ALIAS_ADJUSTED", , drop = FALSE]
  expect_identical(nrow(al), 3L)
  expect_true(any(grepl("We read 'Shield' as YES (7 rows).", al$detail, fixed = TRUE)))
  expect_true(any(grepl("YES records that the data exists", al$detail, fixed = TRUE)))
  expect_false(any(grepl("We changed", al$detail, fixed = TRUE)))

  # The review workbook: the row's _FLAGS_ cell, and the Summary row (the word as sent is its
  # example value). The overview line counts corrections from the Automatic corrections list, so
  # these rows do not make findings.
  pr <- mebr:::gather_per_row_issues(
    id, mc_results = st$mc_results, sl_results = st$sl_results, hb_results = st$hb_results,
    schema_results = st$schema_results, crossref_results = st$crossref_results,
    ts_results = st$ts_validate_results, geo_results = st$geo_results, report = st$batch_tr$report,
    norm_orig = st$norm_orig, schema = st$schema)
  pm <- pr[pr$sheet == "Metadata" & pr$flag_code == "SCHEMA_ALIAS_ADJUSTED", , drop = FALSE]
  expect_identical(nrow(pm), 11L)
  aug <- mebr:::.augment_sheet_with_flags(data.frame(.x = 1:8), "Metadata", pr[pr$sheet == "Metadata", , drop = FALSE])
  expect_match(aug[["_FLAGS_"]][1], "SCHEMA_ALIAS_ADJUSTED [Sensor_shielding]: We changed 'Shield' to YES.", fixed = TRUE)
  expect_match(aug[["_FLAGS_"]][8], "SCHEMA_ALIAS_ADJUSTED [Species_composition]: We changed 'Not yet' to YES.", fixed = TRUE)
  sm <- mebr:::.build_summary_df(pr)
  s <- sm[sm[["Flag code"]] == "SCHEMA_ALIAS_ADJUSTED", , drop = FALSE]
  expect_identical(nrow(s), 3L)
  expect_true(all(s$Kind == "advisory")); expect_true(all(s$Severity == "ADJUSTED"))
  expect_setequal(s[["Example value"]], c("Shield", "CC-BY 4.0", "Not yet"))
  expect_setequal(s[["Rows affected"]], c("7", "2"))
  line <- mebr:::.review_overview_line(sm, 3L)
  expect_match(line, "3 automatic corrections", fixed = TRUE)
  expect_identical(line, mebr:::.review_overview_line(sm[sm[["Flag code"]] != "SCHEMA_ALIAS_ADJUSTED", , drop = FALSE], 3L))
})

