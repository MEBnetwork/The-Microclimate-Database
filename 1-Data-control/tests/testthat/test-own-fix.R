# TS_VALUE_CONFLICT's advice written for the file: the cases found, each with an
# example from the measurements, shown in the app's "How to fix", the review
# workbook's "Suggested action" and the error table (_FLAGS.csv, PDF) in place
# of the glossary's general advice. Other findings of .OWN_FIX_FLAGS do the
# same, with descriptions and advice over several lines that every one of
# those places shows as lines. TS_VALUE_CONFLICT compares the values as they
# are, with two kinds of problem: two sensors under one identifier, and
# different values at one moment.

# Residual rows as .tcs_build_flag receives them: one per (identifier, moment).
of_res <- function(rdi, stamp, spread, vmax = 20, sample = NA_character_)
  data.frame(rdi = rdi, stamp = stamp, value_col = "clim_ts_values", spread = spread,
             vmax = vmax, sample = sample, stringsAsFactors = FALSE)

# The closing line, after the advice lines and never numbered. It ends at "data
# rows" and does not send the submitter to the MDB team.
of_closing <- paste("It may well be that the original raw data the submission was built from is needed to",
                    "resolve this. If it is no longer available, you may need to remove the corresponding",
                    "data rows.")

# The advice of the "different values" kind, after its examples.
of_check <- paste("Check which value is right: if it is the same measurement written twice (for example",
                  "with a different number of decimals), keep one; if two sensors are stored under one",
                  "identifier, give each its own identifier, with its own Metadata row; if one value is",
                  "wrong, correct or remove it.")

# Words that may not appear in this finding's texts: those of the accuracy rule
# it no longer uses, which treated two values within the sensor's datasheet
# accuracy as one copy (ts_conflict_step.R says where that rule is archived),
# and the word "reading".
of_gone <- "accuracy|datasheet|agree|further apart|one copy|differ only a little|small difference|reading"

test_that("the glossary's general advice gives the approved advice and closing line", {
  # Where no advice was written for the file (the review workbook's Glossary
  # tab, the exported glossary): no small difference kept as one copy.
  expect_identical(.FLAG_GLOSSARY$TS_VALUE_CONFLICT$suggestion,
                   paste("If the finding says two sensors seem to share one identifier, keep both:",
                         "give each sensor its own identifier, with its own Metadata row. Otherwise,",
                         sub("^Check", "check", of_check), of_closing))
  expect_false(grepl(of_gone, .FLAG_GLOSSARY$TS_VALUE_CONFLICT$suggestion, ignore.case = TRUE))
  expect_false(grepl(intToUtf8(0x2014), .FLAG_GLOSSARY$TS_VALUE_CONFLICT$suggestion, fixed = TRUE))
})

test_that("the closing line no longer sends the submitter to the MDB team", {
  # The glossary's longer version ends at "data rows."; the file's own advice is pinned
  # against of_closing in the tests below (which compare the real output to it).
  sug <- .FLAG_GLOSSARY$TS_VALUE_CONFLICT$suggestion
  expect_match(sug, "you may need to remove the corresponding data rows.$")
  expect_false(grepl("reach out|MDB team|further assistance", sug, ignore.case = TRUE))
  expect_false(grepl("reach out|MDB team|further assistance", of_closing, ignore.case = TRUE))
})

test_that("the six findings' glossary lines say measurements, never readings", {
  # The glossary texts of these findings, the general line above the card among
  # them, use the card's word, "measurements", never "reading".
  for (code in .OWN_FIX_FLAGS)
    expect_false(grepl("reading", paste(.FLAG_GLOSSARY[[code]]$description,
                                        .FLAG_GLOSSARY[[code]]$suggestion), ignore.case = TRUE),
                 info = code)
  g <- .FLAG_GLOSSARY
  expect_identical(g$CROSSREF_DUPLICATE_KEY$suggestion, paste(
    "Give each sensor, and each campaign of a logger, its own Raw_data_identifier, used on its",
    "Metadata row and on its measurements. Where two rows describe the same sensor, keep the one",
    "that is right. A repeated row may also stand for a sensor whose measurements did not make it",
    "into the file: then add those measurements under their own identifier. In the app, one logger",
    "used in several campaigns can be confirmed on the Review tab."))
  # One general line per severity (Critical and Major), pinned word for word in
  # test-duplicate-series.R.
  expect_identical(names(g$TS_DUPLICATE_SERIES$severity_descriptions), c("CRITICAL", "MAJOR"))
  expect_false(any(grepl("reading", g$TS_DUPLICATE_SERIES$severity_descriptions, ignore.case = TRUE)))
  # One general advice per severity too, pinned word for word in
  # test-duplicate-series.R. The Critical's uses the finding's own advice for a
  # copied pair (it starts "Two Raw_data_identifiers: For each pair"), and the
  # Major's is a text of its own.
  expect_identical(names(g$TS_DUPLICATE_SERIES$severity_suggestions), c("CRITICAL", "MAJOR"))
  expect_false(any(grepl("reading", g$TS_DUPLICATE_SERIES$severity_suggestions, ignore.case = TRUE)))
  expect_match(g$TS_DUPLICATE_SERIES$severity_suggestions[["CRITICAL"]],
               "^Two Raw_data_identifiers: For each pair, please find out which of the two sensors actually recorded these measurements")
  expect_identical(g$CROSSREF_RDI_NOT_IN_TIMESERIES$description, paste(
    "A Raw_data_identifier is in METADATA but has no measurements in any timeseries sheet. The",
    "measurements may not have made it into the submission."))
  expect_identical(g$CROSSREF_RDI_NOT_IN_TIMESERIES$suggestion, paste(
    "Add this sensor's measurements, or, if it recorded nothing for this submission, remove its",
    "METADATA row. If its measurements are under another name (where the finding names a likely",
    "one), use the same identifier in both sheets."))
})

test_that("every glossary text says measurements, apart from the few held back", {
  # Every glossary text says "measurements" where the measured data is meant.
  # The only texts left with "reading" are the two in `held`, where a cell is
  # "reading" a value. The texts that needed more than swapping the word are
  # asserted below.
  g <- .FLAG_GLOSSARY
  txt <- c(unlist(lapply(g, function(e) c(e$description, e$suggestion, e$severity_descriptions,
                                          e$severity_suggestions))),
           .FLAG_LOCATIONS, .FLAG_EXAMPLES)
  left <- unique(unname(txt[grepl("reading", txt, ignore.case = TRUE)]))
  held <- c("A TIME cell reading '8h30'",
            "A SENSOR_SHIELDING cell reading 'Y'")
  for (t in left)
    expect_true(any(vapply(held, function(h) grepl(h, t, fixed = TRUE), logical(1))), info = t)
  # The texts that needed more than the word swap.
  expect_match(g$TS_VALUE_OUT_OF_RANGE$suggestion,
               "whether the out-of-range values are real measurements or the logger's way of recording a failure.",
               fixed = TRUE)
  expect_match(.FLAG_EXAMPLES[["TS_VALUE_OUT_OF_RANGE"]],
               "A humidity sensor giving 400 when relative humidity only runs from 0 to 100; ",
               fixed = TRUE)
  expect_identical(.FLAG_EXAMPLES[["TEMP_RANGE_UNUSUAL"]], paste(
    "A value of 122 from an air-temperature sensor is likely 122 F (about 50 C) entered as Celsius,",
    "or a stray extra digit."))
  expect_match(g$MC_UNIT_MEASUREMENT_MISMATCH$suggestion,
               "If the values are what the measurement says, correct the UNIT; ", fixed = TRUE)
  expect_identical(.FLAG_LOCATIONS[["TS_DUPLICATE_SERIES"]],
                   paste("Timeseries sheet: the measurements of two Raw_data_identifiers, or of two",
                         "columns of one; the review workbook marks their rows on the Metadata tab and",
                         "lists them on the Identical measurements tab"))
  expect_identical(.FLAG_EXAMPLES[["TEMP_FAILURE_SENTINEL"]], paste(
    "Rows showing -9999 are the logger's 'measurement failed' code, not a real temperature; those",
    "cells can be blanked."))
  expect_identical(.FLAG_EXAMPLES[["METADATA_DATE_TS_MISMATCH"]], paste(
    "START_DATE says 2019, but the sensor's first measurement is in 2021; one of the two is likely",
    "a typo."))
  expect_identical(g$TS_SERIES_TOO_SHORT$description, paste(
    "A sensor's measurements span less than one month from the first to the last measurement. The",
    "submission template suggests each time series be at least one month long, but shorter series",
    "are still accepted."))
  expect_identical(g$TS_CONFLICT_NA_COLLAPSED$suggestion, paste(
    "If you can tell which measurement is correct, for example from the original logger files,",
    "correct the value in your file and upload it again. Otherwise no action is needed."))
})

test_that("one case: its line alone, with no opening line and no number, then the closing line", {
  # The opening line only when more than one kind is found.
  res <- of_res(c("AB1_st", "AB1_st"), c("2020|12|10|02:00:00", "2020|12|10|03:00:00"),
                c(0.004, 3), vmax = c(0.113, 7.6), sample = c(NA, "4.6, 7.6"))
  f <- .tcs_build_flag(res, "CRITICAL", rows_per_rdi = data.table::data.table(rdi = "AB1_st", rows = 4L))
  expect_identical(strsplit(f$suggestion, "\n", fixed = TRUE)[[1]],
                   c(paste("Two sensors stored under one identifier: AB1_st. For example, AB1_st has",
                           "both 4.6 and 7.6 on 2020-12-10 at 03:00:00. Keep both: give each sensor its",
                           "own identifier, with its own Metadata row."),
                     of_closing))
  # Two sensors: never "one copy can be kept".
  expect_false(grepl("one copy", f$suggestion, fixed = TRUE))
  # The description's two-sensors sentence, without "even where they differ only
  # a little".
  expect_match(f$description, paste("time of day. Many moments of AB1_st have two different values: this looks",
                                    "like two sensors stored under one identifier. Give each sensor its own",
                                    "identifier, with its own Metadata row. Example: AB1_st at 2020-12-10",
                                    "03:00:00 has 4.6, 7.6."), fixed = TRUE)
  expect_false(grepl(of_gone, paste(f$description, f$suggestion), ignore.case = TRUE))
  # Measurements, not readings, in the description and the advice alike.
  expect_false(grepl("reading", paste(f$description, f$suggestion), ignore.case = TRUE))
  expect_false(grepl(" Fix: ", f$description, fixed = TRUE))
})

test_that("the advice lists the two-sensor identifiers in the description's order", {
  # The TS_VALUE_CONFLICT finding for identifiers that each hold two sensors
  # names those identifiers in both its description and its advice, in the same
  # order, with numbers in the names sorted as numbers (.tcs_natural_sort in
  # ts_conflict_step.R). Here the rows come in as L10_T, L2_T, L1_T and both
  # texts list L1_T, L2_T, L10_T. Otherwise, the advice would list them in the
  # order the check met them while the description lists them sorted.
  ids <- c("L10_T", "L2_T", "L1_T")
  res <- of_res(rep(ids, each = 2L),
                rep(c("2021|5|3|12:00", "2021|5|3|13:00"), 3L), rep(c(0.5, 2), 3L),
                sample = rep(c(NA, "3, 12"), 3L))
  f <- .tcs_build_flag(res, "CRITICAL",
                       rows_per_rdi = data.table::data.table(rdi = ids, rows = 4L))
  expect_match(f$description, "Many moments of L1_T, L2_T, L10_T have two different values",
               fixed = TRUE)
  expect_match(f$suggestion, "Two sensors stored under one identifier: L1_T, L2_T and L10_T.",
               fixed = TRUE)
})

test_that("two kinds: two sensors take all their moments, every other moment has different values", {
  res <- of_res(c("A", "A", "B", "B", "B", "C", "D"),
                c("2021|5|3|12:00", "2021|5|3|13:00", "2021|5|3|12:00", "2021|5|3|13:00",
                  "2021|5|3|14:00", "2021|5|3|12:00", "2021|5|3|12:00"),
                c(0.5, 9, 1.5, 0.5, 6.7, 2, 0.3), vmax = 25,
                sample = c(NA, "3, 12", NA, "11, 11.5", "18.2, 24.9", "5, 7", "0.31, 0.34"))
  cs <- .tcs_cases(res, two = "A")
  expect_identical(names(cs), c("two_sensors", "differ"))
  expect_identical(cs$two_sensors$rows, 1:2)
  expect_identical(cs$two_sensors$example, 2L)
  expect_identical(cs$differ$rows, 3:7)
  expect_identical(cs$differ$moments, 5L)
  expect_identical(cs$differ$ids, c("B", "C", "D"))
  # Two examples: the smallest difference, then the largest.
  expect_identical(cs$differ$example, c(7L, 5L))
  l <- strsplit(.tcs_case_advice(res, "A"), "\n", fixed = TRUE)[[1]]
  expect_identical(l, c(
    "We found two kinds of problem in your measurements:",
    paste("1. Two sensors stored under one identifier: A. For example, A has both 3 and 12 on 2021-05-03",
          "at 13:00. Keep both: give each sensor its own identifier, with its own Metadata row."),
    paste("2. Different values at one moment (5 timestamps). For example, D has both 0.31 and 0.34 on",
          "2021-05-03 at 12:00, and B has both 18.2 and 24.9 on 2021-05-03 at 14:00.", of_check),
    of_closing))
  # One kind found: its line alone, unnumbered, with no opening line; the kind's
  # name kept, since it carries the timestamps counted.
  l1 <- strsplit(.tcs_case_advice(res[3:7, ], character(0)), "\n", fixed = TRUE)[[1]]
  expect_identical(l1, c(paste("Different values at one moment (5 timestamps). For example, D has both 0.31 and",
                               "0.34 on 2021-05-03 at 12:00, and B has both 18.2 and 24.9 on 2021-05-03 at 14:00.",
                               of_check),
                         of_closing))
  # One timestamp: one example, and "1 timestamp".
  expect_identical(.tcs_case_advice(res[4, ], character(0)),
                   paste0("Different values at one moment (1 timestamp). For example, B has both 11 and 11.5 ",
                          "on 2021-05-03 at 13:00. ", of_check, "\n", of_closing))
  # A thousands separator in the count.
  many <- of_res("B", sprintf("2021|5|%d|%02d:00", rep(1:50, each = 24), rep(0:23, 50)), 0.5)
  expect_match(.tcs_case_advice(many, character(0)), "^Different values at one moment [(]1,200 timestamps[)][.]")
  expect_false(grepl(of_gone, paste(c(l, l1), collapse = " "), ignore.case = TRUE))
  # No sample read: still a sentence, without values.
  expect_match(.tcs_case_advice(of_res("C", "2021|5|3|12:00", 5), character(0)),
               "For example, C has two different values on 2021-05-03 at 12:00.", fixed = TRUE)
  # The description counts the same way.
  s <- .ts_conflict_summary(res[3:7, ])
  expect_identical(s$n, 5L)
  expect_identical(s$rdis, c("B", "C", "D"))
})

test_that("the two examples come from two moments, also on a sheet with a column per sensor", {
  # Such a sheet has a row per column at one moment: the largest difference is
  # taken from another moment than the smallest.
  w <- of_res("W", c("2021|5|3|12:00", "2021|5|3|12:00", "2021|5|3|13:00"), c(0.1, 4, 2),
              sample = c("1, 1.1", "1, 5", "2, 4"))
  w$value_col <- c("T1", "T2", "T1")
  cw <- .tcs_cases(w, character(0))$differ
  expect_identical(cw$moments, 2L)
  expect_identical(cw$example, c(1L, 3L))
  # One moment over several columns is one timestamp, quoted once, at its widest.
  one <- .tcs_cases(w[1:2, ], character(0))$differ
  expect_identical(c(one$moments, one$example), c(1L, 2L))
  expect_match(.tcs_case_advice(w[1:2, ], character(0)),
               "(1 timestamp). For example, W has both 1 and 5 on 2021-05-03 at 12:00. Check", fixed = TRUE)
  # Equal differences: still two moments.
  eq <- of_res("E", c("2021|5|3|12:00", "2021|5|3|13:00"), c(1, 1))
  expect_identical(.tcs_cases(eq, character(0))$differ$example, 1:2)
})

test_that("the description names the loggers with different values, after the two sensors", {
  lead <- function(n) paste("A sensor can only record one value at a given moment, so each Raw_data_identifier",
                            "should have a single measurement per date and time. Here,", n, "more than one value",
                            "for the same sensor, after setting aside repeats caused by a missing or unreadable",
                            "time of day.")
  res <- of_res("B", c("2021|5|3|13:00", "2021|5|3|14:00"), c(0.5, 6.7), vmax = 25,
                sample = c("11, 11.5", "18.2, 24.9"))
  # Alone, without a Logger_code: the sensors.
  d <- .tcs_build_flag(res, "CRITICAL")$description
  expect_identical(d, paste(lead("2 timestamps carry"), "They have different values, on these sensors: B.",
                            "Example: B at 2021-05-03 14:00 has 18.2, 24.9."))
  expect_identical(.tcs_build_flag(res[2, ], "CRITICAL")$description,
                   paste(lead("1 timestamp carries"), "They have different values, on these sensors: B.",
                         "Example: B at 2021-05-03 14:00 has 18.2, 24.9."))
  # After the two sensors, by logger.
  two <- of_res(c("A", "A", "A", "B", "C", "D"),
                c("2021|5|1|12:00", "2021|5|2|12:00", "2021|5|3|12:00", rep("2021|5|3|12:00", 3L)),
                c(1, 2, 9, 0.5, 1, 2), sample = c(NA, NA, "3, 12", NA, NA, NA))
  f <- .tcs_build_flag(two, "CRITICAL", rdi_logger = c(A = "L1", B = "L2", C = "L2", D = "L3"),
                       rows_per_rdi = data.table::data.table(rdi = c("A", "B", "C", "D"), rows = c(4L, 99L, 99L, 99L)))
  expect_identical(f$description, paste(
    lead("6 timestamps carry"),
    "Many moments of A have two different values: this looks like two sensors stored under one identifier.",
    "Give each sensor its own identifier, with its own Metadata row.",
    "At the other moments the values differ, on these loggers: L2 (B, C); L3 (D).",
    "Example: A at 2021-05-03 12:00 has 3, 12."))
  # The two sensors alone: nothing about other moments.
  f2 <- .tcs_build_flag(two[1:3, ], "CRITICAL", rows_per_rdi = data.table::data.table(rdi = "A", rows = 4L))
  expect_match(f2$description, "Give each sensor its own identifier, with its own Metadata row. Example: ",
               fixed = TRUE)
  expect_false(grepl("other moments|different values, on", f2$description))
  # At most five loggers, then "and N more"; without Logger_code, five sensors.
  seven <- of_res(sprintf("S%d", 1:7), "2021|5|3|12:00", 1)
  expect_match(.tcs_build_flag(seven, "CRITICAL", rdi_logger = setNames(sprintf("L%d", 1:7), sprintf("S%d", 1:7)))$description,
               "They have different values, on these loggers: L1 (S1); L2 (S2); L3 (S3); L4 (S4); L5 (S5) and 2 more.",
               fixed = TRUE)
  expect_match(.tcs_build_flag(seven, "CRITICAL")$description,
               "They have different values, on these sensors: S1, S2, S3, S4, S5 and 2 more.", fixed = TRUE)
  # A thousands separator, and nothing of the archived accuracy rule.
  many <- of_res("B", sprintf("2021|5|%d|%02d:00", rep(1:50, each = 24), rep(0:23, 50)), 0.5)
  d2 <- .tcs_build_flag(many, "CRITICAL")$description
  expect_match(d2, "Here, 1,200 timestamps carry", fixed = TRUE)
  expect_false(grepl(of_gone, paste(d, f$description, f2$description, d2), ignore.case = TRUE))
  expect_false(grepl("(s)", paste(d, f$description, d2), fixed = TRUE))
})

test_that("the loggers in natural order, the sensors without one last, a logger named as its sensor once", {
  # Loggers in natural order (L2 before L10), with "no logger in Metadata (X,
  # Y)" after the other loggers, a logger with the same name as its only sensor
  # written once ("SITE_1", never "SITE_1 (SITE_1)"), and the date in
  # full (2021-05-20).
  res <- of_res(c("S10", "S2", "SITE_1", "X1", "X2", "S3"), "2021|5|20|12:00", 1)
  lg <- c(S10 = "L10", S2 = "L2", SITE_1 = "SITE_1", X1 = NA, X2 = "", S3 = "L2")
  d <- .tcs_build_flag(res, "CRITICAL", rdi_logger = lg)$description
  expect_match(d, paste("They have different values, on these loggers: L2 (S2, S3); L10 (S10); SITE_1;",
                        "no logger in Metadata (X1, X2)."), fixed = TRUE)
  expect_false(grepl("SITE_1 (SITE_1)", d, fixed = TRUE))
  expect_false(grepl("not recorded", d, fixed = TRUE))
  expect_match(d, " at 2021-05-20 12:00 has ", fixed = TRUE)
  expect_false(grepl("2021-5-20", d, fixed = TRUE))
  # A logger holding its namesake and another sensor lists both.
  d2 <- .tcs_build_flag(of_res(c("SITE_1", "SITE_1b"), "2021|5|20|12:00", 1), "CRITICAL",
                        rdi_logger = c(SITE_1 = "SITE_1", SITE_1b = "SITE_1"))$description
  expect_match(d2, "on these loggers: SITE_1 (SITE_1, SITE_1b).", fixed = TRUE)
  # None of these sensors has a logger, though others in the file do: the sensors.
  d0 <- .tcs_build_flag(res[res$rdi %in% c("X1", "X2"), ], "CRITICAL", rdi_logger = lg)$description
  expect_match(d0, "They have different values, on these sensors: X1, X2.", fixed = TRUE)
  # Without a Logger_code column (.tcs_rdi_logger_map gives an empty map): the
  # sensors, in natural order too.
  no_col <- .tcs_rdi_logger_map(data.frame(Raw_data_identifier = c("S2", "S10"), stringsAsFactors = FALSE))
  expect_length(no_col, 0L)
  d1 <- .tcs_build_flag(res, "CRITICAL", rdi_logger = no_col)$description
  expect_match(d1, "They have different values, on these sensors: S2, S3, S10, SITE_1, X1 and 1 more.",
               fixed = TRUE)
  # More than five loggers: the first five in natural order, the rest counted.
  twelve <- of_res(sprintf("S%d", 1:12), "2021|5|3|12:00", 1)
  expect_match(.tcs_build_flag(twelve, "CRITICAL", rdi_logger = setNames(sprintf("L%d", 1:12), sprintf("S%d", 1:12)))$description,
               "on these loggers: L1 (S1); L2 (S2); L3 (S3); L4 (S4); L5 (S5) and 7 more.", fixed = TRUE)
  expect_identical(.tcs_natural_sort(c("L10", "L2", "L1", "A", "L2b")), c("A", "L1", "L2", "L2b", "L10"))
  expect_identical(.tcs_natural_sort(character(0)), character(0))
})

test_that("a check with a few moments given twice: the examples read from the file", {
  # T1 has 40 measurements; 3 of its moments are given twice with another value
  # (0.25, 2 and 0.5 apart), too few for two sensors.
  meta <- data.frame(meta_id = 1L, Raw_data_identifier = "T1", Logger_code = "LG1",
                     Microclimate_measurement = "Temperature", stringsAsFactors = FALSE)
  ts <- data.frame(Raw_data_identifier = "T1", Year = 2021L, Month = 5L, Day = seq_len(40L), Time = "12:00",
                   clim_ts_values = seq(10, by = 0.5, length.out = 40L), stringsAsFactors = FALSE)
  again <- ts[c(3L, 7L, 9L), ]
  again$clim_ts_values <- again$clim_ts_values + c(0.25, 2, 0.5)
  sheets <- list(Metadata = meta, `Raw time series data` = rbind(ts, again))
  out <- suppressWarnings(ts_conflict_step_dataset(sheets, id = "T"))
  expect_identical(out$n_residual, 3L)
  expect_identical(out$flag$suggestion, paste0(
    "Different values at one moment (3 timestamps). For example, T1 has both 11 and 11.25 on 2021-05-03 at ",
    "12:00, and T1 has both 13 and 15 on 2021-05-07 at 12:00. ", of_check, "\n", of_closing))
  expect_match(out$flag$description, paste("They have different values, on these loggers: LG1 (T1).",
                                           "Example: T1 at 2021-05-07 12:00 has 13, 15."), fixed = TRUE)
  expect_false(grepl(of_gone, paste(out$flag$description, out$flag$suggestion), ignore.case = TRUE))
})

test_that("the error table, the app and the workbook all show the file's own advice", {
  skip_on_cran()
  # A real check: every reading of the example logger given twice, one value
  # higher, so each moment has two values that really disagree.
  sh <- .ex_sheets(); ts <- sh$`Raw time series data`
  ts2 <- ts; ts2$clim_ts_values <- ts2$clim_ts_values + 5
  sh$`Raw time series data` <- rbind(ts, ts2)
  dir <- withr::local_tempdir(); .write_xlsx(file.path(dir, "Conf.xlsx"), sh)
  out <- withr::local_tempdir()
  suppressWarnings(suppressMessages(run_pipeline(mdb_config(dir, out, validate_only = TRUE,
                                                            reference_year = 2026L))))
  fl <- utils::read.csv(list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)[1],
                        stringsAsFactors = FALSE, check.names = FALSE)
  iss <- fl$detail[fl$flag_code == "TS_VALUE_CONFLICT"][1]
  # One kind found (each moment's two values, half the logger's rows: two
  # sensors), so its line comes first, without an opening line. The advice runs
  # over two lines, so it starts on a line of its own (.join_fix).
  expect_match(iss, ".\nFix: Two sensors stored under one identifier: ", fixed = TRUE)
  expect_false(grepl("We found", iss, fixed = TRUE))
  expect_false(grepl(.FLAG_GLOSSARY$TS_VALUE_CONFLICT$suggestion, iss, fixed = TRUE))
  # The app: one line each, the general advice and its example not shown.
  fix <- .app_finding_fix("TS_VALUE_CONFLICT", iss)
  expect_length(fix, 2L)
  expect_match(fix[1], "For example, ", fixed = TRUE)
  expect_identical(fix[2], of_closing)
  expect_null(.app_finding_fix("SCHEMA_EMPTY_COLUMN", iss))
  h <- paste(as.character(.flag_row("Raw time series data", NA, "Critical", "TS_VALUE_CONFLICT",
                                    fix = fix)), collapse = " ")
  expect_match(h, fix[1], fixed = TRUE)
  expect_false(grepl("If the finding says two sensors", h, fixed = TRUE))
  adv <- "Different values at one moment (1 timestamp). Fix it.\nIt may well be."
  # The workbook: Description without the advice, Suggested action the advice.
  pr <- .flag_rows_to_per_row("DS", data.frame(severity = "CRITICAL", flag = "TS_VALUE_CONFLICT",
    column = NA, description = "Two values at one moment.", suggestion = adv, stringsAsFactors = FALSE),
    "TIMESERIES")
  sm <- .build_summary_df(pr)
  expect_identical(sm$Description[1], "Two values at one moment.")
  expect_identical(sm[["Suggested action"]][1], adv)
  # Any other finding keeps the glossary's advice, for its severity where the
  # glossary gives one per severity (SCHEMA_EMPTY_COLUMN).
  pr2 <- .flag_rows_to_per_row("DS", data.frame(severity = "MAJOR", flag = "SCHEMA_EMPTY_COLUMN",
    column = "X", description = "Empty.", suggestion = "Own.", stringsAsFactors = FALSE), "METADATA")
  expect_identical(.build_summary_df(pr2)[["Suggested action"]][1],
                   paste("This column is not required for submission. If it applies to your",
                         "data, fill it in and upload your file again; otherwise you can",
                         "leave it empty."))
})

# ---- Six findings with their own advice --------------------------------------

# A description and advice shaped as these six findings write them: an opening,
# a group heading and bullets; an opening line and numbered advice lines.
s2_desc <- paste("2 identifiers on the time series sheet have no row in Metadata.",
                 "Not in Metadata at all (2):", "\u2022 X1", "\u2022 X_2 & 50%", sep = "\n")
s2_adv <- paste("We found two kinds of problem with these identifiers:",
                paste("1. Written another way: if they are the same sensor, use one identifier",
                      "for it in both sheets."),
                "2. Not in Metadata at all: add a Metadata row describing each of these sensors.",
                sep = "\n")
# The six, by the code each check emits (the crossref ones under their old
# lowercase codes, renamed only on the way to the report) and the code shown.
s2_codes <- c(duplicate_key = "CROSSREF_DUPLICATE_KEY",
              rdi_ts_not_in_meta = "CROSSREF_RDI_NOT_IN_METADATA",
              rdi_meta_not_in_ts = "CROSSREF_RDI_NOT_IN_TIMESERIES",
              TS_DUPLICATE_SERIES = "TS_DUPLICATE_SERIES",
              TS_TIME_NOT_DISTINCT = "TS_TIME_NOT_DISTINCT",
              TS_VALUE_CONFLICT = "TS_VALUE_CONFLICT")

# The report tree translate_errors builds for them: one entry each, keyed by the
# emitted code with its sequence suffix.
s2_report <- function(desc = s2_desc, adv = s2_adv) {
  entry <- function(col) list(
    errors = data.frame(row = NA_integer_, column = col, value = NA_character_,
                        description = desc, suggestion = adv, stringsAsFactors = FALSE),
    reference = "critical")
  none <- list(MISSING = character(0), ERRORS = list())
  list(METADATA = list(Critical = list(MISSING = character(0), ERRORS = list(
         duplicate_key__1 = entry("Metadata"), rdi_ts_not_in_meta__2 = entry(NA_character_),
         rdi_meta_not_in_ts__3 = entry(NA_character_))), Major = none, Minor = none),
       TIMESERIES = list(Critical = list(MISSING = character(0), ERRORS = list(
         TS_DUPLICATE_SERIES__1 = entry("RAW_DATA_IDENTIFIER"), TS_TIME_NOT_DISTINCT__2 = entry("TIME"),
         TS_VALUE_CONFLICT__3 = entry("RAW_DATA_IDENTIFIER"))), Major = none, Minor = none))
}

test_that("the six findings give their own advice, under their old codes as under the new", {
  # The six findings of s2_codes, plus: the spatial outlier finding, whose
  # text depends on the number of sites flagged; the copied stretch
  # (TS_DUPLICATE_TIMEFRAME), which lists its pairs as the copied series does;
  # the copied-timeframe note (TS_DUPLICATE_TIMEFRAME_NOT_RUN) and
  # CHECK_NOT_RUN, whose advice carries the contact address and the run's
  # reference; and TS_HEADERLESS_TEXT_COLUMNS_REMOVED, whose advice is worded
  # for one column or several.
  expect_setequal(.OWN_FIX_FLAGS, c(unname(s2_codes), "TS_DUPLICATE_TIMEFRAME", "GEO_SPATIAL_OUTLIER",
                                    "TS_DUPLICATE_TIMEFRAME_NOT_RUN", "CHECK_NOT_RUN",
                                    "TS_HEADERLESS_TEXT_COLUMNS_REMOVED"))
  expect_true(all(.is_own_fix(c(names(s2_codes), unname(s2_codes)))))
  expect_identical(.is_own_fix(c("SCHEMA_EMPTY_COLUMN", "duplicate_meta_id", NA, "")), rep(FALSE, 4L))
  for (raw in names(s2_codes)) {
    expect_identical(.own_fix(raw, s2_adv), s2_adv)
    # The bridge to the review workbook: the advice whole, whatever the code.
    fl <- make_flag("CRITICAL", raw, if (raw == "duplicate_key") "Metadata" else NA_character_,
                    s2_desc, s2_adv)
    pr <- .flag_rows_to_per_row("DS", fl, "METADATA", sheet_scoped_codes = .CROSSREF_SHEET_SCOPED)
    expect_identical(pr$flag_code, unname(s2_codes[raw]))
    expect_identical(pr$detail, paste0(s2_desc, " Fix: ", s2_adv))
    sm <- .build_summary_df(pr)
    expect_identical(sm$Description, s2_desc)
    expect_identical(sm[["Suggested action"]], s2_adv)
  }
  # Without advice of its own, the glossary's.
  pr <- .flag_rows_to_per_row("DS", make_flag("CRITICAL", "rdi_ts_not_in_meta", NA_character_, s2_desc, NA),
                              "METADATA")
  expect_identical(.build_summary_df(pr)[["Suggested action"]],
                   .FLAG_GLOSSARY$CROSSREF_RDI_NOT_IN_METADATA$suggestion)
})

test_that("the error table, _FLAGS.csv and the app keep the lines of the description and the advice", {
  et <- build_error_table(s2_report())
  expect_setequal(et$Flag, unname(s2_codes))
  # The advice from a line of its own, after a description of several lines
  # (.join_fix); a text and advice of one line each keep " Fix: ".
  expect_identical(unique(et$Issue), paste0(s2_desc, "\nFix: ", s2_adv))
  expect_identical(.join_fix(c("a", "a\nb", "a"), c("b", "c", "c\nd")), c("a Fix: b", "a\nb\nFix: c", "a\nFix: c\nd"))
  expect_identical(.split_own_fix("a\n• b\nFix: c\nd"), list(issue = "a\n• b", fix = "c\nd"))
  expect_identical(.split_own_fix("a Fix: c"), list(issue = "a", fix = "c"))
  for (code in unname(s2_codes))
    expect_false(grepl(.FLAG_GLOSSARY[[code]]$suggestion, et$Issue[et$Flag == code], fixed = TRUE))
  # _FLAGS.csv: the line breaks stay inside the quoted field.
  out <- withr::local_tempdir()
  suppressMessages(write_flag_manifest(out, list(report = list(DS = s2_report()))))
  fl <- utils::read.csv(file.path(out, "_FLAGS.csv"), stringsAsFactors = FALSE, check.names = FALSE)
  expect_identical(fl$detail[match(et$Flag, fl$flag_code)], et$Issue)
  # The app: the description and the advice a line each, the advice in place of
  # the glossary's.
  for (code in unname(s2_codes)) {
    d <- fl$detail[fl$flag_code == code]
    expect_identical(.app_finding_fix(code, d), strsplit(s2_adv, "\n", fixed = TRUE)[[1]])
    expect_identical(.app_finding_detail(code, d), s2_desc)
  }
  h <- as.character(.render_flags_accordion(fl))
  expect_match(h, '<div class="fline">2 identifiers on the time series sheet have no row in Metadata.</div>',
               fixed = TRUE)
  expect_match(h, '<div class="fline">Not in Metadata at all (2):</div>', fixed = TRUE)
  expect_match(h, '<div class="fline fline-b">\u2022 X_2 &amp; 50%</div>', fixed = TRUE)
  expect_match(h, '<div class="fixx-line">We found two kinds of problem with these identifiers:</div>',
               fixed = TRUE)
  expect_match(h, '<div class="fixx-line fline-n">2. Not in Metadata at all: add a Metadata row', fixed = TRUE)
  expect_false(grepl("\u2022 X1\n", h, fixed = TRUE))
  # A text of one line is shown as before.
  expect_identical(.app_text_lines("One line."), "One line.")
})

test_that("the PDF's table gives each line of a finding a row, the advice from a line of its own", {
  et <- build_error_table(s2_report())
  tex <- utils::capture.output(render_sev_tables(et[et$Flag == "CROSSREF_DUPLICATE_KEY", ]))
  # A table row per line, so a long finding runs on to the next page; a bullet
  # or a numbered line wraps under its own text, as in the app.
  hang <- function(w, mark, x) sprintf("\\hangindent=%s\\hangafter=1\\makebox[%s][l]{%s}%s", w, w, mark, x)
  want <- c("2 identifiers on the time series sheet have no row in Metadata.",
            "Not in Metadata at all (2):",
            hang("1em", "\u2022", "X1"),
            hang("1em", "\u2022", "X\\_\\allowbreak{}2 \\& 50\\%"),
            "Fix: We found two kinds of problem with these identifiers:",
            hang("1.5em", "1.", paste("Written another way: if they are the same sensor, use one identifier",
                                      "for it in both sheets.")),
            hang("1.5em", "2.", "Not in Metadata at all: add a Metadata row describing each of these sensors."))
  expect_identical(.latex_finding_lines(latex_break_at_underscore(et$Issue[1])), want)
  # The table's last rows are the finding's (the header rows come before).
  rows <- utils::tail(tex[grepl("[\\][\\][*]?$", tex)], length(want))
  expect_identical(rows, c(paste0("METADATA & CROSSREF\\_\\allowbreak{}DUPLICATE\\_\\allowbreak{}KEY & ",
                                  "Metadata & ", want[1], "\\\\"),
                           paste0(" &  &  & ", want[-1], c(rep("\\\\", 5L), "\\\\*"))))
  # A little space after a finding of several rows, none inside it or after a
  # finding of one line.
  one <- et[et$Flag == "CROSSREF_DUPLICATE_KEY", ]
  one$Flag <- "SCHEMA_EMPTY_COLUMN"; one$Issue <- "One line. Fix: Fill it."
  tex2 <- utils::capture.output(render_sev_tables(rbind(et[et$Flag == "CROSSREF_DUPLICATE_KEY", ], one, one)))
  expect_identical(sum(tex2 == "\\addlinespace"), 1L)
  expect_identical(tex2[which(tex2 == "\\addlinespace") - 1L], paste0(" &  &  & ", want[7], "\\\\"))
  # A cell of one line is left as it was; blank lines are dropped, since an
  # empty row or \newline is not wanted.
  expect_identical(.latex_finding_lines("a Fix: b"), "a Fix: b")
  expect_identical(.latex_finding_lines("a\n\n b \nc\n"), c("a", "b", "c"))
  expect_identical(.latex_finding_lines(NA_character_), NA_character_)
  expect_identical(.latex_cell_lines(c("a\n\n b \nc\n", NA)), c("a\\newline{}b\\newline{}c", NA))
})

test_that("the PDF shows the step 2 findings whole and cuts the others as before", {
  long <- paste(c("Opening.", sprintf("\u2022 ID%02d", 1:10), strrep("w", 300)), collapse = "\n")
  issue <- c(long, long, strrep("x", 400))
  flag <- c("TS_TIME_NOT_DISTINCT", "SCHEMA_RANGE_VIOLATION", "TS_VALUE_CONFLICT")
  got <- .pdf_cut_issue(issue, flag)
  expect_identical(got[c(1L, 3L)], issue[c(1L, 3L)])
  expect_identical(got[2L], .cut_issue(long))
  expect_true(endsWith(got[2L], "... (*)"))
  # SCHEMA_LEVELS_VIOLATION is shown whole too.
  expect_identical(.pdf_cut_issue(long, "SCHEMA_LEVELS_VIOLATION"), long)
  # Under the codes the crossref check emits too.
  expect_identical(.pdf_cut_issue(long, "duplicate_key"), long)
})

test_that("a long cell of several lines is cut where a line ends, never inside a bullet", {
  sfx <- "... (*)"
  # One line: cut at the width, as before.
  expect_identical(.cut_issue(strrep("x", 400)), paste0(strrep("x", 343), sfx))
  expect_identical(.cut_issue(strrep("x", 350)), strrep("x", 350))
  # Several lines: cut at the last line end that fits, the mark on a line of its own.
  bul <- sprintf("\u2022 Raw_data_identifier ID%02d: 2 rows, 2012-11-08 to 2013-05-18", 1:20)
  cut <- .cut_issue(paste(c("Opening.", bul), collapse = "\n"))
  l <- strsplit(cut, "\n", fixed = TRUE)[[1]]
  expect_identical(l[1], "Opening.")
  expect_true(all(l[-c(1L, length(l))] %in% bul))
  expect_identical(l[length(l)], sfx)
  expect_lte(nchar(cut), 350L)
  # Where the advice starts is a line end too (it starts a line in the PDF).
  expect_identical(.cut_issue(paste0("Opening.\n\u2022 A Fix: ", strrep("y", 400))),
                   paste0("Opening.\n\u2022 A\n", sfx))
  # A first line longer than the room is cut as a cell of one line.
  expect_identical(.cut_issue(paste0(strrep("z", 360), "\n\u2022 B")), paste0(strrep("z", 343), sfx))
  expect_identical(.cut_issue(c(NA, "short")), c(NA, "short"))
})

test_that("a real build: the advice and its lines reach _FLAGS.csv, the workbook, the PDF and the app", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")), "no LaTeX engine available")
  withr::local_envvar(MDB_PARALLEL_WORKERS = "1")
  # Every reading of the example logger given twice, one value higher
  # (TS_VALUE_CONFLICT), and a Metadata row whose identifier has no readings
  # (CROSSREF_RDI_NOT_IN_TIMESERIES, emitted as rdi_meta_not_in_ts, whose
  # Metadata row the workbook marks).
  sh <- .ex_sheets(); ts <- sh$`Raw time series data`
  ts2 <- ts; ts2$clim_ts_values <- ts2$clim_ts_values + 5
  sh$`Raw time series data` <- rbind(ts, ts2)
  row2 <- sh$Metadata[1, , drop = FALSE]
  row2$meta_id <- 2; row2$Raw_data_identifier <- "DemoPlot1B_Temperature"
  sh$Metadata <- rbind(sh$Metadata, row2)
  dir <- withr::local_tempdir(); .write_xlsx(file.path(dir, "Lines.xlsx"), sh)
  out <- withr::local_tempdir()
  # Each finding's own advice with one line more, with LaTeX specials, so the
  # advice of both runs over lines.
  own <- .own_fix
  extra <- "\u2022 One more line, 50% & $x_1"
  testthat::local_mocked_bindings(.own_fix = function(code, suggestion) {
    f <- own(code, suggestion)
    if (is.null(f)) f else paste0(f, "\n", extra)
  })
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  st <- suppressWarnings(suppressMessages(run_pipeline(mdb_config(dir, out, reference_year = 2026L))))
  expect_identical(unname(st$verdicts), "FAIL")
  cr <- st$crossref_results$Lines$flags
  want <- c(TS_VALUE_CONFLICT = st$ts_conflict_results$Lines$flag$suggestion,
            CROSSREF_RDI_NOT_IN_TIMESERIES = cr$suggestion[cr$flag == "rdi_meta_not_in_ts"])
  want[] <- paste0(want, "\n", extra)

  # _FLAGS.csv and the app: the advice whole, its lines kept.
  fl <- utils::read.csv(list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)[1],
                        stringsAsFactors = FALSE, check.names = FALSE)
  for (code in names(want)) {
    d <- fl$detail[fl$flag_code == code]
    expect_length(d, 1L)
    expect_identical(.split_own_fix(d)$fix, want[[code]])
    expect_identical(.app_finding_fix(code, d), strsplit(want[[code]], "\n", fixed = TRUE)[[1]])
  }
  # The workbook: Suggested action the advice whole, in a wrapped cell, also for
  # the finding whose Metadata row was found (a row-level line); that row's own
  # cell on the Metadata tab without it.
  wbp <- list.files(out, "_for_review[.]xlsx$", recursive = TRUE, full.names = TRUE)[1]
  sm <- openxlsx::read.xlsx(wbp, "Summary", startRow = 6, sep.names = " ")
  wrapped <- unlist(lapply(openxlsx::loadWorkbook(wbp)$styleObjects, function(so)
    if (so$sheet == "Summary" && isTRUE(so$style$wrapText == "1" || isTRUE(so$style$wrapText)))
      paste(so$rows, so$cols)))
  sa <- which(names(sm) == "Suggested action")
  for (code in names(want)) {
    i <- which(sm$Code == code)
    expect_identical(sm[["Suggested action"]][i], want[[code]])
    expect_true(paste(6L + i, sa) %in% wrapped)
  }
  expect_identical(sm[["Rows affected"]][sm$Code == "CROSSREF_RDI_NOT_IN_TIMESERIES"], "1")
  # Its Description is the finding's own text, not the glossary's (the row it
  # was found on and the finding make one Summary row).
  expect_identical(sm$Description[sm$Code == "CROSSREF_RDI_NOT_IN_TIMESERIES"],
                   cr$description[cr$flag == "rdi_meta_not_in_ts"])
  expect_match(cr$description[cr$flag == "rdi_meta_not_in_ts"],
               "^1 identifier in Metadata has no measurements in the time series sheet[.]\n")
  md <- openxlsx::read.xlsx(wbp, "METADATA", sep.names = " ")
  expect_match(md[["_FLAGS_"]][2], "CROSSREF_RDI_NOT_IN_TIMESERIES", fixed = TRUE)
  expect_false(grepl(" Fix: ", md[["_FLAGS_"]][2], fixed = TRUE))

  # The PDF: built, each cell as the table writes it, the crossref one over
  # several lines with its advice from a line of its own.
  expect_length(list.files(out, "-report[.]pdf$", recursive = TRUE), 1L)
  tex <- paste(readLines(list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE)[1],
                         warn = FALSE), collapse = "\n")
  # Neither is cut (.pdf_cut_issue): every line of each is a row of the table.
  for (code in names(want)) {
    shown <- .pdf_cut_issue(fl$detail[fl$flag_code == code], code)
    expect_identical(shown, fl$detail[fl$flag_code == code])
    l <- .latex_finding_lines(latex_break_at_underscore(shown))
    expect_gt(length(l), 2L)
    for (x in l) expect_match(tex, paste0(" & ", x, "\\\\"), fixed = TRUE)
  }
  # The advice from a row of its own, its last line the added bullet, wrapping
  # under its text.
  expect_match(tex, " &  &  & Fix: ", fixed = TRUE)
  expect_match(tex, paste0(" &  &  & \\hangindent=1em\\hangafter=1\\makebox[1em][l]{•}One more line, ",
                           "50\\% \\& \\$x\\_\\allowbreak{}1\\\\"), fixed = TRUE)
})
