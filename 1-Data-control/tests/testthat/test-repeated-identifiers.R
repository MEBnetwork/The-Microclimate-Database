# Repeated identifiers: why an identifier is on several Metadata rows, and the
# names of unmatched identifiers (campaign_split.R, validate_crossref.R).

# A Metadata sheet: one row per entry of `ids`, with its period and site.
ri_meta <- function(ids, start, end, site = paste0("S", seq_along(ids)), code = "T1", meta_id = seq_along(ids)) {
  s <- as.Date(start); e <- as.Date(end)
  data.frame(meta_id = meta_id, Site_id = site, Raw_data_identifier = ids, Sensor_code = code,
             Start_date_year = as.integer(format(s, "%Y")), Start_date_month = as.integer(format(s, "%m")),
             Start_date_day = as.integer(format(s, "%d")), End_date_year = as.integer(format(e, "%Y")),
             End_date_month = as.integer(format(e, "%m")), End_date_day = as.integer(format(e, "%d")),
             stringsAsFactors = FALSE)
}
# Daily readings of one identifier between two dates.
ri_ts <- function(id, from, to, value = NULL) {
  d <- seq(as.Date(from), as.Date(to), by = "day")
  data.frame(Raw_data_identifier = id, Year = as.integer(format(d, "%Y")), Month = as.integer(format(d, "%m")),
             Day = as.integer(format(d, "%d")), `Time (24H)` = "12:00:00",
             clim_ts_values = if (is.null(value)) round(sin(seq_along(d) / 5) * 10, 2) else value,
             check.names = FALSE, stringsAsFactors = FALSE)
}
ri_sheets <- function(meta, ...) list(Metadata = meta, `Raw time series data` = rbind(...))
kinds <- function(sh) vapply(.campaign_cases(sh), `[[`, "", "kind")

test_that("one logger used in two campaigns is told apart from the other repeats", {
  campaigns <- ri_sheets(ri_meta(c("L1", "L1"), c("2012-11-08", "2013-06-01"), c("2013-05-18", "2014-04-29")),
                         ri_ts("L1", "2012-11-08", "2013-05-18"), ri_ts("L1", "2013-06-01", "2014-04-29"))
  cs <- .campaign_cases(campaigns)
  expect_identical(cs[[1]]$kind, "campaigns")
  # Every campaign its own name, the first too, in date order.
  expect_identical(vapply(cs[[1]]$plan, `[[`, "", "new"), c("L1_1", "L1_2"))
  expect_identical(vapply(cs[[1]]$plan, function(p) nrow(p$ts), 1L), c(192L, 333L))
  expect_identical(vapply(cs[[1]]$plan, `[[`, 1L, "meta_row"), c(1L, 2L))

  same <- ri_sheets(ri_meta(c("L1", "L1"), c("2012-11-08", "2012-11-08"), c("2013-05-18", "2013-05-18"),
                            site = c("A", "A")), ri_ts("L1", "2012-11-08", "2013-05-18"))
  expect_identical(kinds(same), "meta_id_only")
  twice <- ri_sheets(ri_meta(c("L1", "L1"), c("2012-11-08", "2012-11-08"), c("2013-05-18", "2013-05-18")),
                     ri_ts("L1", "2012-11-08", "2013-05-18"))
  expect_identical(kinds(twice), "same_dates")
  overlap <- ri_sheets(ri_meta(c("L1", "L1"), c("2012-11-08", "2013-01-01"), c("2013-05-18", "2014-04-29")),
                       ri_ts("L1", "2012-11-08", "2014-04-29"))
  expect_identical(kinds(overlap), "overlap")
  # Readings in the gap between the campaigns: not settled by the file.
  outside <- ri_sheets(ri_meta(c("L1", "L1"), c("2012-11-08", "2013-06-01"), c("2013-05-18", "2014-04-29")),
                       ri_ts("L1", "2012-11-08", "2014-04-29"))
  expect_identical(kinds(outside), "outside")
  # Two values at one moment: probably two sensors, not two campaigns.
  two <- ri_sheets(ri_meta(c("L1", "L1"), c("2012-11-08", "2013-06-01"), c("2013-05-18", "2014-04-29")),
                   ri_ts("L1", "2012-11-08", "2013-05-18"), ri_ts("L1", "2013-06-01", "2014-04-29"),
                   ri_ts("L1", "2013-06-01", "2013-06-10", value = 99))
  expect_identical(kinds(two), "two_values")
})

test_that("a campaign without readings, readings without a date and another spelling are told apart", {
  # The second campaign's measurements are not in the file. This is why a
  # repeated row is never removed: it may stand for a sensor whose measurements
  # are missing from the file. The bullet says the row has no measurements in
  # the file, instead of counting 0 measurements outside its dates.
  m <- ri_meta(c("L1", "L1"), c("2012-11-08", "2013-06-01"), c("2013-05-18", "2014-04-29"), site = c("1N", "10N"))
  sh <- ri_sheets(m, ri_ts("L1", "2012-11-08", "2013-05-18"))
  expect_identical(kinds(sh), "no_readings")
  txt <- .dup_key_description(.campaign_cases(sh))
  expect_match(txt, paste("2013-06-01 to 2014-04-29 (site 10N); the row for 2013-06-01 to 2014-04-29",
                          "(site 10N) has no measurements in the file"), fixed = TRUE)
  expect_false(grepl("0 measurements", txt, fixed = TRUE))
  # One reading outside, and one without a complete date: counted apart, singular.
  # (2013-05-19 is within a day of the first campaign, so it counts as inside.)
  sh <- ri_sheets(m, ri_ts("L1", "2012-11-08", "2013-05-20"), ri_ts("L1", "2013-06-01", "2014-04-29"))
  sh$`Raw time series data`$Year[5] <- NA
  expect_identical(kinds(sh), "outside")
  expect_match(.dup_key_description(.campaign_cases(sh)),
               "; 1 measurement outside these dates and 1 measurement without a complete date",
               fixed = TRUE)
  # Some readings carry the identifier in other capitals: the rename would miss them.
  sh <- ri_sheets(m, ri_ts("L1", "2012-11-08", "2013-05-18"), ri_ts("L1", "2013-06-01", "2014-04-29"),
                  ri_ts("l1", "2014-04-01", "2014-04-29"))
  expect_identical(kinds(sh), "spelling")
  # A Species details sheet that names the identifier holds no readings.
  sh <- ri_sheets(m, ri_ts("L1", "2012-11-08", "2013-05-18"), ri_ts("L1", "2013-06-01", "2014-04-29"))
  sh$`Species details` <- data.frame(Raw_data_identifier = c("L1", "L1"), Species_name = c("A b", "C d"),
                                     stringsAsFactors = FALSE)
  expect_identical(kinds(sh), "campaigns")
})

test_that("what clean found keeps the question back: two values at one moment, no time of day", {
  # Clean judges both on the whole logger; split, they could be Critical for one
  # campaign, so the submitter settles them first.
  sh <- ri_sheets(ri_meta(c("L1", "L1"), c("2012-11-08", "2013-06-01"), c("2013-05-18", "2014-04-29")),
                  ri_ts("L1", "2012-11-08", "2013-05-18"), ri_ts("L1", "2013-06-01", "2014-04-29"))
  expect_identical(vapply(.campaign_cases(sh, list(conflict = integer(0), no_time = character(0))),
                          `[[`, "", "kind"), "campaigns")
  cs <- .campaign_cases(sh, list(conflict = c(L1 = 12L), no_time = character(0)))
  expect_identical(cs[[1]]$kind, "two_values")
  f <- .dup_key_finding(cs)
  expect_match(f$description, "One logger used in several campaigns, but some moments have two different values (1):",
               fixed = TRUE)
  expect_match(f$description, paste("On the time series sheet, L1 has two measurements with different values at",
                                    "the same date and time 12 times, out of 525 measurements."), fixed = TRUE)
  expect_identical(f$advice, paste("Settle those first (see the finding TS_VALUE_CONFLICT). Then give each",
                                   "campaign its own Raw_data_identifier; after you upload the corrected file, the",
                                   "app can do that on the Review tab."))
  expect_false(grepl("two sensors", f$description, fixed = TRUE))
  # At a quarter or more of the measurements: two sensors (n_conf / measurements >= 0.25).
  f <- .dup_key_finding(.campaign_cases(sh, list(conflict = c(L1 = 300L), no_time = character(0))))
  expect_match(f$description, paste("Same Raw_data_identifier on several rows, and often two measurements with",
                                    "different values at the same date and time (1):"), fixed = TRUE)
  # The only kind: its line without its prefix.
  expect_identical(f$advice, paste("One sensor cannot record two values at one moment, so these are probably",
                                   "two sensors stored under one Raw_data_identifier. Give each sensor its own",
                                   "Raw_data_identifier, in Metadata and in its measurements."))
  cs <- .campaign_cases(sh, list(conflict = integer(0), no_time = "L1"))
  expect_identical(cs[[1]]$kind, "no_time")
  f <- .dup_key_finding(cs)
  expect_match(f$description, "One logger used in several campaigns, but some measurements have no time of day (1):",
               fixed = TRUE)
  expect_identical(f$advice, paste("Add the times first. Then give each campaign its own Raw_data_identifier;",
                                   "after you upload the corrected file, the app can do that on the Review tab."))
  expect_length(detect_campaign_split(sh, cases = cs), 0L)
  # From the state, as the check reads it.
  st <- list(ts_conflict_results = list(D = list(residual = data.table::data.table(
               rdi = c("L1", "L1", "L1 "), stamp = c("a", "a", "b")))),
             cadence_results = list(D = list(rdi_stats = data.table::data.table(
               rdi = c("L1", "L2"), is_time_artifact = c(FALSE, TRUE)))))
  fz <- .campaign_frozen(st, "D")
  expect_identical(fz$conflict, c(L1 = 2L))
  expect_identical(fz$no_time, "L2")
  expect_identical(.campaign_frozen(list(), "D"), list(conflict = integer(0), no_time = character(0)))
})

test_that("a logger with several Sensor_codes used in two campaigns is counted once and told to split campaigns", {
  m <- ri_meta(c("L1", "L1", "L1", "L1"), c("2012-11-08", "2012-11-08", "2013-06-01", "2013-06-01"),
               c("2013-05-18", "2013-05-18", "2014-04-29", "2014-04-29"), code = c("T1", "T2", "T1", "T2"),
               site = c("A", "A", "B", "B"))
  sh <- ri_sheets(m, ri_ts("L1", "2012-11-08", "2013-05-18"), ri_ts("L1", "2013-06-01", "2014-04-29"))
  expect_identical(kinds(sh), c("several_codes", "several_codes"))
  f <- .dup_key_finding(.campaign_cases(sh))
  expect_match(f$description, "^1 Raw_data_identifier appears on more than one row of the Metadata sheet\\.")
  # One bullet for the logger, naming its Sensor_codes, "Metadata rows".
  expect_match(f$description, paste0(.BULLET, "Raw_data_identifier L1 with Sensor_codes T1 and T2: 2 Metadata rows each, ",
                                     "2012-11-08 to 2013-05-18 (site A) and 2013-06-01 to 2014-04-29 (site B)"),
               fixed = TRUE)
  expect_identical(lengths(regmatches(f$description, gregexpr("L1 with", f$description, fixed = TRUE))), 1L)
  expect_identical(f$advice, paste("If the logger was used in several campaigns, give each campaign its own",
                                   "Raw_data_identifier, in Metadata and in the measurements of its period."))
})

test_that("readings on the day one campaign ends and the next starts are not called outside", {
  # A logger that is read out and set out again on the same day (e.g., one
  # campaign ends on 2023-07-15 and the next starts that day).
  m <- ri_meta(c("L1", "L1"), c("2023-06-01", "2023-07-15"), c("2023-07-15", "2023-09-30"), site = c("A", "B"))
  sh <- ri_sheets(m, ri_ts("L1", "2023-06-01", "2023-09-30"))
  expect_identical(kinds(sh), "shared_day")
  f <- .dup_key_finding(.campaign_cases(sh))
  # The whole layout.
  expect_identical(f$description, paste0(
    "1 Raw_data_identifier appears on more than one row of the Metadata sheet. The measurements link to ",
    "Metadata by Raw_data_identifier alone, so the check cannot tell which row they belong to.\n",
    "One logger used in several campaigns, with measurements on the day one campaign ends and the next ",
    "starts (1):\n",
    .BULLET, "Raw_data_identifier L1: 2 Metadata rows, 2023-06-01 to 2023-07-15 (site A) and 2023-07-15 to 2023-09-30 ",
    "(site B); 1 measurement on 2023-07-15"))
  # With our suggestion, verbatim.
  expect_identical(f$advice, paste("Give each campaign its own Raw_data_identifier, and put the measurements of",
                                   "the shared day with one of the two campaigns, or leave them out. We suggest",
                                   "that measurements on the day one campaign ends and the next starts belong to",
                                   "the earlier campaign: put them under the Raw_data_identifier of the earlier",
                                   "campaign. The app can do both: answer the questions on the Review tab."))
  expect_false(grepl("outside these dates", f$description, fixed = TRUE))
  # The shared-day case gets the campaign question: the campaign counts leave
  # the shared day's reading out, and n_shared and shared_days say how many
  # there are and on which day.
  det <- detect_campaign_split(sh)
  expect_length(det, 1L)
  expect_identical(det[[1]]$n_shared, 1L)
  expect_identical(det[[1]]$shared_days, "2023-07-15")
  expect_identical(det[[1]]$campaigns$readings, c(44L, 77L))
  expect_identical(det[[1]]$campaigns$identifier, c("L1_1", "L1_2"))
  # With readings really outside as well, both are said.
  sh <- ri_sheets(m, ri_ts("L1", "2023-06-01", "2023-10-02"))
  expect_identical(kinds(sh), "outside")
  expect_match(.dup_key_description(.campaign_cases(sh)),
               paste("; 1 measurement outside these dates and 1 measurement on 2023-07-15, the day one",
                     "campaign ends and the next starts"), fixed = TRUE)
  # Several shared days read in the plural.
  m3 <- ri_meta(c("L1", "L1", "L1"), c("2023-06-01", "2023-07-15", "2023-08-15"),
                c("2023-07-15", "2023-08-15", "2023-09-30"), site = c("A", "B", "C"))
  txt3 <- .dup_key_description(.campaign_cases(ri_sheets(m3, ri_ts("L1", "2023-06-01", "2023-09-30"))))
  expect_match(txt3, "(site C); 2 measurements on 2023-07-15 and 2023-08-15", fixed = TRUE)
})

test_that("what clean found holds the shared-day question back, as it does the campaign question", {
  # Two values at one moment, or no time of day, are judged on the whole logger
  # in clean; split into campaigns they could block.
  m <- ri_meta(c("L1", "L1"), c("2023-06-01", "2023-07-15"), c("2023-07-15", "2023-09-30"), site = c("A", "B"))
  sh <- ri_sheets(m, ri_ts("L1", "2023-06-01", "2023-09-30"))
  k <- function(fr) vapply(.campaign_cases(sh, fr), `[[`, "", "kind")
  expect_identical(k(list(conflict = c(L1 = 2L), no_time = character(0))), "two_values")
  expect_identical(k(list(conflict = integer(0), no_time = "L1")), "no_time")
  expect_length(detect_campaign_split(sh, frozen = list(conflict = integer(0), no_time = "L1")), 0L)
  expect_identical(k(list(conflict = integer(0), no_time = character(0))), "shared_day")
})

test_that("the shared-day answer places the day's readings, or leaves them out and moves the dates", {
  # With the earlier campaign, with the later one, or left out with the earlier
  # campaign ending the day before and the later one starting the day after. One
  # answer for the file.
  m <- ri_meta(c("L1", "L1"), c("2023-06-01", "2023-07-15"), c("2023-07-15", "2023-09-30"), site = c("A", "B"))
  sh <- ri_sheets(m, ri_ts("L1", "2023-06-01", "2023-09-30"))
  ap <- function(a) {
    if (is.environment(.transform_env)) .transform_env$records <- list()
    .apply_campaign_split(list(norm = list(DS = sh)), "L1", a)$norm$DS
  }
  n_of <- function(out, id) sum(out$`Raw time series data`$Raw_data_identifier == id)
  on_day <- function(out) {
    ts <- out$`Raw time series data`
    ts$Raw_data_identifier[ts$Month == 7L & ts$Day == 15L]
  }
  # Without the shared-day answer (or with a word it does not know) the logger
  # is left alone: a yes alone cannot say where that day goes.
  expect_identical(ap(NULL), sh)
  expect_identical(ap("sideways"), sh)

  # Every campaign renamed, the first too.
  e <- ap("earlier")
  expect_identical(e$Metadata$Raw_data_identifier, c("L1_1", "L1_2"))
  expect_identical(c(n_of(e, "L1_1"), n_of(e, "L1_2"), n_of(e, "L1")), c(45L, 77L, 0L))
  expect_identical(on_day(e), "L1_1")
  expect_identical(nrow(e$`Raw time series data`), nrow(sh$`Raw time series data`))
  tr <- get_transformations("DS")
  expect_match(tr$note[tr$sheet == "Raw time series data" & tr$canonical == "L1_1"],
               "its 45 measurements, 1 of them on 2023-07-15, which it shares with the campaign after", fixed = TRUE)
  expect_length(.campaign_cases(e), 0L)

  l <- ap("later")
  expect_identical(c(n_of(l, "L1_1"), n_of(l, "L1_2")), c(44L, 78L))
  expect_identical(on_day(l), "L1_2")
  tr <- get_transformations("DS")
  expect_match(tr$note[tr$sheet == "Raw time series data" & tr$canonical == "L1_2"],
               "its 78 measurements, 1 of them on 2023-07-15, which it shares with the campaign before", fixed = TRUE)
  expect_false(any(tr$stage == "campaign_shared_day"))
  expect_length(.campaign_cases(l), 0L)

  r <- ap("remove")
  expect_identical(nrow(r$`Raw time series data`), 121L)
  expect_identical(c(n_of(r, "L1_1"), n_of(r, "L1_2")), c(44L, 77L))
  expect_length(on_day(r), 0L)
  expect_identical(nrow(r$Metadata), 2L)
  expect_identical(c(r$Metadata$End_date_month[1], r$Metadata$End_date_day[1]), c(7L, 14L))
  expect_identical(c(r$Metadata$Start_date_month[2], r$Metadata$Start_date_day[2]), c(7L, 16L))
  # The rest of both rows as they were.
  expect_identical(r$Metadata$Start_date_day[1], m$Start_date_day[1])
  expect_identical(r$Metadata$End_date_day[2], m$End_date_day[2])
  tr <- get_transformations("DS")
  sd <- tr[tr$stage == "campaign_shared_day", , drop = FALSE]
  expect_identical(sort(sd$kind), c("coerce_value", "coerce_value", "drop_row"))
  expect_identical(sd$n_affected[sd$kind == "drop_row"], 1L)
  expect_match(sd$note[sd$kind == "drop_row"],
               "Left out the 1 measurement of L1 on 2023-07-15, the day one campaign ends and the next starts",
               fixed = TRUE)
  # "measurements", as the shared-day question says it.
  expect_match(sd$note[sd$kind == "coerce_value"][1], "claims the day whose measurements were left out", fixed = TRUE)
  # "a day shared between two campaigns".
  expect_identical(plain_stage_label("campaign_shared_day"),
                   "Left out the measurements of a day shared between two campaigns, as you chose")
  expect_false(any(grepl("reading", sd$note, fixed = TRUE)))
  expect_setequal(sd$canonical[sd$kind == "coerce_value"], c("2023-07-14", "2023-07-16"))
  expect_true("campaign_shared_day" %in% .STAGE_VOCABULARY)
  expect_length(.campaign_cases(r), 0L)
})

test_that("a moved date crosses a month and keeps the way the file writes it", {
  # Months and days written "08", "01": the moved date keeps two digits.
  m <- ri_meta(c("L1", "L1"), c("2023-06-01", "2023-08-01"), c("2023-08-01", "2023-09-30"))
  for (k in c("Start_date_month", "Start_date_day", "End_date_month", "End_date_day"))
    m[[k]] <- sprintf("%02d", m[[k]])
  sh <- ri_sheets(m, ri_ts("L1", "2023-06-01", "2023-09-30"))
  expect_identical(kinds(sh), "shared_day")
  if (is.environment(.transform_env)) .transform_env$records <- list()
  r <- .apply_campaign_split(list(norm = list(DS = sh)), "L1", "remove")$norm$DS
  expect_identical(c(r$Metadata$End_date_month[1], r$Metadata$End_date_day[1]), c("07", "31"))
  expect_identical(c(r$Metadata$Start_date_month[2], r$Metadata$Start_date_day[2]), c("08", "02"))
  tr <- get_transformations("DS")
  expect_true("End_date_month, End_date_day" %in% tr$column[tr$stage == "campaign_shared_day"])
})

test_that("the shared-day answer is checked, and is part of what a build must match", {
  expect_error(mdb_config(tempdir(), tempdir(), campaign_shared_day = "sideways"), "earlier")
  expect_error(mdb_config(tempdir(), tempdir(), campaign_shared_day = c("earlier", "later")), "earlier")
  expect_null(mdb_config(tempdir(), tempdir())$campaign_shared_day)
  cfg <- mdb_config(tempdir(), tempdir(), campaign_split = "L1", campaign_shared_day = "remove")
  expect_identical(cfg$campaign_shared_day, "remove")
  expect_identical(.mdb_resume_inputs(cfg, paths = character(0))$campaign_shared_day, "remove")
  expect_false("campaign_shared_day" %in% .MDB_CLEAN_KEYS)
  expect_true("campaign_shared_day" %in% names(.MDB_RESUME_LABELS))
})

test_that("Sensor_codes of one logger that repeat for different reasons get their own sentences", {
  # T1 and T2 in two campaigns, T3 in three: not one sentence that hides T3's
  # third campaign.
  m <- ri_meta(rep("TMS9", 7), c("2021-05-01", "2021-05-01", "2021-05-01", "2022-05-01", "2022-05-01",
                                  "2022-05-01", "2023-05-01"),
               c("2022-04-30", "2022-04-30", "2022-04-30", "2023-04-30", "2023-04-30", "2023-04-30",
                 "2024-04-30"), site = "S", code = c("T1", "T2", "T3", "T1", "T2", "T3", "T3"))
  txt <- .dup_key_description(.campaign_cases(ri_sheets(m, ri_ts("TMS9", "2021-05-01", "2024-04-30"))))
  expect_match(txt, "^1 Raw_data_identifier appears on more than one row of the Metadata sheet\\.")
  expect_match(txt, paste0(.BULLET, "Raw_data_identifier TMS9 with Sensor_codes T1 and T2: 2 Metadata rows each, ",
                           "2021-05-01 to 2022-04-30 (site S) and 2022-05-01 to 2023-04-30 (site S)\n"), fixed = TRUE)
  expect_match(txt, paste0(.BULLET, "Raw_data_identifier TMS9 with Sensor_code T3: 3 Metadata rows, 2021-05-01 to ",
                           "2022-04-30 (site S), 2022-05-01 to 2023-04-30 (site S) and 2023-05-01 to 2024-04-30 ",
                           "(site S)"), fixed = TRUE)
})

test_that("the counts are of identifiers, and the Findings tab shows the approved opening whole", {
  m <- ri_meta(c("A1", "A1", "B1", "B1", "C1", "C1", "D1", "D1", "D1", "D1"),
               c(rep("2012-11-08", 6), "2012-11-08", "2012-11-08", "2013-06-01", "2013-06-01"),
               c(rep("2013-05-18", 6), "2013-05-18", "2013-05-18", "2014-04-29", "2014-04-29"),
               site = c("x", "x", "y", "y", "z", "z", "w", "w", "w", "w"),
               code = c(rep("T1", 6), "T1", "T2", "T1", "T2"))
  sh <- ri_sheets(m, ri_ts("A1", "2012-11-08", "2013-05-18"))
  f <- .dup_key_finding(.campaign_cases(sh))
  txt <- f$description
  expect_match(txt, "^4 Raw_data_identifiers appear on more than one row of the Metadata sheet\\.")
  expect_match(txt, "\nDifferent meta_ids with otherwise identical metadata (3):\n", fixed = TRUE)
  expect_match(txt, "\nSame Raw_data_identifier and Sensor_code on several rows (1):\n", fixed = TRUE)
  # Two kinds: the opening line, then a numbered line each.
  expect_match(f$advice, paste0("^We found two kinds of problem with these identifiers:\n1[.] Different meta_ids ",
                                "with otherwise identical metadata: an extra row may describe"))
  expect_match(f$advice, "\n2. Same Sensor_code on several rows: if the logger was used in several campaigns",
               fixed = TRUE)
  # The Findings tab shows the opening whole, both sentences, and the
  # description without its advice, which the error table starts on a line of
  # its own.
  d <- paste0(txt, "\nFix: ", f$advice)
  det <- .app_finding_detail("CROSSREF_DUPLICATE_KEY", d)
  expect_match(det, paste0("^4 Raw_data_identifiers appear on more than one row of the Metadata sheet[.] ",
                           "The measurements link to Metadata by Raw_data_identifier alone, so the check ",
                           "cannot tell which row they belong to[.]\nDifferent meta_ids"))
  expect_identical(det, txt)
  expect_false(grepl("Fix:", det, fixed = TRUE))
})

test_that("the multi-sensor text agrees in number, and two sensors are never told to keep one copy", {
  md <- data.frame(meta_id = 1:3, Raw_data_identifier = "L8", Sensor_code = c("T_air", "T_soil", "SM"),
                   Microclimate_measurement = c("Temperature", "Temperature", "Soil moisture"),
                   stringsAsFactors = FALSE)
  ts <- data.frame(Raw_data_identifier = "L8", Year = 2020L, Month = 6L, Day = 1:5, Time = "12:00:00",
                   T1 = 1:5 + 0.5, T2 = 2:6 + 0.25, Soil_moisture_raw = 1500 + 1:5)
  res <- validate_crossref(list(Metadata = md, `Raw time series data` = ts), "D")
  f <- res$flags[res$flags$flag == "rdi_multisensor_unresolved", ]
  expect_match(f$description, paste("Sensor_codes 'T_air', 'T_soil' and 'SM' have no timeseries column of",
                                    "the same name; the columns 'Soil_moisture_raw', 'T1' and 'T2' have no",
                                    "Sensor_code."), fixed = TRUE)
  res <- data.table::data.table(rdi = "AB1_st", stamp = sprintf("2020|12|%02d|02:00:00", 1:25),
                                value_col = "clim_ts_values", n_distinct = 2L, spread = 0.03, vmax = 5,
                                n_stamps = 1L, sample = "5 and 4.97")
  f <- .tcs_build_flag(res, "CRITICAL", rows_per_rdi = data.table::data.table(rdi = "AB1_st", rows = 50L))
  expect_match(f$description, "two sensors stored under one identifier", fixed = TRUE)
  expect_false(grepl("same measurement recorded twice", f$description, fixed = TRUE))
  # The advice for the file names the case (test-own-fix.R).
  expect_match(f$suggestion, "Two sensors stored under one identifier: AB1_st.", fixed = TRUE)
  expect_match(f$suggestion, "Keep both: give each sensor its own identifier", fixed = TRUE)
  expect_false(grepl("one copy can be kept", f$suggestion, fixed = TRUE))
  expect_match(.FLAG_GLOSSARY$TS_VALUE_CONFLICT$suggestion, "^If the finding says two sensors seem to share")
})

test_that("touching campaigns are split when no reading falls on the shared day", {
  # One campaign ends the day before the next starts: with the tolerance, the
  # readings still fall in exactly one period.
  sh <- ri_sheets(ri_meta(c("L1", "L1"), c("2020-01-01", "2020-03-02"), c("2020-03-01", "2020-05-01")),
                  ri_ts("L1", "2020-01-01", "2020-03-01"), ri_ts("L1", "2020-03-02", "2020-05-01"))
  expect_identical(kinds(sh), "campaigns")
})

test_that("a new name never takes one the file already uses", {
  sh <- ri_sheets(ri_meta(c("L1", "L1", "L1_2"), c("2012-11-08", "2013-06-01", "2012-11-08"),
                          c("2013-05-18", "2014-04-29", "2013-05-18"), code = c("T1", "T1", "T2")),
                  ri_ts("L1", "2012-11-08", "2013-05-18"), ri_ts("L1", "2013-06-01", "2014-04-29"),
                  ri_ts("L1_2", "2012-11-08", "2013-05-18"))
  cs <- .campaign_cases(sh)
  # The letter fallback is kept for a clash.
  expect_identical(vapply(cs[[1]]$plan, `[[`, "", "new"), c("L1_1", "L1_2a"))
  # The advice's example names are the ones the app would give.
  expect_match(.dup_key_finding(cs)$advice, "(for example L1_1 and L1_2a)", fixed = TRUE)
})

test_that("the finding names the rows by their dates and the likely reason, and never says to delete", {
  sh <- ri_sheets(ri_meta(c("L1", "L1", "L2", "L2"), c("2012-11-08", "2013-06-01", "2012-11-08", "2012-11-08"),
                          c("2013-05-18", "2014-04-29", "2013-05-18", "2013-05-18"), site = c("1N", "10N", "A", "A")),
                  ri_ts("L1", "2012-11-08", "2013-05-18"), ri_ts("L1", "2013-06-01", "2014-04-29"),
                  ri_ts("L2", "2012-11-08", "2013-05-18"))
  f <- .dup_key_finding(.campaign_cases(sh))
  # The whole texts.
  expect_identical(f$description, paste0(
    "2 Raw_data_identifiers appear on more than one row of the Metadata sheet. The measurements link to ",
    "Metadata by Raw_data_identifier alone, so the check cannot tell which row they belong to.\n",
    "Same Raw_data_identifier for periods that follow each other, so one logger used in several campaigns (1):\n",
    # "Metadata rows" in every bullet that counts rows, the exact copy's too.
    .BULLET, "Raw_data_identifier L1: 2 Metadata rows, 2012-11-08 to 2013-05-18 (site 1N) and 2013-06-01 to ",
    "2014-04-29 (site 10N)\n",
    "Different meta_ids with otherwise identical metadata (1):\n",
    .BULLET, "Raw_data_identifier L2: 2 Metadata rows"))
  expect_identical(f$advice, paste0(
    "We found two kinds of problem with these identifiers:\n",
    "1. One logger in several campaigns: give each campaign its own Raw_data_identifier (for example L1_1 and ",
    "L1_2), in Metadata and in the measurements of its period. The app can do this for you: answer the ",
    "question on the Review tab.\n",
    "2. Different meta_ids with otherwise identical metadata: an extra row may describe another sensor whose ",
    "measurements are missing from the file. If so, give that row the sensor's own Raw_data_identifier and add ",
    "its measurements. If not, remove the duplicated row(s)."))
  expect_false(grepl("delete|keep only one|—", f$description, ignore.case = TRUE))
  expect_false(grepl(" Fix: ", f$description, fixed = TRUE))
  expect_false(grepl("readings", paste(f$description, f$advice), fixed = TRUE))

  res <- validate_crossref(sh, "D")
  fl <- res$flags[res$flags$flag == "duplicate_key", ]
  expect_identical(fl$severity, "CRITICAL")
  expect_identical(fl$description, f$description)
  expect_identical(fl$suggestion, f$advice)
  # Every repeated identifier, for the app's list under the finding.
  expect_identical(res$dup_key, c("Raw_data_identifier L1: 2 Metadata rows, 2012-11-08 to 2013-05-18 (site 1N) and 2013-06-01 to 2014-04-29 (site 10N)",
                                  "Raw_data_identifier L2: 2 Metadata rows"))
})

test_that("at most ten identifiers are shown, the rest counted, and the app lists them all", {
  ids <- sprintf("C%02d", 1:12)
  m <- do.call(rbind, lapply(ids, function(i) ri_meta(c(i, i), c("2012-11-08", "2013-06-01"),
                                                     c("2013-05-18", "2014-04-29"))))
  m <- rbind(m, ri_meta(c("E", "E"), "2019-05-19", "2020-10-24", site = "A"))
  m$meta_id <- seq_len(nrow(m))
  ts <- c(lapply(ids, function(i) rbind(ri_ts(i, "2012-11-08", "2013-05-18"), ri_ts(i, "2013-06-01", "2014-04-29"))),
          list(ri_ts("E", "2019-05-19", "2020-10-24")))
  sh <- list(Metadata = m, `Raw time series data` = do.call(rbind, ts))
  f <- .dup_key_finding(.campaign_cases(sh))
  l <- strsplit(f$description, "\n", fixed = TRUE)[[1]]
  expect_identical(sum(startsWith(l, .BULLET)), 10L)
  # The ten bullets shown are shared out across the kinds, one per kind in turn
  # (.bullet_groups), so the lone exact copy is not hidden behind the campaigns.
  expect_true(paste0(.BULLET, "Raw_data_identifier E: 2 Metadata rows") %in% l)
  expect_identical(l[length(l)], "and 3 more, all listed under this finding.")
  expect_match(f$description, "several campaigns (12):", fixed = TRUE)
  expect_length(f$lines, 13L)
  expect_identical(f$lines[13], "Raw_data_identifier E: 2 Metadata rows")

  # The app's list under the finding: every line, on the Metadata sheet.
  st <- list(norm = list(D = sh), crossref_results = list(D = validate_crossref(sh, "D")))
  ctx <- .flag_context_for(st, "D", codes = "CROSSREF_DUPLICATE_KEY")
  expect_identical(ctx$code, "CROSSREF_DUPLICATE_KEY")
  expect_identical(ctx$n, 13L)
  hit <- .app_flag_context(ctx, "METADATA", "CROSSREF_DUPLICATE_KEY")
  expect_identical(hit$examples, f$lines)
  expect_true("CROSSREF_DUPLICATE_KEY" %in% .APP_CONTEXT_CODES)
})

test_that("each kind's bullet says what the spec's examples show", {
  m <- ri_meta(c("G", "G"), "2019-05-19", "2020-10-24")
  m$Latitude <- c(50.1, 50.2); m$Longitude <- c(4.1, 4.2); m$Site_id <- "A"
  expect_match(.dup_key_description(.campaign_cases(ri_sheets(m, ri_ts("G", "2019-05-19", "2020-10-24")))),
               paste0("\n", .BULLET, "Raw_data_identifier G: 2 Metadata rows, both 2019-05-19 to 2020-10-24, with different ",
                      "Latitude and Longitude$"))
  # A row without a complete end date.
  n <- ri_meta(c("N", "N"), c("2012-11-08", "2013-06-01"), c("2013-05-18", "2014-04-29"))
  n$End_date_day[2] <- NA
  f <- .dup_key_finding(.campaign_cases(ri_sheets(n, ri_ts("N", "2012-11-08", "2014-04-29"))))
  expect_match(f$description, paste0("\n", .BULLET, "Raw_data_identifier N: 2 Metadata rows, one without a complete end date$"))
  expect_match(f$description, "a row has no complete start or end date (1):", fixed = TRUE)
  # Periods that overlap: "Metadata rows".
  o <- ri_meta(c("L1", "L1"), c("2012-11-08", "2013-01-01"), c("2013-05-18", "2014-04-29"))
  ot <- .dup_key_description(.campaign_cases(ri_sheets(o, ri_ts("L1", "2012-11-08", "2014-04-29"))))
  expect_true(endsWith(ot, paste0("\n", .BULLET, "Raw_data_identifier L1: 2 Metadata rows, 2012-11-08 to ",
                                  "2013-05-18 (site S1) and 2013-01-01 to 2014-04-29 (site S2)")))
  # Another spelling on the time series sheet, the space said in words.
  s <- ri_meta(c("L1", "L1"), c("2012-11-08", "2013-06-01"), c("2013-05-18", "2014-04-29"))
  sh <- ri_sheets(s, ri_ts("L1", "2012-11-08", "2013-05-18"), ri_ts("L1", "2013-06-01", "2014-04-29"),
                  ri_ts("l1", "2014-04-01", "2014-04-10"), ri_ts("L1 ", "2014-04-11", "2014-04-20"))
  f <- .dup_key_finding(.campaign_cases(sh))
  expect_match(f$description, paste0(.BULLET, "Raw_data_identifier L1: also written 'l1' and 'L1 ' (with a ",
                                     "trailing space) on the time series sheet"), fixed = TRUE)
  expect_identical(f$advice, paste("Write the Raw_data_identifier exactly the same way on both sheets, capitals",
                                   "and spaces included. After you upload the corrected file, the app can settle",
                                   "the repeated rows."))
  # Periods that overlap.
  o <- ri_sheets(ri_meta(c("L1", "L1"), c("2012-11-08", "2013-01-01"), c("2013-05-18", "2014-04-29")),
                 ri_ts("L1", "2012-11-08", "2014-04-29"))
  f <- .dup_key_finding(.campaign_cases(o))
  expect_match(f$description, "Same Raw_data_identifier for periods that overlap (1):", fixed = TRUE)
  expect_identical(f$advice, paste("One sensor cannot be in two campaigns at the same time, so these are probably",
                                   "two sensors. Give each its own Raw_data_identifier, in Metadata and in its",
                                   "measurements."))
  # Two values at the same moment, with one example from the file.
  two <- ri_sheets(s, ri_ts("L1", "2012-11-08", "2013-05-18"), ri_ts("L1", "2013-06-01", "2014-04-29"),
                   ri_ts("L1", "2013-06-01", "2013-06-10", value = 99))
  f <- .dup_key_finding(.campaign_cases(two))
  expect_match(f$description, paste0(
    "2013-06-01 to 2014-04-29 (site S2). On the time series sheet, L1 has two measurements with different ",
    "values at the same date and time 10 times, out of 535 measurements. For example, both 1.99 and 99 on ",
    "2013-06-01 at 12:00:00."), fixed = TRUE)
  # The same example from what clean found (the widest spread of the identifier).
  fz <- list(conflict = c(L1 = 10L), no_time = character(0),
             example = data.frame(rdi = "L1", stamp = "2013|6|1|12:00:00", value_col = "clim_ts_values"))
  expect_match(.dup_key_description(.campaign_cases(two, fz)),
               "10 times, out of 535 measurements. For example, both 1.99 and 99 on 2013-06-01 at 12:00:00.",
               fixed = TRUE)
  st <- list(ts_conflict_results = list(D = list(residual = data.table::data.table(
    rdi = c("L1", "L1"), stamp = c("2013|6|1|12:00:00", "2013|6|2|12:00:00"), value_col = "clim_ts_values",
    spread = c(97.01, 1)))))
  expect_identical(.campaign_frozen(st, "D")$example$stamp, "2013|6|1|12:00:00")
  # The repeated-identifier finding (CROSSREF_DUPLICATE_KEY) quotes one moment
  # at which an identifier has two different values at the same date and time.
  # The example is read from the cleaned sheet. The cleaning step (CLEAN) can
  # set the measurements of such a moment to NA, and the example is then read
  # from the sheets as submitted, where the time can be written another way
  # (e.g., "12" for 12:00:00). The example still gives 12:00:00.
  cleaned <- two
  hit <- cleaned$`Raw time series data`$Year == 2013L & cleaned$`Raw time series data`$Month == 6L &
    cleaned$`Raw time series data`$Day == 1L
  cleaned$`Raw time series data`$clim_ts_values[hit] <- NA
  orig <- two
  orig$`Raw time series data`$`Time (24H)` <- "12"
  st$norm_orig <- list(D = orig)
  fz2 <- .campaign_frozen(st, "D")
  fz2$conflict <- c(L1 = 10L)
  expect_identical(fz2$orig, orig)
  expect_match(.dup_key_description(.campaign_cases(cleaned, fz2)),
               "For example, both 1.99 and 99 on 2013-06-01 at 12:00:00.", fixed = TRUE)
  # Without them, the count alone.
  fz2$orig <- NULL
  txt <- .dup_key_description(.campaign_cases(cleaned, fz2))
  expect_match(txt, "the same date and time 10 times, out of 535 measurements.", fixed = TRUE)
  expect_false(grepl("For example", txt, fixed = TRUE))
  # One moment reads "once".
  fz2$conflict <- c(L1 = 1L); fz2$orig <- orig
  expect_match(.dup_key_description(.campaign_cases(cleaned, fz2)),
               "at the same date and time once, out of 535 measurements. For example", fixed = TRUE)
})

test_that("an unmatched name points to the same sensor written another way", {
  sh <- list(Metadata = ri_meta(c("L1_Soil moisture", "L1_T1"), "2020-01-01", "2020-02-01"),
             `Raw time series data` = rbind(ri_ts("L1_Soil_moisture_raw", "2020-01-01", "2020-02-01"),
                                            ri_ts("L1_T1", "2020-01-01", "2020-02-01")))
  res <- validate_crossref(sh, "D")
  a <- res$flags[res$flags$flag == "rdi_ts_not_in_meta", ]
  b <- res$flags[res$flags$flag == "rdi_meta_not_in_ts", ]
  # The texts.
  expect_identical(a$description, paste(
    "1 identifier on the time series sheet has no row in Metadata.",
    "Each looks like a Metadata identifier written another way:",
    "• L1_Soil_moisture_raw (Metadata: L1_Soil moisture)", sep = "\n"))
  expect_identical(a$suggestion, "If they are the same sensor, use one identifier for it in both sheets.")
  expect_identical(b$description, paste(
    "1 identifier in Metadata has no measurements in the time series sheet.",
    "Each looks like an identifier on the time series sheet written another way:",
    "• L1_Soil moisture (time series sheet: L1_Soil_moisture_raw)", sep = "\n"))
  expect_identical(b$suggestion, "If they are the same sensor, use one identifier for it in both sheets.")
  expect_identical(b$severity, "CRITICAL")
  # No hint when two names could be meant.
  sh$`Raw time series data` <- rbind(sh$`Raw time series data`, ri_ts("L1_Soil_moisture_vwc", "2020-01-01", "2020-02-01"))
  res <- validate_crossref(sh, "D")
  b <- res$flags[res$flags$flag == "rdi_meta_not_in_ts", ]
  expect_identical(b$description, paste(
    "1 identifier in Metadata has no measurements in the time series sheet.",
    "• L1_Soil moisture", sep = "\n"))
})

test_that("an identifier with two values at most of its moments reads as two sensors", {
  res <- data.table::data.table(rdi = "AB1_st", stamp = sprintf("2020|12|%02d|02:00:00", 1:20),
                                value_col = "clim_ts_values", n_distinct = 2L, spread = 0.4, vmax = 5,
                                n_stamps = 1L, sample = "5 and 4.6")
  f <- .tcs_build_flag(res, "CRITICAL", rows_per_rdi = data.table::data.table(rdi = "AB1_st", rows = 40L))
  expect_match(f$description, "Many moments of AB1_st have two different values", fixed = TRUE)
  expect_match(f$description, "two sensors stored under one identifier", fixed = TRUE)
  expect_match(f$description, "Give each sensor its own identifier, with its own Metadata row.", fixed = TRUE)
  # A sheet with a column per sensor has one row per column: moments are
  # counted, not rows.
  w <- data.table::data.table(rdi = "LW", stamp = rep(sprintf("2020|12|%02d|02:00:00", 1:70), each = 4L),
                              value_col = rep(c("T1", "T2", "T3", "T4"), 70L), n_distinct = 2L,
                              spread = 0.4, vmax = 5, n_stamps = 1L, sample = "5 and 4.6")
  f <- .tcs_build_flag(w, "CRITICAL", rows_per_rdi = data.table::data.table(rdi = "LW", rows = 1070L))
  expect_false(grepl("two sensors", f$description))
  # A few clashes in a long series are not two sensors.
  f <- .tcs_build_flag(res, "CRITICAL", rows_per_rdi = data.table::data.table(rdi = "AB1_st", rows = 4000L))
  expect_false(grepl("two sensors", f$description))
})

test_that("the Findings tab shows the check's own text for these findings", {
  d <- "2 identifiers are on more than one Metadata row. L1 is on 2 Metadata rows. Fix: something"
  for (code in c("CROSSREF_DUPLICATE_KEY", "CROSSREF_RDI_NOT_IN_METADATA",
                 "CROSSREF_RDI_NOT_IN_TIMESERIES", "TS_VALUE_CONFLICT"))
    expect_identical(.app_finding_detail(code, d), "2 identifiers are on more than one Metadata row. L1 is on 2 Metadata rows.")
  expect_null(.app_finding_detail("SCHEMA_EMPTY_COLUMN", d))
  # TS_VALUE_CONFLICT's first sentence is the general text's: not said twice.
  d2 <- paste("A sensor can only record one value at a given moment, so each Raw_data_identifier",
              "should have a single measurement per date and time. Here, 3 timestamps carry more",
              "than one value. Fix: something")
  expect_identical(.app_finding_detail("TS_VALUE_CONFLICT", d2),
                   "Here, 3 timestamps carry more than one value.")
})

test_that("the question offers exactly the campaign cases, and the confirmed rename touches nothing else", {
  sh <- ri_sheets(ri_meta(c("L1", "L1", "L2", "L2"), c("2012-11-08", "2013-06-01", "2012-11-08", "2012-11-08"),
                          c("2013-05-18", "2014-04-29", "2013-05-18", "2013-05-18"), site = c("1N", "10N", "A", "A")),
                  ri_ts("L1", "2012-11-08", "2013-05-18"), ri_ts("L1", "2013-06-01", "2014-04-29"),
                  ri_ts("L2", "2012-11-08", "2013-05-18"))
  det <- detect_campaign_split(sh)
  expect_identical(length(det), 1L)
  expect_identical(det[[1]]$id, "L1")
  expect_identical(det[[1]]$campaigns$identifier, c("L1_1", "L1_2"))
  expect_identical(det[[1]]$campaigns$readings, c(192L, 333L))

  if (is.environment(.transform_env)) .transform_env$records <- list()
  st <- .apply_campaign_split(list(norm = list(DS = sh)), c("L1", "L2"))
  out <- st$norm$DS
  # The first campaign is renamed too.
  expect_identical(out$Metadata$Raw_data_identifier, c("L1_1", "L1_2", "L2", "L2"))
  ts <- out$`Raw time series data`
  expect_identical(nrow(out$Metadata), 4L)
  expect_identical(nrow(ts), nrow(sh$`Raw time series data`))
  expect_identical(c(sum(ts$Raw_data_identifier == "L1_1"), sum(ts$Raw_data_identifier == "L1_2"),
                     sum(ts$Raw_data_identifier == "L1")), c(192L, 333L, 0L))
  expect_true(all(ts$Year[ts$Raw_data_identifier == "L1_2"] >= 2013))
  expect_true(all(as.Date(sprintf("%d-%02d-%02d", ts$Year, ts$Month, ts$Day))[ts$Raw_data_identifier == "L1_1"] <=
                    as.Date("2013-05-18")))
  # L2 (rows the same apart from meta_id) is not a campaign case: left alone.
  expect_identical(sum(ts$Raw_data_identifier == "L2"), nrow(ri_ts("L2", "2012-11-08", "2013-05-18")))
  expect_identical(sum(vapply(.transform_env$records, length, integer(1))) > 0, TRUE)
  # One record per sheet and campaign, so each count is its own.
  tr <- get_transformations("DS")
  tr <- tr[tr$stage == "campaign_split", , drop = FALSE]
  expect_setequal(tr$sheet, c("Metadata", "Raw time series data"))
  expect_identical(tr$n_affected[tr$sheet == "Raw time series data"], c(192L, 333L))
  expect_identical(tr$canonical[tr$sheet == "Metadata"], c("L1_1", "L1_2"))
  expect_identical(tr$note[1], paste("Gave the campaign from 2012-11-08 to 2013-05-18 (site 1N) its own",
                                     "Raw_data_identifier, L1_1, on its Metadata row and its 192 measurements.",
                                     "Confirmed by the submitter in the app."))
  expect_identical(plain_stage_label("campaign_split"),
                   "Gave each campaign of a logger its own Raw_data_identifier")
  # Answered and applied, the case is no longer asked about.
  expect_identical(length(detect_campaign_split(out)), 0L)
  # Nothing confirmed, nothing changed.
  expect_identical(.apply_campaign_split(list(norm = list(DS = sh)), character(0))$norm$DS, sh)
})

test_that("the campaign answer is part of what a build must match, but not of the clean", {
  cfg <- function(x) mdb_config(tempdir(), tempdir(), campaign_split = x)
  a <- .mdb_resume_inputs(cfg(c("L1", "L2")), paths = character(0))
  b <- .mdb_resume_inputs(cfg(c("L2", "L1")), paths = character(0))
  expect_identical(a$campaign_split, b$campaign_split)
  expect_false("campaign_split" %in% .MDB_CLEAN_KEYS)
  expect_true("campaign_split" %in% names(.MDB_RESUME_LABELS))
})

test_that("a name hint is not given for two different sensors that only share a start", {
  sh <- list(Metadata = ri_meta(c("Logr1", "Logr2"), "2020-01-01", "2020-02-01"),
             `Raw time series data` = rbind(ri_ts("Logr10", "2020-01-01", "2020-02-01"),
                                            ri_ts("Logr2", "2020-01-01", "2020-02-01")))
  res <- validate_crossref(sh, "D")
  expect_false(grepl("written another way|Metadata: |time series sheet: ",
                     paste(res$flags$description, collapse = " ")))
  expect_identical(res$unmatched$ts_kinds$kind, "none")
  # Punctuation alone is the same name.
  sh$`Raw time series data` <- rbind(ri_ts("Logr-1", "2020-01-01", "2020-02-01"),
                                     ri_ts("Logr2", "2020-01-01", "2020-02-01"))
  res <- validate_crossref(sh, "D")
  expect_match(res$flags$description[res$flags$flag == "rdi_meta_not_in_ts"],
               "\n• Logr1 (time series sheet: Logr-1)", fixed = TRUE)
})

test_that("sensors sharing one identifier: the finding names the Sensor_code and the column to match", {
  md <- data.frame(meta_id = 1:4, Raw_data_identifier = "L8", Sensor_code = c("T1", "T2", "T3", "Soil_moisture"),
                   Microclimate_measurement = c("Temperature", "Temperature", "Temperature", "Soil_moisture"),
                   stringsAsFactors = FALSE)
  ts <- data.frame(Raw_data_identifier = "L8", Year = 2021L, Month = 1L, Day = 1:5, `Time (24h)` = "12:00",
                   T1 = 1, T2 = 2, T3 = 3, Soil_moisture_raw = 900, check.names = FALSE)
  res <- validate_crossref(list(Metadata = md, `Raw time series data` = ts), "D")
  f <- res$flags[res$flags$flag == "rdi_multisensor_unresolved", ]
  expect_identical(f$severity, "CRITICAL")
  expect_match(f$description, paste("For L8: Sensor_code 'Soil_moisture' has no timeseries column of that name,",
                                    "and the column 'Soil_moisture_raw' has no Sensor_code: they are probably the",
                                    "same sensor, so give them the same name."), fixed = TRUE)
})

test_that("a confirmed campaign split goes through the check, the re-check and the build into the package", {
  # The one answer that rewrites submitter identifiers.
  skip_on_cran()
  dir <- withr::local_tempdir()
  out <- c(withr::local_tempdir(), withr::local_tempdir(), withr::local_tempdir())
  fx <- .two_campaign_xlsx(dir)
  L <- attr(fx, "logger")
  q <- function(x) suppressWarnings(suppressMessages(x))
  st <- q(run_pipeline(mdb_config(dir, out[1], validate_only = TRUE, reference_year = 2026L)))
  expect_identical(unname(st$verdicts), "FAIL")
  det <- st$campaign_detections$Camp
  expect_length(det, 1L)
  # Every campaign gets <id>_1, <id>_2, ....
  new_ids <- det[[1]]$campaigns$identifier
  expect_identical(new_ids, paste0(L, c("_1", "_2")))
  cfg <- mdb_config(dir, out[2], validate_only = TRUE, reference_year = 2026L, campaign_split = L)
  st2 <- q(run_revalidate(st$state_after_clean, cfg))
  expect_identical(unname(st2$verdicts), "PASS")
  expect_length(st2$campaign_detections, 0L)
  st3 <- q(run_build(st2, mdb_config(dir, out[3], reference_year = 2026L, campaign_split = L)))
  expect_identical(unname(st3$verdicts), "PASS")
  a <- st3$assembled[[1]]
  ids_in <- function(nm) { df <- a[[nm]]; as.character(df[[find_rdi_col(df)]]) }
  meta_nm <- names(a)[toupper(names(a)) == "METADATA"]
  ts_nm <- setdiff(names(a)[vapply(a, function(df) is.data.frame(df) && !is.na(find_rdi_col(df)), logical(1))],
                   meta_nm)
  expect_setequal(ids_in(meta_nm), new_ids)
  ts_ids <- unlist(lapply(ts_nm, ids_in))
  expect_true(all(ts_ids %in% new_ids))
  expect_identical(sum(ts_ids == new_ids[2]), attr(fx, "n_later"))
  expect_true(sum(ts_ids == new_ids[1]) > 0L)
  tr <- get_transformations("Camp")
  expect_true(all(new_ids %in% tr$canonical[tr$stage == "campaign_split"]))
  # The PDF is built: the stage's label names the Raw_data_identifier, and the
  # underscore in it must not stop xelatex in the corrections' heading.
  skip_if_not(nzchar(Sys.which("xelatex")), "no xelatex")
  expect_gt(length(list.files(out[3], "-report[.]pdf$", recursive = TRUE)), 0L)
})

test_that("a logger read out and set out again the same day is split through the check, re-check and build", {
  # The same-day campaign question, end to end on a real workbook: asked, held
  # back without the shared-day answer, applied with it, and the build must be
  # on the same answer as the check.
  skip_on_cran()
  dir <- withr::local_tempdir()
  out <- c(withr::local_tempdir(), withr::local_tempdir(), withr::local_tempdir(), withr::local_tempdir())
  fx <- .two_campaign_xlsx(dir, touching = TRUE)
  L <- attr(fx, "logger"); n <- attr(fx, "n_shared")
  q <- function(x) suppressWarnings(suppressMessages(x))
  vcfg <- function(o, ...) mdb_config(dir, o, validate_only = TRUE, reference_year = 2026L, ...)
  st <- q(run_pipeline(vcfg(out[1])))
  expect_identical(unname(st$verdicts), "FAIL")
  det <- st$campaign_detections$Camp
  expect_length(det, 1L)
  expect_identical(det[[1]]$n_shared, as.integer(n))
  expect_identical(det[[1]]$shared_days, "2023-06-02")
  new_ids <- det[[1]]$campaigns$identifier
  expect_identical(new_ids, paste0(L, c("_1", "_2")))
  # A yes without the shared-day answer splits nothing.
  st0 <- q(run_revalidate(st$state_after_clean, vcfg(out[2], campaign_split = L)))
  expect_identical(unname(st0$verdicts), "FAIL")
  expect_length(st0$campaign_detections$Camp, 1L)
  for (a in c("earlier", "later", "remove")) {
    st2 <- q(run_revalidate(st$state_after_clean, vcfg(out[2], campaign_split = L, campaign_shared_day = a)))
    expect_identical(unname(st2$verdicts), "PASS", info = a)
    expect_length(st2$campaign_detections, 0L)
  }
  # The build packages the last answer: the shared day's readings left out.
  st3 <- q(run_build(st2, mdb_config(dir, out[3], reference_year = 2026L, campaign_split = L,
                                     campaign_shared_day = "remove")))
  expect_identical(unname(st3$verdicts), "PASS")
  a <- st3$assembled[[1]]
  ids_in <- function(nm) { df <- a[[nm]]; as.character(df[[find_rdi_col(df)]]) }
  meta_nm <- names(a)[toupper(names(a)) == "METADATA"]
  ts_nm <- setdiff(names(a)[vapply(a, function(df) is.data.frame(df) && !is.na(find_rdi_col(df)), logical(1))],
                   meta_nm)
  expect_setequal(ids_in(meta_nm), new_ids)
  ts_ids <- unlist(lapply(ts_nm, ids_in))
  expect_identical(c(sum(ts_ids == new_ids[1]), sum(ts_ids == new_ids[2]), sum(ts_ids == L)),
                   as.integer(c(n, n, 0L)))
  tr <- get_transformations("Camp")
  expect_true(any(tr$stage == "campaign_shared_day" & tr$kind == "drop_row"))
  # A build on another shared-day answer than the check is refused.
  expect_error(q(run_build(st2, mdb_config(dir, out[4], reference_year = 2026L, campaign_split = L,
                                           campaign_shared_day = "later"))),
               "where the measurements of a day shared between two campaigns go", fixed = TRUE)
})

test_that("after a left-out shared day the Temperature findings tab dates each finding from its own reading", {
  # This prevents the tab from looking the date and time up in the sheet as
  # submitted by the row number of the cleaned sheet. Once a shared day is left
  # out, those row numbers differ, so every finding after the left-out day would
  # be dated from another reading, often one on the day left out.
  skip_on_cran()
  sh <- .ex_sheets(); md <- sh$Metadata; L <- md$Raw_data_identifier[1]
  dated <- function(s, e, mid) {
    r <- md[1, , drop = FALSE]; s <- as.Date(s); e <- as.Date(e)
    r$Start_date_year <- as.integer(format(s, "%Y")); r$Start_date_month <- as.integer(format(s, "%m"))
    r$Start_date_day <- as.integer(format(s, "%d")); r$End_date_year <- as.integer(format(e, "%Y"))
    r$End_date_month <- as.integer(format(e, "%m")); r$End_date_day <- as.integer(format(e, "%d"))
    r$meta_id <- mid
    r
  }
  day <- function(d) {
    t <- .ex_sheet("Raw time series data"); d <- as.Date(d)
    t$Raw_data_identifier <- L
    t$Year <- as.integer(format(d, "%Y")); t$Month <- as.integer(format(d, "%m"))
    t$Day <- as.integer(format(d, "%d")); t$clim_ts_values <- t$clim_ts_values + as.numeric(d - as.Date("2023-06-01")) / 10
    t
  }
  sh$Metadata <- rbind(dated("2023-06-01", "2023-06-02", 1), dated("2023-06-02", "2023-06-03", 2))
  ts <- do.call(rbind, lapply(as.Date(c("2023-06-01", "2023-06-02", "2023-06-03")), day))
  spike <- which(ts$Day == 3L & ts$`Time (24H)` == "12:00:00")
  skip_if(length(spike) != 1L, "the example sheet has no 12:00 reading")
  ts$clim_ts_values[spike] <- 75
  sh$`Raw time series data` <- ts
  dir <- withr::local_tempdir(); .write_xlsx(file.path(dir, "Camp.xlsx"), sh)
  q <- function(x) suppressWarnings(suppressMessages(x))
  vcfg <- mdb_config(dir, withr::local_tempdir(), validate_only = TRUE, reference_year = 2026L,
                     campaign_split = L, campaign_shared_day = "remove")
  st <- q(run_pipeline(vcfg))
  od <- withr::local_tempdir()
  q(run_build(st, mdb_config(dir, od, reference_year = 2026L, campaign_split = L,
                             campaign_shared_day = "remove")))
  x <- list.files(od, "_for_review[.]xlsx$", recursive = TRUE, full.names = TRUE)[1]
  expect_true(!is.na(x))
  tab <- as.data.frame(readxl::read_excel(x, sheet = "Temperature findings"))
  hit <- tab[!is.na(tab$Value) & abs(as.numeric(tab$Value) - 75) < 1e-6, , drop = FALSE]
  expect_gt(nrow(hit), 0L)
  expect_true(all(hit$Date == "2023-06-03"))
  expect_true(all(hit$Time == "12:00:00"))
})

test_that("a campaign whose readings all fall on shared days is not told it has none", {
  # The readings are in the file; only the dates cannot place them. The case
  # stays of kind no_readings, so the campaign question is still not asked.
  sh <- ri_sheets(ri_meta(c("L1", "L1", "L1"), c("2023-06-01", "2023-06-10", "2023-06-11"),
                          c("2023-06-10", "2023-06-11", "2023-06-20")),
                  ri_ts("L1", "2023-06-01", "2023-06-20"))
  expect_identical(kinds(sh), "no_readings")
  expect_length(detect_campaign_split(sh), 0L)
  txt <- .dup_key_description(.campaign_cases(sh))
  expect_match(txt, paste0(.BULLET, "Raw_data_identifier L1: 3 Metadata rows, 2023-06-01 to 2023-06-10 (site S1), ",
                           "2023-06-10 to 2023-06-11 (site S2) and 2023-06-11 to 2023-06-20 (site S3); the row for ",
                           "2023-06-10 to 2023-06-11 (site S2) has no measurements of its own: all fall on days ",
                           "it shares with the campaign before or after"), fixed = TRUE)
  expect_false(grepl("no measurements in the file", txt, fixed = TRUE))
  # A campaign that really has no readings keeps its sentence.
  sh2 <- ri_sheets(ri_meta(c("L1", "L1"), c("2023-06-01", "2023-08-01"), c("2023-06-30", "2023-08-31")),
                   ri_ts("L1", "2023-06-01", "2023-06-30"))
  f <- .dup_key_finding(.campaign_cases(sh2))
  expect_match(f$description, "Rows without measurements in the file (1):", fixed = TRUE)
  expect_match(f$description, "; the row for 2023-08-01 to 2023-08-31 (site S2) has no measurements in the file",
               fixed = TRUE)
  expect_identical(f$advice, paste("The measurements may not have made it into the file. Add them under the",
                                   "campaign's own Raw_data_identifier or, if the sensor recorded nothing in that",
                                   "period, remove the row."))
})

test_that("the finding falls back to the identifiers alone when its cases cannot be worked out", {
  f <- .dup_key_plain(c("A", "A", "B", NA))
  expect_identical(f$description, paste0(.dup_key_opening(2L), "\n", .BULLET, "Raw_data_identifier A\n",
                                         .BULLET, "Raw_data_identifier B"))
  expect_true(is.na(f$advice))
  expect_match(.dup_key_opening(1L), "^1 Raw_data_identifier appears on more than one row")
  expect_identical(.dup_key_finding(list())$lines, character(0))
})
