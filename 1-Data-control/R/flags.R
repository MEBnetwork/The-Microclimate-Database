# =============================================================================
# flags.R
#
# The table of every flag code the checks can raise, with its severity, what it
# means and how to fix it. The table is shown in two places:
#   1. FLAG_GLOSSARY_MASTER.xlsx, the batch-level file with all known codes. write_flag_glossary() writes it once per run, as a reference for curators across datasets.
#   2. The "Glossary" tab of each <id>_for_review.xlsx, with only the codes that were raised for that dataset. .add_glossary_sheet() builds it, and .write_for_review_xlsx_styled() calls that function.
# For example, when a row in <id>_for_review.xlsx carries the code
# MC_HEIGHT_DOMAIN_MISMATCH, the glossary tells the reader what the code means
# and what to do about it.
#
# This file is the single source of truth for flag-code definitions. When a new
# flag code is added in any validator, add an entry here in the same commit.
# =============================================================================


# =============================================================================
# PIPELINE CONFIG
# =============================================================================

#' The reference year, used as the upper bound for YEAR validation (the schema's
#' YEAR rule and the window for recovering metadata dates).
#'
#' It defaults to the current calendar year, so that a future-dated value stays
#' suspicious. It can be fixed for reproducibility: set
#' `options(mdb.reference_year = 2026L)` before a run and every YEAR bound uses
#' that year. The same input then gives the same verdict whatever the date of
#' the run, which removes the PASS/FAIL flip around New Year. The year is read
#' each time it is needed (per parse and per check), never once when the code is
#' loaded.
#' @noRd
.mdb_reference_year <- function() {
  ry <- getOption("mdb.reference_year",
                  default = as.integer(format(Sys.Date(), "%Y")))
  as.integer(ry)[1]
}


#' Find the position of a column by its exact schema name, ignoring capitals,
#' surrounding spaces and a trailing `*`.
#'
#' Names are compared case-insensitively, after removing surrounding whitespace
#' and one trailing `*` (the required-field marker, which may have a space
#' before it, e.g., "Sensor height *"). A header such as "RAW_DATA_IDENTIFIER*"
#' or "META_ID " therefore resolves to the same column everywhere. Returns the
#' index of the first matching column, or NA_integer_ when there is none or the
#' data frame is empty.
#'
#' This is the one place for exact-name column lookup in the validators and
#' cleaners. Unlike `find_rdi_col()`, which looks for the Raw_data_identifier
#' column by pattern, it needs the name of the column it should find.
#' @keywords internal
#' @noRd
find_col <- function(df, target) {
  if (is.null(df) || ncol(df) == 0L) return(NA_integer_)
  nms <- toupper(trimws(sub("\\*$", "", trimws(names(df)))))
  idx <- which(nms == toupper(target))
  if (length(idx) == 0L) NA_integer_ else idx[1]
}


# =============================================================================
# GLOSSARY DATA
# =============================================================================
# Each entry is a list(severity, source, description, suggestion):
#
# severity: "CRITICAL", "MAJOR", "MINOR" or "ADJUSTED". A flag that can be
# raised at more than one severity gets a combined value. For example,
# TS_DATE_USABILITY is "CRITICAL/MAJOR", because its severity depends on a
# threshold.
# source: the validator or module that raises the flag.
# description: what triggers the flag (the "What it means" column of
# mdb_flag_glossary()).
# suggestion: what the submitter or curator can do about it ("How to fix" in the
# app and in mdb_flag_glossary()).
# severity_descriptions (optional, used instead of description): a named
# character vector with one text for each severity the flag is raised at. A
# finding shows the text of its own severity (.glossary_description), and the
# glossary tables get one row per text (flag_glossary_df). The description is
# then filled in below the list, from the texts labelled by severity, for a
# caller that has no severity to go by.
# severity_suggestions (optional, used instead of suggestion): the same for How
# to fix (.glossary_suggestion). The suggestion is filled in below in the same
# way.

# The last sentence of the How to fix of SCHEMA_LEVELS_VIOLATION. A rejected
# value may be correct and only missing from the list of accepted values, which
# only the team can extend. The sentence stays last when a column adds advice of
# its own (.with_column_advice). It involves the team only for a real value that
# the list does not have yet, because 5 of the 6 cases seen were a spelling,
# capitals, spaces, a dash or a damaged character. The sentence before it
# ("Please check spaces, capitals and dashes too.") already covers those.
.LEVELS_GET_IN_TOUCH <- paste("If your value is something the list does not have yet,",
                              "please get in touch with the MDB team so it can be added.")

.FLAG_GLOSSARY <- list(

  # ---- TIMESERIES validators ----------------------------------------------

  TS_DATE_USABILITY = list(
    severity    = "CRITICAL/MAJOR",
    source      = "validate_timeseries",
    description = paste("Some TIMESERIES rows do not form a valid calendar",
                         "date from their YEAR, MONTH and DAY. If fewer than",
                         "90% of rows are valid, this is treated as Critical;",
                         "anything under 100% is reported."),
    suggestion  = paste("Set YEAR/MONTH/DAY to plain integer columns:",
                         "YEAR 1950-2100, MONTH 1-12, DAY 1-31. Common",
                         "cause: Excel auto-formatted the cells as dates.",
                         "Fix via Format Cells, then Number.")
  ),

  TS_YEAR_UNUSUAL = list(
    severity    = "MAJOR",
    source      = "validate_timeseries",
    description = paste("One or more TIMESERIES rows have a YEAR that is a",
                         "valid year but outside the range we would normally",
                         "expect for these data (2000 to 2040). The rows are",
                         "kept and loaded as they are; this is just a prompt",
                         "to check them. A common cause is a typo (1998 typed",
                         "as 1898, or 2020 as 2080)."),
    suggestion  = paste("Verify the flagged YEAR values against your",
                         "source data. If typos, fix at source and",
                         "re-export. If legitimate (pre-2000 long-term",
                         "record, post-2040 future-calibration), the",
                         "rows can be left as is and will be ingested",
                         "unchanged.")
  ),

  # The wording "no more than, ideally, 4 hours apart" is the same as in
  # TS_TIME_NOT_DISTINCT, and the finding itself (validate_timeseries) says the
  # same.
  TS_TIME_MISSING = list(
    severity    = "CRITICAL",
    source      = "validate_timeseries",
    description = paste("A TIMESERIES sheet has no Time column. Without a",
                         "time of day, measurements taken on the same date",
                         "cannot be told apart, and the submission template",
                         "expects a 'Time (24H)' column to be filled in."),
    suggestion  = paste("Add a Time column to the named sheet(s) and",
                         "fill it with the time-of-day for each measurement",
                         "(HH:MM:SS preferred, HH:MM accepted). The submission",
                         "template expects measurements no more than, ideally, 4 hours",
                         "apart, so each record needs its own time of day.")
  ),

  # The count is made on the TIME values as submitted, before the cleaning step
  # empties the ones it cannot read. The severity is the higher of the severity
  # for the share and the severity TS_TIME_NOT_DISTINCT would give those rows.
  # The last two sentences of the text say "at least Major": the severity is
  # Major even for a few rows, and Critical above 1% of all measurements or 5%
  # of one sensor's.
  TS_TIME_UNPARSEABLE = list(
    severity    = "CRITICAL/MAJOR/MINOR",
    source      = "validate_timeseries",
    description = paste("Some TIME values could not be read as a time of",
                         "day. A wide range of formats is accepted (for",
                         "example HH:MM, HH:MM:SS, HH.MM.SS, decimal hours,",
                         "and Excel time cells); the flagged values match",
                         "none of them. Below 50% readable it is Critical,",
                         "below 90% Major, and otherwise Minor. It is more",
                         "serious when an unreadable time means that two",
                         "measurements of one sensor on the same day cannot be",
                         "told apart: then it is at least Major, and Critical",
                         "if that happens to more than 1% of all measurements,",
                         "or to more than 5% of one sensor's."),
    suggestion  = paste("Re-export the TIME column in HH:MM or HH:MM:SS",
                         "text format. Common causes: Excel",
                         "auto-formatted the cells as a custom date-time,",
                         "the column is mixed text + numeric, or a",
                         "sentinel string ('not recorded') leaked into",
                         "the data.")
  ),

  TS_VALUE_CONFLICT = list(
    severity    = "CRITICAL/MAJOR",
    source      = "validate_timeseries",
    # The text avoids the words "fires" and "agree".
    description = paste("A sensor can only record one value at a given moment,",
                         "so each Raw_data_identifier should have one",
                         "measurement per date and time. We flag a sensor that",
                         "has two or more different values at the same",
                         "timestamp. Repeated timestamps with the same value, or",
                         "where the extra copy is blank, are not flagged."),
    # The advice is put together from the texts of the finding "Different values
    # at one moment" (ts_conflict_step.R). The first sentence is for two sensors
    # that share one identifier, and then come the advice for different values
    # and the closing line about the original raw data.
    suggestion  = paste("If the finding says two sensors seem to share one identifier,",
                         "keep both: give each sensor its own identifier, with its own",
                         "Metadata row. Otherwise, check which value is right: if it is",
                         "the same measurement written twice (for example with a",
                         "different number of decimals), keep one; if two sensors are",
                         "stored under one identifier, give each its own identifier,",
                         "with its own Metadata row; if one value is wrong, correct or",
                         "remove it. It may well be that the original raw data the",
                         "submission was built from is needed to resolve this. If it is",
                         "no longer available, you may need to remove the corresponding",
                         "data rows.")
  ),

  # Two sensors with the same measurements (validate_duplicate_series.R). The
  # finding is Critical, or Major for a pair that the submitter confirmed is not
  # a copy, so the entry has both severities. The general text depends on the
  # severity: it says how a pair is found and, for Major, that the submitter
  # confirmed the values. The numbers in it are the check's own
  # (.DUP_MIN_OVERLAP, .DUP_MIN_EQUAL, .DUP_MIN_DISTINCT). The app's card shows
  # the finding's own text and no general text at either severity
  # (.APP_CARD_OWN_TEXT_ONLY). The glossary tables give each severity its own
  # row.
  TS_DUPLICATE_SERIES = list(
    severity    = "CRITICAL/MAJOR",
    source      = "validate_duplicate_series",
    # The What it means text says how a pair is found and how this finding
    # differs from TS_DUPLICATE_TIMEFRAME. For the Major, it also says that the
    # submitter answered on the Review tab.
    severity_descriptions = c(
      CRITICAL = paste("Two sensors have the same measurements: at 99% or more of the times",
                       "they both have a measurement, they have exactly the same value. We flag a",
                       "pair when the two sensors have a measurement at 100 or more of the same",
                       "times, and their values vary (10 or more different values, so that two",
                       "sensors stuck on one value are not counted). The two sensors can have two",
                       "Raw_data_identifiers, or be two columns of one Raw_data_identifier on a",
                       "sheet with a column per sensor. Two separate sensors almost never do",
                       "that, so one sensor's measurements are most likely a copy of the other's,",
                       "and one of the two Metadata rows then describes a sensor whose own",
                       "measurements for those times are not in the file. If the two sensors have",
                       "the same value for one timeframe only, and different values at their other",
                       "shared times, the finding is TS_DUPLICATE_TIMEFRAME instead."),
      MAJOR    = paste("Two sensors have the same measurements: at 99% or more of the times",
                       "they both have a measurement, they have exactly the same value. The",
                       "submitter answered on the Review tab that both sensors really recorded",
                       "these values, for example both under the same snow cover. This does not",
                       "block the submission; the answer is recorded in the report.")),
    # The advice never says only "remove the copy": measurements removed while
    # their Metadata row stays give CROSSREF_RDI_NOT_IN_TIMESERIES, another
    # Critical. The Critical advice follows the copy line of the finding, which
    # says where the other sensor's own measurements go. The Major text is the
    # Major finding's own How to fix, which does not repeat the copy advice once
    # the submitter has confirmed the values.
    severity_suggestions = c(
      # The advice replaces the copied measurements only at the shared times,
      # because a sensor can have measurements of its own at other times, which
      # its Metadata row still describes. It has one labelled paragraph per
      # case, so a reader can tell which instruction goes with which case. Then
      # come a line on consulting the original logger files, from
      # .dup_fix_contact(), and a line on the Review tab for a pair that is
      # real. The wording is the finding's own (.DUP_FIX_COPY, .DUP_FIX_TWICE,
      # .DUP_FIX_COLS, .DUP_FIX_REVIEW), and a test keeps the two equal.
      CRITICAL = paste(
        paste("Two Raw_data_identifiers: For each pair, please find out which of the two sensors",
              "actually recorded these measurements, for example by comparing them with the",
              "original data file of each logger. Keep the measurements under that sensor's",
              "Raw_data_identifier. For the other sensor, replace the copied measurements with",
              "its own measurements for those times, under the Raw_data_identifier on its",
              "Metadata row. If its own measurements are unavailable: when the copied",
              "measurements are all it has, remove them and its Metadata row, as a Metadata row",
              "without measurements also blocks the submission; otherwise remove only the copied",
              "ones, and keep the rest of its measurements and its Metadata row."),
        paste("One sensor entered twice: The same sensor appears to have been entered twice:",
              "the two Metadata rows are the same apart from the Raw_data_identifier and",
              "meta_id, and so are the measurements. Please keep one of the two",
              "Raw_data_identifiers, for example the one your original data file uses, and",
              "remove the measurements and the Metadata row of the other."),
        paste("Two columns of one identifier: please find out which of the two columns holds",
              "its own sensor's measurements, for example by comparing them with the original",
              "data file of the logger. In the other column, replace the copied measurements",
              "with that column's own measurements for those times. If that column's own",
              "measurements are unavailable, remove only the copied measurements from that",
              "column; if the column then has no measurements left at all, remove its Metadata",
              "row as well."),
        # The same line as in the finding.
        paste("If you cannot tell the measurements of the two sensors apart, you may need",
              "to consult the original files of the two loggers, or whoever was responsible",
              "for the data's collection."),
        paste("If both sensors really recorded these values, please say so for that pair on",
              "the Review tab: the finding then becomes Major and no longer blocks the",
              "submission."),
        sep = "\n"),
      MAJOR    = paste("Nothing to change in your file: your answer is recorded in the",
                       "report. If a pair turns out to be a copy after all, please correct your",
                       "file and upload it again."))
  ),

  # Two sensors with the same measurements for part of the time, which differ at
  # their other shared times (validate_duplicate_timeframe.R). The numbers are
  # the check's own (.TIMEFRAME_MIN_RUN, .TIMEFRAME_MIN_DISTINCT,
  # .TIMEFRAME_MAX_MODE).
  TS_DUPLICATE_TIMEFRAME = list(
    severity    = "MAJOR",
    source      = "validate_duplicate_timeframe",
    description = paste("For part of the time only, two sensors have exactly the same",
                        "measurements: at 200 or more consecutive times they have the same value,",
                        "while at their other shared times their values differ. We flag such a",
                        "timeframe only when it holds 20 or more different values, and no single",
                        "value makes up more than half of it, so that two sensors that both stay",
                        "near one value, for example near 0 °C under snow, are not flagged. Part of one",
                        "sensor's measurements may have been copied under the Raw_data_identifier",
                        "of the other. This finding does not block the submission. If the two",
                        "sensors have the same value at all their shared times, the finding is",
                        "TS_DUPLICATE_SERIES instead."),
    suggestion  = paste("Please find out whether one of the two sensors recorded these",
                        "measurements and the other holds a copy of them, for example by comparing",
                        "them with the original data file of each logger. If so, keep the",
                        "measurements under the sensor that recorded them, and replace the copied",
                        "measurements of the other sensor with its own measurements for those",
                        "times. If its own measurements are unavailable, remove only the copied",
                        "measurements, and keep the rest of its measurements and its Metadata row.",
                        "If both sensors really recorded these values, you can leave them as they",
                        "are: this finding does not block the submission, and there is nothing to",
                        "answer for it.")
  ),

  # The note that the check for a copied timeframe was not run on every pair of
  # sensors of a large file (validate_duplicate_timeframe.R). It is Critical and
  # blocks the submission, because a file is only fully checked when every check
  # has run. A check that stops with an error is reported as CHECK_NOT_RUN
  # instead. The app's card shows the finding's own text alone. Its advice adds
  # the contact address and the run's reference, which this fixed text cannot
  # carry (see .OWN_FIX_FLAGS and .mdb_contact()). The 30,000 is the check's own
  # cap (.TIMEFRAME_MAX_CANDIDATES).
  TS_DUPLICATE_TIMEFRAME_NOT_RUN = list(
    severity    = "CRITICAL",
    source      = "validate_duplicate_timeframe",
    description = paste("The check for two sensors that have exactly the same measurements for",
                        "part of the time (TS_DUPLICATE_TIMEFRAME) could not be run on the whole",
                        "file: the file has more than 30,000 pairs of sensors that look alike,",
                        "and only the 30,000 that look most alike were compared. A file is only",
                        "fully checked when every check has run, so this blocks the submission",
                        "until the check has run."),
    suggestion  = "Please contact the MDB team, so we can look into it."
  ),

  # A check that stopped with an error (check_not_run.R): the schema, microclimate,
  # licence, copied-series and copied-timeframe checks so far. One code for all of
  # them, the check named in the finding. The texts are the general line here and
  # the finding's own text and advice (.OWN_FIX_FLAGS), which add the check, the
  # address and the run's reference, which this fixed text cannot carry. The card
  # shows the finding's own text alone. Its location and example are in
  # .FLAG_LOCATIONS and .FLAG_EXAMPLES.
  CHECK_NOT_RUN = list(
    severity    = "CRITICAL",
    source      = "check_not_run",
    description = paste("One of the checks stopped with an error, so part of your file has not",
                        "been checked. A file is only fully checked when every check has run, so",
                        "this blocks the submission until the check has run."),
    suggestion  = "Please contact the MDB team, so we can look into it."
  ),

  TS_REGIME_CHANGE_AMPLITUDE = list(
    severity    = "MAJOR",
    source      = "validate_ts_regime",
    description = paste("The gap between a sensor's daily high and daily low",
                         "temperature changes sharply at one or more points",
                         "(a fivefold jump or more, up or down) and stays",
                         "changed. Common causes: the sensor was moved, dug",
                         "up by wildlife, or knocked over; snow burying or",
                         "melting off the sensor; a calibration change; or a",
                         "sensor fault. The reported shift dates are rough",
                         "estimates, close to the change but not exact."),
    # Not every sensor with this finding has a plot: plots are drawn only for
    # sensors with a temperature finding (TEMP_RANGE_UNUSUAL,
    # TEMP_SPIKE_SUSPECTED, TEMP_FLATLINE_SUSPECTED or TEMP_FAILURE_SENTINEL),
    # and for at most 30 sensors per dataset. The advice therefore sends the
    # submitter first to the Temperature findings tab of the review workbook,
    # which lists every shift (review_workbook.R), and mentions the plot only as
    # something the sensor may also have. Advice that only said "look at this
    # sensor's plot" would often send the submitter to a plot that does not
    # exist.
    suggestion  = paste("Look this sensor up in the Temperature findings tab",
                         "of the review workbook, which gives the date of each",
                         "detected shift and the daily swing before and after",
                         "it. If the sensor also has a plot on the Timeseries",
                         "findings tab (sensors with an unusual value, a spike,",
                         "a flat stretch or a failure code get one), the",
                         "magenta vertical lines on it mark each shift. Check",
                         "it against your records (was the sensor",
                         "moved, recalibrated, or replaced near those dates?)",
                         "and against the season (snow cover starting or",
                         "melting naturally compresses or expands the daily",
                         "swing on near-surface and buried sensors). If it is",
                         "explained or seasonal, leave it; if not, you can trim",
                         "the affected periods.")
  ),

  TS_VALUE_OUT_OF_RANGE = list(
    severity    = "MAJOR",
    source      = "validate_value_range",
    description = paste("A sensor reports values outside the range its",
                         "measurement can physically take. This is not a",
                         "question of what is likely: relative humidity runs",
                         "from 0 to 100 percent by definition, so a measurement of",
                         "400, or of -5, says something went wrong rather than",
                         "that the weather was unusual. Common causes: the",
                         "values are in a different unit than the one declared,",
                         "a decimal separator was lost, or the logger wrote a",
                         "code for a failed measurement. Sensors whose unit is",
                         "missing are not checked at all, because a bound means",
                         "nothing until you know what the numbers are in."),
    suggestion  = paste("Check the flagged sensors in the review workbook.",
                         "Confirm the UNIT column matches what the values",
                         "actually are, then look at whether the out-of-range",
                         "values are real measurements or the logger's way of",
                         "recording a failure.")
  ),

  TEMP_RANGE_UNUSUAL = list(
    severity    = "MAJOR",
    source      = "validate_temperature",
    description = paste("A temperature sensor reports values that are too",
                         "high or too low to be plausible for where it sits.",
                         "The plausible range depends on the sensor's",
                         "placement (air, soil surface, or buried) and how",
                         "cold the site is. The value that was flagged, and",
                         "the bound it crossed, are shown with the finding in",
                         "the review workbook. Common causes: Fahrenheit values",
                         "labelled Celsius, a decimal-point error, a sensor",
                         "placed differently than stated, a sensor that's not",
                         "in the soil, or a sensor fault. Known logger error",
                         "codes such as -9999 are handled separately."),
    suggestion  = paste("Open the Timeseries findings tab to see the flagged",
                         "sensor. Check the units, the decimal separator, and",
                         "SENSOR_HEIGHT / placement. Correct or remove the bad",
                         "rows before submitting your data.")
  ),

  TEMP_FAILURE_SENTINEL = list(
    severity    = "MAJOR",
    source      = "validate_temperature",
    description = paste("A temperature sensor reports known error codes",
                         "(such as -9999, -999, -100, or 9999). Loggers write",
                         "these placeholder numbers when a measurement fails. They",
                         "are not real temperatures, and they will distort any",
                         "summary or average if left in as numbers."),
    suggestion  = paste("The error-code values in the affected rows can be",
                         "replaced with blank cells (or NA) before you submit.",
                         "If the sensor regularly fails, note it in",
                         "SENSOR_COMMENTS.")
  ),

  TEMP_FLATLINE_SUSPECTED = list(
    severity    = "MAJOR",
    source      = "validate_temperature",
    description = paste("An above-ground air temperature sensor reports the",
                         "exact same value for a long stretch (at least 48",
                         "measurements in a row), and that value is more than",
                         "2 C away from zero. This can mean the sensor is",
                         "stuck. Soil and surface sensors are not checked",
                         "here, because they can genuinely stay flat, for",
                         "example under snow. Air sensors sitting near 0 C",
                         "are also skipped, since a snow-covered air sensor",
                         "naturally settles around freezing."),
    suggestion  = paste("Open the Timeseries findings tab to see the flat stretch.",
                         "If the measurement is genuine, leave it; if the sensor",
                         "was stuck (a hardware fault or a disconnected lead",
                         "during that span), note it in SENSOR_COMMENTS or",
                         "remove the affected rows.")
  ),

  TEMP_SPIKE_SUSPECTED = list(
    severity    = "MINOR",
    source      = "validate_temperature",
    description = paste("The temperature jumps by more than 30 C from one",
                         "measurement to the next. This can be real (direct sun on",
                         "a dark surface, or freeze-thaw events), so it is a",
                         "prompt to check rather than an error."),
    suggestion  = paste("Open the Timeseries findings tab and look at the sensor",
                         "in context (time of day, weather). Persistent",
                         "unexplained spikes may indicate intermittent contact",
                         "or electrical interference.")
  ),

  # ---- METADATA validators ------------------------------------------------

  MC_TEMP_HEIGHT_MISMATCH = list(
    severity    = "MAJOR",
    source      = "validate_microclimate",
    description = paste("The measurement type says this is a soil, air, or",
                         "surface temperature, but the SENSOR_HEIGHT does not",
                         "agree with that (or is empty). A soil measurement",
                         "needs a height below the surface, an air one above,",
                         "and a surface one at zero, so we could not tell",
                         "which of the two is right."),
    suggestion  = paste("Update either MICROCLIMATE_MEASUREMENT or",
                         "SENSOR_HEIGHT so they agree on placement:",
                         "'Soil/Subsoil/Belowground temperature' needs",
                         "negative SENSOR_HEIGHT (cm below surface);",
                         "'Air/Aboveground temperature' needs positive;",
                         "'Surface/Skin temperature' needs 0. Once they",
                         "agree, the value is standardized to TEMPERATURE",
                         "the next time your file is checked.")
  ),

  MC_HEIGHT_DOMAIN_MISMATCH = list(
    severity    = "MAJOR",
    source      = "validate_microclimate",
    description = paste("The SENSOR_HEIGHT does not match where this kind of",
                         "measurement is normally taken. Soil moisture and",
                         "soil water potential are measured below the surface",
                         "(height should be negative); light, wind, air and",
                         "dew point are measured above it (height should be",
                         "positive)."),
    suggestion  = paste("Verify SENSOR_HEIGHT: SOIL_MOISTURE and",
                         "SOIL_WATER_POTENTIAL must be negative (cm below",
                         "soil surface); LIGHT, WIND_*, AIR_*, DEW_POINT",
                         "must be positive (cm above surface). If the",
                         "measurement type is wrong for the placement,",
                         "change that instead of the height.")
  ),

  MC_UNIT_MISSING = list(
    severity    = "CRITICAL",
    source      = "validate_microclimate",
    description = paste("Some sensors give a UNIT and others leave it empty.",
                         "A measurement with no unit cannot be interpreted at all -",
                         "nothing distinguishes a temperature in degrees from",
                         "one in Kelvin, or a soil moisture percentage from a",
                         "raw count - so it cannot be published. This is not",
                         "the same as a column left blank on every row, which",
                         "is reported separately as an empty column."),
    suggestion  = paste("Fill in UNIT for the rows that are missing one. In the",
                         "app you can answer this on the Review tab instead: we",
                         "show what those sensors recorded, you confirm the",
                         "unit, and we record it for you.")
  ),

  MC_UNIT_MEASUREMENT_MISMATCH = list(
    severity    = "CRITICAL",
    source      = "validate_microclimate",
    description = paste("The UNIT does not measure the quantity named in",
                         "MICROCLIMATE_MEASUREMENT. Both values are allowed on",
                         "their own, so neither is caught by the usual check;",
                         "it is the pairing that is impossible, for example",
                         "relative humidity recorded in degrees Celsius. This",
                         "matters because the unit is how every measurement in the",
                         "series is interpreted, so the wrong one rescales the",
                         "whole record."),
    suggestion  = paste("Check which of the two is wrong. If the values are",
                         "what the measurement says, correct the UNIT; if the",
                         "unit is right, correct MICROCLIMATE_MEASUREMENT.",
                         "Nothing has been changed for you, because either",
                         "value could be the mistaken one.")
  ),
  # Critical since v0.9.93 (it was Major before). The description says that a
  # height that is not a single number counts as missing, and its list of
  # measurement types follows .HEIGHT_REQUIRED_MEASUREMENTS (in
  # validate_microclimate.R), so the legacy LIGHT no longer raises this finding.
  # The last sentence of the suggestion, which points to the Review tab, was
  # added in v0.9.93 as well.
  MC_HEIGHT_MISSING = list(
    severity    = "CRITICAL",
    source      = "validate_microclimate",
    description = paste("SENSOR_HEIGHT is empty, or not a single number, for a",
                         "measurement type that needs a known height",
                         "(temperature, soil moisture, soil water potential,",
                         "humidity, dew point, air pressure, vapour pressure,",
                         "wind or gust speed, solar radiation). Precipitation",
                         "and snow depth do not need one."),
    suggestion  = paste("Add SENSOR_HEIGHT for the affected rows",
                         "(cm; negative = below soil, positive = above).",
                         "If they all sit at the same height, you can enter it",
                         "on the Review tab in the app instead, and we record it",
                         "for you.")
  ),

  # ---- SENSOR_LENGTH conditional validator --------------------------------
  # The check looks up LOGGER_BRAND, LOGGER_TYPE and MICROCLIMATE_MEASUREMENT in
  # a curated list of known sensor configurations. This tells it whether a row
  # describes a sensor that spans a length, for which SENSOR_LENGTH is required,
  # or a point sensor, for which SENSOR_LENGTH should be NA. Whatever the list
  # says, a soil-moisture sensor with an empty SENSOR_LENGTH is flagged, and so
  # is a zero or negative length. All its flags are Major, the level of
  # SENSOR_LENGTH in the schema's Columns_definition sheet, except
  # SENSOR_LENGTH_UNDETERMINED (Minor), which is for an empty SENSOR_LENGTH on a
  # sensor whose MICROCLIMATE_MEASUREMENT cannot be read.

  # ---- SENSOR_SHIELDING -------------------------------------------------------
  # The schema check hands the rows that validate_sensor_shielding reports to
  # that check (`rows_checked_by` in .SCHEMA_RULE_OVERRIDES). Otherwise, a file
  # where the column is empty on every row would get SCHEMA_EMPTY_COLUMN as well
  # as this finding. The schema's empty-column finding stays only when a blank
  # row is one this check does not report.
  SENSOR_SHIELDING_MISSING = list(
    severity    = "CRITICAL",
    source      = "validate_sensor_shielding",
    description = paste("A temperature or humidity sensor above ground",
                         "(SENSOR_HEIGHT greater than 0) has no SENSOR_SHIELDING",
                         "value. Whether a radiation shield was used strongly",
                         "affects both measurements, so it needs to be stated rather",
                         "than assumed. Sensors in the ground, and measurements a",
                         "shield does not affect, are recorded as 'NO'."),
    suggestion  = paste("Fill SENSOR_SHIELDING (Yes/No) for the affected",
                         "above-ground temperature and humidity sensors, saying",
                         "whether a radiation shield was used.")
  ),

  # ---- SENSOR_SHIELDING_TYPE, row by row, shield first -----------------------
  # BEXIS needs Yes for a homemade shield, No for a company-provided shield, and
  # NA for no shield. A sensor without a shield therefore has NA, and a sensor
  # with one has Yes or No. validate_sensor_shielding.R raises the three
  # findings below row by row. The schema's empty-column finding on
  # SENSOR_SHIELDING_TYPE stands aside for the rows these findings report
  # (.SCHEMA_NA_EXPECTED).
  SENSOR_SHIELDING_TYPE_MISSING = list(
    severity    = "MAJOR",
    source      = "validate_sensor_shielding",
    description = paste("A sensor has a radiation shield (SENSOR_SHIELDING is 'Yes'),",
                         "but its SENSOR_SHIELDING_TYPE is NA or empty. In the submission",
                         "template, NA means the sensor has no shield, so the two disagree:",
                         "either the shield type is missing, or the sensor has no shield."),
    suggestion  = paste("Please check whether this sensor is shielded (e.g., radiation",
                         "shield). If it is, please fill in SENSOR_SHIELDING_TYPE: 'Yes'",
                         "for a homemade shield, 'No' for a company-provided one. If it",
                         "is not, please set SENSOR_SHIELDING to 'No' and leave",
                         "SENSOR_SHIELDING_TYPE as NA.")
  ),

  SENSOR_SHIELDING_TYPE_UNEXPECTED = list(
    severity    = "MAJOR",
    source      = "validate_sensor_shielding",
    description = paste("A sensor has no radiation shield (SENSOR_SHIELDING is 'No'), but",
                         "its SENSOR_SHIELDING_TYPE is 'Yes', which in the submission template",
                         "means a homemade shield. The two disagree."),
    suggestion  = paste("Please check whether this sensor is shielded (e.g., radiation",
                         "shield). If it is, please set SENSOR_SHIELDING to 'Yes'. If it",
                         "is not, please set SENSOR_SHIELDING_TYPE to NA.")
  ),

  SENSOR_SHIELDING_TYPE_INVALID_VALUE = list(
    severity    = "MINOR",
    source      = "validate_sensor_shielding",
    description = paste("SENSOR_SHIELDING_TYPE holds a value we cannot read. The submission",
                         "template asks 'Yes' for a homemade shield, 'No' for a",
                         "company-provided one, and NA for a sensor without a shield. A",
                         "description of the shield, such as a product name or a material,",
                         "we do not guess."),
    suggestion  = paste("Please replace the value with 'Yes' (homemade) or 'No'",
                         "(company-provided). You can describe the shield itself in",
                         "SENSOR_COMMENTS.")
  ),

  # A SENSOR_SHIELDING_TYPE value rewritten to the submission template's form in
  # the submission package, by normalise_sensor_shielding_type_batch
  # (.route_shield_type_adjustments turns the rewrites into this finding). "No"
  # on a sensor without a shield becomes NA, and Y, N or a plain word for the
  # shield (Homemade, Company-provided) becomes YES or NO. A change of capitals
  # or spaces only ("Yes" to YES) is just standardised and does not give this
  # finding. The card adds one line per kind of rewrite, taken from the
  # transformations log.
  SENSOR_SHIELDING_TYPE_ADJUSTED = list(
    severity    = "ADJUSTED",
    source      = "validate_sensor_shielding",
    description = paste("We wrote SENSOR_SHIELDING_TYPE in the submission template's form in",
                         "your submission package. The review workbook's sheets keep your",
                         "values as you sent them."),
    suggestion  = paste("Please check that each value was read as you meant it. If one was",
                         "not, please correct it in your file and upload it again.")
  ),

  # ---- LICENCE --------------------------------------------------------------
  # One finding per distinct value (validate_licence.R); the schema's LEVELS
  # check stands aside for this column, so a cell never carries both.
  LICENCE_NOT_ACCEPTED = list(
    severity    = "CRITICAL",
    source      = "validate_licence",
    # What each of the three licences means, worded as in the app's licence
    # question.
    description = paste("The LICENCE is not one MDB accepts, or it is empty.",
                         "MDB accepts three: CC-BY (open, with credit to the",
                         "data creators), CC0 (open, no conditions) and C",
                         "(controlled access: anyone who wants to use the data",
                         "needs the MDB Committee's approval, and the Committee",
                         "consults you on every request). A version of one of",
                         "them, such as CC-BY 4.0, is accepted and recorded",
                         "without the version."),
    # The line "We suggest the nearest" is given only where the file gives a
    # licence. For an empty licence nothing is suggested.
    suggestion  = paste("Change the LICENCE to CC-BY, CC0 or C. In the app you",
                         "can choose one on the Review tab instead, and we record",
                         "it for you. Where your file gives a licence, we suggest",
                         "the nearest of the three; you choose.")
  ),

  SENSOR_LENGTH_MISSING = list(
    severity    = "MAJOR",
    source      = "validate_sensor_length",
    description = paste("This sensor measures over a length rather than at a",
                         "single point (for example the TMS-4 soil-moisture",
                         "probe), but SENSOR_LENGTH is empty. That length is",
                         "needed to interpret the measurements."),
    # The advice and the example name no length for any device. The submitter
    # takes the length from the manufacturer's specifications or measures it.
    suggestion  = paste("Please fill in SENSOR_LENGTH (in cm, a positive number) for the",
                         "affected rows. It is the length over which the sensor takes its",
                         "measurement, not the length of the visible housing. Please take it",
                         "from the manufacturer's specifications for your logger model, or",
                         "measure it on the logger itself.")
  ),

  SENSOR_LENGTH_INVALID_VALUE = list(
    severity    = "MAJOR",
    source      = "validate_sensor_length",
    description = paste("SENSOR_LENGTH is zero or negative. A length is a",
                         "physical distance, so it has to be greater than",
                         "zero."),
    suggestion  = paste("The zero / negative SENSOR_LENGTH can be replaced",
                         "with the length over which the sensor takes its",
                         "measurement, in cm (a positive number), if it measures",
                         "over a range of heights (for example a TOMST TMS4",
                         "soil moisture probe), or left NA if it is a point",
                         "sensor that sits at one height (for example a",
                         "temperature sensor).")
  ),

  SENSOR_LENGTH_UNEXPECTED = list(
    severity    = "MAJOR",
    source      = "validate_sensor_length",
    description = paste("SENSOR_LENGTH is filled in for a sensor that",
                         "measures at a single point (such as a temperature",
                         "sensor), where a length is not expected. Either the",
                         "stated logger type or measurement is not quite",
                         "right, or the sensor is actually a different model",
                         "that does measure over a length."),
    suggestion  = paste("Confirm the sensor type. If it's a point sensor,",
                         "clear SENSOR_LENGTH. If it's a spanning variant",
                         "of the declared model, correct LOGGER_TYPE or",
                         "MICROCLIMATE_MEASUREMENT so it is classified",
                         "correctly.")
  ),

  ELEVATION_SCALE_SUSPECTED = list(
    severity    = "MAJOR",
    source      = "validate_elevation",
    description = paste("The ELEVATION column as a whole looks scaled by a",
                         "power of ten. Most of its values are impossible where",
                         "they claim to be, and dividing every one of them by",
                         "the same number makes the column sensible. That",
                         "pattern points at a decimal separator lost when the",
                         "column was exported, rather than a set of separate",
                         "mistakes, so rows that look reasonable on their own",
                         "are affected too."),
    suggestion  = paste("Check how ELEVATION was exported. A comma decimal",
                         "separator dropped on the way out of a spreadsheet",
                         "multiplies every value by a power of ten. The whole",
                         "column needs correcting, not only the rows flagged",
                         "individually. If the values really are as intended,",
                         "nothing needs to change, and this finding does not",
                         "block your submission.")
  ),

  ELEVATION_IMPLAUSIBLE_FOR_COUNTRY = list(
    severity    = "MAJOR",
    source      = "validate_elevation",
    description = paste("The elevation is a plausible number in general, but",
                         "not for the country given in COUNTRY_CODE. For",
                         "example 6644 m is an ordinary elevation somewhere in",
                         "the world, and impossible in Germany, whose highest",
                         "point is 2962 m. A generous margin is allowed above",
                         "the country's highest point and below its lowest, so",
                         "we flag values that are out by a lot rather than by",
                         "a few metres."),
    suggestion  = paste("Check ELEVATION and COUNTRY_CODE together, because",
                         "either one could be the mistaken one. A whole column",
                         "out by a factor of ten or a hundred usually means a",
                         "decimal separator was lost. A single odd row is more",
                         "often a typo, or a site that belongs to a different",
                         "country than the one on the row.")
  ),

  SENSOR_LENGTH_OUT_OF_RANGE = list(
    severity    = "MAJOR",
    source      = "validate_sensor_length",
    description = paste("SENSOR_LENGTH is outside the range expected for this",
                         "sensor model. This is often a unit mix-up (mm",
                         "instead of cm) or a typo."),
    suggestion  = paste("Verify SENSOR_LENGTH. Check for unit confusion",
                         "(mm vs cm), decimal-separator errors, or whether",
                         "the deployed sensor actually matches the",
                         "declared LOGGER_TYPE.")
  ),

  # This is for a sensor with no SENSOR_LENGTH whose MICROCLIMATE_MEASUREMENT is
  # empty or not one of the submission template's measurements, so the app
  # cannot tell whether it needs a length. Together with SENSOR_LENGTH_MISSING,
  # which is for a soil-moisture sensor, and the point sensors, for which NA is
  # right, every row is accounted for, so the schema's empty-column finding on
  # SENSOR_LENGTH stands aside (.SCHEMA_NA_EXPECTED).
  SENSOR_LENGTH_UNDETERMINED = list(
    severity    = "MINOR",
    source      = "validate_sensor_length",
    description = paste("SENSOR_LENGTH is empty or NA for this sensor, and its",
                         "MICROCLIMATE_MEASUREMENT is empty or not one of the submission",
                         "template's measurements, so we cannot tell whether it needs a length. A",
                         "sensor that measures soil moisture needs one; other sensors",
                         "measure at a single point and do not."),
    suggestion  = paste("Please fix the MICROCLIMATE_MEASUREMENT of this sensor first (see",
                         "its own finding). If it measures soil moisture, please also fill",
                         "in SENSOR_LENGTH (in cm); otherwise, NA is right.")
  ),

  # ---- LOGGER_TYPE canonicalisation ---------------------------------------
  # The pre-validation step canonicalise_logger_type_batch (clean_values.R)
  # rewrites LOGGER_TYPE values that match a pattern in logger_type_canon.csv to
  # the standard name of the model, e.g., TMS5, TMS6, ... to TMS4 (TMS1 to TMS3
  # are real models and stay as they are). This finding is raised when the step
  # changes any row. It is Adjusted, like every automatic correction: the
  # pattern is unambiguous, but the step alters what the submitter wrote, so the
  # curator should spot-check it.

  LOGGER_TYPE_CANONICALISED = list(
    severity    = "ADJUSTED",
    source      = "canonicalise_logger_type",
    description = paste("One or more METADATA rows had LOGGER_TYPE values",
                         "rewritten to their standard form using a curated",
                         "list of known logger models. Common cause: Excel",
                         "fill-down auto-incrementing a numeric suffix on a",
                         "model name (e.g. typing 'TMS4' in one cell and",
                         "drag-filling produces TMS5, TMS6, ...). We turned",
                         "all these occurrences into the standard value."),
    suggestion  = paste("You can check the rewritten LOGGER_TYPE values against",
                         "the hardware actually used. If different product variants",
                         "were genuinely deployed, give them distinct LOGGER_TYPE",
                         "values in your file (e.g. 'TMS4' vs 'TMS4-Extreme'), with",
                         "per-device identity in LOGGER_CODE rather than",
                         "LOGGER_TYPE, and upload it again.")
  ),

  # ---- SENSOR_HEIGHT suspicious-unit check --------------------------------
  # A MINOR flag (an issue, not an advisory: nothing is changed) for
  # SENSOR_HEIGHT values whose magnitude lands in bands that usually indicate a
  # unit error (mm or m declared as cm). Legitimate extremes exist so the flag
  # never asserts wrongness - the curator is asked to confirm.

  SENSOR_HEIGHT_SUSPICIOUS_UNIT = list(
    severity    = "MINOR",
    source      = "validate_sensor_height",
    description = paste("One or more SENSOR_HEIGHT values look like they may",
                         "be in the wrong unit. The column expects",
                         "centimetres, but a value whose size is above 1000",
                         "looks like millimetres, and a value whose size is",
                         "between 0 and 1, ignoring the sign, looks like",
                         "metres. The column itself has no upper or lower",
                         "limit, because deep boreholes, tall flux towers and",
                         "sensors right at the surface are all real, so this",
                         "is something to check rather than a limit on how",
                         "high or deep a sensor may sit."),
    suggestion  = paste("Verify the unit of SENSOR_HEIGHT for the affected",
                         "rows. If the submitter used mm, divide by 10; if",
                         "they used m, multiply by 100. If the extreme",
                         "magnitude is real, leave the value unchanged and",
                         "add a SENSOR_COMMENTS note about the unusual geometry.")
  ),

  # ---- Soil moisture UNIT x VALUES cross-check ----------------------------
  # A Major flag, raised when the UNIT declared on a soil-moisture Metadata row
  # does not fit the observed range of that sensor's CTS_VALUES. The check does
  # not convert anything, because the right calibration is the submitter's to
  # know. The curator decides.

  SOIL_MOISTURE_UNIT_SUSPICIOUS = list(
    severity    = "MAJOR",
    source      = "validate_soil_moisture_unit",
    description = paste("The unit given for one or more soil-moisture sensors",
                         "does not match the range of values recorded (for",
                         "example raw logger counts, or fractions between 0",
                         "and 1, labelled as '%')."),
    suggestion  = paste("Check each affected sensor's UNIT and correct it to",
                         "match the recorded values (for example 'Count' for",
                         "raw counts, or convert 0-1 fractions to a",
                         "percentage).")
  ),

  # ---- HABITAT_TYPE x HABITAT_SUB_TYPE cross-check ------------------------
  # Checks HABITAT_TYPE and HABITAT_SUB_TYPE against the IUCN habitat
  # classification in the "APP Habitat types" sheet of the MDB submission
  # template. All these flags are Major, which is the level of both columns in
  # the schema's Columns_definition sheet.

  HABITAT_SUB_TYPE_MISSING = list(
    severity    = "MAJOR",
    source      = "validate_habitat",
    description = paste("HABITAT_TYPE declares a habitat that has sub-types",
                         "per the IUCN taxonomy (everything except 6",
                         "Rocky Areas, 16 Introduced Vegetation, 17 Other,",
                         "18 Unknown) but HABITAT_SUB_TYPE is missing (NA",
                         "or 0). Sub-type is required when the type has",
                         "one."),
    suggestion  = paste("Look up the correct sub-type in the 'APP Habitat",
                         "types' sheet of the submission template and fill",
                         "in HABITAT_SUB_TYPE.")
  ),

  HABITAT_SUB_TYPE_UNEXPECTED = list(
    severity    = "MAJOR",
    source      = "validate_habitat",
    description = paste("HABITAT_TYPE is 6 (Rocky Areas), 16 (Introduced",
                         "Vegetation), 17 (Other) or 18 (Unknown). These four",
                         "types have no defined sub-types in the IUCN",
                         "taxonomy, but HABITAT_SUB_TYPE had a non-zero value."),
    suggestion  = paste("HABITAT_SUB_TYPE can be cleared (left blank or 0) for",
                         "these four types. If a different sub-classification was",
                         "intended, HABITAT_TYPE can be corrected instead.")
  ),

  HABITAT_SUB_TYPE_MISMATCH = list(
    severity    = "MAJOR",
    source      = "validate_habitat",
    description = paste("HABITAT_SUB_TYPE is outside the valid range for",
                         "the declared HABITAT_TYPE per the IUCN taxonomy",
                         "(e.g. TYPE=2 Savanna only accepts SUB in 1-2;",
                         "SUB=15 is meaningless there)."),
    suggestion  = paste("Verify HABITAT_TYPE and HABITAT_SUB_TYPE in the",
                         "'APP Habitat types' sheet of the submission",
                         "template. Either correct the",
                         "sub-type to one of the valid codes for this type,",
                         "or correct the type if the sub-type was the",
                         "intended value.")
  ),

  # ---- Schema-driven generic flag classes ---------------------------------
  # validate_schema raises some flags whose `flag` field is a free-form
  # description rather than a closed code. The entries below summarise the
  # common families, so that submitters know what they mean when they see them
  # in the `_FLAGS_` column of the review workbook.

  SCHEMA_LEVELS_VIOLATION = list(
    severity    = "CRITICAL/MAJOR/MINOR",
    source      = "validate_schema",
    description = paste("The value in this cell is not one of the accepted",
                         "options for this column. The accepted options are",
                         "shown with the finding in the review workbook, which",
                         "comes with your report. Differences in",
                         "capitalisation, spacing, and a few known alternative",
                         "spellings have already been allowed for."),
    # The last sentence (.LEVELS_GET_IN_TOUCH) says that the value may be right
    # and missing from our list, which only the MDB team can add. It belongs to
    # this code only: numbers and DOIs have codes of their own
    # (SCHEMA_NUMERIC_INVALID, SCHEMA_DOI_INVALID), because text in a number
    # column or a web address cannot be right. The How to fix also has "Please
    # check spaces, capitals and dashes too." before the last sentence.
    suggestion  = paste("Replace the value with one from the standard list",
                         "shown with the finding in the review workbook,",
                         "using the exact spelling from that list (for",
                         "example 'YES', not 'Y'). Please check spaces,",
                         "capitals and dashes too.", .LEVELS_GET_IN_TOUCH)
  ),

  SCHEMA_RANGE_VIOLATION = list(
    severity    = "CRITICAL/MAJOR/MINOR",
    source      = "validate_schema",
    description = paste("The number in this cell is outside the range this",
                         "column allows. The allowed range, and the value",
                         "that broke it, are shown with the finding in the",
                         "review workbook. How serious it is depends on the column:",
                         "a date component or a coordinate system code blocks",
                         "submission, while a vegetation measurement is",
                         "reported for checking."),
    suggestion  = paste("Check the value for typos, a wrong unit (for",
                         "example cm given as m), a decimal-separator error",
                         "(comma instead of period), or scientific-notation",
                         "artefacts.")
  ),

  SCHEMA_NA_REQUIRED = list(
    severity    = "MAJOR",
    source      = "validate_schema",
    description = paste("This cell is empty, but this column has to be",
                         "filled in for the dataset to be submitted."),
    suggestion  = paste("The missing value(s) can be filled in; this column is",
                         "required for submission. Refer to the",
                         "submission template's column instructions for",
                         "what the cell should contain.")
  ),

  # Generic catch-all for a type check that failed without a more
  # specific reason. The common cases (numeric / email / ORCID / DOI)
  # each have their own glossary code below, so this entry only fires
  # for the rare "Check failed" fallback and stays deliberately generic.
  SCHEMA_TYPE_MISMATCH = list(
    severity    = "MAJOR",
    source      = "validate_schema",
    description = paste("The value in this cell is not in the form this",
                         "column expects."),
    suggestion  = paste("Check the value against the column's instructions",
                         "in the submission template and correct it to match",
                         "the expected format.")
  ),

  # Numeric column had a value that is not a plain number.
  SCHEMA_NUMERIC_INVALID = list(
    severity    = "CRITICAL/MAJOR",
    source      = "validate_schema",
    description = paste("This cell should hold a number, but the value is",
                         "not a plain number and could not be turned into",
                         "one."),
    suggestion  = paste("This column must contain only numbers, with no",
                         "units, symbols, or extra text.")
  ),

  # Email column had a value that is not a valid address.
  SCHEMA_EMAIL_INVALID = list(
    severity    = "CRITICAL/MAJOR",
    source      = "validate_schema",
    description = paste("This cell should hold an email address, but the",
                         "value is not a valid one. The main contact address",
                         "must be valid for the dataset to be accepted; a",
                         "second address is reported for checking."),
    suggestion  = paste("Enter a valid email address (for example",
                         "jane.doe@example.org).")
  ),

  # ORCID column had a value that is not in the expected form.
  SCHEMA_ORCID_INVALID = list(
    severity    = "MAJOR",
    source      = "validate_schema",
    description = paste("This cell should hold an ORCID, but the value is",
                         "not in the expected form."),
    suggestion  = paste("An ORCID must look like XXXX-XXXX-XXXX-XXXX (four",
                         "groups of four characters, separated by hyphens).")
  ),

  # An ORCID written with spaces, dots or missing hyphens (or with hyphens and
  # stray spaces) is rewritten as XXXX-XXXX-XXXX-XXXX in the submission package,
  # by normalise_orcid_batch (.route_orcid_adjustments turns the rewrites into
  # this finding). This is done only when its check character is right. Every
  # other value that is not in this form is still SCHEMA_ORCID_INVALID. Nothing
  # is asked of the submitter, so the advice does not point back to a step. The
  # finding adds one line saying how many ORCIDs were rewritten.
  SCHEMA_ORCID_ADJUSTED = list(
    severity    = "ADJUSTED",
    source      = "orcid_adjusted",
    description = paste("We fixed the formatting of an ORCID that was written with",
                         "spaces, dots or missing hyphens, so it reads XXXX-XXXX-XXXX-XXXX."),
    suggestion  = "Nothing to do; you can write ORCIDs with hyphens in your file next time."
  ),

  # A value in EXPERIMENT_DOI is not in the expected form. The check accepts the
  # DOI with or without https://doi.org/ before it, so the advice, the example
  # and the location say so.
  SCHEMA_DOI_INVALID = list(
    severity    = "MINOR",
    source      = "validate_schema",
    description = paste("This cell should hold a DOI, but the value is not",
                         "in the expected form."),
    suggestion  = paste("Please enter the DOI in the form 10.1234/abc,",
                         "with or without https://doi.org/ before it.")
  ),

  # A column-level finding (row = NA). It is raised when a column of the
  # submitter's sheet is empty or NA on every row, or is not in the sheet at all
  # (validate_schema; translate_errors marks both as Empty). It appears on the
  # Summary tab of the review workbook (for_review.xlsx). The general text
  # follows the finding's severity. Otherwise, one text for all three severities
  # would tell a Major or Minor finding that it was Critical. The glossary
  # tables give each text its own row (flag_glossary_df), and so does How to
  # fix: one line for all three ("Some columns are required ...") would leave
  # the submitter guessing which kind theirs is.
  SCHEMA_EMPTY_COLUMN = list(
    severity    = "CRITICAL/MAJOR/MINOR",
    source      = "validate_schema",
    severity_descriptions = c(
      CRITICAL = paste("This column is expected for this sheet, but every cell",
                       "in it is empty or NA. We cannot proceed without it."),
      MAJOR    = paste("This column is expected for this sheet, but every cell",
                       "in it is empty or NA. It is part of the submission template, but",
                       "not strictly required for submission."),
      MINOR    = paste("This column is expected for this sheet, but every cell",
                       "in it is empty or NA. It is part of the submission template, but",
                       "not strictly required for submission.")),
    severity_suggestions = c(
      CRITICAL = paste("Fill in this column and upload your file again: we cannot",
                       "accept the dataset without it."),
      MAJOR    = paste("This column is not required for submission. If it applies",
                       "to your data, fill it in and upload your file again;",
                       "otherwise you can leave it empty."),
      MINOR    = paste("This column is not required for submission. If it applies",
                       "to your data, fill it in and upload your file again;",
                       "otherwise you can leave it empty."))
  ),

  SCHEMA_DISAMBIG_COLNAME = list(
    severity    = "MAJOR",
    source      = "validate_schema",
    description = paste("A column header in the submitted sheet was either",
                         "blank or the same as another column's header, so it",
                         "could not be matched to an expected column. That",
                         "column's data is not checked or carried through",
                         "under its intended name."),
    suggestion  = paste("Open the source Excel file and check column",
                         "headers. Common causes: (1) the same header",
                         "appears in two columns (rename one to match the",
                         "schema), (2) the header cell is blank but the",
                         "column below has data (give it a proper schema",
                         "header), (3) a stray column at the",
                         "far right of the data region (delete if empty).",
                         "Re-export after fixing.")
  ),

  SCHEMA_MISSING_COLUMN = list(
    severity    = "CRITICAL/MAJOR/MINOR",
    source      = "validate_schema",
    description = paste("A column that is expected for this sheet is not",
                         "there at all. This usually means it was renamed,",
                         "deleted, or never exported. How serious it is",
                         "depends on the column: identifier columns such as",
                         "META_ID or Raw_data_identifier are the most",
                         "important. (A column that is present but empty is",
                         "reported separately.)"),
    suggestion  = paste("Confirm the column wasn't renamed during",
                         "post-processing (e.g. 'Latitude_DD' \u2192",
                         "'Latitude') and that your file still includes",
                         "it. Refer to the submission template's",
                         "standard column list for the exact spelling.")
  ),

  HABITAT_PAIR_INCOMPLETE = list(
    severity    = "MAJOR",
    source      = "validate_schema",
    description = paste("HABITAT_TYPE and HABITAT_SUB_TYPE go together: both",
                         "must be filled in on the same row. We flag a row",
                         "where one of the two is filled in and the other is",
                         "left empty."),
    suggestion  = paste("Populate both columns on every affected row.",
                         "HABITAT_TYPE takes integers 1-18; HABITAT_SUB_TYPE",
                         "takes 1-18 within the parent type. Refer to the",
                         "IUCN habitat classification document for the",
                         "valid pairings.")
  ),

  CROSSREF_MISSING_RDI_COLUMN = list(
    severity    = "CRITICAL",
    source      = "validate_crossref",
    description = paste("The METADATA sheet has no Raw_data_identifier",
                         "column (case-insensitive match). Without an",
                         "RDI column, metadata rows cannot be linked to",
                         "TIMESERIES rows, and the checks that need",
                         "that link (sensor height, microclimate, plots)",
                         "cannot run."),
    suggestion  = paste("A Raw_data_identifier column can be added to METADATA,",
                         "with one row per logical sensor; the value",
                         "must match the corresponding TIMESERIES rows'",
                         "Raw_data_identifier exactly (case-sensitive).")
  ),

  CROSSREF_NO_TIMESERIES = list(
    severity    = "CRITICAL",
    source      = "validate_crossref",
    description = paste("The submission has no timeseries sheet: no sheet",
                         "other than Metadata carries a Raw_data_identifier",
                         "column, so there is no measurement data to link.",
                         "An MDB dataset cannot be accepted without",
                         "measurement data."),
    suggestion  = paste("Confirm your file contains a sheet",
                         "named as in the submission template (commonly",
                         "'Raw time series data' or 'TIMESERIES') with",
                         "Raw_data_identifier + value columns. A submission",
                         "without time series data cannot be processed, so",
                         "add the measurements if they are missing.")
  ),

  SCHEMA_HEADERLESS_SHEET = list(
    severity    = "CRITICAL",
    source      = "validate_schema",
    description = paste("Almost none of this sheet's column headers are",
                         "recognised. This nearly always means the sheet has",
                         "no header row, so the first row of data was read as",
                         "the column names. The data cannot be checked or",
                         "loaded until the sheet has a proper header row."),
    suggestion  = paste("Open the submission's source file, confirm row 1",
                         "carries the standard schema headers (refer to",
                         "the submission template), fix if missing, and",
                         "re-export. The finding clears once the top row",
                         "contains recognised column names.")
  ),

  # A value read as another word for the submission template's value, using the
  # alias table (.LEVEL_ALIASES in clean_values.R), e.g., "Incident radiation"
  # as SOLAR_RADIATION or "RH" as RELATIVE_HUMIDITY. canonicalise_levels makes
  # the rewrite in the submission package, and .route_alias_adjustments turns it
  # into this finding. There is one finding for each sheet and column, it asks
  # no question and it does not change the verdict. Only a rewrite to another
  # word counts: a change of capitals, spaces, underscores, slashes or
  # superscripts (e.g., "m3/m3" for "m³/m³") is only standardised and stays on
  # the Transformations tab (.alias_is_adjusted). The card adds one line, or one
  # bullet for each value, taken from the transformations log. The column
  # rewrites made before the alias table (the licence forms and the "promised"
  # species answers) are reported through this same finding by the same rule.
  SCHEMA_ALIAS_ADJUSTED = list(
    severity    = "ADJUSTED",
    source      = "clean_values",
    description = paste("We read a value that was written in another way as the",
                         "submission template's value with the same meaning, for",
                         "example 'Incident radiation' as SOLAR_RADIATION. Your",
                         "submission package uses the submission template's value;",
                         "the review workbook's sheets keep your value as you sent it."),
    # The line that points the submitter to the team stays, for a value that is
    # kept as written.
    suggestion  = paste("Please check that each value was read correctly and as you",
                         "intended. In case a value was not processed correctly, please",
                         "correct it in your file and upload it again. If you believe the",
                         "value as you submitted it should be kept, please contact the",
                         "MDB team.")
  ),

  # ---- Cross-reference -----------------------------------------------------

  CROSSREF_RDI_NOT_IN_METADATA = list(
    severity    = "CRITICAL",
    source      = "validate_crossref",
    description = paste("A Raw_data_identifier value appears in TIMESERIES",
                         "but does not have a matching row in METADATA.",
                         "We cannot link this measurement to any site",
                         "description."),
    suggestion  = paste("If the finding names a likely match in METADATA, the same",
                         "sensor is written two ways: use one identifier in both",
                         "sheets. Otherwise add a METADATA row describing the",
                         "identifier (location, sensor, etc.), or remove the",
                         "affected TIMESERIES rows if the sensor shouldn't be in",
                         "this submission.")
  ),

  # Critical since v0.9.99, because the measurements may not have made it into
  # the submission, and only the submitter can say whether to add them or remove
  # the row.
  CROSSREF_RDI_NOT_IN_TIMESERIES = list(
    severity    = "CRITICAL",
    source      = "validate_crossref",
    description = paste("A Raw_data_identifier is in METADATA but has no measurements",
                         "in any timeseries sheet. The measurements may not have made",
                         "it into the submission."),
    suggestion  = paste("Add this sensor's measurements, or, if it recorded nothing for",
                         "this submission, remove its METADATA row. If its measurements",
                         "are under another name (where the finding names a likely one),",
                         "use the same identifier in both sheets.")
  ),

  CROSSREF_RDI_MULTISENSOR_UNRESOLVED = list(
    severity    = "CRITICAL",
    source      = "validate_crossref",
    description = paste("One Raw_data_identifier is reused for several",
                         "different measurements on the same logger, but the",
                         "timeseries value columns do not line up with the",
                         "sensors listed in Metadata. It is then impossible to",
                         "tell which measurement each timeseries belongs to,",
                         "so the data would be exported with blank or wrong",
                         "measurement labels (for example humidity coming out",
                         "labelled as temperature)."),
    suggestion  = paste("Give each sensor its own Raw_data_identifier (for",
                         "example add the measurement or the Sensor_code as a",
                         "suffix), or name the timeseries value columns to",
                         "match the Sensor_code values in Metadata, so every",
                         "sensor can be matched to its Metadata row.")
  ),

  # Some validators, validate_crossref among them, still raise flags with
  # lowercase names such as `duplicate_key`, `no_contactable_email` and
  # `missing_sheet`. Before they reach the review workbook, `.FLAG_RENAME` (in
  # flags.R) rewrites them to the UPPER_SNAKE codes of the entries below, so the
  # glossary needs an entry for each. Without one, flag_glossary_df() warns
  # about the missing code and leaves it out of the glossary.
  #
  # There is deliberately no CROSSREF_INCOMPLETE_VEGETATION flag. The check that
  # matters is CROSSREF_SURVEY_ID_DATA_NOT_IN_META, which catches the case that
  # is actually broken: Vegetation data rows that refer to a SURVEY_ID missing
  # from the Vegetation metadata.
  CROSSREF_DUPLICATE_KEY = list(
    severity    = "CRITICAL",
    source      = "validate_crossref",
    description = paste("Two or more METADATA rows share the same",
                         "(Raw_data_identifier, Sensor_code) combination,",
                         "or the same Raw_data_identifier when Sensor_code",
                         "is absent. The measurements carry only the identifier",
                         "(and, on a sheet with a column per sensor, the",
                         "column), so the check cannot tell which of those rows",
                         "a measurement belongs to."),
    # The advice never says "keep only one row": a repeated row may stand for a
    # sensor whose measurements did not make it into the file, so only the
    # submitter can say which row goes.
    suggestion  = paste("Give each sensor, and each campaign of a logger, its own",
                         "Raw_data_identifier, used on its Metadata row and on its",
                         "measurements. Where two rows describe the same sensor, keep the",
                         "one that is right. A repeated row may also stand for a sensor",
                         "whose measurements did not make it into the file: then add those",
                         "measurements under their own identifier. In the app, one logger",
                         "used in several campaigns can be confirmed on the Review tab.")
  ),

  CROSSREF_NO_CONTACTABLE_EMAIL = list(
    severity    = "MAJOR",
    source      = "validate_crossref",
    description = paste("No PEOPLE row carries a valid email address in",
                         "EMAIL or SECOND_EMAIL. Without one, there is no way",
                         "to reach you if we have a question about the",
                         "submission."),
    suggestion  = paste("Add at least one PEOPLE row (Contact or Owner) with",
                         "a valid email address, and fix any typos in the",
                         "existing email addresses.")
  ),

  CROSSREF_MISSING_SHEET = list(
    severity    = "CRITICAL",
    source      = "validate_crossref",
    description = paste("A required sheet (Metadata, People) is absent from",
                         "your file. Without it we cannot link",
                         "your measurements to their site details and contact",
                         "people, so the submission cannot be accepted."),
    suggestion  = paste("Add the missing sheet using the submission",
                         "template, fill in the required columns, and",
                         "upload your file again.")
  ),

  # META_ID must be unique. This is a separate check from the duplicate_key
  # check on the pair of Raw_data_identifier (RDI) and Sensor_code, because the
  # submission template asks for a unique META_ID on its own ("Add a unique
  # number for each row").
  CROSSREF_DUPLICATE_META_ID = list(
    severity    = "CRITICAL",
    source      = "validate_crossref",
    description = paste("One or more META_ID values appear on more than",
                         "one METADATA row. The submission template's",
                         "instruction for META_ID is 'Add a unique number",
                         "for each row'. META_ID must be unique on every",
                         "METADATA row."),
    suggestion  = paste("Re-number the duplicate rows so every METADATA row",
                         "has a unique META_ID. This value also links PEOPLE",
                         "rows to their corresponding METADATA entries, so",
                         "after renumbering, check that the PEOPLE sheet still",
                         "points to the right rows.")
  ),

  CROSSREF_PEOPLE_META_ID_INVALID = list(
    severity    = "CRITICAL",
    source      = "validate_crossref",
    description = paste("One or more PEOPLE meta_id values are not valid",
                         "references to a Metadata row. The meta_id column in",
                         "the People sheet should list the row numbers from the",
                         "Metadata sheet (for example '1-6'), but these values",
                         "are something else (a date, a logger identifier, or",
                         "other text) and could not be matched to a row."),
    suggestion  = paste("Set each person's meta_id to the Metadata row numbers",
                         "they own. Use '1-N' (N = the number of Metadata rows)",
                         "when a person is associated with all of the data.")
  ),

  CROSSREF_PEOPLE_LINKAGE_INCOMPLETE = list(
    severity    = "CRITICAL",
    source      = "validate_crossref",
    description = paste("Some Metadata rows are not owned by anyone: their",
                         "meta_id is not referenced by any row in the People",
                         "sheet. Every timeseries needs a data owner, so no row",
                         "may be left unassigned. We flag this only when we",
                         "cannot fill the gap safely ourselves, for example",
                         "when different people each own a different set of",
                         "rows and some rows fall outside all of them."),
    suggestion  = paste("Extend the People meta_id references so every Metadata",
                         "row is covered by at least one person. If everyone",
                         "shares all the data, set each person's meta_id to",
                         "'1-N' (N = the number of Metadata rows).")
  ),

  # SURVEY_ID cross-reference. Its flags are only raised when the Vegetation
  # metadata is present and carries at least one SURVEY_ID. The three sibling
  # flags share the same source and severity, and are kept apart so that
  # curators can tell which sheet is the source of the mismatch.
  CROSSREF_SURVEY_ID_DATA_NOT_IN_META = list(
    severity    = "MAJOR",
    source      = "validate_crossref",
    description = paste("A SURVEY_ID value appears in Vegetation data but",
                         "is not listed in Vegetation metadata. If vegetation",
                         "data is provided, each vegetation-data row must",
                         "reference a survey defined in Vegetation metadata."),
    suggestion  = paste("Either add the missing SURVEY_IDs to Vegetation",
                         "metadata, or fix the Vegetation data rows to",
                         "use an existing SURVEY_ID.")
  ),

  CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META = list(
    severity    = "MAJOR",
    source      = "validate_crossref",
    description = paste("A SURVEY_ID value appears in a People row but is not",
                         "listed in the Vegetation metadata sheet. People rows",
                         "tagged with a SURVEY_ID should reference a survey",
                         "defined in Vegetation metadata."),
    suggestion  = paste("Either add the missing SURVEY_IDs to Vegetation",
                         "metadata, or correct the People rows.")
  ),

  CROSSREF_DUPLICATE_SURVEY_ID = list(
    severity    = "MAJOR",
    source      = "validate_crossref",
    description = paste("One or more SURVEY_ID values appear on more than",
                         "one Vegetation metadata row. SURVEY_ID is the",
                         "identifier that links Vegetation metadata to",
                         "People and Vegetation data, so it has to be unique."),
    suggestion  = paste("Re-number the duplicate SURVEY_ID rows so each",
                         "survey has a unique identifier.")
  ),

  # Unprocessable sheets. Raised when the submission has sheets outside the
  # current schema (e.g., PEATLAND METADATA, GROUNDWATER and PEAT DATA, other
  # custom add-ons), which would otherwise be dropped without notice. The sheets
  # that the submission template includes for guidance (README, APP HABITAT
  # TYPES) do not trigger it.
  UNPROCESSABLE_SHEETS = list(
    severity    = "MAJOR",
    source      = "validate_crossref",
    # The finding's own text (validate_crossref.R) opens with the same first
    # sentence: "Only the sheets of the submission template are checked and
    # packaged."
    description = paste("Only the sheets of the submission template are checked",
                         "and packaged. Some sheets in your file are not part of the",
                         "submission template, so we leave them out. They are",
                         "not in the archive the MDB processes, though the copy",
                         "of your file in the package still has them. The rest",
                         "of your data is checked and packaged as usual."),
    suggestion  = paste("If you do not need a sheet that is left out, there is",
                         "nothing to do. If it holds data you want included, put",
                         "that data into the sheets of the submission template,",
                         "or contact the MDB team.")
  ),

  # The submitter's YES / NO answer in Metadata contradicts the file: they
  # answered YES to having species composition or species trait data, but the
  # sheet that holds it has no records. A blank optional sheet on its own is
  # unremarkable, so only this contradiction is reported. It is Major and does
  # not block, because a dataset may legitimately be sent before its vegetation
  # survey.
  CROSSREF_SPECIES_DATA_DECLARED_MISSING = list(
    severity    = "MAJOR",
    source      = "validate_crossref",
    description = paste("The Metadata sheet says this submission includes",
                         "species composition or species trait data, but the",
                         "sheet that holds it is empty. A sheet with nothing",
                         "under its header is left out of the submission, so",
                         "the data would go missing without this notice."),
    suggestion  = paste("Add the species data to the sheet named in the",
                         "finding, or change the answer in Metadata to NO if",
                         "you are not submitting it this time.")
  ),

  # Date order. Raised when END_DATE, once packed into one value, is earlier
  # than START_DATE on any Metadata row. validate_schema already checks the
  # validity of the individual parts (YEAR / RANGE), so this check only compares
  # rows where both dates are completely filled in with valid integers.
  DATE_ORDER_INVALID = list(
    severity    = "MAJOR",
    source      = "validate_date_order",
    description = paste("END_DATE is earlier than START_DATE on one or more",
                         "METADATA rows. A deployment cannot end before it",
                         "begins; one of the two dates is typed wrong."),
    suggestion  = paste("Verify both dates on the flagged rows; the end",
                         "date is most often the culprit (typo in year,",
                         "or day/month swap). Correct your file and upload",
                         "it again.")
  ),

  # ---- Geolocation ---------------------------------------------------------

  GEO_RANGE_VIOLATION = list(
    severity    = "CRITICAL/MAJOR",
    source      = "validate_geo",
    description = paste("A LATITUDE outside -90 to 90 cannot represent a real",
                         "location and therefore blocks submission (Critical).",
                         "A LONGITUDE outside -180 to 180 can still represent",
                         "a real location because longitudes wrap around the",
                         "globe (e.g. -212.7 is equivalent to 147.3). It",
                         "therefore does not block submission: if it is",
                         "consistent with the declared country, it is",
                         "automatically wrapped back into the valid range;",
                         "otherwise, it is flagged for a check (Major).",
                         "Coordinates of exactly 0, 0 are treated like an",
                         "impossible latitude and also block submission, as",
                         "they are almost always placeholders for a missing",
                         "location."),
    suggestion  = paste("Verify the coordinate values. Common causes are a",
                         "decimal-separator or typing error (comma for period,",
                         "or extra digits) and, for a longitude, a wrapped value",
                         "past +/-180. With a correct COUNTRY_CODE, a longitude",
                         "past +/-180 is wrapped back into range for you.",
                         "A LAT/LON swap is flagged separately as",
                         "GEO_LATLON_SWAP.")
  ),

  GEO_LATLON_SWAP = list(
    severity    = "MAJOR",
    source      = "validate_geo",
    description = paste("The latitude and longitude columns look like they",
                         "have been swapped: the latitude values are too large",
                         "to be latitudes, or the point lands in the declared",
                         "country only when the two are switched."),
    suggestion  = "Swap LATITUDE and LONGITUDE columns."
  ),

  GEO_COUNTRY_MISMATCH = list(
    severity    = "MAJOR",
    source      = "validate_geo",
    description = paste("The coordinates do not fall inside the country given",
                         "in COUNTRY_CODE (allowing a small margin at the",
                         "border)."),
    suggestion  = paste("Either fix COUNTRY_CODE to match the country the",
                         "coordinates fall in, or fix the coordinates.",
                         "Small mismatches near borders or on coastlines and",
                         "islands are usually map-boundary rounding near",
                         "coasts and borders, and safe to leave.")
  ),

  # The text of this entry is for one site that stands out. The finding words
  # itself by the number of distinct sites flagged: for several sites it takes
  # `several` instead (.geo_outlier_text). That text is written into the finding
  # itself (GEO_SPATIAL_OUTLIER is in .OWN_FIX_FLAGS), so the PDF report,
  # _FLAGS.csv, the review workbook and the app show the one that fits. The
  # glossary tables and mdb_explain_flag() keep the singular text, which is the
  # general one.
  GEO_SPATIAL_OUTLIER = list(
    severity    = "MINOR",
    source      = "validate_geo",
    description = paste("One site sits much farther away from the rest of the",
                         "dataset's sites than the others do, so it stands out",
                         "as a possible location error."),
    suggestion  = paste("You can check the outlier site's coordinates; if",
                         "the location is intentional, it can be left as is."),
    several     = c(
      description = paste("Some sites sit much farther away from the rest of the",
                           "dataset's sites than the others do, so they stand out",
                           "as possible location errors."),
      suggestion  = paste("You can check the coordinates of the sites that stand",
                           "out; if the locations are intentional, they can be",
                           "left as they are."))
  ),

  # Flags with the ADJUSTED status: the clean step has already corrected the
  # coordinate and recorded the before and after values in the transformations
  # log. They are not problems that the submitter has to fix. They record that
  # we changed the data on a reasonable assumption, and are shown so that the
  # change is never silent and always gets a human confirmation before the
  # build.
  GEO_DECIMAL_ADJUSTED = list(
    severity    = "ADJUSTED",
    source      = "canonicalise_geo",
    description = paste("A coordinate was outside the valid range and looked",
                         "like a misplaced decimal point, or a dropped minus",
                         "sign. We recovered the most likely value that falls",
                         "inside the declared country and used that. Your",
                         "submitted value is kept on record."),
    suggestion  = paste("Open the Locations tab and confirm the adjusted",
                         "location is where the site really is. If it is not,",
                         "keep your original values and reach out to the MDB team.")
  ),

  GEO_LONGITUDE_ADJUSTED = list(
    severity    = "ADJUSTED",
    source      = "canonicalise_geo",
    description = paste("A longitude was outside -180 to 180. It points to the",
                         "same place once wrapped into the standard range, and it",
                         "matched the declared country, so we wrapped it into",
                         "range. The site does not move; only the number changes."),
    suggestion  = paste("Open the Locations tab and confirm the location.",
                         "If the declared country is wrong, correct it in your",
                         "file and upload it again.")
  ),

  GEO_SWAP_ADJUSTED = list(
    severity    = "ADJUSTED",
    source      = "canonicalise_geo",
    description = paste("Latitude and longitude were swapped, as you confirmed,",
                         "so the coordinates make sense for your sites (in most",
                         "cases, so they fall inside the declared country)."),
    suggestion  = paste("Open the Locations tab and confirm the swapped",
                         "coordinates place your sites correctly.")
  ),

  GEO_CRS_ADJUSTED = list(
    severity    = "ADJUSTED",
    source      = "canonicalise_geo",
    description = paste("Your coordinates were already in degrees but the declared",
                         "EPSG named a projected system, so we set the coordinate",
                         "system to WGS84 (EPSG 4326), as you confirmed. The",
                         "coordinates themselves are unchanged."),
    # The Locations tab offers the choice and the reprojection works, so the
    # advice no longer sends the submitter to the team. The dots stand for the
    # EPSG number declared in the submitted file. This is the general text. The
    # finding written for a file puts the number in (.crs_adjusted_fix()), and
    # that text is used for the error table, _FLAGS.csv and the app's card. The
    # PDF report and the review workbook say "upload your file again" instead
    # (.SUGGESTION_AFTER_BUILD), because the build is already behind them.
    suggestion  = paste("Please check that your coordinates are longitude and",
                         "latitude in degrees. If they are really projected",
                         "metres, please choose \"Build as EPSG:... (metres)\" on",
                         "the Locations tab instead.")
  ),

  # A three-letter Country_code is rewritten as its two-letter code in the
  # submission package, by normalise_country_code_batch (.route_geo_adjustments
  # turns the rewrites into this finding). Nothing is asked of the submitter, so
  # the advice does not point back to a step and reads the same in the app,
  # _FLAGS.csv, the PDF report and the review workbook.
  GEO_COUNTRY_CODE_ADJUSTED = list(
    severity    = "ADJUSTED",
    source      = "canonicalise_geo",
    description = "We changed a three-letter country code to its two-letter variant.",
    suggestion  = "Nothing to do; you can use two-letter country codes in your file next time."
  ),

  GEO_CRS_MISMATCH = list(
    severity    = "CRITICAL/MAJOR",
    source      = "validate_geo + canonicalise_geo",
    description = paste("The coordinate system named in the EPSG code does",
                         "not match the coordinate values. This can happen three",
                         "ways: the code says plain latitude/longitude but the",
                         "values are too large for degrees; or it names a",
                         "projected system (coordinates in metres on a flat grid,",
                         "not degrees) but the values look like degrees; or it",
                         "names a projected system and the values are far too",
                         "large even for that system, so they do not land",
                         "anywhere on Earth (usually a lost decimal separator,",
                         "for example a European comma dropped from projected",
                         "metres). Very large mismatches block loading; smaller",
                         "ones are reported for checking."),
    suggestion  = paste("Check whether the declared EPSG matches the",
                         "coordinate format in LATITUDE / LONGITUDE. Most",
                         "common case: EPSG declared as a projected CRS (3857,",
                         "UTM, a national grid) but the LAT/LON values are",
                         "WGS84 decimal degrees, so correct EPSG to 4326. If",
                         "the values really are projected, double-check the",
                         "EPSG code matches the projection used during data",
                         "capture.")
  ),

  # ---- Cross-reference (canonicalise_special) -----------------------------
  # Reports a submitted value whose two halves disagree, e.g., the abbreviation
  # half says one thing and the half in brackets says another. The
  # canonicalise_special pre-validation step cannot safely strip such values,
  # because silently picking one half would erase the disagreement. It leaves
  # them untouched, and validate_schema's LEVELS or RANGE check raises its own
  # finding alongside this one, so the curator sees both.

  TIMEZONE_CROSS_REFERENCE_INCONSISTENT = list(
    severity    = "MAJOR",
    source      = "canonicalise_special",
    description = paste("The TIMEZONE value pairs a time-zone abbreviation",
                         "with a UTC offset in brackets, and the two disagree",
                         "(for example 'GMT (UTC-5)', where GMT is UTC+0). The",
                         "value was left as it is, since there is no way to",
                         "tell which half is correct."),
    suggestion  = paste("The TIMEZONE cell has two parts that disagree:",
                         "an abbreviation (e.g. 'GMT') and a UTC offset",
                         "in brackets (e.g. 'UTC-5'). Decide which is",
                         "correct, then rewrite the cell to just that",
                         "value, either 'EST' OR 'UTC-5' alone, not both.")
  ),

  PEOPLE_LINKAGE_AUTOFILLED = list(
    severity    = "ADJUSTED",
    source      = "owner_linkage_autofill_batch",
    description = paste("The PEOPLE owner-linkage column (META_ID or",
                         "SURVEY_ID) was completely empty. Instead of blocking",
                         "the dataset, the column was filled with a default",
                         "assumption, linking all data to all authors (written",
                         "as the range 1-<max id>). The assumption is logged",
                         "in the Transformations sheet of the review workbook."),
    suggestion  = paste("If every author is indeed responsible for all of the",
                         "submitted data, this default matches. If a specific",
                         "author-to-data mapping was intended, the linkage column",
                         "(META_ID / SURVEY_ID) can be filled in accordingly so the",
                         "ownership is recorded correctly.")
  ),

  PEOPLE_LINKAGE_RECOVERED = list(
    severity    = "ADJUSTED",
    source      = "owner_linkage_recover_batch",
    description = paste("The PEOPLE META_ID column held values that did not",
                         "map cleanly to the metadata rows by their number, or",
                         "that covered only some of them, so the linkage was",
                         "reconstructed.",
                         "The exact change that was applied for this dataset",
                         "is recorded with the finding and in the Transformations sheet",
                         "of the review workbook."),
    suggestion  = paste("You can check that the reconstructed link is correct for",
                         "this dataset. If a different author-to-data mapping was",
                         "intended, the META_ID column can be set to the correct",
                         "metadata row numbers so ownership is recorded",
                         "correctly.")
  ),

  METADATA_DATE_RECOVERED = list(
    severity    = "ADJUSTED",
    source      = "recover_metadata_dates",
    description = paste("One or more METADATA START_DATE_*/END_DATE_*",
                         "component cells held a full calendar date instead of",
                         "a plain integer (an Excel auto-format artefact). It",
                         "was split back into integer YEAR/MONTH/DAY. Where",
                         "the logger's measurements were available, the",
                         "recovered date was checked to fall within their",
                         "span. The change is logged in the",
                         "transformations sheet."),
    suggestion  = paste("You can check the recovered Start/End dates are correct.",
                         "To avoid this next time, YEAR, MONTH and DAY can be",
                         "entered as plain integers (not a date Excel auto-formats).")
  ),

  METADATA_DATE_BACKFILLED = list(
    severity    = "ADJUSTED",
    source      = "recover_metadata_dates",
    description = paste("A METADATA START or END date was empty. It was",
                         "filled from the logger's observed timeseries span",
                         "(START = first recorded measurement, END = last).",
                         "This is an assumption based on the data, logged in",
                         "the Transformations sheet of the review workbook."),
    suggestion  = paste("You can confirm the filled date matches the intended",
                         "deployment date. If the logger was deployed or",
                         "retrieved on a different day than its first/last",
                         "measurement, the intended Start/End date can be entered",
                         "instead.")
  ),

  METADATA_DATE_TS_MISMATCH = list(
    severity    = "MAJOR",
    source      = "validate_metadata_date_span",
    description = paste("A METADATA START or END date sits more than 90 days",
                         "outside the date range actually covered by that",
                         "logger's (Raw_data_identifier's) timeseries. The date",
                         "is a valid number so it passes the range check, but it",
                         "does not match when the data was recorded."),
    suggestion  = paste("Check the Start/End date against the logger's data. A",
                         "common cause is a wrong year (off-by-one) or a typo;",
                         "correct it so the metadata window matches the",
                         "timeseries.")
  ),

  TS_DUPLICATE_ROW_COLLAPSED = list(
    severity    = "ADJUSTED",
    source      = "collapse_duplicate_timeseries_rows",
    description = paste("Two or more TIMESERIES rows were exact duplicates",
                         "(identical in every column, including the date and",
                         "time) of one another. One copy was kept and the",
                         "others were removed. Because the removed rows were",
                         "identical to the one kept, no distinct values were lost.",
                         "Measurements that repeat the same value at DIFFERENT",
                         "times, and any date-and-time carrying two DIFFERENT",
                         "values, were left untouched. The change is logged in the",
                         "transformations sheet."),
    suggestion  = paste("You can confirm the removed rows were genuine duplicates",
                         "by checking the Transformations sheet of the review workbook. If a single date",
                         "and time should instead carry more than one DIFFERENT",
                         "measurement, that is a separate problem, flagged as",
                         "TS_VALUE_CONFLICT.")
  ),

  # Rows on a time series sheet that hold a Raw_data_identifier (the sensor
  # name) and nothing else, apart from a time, are left out in the clean step
  # (clean_values.R, drop_empty_timeseries_rows), as an automatic correction
  # (ADJUSTED). This happens, e.g., when the Raw_data_identifier column is
  # filled down to the bottom of the sheet. A sheet on which every row would be
  # left out is not touched.
  TS_EMPTY_ROWS_REMOVED = list(
    severity    = "ADJUSTED",
    source      = "drop_empty_timeseries_rows",
    description = paste("Some rows on the time series sheet hold a Raw_data_identifier",
                         "but no date and no measurement: Year, Month and Day are empty,",
                         "and so is every measurement column. They carry no data, so they",
                         "were left out of your submission. A row with a date or a value is",
                         "never left out. The change is logged in the Transformations sheet",
                         "of the review workbook."),
    suggestion  = paste("Nothing needs fixing in this submission. This usually happens",
                         "when the Raw_data_identifier column is filled down past the last",
                         "measurement, for example to the end of the sheet. Before you send",
                         "this file again, please clear those rows.")
  ),

  # A column without a header on a time series sheet that holds only text and no
  # number (a note) is left out in the clean step (headerless_text_columns.R),
  # e.g., a column named ...7 that holds "sensor moved" below row 1,000. The
  # Excel reader looks at every row to decide column types (.XLSX_GUESS_MAX),
  # not only the first 1,000, so such a note is read as text and reaches the
  # clean step. Without this step, it would count as a sensor column with no
  # Metadata row.
  #
  # There is one finding for each sheet, worded for one column or for several.
  # The glossary entry here has the general text, and since the code is listed
  # in .OWN_FIX_FLAGS, each finding's own advice (.headerless_fix) is shown
  # instead in the PDF, _FLAGS.csv, the review workbook and the app.
  TS_HEADERLESS_TEXT_COLUMNS_REMOVED = list(
    severity    = "ADJUSTED",
    source      = "drop_headerless_text_columns",
    description = paste("A column without a header on a time series sheet held only text,",
                         "such as notes, and no measurements, so we left it out."),
    suggestion  = paste("Nothing to do; if these columns hold measurements, please give",
                         "them a header and upload your file again.")
  ),

  # The submission template's own example rows, left in a file (added in
  # v0.9.97, see template_rows.R). Only rows that match an example row exactly
  # are removed, when the file is read (the LOAD phase).
  TEMPLATE_EXAMPLE_ROWS_REMOVED = list(
    severity    = "ADJUSTED",
    source      = "strip_instruction_rows",
    description = paste("Some rows in your file are the submission template's",
                         "own example rows, left in place: for example the Plot3",
                         "rows with Achillea millefolium and Trifolium repens on",
                         "the Vegetation data sheet. They are not your data, so",
                         "they were left out. A row is left out only when every",
                         "cell is exactly as the submission template gives it; a row with",
                         "any change stays in your data. The change is logged in",
                         "the Transformations sheet of the review workbook."),
    suggestion  = paste("Nothing needs fixing. If one of these rows really is",
                         "part of your data, tell the MDB team.")
  ),

  TS_TIME_NOT_DISTINCT = list(
    severity    = "CRITICAL/MAJOR",
    source      = "cadence_probe",
    description = paste("A sensor recorded more than one measurement on the same",
                         "day, but those measurements cannot be placed in order within",
                         "that day because the time of day is missing, always shown",
                         "as 00:00, or unreadable. The measurements then collide on",
                         "one moment. It is Critical when it affects more than 1% of",
                         "the dataset's measurements, or more than 5% of one sensor's",
                         "measurements, and Major below that."),
    suggestion  = paste("Add the real time of day to these rows so each measurement",
                         "has its own timestamp.")
  ),

  TS_INTERVAL_TOO_LONG = list(
    severity    = "MINOR",
    source      = "cadence_probe",
    description = paste("A sensor records measurements less often than every 4",
                         "hours, based on its typical gap between measurements. The",
                         "submission template suggests a maximum of 4 hours between",
                         "measurements, but sparser series are still accepted."),
    suggestion  = paste("This note is for information only and does not affect",
                         "acceptance. If the sampling interval looks unexpected,",
                         "double-check it against your records.")
  ),

  TS_SERIES_TOO_SHORT = list(
    severity    = "MINOR",
    source      = "cadence_probe",
    description = paste("A sensor's measurements span less than one month from the",
                         "first to the last measurement. The submission template",
                         "suggests each time series be at least one month long, but",
                         "shorter series are still accepted."),
    suggestion  = paste("This note is for information only and does not affect",
                         "acceptance. If the short duration looks unexpected,",
                         "double-check the deployment length against your records.")
  ),

  TS_CONFLICT_SENTINEL_DROPPED = list(
    severity    = "ADJUSTED",
    source      = "ts_conflict_step",
    description = paste("At some timestamps a sensor recorded both a real",
                         "temperature and a sensor-failure value (for example",
                         "-9999). The failure value was replaced by NA so the",
                         "real measurement stands. Because the removed value was a",
                         "known failure marker, no real measurement was lost.",
                         "The change is logged in the Transformations sheet of the review workbook."),
    suggestion  = paste("You can confirm the values replaced by NA were failure",
                         "markers by checking the Transformations sheet of the review workbook.")
  ),

  TS_CONFLICT_NA_COLLAPSED = list(
    severity    = "ADJUSTED",
    source      = "ts_conflict_step",
    description = paste("At a small number of timestamps a sensor recorded",
                         "two different, plausible temperatures, with no way",
                         "to tell which is correct. Because a single value is",
                         "needed per sensor and timestamp, both were replaced",
                         "by NA so the dataset can still be used. The change",
                         "is logged in the Transformations sheet of the review workbook."),
    suggestion  = paste("If you can tell which measurement is correct, for example from",
                         "the original logger files, correct the value in your file",
                         "and upload it again. Otherwise no action is needed.")
  ),

  TIMEZONE_CROSS_REFERENCE_UNVERIFIABLE = list(
    severity    = "MAJOR",
    source      = "canonicalise_special",
    description = paste("The TIMEZONE value pairs a time-zone abbreviation",
                         "with a UTC offset in brackets (for example 'CEST",
                         "(UTC+2)'), but we could not check one against the",
                         "other: either the abbreviation is not in our list of",
                         "known time-zone abbreviations, or the bracketed part",
                         "could not be read as a UTC offset. The value was",
                         "left as it is, since it cannot be checked."),
    suggestion  = paste("Rewrite the cell to a single standard value:",
                         "just the abbreviation ('EST') or just the",
                         "offset ('UTC-5'), not both.")
  )
)

#' Join severity-specific texts into one description, labelling each text with
#' the severities it is for (e.g., "Critical: ... Major and Minor: ..."). The
#' result is on one line, so a CSV or a spreadsheet cell shows it whole.
#' Severities that share a text share a label, and a single text is returned
#' without a label.
#' @param by Named character vector, tier -> text (severity_descriptions).
#' @keywords internal
#' @noRd
.glossary_labelled <- function(by) {
  by <- by[!is.na(by) & nzchar(by)]
  if (!length(by)) return("")
  texts <- unique(unname(by))
  if (length(texts) == 1L) return(texts)
  word <- function(s) paste0(substr(s, 1L, 1L), tolower(substring(s, 2L)))
  parts <- vapply(texts, function(t) {
    sev <- word(names(by)[by == t])
    lab <- if (length(sev) == 1L) sev
           else paste(paste(sev[-length(sev)], collapse = ", "), "and", sev[length(sev)])
    sprintf("%s: %s", lab, t)
  }, character(1), USE.NAMES = FALSE)
  paste(parts, collapse = " ")
}

#' Group severity-specific texts by text: one entry per distinct text, named by
#' the severities that share it, written as in the glossary's severity column
#' (e.g., "CRITICAL", "MAJOR/MINOR"), in the order the severities are given.
#' @param by Named character vector, tier -> text (severity_descriptions).
#' @keywords internal
#' @noRd
.glossary_severity_groups <- function(by) {
  by <- by[!is.na(by) & nzchar(by)]
  texts <- unique(unname(by))
  stats::setNames(texts, vapply(texts, function(t) paste(names(by)[by == t], collapse = "/"),
                                character(1), USE.NAMES = FALSE))
}

# An entry given per severity also has a `description`, made of its texts with
# their severity labels. No table shows it: the glossary tables give such an
# entry one row per text, with the severity column naming the severities
# (flag_glossary_df), and mdb_explain_flag() prints each text under its
# severities, so each text reads as its own. It is kept for a caller that has no
# severity to go by.
.FLAG_GLOSSARY <- lapply(.FLAG_GLOSSARY, function(g) {
  if (length(g[["severity_descriptions"]]) && is.null(g[["description"]]))
    g$description <- .glossary_labelled(g$severity_descriptions)
  # How to fix given per severity, the same way.
  if (length(g[["severity_suggestions"]]) && is.null(g[["suggestion"]]))
    g$suggestion <- .glossary_labelled(g$severity_suggestions)
  g
})

#' The general description of a flag for a finding of the given severity or
#' severities. Only an entry with severity_descriptions depends on the severity:
#' it gets the text for that severity, labelled only when several severities
#' with different texts are asked for. Every other entry, and a call without a
#' severity, gets the entry's own description. Returns NULL for a code with no
#' entry.
#' @param code One flag code.
#' @param severity The finding's severity in any case ("Major", "MAJOR"), or
#'   several; NULL for none.
#' @keywords internal
#' @noRd
.glossary_description <- function(code, severity = NULL) {
  g <- if (is.character(code) && length(code) == 1L && !is.na(code) && nzchar(code))
    .FLAG_GLOSSARY[[code]] else NULL
  if (is.null(g)) return(NULL)
  by <- g$severity_descriptions
  if (!length(by) || !length(severity)) return(g$description)
  sev <- intersect(names(by), toupper(trimws(as.character(severity))))
  if (!length(sev)) return(g$description)
  .glossary_labelled(by[sev])
}

#' The How to fix of a flag for a finding of the given severity or severities,
#' chosen in the same way as .glossary_description chooses the description. Only
#' an entry with severity_suggestions (SCHEMA_EMPTY_COLUMN and
#' TS_DUPLICATE_SERIES) depends on the severity. Every other entry, and a call
#' without a severity, gets the entry's own suggestion. Returns NULL for a code
#' with no entry.
#' @param code One flag code.
#' @param severity The finding's severity in any case, or several; NULL for none.
#' @keywords internal
#' @noRd
.glossary_suggestion <- function(code, severity = NULL) {
  g <- if (is.character(code) && length(code) == 1L && !is.na(code) && nzchar(code))
    .FLAG_GLOSSARY[[code]] else NULL
  if (is.null(g)) return(NULL)
  by <- g$severity_suggestions
  if (!length(by) || !length(severity)) return(g$suggestion)
  sev <- intersect(names(by), toupper(trimws(as.character(severity))))
  if (!length(sev)) return(g$suggestion)
  .glossary_labelled(by[sev])
}

#' The codes whose glossary entry gives its general line or its How to fix per
#' severity (severity_descriptions, severity_suggestions), so their glossary
#' rows carry their own severity.
#' @keywords internal
#' @noRd
.glossary_per_severity_codes <- function()
  names(Filter(function(g) length(g[["severity_descriptions"]]) > 0L ||
                             length(g[["severity_suggestions"]]) > 0L, .FLAG_GLOSSARY))

#' The glossary rows of an entry given per severity: one row per distinct pair
#' of description and How to fix, whose severity names the severities sharing
#' that pair (e.g., "CRITICAL", "MAJOR/MINOR"), in the order the severities are
#' given. A severity that has only one of the two takes the entry's own text for
#' the other.
#' @param g One .FLAG_GLOSSARY entry.
#' @return data.frame(severity, description, suggestion).
#' @keywords internal
#' @noRd
.glossary_severity_rows <- function(g) {
  pick <- function(by, tier, plain) {
    v <- if (tier %in% names(by)) unname(by[[tier]]) else NA_character_
    if (is.na(v) || !nzchar(v)) plain %||% "" else v
  }
  tiers <- unique(c(names(g$severity_descriptions), names(g$severity_suggestions)))
  desc <- vapply(tiers, function(t) pick(g$severity_descriptions, t, g$description),
                 character(1), USE.NAMES = FALSE)
  sugg <- vapply(tiers, function(t) pick(g$severity_suggestions, t, g$suggestion),
                 character(1), USE.NAMES = FALSE)
  key <- paste(desc, sugg, sep = "\u001f")
  first <- !duplicated(key)
  data.frame(
    severity    = vapply(key[first], function(k) paste(tiers[key == k], collapse = "/"),
                         character(1), USE.NAMES = FALSE),
    description = desc[first],
    suggestion  = sugg[first],
    stringsAsFactors = FALSE)
}

#' Restrict a dataset's glossary rows to the severities that its findings have
#' (the Glossary tab of the review workbook), so that a Major empty column is
#' not described as a Critical one. An entry given per severity has one row per
#' text (see flag_glossary_df). Only the rows of the severities that occurred
#' are kept, and each row's severity names just those (e.g., "CRITICAL",
#' "MAJOR", "MAJOR/MINOR"). So an empty column found both Critical and Major in
#' one file gets both texts, each on its own row. Rows of other entries, and of
#' an entry that has no finding in the dataset, stay as they are.
#' @param df A flag_glossary_df() frame.
#' @param codes,severities The fired findings' codes and severities, in pairs.
#' @keywords internal
#' @noRd
.glossary_descriptions_fired <- function(df, codes, severities) {
  if (is.null(df) || !is.data.frame(df) || !nrow(df) || !length(codes)) return(df)
  keep <- rep(TRUE, nrow(df))
  per_sev <- .glossary_per_severity_codes()
  for (i in seq_len(nrow(df))) {
    code <- df$flag_code[i]
    # Its How to fix given per severity counts too: the row carries both.
    if (!(code %in% per_sev)) next
    fired <- unique(toupper(trimws(as.character(severities[codes %in% code]))))
    if (!length(fired)) next
    tiers <- strsplit(df$severity[i], "/", fixed = TRUE)[[1]]
    hit <- intersect(tiers, fired)
    keep[i] <- length(hit) > 0L
    if (keep[i]) df$severity[i] <- paste(hit, collapse = "/")
  }
  df <- df[keep, , drop = FALSE]
  rownames(df) <- NULL
  df
}

# Optional worked example for a flag code, shown under "How to fix" as a concrete
# before/after. Populated for the flags where a short, accurate example is clearly
# correct; any code not listed here simply shows no example. Extend this map over
# time - accurate examples need per-validator knowledge, so they are added
# deliberately rather than auto-generated. Kept in the same plain, jargon-free
# voice as the descriptions (no degree symbol: temperatures are written "20 C").
.FLAG_EXAMPLES <- c(
  # ---- TIMESERIES ----
  TS_DATE_USABILITY =
    "A cell showing 15/03/2020 (Excel read it as a date) should be entered as YEAR 2020, MONTH 3, DAY 15 in plain number columns.",
  TS_YEAR_UNUSUAL =
    "A dataset running 2018-2021 with one row dated 2080, most likely a typo for 2020.",
  TS_TIME_MISSING =
    "Two measurements both dated 15/03/2020 with no time cannot be told apart; 08:00 and 14:00 separate them.",
  TS_TIME_UNPARSEABLE =
    "A TIME cell reading '8h30' or '25:00' cannot be read as a time of day; write it as 08:30 or 08:30:00.",
  TS_VALUE_CONFLICT =
    "The same sensor logs 12.4 and 19.8 both at 2020-03-15 08:00; only one value can be correct for one sensor at one moment.",
  # The two examples use different names, so that a reader does not take their
  # own pair for one that has a second problem.
  TS_DUPLICATE_SERIES =
    "Site3_T1 and Site4_T1 have the same value at all 20,904 times they both have a measurement; one of the two is most likely a copy.",
  TS_DUPLICATE_TIMEFRAME =
    "Plot2_T1 and Plot7_T1 have the same value at 480 consecutive times, but different values at their other shared times; part of one of the two may be a copy.",
  TS_DUPLICATE_TIMEFRAME_NOT_RUN =
    "A file with several hundred sensors has 41,250 pairs that look alike; the check compares the 30,000 that look most alike and says how many it left out.",
  CHECK_NOT_RUN =
    "The licence check stops with an error, so the licence has not been checked, and the submission is blocked until the check has run.",
  TS_REGIME_CHANGE_AMPLITUDE =
    "A sensor's daily temperature swing suddenly shrinks to about a fifth of its earlier size and stays there, for example once snow buries it.",
  TS_VALUE_OUT_OF_RANGE =
    "A humidity sensor giving 400 when relative humidity only runs from 0 to 100; the values are probably in another unit, or the logger recorded a failure.",
  TEMP_RANGE_UNUSUAL =
    "A value of 122 from an air-temperature sensor is likely 122 F (about 50 C) entered as Celsius, or a stray extra digit.",
  TEMP_FAILURE_SENTINEL =
    "Rows showing -9999 are the logger's 'measurement failed' code, not a real temperature; those cells can be blanked.",
  TEMP_FLATLINE_SUSPECTED =
    "An air sensor stuck at exactly 21.0 for three days straight, while nearby sensors keep varying, suggests it stopped responding.",
  TEMP_SPIKE_SUSPECTED =
    "A jump from 4 C to 41 C between two consecutive measurements is worth a look.",

  # ---- METADATA: microclimate / sensor geometry ----
  MC_TEMP_HEIGHT_MISMATCH =
    "MICROCLIMATE_MEASUREMENT says 'Soil temperature' but SENSOR_HEIGHT is +15; a soil sensor needs a negative height (below the surface).",
  MC_HEIGHT_DOMAIN_MISMATCH =
    "A SOIL_MOISTURE row with SENSOR_HEIGHT +10; soil moisture is measured below the surface, so the height should be negative.",
  MC_HEIGHT_MISSING =
    "A temperature row with SENSOR_HEIGHT left blank; enter the height in cm (for example -5 for a buried sensor).",
  MC_UNIT_MEASUREMENT_MISMATCH =
    "A RELATIVE_HUMIDITY row with UNIT set to CELSIUS; humidity is reported in %, so either the unit or the measurement type is wrong.",
  MC_UNIT_MISSING =
    "Twelve soil-moisture sensors give UNIT as Count and four leave it empty; the four cannot be published until their unit is known.",
  SENSOR_SHIELDING_MISSING =
    "An air-temperature sensor at SENSOR_HEIGHT +200 with SENSOR_SHIELDING blank; fill in Yes or No.",
  SENSOR_SHIELDING_TYPE_MISSING =
    "An iButton with SENSOR_SHIELDING 'Yes' and SENSOR_SHIELDING_TYPE 'NA'.",
  SENSOR_SHIELDING_TYPE_UNEXPECTED =
    "A temperature sensor with SENSOR_SHIELDING 'No' and SENSOR_SHIELDING_TYPE 'Yes'.",
  SENSOR_SHIELDING_TYPE_INVALID_VALUE =
    "A SENSOR_SHIELDING_TYPE of 'White plastic'.",
  SENSOR_SHIELDING_TYPE_ADJUSTED =
    "A SENSOR_SHIELDING_TYPE of 'No' on a sensor without a shield becomes NA in your submission package.",
  LICENCE_NOT_ACCEPTED =
    "A LICENCE of 'CC-BY-NC' rules out commercial use, which neither open licence allows; the nearest of the three is C.",
  SENSOR_LENGTH_MISSING =
    "A soil-moisture sensor row with SENSOR_LENGTH left blank.",
  SENSOR_LENGTH_INVALID_VALUE =
    "SENSOR_LENGTH entered as 0 or -14; a length must be a positive number of centimetres.",
  SENSOR_LENGTH_UNEXPECTED =
    "A single-point thermistor row with SENSOR_LENGTH 14 filled in; clear it, or correct the logger type if the sensor really spans a length.",
  SENSOR_LENGTH_OUT_OF_RANGE =
    "SENSOR_LENGTH entered as 140 for a sensor that is 14 cm long, which looks like millimetres entered as centimetres.",
  SENSOR_LENGTH_UNDETERMINED =
    "A sensor with MICROCLIMATE_MEASUREMENT 'Soil VWC' and SENSOR_LENGTH 'NA'.",
  ELEVATION_IMPLAUSIBLE_FOR_COUNTRY =
    "A dataset with COUNTRY_CODE 'DE' lists sites at 6644, 7268 and 8049 m; Germany's highest point is 2962 m. Every elevation in that file had been divided by 100.",
  ELEVATION_SCALE_SUSPECTED =
    "In the same German dataset 142 of 144 elevations are impossible, and dividing all of them by 100 makes every one sensible. That also implicates 722 and 1392, which look like ordinary German elevations until you notice the pattern.",
  LOGGER_TYPE_CANONICALISED =
    "Drag-filling 'TMS4' down a column produced TMS5, TMS6, TMS7; all were reset to the standard 'TMS4'.",
  SENSOR_HEIGHT_SUSPICIOUS_UNIT =
    "SENSOR_HEIGHT 2000 looks like 2000 mm (200 cm); if so, divide by 10.",
  SOIL_MOISTURE_UNIT_SUSPICIOUS =
    "UNIT says '%' but the recorded values run 800-3000, which look like raw logger counts.",

  # ---- METADATA: habitat ----
  HABITAT_SUB_TYPE_MISSING =
    "HABITAT_TYPE 1 (Forest) with HABITAT_SUB_TYPE blank; forests have sub-types, so one is required.",
  HABITAT_SUB_TYPE_UNEXPECTED =
    "HABITAT_TYPE 6 (Rocky Areas) with HABITAT_SUB_TYPE 3 filled in; type 6 has no sub-types, so clear it.",
  HABITAT_SUB_TYPE_MISMATCH =
    "HABITAT_TYPE 2 (Savanna) accepts sub-types 1-2 only; HABITAT_SUB_TYPE 15 is out of range for that type.",
  HABITAT_PAIR_INCOMPLETE =
    "HABITAT_TYPE 1 filled in but HABITAT_SUB_TYPE left blank on the same row (or the other way around).",

  # ---- SCHEMA (per-cell / per-column) ----
  SCHEMA_LEVELS_VIOLATION =
    "A SENSOR_SHIELDING cell reading 'Y' should be the standard option 'YES'.",
  SCHEMA_RANGE_VIOLATION =
    "A MONTH entered as 13 when the column only allows 1-12.",
  SCHEMA_NA_REQUIRED =
    "A required COUNTRY_CODE cell left blank; required columns have to be filled in before submission.",
  SCHEMA_TYPE_MISMATCH =
    "A cell expected to hold a plain value contains extra text, such as 'approx. 5'.",
  SCHEMA_NUMERIC_INVALID =
    "A numeric cell containing '5 cm' or '~5'; enter just the number 5.",
  SCHEMA_EMAIL_INVALID =
    "jane.doe[at]example.org should be written jane.doe@example.org.",
  SCHEMA_ORCID_INVALID =
    "An ORCID with a digit missing, such as 0000-0002-1825-009; please check it on orcid.org.",
  SCHEMA_ORCID_ADJUSTED =
    "An ORCID written as 0000 0002 1825 0097 becomes 0000-0002-1825-0097 in your submission package.",
  SCHEMA_DOI_INVALID =
    "A DOI entered as 'doi:10.1234/abc' or as a publisher's web page; enter 10.1234/abc.",
  SCHEMA_EMPTY_COLUMN =
    "The Sensor_shielding_type column has its header, but every row beneath it is blank.",
  SCHEMA_DISAMBIG_COLNAME =
    "Two columns both headed 'Latitude', or a data column whose header cell is blank.",
  SCHEMA_MISSING_COLUMN =
    "The Metadata sheet has 'Latitude_DD' instead of the expected 'LATITUDE', so LATITUDE reads as missing.",
  SCHEMA_HEADERLESS_SHEET =
    "Row 1 holds the first data record instead of column names, so 'L1', '50', '4' are read as the headers.",
  SCHEMA_ALIAS_ADJUSTED =
    "A MICROCLIMATE_MEASUREMENT of 'Incident radiation' becomes SOLAR_RADIATION in your submission package.",

  # ---- CROSS-REFERENCE ----
  CROSSREF_MISSING_RDI_COLUMN =
    "The Metadata sheet has no Raw_data_identifier column at all, so its rows cannot be linked to the Timeseries.",
  CROSSREF_NO_TIMESERIES =
    "Your file has Metadata and People sheets but no 'Raw time series data' sheet.",
  CROSSREF_RDI_NOT_IN_METADATA =
    "The Timeseries uses Raw_data_identifier 'L7', but there is no L7 row in Metadata.",
  CROSSREF_RDI_NOT_IN_TIMESERIES =
    "Metadata describes sensor 'L7', but no Timeseries row ever uses L7.",
  CROSSREF_RDI_MULTISENSOR_UNRESOLVED =
    "One Raw_data_identifier 'L1' covers both temperature and humidity, but the value columns do not line up with the sensors listed in Metadata.",
  CROSSREF_DUPLICATE_KEY =
    "Two Metadata rows both have Raw_data_identifier 'L1' with Sensor_code 'T1'.",
  CROSSREF_NO_CONTACTABLE_EMAIL =
    "Every People row has a blank or invalid EMAIL, so there is no way to reach the contributors.",
  CROSSREF_MISSING_SHEET =
    "Your file has a Timeseries sheet but no People sheet.",
  CROSSREF_DUPLICATE_META_ID =
    "Two Metadata rows both use META_ID 3.",
  CROSSREF_PEOPLE_META_ID_INVALID =
    "A People meta_id cell holds '2021-05-01' or a logger name instead of Metadata row numbers like '1-6'.",
  CROSSREF_PEOPLE_LINKAGE_INCOMPLETE =
    "People rows reference Metadata rows 1-3, but the Metadata has 6 rows, so rows 4-6 have no owner.",
  CROSSREF_SURVEY_ID_DATA_NOT_IN_META =
    "Vegetation data references SURVEY_ID 'S5', but Vegetation metadata lists only S1-S4.",
  CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META =
    "A People row is tagged SURVEY_ID 'S5', but Vegetation metadata lists only S1-S4.",
  CROSSREF_DUPLICATE_SURVEY_ID =
    "Two Vegetation metadata rows both use SURVEY_ID 'S2'.",
  UNPROCESSABLE_SHEETS =
    "A 'PEATLAND METADATA' sheet is included; it is outside the current submission template, so its contents are not carried through.",
  CROSSREF_SPECIES_DATA_DECLARED_MISSING =
    "Metadata answers YES to SPECIES_TRAIT, but the Species details sheet has only its header row and no records beneath it.",

  # ---- DATES ----
  DATE_ORDER_INVALID =
    "A deployment with START_DATE in 2021 but END_DATE in 2020; the end cannot come before the start.",
  METADATA_DATE_RECOVERED =
    "A START_DATE cell showing 01/06/2021 (an Excel date) was split back into YEAR 2021, MONTH 6, DAY 1.",
  METADATA_DATE_BACKFILLED =
    "END_DATE was empty, so it was filled from the sensor's last recorded measurement.",
  METADATA_DATE_TS_MISMATCH =
    "START_DATE says 2019, but the sensor's first measurement is in 2021; one of the two is likely a typo.",

  # ---- GEOLOCATION ----
  GEO_RANGE_VIOLATION =
    "A LATITUDE of 99.81 cannot exist (the maximum is 90); a common cause is a comma used as the decimal separator, or extra digits pasted in.",
  GEO_LATLON_SWAP =
    "LATITUDE 18.9 with LONGITUDE 69.7 for a site in northern Norway are swapped; the latitude should be 69.7 and the longitude 18.9.",
  GEO_COUNTRY_MISMATCH =
    "COUNTRY_CODE 'NO' (Norway) but the coordinates fall inside Sweden; fix whichever of the two is wrong.",
  GEO_SPATIAL_OUTLIER =
    "Nine sites cluster in the Alps and one sits out in the Atlantic Ocean; the tenth is likely a coordinate typo.",
  GEO_DECIMAL_ADJUSTED =
    "A LATITUDE of 604.5 was read as a misplaced decimal and recovered to 60.45, which falls inside the declared country.",
  GEO_LONGITUDE_ADJUSTED =
    "A LONGITUDE of -212.7 wraps to 147.3, the same meridian, and matches the declared country.",
  GEO_SWAP_ADJUSTED =
    "After you confirmed, LATITUDE 18.9 and LONGITUDE 69.7 were swapped to 69.7 and 18.9 so the site sits in northern Norway.",
  GEO_CRS_ADJUSTED =
    "The declared EPSG named a projected metre-based system, but the values were degrees, so the EPSG was set to 4326 (WGS84).",
  GEO_COUNTRY_CODE_ADJUSTED =
    "A COUNTRY_CODE of 'ARG' becomes 'AR' in your submission package.",
  GEO_CRS_MISMATCH =
    "EPSG 32633 (a metre-based UTM grid) was declared, but LATITUDE/LONGITUDE read 60.4 / 8.7 decimal degrees; the EPSG should be 4326.",

  # ---- TIMEZONE / LINKAGE / DUPLICATES ----
  TIMEZONE_CROSS_REFERENCE_INCONSISTENT =
    "A TIMEZONE of 'GMT (UTC-5)' disagrees with itself; GMT is UTC+0, so write either 'EST' or 'UTC-5', not both.",
  TIMEZONE_CROSS_REFERENCE_UNVERIFIABLE =
    "A TIMEZONE of 'XYZ (UTC+3)' uses an abbreviation that cannot be checked; write just 'UTC+3'.",
  PEOPLE_LINKAGE_AUTOFILLED =
    "The People meta_id column was entirely blank, so it was set to '1-6' (all six Metadata rows) for every author.",
  PEOPLE_LINKAGE_RECOVERED =
    "The People meta_id column held values that were not Metadata row numbers, so the linkage was reconstructed from the data.",
  TS_DUPLICATE_ROW_COLLAPSED =
    "The same measurement row (same date, time and value) appears twice; the extra copy was removed.",
  TS_EMPTY_ROWS_REMOVED =
    "The Raw_data_identifier column is filled down to row 1,048,575 but the measurements stop at row 58,000, so about a million rows hold only a sensor name; they were left out.",
  TS_HEADERLESS_TEXT_COLUMNS_REMOVED =
    "Three columns without a header on the Raw data sheet held 7 short notes far down the sheet; we left them out.",
  TEMPLATE_EXAMPLE_ROWS_REMOVED =
    "The Vegetation data sheet still holds the submission template's Plot3 rows for Achillea millefolium and Trifolium repens, unchanged; they were left out.",
  TS_TIME_NOT_DISTINCT =
    "Four measurements all dated 2020-03-15 with TIME blank or 00:00 collapse onto one moment; add the real time of day.",
  TS_INTERVAL_TOO_LONG =
    "A sensor recording once a day, where the submission template suggests at most every 4 hours; still accepted.",
  TS_SERIES_TOO_SHORT =
    "A sensor with only two weeks of data, where the submission template suggests at least a month; still accepted.",
  TS_CONFLICT_SENTINEL_DROPPED =
    "At 2020-03-15 08:00 a sensor logged both 12.4 and -9999; the -9999 failure marker was replaced by NA, keeping 12.4.",
  TS_CONFLICT_NA_COLLAPSED =
    "At one timestamp a sensor logged both 12.4 and 13.1 with no way to choose; both were replaced by NA."
)

# Examples that are for one severity only. The Major TS_DUPLICATE_SERIES lists
# pairs that the submitter confirmed are not copies, so the copy example above
# would repeat the suspicion there. The app's card at that severity shows no
# example (.APP_CARD_OWN_TEXT_ONLY). The row for that severity has an example of
# its own.
.FLAG_EXAMPLE_BY_SEVERITY <- list(
  TS_DUPLICATE_SERIES = c(
    MAJOR = paste("Site3_T1 and Site4_T1 have the same value at all 20,904 times they both have a",
                  "measurement; the submitter answered that both sensors really recorded these",
                  "values.")))

#' The example for a glossary row of the given severity, or "" for a code with
#' no example. A row whose every severity has an example of its own
#' (.FLAG_EXAMPLE_BY_SEVERITY) shows that one. Any other row, and a call without
#' a severity, shows the code's general example.
#' @param code One flag code.
#' @param severity The row's severity ("MAJOR", "CRITICAL/MAJOR"), or NULL.
#' @keywords internal
#' @noRd
.glossary_example <- function(code, severity = NULL) {
  if (!is.character(code) || length(code) != 1L || is.na(code) ||
      !(code %in% names(.FLAG_EXAMPLES))) return("")
  tiers <- if (length(severity) && !is.na(severity[1L]))
    strsplit(toupper(trimws(as.character(severity[1L]))), "/", fixed = TRUE)[[1L]] else character(0)
  by <- .FLAG_EXAMPLE_BY_SEVERITY[[code]]
  if (length(tiers) && length(by) && all(tiers %in% names(by))) return(unname(by[[tiers[1L]]]))
  .FLAG_EXAMPLES[[code]]
}

# =============================================================================
# PER-COLUMN ADVICE
# =============================================================================
# What to do about a rejected value in a particular column, where the generic
# advice is not enough.
#
# A levels violation otherwise gives the same advice everywhere: "replace the
# value with one from the standard list". That is fine when the submitter typed
# a wrong spelling. It does not help when they answered a different question
# from the one the column asks, which is the case for both entries below.
#
#   * Some submitters answered "do you have species data" with a promise,
#     such as "not yet" or "will be provided later". The spellings we know
#     of are now read as Yes (see .PRE_VALIDATION_REWRITES), but they are
#     listed one by one and always will be, so the next submitter who invents
#     a new phrasing is still stopped. Telling the submitter the convention
#     turns that stop into a one-time lesson instead of a guess, and it is the
#     only approach that scales: a pattern wide enough to catch an unseen
#     phrasing is also wide enough to read "not applicable" as Yes.
#
#   * One submitter answered the same columns with species names (e.g.,
#     Eucalyptus radiata). That file had no Vegetation data sheet, so the
#     availability column was the only place left to record the canopy. That
#     is not a wrong spelling but data in the wrong place, and the standard
#     list cannot help with it.
#
# The advice is keyed by column and is appended to the suggestion wherever one
# is shown: the flag's own suggestion (which reaches the PDF report and the
# review workbook) and the glossary entry (which the app's Findings tab shows).
# Both use this one text, so they cannot drift apart.
.COLUMN_VALUE_ADVICE <- c(
  SPECIES_COMPOSITION = paste(
    "Answer Yes or No. Yes means the data exists, even if you have not sent it",
    "yet. To record WHICH species are present, use the Vegetation data sheet",
    "rather than this column."),
  SPECIES_TRAIT = paste(
    "Answer Yes or No. Yes means the data exists, even if you have not sent it",
    "yet. To record the measured traits themselves, use the Species details",
    "sheet rather than this column.")
)

#' The extra sentence for a column, or "" when it has none.
#' @keywords internal
#' @noRd
.column_value_advice <- function(column) {
  if (is.null(column) || !length(column)) return("")
  key <- toupper(trimws(as.character(column)[1]))
  if (is.na(key) || !nzchar(key)) return("")
  # Indexing a named vector by a name it does not have returns NA, not NULL, so
  # `%||%` does not catch it - and nzchar(NA) is TRUE, so an unguarded NA gets
  # pasted onto the end of every other column's advice as the word "NA".
  hit <- unname(.COLUMN_VALUE_ADVICE[key])
  if (length(hit) != 1L || is.na(hit)) "" else hit
}

#' Add a column's extra advice to a flag's suggestion. For
#' SCHEMA_LEVELS_VIOLATION the extra goes before the closing sentence "If your
#' value is something the list does not have yet, please get in touch with the
#' MDB team so it can be added." (.LEVELS_GET_IN_TOUCH), so that sentence stays
#' last, as the How to fix ends with it. Any other suggestion gets the extra at
#' its end.
#' @keywords internal
#' @noRd
.with_column_advice <- function(suggestion, extra) {
  extra <- as.character(extra)[1]
  if (is.na(extra) || !nzchar(extra)) return(suggestion)
  suggestion <- as.character(suggestion)
  tail <- .LEVELS_GET_IN_TOUCH
  closing <- !is.na(suggestion) & endsWith(suggestion, tail)
  out <- trimws(paste(suggestion, extra))
  out[closing] <- paste(trimws(substr(suggestion[closing], 1L,
                                      nchar(suggestion[closing]) - nchar(tail))), extra, tail)
  out[is.na(suggestion)] <- extra
  out
}

# Where each flag appears in the submission (sheet and column), in plain terms
# for submitters and collaborators. This is a separate lookup, parallel to
# `.FLAG_EXAMPLES`, so the definitions in `.FLAG_GLOSSARY` stay untouched. Every
# code should have an entry (a test checks this); a code without one gets an
# empty "Where it appears" cell instead of an error. Some flags are per cell and
# appear in whichever sheet and column the value sits in. Their entries say so
# and point to the flagged cell in the review workbook. The wording has no
# degree symbol and no dashes used as punctuation, to match the curator-facing
# text.
.FLAG_LOCATIONS <- c(
  # ---- TIMESERIES ----
  TS_DATE_USABILITY           = "Timeseries sheet: YEAR, MONTH and DAY columns",
  TS_YEAR_UNUSUAL             = "Timeseries sheet: YEAR column",
  TS_TIME_MISSING             = "Timeseries sheet: TIME column (missing)",
  TS_TIME_UNPARSEABLE         = "Timeseries sheet: TIME column",
  TS_VALUE_CONFLICT           = "Timeseries sheet: the measurement value columns, per Raw_data_identifier",
  # Both findings use the same words for where the review workbook marks the
  # pair and lists it (the tab is "Identical measurements"), including the
  # phrase "or of two columns of one".
  TS_DUPLICATE_SERIES         = paste("Timeseries sheet: the measurements of two Raw_data_identifiers,",
                                      "or of two columns of one; the review workbook marks their rows",
                                      "on the Metadata tab and lists them on the Identical",
                                      "measurements tab"),
  TS_DUPLICATE_TIMEFRAME      = paste("Timeseries sheet: the measurements of two Raw_data_identifiers,",
                                      "or of two columns of one; the review workbook marks their rows",
                                      "on the Metadata tab and lists them on the Identical",
                                      "measurements tab"),
  TS_DUPLICATE_TIMEFRAME_NOT_RUN = "Timeseries sheet: the measurements of all Raw_data_identifiers",
  CHECK_NOT_RUN               = "The finding says which check stopped.",
  TS_REGIME_CHANGE_AMPLITUDE  = "Timeseries sheet: a sensor's temperature value column",
  TS_VALUE_OUT_OF_RANGE       = "Timeseries sheet: a value column, checked against the sensor's declared measurement and unit",
  TEMP_RANGE_UNUSUAL          = "Timeseries sheet: a temperature value column",
  TEMP_FAILURE_SENTINEL       = "Timeseries sheet: a temperature value column",
  TEMP_FLATLINE_SUSPECTED     = "Timeseries sheet: a temperature value column (above-ground air sensors)",
  TEMP_SPIKE_SUSPECTED        = "Timeseries sheet: a temperature value column",
  TS_DUPLICATE_ROW_COLLAPSED  = "Timeseries sheet: whole rows",
  TS_EMPTY_ROWS_REMOVED       = "Timeseries sheet: whole rows with a Raw_data_identifier but no date and no measurement",
  TS_HEADERLESS_TEXT_COLUMNS_REMOVED = "Time series sheet: a column without a header",
  TEMPLATE_EXAMPLE_ROWS_REMOVED = "Any sheet: whole rows that are the submission template's own examples",
  TS_TIME_NOT_DISTINCT        = "Timeseries sheet: TIME column (within a single day)",
  TS_INTERVAL_TOO_LONG        = "Timeseries sheet: the recording cadence of a sensor",
  TS_SERIES_TOO_SHORT         = "Timeseries sheet: the recorded date span of a sensor",
  TS_CONFLICT_SENTINEL_DROPPED = "Timeseries sheet: a temperature value column",
  TS_CONFLICT_NA_COLLAPSED    = "Timeseries sheet: a temperature value column",

  # ---- METADATA: microclimate / sensor geometry ----
  MC_TEMP_HEIGHT_MISMATCH     = "Metadata sheet: MICROCLIMATE_MEASUREMENT and SENSOR_HEIGHT",
  MC_HEIGHT_DOMAIN_MISMATCH   = "Metadata sheet: MICROCLIMATE_MEASUREMENT and SENSOR_HEIGHT",
  MC_HEIGHT_MISSING           = "Metadata sheet: SENSOR_HEIGHT",
  MC_UNIT_MEASUREMENT_MISMATCH = "Metadata sheet: UNIT and MICROCLIMATE_MEASUREMENT",
  MC_UNIT_MISSING             = "Metadata sheet: UNIT, on the rows that leave it empty",
  SENSOR_SHIELDING_MISSING    = "Metadata sheet: SENSOR_SHIELDING (above-ground temperature and humidity sensors)",
  SENSOR_SHIELDING_TYPE_MISSING = "Metadata sheet: SENSOR_SHIELDING_TYPE (sensors with a radiation shield)",
  SENSOR_SHIELDING_TYPE_UNEXPECTED = "Metadata sheet: SENSOR_SHIELDING and SENSOR_SHIELDING_TYPE (sensors without a radiation shield)",
  SENSOR_SHIELDING_TYPE_INVALID_VALUE = "Metadata sheet: SENSOR_SHIELDING_TYPE",
  SENSOR_SHIELDING_TYPE_ADJUSTED = "Metadata sheet: SENSOR_SHIELDING_TYPE",
  LICENCE_NOT_ACCEPTED        = "Metadata sheet: LICENCE",
  SENSOR_LENGTH_MISSING       = "Metadata sheet: SENSOR_LENGTH",
  SENSOR_LENGTH_INVALID_VALUE = "Metadata sheet: SENSOR_LENGTH",
  SENSOR_LENGTH_UNEXPECTED    = "Metadata sheet: SENSOR_LENGTH (checked against LOGGER_TYPE and MICROCLIMATE_MEASUREMENT)",
  SENSOR_LENGTH_OUT_OF_RANGE  = "Metadata sheet: SENSOR_LENGTH",
  SENSOR_LENGTH_UNDETERMINED  = "Metadata sheet: SENSOR_LENGTH (sensors whose MICROCLIMATE_MEASUREMENT we cannot read)",
  ELEVATION_IMPLAUSIBLE_FOR_COUNTRY = "Metadata sheet: ELEVATION, checked against COUNTRY_CODE",
  ELEVATION_SCALE_SUSPECTED   = "Metadata sheet: the ELEVATION column as a whole",
  LOGGER_TYPE_CANONICALISED   = "Metadata sheet: LOGGER_TYPE",
  SENSOR_HEIGHT_SUSPICIOUS_UNIT = "Metadata sheet: SENSOR_HEIGHT",
  SOIL_MOISTURE_UNIT_SUSPICIOUS = "Metadata sheet: UNIT (soil-moisture rows), checked against the Timeseries values",

  # ---- METADATA: habitat ----
  HABITAT_SUB_TYPE_MISSING    = "Metadata sheet: HABITAT_TYPE and HABITAT_SUB_TYPE",
  HABITAT_SUB_TYPE_UNEXPECTED = "Metadata sheet: HABITAT_TYPE and HABITAT_SUB_TYPE",
  HABITAT_SUB_TYPE_MISMATCH   = "Metadata sheet: HABITAT_TYPE and HABITAT_SUB_TYPE",
  HABITAT_PAIR_INCOMPLETE     = "Metadata sheet: HABITAT_TYPE and HABITAT_SUB_TYPE",

  # ---- SCHEMA (per-cell / per-column) ----
  SCHEMA_LEVELS_VIOLATION     = "Varies by column. The exact flagged cell is highlighted for you in the review workbook.",
  SCHEMA_RANGE_VIOLATION      = "Varies by column. The exact flagged cell is highlighted for you in the review workbook.",
  SCHEMA_NA_REQUIRED          = "Varies by column (a required cell left blank). The exact flagged cell is highlighted for you in the review workbook.",
  SCHEMA_TYPE_MISMATCH        = "Varies by column. The exact flagged cell is highlighted for you in the review workbook.",
  SCHEMA_NUMERIC_INVALID      = "Varies by column (a number column). The exact flagged cell is highlighted for you in the review workbook.",
  SCHEMA_EMAIL_INVALID        = "People sheet: EMAIL or SECOND_EMAIL (any email column)",
  SCHEMA_ORCID_INVALID        = "People sheet: ORCID",
  SCHEMA_ORCID_ADJUSTED       = "People sheet: ORCID",
  SCHEMA_DOI_INVALID          = "Metadata sheet: EXPERIMENT_DOI",
  SCHEMA_EMPTY_COLUMN         = "Varies by column (a whole column left empty). The column is named on the Summary tab of the review workbook.",
  SCHEMA_DISAMBIG_COLNAME     = "Any sheet: a blank or duplicated column header (row 1)",
  SCHEMA_MISSING_COLUMN       = "Varies by column (an expected column is missing). The name of the missing column is given with the finding in the review workbook.",
  SCHEMA_HEADERLESS_SHEET     = "Any sheet: the header row (row 1)",
  # This finding can appear on any sheet, in any column that the alias table
  # covers, so the sheet and column are named with the finding, as for
  # SCHEMA_EMPTY_COLUMN. The Transformations tab lists every such rewrite.
  SCHEMA_ALIAS_ADJUSTED       = "Varies by column (a value read as another word). The sheet and column are named with the finding, and the review workbook's Transformations tab lists each value as you sent it and as we read it.",

  # ---- CROSS-REFERENCE ----
  CROSSREF_MISSING_RDI_COLUMN = "Metadata sheet: Raw_data_identifier column (missing)",
  CROSSREF_NO_TIMESERIES      = "Whole file: no Timeseries sheet is present",
  CROSSREF_RDI_NOT_IN_METADATA = "Raw_data_identifier: a value in the Timeseries sheet with no matching Metadata row",
  CROSSREF_RDI_NOT_IN_TIMESERIES = "Raw_data_identifier: a value in the Metadata sheet with no matching Timeseries rows",
  CROSSREF_RDI_MULTISENSOR_UNRESOLVED = "Metadata Raw_data_identifier / Sensor_code, checked against the Timeseries value columns",
  CROSSREF_DUPLICATE_KEY      = "Metadata sheet: Raw_data_identifier and Sensor_code (as a pair)",
  CROSSREF_NO_CONTACTABLE_EMAIL = "People sheet: EMAIL and SECOND_EMAIL",
  CROSSREF_MISSING_SHEET      = "Whole file: a required sheet (Metadata or People) is missing",
  CROSSREF_DUPLICATE_META_ID  = "Metadata sheet: META_ID",
  CROSSREF_PEOPLE_META_ID_INVALID = "People sheet: meta_id",
  CROSSREF_PEOPLE_LINKAGE_INCOMPLETE = "People sheet: meta_id (checked against the Metadata rows)",
  CROSSREF_SURVEY_ID_DATA_NOT_IN_META = "Vegetation data sheet: SURVEY_ID (checked against Vegetation metadata)",
  CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META = "People sheet: SURVEY_ID (checked against Vegetation metadata)",
  CROSSREF_DUPLICATE_SURVEY_ID = "Vegetation metadata sheet: SURVEY_ID",
  UNPROCESSABLE_SHEETS        = "Whole file: extra sheets outside the submission template",
  CROSSREF_SPECIES_DATA_DECLARED_MISSING = "Metadata sheet: SPECIES_COMPOSITION and SPECIES_TRAIT (checked against the Vegetation data and Species details sheets)",

  # ---- DATES ----
  DATE_ORDER_INVALID          = "Metadata sheet: START_DATE and END_DATE columns",
  METADATA_DATE_RECOVERED     = "Metadata sheet: START_DATE and END_DATE component columns (YEAR/MONTH/DAY)",
  METADATA_DATE_BACKFILLED    = "Metadata sheet: START_DATE and END_DATE",
  METADATA_DATE_TS_MISMATCH   = "Metadata sheet: START_DATE / END_DATE, checked against the Timeseries span",

  # ---- GEOLOCATION ----
  GEO_RANGE_VIOLATION         = "Metadata sheet: LATITUDE and LONGITUDE",
  GEO_LATLON_SWAP             = "Metadata sheet: LATITUDE and LONGITUDE",
  GEO_COUNTRY_MISMATCH        = "Metadata sheet: LATITUDE / LONGITUDE, checked against COUNTRY_CODE",
  GEO_SPATIAL_OUTLIER         = "Metadata sheet: LATITUDE and LONGITUDE",
  GEO_DECIMAL_ADJUSTED        = "Metadata sheet: LATITUDE and/or LONGITUDE",
  GEO_LONGITUDE_ADJUSTED      = "Metadata sheet: LONGITUDE",
  GEO_SWAP_ADJUSTED           = "Metadata sheet: LATITUDE and LONGITUDE",
  GEO_CRS_ADJUSTED            = "Metadata sheet: EPSG (with LATITUDE / LONGITUDE)",
  GEO_COUNTRY_CODE_ADJUSTED   = "Metadata sheet: COUNTRY_CODE",
  GEO_CRS_MISMATCH            ="Metadata sheet: EPSG, checked against LATITUDE / LONGITUDE",

  # ---- TIMEZONE / LINKAGE / METADATA DUPLICATES ----
  TIMEZONE_CROSS_REFERENCE_INCONSISTENT   = "Metadata sheet: TIMEZONE",
  TIMEZONE_CROSS_REFERENCE_UNVERIFIABLE   = "Metadata sheet: TIMEZONE",
  PEOPLE_LINKAGE_AUTOFILLED   = "People sheet: META_ID or SURVEY_ID (the owner-linkage column)",
  PEOPLE_LINKAGE_RECOVERED    = "People sheet: META_ID"
)


# =============================================================================
# WRITER
# =============================================================================

#' Build a data.frame view of the glossary.
#'
#' @param flag_codes Optional character vector of flag codes to include.
#'                   When NULL (default), returns every entry in
#'                   `.FLAG_GLOSSARY`. When supplied, filters to only the
#'                   listed codes - useful for the per-dataset glossary
#'                   so submitters/curators only see flags that actually
#'                   fired in their submission (no irrelevant noise).
#' @return data.frame with columns: flag_code, severity, location, kind, source,
#'                  description, suggestion. Sorted CRITICAL > MAJOR > MINOR
#'                  (worst first), then alphabetical by flag_code within each
#'                  severity. `location` is the plain "where it appears" phrase
#'                  (sheet + column) from `.FLAG_LOCATIONS`, or "" for any code
#'                  without an entry. An entry with severity_descriptions or
#'                  severity_suggestions has one row per text, its severity
#'                  the tiers it is for.
#' @noRd
flag_glossary_df <- function(flag_codes = NULL) {
  empty_df <- data.frame(
    flag_code   = character(0),
    severity    = character(0),
    location    = character(0),
    kind        = character(0),
    source      = character(0),
    description = character(0),
    suggestion  = character(0),
    stringsAsFactors = FALSE
  )
  if (length(.FLAG_GLOSSARY) == 0L) return(empty_df)

  codes <- names(.FLAG_GLOSSARY)
  if (!is.null(flag_codes)) {
    unknown <- setdiff(flag_codes, codes)
    if (length(unknown) > 0L) {
      # Surface the gap (rather than silently returning an empty df and
      # writing no _FLAGS_GLOSSARY file) so the next missing entry is
      # visible in the batch log.
      warning(sprintf(
        "flag_glossary_df: %d flag code(s) fired without glossary entries (add them to .FLAG_GLOSSARY): %s",
        length(unknown), paste(unknown, collapse = ", ")
      ))
    }
    codes <- intersect(codes, flag_codes)
    if (length(codes) == 0L) return(empty_df)
  }

  df <- data.frame(
    flag_code   = codes,
    severity    = vapply(codes, function(c) .FLAG_GLOSSARY[[c]]$severity,
                          character(1)),
    location    = vapply(codes, function(c)
                          if (c %in% names(.FLAG_LOCATIONS)) .FLAG_LOCATIONS[[c]] else "",
                          character(1)),
    kind        = flag_kind(codes),
    source      = vapply(codes, function(c) .FLAG_GLOSSARY[[c]]$source,
                          character(1)),
    description = vapply(codes, function(c) .FLAG_GLOSSARY[[c]]$description,
                          character(1)),
    suggestion  = vapply(codes, function(c) .FLAG_GLOSSARY[[c]]$suggestion,
                          character(1)),
    stringsAsFactors = FALSE
  )

  # Sort CRITICAL > MAJOR > MINOR by mapping each entry's worst-case
  # severity (via .severity_bucket - handles "CRITICAL/MAJOR" multi-tier
  # entries by picking CRITICAL) to a numeric rank. Within the same
  # severity, alphabetical by flag_code so the order is deterministic.
  buckets <- vapply(df$severity, .severity_bucket, character(1))
  ranks   <- .SEVERITY_RANK[buckets]
  ranks[is.na(ranks)] <- length(.SEVERITY_LEVELS) + 1L   # unknown sort last
  df <- df[order(ranks, df$flag_code), , drop = FALSE]

  # An entry whose description depends on the finding's severity
  # (severity_descriptions, e.g., SCHEMA_EMPTY_COLUMN) gets one row per text in
  # place of its single row. Each row's severity names the severities the text
  # is for (e.g., "CRITICAL", then "MAJOR/MINOR"), so the texts carry no label
  # inside them. The How to fix, which can also be given per severity
  # (severity_suggestions), is each row's own: one row per pair of texts
  # (.glossary_severity_rows).
  per <- which(df$flag_code %in% .glossary_per_severity_codes())
  if (length(per)) {
    parts <- lapply(seq_len(nrow(df)), function(i) {
      if (!(i %in% per)) return(df[i, , drop = FALSE])
      groups <- .glossary_severity_rows(.FLAG_GLOSSARY[[df$flag_code[i]]])
      rows <- df[rep(i, nrow(groups)), , drop = FALSE]
      rows$severity <- groups$severity
      rows$description <- groups$description
      rows$suggestion <- groups$suggestion
      rows
    })
    df <- do.call(rbind, parts)
  }
  rownames(df) <- NULL
  df
}

#' Export the validator flag glossary
#'
#' Every validator flag the pipeline can raise, with its severity, a
#' plain-language description of what it means, and a suggested fix. Handy to
#' share with data submitters so they can look up any flag they see in the app or
#' the report.
#'
#' @param file Optional output path: a `.xlsx` writes an Excel workbook (needs the
#'   \pkg{openxlsx} package), a `.csv` writes a CSV. `NULL` (the default) just
#'   returns the data frame.
#' @param comments If `TRUE`, append an empty `Comments` column for reviewers to
#'   write feedback in. Default `FALSE` (a clean reference table).
#' @return A data frame with columns `Flag code`, `Severity`, `Where it appears`
#'   (the sheet and column the flag concerns), `What it means`, `How to fix`,
#'   `Example` (a worked example where one is available, else empty), and, when
#'   `comments = TRUE`, an empty `Comments` column. One row per flag, worst
#'   severity first; a flag whose description or fix depends on the finding's
#'   severity has one row per description and fix, its `Severity` naming the
#'   tiers it is for (returned invisibly when `file` is given).
#' @examples
#' head(mdb_flag_glossary())
#' \dontrun{mdb_flag_glossary("MDB_flag_glossary.xlsx", comments = TRUE)}
#' @export
mdb_flag_glossary <- function(file = NULL, comments = FALSE) {
  g <- flag_glossary_df()
  # Each row's example. A row whose severity has an example of its own (the
  # Major TS_DUPLICATE_SERIES) gets that one (see .glossary_example).
  ex <- vapply(seq_len(nrow(g)), function(i) .glossary_example(g$flag_code[i], g$severity[i]),
               character(1))
  out <- data.frame(
    "Flag code"        = g$flag_code,
    "Severity"         = g$severity,
    "Where it appears" = g$location,
    "What it means"    = g$description,
    "How to fix"       = g$suggestion,
    "Example"          = unname(ex),
    check.names = FALSE, stringsAsFactors = FALSE)
  if (isTRUE(comments)) out[["Comments"]] <- ""
  if (is.null(file)) return(out)
  ext <- tolower(tools::file_ext(file))
  if (ext == "csv") {
    utils::write.csv(out, file, row.names = FALSE, na = "")
  } else if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("openxlsx", quietly = TRUE)) {
      stop("Writing .xlsx needs the 'openxlsx' package. Install it, or use a .csv path.",
           call. = FALSE)
    }
    .write_glossary_xlsx(out, file)
  } else {
    stop("Unsupported file type: give a .xlsx or .csv path.", call. = FALSE)
  }
  message(sprintf("Wrote %d flag(s) to %s", nrow(out), file))
  invisible(out)
}

#' Write the collaborator glossary to a styled .xlsx: a bold header, sensible
#' column widths, and a frozen header row. A `Comments` column, when requested,
#' is already present in `out`.
#' @keywords internal
#' @noRd
.write_glossary_xlsx <- function(out, file) {
  sheet <- "Flag glossary"
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, sheet)

  header_style <- openxlsx::createStyle(
    textDecoration = "bold", fgFill = "#F2F2F2",
    border = "TopBottom", borderStyle = "medium")
  openxlsx::writeData(wb, sheet, out, startRow = 1L, headerStyle = header_style)

  widths <- c("Flag code" = 26, "Severity" = 20, "Where it appears" = 46,
              "What it means" = 68, "How to fix" = 68, "Example" = 58,
              "Comments" = 40)
  w <- unname(widths[names(out)]); w[is.na(w)] <- 30
  openxlsx::setColWidths(wb, sheet, cols = seq_len(ncol(out)), widths = w)
  openxlsx::freezePane(wb, sheet, firstActiveRow = 2L)
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
}

# =============================================================================
# ADVISORY vs ISSUE  (single source of truth for a flag's "kind")
# =============================================================================
# Every flag is either an issue ("we think this may be wrong, please look") or
# an advisory ("we already corrected this on a reasonable assumption, please
# verify"). Only the automatic-correction flags listed below are advisories, and
# every other flag is an issue. Every consumer classifies a flag through
# flag_kind(), so the rule lives in one place. The consumers are
# build_error_table(), which feeds the PDF report and _FLAGS.csv, the per-row
# review workbook, and flag_glossary_df(). Keep the list in sync when adding a
# flag that changes the submitter's data.
# Every advisory has the Adjusted severity, both where it is raised and in the
# glossary, and never a problem severity. Adjusted means "we changed something
# in your data, please check it". Counting a correction as Major would tell
# submitters there was more to fix than there was. A test holds the glossary to
# this.
.FLAG_ADVISORY_KINDS <- c(
  "LOGGER_TYPE_CANONICALISED",
  "PEOPLE_LINKAGE_AUTOFILLED",
  "PEOPLE_LINKAGE_RECOVERED",
  "METADATA_DATE_RECOVERED",
  "METADATA_DATE_BACKFILLED",
  "TS_DUPLICATE_ROW_COLLAPSED",
  # Rows with only a sensor name, left out in clean (clean_values.R)
  "TS_EMPTY_ROWS_REMOVED",
  # Columns without a header that hold only text, left out in clean (headerless_text_columns.R)
  "TS_HEADERLESS_TEXT_COLUMNS_REMOVED",
  # The template's own example rows, left out in LOAD (template_rows.R)
  "TEMPLATE_EXAMPLE_ROWS_REMOVED",
  # TS_VALUE_CONFLICT resolution auto-corrections (ts_conflict_step.R)
  "TS_CONFLICT_SENTINEL_DROPPED",
  "TS_CONFLICT_NA_COLLAPSED",
  # Geolocation auto-corrections (canonicalise_geo.R)
  "GEO_DECIMAL_ADJUSTED",
  "GEO_LONGITUDE_ADJUSTED",
  "GEO_SWAP_ADJUSTED",
  "GEO_CRS_ADJUSTED",
  "GEO_COUNTRY_CODE_ADJUSTED",
  # SENSOR_SHIELDING_TYPE written in the template's form (validate_sensor_shielding.R)
  "SENSOR_SHIELDING_TYPE_ADJUSTED",
  # A value read through the alias table as another word (clean_values.R)
  "SCHEMA_ALIAS_ADJUSTED",
  # An ORCID with spaces, dots or missing hyphens, rewritten with hyphens
  # (orcid_adjusted.R)
  "SCHEMA_ORCID_ADJUSTED"
)

#' Classify flag code(s) as "advisory" (auto-corrected, please verify) or
#' "issue" (needs curator action). Vectorised; unknown / NA -> "issue".
#' @keywords internal
#' @noRd
flag_kind <- function(codes) {
  ifelse(!is.na(codes) &
           toupper(trimws(as.character(codes))) %in% .FLAG_ADVISORY_KINDS,
         "advisory", "issue")
}

# =============================================================================
# SEVERITY VOCABULARY (single source of truth)
# =============================================================================
#
# `.SEVERITY_LEVELS` is the closed list of severities, worst first. Other
# modules refer to it instead of writing out `c("CRITICAL", "MAJOR", "MINOR")`.
# To add a severity (e.g., BLOCKER), edit this vector and update
# `.SEVERITY_FILL`, `.SEVERITY_FILL_FAINT`, `.SEVERITY_BORDER` and
# `.severity_bucket` to match. The code that uses the vector then picks up the
# change.
#
# `.SEVERITY_RANK` maps each level to its sort rank (1 = worst).
# flag_glossary_df() uses it to order the severities CRITICAL > MAJOR > MINOR.
#
# ADJUSTED is not "worse than MINOR". It is a resolved status, separate from the
# three problem severities. It is in this vector so that every part of the code
# that handles severities (counts, sorting, fill colours, the loop over
# severities in the report) includes it, and it sorts last, as the calmest,
# already-handled row. It never blocks: the verdict only looks at the Critical
# severity, so an ADJUSTED finding can never cause a FAIL.
.SEVERITY_LEVELS <- c("CRITICAL", "MAJOR", "MINOR", "ADJUSTED")
.SEVERITY_RANK   <- setNames(seq_along(.SEVERITY_LEVELS), .SEVERITY_LEVELS)


# The colour palette (.SEVERITY_FILL, .SEVERITY_FILL_FAINT, .SEVERITY_BORDER)
# and the .severity_bucket() helper are defined in style.R.

#' Build the filtered glossary data frame, returning NULL when nothing
#' matches. Thin convenience wrapper over `flag_glossary_df()` - callers
#' that want "have we got anything to render?" can test `is.null()`
#' without also having to inspect `nrow()`.
#'
#' @param flag_codes Optional character vector of codes to include.
#' @return Filtered data frame, or NULL when no codes match.
#' @keywords internal
#' @noRd
.build_glossary_for_codes <- function(flag_codes = NULL) {
  df <- flag_glossary_df(flag_codes = flag_codes)
  if (nrow(df) == 0L) return(NULL)
  df
}

#' Add the Glossary sheet to an openxlsx workbook, with colour-coded rows, set
#' column widths and a frozen header.
#'
#' Used in two places:
#'   1. `write_flag_glossary()` writes the standalone batch-level master file.
#'      There is no per-dataset context, so `fired_severity_map` is NULL and the
#'      `severity` column shows the canonical string (e.g., "CRITICAL/MAJOR"
#'      for flags with two severities). The row colour follows the worst severity.
#'   2. `.write_for_review_xlsx_styled()` adds the "Glossary" tab of
#'      `<id>_for_review.xlsx`. The caller supplies `fired_severity_map`, a
#'      named character vector of the form `flag_code -> severity that
#'      occurred`, e.g., `c(TS_DATE_USABILITY = "MAJOR")`. The helper uses it to:
#'        * replace the `severity` value with the severity that occurred, which
#'          drops the "CRITICAL/MAJOR" choice that the submitter does not need
#'          for one dataset, and
#'        * colour the row by that same severity, so the Glossary colours agree
#'          with the Summary row for row for every listed code.
#'
#' @param wb                  An openxlsx workbook, created by the caller.
#' @param df                  The glossary data frame (non-NULL, non-empty).
#' @param sheet_name          Sheet name to add (default "Glossary").
#' @param header_style        Optional caller-supplied header style. When
#'                            NULL the helper builds the canonical
#'                            bold/grey/bordered style so the standalone
#'                            path stays a one-liner.
#' @param fired_severity_map  Optional named character vector
#'                            `flag_code -> severity` (values in
#'                            {CRITICAL, MAJOR, MINOR}). When supplied,
#'                            the helper replaces the `severity` column
#'                            value AND tints the row by the fired tier
#'                            for every row whose flag_code has an
#'                            entry. Codes absent from the map fall
#'                            back to canonical colouring.
#' @return Invisibly the workbook (mutated in place; return makes
#'         composition obvious at the call site).
#' @keywords internal
#' @noRd
.add_glossary_sheet <- function(wb, df,
                                sheet_name         = "Glossary",
                                header_style       = NULL,
                                fired_severity_map = NULL) {
  if (is.null(header_style)) {
    header_style <- .make_review_header_style()
  }

  # Per-dataset override: replace the canonical "CRITICAL/MAJOR" text with the
  # tier that actually fired for this dataset, so Summary and Glossary agree.
  # Leaves canonical text for any code absent from the map. The caller leaves
  # out the codes that have one text per severity
  # (.glossary_per_severity_codes), whose rows already carry their own tiers.
  if (!is.null(fired_severity_map)) {
    hit <- df$flag_code %in% names(fired_severity_map)
    if (any(hit)) {
      df$severity[hit] <- unname(fired_severity_map[df$flag_code[hit]])
    }
  }

  # The row colours are worked out on the keys below. What is written to the
  # sheet is the copy with the submitter's words (.glossary_display).
  df_keys <- df
  df <- .glossary_display(df)

  openxlsx::addWorksheet(wb, sheet_name)

  # Row 1 is the "Terms used here" key. It defines terms that appear in several
  # entries, so the Glossary tab can be read on its own, e.g., by a curator or a
  # submitter who opens only the review workbook. It has a pale-grey background
  # and a smaller italic font, and is merged across all columns.
  terms_key <- paste(
    "Terms used here:",
    "RDI = Raw_data_identifier (links METADATA rows to TIMESERIES rows).",
    "META_ID = unique number identifying each METADATA row.",
    "NO_CONTROL = schema column with no automated checks (curator visibility only).",
    "EPSG = coordinate-reference-system code (4326 = WGS84 lat/lon).",
    "IUCN = habitat classification standard (the submission template's HABITAT_TYPE / HABITAT_SUB_TYPE codes).",
    sep = "  "
  )
  terms_style <- openxlsx::createStyle(
    fgFill = "#F2F2F2", fontColour = "#333333",
    fontSize = 9, halign = "left", valign = "center",
    wrapText = TRUE, textDecoration = "italic",
    border = "TopBottom", borderColour = "#BBBBBB"
  )
  openxlsx::writeData(wb, sheet_name, terms_key,
                       startRow = 1L, startCol = 1L)
  openxlsx::addStyle(wb, sheet_name, style = terms_style,
                     rows = 1L, cols = seq_len(ncol(df)),
                     gridExpand = TRUE, stack = TRUE)
  openxlsx::mergeCells(wb, sheet_name, rows = 1L, cols = seq_len(ncol(df)))
  openxlsx::setRowHeights(wb, sheet_name, rows = 1L, heights = 60)

  # Data table starts at row 2 (header) / row 3 (first data row).
  openxlsx::writeData(wb, sheet_name, df,
                       startRow = 2L, headerStyle = header_style)

  # Colour each data row by severity bucket. Per-dataset override wins
  # when provided; falls back to `.severity_bucket()` on the canonical
  # severity string (handles "CRITICAL/MAJOR" by picking worst-case).
  # With the terms-key banner at row 1 and the header at row 2, data
  # rows start at row 3 - hence `i + 2L`.
  for (i in seq_len(nrow(df_keys))) {
    bucket <- if (!is.null(fired_severity_map) &&
                  df_keys$flag_code[i] %in% names(fired_severity_map)) {
      .severity_bucket(unname(fired_severity_map[[df_keys$flag_code[i]]]))
    } else {
      .severity_bucket(df_keys$severity[i])
    }
    if (is.na(bucket)) next
    sty <- openxlsx::createStyle(fgFill = .SEVERITY_FILL[[bucket]])
    openxlsx::addStyle(wb, sheet_name, style = sty,
                       rows = i + 2L, cols = seq_len(ncol(df)),
                       gridExpand = TRUE, stack = TRUE)
  }

  # Column widths are set by column name, so the layout stays correct however
  # the columns are ordered or extended (the columns are code, severity,
  # location, kind, source, description and suggestion). The "auto" width
  # collapses prose cells past about 80 characters, which makes them unreadable,
  # so explicit widths are used.
  width_by_name <- c(code = 34, severity = 16, location = 46,
                     kind = 20, source = 24, description = 70, suggestion = 70)
  widths <- unname(width_by_name[names(df)])
  widths[is.na(widths)] <- 24
  openxlsx::setColWidths(wb, sheet_name,
                         cols   = seq_len(ncol(df)),
                         widths = widths)
  # Freeze below the data header (row 2), so the terms banner + header
  # both stay visible while scrolling through flags.
  openxlsx::freezePane(wb, sheet_name, firstActiveRow = 3L)
  invisible(wb)
}

#' The glossary table as a sheet shows it. flag_glossary_df() uses internal
#' names: the column flag_code, and kind "issue" or "advisory". The copy written
#' to the Glossary tab of the review workbook and to the master file uses the
#' words a submitter sees: the column is called "code", and kind reads "finding"
#' (for "issue") or "automatic correction" (for "advisory").
#' @keywords internal
#' @noRd
.glossary_display <- function(df) {
  if (is.null(df) || !is.data.frame(df)) return(df)
  names(df)[names(df) == "flag_code"] <- "code"
  if ("kind" %in% names(df)) {
    k <- as.character(df$kind)
    df$kind <- ifelse(k %in% "issue", "finding",
                      ifelse(k %in% "advisory", "automatic correction", k))
  }
  df
}

#' Write the glossary as a standalone colour-coded XLSX.
#'
#' One sheet ("Glossary") with one row per flag code. Row background colour
#' reflects the severity bucket (CRITICAL / MAJOR / MINOR / ADJUSTED pastel).
#' Column widths are tuned so descriptions and suggestions don't get truncated.
#'
#' By default it writes all known flag codes; when `flag_codes` is supplied, it
#' writes only the listed ones. It is called once per batch, without
#' `flag_codes`, and the caller renames the file it writes to
#' `FLAG_GLOSSARY_MASTER.xlsx`, the batch-level master reference. The glossary
#' of one dataset is the "Glossary" tab of its review workbook,
#' `<id>_for_review.xlsx`. That tab is written by
#' `.write_for_review_xlsx_styled()` and `.add_glossary_sheet()`.
#'
#' Falls back to a plain .csv (no colour) when openxlsx is not installed,
#' so the pipeline continues to work in environments missing the optional
#' dependency.
#'
#' @param reports_dir Directory to write into.
#' @param flag_codes  Optional character vector of codes to include
#'                    (default: all known codes).
#' @return Invisibly the path written, or NA if no codes match.
#' @noRd
write_flag_glossary <- function(reports_dir = "output/reports",
                                 flag_codes  = NULL) {
  if (!dir.exists(reports_dir)) {
    dir.create(reports_dir, recursive = TRUE)
  }
  df <- .build_glossary_for_codes(flag_codes)
  if (is.null(df)) {
    # Nothing to write - typical when a dataset has zero flags. Caller
    # decides whether to surface this; we just skip silently.
    return(invisible(NA_character_))
  }

  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    path <- file.path(reports_dir, "_FLAGS_GLOSSARY.csv")
    if (requireNamespace("readr", quietly = TRUE)) {
      readr::write_excel_csv(df, path, na = "")
    } else {
      utils::write.csv(df, path, row.names = FALSE, na = "")
    }
    message("  [glossary] openxlsx not installed; wrote plain CSV without ",
            "colour coding. Install openxlsx for the colour-coded XLSX.")
    return(invisible(path))
  }

  path <- file.path(reports_dir, "_FLAGS_GLOSSARY.xlsx")
  wb <- openxlsx::createWorkbook()
  .add_glossary_sheet(wb, df, sheet_name = "Glossary")
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

#' Look up the glossary entry of one flag code. Returns NULL if there is none.
#' With a `severity`, the entry's description and its suggestion are the ones
#' for a finding of that severity (.glossary_description, .glossary_suggestion).
#' @keywords internal
#' @noRd
.flag_glossary_lookup <- function(flag_code, severity = NULL) {
  if (is.null(flag_code) || is.na(flag_code) || !nzchar(flag_code)) {
    return(NULL)
  }
  g <- .FLAG_GLOSSARY[[flag_code]]
  if (!is.null(g) && length(severity))
    g$description <- .glossary_description(flag_code, severity)
  # Only an entry that has a suggestion for each severity gets the one for this
  # severity; every other entry keeps its own suggestion.
  if (!is.null(g) && length(severity) && length(g$severity_suggestions))
    g$suggestion <- .glossary_suggestion(flag_code, severity)
  g
}


# =============================================================================
# MAKE_FLAG CONSTRUCTOR + SAMPLE FORMATTERS
# =============================================================================
# Flag-building utilities used by every validator, kept next to the glossary
# registry.
# =============================================================================

#' Create a single flag entry.
#'
#' @param severity  One of .SEVERITY_LEVELS: "CRITICAL", "MAJOR", "MINOR", or
#'   "ADJUSTED" for an automatic correction the pipeline made.
#' @param flag      Short machine-readable flag name (e.g. "high_na").
#' @param column    Column name(s) involved, or NA if sheet-level.
#' @param description  Human-readable description of the problem.
#' @param suggestion   What to do about it.
#' @return A one-row data.frame.
#' @noRd
make_flag <- function(severity, flag, column = NA_character_,
                      description, suggestion = NA_character_) {
  data.frame(
    severity    = severity,
    flag        = flag,
    column      = column,
    description = description,
    suggestion  = suggestion,
    stringsAsFactors = FALSE
  )
}


# =============================================================================
# Sample-formatter helpers (shared "(+N more)" pagination)
# =============================================================================
#
# Two helpers that show a sample of a long list: one for row indexes and one for
# raw data identifiers. They are used where entries of the transformations log
# and the per-row summaries of the validators list affected rows. They live here
# so that the number of items shown, or the wording for the items left out, can
# be changed in one place.
#
# .SAMPLE_HEAD_N is the default number of items shown (5).

.SAMPLE_HEAD_N <- 5L

#' Format a vector of integer row indices as "i1;i2;i3;i4;i5 (+N more)". Used by
#' most producers of a transformations log entry that lists a sample of row
#' indexes; a few build their own sample without the "(+N more)" tail. An empty
#' `idx` returns "".
#' @keywords internal
#' @noRd
.format_row_index_sample <- function(idx, k = .SAMPLE_HEAD_N) {
  if (length(idx) == 0L) return("")
  head_idx <- utils::head(idx, k)
  if (length(idx) > k) {
    paste0(paste(head_idx, collapse = ";"),
           sprintf(" (+%d more)", length(idx) - k))
  } else {
    paste(head_idx, collapse = ";")
  }
}

#' Format a vector of RDI strings as "RDIs include: 'a', 'b', 'c' (+N more)".
#' Used by the per-row aggregators in validate_habitat, validate_microclimate
#' and validate_sensor_length, and by validate_elevation and
#' validate_sensor_height. When no non-blank RDI is present, it falls back to
#' "(N affected row(s))", in the singular or plural form given by `n_rows`. This
#' way the curator at least sees the row count when the validator cannot name
#' specific RDIs. The caller passes `n_rows` explicitly because it is the
#' affected-row count of the caller's group, which `length(rdis)` does not give,
#' as callers may remove duplicates before passing the RDIs in.
#' @keywords internal
#' @noRd
.format_rdi_sample <- function(rdis, n_rows, k = .SAMPLE_HEAD_N) {
  rdis <- rdis[!is.na(rdis) & nzchar(rdis)]
  uniq <- unique(rdis)
  pick <- utils::head(uniq, k)
  if (length(pick) == 0L) {
    return(sprintf("(%d affected row%s)",
                   n_rows, if (n_rows == 1L) "" else "s"))
  }
  remainder <- length(uniq) - length(pick)
  sprintf("RDIs include: %s%s",
          paste(sprintf("'%s'", pick), collapse = ", "),
          if (remainder > 0L) sprintf(" (+%d more)", remainder) else "")
}


# =============================================================================
# FLAG-ROWS -> PER-ROW-RECORD HELPER
# =============================================================================
# Converts the `$flags` data frame of a validator into the per-row record format
# used by `per_row_issues.R` and the review workbook. The `$flags` data frame
# has one record per finding for the whole dataset, made by `make_flag()`. It is
# used for validators that produce only `$flags` and no `$per_row`, e.g., the
# timeseries and crossref validators. It is also used by phases.R when it merges
# further flags into a timeseries result, and for findings of the Metadata
# checks that have no per-row record (.sl_bridge_unrecorded_flags in
# per_row_issues.R).
# =============================================================================

# Flag-code rewrites. Older validators raise lowercase-snake codes (e.g.,
# `rdi_ts_not_in_meta`, `ts_duplicate_row_collapsed`) instead of the UPPER_SNAKE
# codes of the glossary; `.flag_rows_to_per_row()` rewrites them to the glossary
# codes. Codes that are already UPPER_SNAKE pass through. report_helpers.R keeps
# a second copy of this map (`.BUILD_ERROR_TABLE_FLAG_RENAME`), and the two must
# stay identical.
.FLAG_RENAME <- c(
  rdi_ts_not_in_meta            = "CROSSREF_RDI_NOT_IN_METADATA",
  rdi_meta_not_in_ts            = "CROSSREF_RDI_NOT_IN_TIMESERIES",
  rdi_multisensor_unresolved    = "CROSSREF_RDI_MULTISENSOR_UNRESOLVED",
  duplicate_key                 = "CROSSREF_DUPLICATE_KEY",
  duplicate_meta_id             = "CROSSREF_DUPLICATE_META_ID",
  people_meta_id_invalid        = "CROSSREF_PEOPLE_META_ID_INVALID",
  people_linkage_incomplete     = "CROSSREF_PEOPLE_LINKAGE_INCOMPLETE",
  no_contactable_email          = "CROSSREF_NO_CONTACTABLE_EMAIL",
  missing_sheet                 = "CROSSREF_MISSING_SHEET",
  date_order_invalid            = "DATE_ORDER_INVALID",
  metadata_date_recovered       = "METADATA_DATE_RECOVERED",
  metadata_date_backfilled      = "METADATA_DATE_BACKFILLED",
  metadata_date_ts_mismatch     = "METADATA_DATE_TS_MISMATCH",
  ts_duplicate_row_collapsed       = "TS_DUPLICATE_ROW_COLLAPSED",
  ts_empty_rows_removed            = "TS_EMPTY_ROWS_REMOVED",
  headerless_text_columns_removed  = "TS_HEADERLESS_TEXT_COLUMNS_REMOVED",
  template_example_rows            = "TEMPLATE_EXAMPLE_ROWS_REMOVED",
  people_linkage_autofilled        = "PEOPLE_LINKAGE_AUTOFILLED",
  people_linkage_recovered         = "PEOPLE_LINKAGE_RECOVERED",
  duplicate_survey_id           = "CROSSREF_DUPLICATE_SURVEY_ID",
  survey_id_data_not_in_meta    = "CROSSREF_SURVEY_ID_DATA_NOT_IN_META",
  survey_id_people_not_in_meta  = "CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META",
  disambig_colname              = "SCHEMA_DISAMBIG_COLNAME",
  # These codes reach the submitter (they fire on real datasets and show in the
  # Summary tab and the PDF report). Without the rename, the lowercase form
  # would be displayed as it is. Each has a matching entry in .FLAG_GLOSSARY,
  # defined earlier in this file.
  schema_missing_col            = "SCHEMA_MISSING_COLUMN",
  missing_rdi_col               = "CROSSREF_MISSING_RDI_COLUMN",
  no_timeseries                 = "CROSSREF_NO_TIMESERIES",
  habitat_pair_incomplete       = "HABITAT_PAIR_INCOMPLETE",
  # Schema flags by type of value. Each maps to its own code with a single
  # matching hint, so that, e.g., a numeric GPS_ACCURACY mismatch is not given
  # the standard text written for a DOI, an ORCID or an email address.
  schema_numeric                = "SCHEMA_NUMERIC_INVALID",
  schema_email                  = "SCHEMA_EMAIL_INVALID",
  schema_orcid                  = "SCHEMA_ORCID_INVALID",
  schema_doi                    = "SCHEMA_DOI_INVALID",
  # Not a rename. The finding has no column. build_error_table() in
  # report_helpers.R leaves the Column cell empty for a code listed in its own
  # copy of this map, .BUILD_ERROR_TABLE_FLAG_RENAME. So CHECK_NOT_RUN is listed
  # there, and here because the two maps must stay identical.
  CHECK_NOT_RUN                 = "CHECK_NOT_RUN"
)

# Flag codes whose `column` field actually carries sheet names rather than
# column names (the crossref validator, for instance, emits these when the
# finding is sheet-level rather than column-level). When a caller passes
# `sheet_scoped_codes`, records matching any of those codes get their
# sheet/column fields swapped so the review workbook Summary tab groups
# them correctly.
.CROSSREF_SHEET_SCOPED <- c(
  # Both the legacy lowercase codes and the UPPER_SNAKE glossary codes are
  # listed. The comparison with `out$flag_code` happens after `.FLAG_RENAME` has
  # run, so the UPPER_SNAKE entries are the ones that do the work. The lowercase
  # entries are kept for any caller that bypasses the rename (e.g., tests that
  # check raw flag codes). missing_rdi_col has no UPPER_SNAKE entry, so after
  # the rename to CROSSREF_MISSING_RDI_COLUMN it does not match and is not
  # swapped.
  "UNPROCESSABLE_SHEETS",
  "missing_sheet",                       "CROSSREF_MISSING_SHEET",
  "missing_rdi_col",
  "duplicate_key",                       "CROSSREF_DUPLICATE_KEY",
  "duplicate_survey_id",                 "CROSSREF_DUPLICATE_SURVEY_ID",
  "survey_id_data_not_in_meta",          "CROSSREF_SURVEY_ID_DATA_NOT_IN_META",
  "survey_id_people_not_in_meta",        "CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META"
)

# `.empty_per_row_df()` (the canonical empty per-row template) is defined once
# in per_row_issues.R and shared across the package namespace.

# Findings whose advice the check writes for the submitted file: the check names
# the cases it found, each with an example from the submitter's own
# measurements, and says what to check in that file. This advice is shown
# wherever the finding is shown, in place of the glossary's general suggestion.
# It appears as the app's "How to fix", as the review workbook's "Suggested
# action", and in the error table behind _FLAGS.csv and the PDF. The glossary
# entry keeps the general meaning. Several of these findings give one advice
# line per kind of problem found, built with .advice_lines() (own_advice.R).
# GEO_SPATIAL_OUTLIER has one text and advice for a single site and another for
# several, chosen by the number of distinct sites flagged (.geo_outlier_text),
# so it cannot use the glossary's one text everywhere.
.OWN_FIX_FLAGS <- c("TS_VALUE_CONFLICT", "CROSSREF_RDI_NOT_IN_METADATA",
                    "CROSSREF_RDI_NOT_IN_TIMESERIES", "CROSSREF_DUPLICATE_KEY",
                    "TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME", "TS_TIME_NOT_DISTINCT",
                    "GEO_SPATIAL_OUTLIER",
                    # Their advice includes the contact address, from
                    # .mdb_contact(), and the reference of the app run, from
                    # .mdb_run_reference() in run_reference.R. Both are read
                    # when the finding is made, so the glossary's fixed text
                    # cannot hold them.
                    "TS_DUPLICATE_TIMEFRAME_NOT_RUN", "CHECK_NOT_RUN",
                    # Its advice is worded for one column or several (the glossary has
                    # the text for several).
                    "TS_HEADERLESS_TEXT_COLUMNS_REMOVED")

# The findings of .OWN_FIX_FLAGS whose own sentence also replaces the glossary's
# general description wherever that is shown (the app's Findings card and
# Locations tab). The others show their text as a line under the general
# description.
.OWN_SENTENCE_FLAGS <- c("GEO_SPATIAL_OUTLIER")

#' The text of a spatial outlier finding for the number of distinct sites
#' flagged: the glossary's for one site, the `several` text of its entry for
#' more. An unknown or missing count gives the singular, the glossary's own.
#' @param n_sites Number of distinct sites flagged (.geo_n_sites).
#' @return list(description, suggestion).
#' @keywords internal
#' @noRd
.geo_outlier_text <- function(n_sites) {
  g <- .FLAG_GLOSSARY[["GEO_SPATIAL_OUTLIER"]]
  n <- suppressWarnings(as.integer(n_sites)[1L])
  if (is.na(n) || n <= 1L)
    return(list(description = g$description, suggestion = g$suggestion))
  list(description = unname(g$several[["description"]]),
       suggestion  = unname(g$several[["suggestion"]]))
}

#' A finding's own sentence: the part of its detail before the " Fix: " tail,
#' for the codes in .OWN_SENTENCE_FLAGS. NULL for any other code, or when there
#' is no detail. It is what an app card shows as the finding's meaning, in place
#' of the glossary's general description, where the file's own text is the one
#' that fits.
#' @param code One flag code.
#' @param detail The finding's detail, as the error table gives it.
#' @keywords internal
#' @noRd
.own_sentence <- function(code, detail) {
  if (!length(code) || is.na(code[1L]) || !(code[1L] %in% .OWN_SENTENCE_FLAGS)) return(NULL)
  if (!length(detail) || is.na(detail[1L]) || !nzchar(trimws(detail[1L]))) return(NULL)
  s <- trimws(as.character(.split_own_fix(detail[1L])$issue))
  if (is.na(s) || !nzchar(s)) NULL else s
}

#' TRUE for each code whose finding writes its own advice (.OWN_FIX_FLAGS).
#' The crossref validator emits its findings under their old lowercase codes
#' (duplicate_key, rdi_ts_not_in_meta, rdi_meta_not_in_ts), renamed only on the
#' way to the report (.FLAG_RENAME), so both forms count.
#' @keywords internal
#' @noRd
.is_own_fix <- function(code) {
  code <- as.character(code)
  renamed <- unname(.FLAG_RENAME[code])
  !is.na(code) & (code %in% .OWN_FIX_FLAGS | renamed %in% .OWN_FIX_FLAGS)
}

#' The finding's own advice where it has one, else NULL.
#' @keywords internal
#' @noRd
.own_fix <- function(code, suggestion) {
  if (!isTRUE(.is_own_fix(code)[1])) return(NULL)
  s <- as.character(suggestion)
  if (!length(s) || is.na(s[1]) || !nzchar(trimws(s[1]))) NULL else s[1]
}

#' A flags frame whose .OWN_FIX_FLAGS rows carry their own advice as the
#' " Fix: ..." tail of the description, as the error table writes it, so the
#' review workbook can show it (.split_own_fix). Either side may run over
#' several lines; the first " Fix: " is the one that splits them.
#' @keywords internal
#' @noRd
.with_own_fix <- function(flags) {
  if (!is.data.frame(flags) || !nrow(flags) || !"suggestion" %in% names(flags)) return(flags)
  code <- as.character(flags$flag)
  for (i in which(.is_own_fix(code))) {
    f <- .own_fix(code[i], flags$suggestion[i])
    if (!is.null(f)) flags$description[i] <- paste0(flags$description[i], " Fix: ", f)
  }
  flags
}

#' Joins a finding's text and its advice the way the error table does, which is
#' also how _FLAGS.csv and the PDF show them. When both are one line, the result
#' is "text Fix: advice". When either runs over several lines, the advice goes
#' on a line of its own: "text\nFix: advice". Otherwise "Fix:" would read as
#' part of the last line of the text, which for a finding that lists its cases
#' (own_advice.R) is a bullet or a heading.
#' @keywords internal
#' @noRd
.join_fix <- function(issue, fix) {
  several <- grepl("\n", issue, fixed = TRUE) | grepl("\n", fix, fixed = TRUE)
  paste0(issue, ifelse(several, "\nFix: ", " Fix: "), fix)
}

#' A detail with a " Fix: ..." tail, as list(issue, fix); fix is NULL without
#' one. The tail may start on a line of its own (.join_fix); the first
#' "Fix: " after a space or a line break is the one that splits them.
#' @keywords internal
#' @noRd
.split_own_fix <- function(detail) {
  d <- as.character(detail)[1]
  if (is.na(d)) return(list(issue = d, fix = NULL))
  at <- regexpr("[ \n]Fix: ", d, perl = TRUE)
  if (at < 0L) return(list(issue = d, fix = NULL))
  list(issue = substr(d, 1L, at - 1L), fix = substr(d, at + 6L, nchar(d)))
}

#' Convert a validator's `$flags` data frame into per-row-record shape.
#'
#' Every flag row becomes one record with `row = NA_integer_` (dataset-
#' scoped findings have no single row index). Legacy lowercase-snake
#' flag codes get rewritten via `.FLAG_RENAME`. When `sheet_scoped_codes`
#' is supplied, records whose flag matches get their sheet and column
#' fields swapped (the `column` field then holds a sheet-name list).
#'
#' A finding whose advice is written for this file (.OWN_FIX_FLAGS) carries it
#' to the review workbook as the " Fix: ..." tail of its detail, the way the
#' error table does (.with_own_fix, .split_own_fix).
#'
#' @param id                  Dataset identifier.
#' @param flags               A data frame with `severity`, `flag`,
#'                            `column`, `description` columns (as
#'                            emitted by `make_flag()`), or NULL.
#' @param default_sheet       Sheet to assign when `flags` doesn't
#'                            carry sheet info.
#' @param sheet_scoped_codes  Optional character vector of flag codes
#'                            whose `column` field should be treated
#'                            as the sheet name.
#' @return A per-row-record data.frame. Empty when `flags` is NULL or
#'         has zero rows.
#' @keywords internal
#' @noRd
.flag_rows_to_per_row <- function(id, flags, default_sheet,
                                   sheet_scoped_codes = NULL) {
  flags <- .with_own_fix(flags)
  if (is.null(flags) || !is.data.frame(flags) || nrow(flags) == 0L) {
    return(.empty_per_row_df())
  }
  # rbind() of single-row flags emitted by make_flag() can leave NA row
  # names; reset so the data.frame() call below does not error.
  rownames(flags) <- NULL
  # Normalise flag code to glossary form when a rename is registered.
  # unname() drops names that `.FLAG_RENAME[code]` carries through.
  code <- flags$flag
  rn   <- unname(.FLAG_RENAME[code])
  code <- ifelse(is.na(rn), code, rn)
  col_vec <- if (is.null(flags$column)) rep(NA_character_, nrow(flags))
             else as.character(flags$column)
  out <- data.frame(
    identifier = rep(id, nrow(flags)),
    sheet      = rep(default_sheet, nrow(flags)),
    row        = rep(NA_integer_, nrow(flags)),
    column     = col_vec,
    flag_code  = code,
    severity   = toupper(as.character(flags$severity)),
    detail     = as.character(flags$description),
    stringsAsFactors = FALSE
  )
  # Sheet-scoped swap: for crossref's sheet-level flags, the `column`
  # field actually names a sheet (or list of sheets). Move it to the
  # sheet slot so Summary groups by sheet, and blank out the column
  # slot so the Column cell reads empty.
  if (!is.null(sheet_scoped_codes) && length(sheet_scoped_codes) > 0L) {
    scoped <- out$flag_code %in% sheet_scoped_codes
    if (any(scoped)) {
      out$sheet[scoped]  <- out$column[scoped]
      out$column[scoped] <- NA_character_
    }
  }
  out
}
