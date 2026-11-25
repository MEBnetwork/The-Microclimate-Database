# The "What we found" column of the Your file panel (R/your_file_lines.R): one
# line per finding, built from the facts that the checks hold in structured
# form. The tests cover every line, case by case, and each parse of a detail
# string; the fallback to the review workbook's text when no line can be built,
# and the count of those fallbacks; and the style of the lines (no dashes, no
# "fires" or "readings", "template" only as "the submission template", thousands
# separators) and of the source (no em or en dash outside its comment lines).

# ---- helpers -------------------------------------------------------------------

skip_if_not_installed("shiny")

mk <- function(...) as.data.frame(list(...), stringsAsFactors = FALSE, check.names = FALSE)

# The comment lines directly above a line of the source, as one string.
block_above <- function(l, i) {
  out <- character(0); j <- i - 1L
  while (j >= 1L && grepl("^\\s*#", l[j])) { out <- c(l[j], out); j <- j - 1L }
  paste(out, collapse = " ")
}

# A payload from records written by hand, on a sheet of four rows (as test-your-file.R).
pr_row <- function(row, column, code, severity, detail = "d", sheet = "Metadata") {
  data.frame(identifier = "DS", sheet = sheet, row = as.integer(row), column = column,
             flag_code = code, severity = severity, detail = detail, stringsAsFactors = FALSE)
}
yf_synthetic <- function(pr, df = NULL, name = "Metadata") {
  if (is.null(df)) df <- data.frame(meta_id = as.character(1:4), Elevation = c("10", "20", "30", "40"),
                                    Licence = c("CC-BY", "CC-BY", "MIT", "CC-BY"), stringsAsFactors = FALSE)
  st <- list(norm_orig = list(DS = stats::setNames(list(df), name)), paths = character(0))
  mebr:::.yf_payload(st, "DS", pr = pr)
}

# The schema the checks of a run use (rules with the code-side overrides), read once.
yfl_rules <- local({
  cache <- NULL
  function() {
    if (is.null(cache))
      cache <<- mebr:::.apply_schema_overrides(
        mebr:::parse_schema(mebr:::.mebr_asset("extdata/columns_v3.xlsx")))
    cache
  }
})

# A context for one sheet: `sent` is the sheet as submitted, `cleaned` as the checks
# read it (the same by default); `state` adds results (geo_results, crossref_results).
yfl_k <- function(sent, cleaned = sent, sheet = "Metadata", state = list()) {
  st <- utils::modifyList(list(schema = yfl_rules()), state)
  mebr:::.yfl_context(st, "DS", sheet, mebr:::.yf_chr(sent), cleaned)
}

# The line of one record on row `row`; NA where it cannot be built.
yfl_line <- function(code, column, row = 1L, k, detail = "", severity = "MAJOR") {
  mebr:::.yf_lines(data.frame(flag_code = code, severity = severity, column = column, row = row,
                              detail = detail, stringsAsFactors = FALSE), k)
}

# ---- group 1: the template checks, the licence, the logger type ---------------------

test_that("an accepted-options line names the options up to six, then points to How to fix", {
  k <- yfl_k(mk(Experiment_insitu = "maybe", Unit = "mm", Microclimate_measurement = "PAR",
                Habitat_type = "99", Country_code = "ZZ", Sensor_shielding = "x"))
  expect_identical(yfl_line("SCHEMA_LEVELS_VIOLATION", "Experiment_insitu", k = k),
                   "The accepted options are 'YES' and 'NO'.")
  expect_identical(yfl_line("SCHEMA_LEVELS_VIOLATION", "Unit", k = k),
                   "This is not one of the 15 accepted options. They are listed under How to fix.")
  expect_identical(yfl_line("SCHEMA_LEVELS_VIOLATION", "Habitat_type", k = k),
                   "This is not one of the 18 accepted options. They are listed under How to fix.")
  expect_identical(
    yfl_line("SCHEMA_LEVELS_VIOLATION", "Microclimate_measurement", k = k),
    paste("This is not one of the 15 accepted options, which are listed under How to fix. If you",
          "measured something that is not on the list yet, please contact the MDB team instead of",
          "choosing the nearest name on the list."))
  # More than 40: the review workbook's Allowed values sheet lists them.
  expect_identical(yfl_line("SCHEMA_LEVELS_VIOLATION", "Country_code", k = k),
                   paste("This is not one of the 249 accepted options. The Allowed values sheet of the",
                         "review workbook lists them all."))
  # Three options, and six: a list with "and"; seven is the pointer.
  rules3 <- list(schema = list(rules = list(METADATA = list(
    A = list(values = c("x", "y", "z")), B = list(values = letters[1:6]), C = list(values = letters[1:7])))))
  k3 <- mebr:::.yfl_context(rules3, "DS", "Metadata", mebr:::.yf_chr(mk(A = "q", B = "q", C = "q")), NULL)
  expect_identical(yfl_line("SCHEMA_LEVELS_VIOLATION", "A", k = k3),
                   "The accepted options are 'x', 'y' and 'z'.")
  expect_identical(yfl_line("SCHEMA_LEVELS_VIOLATION", "B", k = k3),
                   "The accepted options are 'a', 'b', 'c', 'd', 'e' and 'f'.")
  expect_identical(yfl_line("SCHEMA_LEVELS_VIOLATION", "C", k = k3),
                   "This is not one of the 7 accepted options. They are listed under How to fix.")
  # A column the schema has no list for: no line (the old text stays).
  expect_true(is.na(yfl_line("SCHEMA_LEVELS_VIOLATION", "Not_a_column", k = k)))
})

test_that("a range line gives the bounds with thousands separators and the unit of the column", {
  k <- yfl_k(mk(Elevation = c("-9999", "not recorded"), Temporal_resolution = c("30-60", "0"),
                Sensor_length = c("250", "abc"), Time_difference = c("20", "x"),
                Epsg = c("99999", "WGS"), Start_date_month = c("13", "x")))
  expect_identical(yfl_line("SCHEMA_RANGE_VIOLATION", "Elevation", 1L, k),
                   "This is outside the allowed range. It must be between -435 and 8,000 m.")
  expect_identical(yfl_line("SCHEMA_RANGE_VIOLATION", "Elevation", 2L, k),
                   "This is not a number. It must be between -435 and 8,000 m.")
  expect_identical(yfl_line("SCHEMA_RANGE_VIOLATION", "Temporal_resolution", 1L, k),
                   "This is not a number. It must be above 0 and at most 1,440 minutes.")
  expect_identical(yfl_line("SCHEMA_RANGE_VIOLATION", "Temporal_resolution", 2L, k),
                   "This is outside the allowed range. It must be above 0 and at most 1,440 minutes.")
  expect_identical(yfl_line("SCHEMA_RANGE_VIOLATION", "Sensor_length", 1L, k),
                   "This is outside the allowed range. It must be between 0 and 100 cm.")
  expect_identical(yfl_line("SCHEMA_RANGE_VIOLATION", "Time_difference", 1L, k),
                   "This is outside the allowed range. It must be between -11 and 14 hours.")
  # EPSG and the date parts have no unit.
  expect_identical(yfl_line("SCHEMA_RANGE_VIOLATION", "Epsg", 2L, k),
                   "This is not a number. It must be between 1,024 and 32,767.")
  expect_identical(yfl_line("SCHEMA_RANGE_VIOLATION", "Start_date_month", 1L, k),
                   "This is outside the allowed range. It must be between 1 and 12.")
  # The five forms of the bounds, including those the schema does not use today,
  # and NULL for a rule with no bounds.
  b <- mebr:::.yfl_bounds
  expect_identical(b(list(min = 1, max = 12)), "between 1 and 12")
  expect_identical(b(list(min = 0, max = 1440, min_exclusive = TRUE)), "above 0 and at most 1,440")
  expect_identical(b(list(min = 1, max = NA)), "1 or higher")
  expect_identical(b(list(min = 0, max = NA, min_exclusive = TRUE)), "above 0")
  expect_identical(b(list(min = NA, max = 100)), "100 or lower")
  expect_null(b(list(min = NA, max = NA)))
})

test_that("the number, email and ORCID lines are the approved ones", {
  k <- yfl_k(mk(Latitude = "47,1 N"))
  expect_identical(yfl_line("SCHEMA_NUMERIC_INVALID", "Latitude", k = k),
                   paste("This is not a plain number. The column takes numbers only, without units,",
                         "symbols or other text."))
  expect_identical(yfl_line("SCHEMA_EMAIL_INVALID", "Email", k = k, severity = "CRITICAL"),
                   "This is not a valid email address.")
  expect_identical(yfl_line("SCHEMA_ORCID_INVALID", "Orcid", k = k),
                   paste("This is not an ORCID. An ORCID is four groups of four characters, separated",
                         "by hyphens (XXXX-XXXX-XXXX-XXXX)."))
})

test_that("a DOI line says web address or not a DOI, and leaves a DOI with a hidden space alone", {
  hidden <- " https://doi.org/10.1000/note2.10001"
  k <- yfl_k(mk(Experiment_doi = c("https://www.example.org/project/", "Not published yet",
                                   hidden, "www.example.org/paper", "")))
  expect_identical(yfl_line("SCHEMA_DOI_INVALID", "Experiment_doi", 1L, k),
                   "This is a web address, not a DOI. A DOI looks like 10.1234/abc.")
  expect_identical(yfl_line("SCHEMA_DOI_INVALID", "Experiment_doi", 2L, k),
                   "This is not a DOI. A DOI looks like 10.1234/abc.")
  expect_true(is.na(yfl_line("SCHEMA_DOI_INVALID", "Experiment_doi", 3L, k)))
  expect_identical(yfl_line("SCHEMA_DOI_INVALID", "Experiment_doi", 4L, k),
                   "This is a web address, not a DOI. A DOI looks like 10.1234/abc.")
  expect_true(is.na(yfl_line("SCHEMA_DOI_INVALID", "Experiment_doi", 5L, k)))
})

test_that("a licence line quotes the cell, or says no licence is given", {
  k <- yfl_k(mk(Licence = c("MIT", " CC BY-NC ", NA)))
  expect_identical(yfl_line("LICENCE_NOT_ACCEPTED", "Licence", 1L, k, severity = "CRITICAL"),
                   "Licence 'MIT' is not one MDB accepts (CC-BY, CC0 or C).")
  # The cell of the row itself, not the first spelling of its group.
  expect_identical(yfl_line("LICENCE_NOT_ACCEPTED", "Licence", 2L, k, severity = "CRITICAL"),
                   "Licence 'CC BY-NC' is not one MDB accepts (CC-BY, CC0 or C).")
  expect_identical(yfl_line("LICENCE_NOT_ACCEPTED", "Licence", 3L, k, severity = "CRITICAL"),
                   "No licence is given. MDB accepts CC-BY, CC0 or C.")
  # No "nearest" sentence on the card (the suggestion is on the Review tab only).
  res <- mebr:::validate_licence(mk(Licence = rep("CC-BY-NC", 2), Raw_data_identifier = c("a", "b"),
                                    meta_id = c("1", "2")))
  expect_false(grepl("nearest", res$flags$description))
  expect_identical(res$detections[[1]]$suggestion, "C")
})

test_that("a logger type line says what we changed", {
  k <- yfl_k(mk(Logger_type = c("TMS5", " TMS10 ")), mk(Logger_type = c("TMS4", "TMS4")))
  expect_identical(yfl_line("LOGGER_TYPE_CANONICALISED", "Logger_type", 1L, k, severity = "ADJUSTED"),
                   "We changed TMS5 to TMS4.")
  expect_identical(yfl_line("LOGGER_TYPE_CANONICALISED", "Logger_type", 2L, k, severity = "ADJUSTED"),
                   "We changed TMS10 to TMS4.")
  # Nothing changed, no line.
  k0 <- yfl_k(mk(Logger_type = "TMS4"))
  expect_true(is.na(yfl_line("LOGGER_TYPE_CANONICALISED", "Logger_type", 1L, k0, severity = "ADJUSTED")))
})

# ---- group 2: the microclimate and sensor checks -----------------------------------------

test_that("the unit lines name the measurement in words and the units it is measured in", {
  k <- yfl_k(mk(Microclimate_measurement = c("Soil moisture", "TEMPERATURE", "TEMPERATURE"),
                Unit = c("mm", "Count", NA)),
             mk(Microclimate_measurement = c("SOIL_MOISTURE", "TEMPERATURE", "TEMPERATURE"),
                Unit = c("mm", "Count", NA)))
  expect_identical(yfl_line("MC_UNIT_MEASUREMENT_MISMATCH", "Unit", 1L, k, severity = "CRITICAL"),
                   "Soil moisture is measured in %, m³/m³ or Count, so this unit does not fit.")
  expect_identical(yfl_line("MC_UNIT_MEASUREMENT_MISMATCH", "Unit", 2L, k, severity = "CRITICAL"),
                   "Temperature is measured in CELSIUS, °C, C, FAHRENHEIT or K, so this unit does not fit.")
  expect_identical(yfl_line("MC_UNIT_MISSING", "Unit", 3L, k, severity = "CRITICAL"),
                   "This sensor has no unit. Temperature is measured in CELSIUS, °C, C, FAHRENHEIT or K.")
})

test_that("the height lines say empty, text in the cell, or no height on any row", {
  both <- mk(Microclimate_measurement = c("TEMPERATURE", "SOIL_MOISTURE", "TEMPERATURE"),
             Sensor_height = c(NA, "from -10 to -20", "5"))
  k <- yfl_k(both)
  expect_identical(yfl_line("MC_HEIGHT_MISSING", "Sensor_height", 1L, k, severity = "CRITICAL"),
                   "A temperature sensor needs a SENSOR_HEIGHT in cm, and this one is empty.")
  expect_identical(yfl_line("MC_HEIGHT_MISSING", "Sensor_height", 2L, k, severity = "CRITICAL"),
                   "A soil moisture sensor needs a SENSOR_HEIGHT that is a single number, in cm.")
  # No SENSOR_HEIGHT column at all (an empty column is dropped when the file is loaded).
  kn <- yfl_k(mk(Microclimate_measurement = "TEMPERATURE"))
  expect_identical(yfl_line("MC_HEIGHT_MISSING", "Sensor_height", 1L, kn, severity = "CRITICAL"),
                   paste("Your sheet gives no SENSOR_HEIGHT for any row, and a temperature sensor needs",
                         "one, in cm."))
  # A height that is a number is not a missing one.
  expect_true(is.na(yfl_line("MC_HEIGHT_MISSING", "Sensor_height", 3L, k, severity = "CRITICAL")))
})

test_that("the height and the sign lines say which side of the surface", {
  k <- yfl_k(mk(Microclimate_measurement = c("SOIL_MOISTURE", "RELATIVE_HUMIDITY", "Soil temperature",
                                            "Air temperature", "Surface temperature"),
                Sensor_height = c("7.5", "-3", "15", "-10", "10")),
             mk(Microclimate_measurement = c("SOIL_MOISTURE", "RELATIVE_HUMIDITY", "Soil temperature",
                                            "Air temperature", "Surface temperature"),
                Sensor_height = c("7.5", "-3", "15", "-10", "10")))
  expect_identical(yfl_line("MC_HEIGHT_DOMAIN_MISMATCH", "Sensor_height", 1L, k),
                   "Soil moisture is measured below the surface, so SENSOR_HEIGHT should be 0 cm or lower.")
  expect_identical(yfl_line("MC_HEIGHT_DOMAIN_MISMATCH", "Sensor_height", 2L, k),
                   "Relative humidity is measured above the surface, so SENSOR_HEIGHT should be 0 cm or higher.")
  expect_identical(yfl_line("MC_TEMP_HEIGHT_MISMATCH", "Microclimate_measurement", 3L, k),
                   paste("MICROCLIMATE_MEASUREMENT says 'Soil temperature', which is measured below the",
                         "surface, but SENSOR_HEIGHT is 15 cm."))
  expect_identical(yfl_line("MC_TEMP_HEIGHT_MISMATCH", "Microclimate_measurement", 4L, k),
                   paste("MICROCLIMATE_MEASUREMENT says 'Air temperature', which is measured above the",
                         "surface, but SENSOR_HEIGHT is -10 cm."))
  expect_identical(yfl_line("MC_TEMP_HEIGHT_MISMATCH", "Microclimate_measurement", 5L, k),
                   paste("MICROCLIMATE_MEASUREMENT says 'Surface temperature', which is measured at the",
                         "surface, but SENSOR_HEIGHT is 10 cm."))
})

test_that("the suspicious height lines say millimetres or metres", {
  k <- yfl_k(mk(Sensor_height = c("2000", "-1500", "0.5", "-0.2", "50")))
  big <- "This is more than 1,000 cm above or below the surface, which looks like millimetres."
  small <- "This is less than 1 cm above or below the surface, which looks like metres."
  expect_identical(yfl_line("SENSOR_HEIGHT_SUSPICIOUS_UNIT", "Sensor_height", 1L, k), big)
  expect_identical(yfl_line("SENSOR_HEIGHT_SUSPICIOUS_UNIT", "Sensor_height", 2L, k), big)
  expect_identical(yfl_line("SENSOR_HEIGHT_SUSPICIOUS_UNIT", "Sensor_height", 3L, k), small)
  expect_identical(yfl_line("SENSOR_HEIGHT_SUSPICIOUS_UNIT", "Sensor_height", 4L, k), small)
  expect_true(is.na(yfl_line("SENSOR_HEIGHT_SUSPICIOUS_UNIT", "Sensor_height", 5L, k)))
})

test_that("the sensor length lines: missing in three ways, unexpected, out of range, invalid, undetermined", {
  # The device is the one the sensor-length check recognised for the brand and type.
  m <- mk(Logger_brand = rep("TOMST", 4), Logger_type = rep("TMS-4", 4),
          Microclimate_measurement = c("SOIL_MOISTURE", "SOIL_MOISTURE", "TEMPERATURE", "SOIL_MOISTURE"),
          Sensor_length = c(NA, "~10cm", "15", "140"))
  k <- yfl_k(m)
  expect_identical(yfl_line("SENSOR_LENGTH_MISSING", "Sensor_length", 1L, k),
                   "A soil moisture sensor measures over a length, so it needs a SENSOR_LENGTH in cm.")
  expect_identical(yfl_line("SENSOR_LENGTH_MISSING", "Sensor_length", 2L, k),
                   paste("A soil moisture sensor measures over a length, and we could not read a length",
                         "from this value."))
  kn <- yfl_k(m[, c("Logger_brand", "Logger_type", "Microclimate_measurement")])
  expect_identical(yfl_line("SENSOR_LENGTH_MISSING", "Sensor_length", 1L, kn),
                   paste("Your sheet gives no SENSOR_LENGTH for any row, and a soil moisture sensor",
                         "needs one, in cm."))
  expect_identical(yfl_line("SENSOR_LENGTH_UNEXPECTED", "Sensor_length", 3L, k),
                   paste("A TOMST TMS-4 measuring temperature takes its measurement at a single point,",
                         "so SENSOR_LENGTH should be empty."))
  expect_identical(yfl_line("SENSOR_LENGTH_OUT_OF_RANGE", "Sensor_length", 4L, k),
                   "This length is outside what we expect for a TOMST TMS-4 measuring soil moisture.")
  expect_identical(yfl_line("SENSOR_LENGTH_INVALID_VALUE", "Sensor_length", 4L, k),
                   "A length has to be more than 0 cm.")
  ku <- yfl_k(mk(Microclimate_measurement = c("PAR", NA), Sensor_length = c(NA, NA), Raw_data_identifier = c("a", "b")))
  expect_identical(yfl_line("SENSOR_LENGTH_UNDETERMINED", "Sensor_length", 1L, ku, severity = "MINOR"),
                   paste("We cannot tell whether this sensor needs a SENSOR_LENGTH, because its",
                         "MICROCLIMATE_MEASUREMENT ('PAR') is not on the accepted list."))
  expect_identical(yfl_line("SENSOR_LENGTH_UNDETERMINED", "Sensor_length", 2L, ku, severity = "MINOR"),
                   paste("We cannot tell whether this sensor needs a SENSOR_LENGTH, because its",
                         "MICROCLIMATE_MEASUREMENT is empty."))
})

test_that("the shielding lines", {
  k <- yfl_k(mk(Sensor_height = c("200", "1250"), Sensor_shielding_type = c("No", "Homemade")),
             mk(Sensor_height = c("200", "1250"), Sensor_shielding_type = c(NA, "YES")))
  expect_identical(yfl_line("SENSOR_SHIELDING_MISSING", "Sensor_shielding", 1L, k, severity = "CRITICAL"),
                   paste("This sensor is 200 cm above the ground, so SENSOR_SHIELDING should say whether",
                         "it has a radiation shield."))
  expect_identical(yfl_line("SENSOR_SHIELDING_MISSING", "Sensor_shielding", 2L, k, severity = "CRITICAL"),
                   paste("This sensor is 1,250 cm above the ground, so SENSOR_SHIELDING should say whether",
                         "it has a radiation shield."))
  expect_identical(yfl_line("SENSOR_SHIELDING_TYPE_MISSING", "Sensor_shielding_type", 1L, k),
                   paste("SENSOR_SHIELDING says this sensor has a shield, but SENSOR_SHIELDING_TYPE is NA or",
                         "empty. In the submission template, NA means no shield, so the two disagree."))
  expect_identical(yfl_line("SENSOR_SHIELDING_TYPE_UNEXPECTED", "Sensor_shielding_type", 1L, k),
                   paste("SENSOR_SHIELDING says this sensor has no shield, but this value means a homemade",
                         "shield, so the two disagree."))
  expect_identical(yfl_line("SENSOR_SHIELDING_TYPE_INVALID_VALUE", "Sensor_shielding_type", 1L, k),
                   paste("We cannot read this value. The submission template asks for 'Yes' for a homemade",
                         "shield and 'No' for a company-provided one."))
  # The two rewrites: a "No" written as NA, a word written as YES or NO.
  expect_identical(yfl_line("SENSOR_SHIELDING_TYPE_ADJUSTED", "Sensor_shielding_type", 1L, k, severity = "ADJUSTED"),
                   paste("We wrote 'No' as NA, because SENSOR_SHIELDING says this sensor has no shield, and",
                         "the submission template writes NA for that."))
  expect_identical(yfl_line("SENSOR_SHIELDING_TYPE_ADJUSTED", "Sensor_shielding_type", 2L, k, severity = "ADJUSTED"),
                   "We wrote 'Homemade' as 'YES': YES is the answer for a homemade shield.")
  k2 <- yfl_k(mk(Sensor_shielding_type = c("Commercial", "Y")), mk(Sensor_shielding_type = c("NO", "YES")))
  expect_identical(yfl_line("SENSOR_SHIELDING_TYPE_ADJUSTED", "Sensor_shielding_type", 1L, k2, severity = "ADJUSTED"),
                   "We wrote 'Commercial' as 'NO': NO is the answer for a company-provided shield.")
})

test_that("the soil moisture unit lines: seven cases, and all values equal", {
  d <- function(unit, lo, hi) sprintf("UNIT='%s' on RDI 'x_sm' (range [%s, %s]): diagnosis", unit, lo, hi)
  mkk <- function(unit) yfl_k(mk(Unit = unit))
  one <- function(unit, lo, hi) yfl_line("SOIL_MOISTURE_UNIT_SUSPICIOUS", "Unit", 1L, mkk(unit), d(unit, lo, hi))
  expect_identical(one("%", "466", "2907"),
                   "This sensor's values run from 466 to 2,907, far above 100%. They look like raw sensor counts.")
  expect_identical(one("%", "0.0744", "0.11465"),
                   paste("This sensor's values run from 0.0744 to 0.11465, which looks like a fraction",
                         "(m³/m³), not a percentage."))
  expect_identical(one("Count", "0.1", "0.4033613"),
                   paste("This sensor's values run from 0.1 to 0.4033613, too low for raw counts. They look",
                         "like percentages or fractions."))
  expect_identical(one("m3/m3", "10.2", "30.3"),
                   paste("This sensor's values run from 10.2 to 30.3, but a fraction (m³/m³) stays",
                         "between 0 and 1. They look like percentages or raw counts."))
  # All values equal.
  expect_identical(one("Count", "0.4033613", "0.4033613"),
                   paste("All of this sensor's values are 0.4033613, too low for raw counts. They look like",
                         "percentages or fractions."))
  expect_identical(one("%", "3000", "3000"),
                   "All of this sensor's values are 3,000, far above 100%. They look like raw sensor counts.")
  expect_identical(one("%", "0.3", "0.3"),
                   paste("All of this sensor's values are 0.3, which looks like a fraction (m³/m³), not a",
                         "percentage."))
  expect_identical(one("m3/m3", "30", "30"),
                   paste("All of this sensor's values are 30, but a fraction (m³/m³) stays between 0 and 1.",
                         "They look like percentages or raw counts."))
  # The three that need no range.
  expect_identical(yfl_line("SOIL_MOISTURE_UNIT_SUSPICIOUS", "Unit", 1L, mkk("°C"), "no range here"),
                   "This is a temperature unit, but this sensor measures soil moisture.")
  expect_identical(yfl_line("SOIL_MOISTURE_UNIT_SUSPICIOUS", "Unit", 1L, mkk("Important, especially if data are not in SI units")),
                   "This is the submission template's instruction text, not a unit.")
  expect_identical(yfl_line("SOIL_MOISTURE_UNIT_SUSPICIOUS", "Unit", 1L, mkk("vol")),
                   "We do not know this unit for soil moisture. The usual ones are %, Count and m³/m³.")
})

test_that("the one parse, the range of a soil moisture sensor's values, reads the check's own detail", {
  # The detail as validate_soil_moisture_unit() writes it.
  det <- sprintf("UNIT='%%' on RDI '%s' (range [%s, %s]): %s", "site_plot1_Soil_moisture_raw",
                 format(466), format(2907), "UNIT declared '%' but ...")
  k <- yfl_k(mk(Unit = "%"))
  expect_identical(yfl_line("SOIL_MOISTURE_UNIT_SUSPICIOUS", "Unit", 1L, k, det),
                   "This sensor's values run from 466 to 2,907, far above 100%. They look like raw sensor counts.")
  # A negative bound and an identifier with a quote and a bracket in it.
  det2 <- "UNIT='%' on RDI 'it's [odd]' (range [-3, 12.5]): x"
  expect_true(is.na(yfl_line("SOIL_MOISTURE_UNIT_SUSPICIOUS", "Unit", 1L, k, det2)))  # 12.5 is a plausible percentage
  # No range in the detail: no line, the old text stays.
  expect_true(is.na(yfl_line("SOIL_MOISTURE_UNIT_SUSPICIOUS", "Unit", 1L, k, "UNIT='%' on RDI 'x': text")))
})

# ---- group 3: cross-references, location, elevation, habitat, dates, time zone -----------------

test_that("the two cross-reference lines are the check's text, the second with a final full stop", {
  k <- yfl_k(mk(Raw_data_identifier = "a"))
  expect_identical(yfl_line("TS_DUPLICATE_SERIES", "Raw_data_identifier", 1L, k,
                            "'Campbell_A_SM2' has the same measurements as 'Campbell_B_SM3' on the time series sheet.",
                            "CRITICAL"),
                   "'Campbell_A_SM2' has the same measurements as 'Campbell_B_SM3' on the time series sheet.")
  expect_identical(yfl_line("CROSSREF_RDI_NOT_IN_TIMESERIES", "Raw_data_identifier", 1L, k,
                            "'DemoPlot2_Temperature' has no measurements in the time series sheet", "CRITICAL"),
                   "'DemoPlot2_Temperature' has no measurements in the time series sheet.")
  # A partner sentence already ends in a full stop.
  withp <- paste("'X' has no measurements in the time series sheet. The time series sheet has 'x',",
                 "which matches it apart from its capitals.")
  expect_identical(yfl_line("CROSSREF_RDI_NOT_IN_TIMESERIES", "Raw_data_identifier", 1L, k, withp, "CRITICAL"), withp)
})

# A location result in the shape validate_geo() gives, for the lines that need it.
yfl_geo <- function(detected, names_ = c(AR = "Argentina", CA = "Canada"), ...) {
  cm <- list(status = "flag", outside_rows = seq_along(detected),
             per_row_detected = stats::setNames(detected, seq_along(detected)), cc_to_name = names_)
  g <- list(country_match = cm, range = list(status = "pass", issues = list()),
            latlon_swap = list(status = "pass"), spatial_outliers = list(status = "pass"))
  g <- utils::modifyList(g, list(...))
  attr(g, "loc_cols") <- c(lat = "Latitude", lon = "Longitude", cc = "Country_code")
  attr(g, "data_sheet") <- "Metadata"
  g
}

test_that("a country mismatch line names the country the coordinates are in, or none", {
  names_ <- c(AR = "Argentina", CA = "Canada", NM = "Namibia")
  g <- yfl_geo(c("CA", "(no polygon match)"), names_)
  k <- yfl_k(mk(Country_code = c("AR", "NM"), Latitude = c("50", "-22"), Longitude = c("-100", "17")),
             state = list(geo_results = list(DS = g)))
  expect_identical(yfl_line("GEO_COUNTRY_MISMATCH", "Latitude, Longitude, Country_code", 1L, k),
                   "The coordinates are in Canada, but COUNTRY_CODE says Argentina (AR).")
  expect_identical(yfl_line("GEO_COUNTRY_MISMATCH", "Latitude, Longitude, Country_code", 2L, k),
                   paste("The coordinates fall outside every country on our map (for example at sea), but",
                         "COUNTRY_CODE says Namibia (NM)."))
  # No location result: no line.
  expect_true(is.na(yfl_line("GEO_COUNTRY_MISMATCH", "Latitude, Longitude", 1L, yfl_k(mk(Country_code = "AR")))))
  # Namibia's code is "NA": it is a country code, not an empty cell.
  gn <- yfl_geo("(no polygon match)", c(CA = "Canada", "NA" = "Namibia"))
  kn <- yfl_k(mk(Country_code = "NA", Latitude = "-22", Longitude = "17", Elevation = "-9999"),
              state = list(geo_results = list(DS = gn)))
  expect_identical(yfl_line("GEO_COUNTRY_MISMATCH", "Latitude, Longitude, Country_code", 1L, kn),
                   paste("The coordinates fall outside every country on our map (for example at sea), but",
                         "COUNTRY_CODE says Namibia (NA)."))
  expect_identical(substr(yfl_line("ELEVATION_IMPLAUSIBLE_FOR_COUNTRY", "Elevation", 1L, kn), 1L, 40L),
                   "This is below anything in Namibia (NA), ")
})

test_that("a spatial outlier line gives the distance and the limit, and says whether the 10 km floor set it", {
  mk_so <- function(limit, floor_applied = NULL) {
    g <- yfl_geo("AR", spatial_outliers = list(status = "flag", issues = list(outliers = list(
      rows = 2L, distances_km = 19.4, threshold_km = stats::setNames(limit, "75%")))))
    g$latlon_swap <- list(status = "pass")
    # The `floor_applied` field, which says whether the 10 km floor set the
    # limit, sits on the result here.
    if (!is.null(floor_applied)) g$spatial_outliers$floor_applied <- floor_applied
    g
  }
  sheet <- mk(Latitude = c("1", "2"), Longitude = c("1", "2"))
  line <- function(g) yfl_line("GEO_SPATIAL_OUTLIER", "Latitude, Longitude", 2L,
                              yfl_k(sheet, state = list(geo_results = list(DS = g))), severity = "MINOR")
  rule <- paste("This site is 19.4 km from the centre of your sites. We flag sites farther than",
                "17.3 km, a limit worked out from how far apart your sites are.")
  expect_identical(line(mk_so(17.3)), rule)                       # the old check: no field
  expect_identical(line(mk_so(17.3, FALSE)), rule)                # the rule set the limit
  expect_identical(line(mk_so(10, TRUE)),
                   paste("This site is 19.4 km from the centre of your sites. We flag sites farther than",
                         "10 km, the shortest distance we treat as a possible location error."))
  # The field may sit on the outliers instead of the result.
  g <- mk_so(10); g$spatial_outliers$issues$outliers$floor_applied <- TRUE
  expect_match(line(g), "the shortest distance we treat as a possible location error.", fixed = TRUE)
  # The line for most sites at one place is only a fallback for a check with no field and a limit of 0.
  expect_identical(line(mk_so(0)), "Most of your sites are at one place, and this one is 19.4 km from it.")
  expect_false(grepl("Most of your sites", line(mk_so(0, FALSE)), fixed = TRUE))
  k0 <- yfl_k(sheet, state = list(geo_results = list(DS = mk_so(0))))
  expect_identical(yfl_line("GEO_SPATIAL_OUTLIER", "Latitude, Longitude", 2L, k0, severity = "MINOR"),
                   "Most of your sites are at one place, and this one is 19.4 km from it.")
  k <- yfl_k(sheet, state = list(geo_results = list(DS = mk_so(17.3))))
  # Thousands separator in a long distance.
  g <- mk_so(17.3); g$spatial_outliers$issues$outliers$distances_km <- 4912.7
  k2 <- yfl_k(sheet, state = list(geo_results = list(DS = g)))
  expect_true(grepl("4,912.7 km", yfl_line("GEO_SPATIAL_OUTLIER", "Latitude, Longitude", 2L, k2, severity = "MINOR"),
                    fixed = TRUE))
})

test_that("a range line for a place: latitude, longitude, both zero, and a row that breaks two", {
  g <- yfl_geo(c("AR", "AR", "AR", "AR"), range = list(status = "flag", issues = list(
    out_of_range = list(lat_rows = c(1L, 4L), lon_rows = c(2L, 4L)),
    zero_zero = list(rows = 3L))))
  k <- yfl_k(mk(Latitude = c("95.5", "10", "0", "100"), Longitude = c("10", "-212.7", "0", "-250"),
                Country_code = "AR"), state = list(geo_results = list(DS = g)))
  lat <- "This latitude is outside -90 to 90, which cannot be a real location."
  lon <- "This longitude is outside -180 to 180. We could not match it to the country in COUNTRY_CODE, so please check it."
  expect_identical(yfl_line("GEO_RANGE_VIOLATION", "Latitude, Longitude", 1L, k, severity = "CRITICAL"), lat)
  expect_identical(yfl_line("GEO_RANGE_VIOLATION", "Latitude, Longitude", 2L, k, severity = "MAJOR"), lon)
  expect_identical(yfl_line("GEO_RANGE_VIOLATION", "Latitude, Longitude", 3L, k, severity = "CRITICAL"),
                   "LATITUDE and LONGITUDE are both 0, a likely placeholder for a missing location.")
  # Both bad: the two sentences, one after the other.
  expect_identical(yfl_line("GEO_RANGE_VIOLATION", "Latitude, Longitude", 4L, k, severity = "CRITICAL"),
                   paste(lat, lon))
})

test_that("a swap line: the simple rule, and the country test", {
  g <- yfl_geo("AR", names_ = c(AR = "Argentina"), latlon_swap = list(status = "flag", issues = list(
    heuristic = list(rows = 1L), polygon_test = list(rows = 2L, declared = "AR"))))
  g$country_match$per_row_detected <- stats::setNames(c("AR", "AR"), 1:2)
  k <- yfl_k(mk(Latitude = c("112.4", "-64"), Longitude = c("-30", "-34"), Country_code = c("AR", "AR")),
             state = list(geo_results = list(DS = g)))
  expect_identical(yfl_line("GEO_LATLON_SWAP", "Latitude, Longitude", 1L, k),
                   "A latitude has to be between -90 and 90, so LATITUDE and LONGITUDE look swapped.")
  expect_identical(yfl_line("GEO_LATLON_SWAP", "Latitude, Longitude, Country_code", 2L, k),
                   paste("This site is inside Argentina (AR), the country in COUNTRY_CODE, only when LATITUDE",
                         "and LONGITUDE are swapped."))
})

test_that("an elevation line names the country and its land, and the scale line the column's divisor", {
  k <- yfl_k(mk(Elevation = c("-9999", "9000", "10"), Country_code = c("BE", "BE", "BE")),
             state = list(geo_results = list(DS = yfl_geo("BE", names_ = c(BE = "Belgium")))))
  expect_identical(yfl_line("ELEVATION_IMPLAUSIBLE_FOR_COUNTRY", "Elevation", 1L, k),
                   paste("This is below anything in Belgium (BE), whose land runs from -4 m to 694 m",
                         "(De Moeren to Signal de Botrange)."))
  expect_identical(substr(yfl_line("ELEVATION_IMPLAUSIBLE_FOR_COUNTRY", "Elevation", 2L, k), 1L, 27L),
                   "This is above anything in B")
  expect_true(is.na(yfl_line("ELEVATION_IMPLAUSIBLE_FOR_COUNTRY", "Elevation", 3L, k)))
  # A column scaled by 100: 67% (4 of 6) are impossible, and 722 is possible on its own.
  el <- c("20000", "30000", "40000", "50000", "722", "500")
  ks <- yfl_k(mk(Elevation = el, Country_code = rep("DE", 6)))
  expect_identical(yfl_line("ELEVATION_SCALE_SUSPECTED", "Elevation", 5L, ks),
                   paste("This elevation is possible on its own, but 67% of the elevations in this column",
                         "are not. Divided by 100, they all make sense, so this one is probably 7.22 m."))
})

test_that("the habitat lines name the type and its sub-types", {
  k <- yfl_k(mk(Habitat_type = c("4", "17", "2", "6"), Habitat_sub_type = c(NA, "1", "15", "1")))
  expect_identical(yfl_line("HABITAT_SUB_TYPE_MISSING", "Habitat_sub_type", 1L, k),
                   "HABITAT_TYPE 4 (Grassland) needs a HABITAT_SUB_TYPE from 1 to 7.")
  expect_identical(yfl_line("HABITAT_SUB_TYPE_UNEXPECTED", "Habitat_sub_type", 2L, k),
                   "HABITAT_TYPE 17 (Other) has no sub-types, so HABITAT_SUB_TYPE should be left empty.")
  expect_identical(yfl_line("HABITAT_SUB_TYPE_MISMATCH", "Habitat_sub_type", 3L, k),
                   "HABITAT_TYPE 2 (Savanna) only accepts a HABITAT_SUB_TYPE from 1 to 2.")
  # The bracket of examples in a type's name is cut.
  expect_identical(yfl_line("HABITAT_SUB_TYPE_UNEXPECTED", "Habitat_sub_type", 4L, k),
                   "HABITAT_TYPE 6 (Rocky Areas) has no sub-types, so HABITAT_SUB_TYPE should be left empty.")
})

test_that("the date order line gives both dates, from the six date columns", {
  six <- mk(Start_date_year = "2021", Start_date_month = "5", Start_date_day = "2",
            End_date_year = "2021", End_date_month = "4", End_date_day = "30")
  k <- yfl_k(six)
  expect_identical(yfl_line("DATE_ORDER_INVALID", "Start_date_year, Start_date_month", 1L, k),
                   "END_DATE (2021-04-30) is earlier than START_DATE (2021-05-02).")
  six$End_date_day <- NA
  expect_true(is.na(yfl_line("DATE_ORDER_INVALID", "x", 1L, yfl_k(six))))
})

test_that("the time zone lines come from the same reading the check made of the cell", {
  k <- yfl_k(mk(Timezone = c("GMT (UTC-5)", "XYZ (UTC+3)", "EST (UTC+two)", "EST (UTC-5)", "EST")))
  expect_identical(yfl_line("TIMEZONE_CROSS_REFERENCE_INCONSISTENT", "Timezone", 1L, k),
                   paste("GMT is UTC+0, but the brackets say UTC-5. We left it as it is, because we cannot",
                         "tell which is right."))
  expect_identical(yfl_line("TIMEZONE_CROSS_REFERENCE_UNVERIFIABLE", "Timezone", 2L, k),
                   paste("We do not know the time zone abbreviation XYZ, so we could not check it against the",
                         "UTC offset in the brackets. We left it as it is."))
  expect_identical(yfl_line("TIMEZONE_CROSS_REFERENCE_UNVERIFIABLE", "Timezone", 3L, k),
                   paste("We could not read the part in brackets as a UTC offset, so we could not check it",
                         "against the abbreviation. We left it as it is."))
  # A cell that is consistent, or has no brackets, is not one of these findings.
  expect_true(is.na(yfl_line("TIMEZONE_CROSS_REFERENCE_INCONSISTENT", "Timezone", 4L, k)))
  expect_true(is.na(yfl_line("TIMEZONE_CROSS_REFERENCE_UNVERIFIABLE", "Timezone", 5L, k)))
  z <- mebr:::.tz_parens_check
  expect_identical(z("EST (UTC-5)")$status, "consistent")
  expect_identical(z("GMT (UTC-5)")$status, "inconsistent")
  expect_identical(z("XYZ (UTC+3)")$status, "unknown_abbrev")
  expect_identical(z("EST (UTC+two)")$status, "unreadable_parens")
  expect_identical(z("EST")$status, "none")
  expect_identical(z(NA_character_)$status, "none")
})

# ---- group 4: the findings that get rows ---------------------------------------------------

test_that("a repeated identifier's line counts its rows and names the kind", {
  dup <- function(group, rows = 1:2, empty = integer(0), differ = character(0))
    list(list(id = "a", code = NA, rows = rows, group = group, differ = differ, empty = empty))
  line_for <- function(group, row = 1L, ...) {
    k <- yfl_k(mk(Raw_data_identifier = rep("a", 4)),
               state = list(crossref_results = list(DS = list(dup_cases = dup(group, ...)))))
    yfl_line("CROSSREF_DUPLICATE_KEY", "Raw_data_identifier", row, k, severity = "CRITICAL")
  }
  first <- paste("This Raw_data_identifier is on 2 Metadata rows, so we cannot tell which row its",
                 "measurements belong to.")
  expect_identical(line_for("campaigns"),
                   paste(first, "The dates follow each other, so it may be one logger used in several campaigns."))
  expect_identical(line_for("overlap"), paste(first, "The dates overlap, so these are probably two sensors."))
  expect_identical(line_for("same_dates"), paste(first, "The dates are the same, but other columns differ."))
  expect_identical(line_for("exact"), paste(first, "The meta_ids differ, but the rest of the row is the same."))
  expect_identical(line_for("no_dates"), paste(first, "A row has no complete start or end date."))
  expect_identical(line_for("spelling"),
                   paste(first, "The time series sheet also writes the identifier another way."))
  # A row without measurements says so; the other row of the case has the first sentence only.
  expect_identical(line_for("no_readings", 2L, empty = 2L), paste(first, "This row has no measurements in the file."))
  expect_identical(line_for("no_readings", 1L, empty = 2L), first)
  # The groups whose second sentence is the heading of their card group
  # (.DUP_KEY_GROUPS), without its count.
  expect_identical(line_for("outside"),
                   paste(first, "One logger used in several campaigns, but some measurements fall outside every",
                         "campaign's dates."))
  expect_identical(line_for("shared_day"),
                   paste(first, "One logger used in several campaigns, with measurements on the day one campaign",
                         "ends and the next starts."))
  expect_identical(line_for("no_time"),
                   paste(first, "One logger used in several campaigns, but some measurements have no time of day."))
  expect_identical(line_for("two_values"),
                   paste(first, "One logger used in several campaigns, but some moments have two different values."))
  expect_identical(line_for("two_sensors"),
                   paste(first, "Same Raw_data_identifier on several rows, and often two measurements with",
                         "different values at the same date and time."))
  expect_identical(line_for("several_codes"),
                   paste(first, "Same Raw_data_identifier and Sensor_code on several rows."))
  # A row no case holds: no line.
  expect_true(is.na(line_for("campaigns", 4L)))
})

test_that("the findings that wrote their line as the record's detail show it as it is", {
  k <- yfl_k(mk(Raw_data_identifier = "a"))
  for (code in mebr:::.YFL_AS_RECORDED) {
    expect_identical(yfl_line(code, "x", 1L, k, "The line the record carries."), "The line the record carries.", info = code)
    expect_true(is.na(yfl_line(code, "x", 1L, k, "")), info = code)
  }
  # The list holds 18 codes, SCHEMA_ORCID_ADJUSTED and SCHEMA_ALIAS_ADJUSTED
  # among them, so a code added to it or dropped from it is noticed.
  expect_length(mebr:::.YFL_AS_RECORDED, 18L)
})

# ---- the fallback and its count ----------------------------------------------------------

test_that("a record with no line keeps the text it had, and is counted as a fallback", {
  pr <- rbind(
    pr_row(3, "Licence", "LICENCE_NOT_ACCEPTED", "CRITICAL", "Licence 'MIT' is not one MDB accepts (CC-BY, CC0 or C)."),
    pr_row(2, "Licence", "NO_SUCH_CODE", "MAJOR", "the old text of an unknown code"))
  yf <- yf_synthetic(pr)
  f <- yf$findings
  expect_identical(f$built, c(TRUE, FALSE))
  expect_identical(f$text[1], "Licence 'MIT' is not one MDB accepts (CC-BY, CC0 or C).")
  expect_identical(f$text[2], "the old text of an unknown code")
  fb <- attr(yf, "fallbacks")
  expect_identical(fb$code, c("LICENCE_NOT_ACCEPTED", "NO_SUCH_CODE"))
  expect_identical(fb$records, c(1L, 1L))
  expect_identical(fb$lines, c(1L, 0L))
  expect_identical(fb$fallbacks, c(0L, 1L))
  # No findings: an empty count.
  expect_identical(nrow(mebr:::.yf_fallbacks(mebr:::.yf_no_findings())), 0L)
})

# ---- the voice of the lines ----------------------------------------------------------------------

test_that("the lines keep the app's voice: no dashes, no 'fires', the submission template, separators", {
  k <- yfl_k(mk(Experiment_insitu = "maybe", Unit = "mm", Elevation = c("-9999", "x"),
                Temporal_resolution = "30-60", Latitude = "47,1 N", Licence = c("MIT", NA),
                Microclimate_measurement = c("Soil moisture", "TEMPERATURE"),
                Sensor_height = c(NA, "-1500"), Sensor_length = NA, Sensor_shielding_type = "No"),
             mk(Experiment_insitu = "maybe", Unit = "mm", Elevation = c("-9999", "x"),
                Temporal_resolution = "30-60", Latitude = "47,1 N", Licence = c("MIT", NA),
                Microclimate_measurement = c("SOIL_MOISTURE", "TEMPERATURE"),
                Sensor_height = c(NA, "-1500"), Sensor_length = NA, Sensor_shielding_type = NA))
  cases <- list(
    list("SCHEMA_LEVELS_VIOLATION", "Experiment_insitu"), list("SCHEMA_LEVELS_VIOLATION", "Unit"),
    list("SCHEMA_RANGE_VIOLATION", "Elevation"), list("SCHEMA_RANGE_VIOLATION", "Temporal_resolution"),
    list("SCHEMA_NUMERIC_INVALID", "Latitude"), list("LICENCE_NOT_ACCEPTED", "Licence"),
    list("MC_UNIT_MEASUREMENT_MISMATCH", "Unit"), list("MC_HEIGHT_MISSING", "Sensor_height"),
    list("SENSOR_HEIGHT_SUSPICIOUS_UNIT", "Sensor_height"), list("SENSOR_LENGTH_MISSING", "Sensor_length"),
    list("SENSOR_SHIELDING_TYPE_ADJUSTED", "Sensor_shielding_type"))
  txt <- unlist(lapply(cases, function(cs) unlist(lapply(1:2, function(r)
    yfl_line(cs[[1]], cs[[2]], r, k, severity = "MAJOR")))))
  txt <- txt[!is.na(txt)]
  expect_gt(length(txt), 15L)
  all <- paste(txt, collapse = "\n")
  expect_false(grepl("—|–", all))
  expect_false(grepl("\\bfire[sd]?\\b|\\breadings?\\b", all, ignore.case = TRUE))
  # "template" only as "the submission template".
  expect_false(grepl("template", gsub("submission template", "", all)))
  # Every number of four digits or more has its separator.
  expect_false(grepl("(^|[^0-9,.])[0-9]{4,}([^0-9,]|$)", gsub("[0-9]{1,3}(,[0-9]{3})+", "", all)))
  # The source of the lines has no em or en dash outside its comment lines.
  src <- test_path("..", "..", "R", "your_file_lines.R")
  skip_if_not(file.exists(src), "package sources not available")
  code <- readLines(src, warn = FALSE)
  code <- code[!grepl("^\\s*#", code)]
  expect_false(any(grepl("—|–", code)))
})
