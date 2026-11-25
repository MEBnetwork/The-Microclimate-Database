# =============================================================================
# your_file_lines.R
# Builds the line that the Your file panel (app_your_file.R) shows under "What
# we found" for each finding on a row. The column used to show the review
# workbook's per-row text, which is written for developers, e.g., "LOGGER_TYPE
# 'TMS5' -> 'TMS4' (pattern: ...)".
#
# .yf_lines() maps the records of one sheet to their lines. A record holds the
# code, severity, column, row and detail text of one finding on one row. A line
# is built from the facts that the checks hold in structured form, in this order
# of preference:
# - the record's own fields;
# - the cell of the sheet as sent;
# - the cell of the sheet as the check read it, after cleaning;
# - another cell of the same row;
# - the check's own result, e.g., the schema rules, the location results and the
#   lookup tables;
# - the check's own helper functions.
#
# The detail text of a record is parsed only where nothing else holds the fact,
# i.e., the range of a soil moisture sensor's measurements in
# SOIL_MOISTURE_UNIT_SUSPICIOUS. Each such parse is covered by a test in
# test-your-file-lines.R.
#
# A record whose line cannot be built gets NA, and the panel falls back to the
# review workbook's text for it (.yf_row_text). The fallbacks are counted and
# the payload carries them (attribute "fallbacks", .yf_fallbacks).
#
# Some findings write the finished line as the detail of their records, and the
# line builder returns that detail as it is (.YFL_AS_RECORDED).
# TODO: Use these lines in the review workbook too, which keeps its own texts
# for now.
# =============================================================================


# ---- small helpers ----------------------------------------------------------

# Numbers with a thousands separator, as text: 8000 -> "8,000", 0.0744 -> "0.0744".
# NA stays NA. Float noise is rounded away (10 significant digits).
#' @noRd
.yfl_big <- function(x) {
  n <- suppressWarnings(as.numeric(x))
  out <- rep(NA_character_, length(n))
  ok <- !is.na(n)
  out[ok] <- vapply(n[ok], function(z)
    format(signif(z, 10), big.mark = ",", scientific = FALSE, trim = TRUE,
           digits = 15, drop0trailing = TRUE), character(1))
  out
}

# "a", "a and b", "a, b and c" (and the same with "or").
#' @noRd
.yfl_list <- function(x, last = "and") {
  x <- x[!is.na(x) & nzchar(x)]
  if (length(x) <= 1L) return(paste(x))
  paste(paste(x[-length(x)], collapse = ", "), last, x[length(x)])
}

# TRUE where a cell holds no value: NA, blank, or the text "NA" or "N/A" typed
# in the cell.
#' @noRd
.yfl_blank <- function(x) {
  v <- toupper(trimws(as.character(x)))
  is.na(v) | !nzchar(v) | v %in% c("NA", "N/A")
}

# TRUE where a country code cell holds no value: NA or blank only. The text "NA"
# counts as a value here, because it is Namibia's country code, which the
# cleaning keeps in the COUNTRY_CODE column alone.
#' @noRd
.yfl_no_code <- function(x) {
  v <- trimws(as.character(x))
  is.na(v) | !nzchar(v)
}

# A measurement in words: SOIL_MOISTURE -> "soil moisture".
#' @noRd
.yfl_words <- function(meas) tolower(gsub("_", " ", trimws(as.character(meas))))

# The same with a capital: "Soil moisture".
#' @noRd
.yfl_cap <- function(w) paste0(toupper(substring(w, 1L, 1L)), substring(w, 2L))

# A number rounded the way a line shows it ("19.4 km"): thousands separators, at
# most `digits` decimals.
#' @noRd
.yfl_round <- function(x, digits = 1L) .yfl_big(round(suppressWarnings(as.numeric(x)), digits))


# ---- the context of one sheet ------------------------------------------------

# Everything a builder can reach for one sheet of one dataset. `txt` is the
# sheet as sent, with every column as text, and `cleaned` is the sheet as the
# checks read it, after cleaning. The environment also holds the location
# result, the schema's rules for the sheet, and the whole state of the check of
# the file (`state`). It is an environment so that values worked out once, e.g.,
# the cleaned sheet as text and the elevation scale, are kept for the next
# record of the same sheet.
# @param state   The state of the check of the file: the list that holds the
# results of every check (e.g., `geo_results`, `crossref_results`) and the
# schema.
# @param id      The dataset id.
# @param sheet   The sheet's name as sent.
# @param txt     The sheet as sent, as text (.yf_chr).
# @param cleaned The sheet as the checks read it, or NULL.
#' @noRd
.yfl_context <- function(state, id, sheet, txt, cleaned = NULL) {
  k <- new.env(parent = emptyenv())
  k$state <- state
  k$id <- id
  k$sheet <- sheet
  k$canon <- .canonical_sheet_name(sheet)
  k$txt <- txt
  k$nm <- normalise_colname(names(txt))
  k$cleaned <- if (is.data.frame(cleaned)) cleaned else NULL
  k$cl_nm <- if (is.data.frame(cleaned)) normalise_colname(names(cleaned)) else character(0)
  k$cl_txt <- NULL
  geo <- tryCatch(state$geo_results[[id]], error = function(e) NULL)
  k$geo <- if (is.list(geo) && is.null(geo$error)) geo else NULL
  k$rules <- tryCatch(state$schema$rules[[normalise_colname(sheet)]], error = function(e) NULL)
  k$cache <- new.env(parent = emptyenv())
  k
}

# One cell of the sheet as sent, as text; NA for a row or column that is not there.
#' @noRd
.yfl_sent <- function(k, row, col) {
  j <- match(normalise_colname(col), k$nm)
  if (is.na(j) || is.na(row) || row < 1L || row > nrow(k$txt)) return(NA_character_)
  k$txt[[j]][row]
}

# Is the column in the sheet as sent, and does any row give a value in it?
#' @noRd
.yfl_sent_has_values <- function(k, col) {
  j <- match(normalise_colname(col), k$nm)
  !is.na(j) && any(!.yfl_blank(k$txt[[j]]))
}

# The sheet as the checks read it, as text, worked out once.
#' @noRd
.yfl_cleaned_text <- function(k) {
  if (is.null(k$cl_txt) && is.data.frame(k$cleaned)) k$cl_txt <- .yf_chr(k$cleaned)
  k$cl_txt
}

# One cell of the sheet as the checks read it (after CLEAN), as text.
#' @noRd
.yfl_clean <- function(k, row, col) {
  j <- match(normalise_colname(col), k$cl_nm)
  if (is.na(j) || is.na(row) || row < 1L || row > nrow(k$cleaned)) return(NA_character_)
  .yfl_cleaned_text(k)[[j]][row]
}

# The measurement of a row as the checks read it ("SOIL_MOISTURE"), or NA.
#' @noRd
.yfl_meas <- function(k, row) {
  v <- .yfl_clean(k, row, "MICROCLIMATE_MEASUREMENT")
  if (.yfl_blank(v)) NA_character_ else toupper(trimws(v))
}

# The name of a country for its code: the location result's own name (the
# Natural Earth name, the same one the Findings card of the finding uses), else
# the report's name, else the code itself.
#' @noRd
.yfl_country <- function(k, code) .geo_country_label(k$geo, code)

# The country code of a row, upper-cased, as the location check read it (after
# cleaning), or NA when the row has none or the location check found no country
# code column. The column is the one in attribute `loc_cols` of the location
# result.
#' @noRd
.yfl_geo_cc <- function(k, row) {
  cc <- attr(k$geo, "loc_cols")[["cc"]]
  if (is.null(cc) || is.na(cc)) return(NA_character_)
  v <- .yfl_clean(k, row, cc)
  if (.yfl_no_code(v)) NA_character_ else toupper(trimws(v))
}


# ---- the pieces several builders share -------------------------------------------

# A range rule's bounds in words, with thousands separators: "between -435 and
# 8,000", "above 0 and at most 1,440", "1 or higher", "above 0", "100 or lower".
# NULL for a rule with no bounds.
#' @noRd
.yfl_bounds <- function(rule) {
  lo <- suppressWarnings(as.numeric(rule$min)[1]); hi <- suppressWarnings(as.numeric(rule$max)[1])
  if (length(lo) != 1L) lo <- NA_real_
  if (length(hi) != 1L) hi <- NA_real_
  excl <- isTRUE(rule$min_exclusive)
  b <- .yfl_big
  if (is.na(lo) && is.na(hi)) NULL
  else if (is.na(lo)) sprintf("%s or lower", b(hi))
  else if (is.na(hi)) { if (excl) sprintf("above %s", b(lo)) else sprintf("%s or higher", b(lo)) }
  else if (excl) sprintf("above %s and at most %s", b(lo), b(hi))
  else sprintf("between %s and %s", b(lo), b(hi))
}

# The unit that a range line gives after the bounds, by column. Only columns
# that have a unit are listed (EPSG and the date parts have none).
.YFL_RANGE_UNITS <- c(ELEVATION = "m", TEMPORAL_RESOLUTION = "minutes",
                      SENSOR_LENGTH = "cm", TIME_DIFFERENCE = "hours")

# The units a measurement is measured in, written as a list (e.g., "%, m3/m3 or
# Count" becomes "%, m³/m³ or Count", with the superscript the app uses for it).
#' @noRd
.yfl_units <- function(meas) {
  u <- .MEASUREMENT_UNITS[[meas]]
  if (is.null(u)) return(NULL)
  .yfl_list(gsub("m3/m3", "m³/m³", u, fixed = TRUE), "or")
}

# The sensor length lookup entry for the device and measurement of a row, or
# NULL when the device is not recognised, the row has no measurement, or the
# lookup has no entry. The entry holds, among others, `device_label`,
# `measurement` and `sensor_class`. The steps are those of
# validate_sensor_length(). The row's brand and type, as the check read them,
# are resolved to a device. The lookup keys are built from the device and the
# measurement, for the device's model first and then for its family.
#' @noRd
.yfl_sl_entry <- function(k, row) {
  brand <- .yfl_clean(k, row, .SL_BRAND_COL)
  type <- .yfl_clean(k, row, .SL_TYPE_COL)
  meas <- .yfl_clean(k, row, .SL_MEASUREMENT_COL)
  dev <- .sl_resolve_devices(brand, type)[[1L]]
  keys <- .sl_row_keys(dev, meas)
  if (all(is.na(keys))) return(NULL)
  lookup <- .load_sensor_length_lookup()
  for (key in keys) {
    entry <- lookup[[key]]
    if (!is.null(entry)) return(entry)
  }
  NULL
}

# Whether the floor of the spatial outlier check set its limit: TRUE or FALSE as
# the result says, from the `floor_applied` field of the check, found on the
# result or on its outliers. The answer is NULL when neither has the field (the
# check without the floor).
#' @noRd
.yfl_floor_applied <- function(so, oi) {
  for (x in list(so$floor_applied, oi$floor_applied))
    if (length(x) == 1L && !is.na(x)) return(isTRUE(as.logical(x)))
  NULL
}

# The habitat type of a row as the check read it, with its name and its highest
# sub-type: list(type, label, max) or NULL. The type names with a bracket of
# examples ("Rocky Areas (e.g., inland cliffs, mountain peaks)") are cut before it.
#' @noRd
.yfl_habitat <- function(k, row) {
  t <- .hb_parse_int(.yfl_clean(k, row, .HB_TYPE_COL))
  if (is.na(t)) return(NULL)
  entry <- .load_habitat_lookup()[[as.character(t)]]
  if (is.null(entry)) return(NULL)
  list(type = t, label = sub("[[:space:]]*\\(e\\.g\\..*$", "", entry$type_label),
       max = if (length(entry$valid_subs)) max(entry$valid_subs) else NA_integer_)
}

# The scale problem of the whole elevation column, as .el_scale_hit() finds it
# in the sheet as the check read it, with each row's country window. The result
# is list(factor, n_bad, frac_bad, frac_good_after), or NULL when there is none
# or the sheet has no elevation or country code column. `factor` is the smallest
# divisor that makes enough elevations plausible, and `frac_bad` is the share
# that is implausible as it is. Worked out once per sheet.
#' @noRd
.yfl_el_scale <- function(k) {
  if (!is.null(k$cache$el_scale)) return(k$cache$el_scale$value)
  hit <- NULL
  if (is.data.frame(k$cleaned)) {
    ei <- find_col(k$cleaned, .EL_VALUE_COL); ci <- find_col(k$cleaned, .EL_COUNTRY_COL)
    if (!is.na(ei) && !is.na(ci)) {
      el <- suppressWarnings(as.numeric(as.character(k$cleaned[[ei]])))
      keys <- toupper(trimws(ifelse(is.na(k$cleaned[[ci]]), "", as.character(k$cleaned[[ci]]))))
      hit <- .el_scale_hit(el, keys, .load_country_elevation())
    }
  }
  k$cache$el_scale <- list(value = hit)
  hit
}


# ---- the lines ----------------------------------------------------------------

# The findings whose records already carry the finished line as their detail.
# For these, the line is the detail as it is.
.YFL_AS_RECORDED <- c(
  "CROSSREF_RDI_MULTISENSOR_UNRESOLVED", "CROSSREF_PEOPLE_LINKAGE_INCOMPLETE",
  "METADATA_DATE_TS_MISMATCH", "CROSSREF_SPECIES_DATA_DECLARED_MISSING",
  "GEO_COUNTRY_CODE_ADJUSTED", "GEO_LONGITUDE_ADJUSTED",
  "CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META", "PEOPLE_LINKAGE_AUTOFILLED",
  "PEOPLE_LINKAGE_RECOVERED", "CROSSREF_DUPLICATE_META_ID",
  "CROSSREF_PEOPLE_META_ID_INVALID", "HABITAT_PAIR_INCOMPLETE",
  "METADATA_DATE_RECOVERED", "METADATA_DATE_BACKFILLED", "GEO_DECIMAL_ADJUSTED",
  "GEO_SWAP_ADJUSTED",
  # ORCIDs that were rewritten in the XXXX-XXXX-XXXX-XXXX form
  # (orcid_adjusted.R).
  "SCHEMA_ORCID_ADJUSTED",
  # Values that were read as another word of the submission template
  # (alias_adjusted_rows.R).
  "SCHEMA_ALIAS_ADJUSTED")

# One builder per finding code: function(r, k) -> the line, or NULL when it cannot
# be built. `r` is the record (code, severity, column, row, detail), `k` the
# context of its sheet (.yfl_context).
.YFL_BUILDERS <- list(

  # ---- group 1: the template checks, the licence, the logger type ---------------

  SCHEMA_LEVELS_VIOLATION = function(r, k) {
    col <- normalise_colname(r$column)
    vals <- as.character(k$rules[[col]]$values)
    vals <- vals[!is.na(vals) & nzchar(vals)]
    n <- length(vals)
    if (n < 2L) return(NULL)
    if (n > 40L)
      return(sprintf(paste("This is not one of the %s accepted options. The Allowed values",
                           "sheet of the review workbook lists them all."), .yfl_big(n)))
    if (identical(col, "MICROCLIMATE_MEASUREMENT"))
      return(sprintf(paste("This is not one of the %s accepted options, which are listed under",
                           "How to fix. If you measured something that is not on the list yet,",
                           "please contact the MDB team instead of choosing the nearest name on",
                           "the list."), .yfl_big(n)))
    if (n <= 6L)
      return(sprintf("The accepted options are %s.", .yfl_list(sprintf("'%s'", vals))))
    sprintf("This is not one of the %s accepted options. They are listed under How to fix.",
            .yfl_big(n))
  },

  SCHEMA_RANGE_VIOLATION = function(r, k) {
    col <- normalise_colname(r$column)
    bounds <- .yfl_bounds(k$rules[[col]])
    if (is.null(bounds)) return(NULL)
    cell <- trimws(.yfl_sent(k, r$row, r$column))
    if (.yfl_blank(cell)) return(NULL)
    unit <- unname(.YFL_RANGE_UNITS[col])
    must <- sprintf("It must be %s%s.", bounds, if (is.na(unit)) "" else paste0(" ", unit))
    if (is.na(suppressWarnings(as.numeric(cell))))
      paste("This is not a number.", must)
    else paste("This is outside the allowed range.", must)
  },

  SCHEMA_NUMERIC_INVALID = function(r, k)
    paste("This is not a plain number. The column takes numbers only, without units,",
          "symbols or other text."),

  SCHEMA_EMAIL_INVALID = function(r, k) "This is not a valid email address.",

  SCHEMA_ORCID_INVALID = function(r, k)
    paste("This is not an ORCID. An ORCID is four groups of four characters, separated by",
          "hyphens (XXXX-XXXX-XXXX-XXXX)."),

  # A DOI that is valid once the spaces at its ends are removed gets no line
  # when one of those spaces is not a plain one, e.g., a DOI with a no-break
  # space in front. The schema check no longer reports such a DOI as invalid
  # (check_doi() in validate_schema.R). If a record for one exists anyway, the
  # panel shows the review workbook's text for it.
  SCHEMA_DOI_INVALID = function(r, k) {
    cell <- .yfl_sent(k, r$row, r$column)
    if (.yfl_blank(cell)) return(NULL)
    # Every kind of space: the space character class, the no-break space, the
    # Unicode spaces and the byte order mark. They are written by code point so
    # that none is lost in an editor.
    space <- paste0("[[:space:]", intToUtf8(c(0xA0, 0x1680, 0x2000:0x200B, 0x202F, 0x205F, 0x3000, 0xFEFF)), "]")
    bare <- gsub(paste0("^", space, "+|", space, "+$"), "", cell)
    if (!identical(bare, trimws(cell)) &&
        grepl(.DOI_PATTERN, .strip_doi_url(bare))) return(NULL)
    if (grepl("^(https?://|www[.])", bare, ignore.case = TRUE))
      "This is a web address, not a DOI. A DOI looks like 10.1234/abc."
    else "This is not a DOI. A DOI looks like 10.1234/abc."
  },

  LICENCE_NOT_ACCEPTED = function(r, k) {
    cell <- .yfl_sent(k, r$row, r$column)
    if (.licence_blank(cell)) return("No licence is given. MDB accepts CC-BY, CC0 or C.")
    sprintf("Licence '%s' is not one MDB accepts (CC-BY, CC0 or C).", trimws(cell))
  },

  LOGGER_TYPE_CANONICALISED = function(r, k) {
    sent <- trimws(.yfl_sent(k, r$row, r$column))
    written <- trimws(.yfl_clean(k, r$row, r$column))
    if (.yfl_blank(sent) || .yfl_blank(written) || identical(sent, written)) return(NULL)
    sprintf("We changed %s to %s.", sent, written)
  },

  # ---- group 2: the microclimate and sensor checks -------------------------------

  MC_UNIT_MEASUREMENT_MISMATCH = function(r, k) {
    meas <- .yfl_meas(k, r$row)
    units <- if (is.na(meas)) NULL else .yfl_units(meas)
    if (is.null(units)) return(NULL)
    sprintf("%s is measured in %s, so this unit does not fit.",
            .yfl_cap(.yfl_words(meas)), units)
  },

  MC_UNIT_MISSING = function(r, k) {
    meas <- .yfl_meas(k, r$row)
    units <- if (is.na(meas)) NULL else .yfl_units(meas)
    if (is.null(units)) return(NULL)
    sprintf("This sensor has no unit. %s is measured in %s.", .yfl_cap(.yfl_words(meas)), units)
  },

  MC_HEIGHT_MISSING = function(r, k) {
    meas <- .yfl_meas(k, r$row)
    if (is.na(meas)) return(NULL)
    w <- .yfl_words(meas)
    if (!.yfl_sent_has_values(k, "SENSOR_HEIGHT"))
      return(sprintf(paste("Your sheet gives no SENSOR_HEIGHT for any row, and a %s sensor needs",
                           "one, in cm."), w))
    state <- .mc_height_state(.yfl_clean(k, r$row, "SENSOR_HEIGHT"))
    if (identical(state, "text"))
      sprintf("A %s sensor needs a SENSOR_HEIGHT that is a single number, in cm.", w)
    else if (identical(state, "blank"))
      sprintf("A %s sensor needs a SENSOR_HEIGHT in cm, and this one is empty.", w)
    else NULL
  },

  MC_HEIGHT_DOMAIN_MISMATCH = function(r, k) {
    meas <- .yfl_meas(k, r$row)
    dom <- if (is.na(meas)) NULL else .MEASUREMENT_HEIGHT_DOMAIN[[meas]]$domain
    if (is.null(dom) || !dom %in% c("below", "above")) return(NULL)
    sprintf("%s is measured %s the surface, so SENSOR_HEIGHT should be 0 cm or %s.",
            .yfl_cap(.yfl_words(meas)), dom, if (dom == "below") "lower" else "higher")
  },

  MC_TEMP_HEIGHT_MISMATCH = function(r, k) {
    descriptor <- trimws(.yfl_sent(k, r$row, "MICROCLIMATE_MEASUREMENT"))
    m <- .mc_match_temp_alias(descriptor)
    h <- suppressWarnings(as.numeric(.yfl_clean(k, r$row, "SENSOR_HEIGHT")))
    if (.yfl_blank(descriptor) || !isTRUE(m$matched) || is.na(h)) return(NULL)
    place <- switch(m$predicate_label, "below 0 cm" = "below the surface",
                    "above 0 cm" = "above the surface", "exactly 0 cm" = "at the surface", NULL)
    if (is.null(place)) return(NULL)
    sprintf(paste("MICROCLIMATE_MEASUREMENT says '%s', which is measured %s, but SENSOR_HEIGHT",
                  "is %s cm."), descriptor, place, .yfl_big(h))
  },

  SENSOR_HEIGHT_SUSPICIOUS_UNIT = function(r, k) {
    h <- abs(suppressWarnings(as.numeric(.yfl_clean(k, r$row, "SENSOR_HEIGHT"))))
    if (is.na(h)) return(NULL)
    if (h > .SH_UPPER_CM)
      "This is more than 1,000 cm above or below the surface, which looks like millimetres."
    else if (h > 0 && h < .SH_LOWER_CM)
      "This is less than 1 cm above or below the surface, which looks like metres."
    else NULL
  },

  SENSOR_LENGTH_MISSING = function(r, k) {
    if (!.yfl_sent_has_values(k, "SENSOR_LENGTH"))
      return(paste("Your sheet gives no SENSOR_LENGTH for any row, and a soil moisture sensor",
                   "needs one, in cm."))
    if (.sl_is_empty(.yfl_clean(k, r$row, "SENSOR_LENGTH")))
      "A soil moisture sensor measures over a length, so it needs a SENSOR_LENGTH in cm."
    else
      paste("A soil moisture sensor measures over a length, and we could not read a length",
            "from this value.")
  },

  SENSOR_LENGTH_UNEXPECTED = function(r, k) {
    e <- .yfl_sl_entry(k, r$row)
    if (is.null(e) || !identical(e$sensor_class, "point")) return(NULL)
    sprintf(paste("A %s measuring %s takes its measurement at a single point, so",
                  "SENSOR_LENGTH should be empty."), e$device_label, .yfl_words(e$measurement))
  },

  SENSOR_LENGTH_OUT_OF_RANGE = function(r, k) {
    e <- .yfl_sl_entry(k, r$row)
    if (is.null(e) || !identical(e$sensor_class, "spanning")) return(NULL)
    sprintf("This length is outside what we expect for a %s measuring %s.",
            e$device_label, .yfl_words(e$measurement))
  },

  SENSOR_LENGTH_INVALID_VALUE = function(r, k) "A length has to be more than 0 cm.",

  SENSOR_LENGTH_UNDETERMINED = function(r, k) {
    meas <- trimws(.yfl_sent(k, r$row, "MICROCLIMATE_MEASUREMENT"))
    if (.yfl_blank(meas))
      paste("We cannot tell whether this sensor needs a SENSOR_LENGTH, because its",
            "MICROCLIMATE_MEASUREMENT is empty.")
    else
      sprintf(paste("We cannot tell whether this sensor needs a SENSOR_LENGTH, because its",
                    "MICROCLIMATE_MEASUREMENT ('%s') is not on the accepted list."), meas)
  },

  SENSOR_SHIELDING_MISSING = function(r, k) {
    h <- suppressWarnings(as.numeric(.yfl_clean(k, r$row, "SENSOR_HEIGHT")))
    if (is.na(h)) return(NULL)
    sprintf(paste("This sensor is %s cm above the ground, so SENSOR_SHIELDING should say",
                  "whether it has a radiation shield."), .yfl_big(h))
  },

  SENSOR_SHIELDING_TYPE_MISSING = function(r, k)
    paste("SENSOR_SHIELDING says this sensor has a shield, but SENSOR_SHIELDING_TYPE is NA or",
          "empty. In the submission template, NA means no shield, so the two disagree."),

  SENSOR_SHIELDING_TYPE_UNEXPECTED = function(r, k)
    paste("SENSOR_SHIELDING says this sensor has no shield, but this value means a homemade",
          "shield, so the two disagree."),

  SENSOR_SHIELDING_TYPE_INVALID_VALUE = function(r, k)
    paste("We cannot read this value. The submission template asks for 'Yes' for a homemade",
          "shield and 'No' for a company-provided one."),

  SENSOR_SHIELDING_TYPE_ADJUSTED = function(r, k) {
    sent <- trimws(.yfl_sent(k, r$row, r$column))
    written <- toupper(trimws(.yfl_clean(k, r$row, r$column)))
    if (.yfl_blank(sent)) return(NULL)
    if (.yfl_blank(written))
      return(sprintf(paste("We wrote '%s' as NA, because SENSOR_SHIELDING says this sensor has no",
                           "shield, and the submission template writes NA for that."), sent))
    if (!written %in% c("YES", "NO")) return(NULL)
    sprintf("We wrote '%s' as '%s': %s is the answer for a %s shield.", sent, written, written,
            if (written == "YES") "homemade" else "company-provided")
  },

  # The range of the sensor's measurements is in the detail text of the record
  # (e.g., "range [466, 2907]") and nowhere else that the tab can reach. The
  # check's own function (.sm_classify_unit) and its thresholds say which case
  # it is.
  SOIL_MOISTURE_UNIT_SUSPICIOUS = function(r, k) {
    bucket <- .sm_classify_unit(.yfl_clean(k, r$row, "UNIT"))
    if (identical(bucket, "temperature"))
      return("This is a temperature unit, but this sensor measures soil moisture.")
    if (identical(bucket, "instruction"))
      return("This is the submission template's instruction text, not a unit.")
    if (identical(bucket, "unknown"))
      return("We do not know this unit for soil moisture. The usual ones are %, Count and m³/m³.")
    m <- regmatches(r$detail, regexec("\\(range \\[([^],]+), ([^]]+)\\]\\)", r$detail))[[1]]
    if (length(m) != 3L) return(NULL)
    lo <- suppressWarnings(as.numeric(m[2])); hi <- suppressWarnings(as.numeric(m[3]))
    if (is.na(lo) || is.na(hi)) return(NULL)
    run <- if (identical(lo, hi)) sprintf("All of this sensor's values are %s", .yfl_big(hi))
           else sprintf("This sensor's values run from %s to %s", .yfl_big(lo), .yfl_big(hi))
    if (identical(bucket, "percent") && hi > .SM_PERCENT_MAX_PLAUSIBLE)
      sprintf("%s, far above 100%%. They look like raw sensor counts.", run)
    else if (identical(bucket, "percent") && hi < .SM_PERCENT_MIN_FRACTION)
      sprintf("%s, which looks like a fraction (m³/m³), not a percentage.", run)
    else if (identical(bucket, "count") && hi < .SM_COUNT_MIN_EXPECTED_MAX)
      sprintf("%s, too low for raw counts. They look like percentages or fractions.", run)
    else if (identical(bucket, "fraction") && hi > .SM_FRACTION_MAX_PLAUSIBLE)
      sprintf(paste("%s, but a fraction (m³/m³) stays between 0 and 1. They look like",
                    "percentages or raw counts."), run)
    else NULL
  },

  # ---- group 3: cross-references, location, elevation, habitat, dates, time zone ----

  # The line is the text of the record, kept as it is.
  TS_DUPLICATE_SERIES = function(r, k) {
    d <- trimws(as.character(r$detail))
    if (is.na(d) || !nzchar(d)) NULL else d
  },

  # The line is the text of the record, kept as it is with a final full stop
  # added. The sentences that go with it already end in one.
  CROSSREF_RDI_NOT_IN_TIMESERIES = function(r, k) {
    d <- trimws(as.character(r$detail))
    if (is.na(d) || !nzchar(d)) return(NULL)
    if (grepl("[.]$", d)) d else paste0(d, ".")
  },

  GEO_COUNTRY_MISMATCH = function(r, k) {
    cm <- if (is.null(k$geo)) NULL else .geo_effective(k$geo, "country_match")
    declared <- .yfl_geo_cc(k, r$row)
    if (is.null(cm) || is.na(declared)) return(NULL)
    seen <- cm$per_row_detected[as.character(r$row)]
    if (!length(seen) || is.na(seen)) return(NULL)
    where <- sprintf("%s (%s)", .yfl_country(k, declared), declared)
    if (identical(unname(seen), "(no polygon match)"))
      sprintf(paste("The coordinates fall outside every country on our map (for example at sea),",
                    "but COUNTRY_CODE says %s."), where)
    else
      sprintf("The coordinates are in %s, but COUNTRY_CODE says %s.",
              .yfl_country(k, unname(seen)), where)
  },

  # The second sentence of the line names the limit in one of two ways: a limit
  # worked out from the spread of the sites, or the floor, the shortest distance
  # we treat as a possible error (10 km). The result says which in
  # `floor_applied`. A result without that field and with a limit of 0 comes
  # from the earlier version of the check, where most sites are at one place; it
  # gets the line that was used before the floor existed.
  GEO_SPATIAL_OUTLIER = function(r, k) {
    so <- if (is.null(k$geo)) NULL else .geo_effective(k$geo, "spatial_outliers")
    oi <- so$issues$outliers
    i <- match(r$row, oi$rows)
    if (is.null(oi) || is.na(i)) return(NULL)
    dist <- .yfl_round(oi$distances_km[i])
    limit <- suppressWarnings(as.numeric(oi$threshold_km)[1])
    if (is.na(dist) || is.na(limit)) return(NULL)
    floor_applied <- .yfl_floor_applied(so, oi)
    if (is.null(floor_applied) && limit == 0)
      return(sprintf("Most of your sites are at one place, and this one is %s km from it.", dist))
    first <- sprintf("This site is %s km from the centre of your sites.", dist)
    if (isTRUE(floor_applied))
      sprintf(paste("%s We flag sites farther than %s km, the shortest distance we treat as a",
                    "possible location error."), first, .yfl_round(limit))
    else
      sprintf(paste("%s We flag sites farther than %s km, a limit worked out from how far apart",
                    "your sites are."), first, .yfl_round(limit))
  },

  GEO_RANGE_VIOLATION = function(r, k) {
    rng <- if (is.null(k$geo)) NULL else .geo_effective(k$geo, "range")
    oor <- rng$issues$out_of_range
    if (is.null(rng)) return(NULL)
    lat <- r$row %in% oor$lat_rows
    lon <- r$row %in% oor$lon_rows
    zero <- r$row %in% rng$issues$zero_zero$rows
    out <- c(
      if (lat) "This latitude is outside -90 to 90, which cannot be a real location.",
      if (lon) paste("This longitude is outside -180 to 180. We could not match it to the country",
                     "in COUNTRY_CODE, so please check it."),
      if (zero) paste("LATITUDE and LONGITUDE are both 0, a likely placeholder for a missing",
                      "location."))
    if (length(out)) paste(out, collapse = " ") else NULL
  },

  # The simple rule marks the rows with a latitude outside -90 to 90; the
  # country test marks the rows that fit their country only when latitude and
  # longitude are swapped.
  GEO_LATLON_SWAP = function(r, k) {
    swap <- k$geo$latlon_swap
    if (r$row %in% swap$issues$heuristic$rows)
      return("A latitude has to be between -90 and 90, so LATITUDE and LONGITUDE look swapped.")
    if (r$row %in% swap$issues$polygon_test$rows) {
      declared <- .yfl_geo_cc(k, r$row)
      if (is.na(declared)) return(NULL)
      return(sprintf(paste("This site is inside %s (%s), the country in COUNTRY_CODE, only when",
                           "LATITUDE and LONGITUDE are swapped."),
                     .yfl_country(k, declared), declared))
    }
    NULL
  },

  ELEVATION_IMPLAUSIBLE_FOR_COUNTRY = function(r, k) {
    el <- suppressWarnings(as.numeric(.yfl_clean(k, r$row, .EL_VALUE_COL)))
    cc <- toupper(trimws(.yfl_clean(k, r$row, .EL_COUNTRY_COL)))
    tbl <- .load_country_elevation()
    w <- if (is.na(el) || .yfl_no_code(cc)) NULL else .el_window(cc, tbl)
    j <- match(cc, tbl$country_code)
    if (is.null(w) || is.na(j)) return(NULL)
    side <- if (el > w[2]) "above" else if (el < w[1]) "below" else return(NULL)
    sprintf("This is %s anything in %s (%s), whose land runs from %s m to %s m (%s to %s).",
            side, .yfl_country(k, cc), cc, .yfl_big(tbl$min_m[j]), .yfl_big(tbl$max_m[j]),
            tbl$lowest_point[j] %||% "its lowest point", tbl$highest_point[j] %||% "its highest point")
  },

  ELEVATION_SCALE_SUSPECTED = function(r, k) {
    hit <- .yfl_el_scale(k)
    el <- suppressWarnings(as.numeric(.yfl_clean(k, r$row, .EL_VALUE_COL)))
    if (is.null(hit) || is.na(el)) return(NULL)
    sprintf(paste("This elevation is possible on its own, but %s%% of the elevations in this",
                  "column are not. Divided by %s, they all make sense, so this one is probably",
                  "%s m."),
            format(round(100 * hit$frac_bad), trim = TRUE), .yfl_big(hit$factor),
            .yfl_big(round(el / hit$factor, 2)))
  },

  HABITAT_SUB_TYPE_MISSING = function(r, k) {
    h <- .yfl_habitat(k, r$row)
    if (is.null(h) || is.na(h$max)) return(NULL)
    sprintf("HABITAT_TYPE %d (%s) needs a HABITAT_SUB_TYPE from 1 to %d.", h$type, h$label, h$max)
  },

  HABITAT_SUB_TYPE_UNEXPECTED = function(r, k) {
    h <- .yfl_habitat(k, r$row)
    if (is.null(h)) return(NULL)
    sprintf("HABITAT_TYPE %d (%s) has no sub-types, so HABITAT_SUB_TYPE should be left empty.",
            h$type, h$label)
  },

  HABITAT_SUB_TYPE_MISMATCH = function(r, k) {
    h <- .yfl_habitat(k, r$row)
    if (is.null(h) || is.na(h$max)) return(NULL)
    sprintf("HABITAT_TYPE %d (%s) only accepts a HABITAT_SUB_TYPE from 1 to %d.",
            h$type, h$label, h$max)
  },

  # The record points at the six date columns.
  DATE_ORDER_INVALID = function(r, k) {
    one <- function(parts) {
      v <- vapply(parts, function(p) .do_to_int(.yfl_clean(k, r$row, p)), integer(1))
      if (anyNA(v)) NA_character_ else sprintf("%04d-%02d-%02d", v[1], v[2], v[3])
    }
    start <- one(.DO_START_COLS); end <- one(.DO_END_COLS)
    if (is.na(start) || is.na(end)) return(NULL)
    sprintf("END_DATE (%s) is earlier than START_DATE (%s).", end, start)
  },

  TIMEZONE_CROSS_REFERENCE_INCONSISTENT = function(r, k) {
    z <- .tz_parens_check(trimws(.yfl_sent(k, r$row, r$column)))
    if (!identical(z$status, "inconsistent")) return(NULL)
    sprintf(paste("%s is UTC%+g, but the brackets say UTC%+g. We left it as it is, because we",
                  "cannot tell which is right."), z$abbrev, z$expected, z$observed)
  },

  TIMEZONE_CROSS_REFERENCE_UNVERIFIABLE = function(r, k) {
    z <- .tz_parens_check(trimws(.yfl_sent(k, r$row, r$column)))
    if (identical(z$status, "unknown_abbrev"))
      sprintf(paste("We do not know the time zone abbreviation %s, so we could not check it",
                    "against the UTC offset in the brackets. We left it as it is."), z$abbrev)
    else if (identical(z$status, "unreadable_parens"))
      paste("We could not read the part in brackets as a UTC offset, so we could not check it",
            "against the abbreviation. We left it as it is.")
    else NULL
  },

  # ---- group 4: the findings that get rows ---------------------------------------

  # The rows of a repeated identifier: how many rows share it, and one sentence
  # for the kind of repeat (see campaign_split.R). Both come from the cases the
  # cross-reference check worked out (`dup_cases` in its result).
  CROSSREF_DUPLICATE_KEY = function(r, k) {
    case <- .yfl_dup_case(k, r$row)
    if (is.null(case)) return(NULL)
    first <- sprintf(paste("This Raw_data_identifier is on %s Metadata rows, so we cannot tell",
                           "which row its measurements belong to."), .yfl_big(case$n))
    then <- .yfl_dup_kind_line(case)
    if (is.null(then)) first else paste(first, then)
  }
)

# The case of CROSSREF_DUPLICATE_KEY that a row of the sheet belongs to, as
# list(n, group, empty, differ), or NULL. Here n is the number of rows in the
# case, group its kind, empty whether this row has no measurements in the file,
# and differ the columns in which the rows differ. The cases are those the check
# held when it worded the finding (`dup_cases`), and their row numbers are rows
# of the sheet it read.
#' @noRd
.yfl_dup_case <- function(k, row) {
  cases <- tryCatch(k$state$crossref_results[[k$id]]$dup_cases, error = function(e) NULL)
  for (cs in cases)
    if (row %in% cs$rows)
      return(list(n = length(cs$rows), group = cs$group,
                  empty = row %in% cs$empty, differ = cs$differ))
  NULL
}

# The sentence for the kind of a repeated identifier, or NULL.
#' @noRd
.yfl_dup_kind_line <- function(case) {
  if (isTRUE(case$empty)) return("This row has no measurements in the file.")
  switch(as.character(case$group),
    campaigns = "The dates follow each other, so it may be one logger used in several campaigns.",
    overlap = "The dates overlap, so these are probably two sensors.",
    same_dates = "The dates are the same, but other columns differ.",
    exact = "The meta_ids differ, but the rest of the row is the same.",
    no_dates = "A row has no complete start or end date.",
    spelling = "The time series sheet also writes the identifier another way.",
    # The line is the card group's own opening, without its count.
    shared_day = , outside = , no_time = , two_values = , two_sensors = , several_codes = {
      h <- .DUP_KEY_GROUPS[[as.character(case$group)]][["heading"]]
      h <- sub("[[:space:]]*\\(\\{n\\}\\):$", ".", h)
      if (identical(h, .DUP_KEY_GROUPS[[as.character(case$group)]][["heading"]])) NULL else h
    },
    NULL)
}


# ---- the entry point -------------------------------------------------------------

# The line of each record of one sheet, or NA where it cannot be built (the
# panel then shows the text it showed before).
# @param rec A data frame of records: flag_code, severity, column, row, detail.
# @param k   The sheet's context (.yfl_context).
# @return A character vector, one line (or NA) per record.
#' @noRd
.yf_lines <- function(rec, k) {
  n <- nrow(rec)
  out <- rep(NA_character_, n)
  for (i in seq_len(n)) {
    code <- as.character(rec$flag_code[i])
    r <- list(code = code, severity = as.character(rec$severity[i]),
              column = as.character(rec$column[i]), row = as.integer(rec$row[i]),
              detail = as.character(rec$detail[i]))
    line <- if (code %in% .YFL_AS_RECORDED) {
      d <- trimws(r$detail)
      if (is.na(d) || !nzchar(d)) NULL else d
    } else {
      f <- .YFL_BUILDERS[[code]]
      if (is.null(f)) NULL else tryCatch(f(r, k), error = function(e) NULL)
    }
    if (length(line) == 1L && !is.na(line) && nzchar(trimws(line))) out[i] <- trimws(line)
  }
  out
}

# Counts the fallbacks of a payload (records whose line could not be built), as
# a data frame with one row per code that has a record on a shown sheet. Its
# columns are code, records, lines (built) and fallbacks.
#' @noRd
.yf_fallbacks <- function(findings) {
  if (is.null(findings) || !nrow(findings))
    return(data.frame(code = character(0), records = integer(0), lines = integer(0),
                      fallbacks = integer(0), stringsAsFactors = FALSE))
  tb <- split(findings$built, findings$code)
  data.frame(code = names(tb), records = lengths(tb),
             lines = vapply(tb, function(x) sum(x), integer(1)),
             fallbacks = vapply(tb, function(x) sum(!x), integer(1)),
             stringsAsFactors = FALSE, row.names = NULL)
}
