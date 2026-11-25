# =============================================================================
# detect_unit.R
#
# The unit questions a submitter has to answer before their data can be
# published, and our best guess at each answer.
#
# Two states need a question:
#
#   blank         the UNIT cell is empty, or the sheet has no UNIT column. Load
#                 drops a column that is empty on every row.
#                 validate_microclimate reports a partly filled column as
#                 MC_UNIT_MISSING (Critical), and a column that is empty on
#                 every row is reported as SCHEMA_EMPTY_COLUMN.
#
#   contradiction the UNIT is a real unit but cannot measure the declared
#                 quantity, e.g., soil moisture in Celsius, humidity in
#                 Celsius or temperature in percent
#                 (MC_UNIT_MEASUREMENT_MISMATCH). The unit is how a reader
#                 interprets every measurement in the series, so a wrong one
#                 rescales the whole published record.
#
# A question covers a group of sensors, not a whole measurement or a whole
# submission, because the same measurement can have some sensors blank and
# others contradictory, which needs more than one question.
#
# The suggestion is only a suggestion. It is offered so the submitter recognises
# their own numbers rather than parsing a list of unit names, and it is never
# used as the answer. The value checks downstream run against the unit the
# submitter confirmed, so inferring a unit from the measurements and then
# validating the measurements against it would be circular and would test
# nothing.
# =============================================================================

.DU_MEAS_COL <- "MICROCLIMATE_MEASUREMENT"
.DU_UNIT_COL <- "UNIT"
.DU_RDI_COL  <- "RAW_DATA_IDENTIFIER"
.DU_SAMPLE_N <- 8L


#' Which unit questions does this submission raise?
#'
#' @param sheets Named list of the dataset's sheets.
#' @param identifier Dataset identifier (accepted for symmetry; unused).
#' @return A list of detections, each a list describing one group of sensors,
#'   what is wrong with their unit, what their values look like, and which unit
#'   we would suggest. Empty list when nothing needs asking.
#' @keywords internal
#' @noRd
detect_unit_confirmations <- function(sheets, identifier = NULL) {
  md <- .vr_metadata(sheets)
  if (is.null(md)) return(list())
  mi <- find_col(md, .DU_MEAS_COL)
  ri <- find_col(md, .DU_RDI_COL)
  if (is.na(mi) || is.na(ri)) return(list())
  ui <- find_col(md, .DU_UNIT_COL)

  # The measurement names are put into canonical form here instead of assuming
  # that the clean step has run. In the pipeline it has, so "Soil moisture" is
  # already SOIL_MOISTURE by the time this is called. But the app, or a spot
  # check, may pass raw sheets, and with the raw spelling no measurement would
  # match a unit rule, so nothing would be asked, which looks exactly like a
  # clean submission.
  meas  <- .du_key(md[[mi]])
  rdis  <- as.character(md[[ri]])
  units <- if (is.na(ui)) rep(NA_character_, nrow(md)) else as.character(md[[ui]])

  out <- list()
  for (m in unique(meas[!is.na(meas) & nzchar(meas)])) {
    allowed <- .MEASUREMENT_UNITS[[m]]
    # No rule for this measurement means no opinion about its unit. Failing open
    # keeps a new vocabulary entry from questioning every submission that uses it.
    if (is.null(allowed)) next
    rows <- which(meas == m)
    state <- vapply(units[rows], .du_state, character(1), allowed = allowed)
    for (st in c("blank", "contradiction")) {
      grp <- rows[state == st]
      if (!length(grp)) next
      vals <- .du_values(sheets, unique(rdis[grp]))
      out[[length(out) + 1L]] <- list(
        measurement = m,
        state       = st,
        rdis        = unique(rdis[grp]),
        n_sensors   = length(grp),
        declared    = unique(stats::na.omit(trimws(units[grp]))),
        allowed     = allowed,
        values      = vals,
        suggestion  = .du_suggest(m, allowed, vals),
        table       = .du_table(md, grp, mi, ui, ri, vals$per_sensor)
      )
    }
  }
  out
}


# Does this declared unit need a question? Gives "blank", "contradiction" or
# "ok", following .mc_unit_status ("missing", "mismatch" and "ok" or "skip").
#' @noRd
.du_state <- function(unit, allowed) {
  if (is.na(unit) || !nzchar(trimws(unit))) return("blank")
  u <- tolower(trimws(as.character(unit)))
  if (u %in% tolower(allowed)) return("ok")
  # A unit outside the schema's own vocabulary is already a blocking levels
  # violation with its own message; repeating it here would ask the submitter
  # to fix the same cell twice.
  if (!(u %in% tolower(.KNOWN_UNITS))) return("ok")
  "contradiction"
}


# What the affected sensors actually recorded. The submitter recognises their own
# numbers faster than they recognise a unit name, so this is what the card leads
# with.
#' @noRd
.du_values <- function(sheets, rdi_subset) {
  vals <- numeric(0); who <- character(0)
  # Whether any of these sensors appears in a timeseries sheet at all. A card
  # with no values uses this to say whether the sensors' identifiers are missing
  # from the timeseries, or their measurements could not be told apart (several
  # value columns).
  found <- FALSE
  # Why there are no values when the sensors are found: "columns" (several value
  # columns) or "no_numbers" (their measurements are blank or not numbers).
  why <- NA_character_
  for (sname in names(sheets)) {
    if (grepl("^\\s*(metadata|people)\\s*$", sname, ignore.case = TRUE)) next
    df <- sheets[[sname]]
    if (!is.data.frame(df) || nrow(df) == 0L) next
    ridx <- find_col(df, .DU_RDI_COL)
    if (is.na(ridx)) next
    mask <- as.character(df[[ridx]]) %in% rdi_subset
    if (!any(mask)) next
    found <- TRUE
    cols <- .temp_value_cols(df)
    if (length(cols) != 1L) {      # ambiguous which column belongs to which sensor
      why <- "columns"; next
    }
    v <- suppressWarnings(as.numeric(as.character(df[[cols]][mask])))
    keep <- !is.na(v)
    if (!any(keep) && is.na(why)) why <- "no_numbers"
    vals <- c(vals, v[keep])
    # The sensor each value came from is kept, so the card can show a range per
    # sensor as well as for the whole group. One overall range answers "what
    # scale is this". But a group range hides the one probe reading 2 when the
    # rest read 2000, and a submitter checking twelve sensors wants to see each
    # sensor's own rows.
    who  <- c(who, as.character(df[[ridx]])[mask][keep])
    if (length(vals) > 2e5) break  # a sample is plenty to judge a magnitude
  }
  if (!length(vals)) return(list(n = 0L, min = NA_real_, max = NA_real_,
                                 median = NA_real_, sample = numeric(0),
                                 per_sensor = NULL, found = found,
                                 why = if (found) why else NA_character_))
  per <- NULL
  if (length(who) == length(vals) && length(who)) {
    sp <- split(vals, who)
    per <- data.frame(
      Sensor = names(sp),
      lo = vapply(sp, min, numeric(1)),
      hi = vapply(sp, max, numeric(1)),
      avg = vapply(sp, mean, numeric(1)),
      n  = vapply(sp, length, integer(1)),
      stringsAsFactors = FALSE, row.names = NULL)
  }
  list(n = length(vals), min = min(vals), max = max(vals),
       median = stats::median(vals),
       sample = utils::head(unique(round(vals, 3)), .DU_SAMPLE_N),
       per_sensor = per, found = TRUE)
}


# Our best guess, and why, in words a submitter can check against their own file.
#
# For soil moisture this reuses validate_soil_moisture_unit's thresholds rather
# than inventing new ones, so the two cannot drift apart: that validator asks
# "does the declared unit match these values", and this asks the same question
# backwards.
#' @noRd
.du_suggest <- function(measurement, allowed, vals) {
  # Only one legal unit means there is nothing to infer, only to confirm.
  if (length(allowed) == 1L)
    return(list(unit = allowed, why = sprintf(
      "%s is only ever reported in %s.", .du_label(measurement, sentence = TRUE),
      allowed)))
  if (is.na(vals$max)) return(NULL)

  if (measurement == "SOIL_MOISTURE") {
    if (vals$max > .SM_PERCENT_MAX_PLAUSIBLE)
      return(list(unit = "Count", why = sprintf(
        paste("These values reach %s, far beyond any percentage. They look like",
              "the raw counts a TMS-4 style probe reports when no calibration",
              "has been applied."),
        format(round(vals$max), big.mark = ","))))
    if (vals$max <= .SM_PERCENT_MIN_FRACTION)
      return(list(unit = "m3/m3", why = sprintf(
        paste("These values top out at %s, so they look like volumetric water",
              "content as a fraction rather than a percentage."),
        format(round(vals$max, 3)))))
    return(list(unit = "%", why = sprintf(
      "These values run from %s to %s, which looks like a percentage.",
      format(round(vals$min, 1)), format(round(vals$max, 1)))))
  }

  if (measurement %in% c("TEMPERATURE", "DEW_POINT")) {
    # A suggestion is rarely made here, on purpose. Celsius and Fahrenheit
    # overlap across the whole range a field sensor plausibly reports. A series
    # running 12 to 28 is a mild Celsius site or a cold Fahrenheit one (-11 to
    # -2 C), and a series running -35 to 25 is either a cold Celsius site or a
    # very cold Fahrenheit one. The size of the measurements cannot settle it. A
    # confidently wrong suggestion could get a whole series published at the
    # wrong scale, so the only case worth offering is one that Celsius cannot
    # explain.
    if (vals$max > 60 && vals$max <= 150)
      return(list(unit = "FAHRENHEIT", why = sprintf(
        paste("These values reach %s, which is too warm for Celsius anywhere",
              "but a bare surface in full sun, so they may be Fahrenheit."),
        format(round(vals$max, 1)))))
    return(NULL)
  }
  NULL
}


# The measurement's name as a submitter would say it, in lower case. `sentence`
# capitalises the first letter for use at the start of a sentence. This is easy
# to miss: since the name is lower case everywhere else, a sentence that starts
# with it would read as a fragment.
#' @noRd
.du_label <- function(measurement, sentence = FALSE) {
  lab <- tolower(gsub("_", " ", measurement))
  if (isTRUE(sentence)) substr(lab, 1L, 1L) <- toupper(substr(lab, 1L, 1L))
  lab
}

# The canonical form of a measurement name as written: upper-cased, with spaces
# and punctuation turned into underscores, and the aliases below applied. This
# lets the detection work on raw sheets as well as cleaned ones. Most of the
# aliases are also in .LEVEL_ALIASES (clean_values.R), which the clean step
# uses; they are repeated here so a raw sheet does not need the clean step to
# have run. AIR_RELATIVE_HUMIDITY and AIR_PRESSURE are only here.
#' @noRd
.DU_ALIAS <- c(RH = "RELATIVE_HUMIDITY", AIR_RELATIVE_HUMIDITY = "RELATIVE_HUMIDITY",
               SOIL_WATER_CONTENT = "SOIL_MOISTURE", RAINFALL = "PRECIPITATION",
               AIR_PRESSURE = "ATMOSPHERIC_PRESSURE",
               DEW_POINT_TEMPERATURE = "DEW_POINT")
#' @noRd
.du_key <- function(x) {
  k <- toupper(trimws(as.character(x)))
  k <- gsub("[^A-Z0-9]+", "_", k)
  k <- sub("^_+|_+$", "", k)
  ifelse(k %in% names(.DU_ALIAS), .DU_ALIAS[k], k)
}


# A short table of the affected sensors for the card, capped so a submission with
# hundreds does not render hundreds of rows.
#' @noRd
.du_table <- function(md, rows, mi, ui, ri, per_sensor = NULL) {
  d <- data.frame(
    Sensor      = if (is.na(ri)) NA_character_ else as.character(md[[ri]][rows]),
    Measurement = as.character(md[[mi]][rows]),
    Unit        = if (is.na(ui)) NA_character_ else as.character(md[[ui]][rows]),
    stringsAsFactors = FALSE)
  d$Unit[is.na(d$Unit) | !nzchar(trimws(d$Unit))] <- "(empty)"
  # The logger as the file gives it (brand and type): a TMS-4 or an EM50 says a
  # lot about which unit soil moisture comes in. Left out when the file names no
  # logger, as on the height cards.
  bi <- find_col(md, .DH_BRAND_COL); ti <- find_col(md, .DH_TYPE_COL)
  part <- function(j) if (is.na(j)) rep("", length(rows)) else {
    v <- as.character(md[[j]][rows]); v[is.na(v)] <- ""; trimws(v) }
  logger <- trimws(paste(part(bi), part(ti)))
  if (any(nzchar(logger))) d <- cbind(d[1], Logger = logger, d[-1], stringsAsFactors = FALSE)
  # What each of these sensors recorded, on its own row. A summary line for the
  # whole group above the table would make the submitter match a range against
  # rows that do not carry it.
  if (!is.null(per_sensor) && nrow(per_sensor)) {
    i <- match(d$Sensor, per_sensor$Sensor)
    # With the average, so a sensor's typical value can be read off its row.
    d$Recorded <- ifelse(is.na(i), "-",
      sprintf("%s to %s, average %s", .du_num(per_sensor$lo[i]),
              .du_num(per_sensor$hi[i]), .du_num(signif(per_sensor$avg[i], 3))))
  }
  utils::head(d, .DU_SAMPLE_N)
}

# Readable at both ends of the range these columns span: soil-moisture raw counts
# run to four figures, a volumetric fraction to three decimals.
#' @noRd
.du_num <- function(x) {
  ifelse(is.na(x), "-",
         trimws(format(round(x, 3), trim = TRUE, scientific = FALSE,
                       drop0trailing = TRUE, big.mark = ",")))
}
