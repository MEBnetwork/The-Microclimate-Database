# =============================================================================
# validate_value_range.R
#
# Checks timeseries measurements against the bounds that their measurement type
# physically allows.
#
# Temperature already has its own value checks (validate_temperature.R: range,
# flatline and spike). Without this check, every other measurement would have
# none, so a relative humidity of 400% or a negative one would pass without
# comment. This check is the table-driven counterpart for the rest of the
# vocabulary.
#
# It checks only what a measurement cannot be, not what would be surprising: 0
# to 100 for a percentage is physics, not judgement, and a submitter cannot
# argue with it. Plausibility bands, which can be argued about, are a separate
# question, and for most measurements there is too little data to calibrate
# them.
#
# ---------------------------------------------------------------------------
# WHAT THIS DOES NOT DO, DELIBERATELY
#
# It does not run without a declared unit: a bound means nothing until the unit
# of the numbers is known, and many soil moisture sensors declare no unit at
# all. A sensor whose UNIT is blank, or is not the unit the bound is written in,
# is skipped rather than guessed at.
#
# It does not recognise failure sentinels. A logger that failed to measure
# writes a code (e.g., -999, -273.2, or the less obvious -73.3, which is -99.9
# °F converted to °C), and such a code is an absent measurement, not an
# out-of-range one. For now, a sentinel outside a bound is reported as out of
# range. That is acceptable because this check covers one measurement only, so
# the noise is bounded, and RELATIVE_HUMIDITY is not where the sentinels live.
# TODO: Recognise failure sentinels, so that they are reported as absent
# measurements.
# =============================================================================


# What each measurement cannot be, and the unit the bound is written in.
#
# RELATIVE_HUMIDITY is the whole table for now, deliberately. It is one of the
# most common measurements, its unit is almost always "%" and never blank, and
# its bounds are a definition rather than something observed. Everything else
# either occurs rarely (e.g., wind, snow depth, gust) or needs bounds that are
# not settled. Soil moisture depends on which of three units is declared, and
# temperature is already covered by validate_temperature with bands that depend
# on where the sensor is placed.
#
# Adding an entry is meant to be the whole change. `units` lists every spelling
# the schema accepts for that bound; a sensor declaring anything else is
# skipped.
#' @noRd
.VALUE_BOUNDS <- list(
  RELATIVE_HUMIDITY = list(
    units = "%",
    min   = 0,
    max   = 100,
    # Saturation is 100% by definition. Field sensors report a little above it
    # in fog or at condensation, and manufacturers specify an accuracy of a few
    # percent. `tol` is the headroom added to both bounds, so that a measurement
    # of 100.8 is read as a wet sensor and one of 400 as a mistake.
    tol   = 5,
    label = "relative humidity"
  )
)

.VR_RDI_COL   <- "RAW_DATA_IDENTIFIER"
.VR_MEAS_COL  <- "MICROCLIMATE_MEASUREMENT"
.VR_UNIT_COL  <- "UNIT"
.VR_CODE_COL  <- "SENSOR_CODE"
.VR_SAMPLE_N  <- 5L


#' Validate timeseries values against their measurement's physical bounds
#'
#' @param sheets A named list of the dataset's sheets.
#' @param identifier The dataset identifier, for messages.
#' @return `list(flags = <data.frame>)`, flags empty when nothing is out of bounds.
#' @keywords internal
#' @noRd
validate_value_range <- function(sheets, identifier = NULL) {
  empty <- list(flags = data.frame())
  if (!is.list(sheets) || !length(sheets)) return(empty)

  md <- .vr_metadata(sheets)
  if (is.null(md)) return(empty)
  mi <- find_col(md, .VR_MEAS_COL)
  ri <- find_col(md, .VR_RDI_COL)
  ui <- find_col(md, .VR_UNIT_COL)
  if (is.na(mi) || is.na(ri)) return(empty)

  meas  <- toupper(trimws(as.character(md[[mi]])))
  rdis  <- as.character(md[[ri]])
  units <- if (is.na(ui)) rep(NA_character_, nrow(md)) else as.character(md[[ui]])

  flags <- list()
  for (m in names(.VALUE_BOUNDS)) {
    b <- .VALUE_BOUNDS[[m]]
    rows <- which(meas == m)
    if (!length(rows)) next
    # Only sensors whose declared unit is one the bound is written in are
    # checked. The others are counted, so the flag can say how much of the
    # measurement it could not check instead of quietly checking less than it
    # claims.
    ok <- rows[.vr_unit_ok(units[rows], b$units)]
    n_skipped <- length(rows) - length(ok)
    if (!length(ok)) next

    stat <- .vr_scan(sheets, md, unique(rdis[ok]), m, b)
    if (stat$n_out == 0L) next
    flags[[length(flags) + 1L]] <-
      .vr_flag(m, b, stat, n_sensors = length(unique(rdis[ok])),
               n_skipped = n_skipped)
  }
  if (!length(flags)) return(empty)
  list(flags = do.call(rbind, flags))
}


# Returns the Metadata sheet whatever the case of its name or the spaces around
# it, or NULL when there is none, or when it is not a data frame or has no rows.
#' @noRd
.vr_metadata <- function(sheets) {
  nms <- names(sheets)
  i <- which(grepl("^\\s*metadata\\s*$", nms, ignore.case = TRUE))
  if (!length(i)) return(NULL)
  d <- sheets[[i[1]]]
  if (!is.data.frame(d) || nrow(d) == 0L) return(NULL)
  d
}

# Is this declared unit one that the bound is written in? Case and whitespace
# are ignored. A blank unit is never accepted, on purpose.
#' @noRd
.vr_unit_ok <- function(declared, allowed) {
  u <- tolower(trimws(as.character(declared)))
  !is.na(u) & nzchar(u) & u %in% tolower(allowed)
}

# Finds the columns of a timeseries sheet that hold the measurements to check.
#
# The hard case is a wide sheet where one identifier covers several sensors in
# separate columns (e.g., a TMS-4's T1, T2 and T3 beside Soil_moisture).
# Checking humidity bounds against a temperature column would be nonsense. So
# when the Metadata sheet maps (identifier, column) to a measurement, that
# mapping is trusted. When it cannot, the column is used only if the sheet has a
# single value column (the long format, where the identifier already names the
# sensor). Any other column is skipped.
#
# This is the opposite default to validate_temperature, which keeps a column
# that the Metadata sheet does not map. That is safe there because most columns
# are temperature, but not here, where the measurement being checked is only a
# small share of the data.
#' @noRd
.vr_value_cols <- function(df, md, rdi_subset, measurement) {
  cols <- .temp_value_cols(df)
  if (!length(cols)) return(character(0))
  lookup <- .temp_sensor_measurement_lookup(md)
  keep <- character(0)
  for (cn in cols) {
    mapped <- unique(vapply(rdi_subset, function(r) lookup(r, cn), character(1)))
    mapped <- mapped[!is.na(mapped)]
    if (length(mapped)) {
      if (any(toupper(mapped) == measurement)) keep <- c(keep, cn)
    } else if (length(cols) == 1L) {
      keep <- c(keep, cn)
    }
  }
  keep
}

# Counts the measurements of the given RDIs that fall outside the bound (widened
# by `tol` on both sides), in the value columns that .vr_value_cols() picks, on
# every sheet except Metadata and People that has a Raw_data_identifier column.
# Returns the number of measurements checked, the number outside the bound, and
# a sample of up to .VR_SAMPLE_N values outside it.
#' @noRd
.vr_scan <- function(sheets, md, rdi_subset, measurement, b) {
  lo <- b$min - (b$tol %||% 0)
  hi <- b$max + (b$tol %||% 0)
  n_total <- 0L; n_out <- 0L; sample <- numeric(0)

  for (sname in names(sheets)) {
    df <- sheets[[sname]]
    if (!is.data.frame(df) || nrow(df) == 0L) next
    if (grepl("^\\s*(metadata|people)\\s*$", sname, ignore.case = TRUE)) next
    ridx <- find_col(df, .VR_RDI_COL)
    if (is.na(ridx)) next
    mask <- as.character(df[[ridx]]) %in% rdi_subset
    if (!any(mask)) next

    for (cn in .vr_value_cols(df, md, rdi_subset, measurement)) {
      v <- suppressWarnings(as.numeric(as.character(df[[cn]][mask])))
      v <- v[!is.na(v)]
      if (!length(v)) next
      bad <- v[v < lo | v > hi]
      n_total <- n_total + length(v)
      n_out   <- n_out + length(bad)
      if (length(bad))
        sample <- utils::head(unique(c(sample, sort(unique(bad)))), .VR_SAMPLE_N)
    }
  }
  list(n_total = n_total, n_out = n_out, sample = sample)
}

# Builds the flag for one measurement: what was found, which bound it was
# checked against, and how much of the measurement could not be checked.
#' @noRd
.vr_flag <- function(measurement, b, stat, n_sensors, n_skipped) {
  ex <- paste(format(stat$sample, trim = TRUE), collapse = ", ")
  pct <- if (stat$n_total > 0) 100 * stat$n_out / stat$n_total else 0
  desc <- sprintf(
    paste0("%d of %d %s measurement%s (%.2f%%) fall outside %g to %g %s, which is ",
           "the range the measurement can physically take. Values seen: %s."),
    stat$n_out, stat$n_total, b$label, if (stat$n_out == 1L) "" else "s",
    pct, b$min, b$max, b$units[1], ex)
  if (n_skipped > 0)
    desc <- paste0(desc, sprintf(
      " A further %d sensor%s could not be checked because %s unit is missing or is not %s.",
      n_skipped, if (n_skipped == 1L) "" else "s",
      if (n_skipped == 1L) "its" else "their", b$units[1]))

  make_flag(
    severity = "MAJOR",
    flag = "TS_VALUE_OUT_OF_RANGE",
    column = measurement,
    description = desc,
    suggestion = sprintf(
      paste0("Check the measurements for these %d sensor%s. A value outside %g to %g ",
             "usually means the unit is not what was declared, a decimal separator ",
             "was lost, or the logger wrote a code for a failed measurement rather than ",
             "a value."),
      n_sensors, if (n_sensors == 1L) "" else "s", b$min, b$max))
}
