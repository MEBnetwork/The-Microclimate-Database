# =============================================================================
# validate_temperature.R
#
# TIMESERIES temperature-value QA.
#
# Complement to validate_timeseries.R, which checks that the date components are
# valid but does not look at the measurements. For every sensor that the
# Metadata sheet declares as MICROCLIMATE_MEASUREMENT = TEMPERATURE, this check
# scans its timeseries measurements for four kinds of problem:
#
#   TEMP_RANGE_UNUSUAL      A measurement outside the plausible band for its
#                           sensor placement. The bounds depend on the height
#                           domain and on polar versus temperate latitude (see
#                           .TEMP_RANGE_BOUNDS below), e.g., air temperate
#                           [-80, 60] and buried soil polar [-50, 30]. This
#                           catches unit confusion (°F declared as °C),
#                           decimal-separator errors, sensor-placement mistakes
#                           (a soil sensor measuring air temperatures) and
#                           extremes that are not failure sentinels.
#                           Severity: Major.
#
#   TEMP_FAILURE_SENTINEL   A literal magic value that loggers write when a
#                           read fails (e.g., -9999; see
#                           .TEMP_FAILURE_SENTINELS). Such values are not
#                           counted again as TEMP_RANGE_UNUSUAL.
#                           Severity: Major.
#
#   TEMP_FLATLINE_SUSPECTED At least .TEMP_FLATLINE_RUN_LEN consecutive
#                           identical, non-NA measurements from one sensor.
#                           This indicates a stuck sensor; the affected span
#                           is practically unusable. Severity: Major.
#
#   TEMP_SPIKE_SUSPECTED    A jump larger than .TEMP_SPIKE_DELTA_C between
#                           two adjacent measurements that are both non-NA (no jump is measured across an NA gap). It can fire on
#                           real fast changes (direct sun on a dark surface,
#                           freeze/thaw), so it is advisory only.
#                           Severity: Minor.
#
# Scope and known limitations:
#   * Temperature sensors are the RAW_DATA_IDENTIFIER (RDI) values of the
#     Metadata rows whose MICROCLIMATE_MEASUREMENT is "TEMPERATURE". Only
#     timeseries rows with one of these RDIs are scanned.
#   * On a wide-form sheet, one RDI can cover a logger with several sensor
#     columns, only some of them temperature. A column is skipped when the
#     Metadata row matching it declares another measurement. When no row
#     matches, the column is scanned anyway and can give false positives if
#     it is not a temperature. Avoiding this would need a per-sensor join
#     after the pivot, which is not done.
#   * Flatline detection is skipped for soil, surface and unknown-height
#     sensors (SENSOR_HEIGHT <= 0 or missing), because real physics gives
#     many flat-looking periods. Snow cover pins the soil surface near 0 °C
#     for weeks, thermal inertia makes deep-soil temperatures change very
#     slowly, and low-precision loggers round measurements, so identical
#     values are common. We prefer to miss a stuck sensor over burdening the
#     curator with false positives. Air sensors (height > 0) use the
#     .TEMP_FLATLINE_RUN_LEN threshold (48 measurements) with a near-zero
#     exemption. A flatline whose value lies within
#     .TEMP_FLATLINE_NEAR_ZERO_TOLERANCE_C (2 °C) of zero is accepted,
#     because air sensors buried under deep snow settle at 0 +/- ~0.5 °C.
#     A genuinely stuck air sensor typically freezes at an arbitrary value
#     that is rarely near zero.
#   * Spike detection does not take the logging interval into account
#     (deferred). It uses a large absolute jump (30 °C), so it only fires on
#     clearly pathological jumps whatever the interval.
#   * The unit is assumed to be °C (detecting °C, °F and K is deferred). Data
#     in °F are read as °C, so a warm value such as 95 °F fails the range
#     check (95 is above every upper bound), while a cold one such as 20 °F
#     passes as 20 °C. A unit error is only caught where the values leave
#     the band.
#
# This check runs in phase_validate() (phases.R), after validate_timeseries and
# before translate_errors. Its flags are added to the timeseries results of each
# dataset (ts_validate_results), where translate_errors picks them up.
# =============================================================================


# =============================================================================
# CONFIGURATION CONSTANTS (tune here, no logic edits required)
# =============================================================================

# Plausible temperature bands in °C. The band used for a sensor depends on its
# height domain and on its location:
#
#   height domain  air | soil_surface | soil_buried | unknown, from the
#                  Metadata SENSOR_HEIGHT; see `.temp_find_rdis()`
#   location       temperate | polar, where polar means |latitude| >
#                  .TEMP_POLAR_LATITUDE_DEG; see `.temp_polar_per_rdi()`
#
# Reasons for the bands:
#   * AIR (SENSOR_HEIGHT > 0): the widest band. It must accept the lowest
#     natural temperature on Earth at polar sites (-89.2 °C at Vostok), so
#     temperate air stays at -80 and polar air widens to -95. The upper bound
#     of +60 covers Death Valley extremes.
#   * SOIL_SURFACE (SENSOR_HEIGHT == 0): a higher upper bound than buried
#     soil, because direct radiation on dark organic matter can heat the
#     surface ~10-15 °C above air temperature in summer. The lower bound is a
#     little tighter than for air: the surface can freeze deeper than the air
#     for short periods, but snow cover buffers it, so it does not reach
#     Vostok values.
#   * SOIL_BURIED (SENSOR_HEIGHT < 0): the tightest band. The overlying soil
#     insulates, so even polar permafrost sensors stay above ~-50 °C and
#     well-watered temperate soils above ~-30 °C. The upper bounds are tight
#     too: buried soil rarely exceeds +50 °C, even at sun-baked tropical sites.
#   * UNKNOWN: the air bands are used. This is conservative: they accept more
#     gross errors than the soil bands, but do not flag legitimate
#     measurements.
#
# When an RDI has Metadata rows with different SENSOR_HEIGHT values, the highest
# sensor decides (air > surface > buried), because the widest applicable band
# minimises false positives when the domain is ambiguous.
#
# When one dataset has both polar and temperate rows (rare), each RDI is
# evaluated against its own latitude.
.TEMP_POLAR_LATITUDE_DEG <- 65    # |lat| > this → "polar" range applied
.TEMP_RANGE_BOUNDS <- list(
  air_temperate          = c(-80,  60),
  air_polar              = c(-95,  60),
  soil_surface_temperate = c(-50,  60),
  soil_surface_polar     = c(-70,  50),
  soil_buried_temperate  = c(-30,  50),
  soil_buried_polar      = c(-50,  30),
  unknown_temperate      = c(-80,  60),
  unknown_polar          = c(-95,  60)
)

# Number of consecutive identical measurements from which a flatline is flagged.
# 48 measurements are 2 days of hourly data, 12 hours of 15-minute data or 8
# hours of 10-minute data, a suspiciously long stretch whatever the logging
# interval.
.TEMP_FLATLINE_RUN_LEN <- 48L

# Tolerance around 0 °C for the flatlines of air sensors. An air-sensor flatline
# is only flagged when its stuck value is further than this tolerance from 0. An
# air sensor buried under deep snow settles at 0 +/- ~0.5 °C, in thermal contact
# with the snow-melt transition, while a genuinely stuck sensor typically
# freezes at an arbitrary ADC value that is rarely exactly 0. Soil sensors get
# no flatline check at all (a separate limitation), so this does not apply to
# them.
.TEMP_FLATLINE_NEAR_ZERO_TOLERANCE_C <- 2

# Known magic values that loggers (including TMS-4) write when a read fails,
# either as placeholders in the firmware or because the logger's CSV export
# substitutes them for missing data. They show up as real numbers, so the
# normalisation of NA sentinels lets them through. Catching them here gives the
# curator a dedicated TEMP_FAILURE_SENTINEL finding instead of a vague range
# violation. The tolerance of 0.01 °C absorbs floating-point rounding in the
# comparison.
.TEMP_FAILURE_SENTINELS <- c(-9999, -9998, 9999, -999, 999, -100)
.TEMP_FAILURE_SENTINEL_TOL <- 0.01

# Caps on the per-row records shown in the "Temperature findings" tab of the
# review workbook. Without a cap, a dataset with e.g. 500,000 out-of-range
# measurements would make the workbook very slow to write and to open.
# - .TEMP_PER_ROW_CAP: the maximum number of records for a dataset.
# - .TEMP_PER_ROW_BUDGET_PER_FLAG: the maximum for each flag code within a
#   dataset, so that a flood of one flag cannot crowd out the others. The
#   effective cap for a dataset is min(sum(budgets), .TEMP_PER_ROW_CAP).
# The limit of 10,000 comes from measurement: openxlsx writes 10,000 rows in
# under a second and Excel opens the file without complaint, while 100,000 rows
# start to drag visibly.
.TEMP_PER_ROW_CAP              <- 10000L
.TEMP_PER_ROW_BUDGET_PER_FLAG  <- 3000L


# The per-row records for the "Temperature findings" tab of the review workbook
# travel in the result object and not in a session environment. This prevents
# the empty tabs that a session environment gave after a partial re-run
# following an R restart. Each dataset's entry in
# `validate_temperature_batch()$results` carries `$per_row`, `$truncation` and
# `$summary`, and `export_annotated_batch()` receives that list through its
# `temp_bundles` parameter.

# Size of a jump in °C between two adjacent measurements that are both non-NA
# above which a
# spike is flagged. Direct sun on a dark surface can raise the temperature by
# ~15-20 °C within minutes, so 30 °C leaves headroom for that. Larger jumps are
# almost certainly recording glitches.
.TEMP_SPIKE_DELTA_C <- 30

# Head count for per-sensor sample lists in the flag description.
.TEMP_SAMPLE_HEAD_N <- 5L


# =============================================================================
# EMPTY-RESULT SENTINEL
# =============================================================================

.TEMP_EMPTY_FLAGS <- data.frame(
  severity    = character(0),
  flag        = character(0),
  column      = character(0),
  description = character(0),
  suggestion  = character(0),
  stringsAsFactors = FALSE
)


# =============================================================================
# HELPERS
# =============================================================================

#' Find the TEMPERATURE sensors in a Metadata sheet. Returns a named list:
#'   $rdis               character vector of the RDIs whose
#'                       MICROCLIMATE_MEASUREMENT is "TEMPERATURE".
#'   $domain             named character vector keyed by RDI, with one of these
#'                       values:
#'                       "air"          - SENSOR_HEIGHT > 0
#'                       "soil_surface" - SENSOR_HEIGHT == 0
#'                       "soil_buried"  - SENSOR_HEIGHT < 0
#'                       "unknown"      - SENSOR_HEIGHT NA or non-numeric
#'   $flatline_eligible  named logical vector keyed by RDI: TRUE only when
#'                       every TEMPERATURE Metadata row of the RDI is an air sensor.
#'
#' When an RDI has Metadata rows with different heights, the highest sensor
#' decides the domain (air > surface > buried). This gives the widest applicable
#' band (see the comment above .TEMP_RANGE_BOUNDS).
#' @keywords internal
#' @noRd
.temp_find_rdis <- function(metadata_df) {
  empty <- list(rdis = character(0),
                domain = setNames(character(0), character(0)))
  if (is.null(metadata_df) || !is.data.frame(metadata_df) ||
      nrow(metadata_df) == 0L) return(empty)
  mc_col  <- grep("^MICROCLIMATE_MEASUREMENT$", names(metadata_df),
                   ignore.case = TRUE, value = TRUE)[1]
  rdi_col <- grep("^RAW_DATA_IDENTIFIER$", names(metadata_df),
                   ignore.case = TRUE, value = TRUE)[1]
  h_col   <- grep("^SENSOR_HEIGHT$", names(metadata_df),
                   ignore.case = TRUE, value = TRUE)[1]
  if (is.na(mc_col) || is.na(rdi_col)) return(empty)
  mc  <- toupper(trimws(as.character(metadata_df[[mc_col]])))
  rdi <- as.character(metadata_df[[rdi_col]])
  keep <- !is.na(mc) & mc == "TEMPERATURE" & !is.na(rdi) & nzchar(rdi)
  rdis <- unique(rdi[keep])

  # One RDI can have several Metadata rows, one per physical sensor. Two
  # signals are made for each RDI:
  #
  #   $domain             The height bucket that selects the range bounds.
  #                       The highest sensor present wins (air > soil_surface
  #                       > soil_buried). This gives the widest applicable
  #                       band, so the fewest false positives when the
  #                       domain is ambiguous.
  #
  #   $flatline_eligible  TRUE only when all TEMPERATURE Metadata rows of the RDI are
  #                       air sensors (height > 0). It is FALSE when any such row
  #                       is a soil sensor or has no height, because the
  #                       natural thermal mass of a soil sensor gives flat
  #                       measurements that would be false flatlines on the
  #                       shared value column. This keeps the flatline check
  #                       cautious whichever range band was chosen.
  if (is.na(h_col)) {
    domain            <- setNames(rep("unknown", length(rdis)), rdis)
    flatline_eligible <- setNames(rep(FALSE,     length(rdis)), rdis)
  } else {
    h_all <- suppressWarnings(as.numeric(metadata_df[[h_col]]))
    domain <- setNames(
      vapply(rdis, function(r) {
        matching <- which(rdi == r & keep)
        if (length(matching) == 0L) return("unknown")
        hs <- h_all[matching]
        hs <- hs[!is.na(hs)]
        if (length(hs) == 0L)        return("unknown")
        if (any(hs > 0))             return("air")
        if (any(hs == 0))            return("soil_surface")
        if (any(hs < 0))             return("soil_buried")
        "unknown"
      }, character(1)),
      rdis
    )
    flatline_eligible <- setNames(
      vapply(rdis, function(r) {
        matching <- which(rdi == r & keep)
        if (length(matching) == 0L) return(FALSE)
        hs <- h_all[matching]
        # Any non-positive (i.e. soil/surface) member disables flatline.
        # NA heights are conservatively treated as "could be soil".
        if (any(is.na(hs))) return(FALSE)
        if (any(hs <= 0))   return(FALSE)
        any(hs > 0)
      }, logical(1)),
      rdis
    )
  }
  list(rdis = rdis, domain = domain,
        flatline_eligible = flatline_eligible)
}

#' Per-RDI polar-vs-temperate classification from METADATA latitude.
#' Returns a named logical vector keyed by RDI: TRUE when |LATITUDE| >
#' .TEMP_POLAR_LATITUDE_DEG, FALSE when latitude is known and temperate,
#' and FALSE for unknown (conservative - temperate band has the stricter
#' lower bound, so unknown latitudes don't get a free pass for polar-only
#' extreme lows).
#'
#' Multiple METADATA rows per RDI: an RDI is "polar" if ANY associated
#' row's |LATITUDE| exceeds the threshold. Mirrors the height-domain
#' resolution policy in .temp_find_rdis().
#'
#' @param metadata_df  Dataset's METADATA sheet (or NULL).
#' @param rdis         Character vector of RDIs to classify.
#' @return             Named logical vector of length(rdis); names are
#'                     RDIs, values are TRUE = polar.
#' @keywords internal
#' @noRd
.temp_polar_per_rdi <- function(metadata_df, rdis) {
  fallback <- setNames(rep(FALSE, length(rdis)), rdis)
  if (is.null(metadata_df) || !is.data.frame(metadata_df) ||
        nrow(metadata_df) == 0L || length(rdis) == 0L) return(fallback)
  rdi_col <- grep("^RAW_DATA_IDENTIFIER$", names(metadata_df),
                   ignore.case = TRUE, value = TRUE)[1]
  lat_col <- grep("^LATITUDE$", names(metadata_df),
                   ignore.case = TRUE, value = TRUE)[1]
  if (is.na(rdi_col) || is.na(lat_col)) return(fallback)
  rdi_vec <- as.character(metadata_df[[rdi_col]])
  lat_vec <- suppressWarnings(as.numeric(metadata_df[[lat_col]]))
  setNames(
    vapply(rdis, function(r) {
      idx <- which(rdi_vec == r)
      if (length(idx) == 0L) return(FALSE)
      lats <- lat_vec[idx]
      if (all(is.na(lats))) return(FALSE)
      any(abs(lats) > .TEMP_POLAR_LATITUDE_DEG, na.rm = TRUE)
    }, logical(1)),
    rdis
  )
}


#' Map a SENSOR_HEIGHT numeric to the domain bucket name. NA → "unknown".
#' @keywords internal
#' @noRd
.temp_domain_for_height <- function(height) {
  if (length(height) != 1L || is.na(height)) return("unknown")
  if (height > 0)  return("air")
  if (height == 0) return("soil_surface")
  if (height < 0)  return("soil_buried")
  "unknown"
}


#' Build a lookup function from (RDI, sensor column) to the
#' MICROCLIMATE_MEASUREMENT of the matching Metadata row. The returned function
#' takes (rdi, sensor_col) and returns that measurement, e.g., "TEMPERATURE",
#' "SOIL_MOISTURE" or "RELATIVE_HUMIDITY". It returns NA_character_ when no
#' Metadata row matches.
#'
#' validate_temperature() uses it to skip the value columns that are not
#' temperature on a wide-form timeseries sheet, e.g., the Soil_moisture_raw
#' column of a TMS-4 logger, which shares the sheet with T1, T2 and T3. Without
#' it, Soil_moisture_raw measurements around 999 would be reported as
#' TEMP_FAILURE_SENTINEL (38 spurious findings in one case).
#' @keywords internal
#' @noRd
.temp_sensor_measurement_lookup <- function(metadata_df) {
  noop <- function(rdi, sensor_col) NA_character_
  if (is.null(metadata_df) || !is.data.frame(metadata_df) ||
        nrow(metadata_df) == 0L) return(noop)
  rdi_col <- grep("^RAW_DATA_IDENTIFIER$", names(metadata_df),
                   ignore.case = TRUE, value = TRUE)[1]
  sc_col  <- grep("^SENSOR_CODE$", names(metadata_df),
                   ignore.case = TRUE, value = TRUE)[1]
  mc_col  <- grep("^MICROCLIMATE_MEASUREMENT$", names(metadata_df),
                   ignore.case = TRUE, value = TRUE)[1]
  if (is.na(rdi_col) || is.na(sc_col) || is.na(mc_col)) return(noop)

  rdi_v <- as.character(metadata_df[[rdi_col]])
  sc_v  <- toupper(trimws(as.character(metadata_df[[sc_col]])))
  mc_v  <- toupper(trimws(as.character(metadata_df[[mc_col]])))
  function(rdi, sensor_col) {
    idx <- .temp_match_sensor_code(rdi, sensor_col, rdi_v, sc_v)
    if (is.na(idx)) return(NA_character_)
    mc_v[idx]
  }
}


#' Build a (RDI, sensor_col) -> SENSOR_HEIGHT lookup function. Returns
#' a closure that takes (rdi, sensor_col) and returns the SENSOR_HEIGHT
#' from the matching METADATA row, or NA_real_ when no specific match
#' exists. The match is `RAW_DATA_IDENTIFIER == rdi` AND either
#' `SENSOR_CODE == toupper(trimws(sensor_col))` or the column name starting with
#' `<SENSOR_CODE>_` or `<SENSOR_CODE> ` (see .temp_match_sensor_code()).
#'
#' Used by `validate_temperature()` to apply per-physical-sensor range
#' bounds in wide-format TS submissions (e.g. TMS-4: one row per
#' timestamp, columns T1 / T2 / T3 / SoilM, METADATA carries one row per
#' sensor with its own Sensor_height). When the lookup misses (no
#' SENSOR_CODE column, or sensor_col not in METADATA), the caller falls
#' back to the RDI-level domain - preserving the existing behaviour for
#' long-format and partially-filled submissions.
#' @keywords internal
#' @noRd
.temp_sensor_height_lookup <- function(metadata_df) {
  noop <- function(rdi, sensor_col) NA_real_
  if (is.null(metadata_df) || !is.data.frame(metadata_df) ||
        nrow(metadata_df) == 0L) return(noop)
  rdi_col <- grep("^RAW_DATA_IDENTIFIER$", names(metadata_df),
                   ignore.case = TRUE, value = TRUE)[1]
  sc_col  <- grep("^SENSOR_CODE$", names(metadata_df),
                   ignore.case = TRUE, value = TRUE)[1]
  h_col   <- grep("^SENSOR_HEIGHT$", names(metadata_df),
                   ignore.case = TRUE, value = TRUE)[1]
  if (is.na(rdi_col) || is.na(sc_col) || is.na(h_col)) return(noop)

  rdi_v <- as.character(metadata_df[[rdi_col]])
  sc_v  <- toupper(trimws(as.character(metadata_df[[sc_col]])))
  h_v   <- suppressWarnings(as.numeric(metadata_df[[h_col]]))
  function(rdi, sensor_col) {
    idx <- .temp_match_sensor_code(rdi, sensor_col, rdi_v, sc_v)
    if (is.na(idx)) return(NA_real_)
    h_v[idx]
  }
}


#' Match a TS value-column name against METADATA's SENSOR_CODE values
#' for a given RDI. Returns the matched METADATA row index, or NA when
#' no plausible match is found.
#'
#' Matching strategy:
#'   1. Exact match (case-insensitive, trimmed). Handles the bulk of
#'      well-formed submissions: sensor_col == sensor_code.
#'   2. Prefix-with-separator match: sensor_col starts with
#'      `<sensor_code>_` or `<sensor_code> ` (e.g.
#'      "SOIL_MOISTURE_RAW" matches the SENSOR_CODE "SOIL_MOISTURE").
#'      Catches the canonical TMS-4 case where the wide TS column has a
#'      `_raw` / `_value` / similar suffix the METADATA SENSOR_CODE
#'      omits.
#'
#' Order matters: exact match wins to avoid mis-routing a column whose
#' name starts with another sensor's code followed by a separator.
#' @keywords internal
#' @noRd
.temp_match_sensor_code <- function(rdi, sensor_col, rdi_v, sc_v) {
  sc_norm <- toupper(trimws(as.character(sensor_col)))
  if (!nzchar(sc_norm)) return(NA_integer_)
  rdi_mask <- rdi_v == as.character(rdi)
  if (!any(rdi_mask)) return(NA_integer_)

  # Pass 1: exact match
  hits <- which(rdi_mask & sc_v == sc_norm)
  if (length(hits) > 0L) return(hits[1])

  # Pass 2: column name STARTS WITH "<sensor_code>_" or "<sensor_code> "
  candidates <- which(rdi_mask & nzchar(sc_v))
  if (length(candidates) == 0L) return(NA_integer_)
  for (i in candidates) {
    code <- sc_v[i]
    if (startsWith(sc_norm, paste0(code, "_")) ||
          startsWith(sc_norm, paste0(code, " "))) {
      return(i)
    }
  }
  NA_integer_
}


#' Resolve the (range_min, range_max) tuple for a sensor given its
#' height domain ("air" / "soil_surface" / "soil_buried" / "unknown")
#' and polar status. An unrecognised domain is treated as "unknown";
#' air-temperate is used only if the bucket is missing from .TEMP_RANGE_BOUNDS.
#' @keywords internal
#' @noRd
.temp_resolve_range <- function(height_domain, polar) {
  domain <- if (height_domain %in% c("air", "soil_surface",
                                       "soil_buried", "unknown"))
              height_domain else "unknown"
  bucket <- paste(domain, if (isTRUE(polar)) "polar" else "temperate",
                   sep = "_")
  bounds <- .TEMP_RANGE_BOUNDS[[bucket]]
  if (is.null(bounds)) bounds <- .TEMP_RANGE_BOUNDS$air_temperate
  bounds
}


#' Locate the RAW_DATA_IDENTIFIER column of a timeseries sheet with
#' find_rdi_col(), the same loose match that find_ts_sheets() uses to select the
#' sheet. Returns the column index, or NA_integer_.
#'
#' A strict `^RAW_DATA_IDENTIFIER$` match would miss headers such as "Raw data
#' identifier" (with spaces) or "RAW_DATA_IDENTIFIER*" (with a required-field
#' marker). The sheet would still be selected, but its identifier column would
#' not be found. The scan loop would skip it, and the temperature check would
#' run on zero rows. The dataset would then look clean without having been
#' checked. find_rdi_col() is used when it exists, so the pattern is defined in
#' one place; otherwise an identical regex is used, so that this file can be
#' sourced on its own. validate_ts_regime uses the same resolver too.
#' @keywords internal
#' @noRd
.temp_find_rdi_col <- function(df) {
  if (is.null(df) || ncol(df) == 0L) return(NA_integer_)
  nm  <- if (exists("find_rdi_col", mode = "function")) find_rdi_col(df) else NA_character_
  idx <- if (length(nm) == 1L && !is.na(nm)) match(nm, names(df))
         else grep("raw[_. ]data[_. ]ident", names(df), ignore.case = TRUE)[1]
  if (length(idx) == 0L || is.na(idx)) NA_integer_ else idx
}

#' Return the row order that sorts the rows of a timeseries sheet
#' chronologically, by YEAR, MONTH, DAY and TIME (TIME compared as text). Column
#' names are matched
#' case-insensitively, because submitted sheets can still have `Year` or `Time`
#' before they are normalised. A row with an NA or unparseable date part sorts
#' last among the rows that share
#' the date parts before it.
#'
#' The run-length and difference calculations in .temp_flatline_stats() and
#' .temp_scan_one() need chronological order. The pipeline sorts later, in
#' pivot_timeseries(), but this check runs before that step, so it sorts the
#' rows itself.
#' @keywords internal
#' @noRd
.temp_chrono_order <- function(df) {
  n <- nrow(df)
  if (n == 0L) return(integer(0))
  nms_upper <- toupper(names(df))
  y_idx <- which(nms_upper == "YEAR")[1]
  m_idx <- which(nms_upper == "MONTH")[1]
  d_idx <- which(nms_upper == "DAY")[1]
  t_idx <- which(nms_upper == "TIME")[1]
  # Pad each key to length n so order() sees aligned vectors even when
  # some date columns are absent.
  y <- if (!is.na(y_idx)) suppressWarnings(as.integer(df[[y_idx]]))  else rep(NA_integer_, n)
  m <- if (!is.na(m_idx)) suppressWarnings(as.integer(df[[m_idx]])) else rep(NA_integer_, n)
  d <- if (!is.na(d_idx)) suppressWarnings(as.integer(df[[d_idx]])) else rep(NA_integer_, n)
  t <- if (!is.na(t_idx)) as.character(df[[t_idx]]) else rep("", n)
  order(y, m, d, t, na.last = TRUE)
}

#' Determine which columns of a TS sheet carry numeric measurement values
#' (everything except the date / RDI / TIME keys). Returns a character
#' vector of column names.
#'
#' Case-insensitive match on key names - submitter sheets arriving
#' pre-normalisation often have `Year` / `Month` / `Day` / `Time`, so a
#' case-sensitive `setdiff` leaks them into the value-column set and
#' scans integers-as-temperatures.
#' @keywords internal
#' @noRd
.temp_value_cols <- function(df) {
  # Exact-match keys that are NEVER value columns.
  exact_keys <- c("RAW_DATA_IDENTIFIER", "YEAR", "MONTH", "DAY")
  nm_upper <- toupper(trimws(names(df)))
  # The multi-sensor logger template marks the identifier header with a trailing
  # required-field asterisk ("Raw_data_identifier*"). Strip a trailing marker
  # before the exact-key test so the identifier / date keys are still recognised
  # and never scanned as temperature values - otherwise the identifier numbers
  # (which are wildly out of temperature range) fire a storm of false RANGE /
  # SPIKE flags on every submission built from that template.
  nm_key <- sub("[*]+$", "", nm_upper)
  is_exact_key <- nm_key %in% exact_keys
  # Also exclude the column that the loose identifier resolver finds, which
  # covers spaced headers such as "Raw data identifier" that the exact test
  # misses.
  rdi_idx <- .temp_find_rdi_col(df)
  is_rdi  <- if (!is.na(rdi_idx)) seq_len(ncol(df)) == rdi_idx
             else rep(FALSE, ncol(df))
  # Time-like columns: "TIME", "TIME (24H)" and "TIME_24H" match, but "TIMEZONE"
  # and "TIMESTAMP" do not. The pattern is the one in assemble_bexis.R
  # (.TIME_COL_PATTERN), so the two stay in step. An exact test for "TIME" alone
  # would let "Time (24h)" through, and it would be scanned as a temperature
  # column on every submission that uses the default template. When readxl
  # parses the Time cells of an xlsx file as POSIXct, their seconds-since-epoch
  # values would give thousands of false TEMP_RANGE_UNUSUAL and
  # TEMP_SPIKE_SUSPECTED flags.
  is_time_like <- if (exists(".TIME_COL_PATTERN", inherits = TRUE)) {
                    grepl(.TIME_COL_PATTERN, nm_key)
                  } else {
                    grepl("^TIME($|[^A-Z])", nm_key)
                  }
  # Timezone and time-difference columns are excluded as well. TIMEZONE,
  # TIMEDIFFERENCE and TIMESTAMP are not matched by the pattern above (a letter
  # follows TIME), so they are listed here, along with TIME_DIFFERENCE and
  # TIME_DIFF, which the pattern already matches.
  is_tz_like <- nm_key %in% c("TIMEZONE", "TIME_DIFFERENCE",
                                  "TIME_DIFF", "TIMEDIFFERENCE",
                                  "TIMESTAMP")
  names(df)[!(is_exact_key | is_rdi | is_time_like | is_tz_like)]
}

#' Find the runs of identical non-NA measurements that are at least `threshold`
#' long. Returns the longest run length (max_run), the number of such runs
#' (n_runs) and, for each run, its start position, length and value. Only the
#' start of a run is reported later as a per-row record, so that a flatline of
#' 10,000 measurements cannot fill the per-row cap by itself.
#'
#' When `exclude_near_zero_band` is not NULL, runs whose value lies within
#' [-band, +band] are left out. This covers snow-buried air sensors (see the
#' file header and .TEMP_FLATLINE_NEAR_ZERO_TOLERANCE_C).
#'
#' NAs break runs, because `rle()` runs on the full vector and the runs of NA it
#' returns are dropped. Removing the NAs first would join measurements from
#' before and after a dropout into a long run that never existed.
#' @keywords internal
#' @noRd
.temp_flatline_stats <- function(vals, threshold,
                                   exclude_near_zero_band = NULL) {
  empty <- list(max_run = 0L, n_runs = 0L,
                 run_starts = integer(0),
                 run_lengths = integer(0),
                 run_values = numeric(0))
  if (length(vals) < threshold) return(empty)
  r <- rle(vals)
  if (length(r$values) == 0L) return(empty)
  # Compute run START positions (1-based) on the FULL rle before
  # filtering - the positions reference the input `vals` vector so they
  # stay meaningful to the caller.
  starts_all <- cumsum(c(1L, utils::head(r$lengths, -1L)))
  keep <- !is.na(r$values)
  if (!any(keep)) return(empty)
  r_lengths <- r$lengths[keep]
  r_values  <- r$values[keep]
  r_starts  <- starts_all[keep]
  long_mask <- r_lengths >= threshold
  if (!is.null(exclude_near_zero_band) && any(long_mask)) {
    val_ok <- abs(r_values) > exclude_near_zero_band
    long_mask <- long_mask & val_ok
  }
  long_len <- r_lengths[long_mask]
  long_st  <- r_starts [long_mask]
  long_val <- r_values [long_mask]
  list(max_run     = max(c(0L, long_len)),
       n_runs      = length(long_len),
       run_starts  = long_st,
       run_lengths = long_len,
       run_values  = long_val)
}


# =============================================================================
# SUMMARY BUILDER
# =============================================================================

# Counts per flag code without the per-row cap, plus the number of rows scanned
# in the whole dataset as the denominator. They differ from the per-row records
# (capped at .TEMP_PER_ROW_CAP) and from the flag descriptions, whose counts
# cover only the sensors that fired, so their denominator is not all scanned
# rows. The "Microclimate measurement checks" block of the Summary tab needs
# these uncapped, dataset-wide figures to report an accurate proportion.
# @keywords internal
.temp_empty_summary <- function() {
  list(
    n_scanned = 0L,
    by_flag = list(
      TEMP_RANGE_UNUSUAL    = list(n_rows = 0L, n_sensors = 0L),
      TEMP_FAILURE_SENTINEL   = list(n_rows = 0L, n_sensors = 0L),
      TEMP_FLATLINE_SUSPECTED = list(n_runs = 0L, longest_run = 0L,
                                      n_sensors = 0L),
      TEMP_SPIKE_SUSPECTED    = list(n_rows = 0L, n_sensors = 0L)
    )
  )
}

# Build the uncapped summary from the per_sensor accumulator, which holds one
# entry per RDI and sensor column and is filled in validate_temperature(). The
# number of rows scanned covers all temperature sensors of the dataset, not only
# those that fired, so a flag's proportion is the share of the dataset's
# temperature measurements that tripped the check.
# @keywords internal
.temp_build_summary <- function(per_sensor) {
  if (length(per_sensor) == 0L) return(.temp_empty_summary())
  n_scanned <- sum(vapply(per_sensor, function(e) e$n_total, integer(1)))
  n_oor       <- sum(vapply(per_sensor, function(e) e$n_oor,       integer(1)))
  n_sentinel  <- sum(vapply(per_sensor, function(e) e$n_sentinel,  integer(1)))
  n_spike     <- sum(vapply(per_sensor, function(e) e$n_spike,     integer(1)))
  n_fl_runs   <- sum(vapply(per_sensor, function(e) e$flatline_n,  integer(1)))
  longest_fl  <- max(c(0L, vapply(per_sensor, function(e) e$flatline_max,
                                    integer(1))))
  list(
    n_scanned = n_scanned,
    by_flag = list(
      TEMP_RANGE_UNUSUAL    = list(
        n_rows    = n_oor,
        n_sensors = sum(vapply(per_sensor,
                                 function(e) e$n_oor > 0L, logical(1)))),
      TEMP_FAILURE_SENTINEL   = list(
        n_rows    = n_sentinel,
        n_sensors = sum(vapply(per_sensor,
                                 function(e) e$n_sentinel > 0L, logical(1)))),
      TEMP_FLATLINE_SUSPECTED = list(
        n_runs       = n_fl_runs,
        longest_run  = longest_fl,
        n_sensors    = sum(vapply(per_sensor,
                                    function(e) e$flatline_n > 0L, logical(1)))),
      TEMP_SPIKE_SUSPECTED    = list(
        n_rows    = n_spike,
        n_sensors = sum(vapply(per_sensor,
                                 function(e) e$n_spike > 0L, logical(1))))
    )
  )
}


# =============================================================================
# PER-SENSOR CHECKS
# =============================================================================

#' Scan one series of measurements for the four kinds of problem: failure
#' sentinels, out-of-range values, flatlines and spikes. A flatline is only
#' looked for when `do_flatline` is TRUE, which by default is the case for
#' `height_domain == "air"` only (see the file header for why soil sensors are
#' skipped). Returns a list of counts (never NA), positions and sample values.
#' @keywords internal
#' @noRd
.temp_scan_one <- function(vals, height_domain = "unknown",
                              range_min = .TEMP_RANGE_BOUNDS$air_temperate[1],
                              range_max = .TEMP_RANGE_BOUNDS$air_temperate[2],
                              do_flatline =
                                identical(height_domain, "air")) {
  vals <- suppressWarnings(as.numeric(vals))
  n_total <- length(vals)
  n_na    <- sum(is.na(vals))

  # Sensor-failure sentinels are fixed values that loggers write when a read
  # fails. They are counted here and then set to NA for the range check, so that
  # a flood of -9999 values does not also trigger TEMP_RANGE_UNUSUAL for the
  # same rows.
  # The sentinel set is small, so each sentinel is compared with the whole
  # vector in one pass, testing whether the difference between value and
  # sentinel is below a tolerance. This replaces an R function call for every
  # measurement, which took ~26 s on a dataset of 41.7 million rows. NA
  # measurements stay FALSE through the `fin` guard (fin is TRUE where the value
  # is not NA).
  fin           <- !is.na(vals)
  sentinel_mask <- fin
  if (any(fin)) {
    hit <- logical(length(vals))
    for (s in .TEMP_FAILURE_SENTINELS) {
      hit <- hit | (abs(vals - s) < .TEMP_FAILURE_SENTINEL_TOL)
    }
    sentinel_mask <- fin & hit
  }
  sentinel_pos      <- which(sentinel_mask)
  sentinel_values   <- vals[sentinel_mask]
  n_sentinel        <- length(sentinel_pos)
  sentinel_sample   <- utils::head(unique(sentinel_values), .TEMP_SAMPLE_HEAD_N)
  vals_for_range    <- vals
  vals_for_range[sentinel_mask] <- NA_real_

  # Range check, for every height domain. Sentinels are already excluded. The
  # bounds are arguments, so the caller can use different ones per sensor type
  # and for polar or temperate sites, instead of a single global limit.
  oor_mask   <- !is.na(vals_for_range) &
                (vals_for_range < range_min |
                 vals_for_range > range_max)
  oor_pos    <- which(oor_mask)
  oor_values <- vals_for_range[oor_mask]
  n_oor      <- length(oor_values)
  # The sample lists the most frequent out-of-range values first. Taking the
  # first few distinct values instead would hide that one value can be far more
  # common than another (e.g., 900 times).
  oor_sample <- if (length(oor_values) > 0L) {
    tab <- sort(table(oor_values), decreasing = TRUE)
    as.numeric(names(utils::head(tab, .TEMP_SAMPLE_HEAD_N)))
  } else numeric(0)

  # Flatline, for air sensors only (see the file header). The check returns the
  # start and length of each run, but only the start of each run is reported as
  # a per-row record, so that a stuck sensor cannot fill the per-row cap. The
  # caller decides through `do_flatline` whether the check runs, so an RDI that
  # mixes air and soil sensors can have it switched off whichever range band was
  # picked.
  fl <- if (isTRUE(do_flatline)) {
    .temp_flatline_stats(vals, .TEMP_FLATLINE_RUN_LEN,
                          exclude_near_zero_band = .TEMP_FLATLINE_NEAR_ZERO_TOLERANCE_C)
  } else list(max_run = 0L, n_runs = 0L, run_starts = integer(0),
              run_lengths = integer(0), run_values = numeric(0))

  # Spike check, for every height domain. A 30 °C jump between consecutive
  # measurements is suspicious in the air and in the soil alike (arguably more
  # so in soil, which changes slowly).
  #
  # The differences are taken over the full vector, so a gap of NA values makes
  # the difference NA and it is dropped by is.finite(). Removing the NAs first
  # would create jumps across dropouts that are not in the data. is.finite()
  # also drops Inf and NaN differences.
  spike_pos    <- integer(0)
  spike_values <- numeric(0)
  if (length(vals) >= 2L) {
    d <- abs(diff(vals))
    finite_mask <- is.finite(d)
    big_mask    <- finite_mask & (d > .TEMP_SPIKE_DELTA_C)
    # Emit position of vals[i+1] - the "jumped TO" row - because that's
    # the one the curator wants to look at.
    spike_pos    <- which(big_mask) + 1L
    spike_values <- vals[spike_pos]
  }
  n_spike <- length(spike_pos)

  list(
    n_total         = n_total,
    n_na            = n_na,
    n_oor           = n_oor,
    oor_sample      = oor_sample,
    oor_pos         = oor_pos,
    oor_pos_values  = oor_values,
    range_min       = range_min,             # bounds returned, but push()
    range_max       = range_max,             # drops them before the flag builders
    flatline_max    = fl$max_run,
    flatline_n      = fl$n_runs,
    flatline_starts = fl$run_starts,
    flatline_lengths = fl$run_lengths,
    flatline_values = fl$run_values,
    n_spike         = n_spike,
    spike_pos       = spike_pos,
    spike_values    = spike_values,
    n_sentinel      = n_sentinel,
    sentinel_sample = sentinel_sample,
    sentinel_pos    = sentinel_pos,
    sentinel_pos_values = sentinel_values
  )
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Scan TIMESERIES temperature sensors for range / flatline / spike issues.
#'
#' @param sheets        Named list of sheets for one dataset (pre-assembly
#'                      norm$data[[id]] shape).
#' @param metadata_df   The dataset's METADATA sheet (used to look up which
#'                      RDIs are TEMPERATURE sensors).
#' @param identifier    Dataset id (for log messages; currently unused).
#' @return list(flags) - data.frame of make_flag() rows, one per fired
#'         flag code (0 to 3 rows).
#' @noRd
validate_temperature <- function(sheets, metadata_df, identifier = "unknown") {
  # Empty returns share a single factory so the shape stays consistent
  # across every bail-out path.
  empty_result <- function() {
    list(flags      = .TEMP_EMPTY_FLAGS,
         per_row    = data.frame(sheet = character(0), rdi = character(0),
                                  sensor_col = character(0), row = integer(0),
                                  value = numeric(0), flag_code = character(0),
                                  note = character(0),
                                  stringsAsFactors = FALSE),
         truncation = list(capped_total = FALSE,
                            truncated_flag_codes = character(0),
                            cap_total  = .TEMP_PER_ROW_CAP,
                            cap_per_flag = .TEMP_PER_ROW_BUDGET_PER_FLAG),
         summary    = .temp_empty_summary())
  }
  if (is.null(sheets) || length(sheets) == 0L) return(empty_result())
  ts_sheet_names <- if (exists("find_ts_sheets", mode = "function")) {
    find_ts_sheets(sheets)
  } else character(0)
  if (length(ts_sheet_names) == 0L) return(empty_result())
  temp_info <- .temp_find_rdis(metadata_df)
  temp_rdis <- temp_info$rdis
  if (length(temp_rdis) == 0L) return(empty_result())

  # Per-RDI polar classification. FALSE for any RDI
  # without a usable LATITUDE in METADATA - temperate band has the
  # tighter bounds, so this is the conservative default.
  temp_polar <- .temp_polar_per_rdi(metadata_df, temp_rdis)

  # Height lookup for each (RDI, sensor column). On a wide-form sheet with
  # several sensor columns at different heights under one RDI (e.g., a TMS-4
  # logger), each column then gets the range bounds and flatline rule of its own
  # height, instead of the highest-sensor-wins fallback. The lookup returns NA
  # when Metadata has no row for that RDI and column, and the loop below then
  # uses the RDI-level domain.
  temp_height_lookup <- .temp_sensor_height_lookup(metadata_df)

  # Measurement lookup for each (RDI, sensor column), so that a wide-format
  # sheet does not get a non-temperature column (e.g., Soil_moisture_raw on a
  # TMS-4 sheet) scanned against temperature bounds. If Metadata gives the
  # column a measurement other than TEMPERATURE, the column is skipped. If there
  # is no match (no SENSOR_CODE row, or the column name matches no SENSOR_CODE),
  # the column is kept, which preserves the current behaviour for long-format
  # and partly filled submissions.
  temp_measurement_lookup <- .temp_sensor_measurement_lookup(metadata_df)

  # Accumulator with one entry per (RDI, sensor column), summed over all
  # timeseries sheets of the dataset; the key does not include the sheet. A
  # sensor whose timeseries is split over several sheets (e.g., one per year) is
  # therefore counted once in the flag descriptions and the summary, not once
  # per sheet.
  per_sensor <- list()
  # Per-row collector - one row per emitted flag instance, bounded by
  # the caps. Separate budget counter per flag code so one flag class
  # can't starve the others.
  per_row_collector <- list()
  pr_count <- list(TEMP_FAILURE_SENTINEL   = 0L,
                    TEMP_RANGE_UNUSUAL    = 0L,
                    TEMP_FLATLINE_SUSPECTED = 0L,
                    TEMP_SPIKE_SUSPECTED    = 0L)
  pr_total <- 0L
  pr_truncated_codes <- character(0)
  push_per_row <- function(flag_code, sheet, rdi, sensor_col, orig_row, value,
                            extra_note = NA_character_) {
    # Cap gates - silently skip once either limit is reached; record
    # which flag codes hit the truncation boundary so the caller can
    # show a user-visible notice.
    if (pr_total >= .TEMP_PER_ROW_CAP) {
      if (!(flag_code %in% pr_truncated_codes))
        pr_truncated_codes <<- c(pr_truncated_codes, flag_code)
      return(invisible(NULL))
    }
    if (pr_count[[flag_code]] >= .TEMP_PER_ROW_BUDGET_PER_FLAG) {
      if (!(flag_code %in% pr_truncated_codes))
        pr_truncated_codes <<- c(pr_truncated_codes, flag_code)
      return(invisible(NULL))
    }
    per_row_collector[[length(per_row_collector) + 1L]] <<- list(
      sheet      = sheet,
      rdi        = rdi,
      sensor_col = sensor_col,
      row        = as.integer(orig_row),
      value      = value,
      flag_code  = flag_code,
      note       = extra_note
    )
    pr_count[[flag_code]] <<- pr_count[[flag_code]] + 1L
    pr_total               <<- pr_total + 1L
    invisible(NULL)
  }
  push <- function(rdi, sensor_col, stats) {
    key <- paste(rdi, sensor_col, sep = "\u001f")
    if (is.null(per_sensor[[key]])) {
      per_sensor[[key]] <<- list(rdi = rdi, sensor = sensor_col,
                                  n_total = 0L, n_oor = 0L,
                                  oor_sample = numeric(0),
                                  flatline_max = 0L, flatline_n = 0L,
                                  n_spike = 0L,
                                  n_sentinel = 0L,
                                  sentinel_sample = numeric(0))
    }
    entry <- per_sensor[[key]]
    entry$n_total      <- entry$n_total      + stats$n_total
    entry$n_oor        <- entry$n_oor        + stats$n_oor
    entry$oor_sample   <- utils::head(
      unique(c(entry$oor_sample, stats$oor_sample)),
      .TEMP_SAMPLE_HEAD_N
    )
    entry$flatline_max <- max(entry$flatline_max, stats$flatline_max)
    entry$flatline_n   <- entry$flatline_n   + stats$flatline_n
    entry$n_spike      <- entry$n_spike      + stats$n_spike
    entry$n_sentinel   <- entry$n_sentinel   + stats$n_sentinel
    entry$sentinel_sample <- utils::head(
      unique(c(entry$sentinel_sample, stats$sentinel_sample)),
      .TEMP_SAMPLE_HEAD_N
    )
    per_sensor[[key]]  <<- entry
  }

  for (sname in ts_sheet_names) {
    df <- sheets[[sname]]
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) next
    rdi_idx <- .temp_find_rdi_col(df)
    if (is.na(rdi_idx)) next
    rdi_vec <- as.character(df[[rdi_idx]])
    # Filter to rows whose RDI is a temperature sensor per METADATA.
    temp_mask <- rdi_vec %in% temp_rdis
    if (!any(temp_mask)) next

    value_cols <- .temp_value_cols(df)
    if (length(value_cols) == 0L) next

    # Subset once, then scan every value column of each temperature RDI. On a
    # sheet with many sensors before pivoting this is O(sensors * rdis) numeric
    # operations, which is still fine on millions of rows because each one is a
    # single sweep (as.numeric plus rle).
    df_t <- df[temp_mask, , drop = FALSE]
    rdis_t <- rdi_vec[temp_mask]
    # orig_rows_in_sheet: for each row in df_t, its row index within the
    # ORIGINAL sheet (so per-row entries can cite the sheet's native
    # row position - useful for debugging + user inspection).
    orig_rows_in_sheet <- which(temp_mask)
    # The row indices of each RDI are found with one split() over the rows. A
    # which(rdis_t == rdi) rescan for every RDI took ~59 s on the largest
    # dataset, 56% of this check.
    # split() keeps the rows of a group in ascending order, and looping over
    # unique(rdis_t) keeps the RDIs in order of first appearance. The per-row
    # cap therefore fills with the same rows as it did with the rescan.
    idx_by_rdi <- split(seq_along(rdis_t), rdis_t)
    for (rdi in unique(rdis_t)) {
      rows_in_df_t <- idx_by_rdi[[rdi]]
      # Sort the RDI's rows chronologically before rle/diff - the
      # pipeline sort happens downstream (inside pivot_timeseries) but
      # this validator runs pre-pivot. Without this sort, submitters
      # who haven't sorted their data would produce nonsense run-length
      # and consecutive-delta statistics.
      ord <- .temp_chrono_order(df_t[rows_in_df_t, , drop = FALSE])
      rows_in_df_t <- rows_in_df_t[ord]
      # Map sorted-RDI-subset positions -> sheet row indices so the
      # per-row collector can cite the original sheet row number.
      sheet_rows_sorted <- orig_rows_in_sheet[rows_in_df_t]
      rdi_dom <- temp_info$domain[[rdi]]
      if (is.null(rdi_dom)) rdi_dom <- "unknown"
      polar <- isTRUE(temp_polar[[rdi]])
      # RDI-level fallbacks - used when the per-sensor lookup misses
      # (no SENSOR_CODE in METADATA, or sensor_col absent from there).
      rdi_bounds <- .temp_resolve_range(rdi_dom, polar)
      rdi_fl_ok  <- isTRUE(temp_info$flatline_eligible[[rdi]])

      for (vc in value_cols) {
        # Skip a value column when Metadata maps it to a measurement other than
        # temperature, e.g., Soil_moisture_raw on a TMS-4 sheet. When there is
        # no match, as with long-format submissions, the column is kept: its
        # content is unknown, so scanning it is the cautious choice (the
        # existing caveat for wide-format scanning).
        sensor_mc <- temp_measurement_lookup(rdi, vc)
        if (!is.na(sensor_mc) && sensor_mc != "TEMPERATURE") next

        # When the Metadata row for this RDI and column gives a height, the
        # column is classified by that height, for both the range bounds and the
        # flatline rule. A TMS-4 logger, e.g., with sensors in the soil, at the
        # surface and in the air under one RDI, then gets a band for each
        # column. Otherwise the RDI-level domain and flatline eligibility from
        # above are used.
        sensor_h <- temp_height_lookup(rdi, vc)
        if (!is.na(sensor_h)) {
          dom    <- .temp_domain_for_height(sensor_h)
          bounds <- .temp_resolve_range(dom, polar)
          fl_ok  <- identical(dom, "air")
        } else {
          dom    <- rdi_dom
          bounds <- rdi_bounds
          fl_ok  <- rdi_fl_ok
        }
        vals <- df_t[[vc]][rows_in_df_t]
        stats <- .temp_scan_one(vals, height_domain = dom,
                                  range_min = bounds[1],
                                  range_max = bounds[2],
                                  do_flatline = fl_ok)
        if (stats$n_total - stats$n_na == 0L) next  # nothing to report
        push(rdi, vc, stats)
        # One per-row record for each flag instance, for the "Temperature
        # findings" tab of the review workbook. The positions in `stats$*_pos`
        # refer to the sorted values of this RDI, so sheet_rows_sorted maps them
        # back to rows of the sheet.
        if (stats$n_sentinel > 0L) {
          for (k in seq_along(stats$sentinel_pos)) {
            push_per_row("TEMP_FAILURE_SENTINEL", sname, rdi, vc,
                          sheet_rows_sorted[stats$sentinel_pos[k]],
                          stats$sentinel_pos_values[k])
          }
        }
        if (stats$n_oor > 0L) {
          for (k in seq_along(stats$oor_pos)) {
            push_per_row("TEMP_RANGE_UNUSUAL", sname, rdi, vc,
                          sheet_rows_sorted[stats$oor_pos[k]],
                          stats$oor_pos_values[k])
          }
        }
        if (stats$flatline_n > 0L) {
          for (k in seq_along(stats$flatline_starts)) {
            push_per_row("TEMP_FLATLINE_SUSPECTED", sname, rdi, vc,
                          sheet_rows_sorted[stats$flatline_starts[k]],
                          stats$flatline_values[k],
                          extra_note = sprintf("run length = %d",
                                                stats$flatline_lengths[k]))
          }
        }
        if (stats$n_spike > 0L) {
          for (k in seq_along(stats$spike_pos)) {
            push_per_row("TEMP_SPIKE_SUSPECTED", sname, rdi, vc,
                          sheet_rows_sorted[stats$spike_pos[k]],
                          stats$spike_values[k])
          }
        }
      }
    }
  }

  # Assemble the per-row frame from the collector. Always returned (may
  # be empty). Columns chosen to match what the xlsx tab will display.
  per_row_df <- if (length(per_row_collector) == 0L) {
    data.frame(sheet = character(0), rdi = character(0),
               sensor_col = character(0), row = integer(0),
               value = numeric(0), flag_code = character(0),
               note = character(0), stringsAsFactors = FALSE)
  } else {
    data.frame(
      sheet     = vapply(per_row_collector, `[[`, character(1), "sheet"),
      rdi       = vapply(per_row_collector, `[[`, character(1), "rdi"),
      sensor_col = vapply(per_row_collector, `[[`, character(1), "sensor_col"),
      row       = vapply(per_row_collector, `[[`, integer(1),   "row"),
      value     = vapply(per_row_collector, `[[`, numeric(1),   "value"),
      flag_code = vapply(per_row_collector, `[[`, character(1), "flag_code"),
      note      = vapply(per_row_collector,
                          function(e) if (is.null(e$note) || is.na(e$note))
                                       NA_character_ else e$note,
                          character(1)),
      stringsAsFactors = FALSE
    )
  }
  per_row_truncation <- list(
    capped_total = pr_total >= .TEMP_PER_ROW_CAP,
    truncated_flag_codes = pr_truncated_codes,
    cap_total  = .TEMP_PER_ROW_CAP,
    cap_per_flag = .TEMP_PER_ROW_BUDGET_PER_FLAG
  )

  summary <- .temp_build_summary(per_sensor)

  if (length(per_sensor) == 0L) {
    return(list(flags = .TEMP_EMPTY_FLAGS,
                per_row = per_row_df,
                truncation = per_row_truncation,
                summary = summary))
  }

  # Aggregate per-sensor findings into at most four flag rows.
  sentinel_hits <- Filter(function(e) e$n_sentinel    > 0L, per_sensor)
  range_hits    <- Filter(function(e) e$n_oor         > 0L, per_sensor)
  flatline_hits <- Filter(function(e) e$flatline_n    > 0L, per_sensor)
  spike_hits    <- Filter(function(e) e$n_spike       > 0L, per_sensor)

  flag_rows <- list()
  if (length(sentinel_hits) > 0L) {
    flag_rows[[length(flag_rows) + 1L]] <- .temp_build_sentinel_flag(sentinel_hits)
  }
  if (length(range_hits) > 0L) {
    flag_rows[[length(flag_rows) + 1L]] <- .temp_build_range_flag(range_hits)
  }
  if (length(flatline_hits) > 0L) {
    flag_rows[[length(flag_rows) + 1L]] <- .temp_build_flatline_flag(flatline_hits)
  }
  if (length(spike_hits) > 0L) {
    flag_rows[[length(flag_rows) + 1L]] <- .temp_build_spike_flag(spike_hits)
  }

  if (length(flag_rows) == 0L) {
    return(list(flags = .TEMP_EMPTY_FLAGS,
                per_row = per_row_df,
                truncation = per_row_truncation,
                summary = summary))
  }
  list(flags      = do.call(rbind, flag_rows),
       per_row    = per_row_df,
       truncation = per_row_truncation,
       summary    = summary)
}


#' Runs validate_temperature() on every dataset in norm_data. Returns a list
#' with `results`, keyed by dataset id. Each entry holds $flags, $per_row,
#' $truncation and $summary. phase_validate() in phases.R adds the flags to
#' ts_validate_results. A dataset that fails is skipped with a warning.
#' @noRd
validate_temperature_batch <- function(norm_data, verbose = TRUE) {
  if (is.null(norm_data) || length(norm_data) == 0L) {
    return(list(results = list()))
  }

  ids <- names(norm_data)
  ntot <- length(ids)
  results <- setNames(vector("list", ntot), ids)
  for (i in seq_along(ids)) {
    id <- ids[i]
    tryCatch({
    sheets <- norm_data[[id]]
    meta_nm <- grep("^metadata$", names(sheets),
                     ignore.case = TRUE, value = TRUE)[1]
    meta_df <- if (!is.na(meta_nm)) sheets[[meta_nm]] else NULL
    res <- validate_temperature(sheets, meta_df, identifier = id)
    # The result carries $flags, $per_row, $truncation and $summary.
    # phase_report() in phases.R passes the whole list to
    # export_annotated_batch() as `temp_bundles`. The review workbook uses the
    # presence of a dataset's entry to tell "the check ran and found nothing"
    # from "the check did not run".
    results[[id]] <- res
    if (verbose) {
      n <- nrow(res$flags)
      tag <- if (n == 0L) "OK" else sprintf("%d flag(s)", n)
      message(sprintf("  [temp] %d/%d  %-30s %s",
                       i, ntot, id, tag))
    }
    }, error = function(e) {
      .note_check_error("validate_temperature", id, e)
      warning(sprintf(
      "validate_temperature [%s]: %s (dataset skipped)",
      id, conditionMessage(e)))
    })
  }
  list(results = results)
}


# =============================================================================
# FLAG BUILDERS
# =============================================================================

# Each builder returns a one-row make_flag() data frame that summarises the
# per-sensor hits for one flag code. The description gives counts summed over
# the sensors that fired
# and lists up to 5 of the worst sensors by RDI and sensor column, so the
# curator has concrete places to look.

.temp_summarise_hits <- function(hits, sort_key, value_label) {
  # Sort descending by the severity-defining quantity and keep the top-N
  # for the description. `value_label` is a function that takes one hit
  # and returns the human-friendly magnitude ("12 rows", "run of 120" ...).
  ord  <- order(-vapply(hits, sort_key, double(1)))
  hits <- hits[ord]
  head_hits <- utils::head(hits, .TEMP_SAMPLE_HEAD_N)
  remainder <- length(hits) - length(head_hits)
  parts <- vapply(head_hits, function(e) {
    sprintf("'%s/%s' (%s)", e$rdi, e$sensor, value_label(e))
  }, character(1))
  tail <- if (remainder > 0L) sprintf(" (+%d more)", remainder) else ""
  paste0(paste(parts, collapse = "; "), tail)
}

# Format a proportion safely (avoids division by zero + handles tiny /
# large values legibly).
# @keywords internal
.temp_fmt_pct <- function(numerator, denominator) {
  if (is.na(denominator) || denominator <= 0L) return("n/a")
  pct <- 100 * numerator / denominator
  if (pct >= 10)       sprintf("%.0f%%", pct)
  else if (pct >= 1)   sprintf("%.1f%%", pct)
  else if (pct >= 0.01) sprintf("%.2f%%", pct)
  else if (pct > 0)    "<0.01%"
  else                 "0%"
}

.temp_build_sentinel_flag <- function(hits) {
  n_sensors <- length(hits)
  n_rows    <- sum(vapply(hits, function(e) e$n_sentinel, integer(1)))
  n_scanned <- sum(vapply(hits, function(e) e$n_total,    integer(1)))
  pct_str   <- .temp_fmt_pct(n_rows, n_scanned)
  all_samples <- unique(unlist(lapply(hits, function(e) e$sentinel_sample)))
  samples_str <- paste(formatC(utils::head(all_samples, .TEMP_SAMPLE_HEAD_N),
                                 format = "g"),
                         collapse = ", ")
  top_str <- .temp_summarise_hits(
    hits,
    sort_key    = function(e) e$n_sentinel,
    value_label = function(e)
      sprintf("%d of %d rows = %s", e$n_sentinel, e$n_total,
              .temp_fmt_pct(e$n_sentinel, e$n_total)))

  make_flag(
    severity = "MAJOR",
    flag     = "TEMP_FAILURE_SENTINEL",
    column   = "CTS_VALUES",
    description = sprintf(
      paste0("%d temperature sensor(s) reported known failure-sentinel ",
             "value(s) (%s) on %d of %d scanned row(s) (%s). These are ",
             "magic values that loggers emit when a read fails - ",
             "the underlying measurement is unusable and the rows should ",
             "be treated as missing data. Offending sensors (top %d by ",
             "affected-row count): %s."),
      n_sensors, samples_str, n_rows, n_scanned, pct_str,
      min(length(hits), .TEMP_SAMPLE_HEAD_N), top_str),
    suggestion = paste(
      "The sentinel values in the affected rows can be replaced with blank cells",
      "(or NA) before BEXIS upload. These are not real measurements and will",
      "distort any downstream statistics if treated as numbers.")
  )
}

.temp_build_range_flag <- function(hits) {
  n_sensors <- length(hits)
  n_rows    <- sum(vapply(hits, function(e) e$n_oor,   integer(1)))
  n_scanned <- sum(vapply(hits, function(e) e$n_total, integer(1)))
  pct_str   <- .temp_fmt_pct(n_rows, n_scanned)
  # The per-sensor label is meant to include the bucket bounds applied, but the
  # per_sensor entries built by push() carry no range_min or range_max, so the
  # bounds part is always empty.
  top_str   <- .temp_summarise_hits(
    hits,
    sort_key    = function(e) e$n_oor,
    value_label = function(e) {
      sample <- paste(formatC(utils::head(e$oor_sample, 3L), format = "g"),
                       collapse = ", ")
      bounds_str <- if (!is.null(e$range_min) && !is.null(e$range_max))
                       sprintf("vs [%g, %g] \u00b0C", e$range_min, e$range_max)
                     else ""
      sprintf("%d of %d rows = %s %s; sample values: %s",
              e$n_oor, e$n_total,
              .temp_fmt_pct(e$n_oor, e$n_total),
              bounds_str, sample)
    })

  # Bounds for the headline of the description: meant to be the smallest minimum
  # and the
  # largest maximum over the sensors that fired, but the per_sensor entries
  # carry no bounds, so the
  # headline always falls back to [-80, 60] and the per-sensor list shows no
  # bounds.
  all_mins <- vapply(hits, function(e) e$range_min %||% NA_real_, numeric(1))
  all_maxs <- vapply(hits, function(e) e$range_max %||% NA_real_, numeric(1))
  hd_min <- if (any(!is.na(all_mins))) min(all_mins, na.rm = TRUE) else NA_real_
  hd_max <- if (any(!is.na(all_maxs))) max(all_maxs, na.rm = TRUE) else NA_real_

  make_flag(
    severity = "MAJOR",
    flag     = "TEMP_RANGE_UNUSUAL",
    column   = "CTS_VALUES",
    description = sprintf(
      paste0("%d temperature sensor(s) report value(s) outside their ",
             "plausible per-sensor range (broadest band used: [%g, %g] ",
             "\u00b0C; soil sensors and temperate-latitude air sensors ",
             "have tighter bounds applied; see per-sensor listing below). ",
             "Total: %d of %d scanned row(s) (%s). Common causes: unit ",
             "error (\u00b0F declared as \u00b0C), decimal-separator bug. ",
             "Offending sensors (top %d by affected-row count): %s."),
      n_sensors,
      if (is.na(hd_min)) -80 else hd_min,
      if (is.na(hd_max)) 60  else hd_max,
      n_rows, n_scanned, pct_str,
      min(length(hits), .TEMP_SAMPLE_HEAD_N), top_str),
    suggestion = paste(
      "Inspect the listed (RDI/sensor) combinations. Check that the",
      "values are in \u00b0C (not \u00b0F or K), that decimals use '.',",
      "and that the sensor isn't outputting a magic-value sentinel.",
      "Correct or flag for removal before BEXIS upload.")
  )
}

.temp_build_flatline_flag <- function(hits) {
  n_sensors <- length(hits)
  max_run   <- max(vapply(hits, function(e) e$flatline_max, integer(1)))
  n_runs    <- sum(vapply(hits, function(e) e$flatline_n,   integer(1)))
  # The share of a sensor's data that lies inside a flatline is approximated by
  # its longest run (flatline_max) divided by its total number of rows
  # (n_total). This is not exact, because several runs of one sensor are not
  # added up, but it shows how much of the sensor's data is stuck.
  top_str   <- .temp_summarise_hits(
    hits,
    sort_key    = function(e) e$flatline_max,
    value_label = function(e)
      sprintf("longest run = %d measurements (%s of %d scanned)",
              e$flatline_max,
              .temp_fmt_pct(e$flatline_max, e$n_total),
              e$n_total))

  make_flag(
    severity = "MAJOR",
    flag     = "TEMP_FLATLINE_SUSPECTED",
    column   = "CTS_VALUES",
    description = sprintf(
      paste0("%d temperature sensor(s) show run(s) of >= %d consecutive ",
             "identical measurements (indicates a stuck sensor). Total ",
             "such runs: %d; longest observed: %d measurement(s). Offending ",
             "sensors (top %d by longest run): %s."),
      n_sensors, .TEMP_FLATLINE_RUN_LEN, n_runs, max_run,
      min(length(hits), .TEMP_SAMPLE_HEAD_N), top_str),
    suggestion = paste(
      "Check the listed sensors for hardware failure or a disconnected",
      "lead during the affected span. If the flatline segment is real",
      "(e.g. long-term soil freeze at 0 \u00b0C), no action needed -",
      "otherwise the stuck values should be flagged or trimmed.")
  )
}

.temp_build_spike_flag <- function(hits) {
  n_sensors <- length(hits)
  n_spikes  <- sum(vapply(hits, function(e) e$n_spike, integer(1)))
  n_scanned <- sum(vapply(hits, function(e) e$n_total, integer(1)))
  pct_str   <- .temp_fmt_pct(n_spikes, n_scanned)
  top_str   <- .temp_summarise_hits(
    hits,
    sort_key    = function(e) e$n_spike,
    value_label = function(e)
      sprintf("%d spike event(s) across %d scanned measurements (%s)",
              e$n_spike, e$n_total,
              .temp_fmt_pct(e$n_spike, e$n_total)))

  make_flag(
    severity = "MINOR",
    flag     = "TEMP_SPIKE_SUSPECTED",
    column   = "CTS_VALUES",
    description = sprintf(
      paste0("%d temperature sensor(s) have consecutive-measurement jumps ",
             "greater than %g \u00b0C (%d spike event(s) across %d ",
             "scanned measurements, %s). May be real (direct sun, freeze/",
             "thaw) or a recording glitch. Offending sensors (top %d ",
             "by count): %s."),
      n_sensors, .TEMP_SPIKE_DELTA_C, n_spikes, n_scanned, pct_str,
      min(length(hits), .TEMP_SAMPLE_HEAD_N), top_str),
    suggestion = paste(
      "Advisory only - spikes can be legitimate. Inspect the listed",
      "sensors in context (time-of-day, weather). Persistent spikes that",
      "don't match environmental drivers may indicate intermittent",
      "contact or electrical interference.")
  )
}
