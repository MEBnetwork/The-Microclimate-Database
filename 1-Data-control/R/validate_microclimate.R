# =============================================================================
# validate_microclimate.R
#
# Sensor-metadata consistency checks on the Metadata sheet, done before the
# schema check. There are three:
#
# 1. Gated temperature alias. Submitters write a temperature with a descriptor
#   in front of it, e.g., `Soil temperature` or `Skin temperature`. These are
#   rewritten to the canonical `TEMPERATURE`, but only when the row's
#   SENSOR_HEIGHT confirms the descriptor:
#       Soil / Subsurface / Subsoil / Belowground -> height < 0
#       Air  / Aboveground                         -> height > 0
#       Surface / Skin                             -> height == 0 (strict;
#                                                     TODO confirm tolerance)
#       Plain `Temperature`                        -> no gate (already canonical)
#    When the height contradicts the label, or SENSOR_HEIGHT is NA, nothing is rewritten and a Major flag names the descriptor and the actual height.
#
# 2. Height-domain consistency. Once `MICROCLIMATE_MEASUREMENT` is canonical,
#   the sign of SENSOR_HEIGHT must fit the measurement. A height of 0 fits any
#   of them:
#       SOIL_MOISTURE / SOIL_WATER_POTENTIAL    -> height <= 0
#       RELATIVE_HUMIDITY, DEW_POINT, pressures, wind speeds, SOLAR_RADIATION,
#       and legacy names such as LIGHT          -> height >= 0
#       TEMPERATURE                             -> either sign
#       PRECIPITATION / SNOW_DEPTH and others   -> no sign check
#    The full table is .MEASUREMENT_HEIGHT_DOMAIN. A height with the wrong sign is a Major flag. A height that is missing, or not a number, where the measurement needs one is a Critical MC_HEIGHT_MISSING. The measurements that need one are listed in .HEIGHT_REQUIRED_MEASUREMENTS and include TEMPERATURE.
#
# 3. Unit consistency. When the sheet has a UNIT column, the UNIT must be one
#   that can measure the MICROCLIMATE_MEASUREMENT (.MEASUREMENT_UNITS). An empty
#   UNIT (MC_UNIT_MISSING) and a unit that cannot measure the declared quantity
#   (MC_UNIT_MEASUREMENT_MISMATCH) are both Critical. A measurement with no
#   entry, and a unit the schema does not know at all, are not checked here.
#
# Severity policy: a height that looks wrong for its measurement (the wrong
# sign, or a temperature descriptor its height does not confirm) is Major, which
# does not block the submission. It shows in the Check findings section of the
# PDF report (section 4) for review, because a reader can still judge it from
# the data. A missing height blocks (Critical): nobody can judge a height that
# is not there, and where a sensor sits is what the data is used for. The app
# asks for it on the Review tab where one height fits. The two unit flags are
# Critical and block too. A measurement whose unit is missing, or cannot measure
# the declared quantity, cannot be interpreted at all, so publishing it would
# put a number in the database that nobody can read back. See .MC_FLAG_SEVERITY.
#
# This is one of the first checks of phase_validate (phases.R) and runs before
# the schema check. That way the schema sees TEMPERATURE on the rows that were
# rewritten and does not report them as LEVELS violations. Rows whose gate
# failed keep the value the submitter wrote and reach the schema's existing
# LEVELS violation flag.
# =============================================================================


# =============================================================================
# CONSTANTS
# =============================================================================

# TODO: A "Surface temperature" sensor is rewritten to TEMPERATURE only when its
# height is exactly this value (0 cm). Decide whether to widen this to a band,
# e.g., -5 to +5 cm, in case surface sensors are routinely placed slightly above
# or below the soil surface. A band needs a change in the surface predicate in
# .TEMP_ALIASES, which now compares the height with this constant for equality.
.SURFACE_TEMP_TOLERANCE <- 0L

# Temperature alias table. Each entry lists the descriptors a submitter may
# write, in normalised form, and the height test that must hold for the row to
# be rewritten to TEMPERATURE. Normalising (as .mc_normalise_descriptor() does)
# lower-cases the descriptor, reduces each run of non-letters to one space and
# trims it.
#
# `predicate_label` is that test in words, used in flag messages (e.g., "below 0
# cm").
.TEMP_ALIASES <- list(
  list(descriptors = c("soil temperature",
                        "subsurface temperature",
                        "subsoil temperature",
                        "belowground temperature",
                        "below ground temperature"),
       predicate    = function(h) !is.na(h) && h < 0,
       predicate_label = "below 0 cm"),

  list(descriptors = c("air temperature",
                        "aboveground temperature",
                        "above ground temperature"),
       predicate    = function(h) !is.na(h) && h > 0,
       predicate_label = "above 0 cm"),

  list(descriptors = c("surface temperature",
                        "skin temperature"),
       predicate    = function(h) !is.na(h) && h == .SURFACE_TEMP_TOLERANCE,
       predicate_label = "exactly 0 cm")
)

# Domain table for the height-consistency check (pass 2), which runs after the
# alias rewrite. It says what a measurement implies about where its sensor sits,
# so that a soil measurement recorded above ground, or an air measurement below
# it, is flagged. A height of exactly 0 is accepted for both. Each entry:
#   domain = "above" | "below" | "any"   ("any" = no sign check)
# Whether a height is required is not kept here but in
# .HEIGHT_REQUIRED_MEASUREMENTS below, the one list that MC_HEIGHT_MISSING
# reads.
#
# The table covers the current MICROCLIMATE_MEASUREMENT vocabulary and works
# from what the sensor measures, not from the logger model (which varies and is
# often mislabelled). Measurements whose placement carries no clear sign
# (SNOW_DEPTH, PRECIPITATION, MAXIMUM_RAINFALL_RATE, OXYGEN_CONCENTRATION) are
# left out, so no sign check applies to them. TEMPERATURE is "any" (soil,
# surface or air alike).
.MEASUREMENT_HEIGHT_DOMAIN <- list(
  TEMPERATURE             = list(domain = "any"),
  # Below ground (buried soil sensors): a positive height is the inconsistency.
  SOIL_MOISTURE           = list(domain = "below"),
  SOIL_WATER_POTENTIAL    = list(domain = "below"),
  # Above ground (air-mounted instruments): a negative height is the inconsistency.
  RELATIVE_HUMIDITY       = list(domain = "above"),
  DEW_POINT               = list(domain = "above"),
  ATMOSPHERIC_PRESSURE    = list(domain = "above"),
  VAPOUR_PRESSURE         = list(domain = "above"),
  VAPOUR_PRESSURE_DEFICIT = list(domain = "above"),
  WIND_SPEED              = list(domain = "above"),
  GUST_SPEED              = list(domain = "above"),
  SOLAR_RADIATION         = list(domain = "above"),
  # Legacy / pre-canonical names still seen on older submissions. They get the
  # sign check only: none is in the template's vocabulary, so the measurement
  # itself is already a Critical finding, and the height list below names only
  # the template's own types.
  LIGHT                   = list(domain = "above"),
  WIND_DIRECTION          = list(domain = "above"),
  AIR_RELATIVE_HUMIDITY   = list(domain = "above"),
  AIR_PRESSURE            = list(domain = "above")
)

# The measurement types that need a known SENSOR_HEIGHT. A sensor of one of
# these types with no height, or with a height that is not a number, is a
# Critical MC_HEIGHT_MISSING. With no SENSOR_HEIGHT column at all (or one empty
# on every row, which the load step drops) it is the same finding for each such
# sensor.
#
# This is the one place the list lives, so it can be changed without touching
# the checks. The following all read it through .mc_height_required():
# validate_microclimate(), the schema's hand-off of these rows
# (.SCHEMA_RULE_OVERRIDES), the app's height question, the shielding default and
# .apply_height_answer() (which gets it through .dh_height_gaps()).
#
# The list holds 11 of the template's 15 types, the ones the height rules
# already covered. The other 4 (SNOW_DEPTH, PRECIPITATION, MAXIMUM_RAINFALL_RATE
# and OXYGEN_CONCENTRATION) need none.
# TODO: Decide whether OXYGEN_CONCENTRATION and ATMOSPHERIC_PRESSURE belong on
# the list. Soil oxygen depends on depth, while atmospheric pressure barely
# depends on sensor height.
.HEIGHT_REQUIRED_MEASUREMENTS <- c(
  "TEMPERATURE", "SOIL_MOISTURE", "SOIL_WATER_POTENTIAL", "RELATIVE_HUMIDITY",
  "DEW_POINT", "ATMOSPHERIC_PRESSURE", "VAPOUR_PRESSURE",
  "VAPOUR_PRESSURE_DEFICIT", "WIND_SPEED", "GUST_SPEED", "SOLAR_RADIATION")

#' TRUE where a MICROCLIMATE_MEASUREMENT value needs a known SENSOR_HEIGHT.
#' Compared the way validate_microclimate reads the column (trimmed, upper
#' case), so it agrees with MC_HEIGHT_MISSING row for row. Vectorised; NA is
#' FALSE.
#' @keywords internal
#' @noRd
.mc_height_required <- function(meas) {
  m <- toupper(trimws(as.character(meas)))
  !is.na(m) & m %in% .HEIGHT_REQUIRED_MEASUREMENTS
}

#' The rows of a METADATA sheet whose measurement needs a height, for the
#' schema's hand-off (validate_schema reports nothing about SENSOR_HEIGHT on
#' these rows; MC_HEIGHT_MISSING does). All FALSE without a measurement column.
#' @keywords internal
#' @noRd
.mc_height_required_rows <- function(df) {
  if (is.null(df) || !is.data.frame(df) || !nrow(df)) return(logical(0))
  mi <- find_col(df, .MC_VALUE_COL)
  if (is.na(mi)) return(rep(FALSE, nrow(df)))
  .mc_height_required(df[[mi]])
}

#' How each SENSOR_HEIGHT cell reads: "number", "blank" (empty after clean) or
#' "text" (something that is not a number, such as "from -10 to -20"). Both of
#' the last two leave the height unknown. Vectorised.
#' @keywords internal
#' @noRd
.mc_height_state <- function(x) {
  raw <- as.character(x)
  blank <- is.na(raw) | !nzchar(trimws(raw))
  num <- suppressWarnings(as.numeric(raw))
  ifelse(blank, "blank", ifelse(is.na(num), "text", "number"))
}

# Which UNITs are physically possible for each MICROCLIMATE_MEASUREMENT.
#
# The schema checks MICROCLIMATE_MEASUREMENT and UNIT against their own
# vocabularies but never against each other, so a row can declare
# RELATIVE_HUMIDITY in CELSIUS and pass every check. That matters more than a
# single bad metadata cell: the unit decides how a reader interprets every value
# in the series, so a wrong one rescales the whole published record (hPa against
# kPa is a factor of ten).
#
# Each entry lists every unit that is defensible for that measurement, not just
# the preferred one: the vocabulary carries several spellings of Celsius, and
# soil moisture is legitimately reported raw (Count, e.g., TMS-4) as well as
# calibrated. A measurement absent from this list is not checked at all, so a
# measurement newly added to the vocabulary passes until it gets an entry here,
# rather than being flagged in every submission that uses it. The units are
# taken from the schema's UNIT vocabulary (.KNOWN_UNITS) and limited to what is
# physically possible for the measurement.
.MEASUREMENT_UNITS <- list(
  TEMPERATURE             = c("CELSIUS", "°C", "C", "FAHRENHEIT", "K"),
  DEW_POINT               = c("CELSIUS", "°C", "C", "FAHRENHEIT", "K"),
  # Volumetric (m3/m3), percent, or the logger's raw counts.
  SOIL_MOISTURE           = c("%", "m3/m3", "Count"),
  RELATIVE_HUMIDITY       = c("%"),
  OXYGEN_CONCENTRATION    = c("%"),
  SNOW_DEPTH              = c("cm", "mm"),
  # Pressures. hPa and kPa are both in the vocabulary and both are used in the
  # literature, so both are accepted rather than picking a house favourite.
  SOIL_WATER_POTENTIAL    = c("kPa", "hPa"),
  ATMOSPHERIC_PRESSURE    = c("hPa", "kPa"),
  VAPOUR_PRESSURE         = c("kPa", "hPa"),
  VAPOUR_PRESSURE_DEFICIT = c("kPa", "hPa"),
  WIND_SPEED              = c("m/s"),
  GUST_SPEED              = c("m/s"),
  PRECIPITATION           = c("mm"),        # depth over the interval
  MAXIMUM_RAINFALL_RATE   = c("mm/h"),      # intensity, so not interchangeable
  SOLAR_RADIATION         = c("W/m2")
)

# Column-name lookup constants. METADATA before normalise_struct_colnames
# uses submitter casing (e.g. "Microclimate_measurement", "Sensor_height").
# We match case-insensitively to handle both pre- and post-normalisation
# states.
.MC_VALUE_COL  <- "MICROCLIMATE_MEASUREMENT"
.MC_HEIGHT_COL <- "SENSOR_HEIGHT"
.MC_RDI_COL    <- "RAW_DATA_IDENTIFIER"
.MC_UNIT_COL   <- "UNIT"

# The schema's UNIT vocabulary, copied here so the check that pairs each unit
# with its measurement can tell a valid but wrong unit from one the schema
# already rejects as Critical. It is a fixed list rather than read from
# columns_v3.xlsx when called, because this runs for every row and the schema
# object is not passed to this validator. When the schema's UNIT values change,
# this list has to be changed too.
.KNOWN_UNITS <- c("%", "CELSIUS", "FAHRENHEIT", "°C", "K", "C", "hPa",
                  "m3/m3", "Count", "cm", "kPa", "m/s", "mm", "mm/h", "W/m2")

#' Is this UNIT defensible for this MICROCLIMATE_MEASUREMENT?
#' Returns "ok", "skip" (no rule for the measurement, or the unit is not a
#' schema unit at all), "missing" when blank, or "mismatch". Comparison is
#' case-insensitive and whitespace-tolerant, so "celsius" and " CELSIUS " pass.
#' @keywords internal
#' @noRd
.mc_unit_status <- function(canonical_value, unit, known_units = .KNOWN_UNITS) {
  allowed <- .MEASUREMENT_UNITS[[canonical_value]]
  if (is.null(allowed)) return("skip")
  if (is.na(unit) || !nzchar(trimws(unit))) return("missing")
  u <- tolower(trimws(as.character(unit)))
  if (u %in% tolower(allowed)) return("ok")
  # A unit that is not in the schema's UNIT vocabulary is already reported by
  # the schema as Critical, so it is skipped here: repeating it would only add a
  # second, weaker finding on the same cell (e.g., a degree sign garbled by a
  # wrong text encoding). This check is for what the schema cannot see: a unit
  # that is valid on its own but impossible for its measurement.
  if (!(u %in% tolower(known_units))) return("skip")
  "mismatch"
}

#' The allowed units for a measurement, as a readable list for a message.
#' @keywords internal
#' @noRd
.mc_unit_expected_label <- function(canonical_value) {
  allowed <- .MEASUREMENT_UNITS[[canonical_value]]
  if (is.null(allowed)) return(NA_character_)
  paste(allowed, collapse = ", ")
}

#' The unit status of each row, as Pass 3 of validate_microclimate() reads it:
#' .mc_unit_status() on the row's measurement (upper-cased and trimmed) and its
#' UNIT, and "skip" for a row with no measurement.
#' @keywords internal
#' @noRd
.mc_unit_statuses <- function(values, units) {
  vapply(seq_along(values), function(i) {
    raw <- values[i]
    if (is.na(raw) || !nzchar(trimws(raw))) return("skip")
    .mc_unit_status(toupper(trimws(raw)), units[i])
  }, character(1))
}

#' The rows of one METADATA sheet whose UNIT validate_microclimate() reports:
#' MC_UNIT_MISSING (empty) or MC_UNIT_MEASUREMENT_MISMATCH (a unit that cannot
#' measure the row's measurement, such as degrees on soil moisture). All FALSE
#' when the sheet has no MICROCLIMATE_MEASUREMENT or no UNIT column, as Pass 3
#' then does not run. validate_soil_moisture_unit() leaves these rows to that
#' Critical rather than adding its own Major about the same cells.
#' @keywords internal
#' @noRd
.mc_unit_reported_rows <- function(metadata_df) {
  n <- if (is.data.frame(metadata_df)) nrow(metadata_df) else 0L
  if (!n) return(logical(0))
  mc_idx   <- find_col(metadata_df, .MC_VALUE_COL)
  unit_idx <- find_col(metadata_df, .MC_UNIT_COL)
  if (is.na(mc_idx) || is.na(unit_idx)) return(rep(FALSE, n))
  .mc_unit_statuses(as.character(metadata_df[[mc_idx]]),
                    as.character(metadata_df[[unit_idx]])) %in% c("missing", "mismatch")
}


# =============================================================================
# INTERNAL HELPERS
# =============================================================================

# Exact-name column lookup uses the shared tolerant find_col() (flags.R).

#' Normalise a measurement-descriptor string for alias matching.
#' Lower-cases, collapses every non-alpha run to a single space, trims.
#' "Soil temperature" / "SOIL_TEMPERATURE" / "Soil-Temperature"
#' all map to "soil temperature".
#' @keywords internal
#' @noRd
.mc_normalise_descriptor <- function(x) {
  if (is.na(x)) return(NA_character_)
  s <- tolower(trimws(as.character(x)))
  s <- gsub("[^a-z]+", " ", s)
  s <- gsub("\\s+", " ", s)
  trimws(s)
}

#' Resolve a single value against the temperature alias table. Returns
#' a list:
#'   matched         logical; TRUE if the descriptor matches a known alias
#'   predicate       function (only set when matched)
#'   predicate_label character (only set when matched)
#'   descriptor      the normalised form (for flag messages)
#' @keywords internal
#' @noRd
.mc_match_temp_alias <- function(value) {
  desc <- .mc_normalise_descriptor(value)
  if (is.na(desc) || !nzchar(desc)) {
    return(list(matched = FALSE))
  }
  for (entry in .TEMP_ALIASES) {
    if (desc %in% entry$descriptors) {
      return(list(matched = TRUE,
                  predicate = entry$predicate,
                  predicate_label = entry$predicate_label,
                  descriptor = desc))
    }
  }
  list(matched = FALSE)
}

#' Test height vs domain. Returns:
#'   "ok"            consistent
#'   "wrong_sign"    domain expects opposite sign
#'   "missing"       SENSOR_HEIGHT NA, and the measurement needs a height
#'                   (.HEIGHT_REQUIRED_MEASUREMENTS)
#'   "skip"          domain entry not registered (no check applies)
#' @keywords internal
#' @noRd
.mc_height_domain_status <- function(canonical_value, height) {
  spec <- .MEASUREMENT_HEIGHT_DOMAIN[[canonical_value]]
  if (is.null(spec)) return("skip")
  if (is.na(height)) {
    return(if (.mc_height_required(canonical_value)) "missing" else "ok")
  }
  # Exactly 0 is the surface - a legitimate placement for either an air-mounted
  # or a soil measurement (a surface-contact sensor), so it is never a sign
  # conflict. Only a genuinely opposite sign is flagged.
  switch(spec$domain,
         "above" = if (height >= 0) "ok" else "wrong_sign",
         "below" = if (height <= 0) "ok" else "wrong_sign",
         "any"   = "ok",
         "skip")
}

#' The rows whose SENSOR_HEIGHT is on the wrong side of the surface for their
#' measurement, that is, the rows where .mc_height_domain_status() gives
#' "wrong_sign" (e.g., a humidity sensor below ground, or a soil-moisture probe
#' above it). The app's sign fix moves these rows (.apply_sensor_height_convert,
#' "sign_flip"). Until that answer is in, the shielding default leaves these
#' rows open in the clean step (default_sensor_shielding_batch), so both use
#' this one test. The measurement is looked up as given, as the test in the
#' app's sign question card does.
#' @param meas   MICROCLIMATE_MEASUREMENT values.
#' @param height SENSOR_HEIGHT as numbers.
#' @keywords internal
#' @noRd
.mc_wrong_sign_rows <- function(meas, height) {
  meas <- as.character(meas)
  vapply(seq_along(height), function(i)
    !is.na(height[i]) && !is.na(meas[i]) &&
      identical(.mc_height_domain_status(meas[i], height[i]), "wrong_sign"),
    logical(1))
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Validate sensor-metadata consistency on one METADATA sheet.
#'
#' Applies the gated temperature aliases (Soil/Air/Surface/etc. temperature ->
#' TEMPERATURE) on the rows where SENSOR_HEIGHT confirms the descriptor, and
#' returns the changed sheet as `df`. Gives Major flags for failed gates and for
#' height-domain mismatches on the values after the alias step. It gives
#' Critical flags for a missing height where the measurement needs one, and for
#' a unit that is missing or cannot measure its measurement (see
#' .MC_FLAG_SEVERITY).
#'
#' @param metadata_df A METADATA data.frame (one dataset's Metadata sheet).
#' @param identifier  Dataset identifier (for the transformation log).
#'                    Pass NULL to suppress transformation-log emission
#'                    (useful for isolated testing).
#' @return A list:
#'   * `df`     possibly-mutated METADATA data.frame (TEMPERATURE
#'              substitutions applied where the gate passed)
#'   * `flags`  data.frame of make_flag() rows, ready to be threaded
#'              into translate_errors via the `mc_result` channel
#'   * `per_row` data.frame with one row per issue, for the review workbook
#' @noRd
validate_microclimate <- function(metadata_df, identifier = NULL) {
  empty_flags <- data.frame(
    severity    = character(0),
    flag        = character(0),
    column      = character(0),
    description = character(0),
    suggestion  = character(0),
    stringsAsFactors = FALSE
  )
  empty_per_row <- data.frame(
    sheet     = character(0),
    row       = integer(0),
    column    = character(0),
    flag_code = character(0),
    severity  = character(0),
    detail    = character(0),
    rdi       = character(0),
    stringsAsFactors = FALSE
  )
  result <- function(df, flags = list(), per_row = NULL) {
    df_out <- if (length(flags) == 0L) empty_flags
              else do.call(rbind, flags)
    pr_out <- if (is.null(per_row) || length(per_row) == 0L) empty_per_row
              else per_row
    list(df = df, flags = df_out, per_row = pr_out)
  }

  if (is.null(metadata_df) || !is.data.frame(metadata_df) ||
      nrow(metadata_df) == 0L) {
    return(result(metadata_df))
  }

  mc_idx     <- find_col(metadata_df, .MC_VALUE_COL)
  height_idx <- find_col(metadata_df, .MC_HEIGHT_COL)
  rdi_idx    <- find_col(metadata_df, .MC_RDI_COL)
  unit_idx   <- find_col(metadata_df, .MC_UNIT_COL)

  # No MICROCLIMATE_MEASUREMENT column -> nothing to check. Schema
  # validation will catch the absent required column separately.
  if (is.na(mc_idx)) return(result(metadata_df))

  values  <- as.character(metadata_df[[mc_idx]])
  heights <- if (is.na(height_idx)) rep(NA_real_, length(values))
             else suppressWarnings(as.numeric(metadata_df[[height_idx]]))
  # Why a height is unknown, for the finding's wording: the sheet has no
  # SENSOR_HEIGHT column ("nocol"; LOAD drops one empty on every row), the cell
  # is empty ("blank"), or it holds something that is not a number ("text").
  h_raw   <- if (is.na(height_idx)) rep(NA_character_, length(values))
             else as.character(metadata_df[[height_idx]])
  h_state <- if (is.na(height_idx)) rep("nocol", length(values))
             else .mc_height_state(h_raw)
  rdis    <- if (is.na(rdi_idx)) rep(NA_character_, length(values))
             else as.character(metadata_df[[rdi_idx]])
  units   <- if (is.na(unit_idx)) rep(NA_character_, length(values))
             else as.character(metadata_df[[unit_idx]])

  # The issues are first collected one per row. At the end they are combined
  # into one flag for each combination of flag code, measurement, height and the
  # value given. That value is the unit for MC_UNIT_MEASUREMENT_MISMATCH and the
  # text for a height that is not a number. This prevents, e.g., 72
  # SOIL_MOISTURE rows at the same SENSOR_HEIGHT from giving 72 near-identical
  # rows in the PDF report's findings table. Each flag states the number of rows
  # and a sample of their RDIs.
  per_row_issues <- list()
  add_issue <- function(flag_code, column, value_for_msg, height,
                         row_idx, predicate_label = NA_character_,
                         observed = NA_character_, h_state = NA_character_) {
    per_row_issues[[length(per_row_issues) + 1L]] <<- list(
      flag_code       = flag_code,
      column          = column,
      value           = as.character(value_for_msg),
      observed        = as.character(observed),
      height_str      = if (is.na(height)) "NA" else format(height),
      row             = row_idx,
      rdi             = if (!is.na(rdis[row_idx])) rdis[row_idx]
                        else NA_character_,
      predicate_label = predicate_label,
      h_state         = as.character(h_state)
    )
  }

  # ---- Pass 1: gated temperature alias ------------------------------------
  for (i in seq_along(values)) {
    raw <- values[i]
    if (is.na(raw) || !nzchar(trimws(raw))) next
    m <- .mc_match_temp_alias(raw)
    if (!isTRUE(m$matched)) next

    if (m$predicate(heights[i])) {
      # Gate passes: rewrite this row to TEMPERATURE.
      metadata_df[[mc_idx]][i] <- "TEMPERATURE"
      values[i] <- "TEMPERATURE"   # so Pass 2 sees the canonical
      if (!is.null(identifier) &&
          exists("record_transformation", mode = "function")) {
        record_transformation(
          identifier = identifier,
          stage      = "validate_microclimate",
          kind       = "canonicalise",
          sheet      = "METADATA",
          column     = .MC_VALUE_COL,
          original   = raw,
          canonical  = "TEMPERATURE",
          n_affected = 1L,
          sample     = if (!is.na(rdis[i])) rdis[i] else NA_character_,
          note       = sprintf(paste0("Rewrote '%s' to 'TEMPERATURE': ",
                                       "SENSOR_HEIGHT %s confirms the ",
                                       "descriptor. The soil/air/surface ",
                                       "specifier is preserved implicitly ",
                                       "via the SENSOR_HEIGHT column."),
                                raw, format(heights[i]))
        )
      }
    } else {
      add_issue("MC_TEMP_HEIGHT_MISMATCH",
                column          = .MC_VALUE_COL,
                value_for_msg   = raw,
                height          = heights[i],
                row_idx         = i,
                predicate_label = m$predicate_label)
    }
  }

  # ---- Pass 2: height-domain consistency check ----------------------------
  for (i in seq_along(values)) {
    raw <- values[i]
    if (is.na(raw) || !nzchar(trimws(raw))) next
    canonical <- toupper(trimws(raw))
    status <- .mc_height_domain_status(canonical, heights[i])
    if (status == "ok" || status == "skip") next

    spec <- .MEASUREMENT_HEIGHT_DOMAIN[[canonical]]
    expected_label <- switch(spec$domain,
                              "above" = "above 0 cm",
                              "below" = "below 0 cm",
                              "any"   = "any (must be known)",
                              "appropriate")
    if (status == "missing") {
      # A height that is not a number is as unknown as an empty one, so it is
      # the same finding, worded with what the cell holds. The schema's numeric
      # check stands aside on these rows (.SCHEMA_RULE_OVERRIDES), so the cell
      # carries this one finding rather than a Major beside a Critical.
      add_issue("MC_HEIGHT_MISSING",
                column          = .MC_HEIGHT_COL,
                value_for_msg   = canonical,
                height          = heights[i],
                row_idx         = i,
                predicate_label = expected_label,
                observed        = if (identical(h_state[i], "text"))
                                    trimws(h_raw[i]) else NA_character_,
                h_state         = h_state[i])
    } else {  # "wrong_sign"
      add_issue("MC_HEIGHT_DOMAIN_MISMATCH",
                column          = .MC_HEIGHT_COL,
                value_for_msg   = canonical,
                height          = heights[i],
                row_idx         = i,
                predicate_label = expected_label)
    }
  }

  # ---- Pass 3: unit / measurement compatibility ---------------------------
  # This pass only runs when the sheet has a UNIT column; a missing column is
  # left to the schema check. A measurement with no rule in .MEASUREMENT_UNITS
  # is skipped, so adding a measurement to the vocabulary does not suddenly
  # produce flags on files that were fine.
  #
  # A UNIT column that is empty on every row never reaches this pass:
  # clean_ghosts() drops it when the file is loaded and the schema check reports
  # a Critical SCHEMA_EMPTY_COLUMN, so unit_idx is NA here. MC_UNIT_MISSING
  # below therefore covers the case the schema check cannot see: a UNIT filled
  # in for some sensors and empty for others.
  #
  # The statuses come from .mc_unit_statuses(), which .mc_unit_reported_rows()
  # also uses, so the soil-moisture unit check skips exactly the rows reported
  # here.
  if (!is.na(unit_idx)) {
    unit_status <- .mc_unit_statuses(values, units)
    for (i in seq_along(values)) {
      status <- unit_status[i]
      if (status == "skip") next
      canonical <- toupper(trimws(values[i]))
      if (status == "missing") {
        # This prevents sensors from being published with no unit at all. Before
        # this finding, validate_microclimate() left a blank unit to the schema
        # check. The schema check only reports a column that is blank on every
        # row, so each left it to the other: sensors could be published with no
        # unit at all, while a submitter who typed "-" was blocked outright. The
        # app asks about it on the Review tab, so a submitter blocked here has a
        # one-click way out.
        add_issue("MC_UNIT_MISSING",
                  column          = .MC_UNIT_COL,
                  value_for_msg   = canonical,
                  height          = heights[i],
                  row_idx         = i,
                  predicate_label = .mc_unit_expected_label(canonical))
        next
      }
      if (status != "mismatch") next
      add_issue("MC_UNIT_MEASUREMENT_MISMATCH",
                column          = .MC_UNIT_COL,
                value_for_msg   = canonical,
                height          = heights[i],
                row_idx         = i,
                predicate_label = .mc_unit_expected_label(canonical),
                observed        = units[i])
    }
  }

  # ---- Aggregate: one summary flag per (code, value, height) group --------
  flags <- .mc_aggregate_issues(per_row_issues)

  # The per-row view for the review workbook. Section 4 of the PDF report shows
  # the combined flags, but the workbook needs the detail for each row, so that
  # the curator can sort and filter by exact row.
  per_row_df <- .mc_per_row_dataframe(per_row_issues)

  result(metadata_df, flags, per_row = per_row_df)
}


#' Turns the internal list of per-row issues into a flat data.frame for the
#' review workbook, always with one row per issue. Issues are not combined here;
#' the combined flags are for the PDF report.
#' @keywords internal
#' @noRd
.mc_per_row_dataframe <- function(per_row_issues) {
  if (length(per_row_issues) == 0L) {
    return(data.frame(
      sheet     = character(0),
      row       = integer(0),
      column    = character(0),
      flag_code = character(0),
      severity  = character(0),
      detail    = character(0),
      rdi       = character(0),
      stringsAsFactors = FALSE
    ))
  }
  data.frame(
    sheet     = "METADATA",
    row       = vapply(per_row_issues, function(iss) as.integer(iss$row),
                        integer(1)),
    column    = vapply(per_row_issues, function(iss) iss$column, character(1)),
    flag_code = vapply(per_row_issues, function(iss) iss$flag_code,
                        character(1)),
    # The severity is set for each code, not one for all of them: most height
    # flags advise, while a missing height and the unit flags block. The review
    # workbook tints each row by its severity, so one fixed level would colour a
    # blocking finding as an advisory and disagree with the report about the
    # same row.
    severity  = vapply(per_row_issues,
                       function(iss) .mc_flag_severity(iss$flag_code),
                       character(1)),
    detail    = vapply(per_row_issues, function(iss) {
      switch(iss$flag_code,
        MC_TEMP_HEIGHT_MISMATCH   = sprintf(
          "'%s' implies SENSOR_HEIGHT %s but got %s",
          iss$value, iss$predicate_label, iss$height_str),
        MC_HEIGHT_DOMAIN_MISMATCH = sprintf(
          "'%s' expects SENSOR_HEIGHT %s but got %s",
          iss$value, iss$predicate_label, iss$height_str),
        MC_HEIGHT_MISSING         = if (identical(iss$h_state, "text"))
          sprintf("'%s' requires a SENSOR_HEIGHT that is a single number; got '%s'",
                  iss$value, iss$observed)
          else sprintf("'%s' requires non-NA SENSOR_HEIGHT", iss$value),
        MC_UNIT_MEASUREMENT_MISMATCH = sprintf(
          "'%s' cannot be measured in '%s'; expected %s",
          iss$value, iss$observed, iss$predicate_label),
        MC_UNIT_MISSING           = sprintf(
          "'%s' has no UNIT; expected %s", iss$value, iss$predicate_label),
        sprintf("%s on '%s'", iss$flag_code, iss$value)
      )
    }, character(1)),
    rdi       = vapply(per_row_issues, function(iss)
      if (is.na(iss$rdi)) NA_character_ else iss$rdi, character(1)),
    stringsAsFactors = FALSE
  )
}


# =============================================================================
# AGGREGATION
# =============================================================================

#' Combines the per-row issues into one flag per flag code, measurement, height
#' and value given (the unit for a unit mismatch, the text for a height that is
#' not a number). Each flag's description gives the number of affected rows and
#' a sample of up to 5 of their RDIs (with "+N more" when there are more). The
#' flag code chooses the wording of the suggestion, which fills in the group's
#' measurement and expected value.
#' @keywords internal
#' @noRd
.mc_aggregate_issues <- function(per_row_issues) {
  if (length(per_row_issues) == 0L) return(list())

  # Group key uses the unit-separator char so it cannot collide with any
  # value/height string the submitter could provide.
  keys <- vapply(per_row_issues, function(iss) {
    # `observed` is part of the key so two rows declaring the SAME measurement
    # with DIFFERENT wrong units do not collapse into one flag that can only
    # name the first of them. It is NA for every non-unit code, so their
    # grouping is unchanged.
    obs <- if (is.null(iss$observed)) NA_character_ else iss$observed
    paste(iss$flag_code, iss$value, iss$height_str, obs, sep = "\u001f")
  }, character(1))

  flags <- list()
  for (key in unique(keys)) {
    grp   <- per_row_issues[keys == key]
    first <- grp[[1]]
    n     <- length(grp)
    flags[[length(flags) + 1L]] <- .mc_build_summary_flag(first, grp, n)
  }
  flags
}

# The severity of the codes that are not Major (any other code in this file is
# Major). A height that looks wrong for its measurement is something a reader
# can judge from the data itself, so those codes advise. The two unit codes
# block: a measurement with no unit, or with one that cannot measure the
# declared quantity, cannot be interpreted at all, and publishing it would put a
# number in the database that nobody can read back. They come together with the
# app's unit question, so every blocked submitter has a one-click route out
# rather than a dead end.
# A missing height blocks too: where the sensor sits is what the data is used
# for, and there is nothing to judge when the height is not there. It comes with
# the app's height question for the same reason as the unit: where one height
# fits all the sensors, the submitter answers it there.
.MC_FLAG_SEVERITY <- c(MC_UNIT_MISSING              = "CRITICAL",
                       MC_UNIT_MEASUREMENT_MISMATCH = "CRITICAL",
                       MC_HEIGHT_MISSING            = "CRITICAL")
#' @noRd
.mc_flag_severity <- function(code) {
  s <- unname(.MC_FLAG_SEVERITY[code])
  if (is.na(s)) "MAJOR" else s
}

#' Build the description + suggestion strings for one aggregated MC flag.
#' Branches on flag_code so each variant gets the wording most useful to
#' the curator (counts where helpful, predicate label where helpful, RDI
#' sample always).
#' @keywords internal
#' @noRd
.mc_build_summary_flag <- function(first, grp, n) {
  rdis <- vapply(grp, function(iss)
    if (is.na(iss$rdi)) NA_character_ else iss$rdi, character(1))
  sample_str <- .format_rdi_sample(rdis, n_rows = n)

  desc <- switch(first$flag_code,
    MC_TEMP_HEIGHT_MISMATCH = sprintf(
      paste0("%d row%s where MICROCLIMATE_MEASUREMENT is '%s' (descriptor ",
             "implies SENSOR_HEIGHT %s) but SENSOR_HEIGHT is %s. Value was ",
             "NOT auto-rewritten to TEMPERATURE because the descriptor and ",
             "the height contradict each other. %s"),
      n, if (n == 1L) "" else "s",
      first$value, first$predicate_label, first$height_str, sample_str),

    MC_HEIGHT_DOMAIN_MISMATCH = sprintf(
      paste0("%d row%s where MICROCLIMATE_MEASUREMENT is '%s' (expects ",
             "SENSOR_HEIGHT %s) but SENSOR_HEIGHT is %s. Sensor placement ",
             "contradicts measurement type. %s"),
      n, if (n == 1L) "" else "s",
      first$value, first$predicate_label, first$height_str, sample_str),

    MC_HEIGHT_MISSING = sprintf(
      paste0("%d row%s where MICROCLIMATE_MEASUREMENT is '%s' but %s. ",
             "Sensor height is required for this measurement type. %s"),
      n, if (n == 1L) "" else "s", first$value,
      switch(first$h_state %||% "blank",
        nocol = "the sheet has no SENSOR_HEIGHT column",
        text  = sprintf("SENSOR_HEIGHT is not a single number ('%s')", first$observed),
        "SENSOR_HEIGHT is missing"),
      sample_str),

    MC_UNIT_MEASUREMENT_MISMATCH = sprintf(
      paste0("%d row%s where MICROCLIMATE_MEASUREMENT is '%s' but UNIT is ",
             "'%s'. That unit does not measure this quantity; the expected ",
             "unit%s %s. The unit decides how every measurement in the series is ",
             "read, so a wrong one rescales the whole record. %s"),
      n, if (n == 1L) "" else "s", first$value, first$observed,
      if (grepl(",", first$predicate_label %||% "")) "s are" else " is",
      first$predicate_label, sample_str),

    MC_UNIT_MISSING = sprintf(
      paste0("%d row%s where MICROCLIMATE_MEASUREMENT is '%s' but UNIT is ",
             "empty. Other rows in this sheet do give a unit, so this is not a ",
             "column left blank throughout. Without it the measurements cannot be ",
             "interpreted at all; the expected unit%s %s. %s"),
      n, if (n == 1L) "" else "s", first$value,
      if (grepl(",", first$predicate_label %||% "")) "s are" else " is",
      first$predicate_label, sample_str),

    sprintf("%d row(s) flagged: %s.", n, first$flag_code)
  )

  sugg <- switch(first$flag_code,
    MC_TEMP_HEIGHT_MISMATCH = sprintf(
      paste0("Adjust either MICROCLIMATE_MEASUREMENT (use a descriptor ",
             "consistent with the actual sensor placement) or SENSOR_HEIGHT ",
             "(use a value %s for a '%s' sensor). Once they agree, the ",
             "value is standardized to TEMPERATURE the next time your ",
             "file is checked."),
      first$predicate_label, first$value),

    MC_HEIGHT_DOMAIN_MISMATCH = sprintf(
      paste0("You can check the sensor placement: '%s' measurements are ",
             "expected to have SENSOR_HEIGHT %s. Either the height value or the ",
             "measurement type can be adjusted to match the physical setup."),
      first$value, first$predicate_label),

    MC_HEIGHT_MISSING = sprintf(
      paste0("Add SENSOR_HEIGHT (in cm; %s) for the affected rows. If they all ",
             "sit at the same height, you can also enter it in the app, on the ",
             "Review tab, and we will record it for you."),
      first$predicate_label),

    MC_UNIT_MEASUREMENT_MISMATCH = sprintf(
      paste0("Check which is wrong. If the measurements really are '%s', set UNIT ",
             "to %s. If the unit '%s' is right, the measurement type is the ",
             "one to correct. We have not changed either value."),
      first$value, first$predicate_label, first$observed),

    MC_UNIT_MISSING = sprintf(
      paste0("Fill in UNIT for these rows. For '%s' the expected unit%s %s. ",
             "You can also answer this in the app, on the Review tab, and we ",
             "will record it for you."),
      first$value,
      if (grepl(",", first$predicate_label %||% "")) "s are" else " is",
      first$predicate_label),

    NA_character_
  )

  make_flag(
    severity    = .mc_flag_severity(first$flag_code),
    flag        = first$flag_code,
    column      = first$column,
    description = desc,
    suggestion  = sugg
  )
}


#' Batch wrapper: runs validate_microclimate() on the METADATA sheet of every
#' dataset. The Metadata sheet in norm_data is rewritten in place where an alias
#' gate passes.
#'
#' @param norm_data Named list as held in `norm$data`.
#' @return A list:
#'   * `norm_data` mutated norm_data (TEMPERATURE substitutions applied)
#'   * `results`   per-identifier list of `validate_microclimate()`
#'                 results (each has `$flags`); consumed by
#'                 `translate_errors_batch(mc_results = ...)`
#' @noRd
validate_microclimate_batch <- function(norm_data) {
  if (is.null(norm_data) || length(norm_data) == 0L) {
    return(list(norm_data = norm_data, results = list()))
  }

  empty_pr <- data.frame(
    sheet     = character(0), row = integer(0), column = character(0),
    flag_code = character(0), severity = character(0),
    detail    = character(0), rdi = character(0),
    stringsAsFactors = FALSE
  )

  results <- setNames(vector("list", length(norm_data)), names(norm_data))
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) {
      results[[id]] <- list(flags = data.frame(), per_row = empty_pr)
      next
    }

    # Find the Metadata sheet (case-insensitive name match). Multiple
    # candidates -> use the first; classify_sheets at assembly time will
    # surface any genuine ambiguity.
    nms <- names(sheets)
    meta_idx <- which(grepl("^metadata$", nms, ignore.case = TRUE))
    if (length(meta_idx) == 0L) {
      results[[id]] <- list(flags = data.frame(), per_row = empty_pr)
      next
    }
    sname <- nms[meta_idx[1]]

    res <- validate_microclimate(sheets[[sname]], identifier = id)
    norm_data[[id]][[sname]] <- res$df
    # validate_microclimate() names the sheet "METADATA" in the per-row records,
    # but the submitter's sheet may be cased differently in their file. The real
    # sheet name is stamped on them here, so the review workbook points each row
    # back to the right sheet.
    if (nrow(res$per_row) > 0L) res$per_row$sheet <- sname
    results[[id]] <- res
    }, error = function(e) {
      .note_check_error("validate_microclimate", id, e)
      warning(sprintf(
      "validate_microclimate [%s]: %s (dataset skipped)",
      id, conditionMessage(e)))
      # A check that did not run is a Critical finding of its own, not "no
      # height problem" (see check_not_run.R). Otherwise a missing height would
      # pass when this check stopped. The result is assigned in the batch's own
      # frame, because this handler is a function of its own; the dataset's
      # sheets are left as they were.
      results[[id]] <<- .check_not_run_result(id, "microclimate")
    })
  }

  list(norm_data = norm_data, results = results)
}
