# =============================================================================
# detect_height.R
#
# Sensor-height confirmations for the app's Review tab.
#
# The height checks already give findings: MC_HEIGHT_DOMAIN_MISMATCH (from
# validate_microclimate) and SENSOR_HEIGHT_SUSPICIOUS_UNIT, the millimetre/metre
# band check (from validate_sensor_height). This module reads the same Metadata
# sheet and builds a richer detection for each kind of suspicious height (a
# "case"), which the app's question cards use. Each detection carries the device
# recognition (recognise_device) as context, the suggested unit fix and the
# wording the submitter sees.
#
# It is the height counterpart of detect_sheet_role_mismatches: its output goes
# straight to the cards and does not pass through translate_errors. It only
# detects: it changes no data, raises no flag and blocks nothing. The card layer
# decides how each detection is confirmed.
#
# Design:
#   * The sign comes from the measurement, not the device. A soil measurement above ground, or an air instrument below it, is the inconsistency.
#   * The device only adds context, e.g., "this looks like a TMS-4, usually near the ground, so 150 cm looks like millimetres". It never blocks anything or fills in a height.
#   * Nothing is rejected: every detection is a request to confirm. An out-of-range value on a real tall tower or a deep borehole is confirmed, not blocked.
#   * There is one detection per case per dataset. A deep borehole has dozens of distinct depths and a flux tower repeats one height across several measurements, so without this the submitter would face dozens of near-identical confirmations.
# =============================================================================


# =============================================================================
# CONFIGURATION
# =============================================================================

# Reuses .SH_UPPER_CM (1000) and .SH_LOWER_CM (1) from validate_sensor_height.R
# for the unit bands, and .MEASUREMENT_HEIGHT_DOMAIN / .mc_height_domain_status
# from validate_microclimate.R for the sign check.

# Heights further than this from the surface (cm, above or below) are put to the
# submitter as out of range, unless .dh_case already reads them as a unit slip
# or as on the wrong side for their measurement. The schema no longer limits
# SENSOR_HEIGHT; it only requires a number.
.HEIGHT_RANGE_CM <- 500

.DH_HEIGHT_COL <- "SENSOR_HEIGHT"
.DH_MEAS_COL   <- "MICROCLIMATE_MEASUREMENT"
.DH_BRAND_COL  <- "LOGGER_BRAND"
.DH_TYPE_COL   <- "LOGGER_TYPE"
.DH_RDI_COL    <- "RAW_DATA_IDENTIFIER"
# Which logger a sensor is on (.dh_logger_key): the code, else the serial.
.DH_LOGGER_CODE_COL   <- "LOGGER_CODE"
.DH_LOGGER_SERIAL_COL <- "LOGGER_SERIAL_NUMBER"
# Candidate METADATA columns for a "which site/plot" label on the card tables, in
# preference order; the first present one is used (NA column if none exist).
.DH_LOC_COLS   <- c("SITE_ID", "SITE_NAME", "PLOT_ID", "PLOT_NAME", "LOCATION", "SITE")

# The index of the first of `cands` present in `df`, or NA when none are.
#' @noRd
.dh_find_first_col <- function(df, cands) {
  for (cand in cands) {
    ci <- find_col(df, cand)
    if (!is.na(ci)) return(ci)
  }
  NA_integer_
}


# =============================================================================
# HELPERS
# =============================================================================

# Can this file's heights be in millimetres at all? A file has one unit, so this
# is decided for all its heights together. It returns FALSE as soon as one
# height, ignoring its sign, is from 1 to under 10. Such a height is a normal
# centimetre value, but read as millimetres it would be under 1 cm, which this
# check itself treats as a likely unit mistake (the unit_m case in .dh_case
# below). So a file that holds such a height is in centimetres.
#
# When this returns FALSE, .dh_case never offers a height over 10 m as
# millimetres: such heights are deep boreholes or tall masts. If the sign does
# not fit the sensor, the height gets the card for the wrong side of the
# surface; otherwise the submitter is asked to confirm it as an unusual range.
# This prevents the app from offering to divide a borehole depth of -1830 cm by
# 10 when the same file has a soil sensor at -5 cm (e.g., "Soil_temp_5_cm"). A
# height under 1 cm is no evidence either way, because it is itself a suspected
# metre value.
#' @noRd
.dh_mm_possible <- function(heights) {
  a <- abs(heights[!is.na(heights)])
  !any(a >= .SH_LOWER_CM & a / 10 < .SH_LOWER_CM)
}

# The height that shows a file cannot be in millimetres: the first one, in file
# order, that could not be millimetres on its own (.dh_mm_possible), or NA when
# the file could be. The app's heights-unit question names it next to the
# "Millimetres: convert for me" answer ("-5 would become -0.5 cm"), so the
# submitter sees what that answer would do before it is applied.
#' @noRd
.dh_not_mm_height <- function(heights) {
  h <- suppressWarnings(as.numeric(heights))
  h <- h[!is.na(h)]
  if (.dh_mm_possible(h)) return(NA_real_)
  h[!vapply(h, .dh_mm_possible, logical(1))][1]
}

# Classifies one (measurement, height) pair into a case ("unit_mm", "unit_m",
# "sign" or "range"), or NA if the height is unremarkable. Precedence: a clear
# unit slip first, since it is the most actionable and often also explains a
# sign conflict, then a measurement-sign conflict, then a plain out-of-range
# magnitude. `mm_possible` is the result of .dh_mm_possible for the whole file;
# when it is FALSE, no height is read as millimetres.
.dh_case <- function(canonical_meas, height, applied = character(0),
                     mm_possible = TRUE) {
  if (is.na(height)) return(NA_character_)          # missing height: handled elsewhere
  a <- abs(height)
  # A unit band that the submitter already confirmed, and that the pipeline
  # already converted, is skipped. After such a conversion (e.g., 15000 mm to
  # 1500 cm) the height is still over 10 m, but offering "1500 mm = 150 cm"
  # again would be wrong (it is a real 15 m installation), so it falls through
  # to a plain range confirmation.
  if (a > .SH_UPPER_CM && !("unit_mm" %in% applied) && isTRUE(mm_possible))
    return("unit_mm")
  if (a > 0 && a < .SH_LOWER_CM && !("unit_m" %in% applied)) return("unit_m")
  if (!is.na(canonical_meas) &&
      identical(.mc_height_domain_status(canonical_meas, height), "wrong_sign"))
    return("sign")
  if (a > .HEIGHT_RANGE_CM)             return("range")
  NA_character_
}

# Human label for a measurement's expected placement ("below ground" /
# "above ground"), or NA when it carries no sign.
.dh_expected_placement <- function(canonical_meas) {
  spec <- .MEASUREMENT_HEIGHT_DOMAIN[[canonical_meas]]
  if (is.null(spec)) return(NA_character_)
  switch(spec$domain,
         "above" = "above ground", "below" = "below ground", NA_character_)
}

# Compact numeric formatting: no leading pad, no scientific notation, real
# decimals kept but trailing zeros dropped ("2980", "298", "0.15").
.dh_fmt <- function(x) {
  if (length(x) != 1L || is.na(x)) return("NA")
  trimws(format(x, trim = TRUE, scientific = FALSE, drop0trailing = TRUE))
}

# Builds the "what we found" message for one case that
# detect_height_confirmations() finds ("unit_mm", "unit_m", "sign" or "range").
# A sign or range case gets a card of its own, and the message of a unit case is
# shown under the app's question about the unit of the sensor heights.
#
# `vals` are the distinct heights affected, `conv` the values they would become
# after the unit fix (NA when the case is not about the unit), `meas_set` the
# distinct measurement types involved, and `n` the number of METADATA rows
# (sensors) in the case. `n` counts rows, not distinct values, so three sensors
# at -0.2, -0.2 and -0.1 give "3 sensor heights", not 2. The count line of a
# sign or range card counts the same way.
#
# The message only describes the values. The context line shown with it names
# the device, when one is recognised. That line is the note from
# recognise_device() if all sensors share one logger family or none is
# recognised, and otherwise a fixed sentence asking the submitter to confirm the
# values and their unit. The wording differs for one sensor, one value shared by
# several sensors and several values, so a single wrong value gets a specific
# sentence and a deep borehole with many depths gets a summary.
.dh_message <- function(case, vals, conv, meas_set, n = length(vals)) {
  nv  <- length(vals)
  n   <- if (length(n) == 1L && !is.na(n) && n >= 1L) as.integer(n) else nv
  one <- nv == 1L                        # one value, however many sensors
  single <- one && n == 1L               # one sensor
  span <- if (one) sprintf("of %s cm", .dh_fmt(vals[1]))
          else sprintf("(from %s to %s cm)", .dh_fmt(min(vals)), .dh_fmt(max(vals)))
  subj <- if (single) "A sensor height" else sprintf("%d sensor heights", n)

  switch(case,
    unit_mm = if (single)
        sprintf(paste0("A sensor height of %s cm is over 10 m. It looks like the",
                       " value is in millimetres (%s mm = %s cm)."),
                .dh_fmt(vals[1]), .dh_fmt(vals[1]), .dh_fmt(conv[1]))
      else if (one)
        sprintf(paste0("%d sensor heights %s are over 10 m. They look like",
                       " millimetres (%s mm = %s cm)."),
                n, span, .dh_fmt(vals[1]), .dh_fmt(conv[1]))
      else
        sprintf(paste0("%d sensor heights %s are over 10 m. They look like",
                       " millimetres; dividing by 10 gives %s to %s cm."),
                n, span, .dh_fmt(min(conv)), .dh_fmt(max(conv))),
    unit_m  = if (single)
        sprintf(paste0("A sensor height of %s cm is under 1 cm. It looks like the",
                       " value is in metres (%s m = %s cm)."),
                .dh_fmt(vals[1]), .dh_fmt(vals[1]), .dh_fmt(conv[1]))
      else if (one)
        sprintf(paste0("%d sensor heights %s are under 1 cm. They look like",
                       " metres (%s m = %s cm)."),
                n, span, .dh_fmt(vals[1]), .dh_fmt(conv[1]))
      else
        sprintf(paste0("%d sensor heights %s are under 1 cm. They look like",
                       " metres; multiplying by 100 gives %s to %s cm."),
                n, span, .dh_fmt(min(conv)), .dh_fmt(max(conv))),
    sign    = {
      ml <- if (length(meas_set) == 1L && !is.na(meas_set[1]))
              tolower(gsub("_", " ", meas_set[1])) else "some"
      if (one && length(meas_set) == 1L && !is.na(meas_set[1]))
        sprintf(paste0("%s %s %s recorded at %s cm (%s), but %s is normally",
                       " measured %s."),
                if (single) "A" else as.character(n), ml,
                if (single) "sensor is" else "sensors are", .dh_fmt(vals[1]),
                if (vals[1] < 0) "below ground" else "above ground",
                ml, .dh_expected_placement(meas_set[1]))
      else
        sprintf(paste0("%s %s a placement that does not match the measurement",
                       " (for example %s recorded on the wrong side of the surface)."),
                subj, if (single) "has" else "have", ml)
    },
    range   = sprintf("%s %s %s outside the usual range (more than about %g m from the surface).",
                      subj, span, if (single) "is" else "are", .HEIGHT_RANGE_CM / 100),
    sprintf("%s %s to confirm.", subj, span)
  )
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Detect sensor-height values that need submitter confirmation on one Metadata
#' sheet. Returns a list of detections, one per case ("unit_mm", "unit_m",
#' "sign" or "range"), or an empty list when nothing is unusual. Each detection
#' has:
#'   case             the case key
#'   severity         "MINOR" (unit) | "MAJOR" (sign / range)
#'   n                number of Metadata rows in the case
#'   n_values         number of distinct affected heights
#'   values           the distinct affected heights (sorted)
#'   value_min/max    their range
#'   measurements     the distinct MICROCLIMATE_MEASUREMENTs involved
#'   device           recognise_device() result when all rows of the case have
#'                    the same device family, else NULL
#'   suggested_values converted values for a unit case (aligned to `values`)
#'   suggested_unit   "mm" | "m" (else NA)
#'   rows             the affected row indices
#'   rdis             a sample (at most 8) of RAW_DATA_IDENTIFIERs
#'   table            the affected sensors for the card (Sensor, Logger,
#'                    Location, Measurement, Height; at most 2000 rows)
#'   message          the "what we found" sentence
#'   context          the device-context sentence
#'   n_shield_open    sign case only: temperature and humidity sensors with a
#'                    negative height and no SENSOR_SHIELDING (0 otherwise)
#' The "unit_mm" and "unit_m" detections are not asked as cards of their own:
#' the app puts their `message` and `context` under its one question about the
#' unit of the sensor heights, and marks their `rows` in that question's table.
#' "sign" and "range" are the cards.
#'
#' Run it on the Metadata sheet after validate_microclimate, so the measurement
#' names are canonical, as the sign check saw them. `applied` names the unit
#' cases ("unit_mm", "unit_m") that the submitter already confirmed; they are
#' not detected again.
#'
#' @param metadata_df METADATA data.frame.
#' @param identifier  Dataset id (accepted for symmetry; unused).
#' @return list of detection objects.
#' @noRd
detect_height_confirmations <- function(metadata_df, identifier = NULL,
                                        applied = character(0)) {
  if (is.null(metadata_df) || !is.data.frame(metadata_df) ||
      nrow(metadata_df) == 0L) return(list())
  applied <- intersect(as.character(applied), c("unit_mm", "unit_m"))

  h_idx <- find_col(metadata_df, .DH_HEIGHT_COL)
  if (is.na(h_idx)) return(list())   # no height column -> nothing to confirm

  m_idx <- find_col(metadata_df, .DH_MEAS_COL)
  b_idx <- find_col(metadata_df, .DH_BRAND_COL)
  t_idx <- find_col(metadata_df, .DH_TYPE_COL)
  r_idx <- find_col(metadata_df, .DH_RDI_COL)
  l_idx <- .dh_find_first_col(metadata_df, .DH_LOC_COLS)
  s_idx <- find_col(metadata_df, .SS_SHIELD_COL)

  n <- nrow(metadata_df)
  heights <- suppressWarnings(as.numeric(metadata_df[[h_idx]]))
  meas    <- if (is.na(m_idx)) rep(NA_character_, n)
             else toupper(trimws(as.character(metadata_df[[m_idx]])))
  meas[!is.na(meas) & !nzchar(meas)] <- NA_character_
  brand   <- if (is.na(b_idx)) rep(NA_character_, n) else as.character(metadata_df[[b_idx]])
  type    <- if (is.na(t_idx)) rep(NA_character_, n) else as.character(metadata_df[[t_idx]])
  rdis    <- if (is.na(r_idx)) rep(NA_character_, n) else as.character(metadata_df[[r_idx]])
  locs    <- if (is.na(l_idx)) rep(NA_character_, n) else as.character(metadata_df[[l_idx]])

  mm_possible <- .dh_mm_possible(heights)
  cases <- vapply(seq_len(n), function(i) .dh_case(meas[i], heights[i], applied,
                                                   mm_possible = mm_possible),
                  character(1))
  hit   <- which(!is.na(cases))
  if (length(hit) == 0L) return(list())

  # The device family of each affected row, used to decide whether all rows of a
  # case share one device family.
  fam <- vapply(hit, function(i) {
    d <- recognise_device(brand = brand[i], type = type[i])
    if (is.na(d$family)) "UNKNOWN" else d$family
  }, character(1))

  # One confirmation per case per dataset. Grouping by value would flood a deep
  # borehole (dozens of distinct depths) or a flux tower (one height across
  # several measurements) with near-identical confirmations. Instead, all rows
  # of a case are collapsed into one confirmation that summarises the values.
  detections <- list()
  for (cs in c("unit_mm", "unit_m", "sign", "range")) {
    sel <- cases[hit] == cs
    if (!any(sel)) next
    rows_cs  <- hit[sel]
    dvals    <- sort(unique(heights[rows_cs]))
    conv     <- switch(cs, unit_mm = dvals / 10, unit_m = dvals * 100,
                       rep(NA_real_, length(dvals)))
    unit     <- switch(cs, unit_mm = "mm", unit_m = "m", NA_character_)
    sev      <- if (cs %in% c("unit_mm", "unit_m")) "MINOR" else "MAJOR"
    meas_set <- unique(meas[rows_cs]); meas_set <- meas_set[!is.na(meas_set)]

    # The device note is added only when all rows of the case have the same
    # device family (the usual case: one logger type per dataset; an
    # unrecognised logger counts as the family "UNKNOWN"). With mixed families,
    # a neutral note asks the submitter to confirm the values and their unit
    # instead of naming one misleading device.
    fam_cs <- unique(fam[sel])
    dev <- if (length(fam_cs) == 1L)
             recognise_device(brand = brand[rows_cs[1]], type = type[rows_cs[1]])
           else NULL
    ctx <- if (!is.null(dev)) dev$note
           else paste("These measurements come from more than one logger type,",
                      "so please confirm the values and their unit.")

    rdi_sample <- rdis[rows_cs]
    rdi_sample <- rdi_sample[!is.na(rdi_sample) & nzchar(rdi_sample)]

    # A table of the affected sensors (sensor, logger, location, measurement,
    # height), so the card can show exactly what was detected and the submitter
    # can review the whole set (the app paginates or scrolls it). The Height
    # column holds the detected value, which the card shows in red. The Logger
    # column gives the brand and type as written in the file, so the submitter
    # can check the card's device note ("This looks like a Campbell Scientific
    # device") against it. The app shows that column only when it holds
    # something. The table is capped at 2000 rows as a safeguard against an
    # unusually large Metadata sheet; `n` in the detection keeps the true total
    # for the count line.
    logger <- trimws(paste(ifelse(is.na(brand[rows_cs]), "", brand[rows_cs]),
                           ifelse(is.na(type[rows_cs]), "", type[rows_cs])))
    tbl <- data.frame(
      Sensor      = rdis[rows_cs],
      Logger      = logger,
      Location    = locs[rows_cs],
      Measurement = meas[rows_cs],
      Height      = heights[rows_cs],
      stringsAsFactors = FALSE)
    tbl <- utils::head(tbl[!is.na(tbl$Height), , drop = FALSE], 2000L)
    if (!any(nzchar(tbl$Logger))) tbl$Logger <- NULL

    # Only for a sign case: how many temperature and humidity sensors with a
    # negative height have no SENSOR_SHIELDING. The fix moves them above ground,
    # where SENSOR_SHIELDING must say whether a radiation shield was used
    # (SENSOR_SHIELDING_MISSING, Critical), so the card says so before the move
    # turns a passing file into one that needs changes.
    n_shield_open <- if (identical(cs, "sign")) {
      shield <- if (is.na(s_idx)) rep(NA_character_, n)
                else as.character(metadata_df[[s_idx]])
      sum(grepl(.SS_SHIELDED_MEASUREMENT_RX, meas[rows_cs], ignore.case = TRUE, perl = TRUE) &
          heights[rows_cs] < 0 & .ss_is_empty(shield[rows_cs]), na.rm = TRUE)
    } else 0L

    detections[[length(detections) + 1L]] <- list(
      case             = cs,
      severity         = sev,
      n                = length(rows_cs),
      n_values         = length(dvals),
      values           = dvals,
      value_min        = min(dvals),
      value_max        = max(dvals),
      measurements     = meas_set,
      device           = dev,
      suggested_values = conv,
      suggested_unit   = unit,
      rows             = rows_cs,
      rdis             = utils::head(unique(rdi_sample), 8L),
      table            = tbl,
      message          = .dh_message(cs, dvals, conv, meas_set, n = length(rows_cs)),
      context          = ctx,
      n_shield_open    = as.integer(n_shield_open)
    )
  }
  if (length(detections) == 0L) return(list())

  # MAJOR findings (sign, range) before MINOR (unit); order() is stable.
  ord <- order(match(vapply(detections, `[[`, character(1), "severity"),
                     c("MAJOR", "MINOR")))
  detections[ord]
}


# =============================================================================
# THE MISSING-HEIGHT QUESTION
# =============================================================================
# A sensor whose measurement type needs a height (.HEIGHT_REQUIRED_MEASUREMENTS)
# but has none gets the Critical finding MC_HEIGHT_MISSING. When one height can
# fit all these sensors (see below), detect_missing_heights() builds a question
# that the app asks on the Review tab, on a card that says "N sensors have no
# height." and offers two answers: "If all sensors have the same sensor height,
# fill it in here:" and "I don't know the height, or these sensors have varying
# heights: I'll add the heights to my file".
#
# The first answer comes back as mdb_config(height_answer=), and
# .apply_height_answer() (run_pipeline.R) writes it into the same cells this
# code selects (both use .dh_height_gaps), so the question and the answer always
# agree on which sensors the question covers. The second answer leaves the data
# as it is, so MC_HEIGHT_MISSING stays Critical, but the question counts as
# answered.
#
# A height that is not a single number (e.g., "from -10 to -20", "-35/-40",
# "aboveground") counts as missing and is part of the same question, which then
# shows up to five of these values as the file gives them. The app never guesses
# a number from a range: either the submitter's one number replaces it, or the
# submitter corrects the file.
#
# Whether one height can fit all these sensors is read from the side of the soil
# surface each measurement type implies (.MEASUREMENT_HEIGHT_DOMAIN): soil types
# sit at or below the surface, air types at or above it, and temperature can be
# on either side. When the sensors without a height include both a soil type and
# an air type, the app asks no question and the heights have to go in the file
# (e.g., soil moisture at 10 and 30 cm with air humidity), even though a height
# of 0, the soil surface itself, would fit both sides. Otherwise the answer must
# be on the same side of the surface as the sensors, so one click can never put
# a soil-moisture sensor 150 cm in the air: the app refuses such a height
# (.dh_height_clash), and .apply_height_answer() writes nothing for it.
#
# The side of the surface cannot tell sensors of one type apart: T1, T2 and T3
# on a TMS-4 are all temperature, and the sensors of a depth profile all sit on
# one side. Such sensors usually sit at different heights, so one number does
# not fit them, but the question cannot know that, so it is still asked. The
# card then adds a warning when one logger carries two or more sensors of the
# same measurement type that the question covers (.dh_loggers_several). A logger
# with one temperature and one humidity sensor does not count, because those are
# two types. Which logger a sensor is on is read from the sheet as submitted
# (.dh_logger_key), never guessed from the sensor identifiers, so a file that
# gives every sensor its own LOGGER_CODE (e.g., "L01_T1", "L01_T2") gets no
# warning.

#' The side of the soil surface that one height must lie on to suit all of these
#' measurement types. This is "any" when no type implies a side, "below" (0 or
#' less) for a soil type, with or without temperature, "above" (0 or more) for
#' an air type, and "none" when there is both a soil type and an air type,
#' because no single height fits both.
#' @param meas Measurement types (MICROCLIMATE_MEASUREMENT values, or the names
#'   of a question's `types`).
#' @keywords internal
#' @noRd
.dh_height_side <- function(meas) {
  m <- unique(toupper(trimws(as.character(meas))))
  m <- m[!is.na(m)]
  dom <- vapply(m, function(x) {
    s <- .MEASUREMENT_HEIGHT_DOMAIN[[x]]
    if (is.null(s)) "any" else s$domain
  }, character(1))
  below <- "below" %in% dom
  above <- "above" %in% dom
  if (below && above) "none" else if (below) "below" else if (above) "above" else "any"
}

#' The measurement types for which the height `h` is on the wrong side of the
#' surface, returned as a named count in the same form as a question's `types`
#' (empty when `h` suits all of them). A height of 0 is the surface and suits
#' every type.
#' @param types Named integer vector, measurement type -> number of sensors.
#' @keywords internal
#' @noRd
.dh_height_clash <- function(types, h) {
  if (!length(types) || length(h) != 1L || is.na(h)) return(integer(0))
  dom <- vapply(toupper(names(types)), function(x) {
    s <- .MEASUREMENT_HEIGHT_DOMAIN[[x]]
    if (is.null(s)) "any" else s$domain
  }, character(1))
  bad <- (dom == "below" & h > 0) | (dom == "above" & h < 0)
  types[bad]
}

#' Which Metadata rows the height question covers, as logical vectors over the
#' rows. `missing` marks the rows whose measurement needs a height and whose
#' SENSOR_HEIGHT cannot be read as a number. It is the union of `empty` (an
#' empty cell, or no SENSOR_HEIGHT column) and `text` (something that is not a
#' single number).
#' @keywords internal
#' @noRd
.dh_height_gaps <- function(md) {
  n <- if (is.data.frame(md)) nrow(md) else 0L
  none <- list(missing = rep(FALSE, n), empty = rep(FALSE, n), text = rep(FALSE, n))
  if (!n) return(none)
  mi <- find_col(md, .DH_MEAS_COL)
  if (is.na(mi)) return(none)
  req <- .mc_height_required(md[[mi]])
  hi  <- find_col(md, .DH_HEIGHT_COL)
  st  <- if (is.na(hi)) rep("nocol", n) else .mc_height_state(md[[hi]])
  empty <- req & st %in% c("blank", "nocol")
  text  <- req & st == "text"
  list(missing = empty | text, empty = empty, text = text)
}

#' Which logger each METADATA row's sensor is on, as one key per row (NA where
#' the sheet does not say). Used to warn about several sensors on one logger.
#'
#' The key is "code:" plus the LOGGER_CODE, except where the code is missing or
#' shared. A code is shared when its rows with a LOGGER_SERIAL_NUMBER give two
#' or more different ones (e.g., a model name such as "Hobo U30-NRC" used for
#' three loggers). Those rows, and rows with no code, are keyed by "serial:"
#' plus the serial number (NA if none). Codes and serials are compared as
#' written, after trimming spaces.
#' @keywords internal
#' @noRd
.dh_logger_key <- function(md) {
  n <- if (is.data.frame(md)) nrow(md) else 0L
  if (!n) return(character(0))
  val <- function(col) {
    k <- find_col(md, col)
    v <- if (is.na(k)) rep(NA_character_, n) else trimws(as.character(md[[k]]))
    v[!is.na(v) & !nzchar(v)] <- NA_character_
    v
  }
  code   <- val(.DH_LOGGER_CODE_COL)
  serial <- val(.DH_LOGGER_SERIAL_COL)
  both   <- !is.na(code) & !is.na(serial)
  shared <- if (any(both)) {
    k <- tapply(serial[both], code[both], function(s) length(unique(s)))
    names(k)[k > 1L]
  } else character(0)
  by_serial <- is.na(code) | code %in% shared
  # The two kinds of key are kept apart, so a code never meets an equal serial.
  ifelse(by_serial,
         ifelse(is.na(serial), NA_character_, paste0("serial:", serial)),
         paste0("code:", code))
}

#' How many loggers carry two or more of the sensors in `rows` of one
#' measurement type (T1, T2 and T3 on a TMS-4; a depth profile). A sensor is its
#' RAW_DATA_IDENTIFIER, so a sensor listed on two rows (two deployments) counts
#' once; a row without one counts as a sensor of its own. Rows whose logger the
#' sheet does not give (.dh_logger_key) are left out.
#' @param md A METADATA sheet.
#' @param rows Row numbers: the sensors the height question covers.
#' @param meas Measurement types, one per row of `md`, upper-cased.
#' @keywords internal
#' @noRd
.dh_loggers_several <- function(md, rows, meas) {
  if (!length(rows)) return(0L)
  key <- .dh_logger_key(md)[rows]
  ri  <- find_col(md, .DH_RDI_COL)
  rdi <- if (is.na(ri)) rep(NA_character_, nrow(md)) else trimws(as.character(md[[ri]]))
  rdi <- rdi[rows]
  sensor <- ifelse(is.na(rdi) | !nzchar(rdi), paste0("row:", rows), paste0("rdi:", rdi))
  ok <- !is.na(key) & !is.na(meas[rows])
  if (!any(ok)) return(0L)
  d <- unique(data.frame(key = key[ok], meas = meas[rows][ok], sensor = sensor[ok],
                         stringsAsFactors = FALSE))
  # Logger x type: the number of distinct sensors.
  per <- table(d$key, d$meas)
  as.integer(sum(apply(per, 1L, max) >= 2L))
}

#' The rows the app filled from the height question (.apply_height_answer), as
#' a logical mask over a dataset's METADATA rows. `answered` is
#' state$height_answered: per dataset, the sheet and the row numbers written.
#' @keywords internal
#' @noRd
.height_answered_mask <- function(answered, id, n) {
  rows <- if (is.null(answered) || is.null(id) || is.na(id)) NULL
          else answered[[id]]$rows
  mask <- rep(FALSE, n)
  rows <- rows[!is.na(rows) & rows >= 1L & rows <= n]
  mask[rows] <- TRUE
  mask
}

#' The height question for one dataset: an empty list when no sensor lacks a
#' height, else a list of one question (one number answers it), with
#'   n             sensors with no height that the answer would fill, those
#'                 whose height is not a single number included
#'   types         how many of those per measurement, largest first, named
#'   rows          their METADATA row numbers
#'   rdis          a sample of their RAW_DATA_IDENTIFIERs
#'   no_column     TRUE when the sheet has no SENSOR_HEIGHT column at all
#'   n_text        of the n, sensors whose height is not a single number
#'   text_values   those values as written, each once, at most five
#'   n_shield_open of the n, the temperature and humidity sensors that give no
#'                 SENSOR_SHIELDING: a height above 0 puts them above ground,
#'                 and the shield check then asks for their SENSOR_SHIELDING
#'   n_own         sensors that do give a numeric height
#'   side          the side of the surface the one height must be on
#'                 (.dh_height_side): "any", "below" or "above"
#'   n_loggers_several  how many loggers carry two or more of the n sensors of
#'                 one measurement type (.dh_loggers_several): above 0, the
#'                 card warns that these usually sit at different heights
#' It runs before the shielding default is filled in for these sensors
#' (phase_validate 0a), so an empty SENSOR_SHIELDING cell is still empty. It
#' also returns an empty list when the sensors include both a soil type and an
#' air type: no single height fits them, so there is nothing to ask, and the
#' Critical finding has to be fixed in the file.
#' @param sheets One dataset's sheets (named list of data frames).
#' @noRd
detect_missing_heights <- function(sheets) {
  if (is.null(sheets) || !length(sheets)) return(list())
  if (is.data.frame(sheets)) sheets <- list(Metadata = sheets)
  meta_idx <- which(grepl("^metadata$", names(sheets), ignore.case = TRUE))
  if (!length(meta_idx)) return(list())
  md <- sheets[[meta_idx[1]]]
  if (!is.data.frame(md) || !nrow(md)) return(list())
  gaps <- .dh_height_gaps(md)
  if (!any(gaps$missing)) return(list())
  n <- nrow(md)
  mi <- find_col(md, .DH_MEAS_COL)
  hi <- find_col(md, .DH_HEIGHT_COL)
  si <- find_col(md, .SS_SHIELD_COL)
  ri <- find_col(md, .DH_RDI_COL)
  meas  <- toupper(trimws(as.character(md[[mi]])))
  raw_h <- if (is.na(hi)) rep(NA_character_, n) else as.character(md[[hi]])
  rows  <- which(gaps$missing)
  tab   <- table(meas[rows])
  tab   <- tab[order(-as.integer(tab), names(tab))]
  types <- stats::setNames(as.integer(tab), names(tab))
  side  <- .dh_height_side(names(types))
  if (identical(side, "none")) return(list())
  shield <- if (is.na(si)) rep(NA_character_, n) else as.character(md[[si]])
  shielded_kind <- grepl(.SS_SHIELDED_MEASUREMENT_RX, meas, ignore.case = TRUE,
                         perl = TRUE)
  rdis <- if (is.na(ri)) character(0) else as.character(md[[ri]])[rows]
  rdis <- rdis[!is.na(rdis) & nzchar(rdis)]
  text <- trimws(raw_h[gaps$text])
  list(list(
    n             = length(rows),
    types         = types,
    rows          = rows,
    rdis          = utils::head(unique(rdis), 8L),
    no_column     = is.na(hi),
    n_text        = sum(gaps$text),
    text_values   = utils::head(unique(text), 5L),
    n_shield_open = sum(shielded_kind[rows] & .ss_is_empty(shield[rows])),
    n_own         = sum(!is.na(suppressWarnings(as.numeric(raw_h)))),
    side          = side,
    n_loggers_several = .dh_loggers_several(md, rows, meas)))
}

#' "8 TEMPERATURE, 4 SOIL_MOISTURE": the measurement types a height question
#' covers, as the submitter's file names them.
#' @keywords internal
#' @noRd
.dh_types_label <- function(types) {
  if (!length(types)) return("")
  counts <- vapply(unname(types), function(k) format(k, big.mark = ","), "")
  paste(sprintf("%s %s", counts, names(types)), collapse = ", ")
}
