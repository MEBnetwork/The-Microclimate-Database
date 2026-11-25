# =============================================================================
# validate_soil_moisture_unit.R
#
# SOIL_MOISTURE UNIT cross-check.
#
# The UNIT of Soil moisture sensors is often declared wrongly. There are four
# typical cases:
#   * UNIT is "%" but the measurements are raw sensor counts (e.g., 300 to
#     3900). TMS-4 soil-moisture probes output raw counts unless the submitter
#     applies a calibration. Most do not, and the UNIT is left at the
#     template default "%".
#   * UNIT is "%" but the measurements lie in [0, 0.5]: the submitter applied
#     a calibration, got m³/m³ fractions and did not change the UNIT.
#   * UNIT is a temperature unit such as "°C", which is the wrong field.
#   * UNIT still holds the template's instruction text ("Important,
#     especially if data are not in SI units...").
#
# If published as they are, raw counts read as percentages (e.g., "3000%
# moisture") or fractions read as percentages ("0.3%" instead of 30%) make
# analyses wrong by one to two orders of magnitude. The check therefore only
# flags, and leaves the decision to the curator: it cannot convert the
# measurements, because that needs a soil-type-specific calibration that we do
# not have.
#
# For each affected dataset the check gives one Major flag,
# SOIL_MOISTURE_UNIT_SUSPICIOUS, whose description names which kinds of unit
# were found to mismatch. It does not change the data.
#
# Rows whose UNIT validate_microclimate() already reports (an empty UNIT, or one
# that cannot measure soil moisture, such as °C) are left to that check, so the
# degrees case above is normally reported there and not here.
#
# The check runs in phase_validate() (phases.R), after validate_temperature and
# before translate_errors. Like validate_temperature, it reads the sheets before
# assembly (norm$data), so it can join the UNIT declared in the Metadata sheet
# with the measurements on the timeseries sheets.
# =============================================================================


# =============================================================================
# REFERENCE: raw soil-moisture range of the TMS-4 logger. No check uses these
# bounds yet. They are meant for a possible future validator of raw
# soil-moisture measurements (TMS-4 only):
#
#   ~100        sensor in ambient air. This is the lower bound; a sustained
#               value means the sensor is uninstalled or exposed.
#   ~800-3000   typical soil moisture range.
#   ~3500       sensor in distilled water. This is the upper bound; reaching
#               it means full submersion or a calibration test.
#
# Candidates for flagging:
#   value < 50 or value > 4000   outside the documented TMS-4 range, which
#                                points to sensor failure, a wrong column or
#                                unit confusion.
#   sustained ~100               SOIL_MOISTURE_RAW_FLATLINE_AIR
#   sustained near upper end     SOIL_MOISTURE_RAW_FLATLINE_WATER
#
# `Soil_moisture_raw` (an uncalibrated count) is not the same as `Soil_moisture`
# (calibrated volumetric water content, % VWC, 0 to 100). Both come from the
# TMS-4 logger but need different validation. validate_temperature() already
# skips a column like these when the Metadata sheet declares another measurement
# for it (.temp_sensor_measurement_lookup).
# =============================================================================


# =============================================================================
# CONFIGURATION
# =============================================================================

# Patterns that sort a declared UNIT string into a bucket. The string is trimmed
# and lower-cased before matching. .sm_classify_unit() tries the buckets in a
# fixed order (instruction text, percent, count, fraction, temperature) and the
# first match wins.
.SM_UNIT_PERCENT   <- "^(%|percent(age)?|pct)$"
.SM_UNIT_COUNT     <- "^(count|counts|raw[ _]?counts?|raw)$"
.SM_UNIT_FRACTION  <- "^(m\u00b3/m\u00b3|m3/m3|m\\^?3/m\\^?3|fraction|vwc|vol(umetric)?[ _]?water[ _]?content)$"
.SM_UNIT_TEMPERATURE <- "^(\u00b0\\s*[ck]|c|celsius|k|kelvin|\u00b0c)$"

# Pattern for a UNIT that still holds the template's instruction text. It
# matches the usual openings of that text, e.g., "Important, especially ...",
# "Report the ..." or "(e.g. ...".
.SM_UNIT_INSTR     <- "^(important|report|unit|\\(e\\.g\\.|e\\.g\\.)"

# Value-range diagnostics. These are loose - the goal is to catch gross
# mis-declarations, not borderline cases.
.SM_PERCENT_MAX_PLAUSIBLE  <- 150       # above this, raw counts
.SM_PERCENT_MIN_FRACTION   <- 1.01      # below this max, likely fraction
.SM_COUNT_MIN_EXPECTED_MAX <- 50        # below this max, likely converted
.SM_FRACTION_MAX_PLAUSIBLE <- 1.5       # above this, % or raw counts


# =============================================================================
# HELPERS
# =============================================================================

# Columns are found with find_col() in flags.R. It ignores case, surrounding
# spaces and a trailing asterisk, which marks a required field.

.sm_empty_flags <- function() {
  data.frame(severity = character(0), flag = character(0),
             column = character(0), description = character(0),
             suggestion = character(0), stringsAsFactors = FALSE)
}

.sm_empty_per_row <- function() {
  data.frame(sheet = character(0), row = integer(0), column = character(0),
             flag_code = character(0), severity = character(0),
             detail = character(0), rdi = character(0),
             stringsAsFactors = FALSE)
}

#' Classify one declared UNIT string into a semantic bucket.
#' Returns one of: "percent", "count", "fraction", "temperature",
#' "instruction", "unknown".
#' @keywords internal
#' @noRd
.sm_classify_unit <- function(u) {
  if (is.null(u) || is.na(u) || !nzchar(trimws(as.character(u)))) {
    return("unknown")
  }
  s <- tolower(trimws(as.character(u)))
  if (grepl(.SM_UNIT_INSTR,       s, perl = TRUE)) return("instruction")
  if (grepl(.SM_UNIT_PERCENT,     s, perl = TRUE)) return("percent")
  if (grepl(.SM_UNIT_COUNT,       s, perl = TRUE)) return("count")
  if (grepl(.SM_UNIT_FRACTION,    s, perl = TRUE)) return("fraction")
  if (grepl(.SM_UNIT_TEMPERATURE, s, perl = TRUE)) return("temperature")
  "unknown"
}

#' Decide whether a declared unit, given as its bucket from .sm_classify_unit(),
#' fits the measurements. Returns a sentence describing the mismatch, or an
#' empty string when there is none. Instruction text, a temperature unit and an
#' unrecognised unit always give a sentence, whatever the measurements; for the
#' percent, count and fraction buckets only the maximum is used. The median and
#' minimum are passed in but not needed.
#' @keywords internal
#' @noRd
.sm_diagnose <- function(bucket, vmax, vmedian, vmin) {
  if (bucket == "instruction") {
    return(paste("UNIT field contains the submission template's",
                 "instruction text (e.g. 'Important, especially if data",
                 "are not in SI units'). The actual unit was never",
                 "declared."))
  }
  if (bucket == "temperature") {
    return(paste("UNIT declares a temperature unit (e.g. \u00b0C) on",
                 "Soil moisture rows. This is the wrong field;",
                 "soil-moisture values are a fraction/percent/count, not",
                 "a temperature."))
  }
  if (bucket == "percent") {
    if (!is.na(vmax) && vmax > .SM_PERCENT_MAX_PLAUSIBLE) {
      return(sprintf(paste("UNIT declared '%%' but observed value range",
                            "goes up to %s, far beyond any plausible",
                            "percentage. These look like raw sensor",
                            "counts (TMS-4 soil-moisture probes output",
                            "raw counts typically 100-3500 unless a",
                            "calibration is applied)."),
                      format(vmax, big.mark = ",")))
    }
    if (!is.na(vmax) && vmax < .SM_PERCENT_MIN_FRACTION) {
      return(sprintf(paste("UNIT declared '%%' but observed value range",
                            "tops out at %s; these look like",
                            "m\u00b3/m\u00b3 volumetric water content",
                            "fractions rather than percentages."),
                      format(vmax)))
    }
  }
  if (bucket == "count") {
    if (!is.na(vmax) && vmax < .SM_COUNT_MIN_EXPECTED_MAX) {
      return(sprintf(paste("UNIT declared 'Count' but observed value",
                            "range tops out at %s; these look like",
                            "converted percentages or fractions, not",
                            "raw logger counts."),
                      format(vmax)))
    }
  }
  if (bucket == "fraction") {
    if (!is.na(vmax) && vmax > .SM_FRACTION_MAX_PLAUSIBLE) {
      return(sprintf(paste("UNIT declared 'm\u00b3/m\u00b3' (fraction)",
                            "but observed value range goes up to %s;",
                            "fractions should stay in [0, 1]. These are",
                            "probably percentages or raw counts."),
                      format(vmax)))
    }
  }
  if (bucket == "unknown") {
    return(paste("UNIT is empty or not recognised as a standard soil-",
                 "moisture unit (%, count, m\u00b3/m\u00b3). Please",
                 "declare the unit so downstream users interpret values",
                 "correctly."))
  }
  ""  # no mismatch
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Cross-checks the UNIT of each Soil moisture sensor against its observed
#' measurements (CTS_VALUES), for one dataset. Returns list(flags, per_row), the
#' standard shape of these checks, so that merge_sh_into_sl() can merge the
#' result into sl_results.
#'
#' @param sheets     Per-dataset list of sheets (norm$data[[id]]).
#' @param identifier Dataset id.
#' @noRd
validate_soil_moisture_unit <- function(sheets, identifier = NULL) {
  empty_result <- list(flags = .sm_empty_flags(),
                        per_row = .sm_empty_per_row())
  if (is.null(sheets) || length(sheets) == 0L) return(empty_result)

  meta_nm <- grep("^metadata$", names(sheets),
                   ignore.case = TRUE, value = TRUE)[1]
  if (is.na(meta_nm)) return(empty_result)
  meta <- sheets[[meta_nm]]
  if (is.null(meta) || !is.data.frame(meta) || nrow(meta) == 0L) {
    return(empty_result)
  }

  mc_idx   <- find_col(meta, "MICROCLIMATE_MEASUREMENT")
  unit_idx <- find_col(meta, "UNIT")
  rdi_idx  <- find_col(meta, "RAW_DATA_IDENTIFIER")
  if (is.na(mc_idx) || is.na(unit_idx) || is.na(rdi_idx)) return(empty_result)

  mc   <- tolower(trimws(as.character(meta[[mc_idx]])))
  unit <- trimws(as.character(meta[[unit_idx]]))
  rdi  <- as.character(meta[[rdi_idx]])
  is_sm <- !is.na(mc) & grepl("soil[ _]moisture", mc)
  if (!any(is_sm)) return(empty_result)
  n_sm <- sum(is_sm)
  # Rows whose UNIT validate_microclimate() already reports are left out here:
  # an empty UNIT, or one that cannot measure soil moisture, such as degrees.
  # Those rows carry a Critical finding, MC_UNIT_MISSING or
  # MC_UNIT_MEASUREMENT_MISMATCH, so a Major about the same cell would say the
  # same thing twice. The rows come from the helper that check uses, so the two
  # checks cannot drift apart.
  handed   <- is_sm & .mc_unit_reported_rows(meta)
  n_handed <- sum(handed)
  is_sm    <- is_sm & !handed
  if (!any(is_sm)) return(empty_result)

  # Find the timeseries sheets.
  ts_names <- if (exists("find_ts_sheets", mode = "function"))
                find_ts_sheets(sheets) else
                grep("time[ _]?series|^timeseries$", names(sheets),
                     ignore.case = TRUE, value = TRUE)
  if (length(ts_names) == 0L) return(empty_result)

  # For each raw data identifier (RDI) of a Soil moisture sensor, and only
  # those, collect statistics of its measurements. The timeseries may still be
  # in the pipeline's wide form, where a CTS_VALUES column may not exist yet, so
  # all columns that are not keys are scanned and converted to numbers.
  rdis_sm <- rdi[is_sm]
  unit_sm <- unit[is_sm]
  stats   <- list()  # keyed by RDI: list(vmax, vmin, vmedian, n)

  for (sname in ts_names) {
    df <- sheets[[sname]]
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) next
    rdi_col <- find_col(df, "RAW_DATA_IDENTIFIER")
    if (is.na(rdi_col)) next
    ts_rdi <- as.character(df[[rdi_col]])
    mask <- ts_rdi %in% rdis_sm
    if (!any(mask)) next
    # Value columns are all columns except the keys. Text in them becomes NA
    # when converted to numbers below.
    keys <- c("RAW_DATA_IDENTIFIER", "YEAR", "MONTH", "DAY", "TIME")
    val_cols <- names(df)[!toupper(names(df)) %in% keys]
    if (length(val_cols) == 0L) next
    for (r in unique(ts_rdi[mask])) {
      rows <- ts_rdi == r & !is.na(ts_rdi)
      if (!any(rows)) next
      # Collect all non-NA numeric values from all value columns.
      vals <- unlist(lapply(val_cols, function(vc) {
        suppressWarnings(as.numeric(df[[vc]][rows]))
      }))
      vals <- vals[is.finite(vals)]
      if (length(vals) == 0L) next
      old <- stats[[r]]
      if (is.null(old)) {
        stats[[r]] <- list(vmax = max(vals), vmin = min(vals),
                            vmedian = stats::median(vals), n = length(vals))
      } else {
        # The same RDI can occur on several timeseries sheets, so the statistics
        # are merged. The median becomes the average of the two medians,
        # weighted by count, because the exact median would need all
        # measurements again. That is good enough for these coarse checks, since
        # .sm_diagnose() does not use the median anyway.
        merged_n <- old$n + length(vals)
        stats[[r]] <- list(
          vmax = max(old$vmax, max(vals)),
          vmin = min(old$vmin, min(vals)),
          vmedian = (old$vmedian * old$n + stats::median(vals) * length(vals)) /
                    merged_n,
          n = merged_n)
      }
    }
  }

  if (length(stats) == 0L) return(empty_result)

  # Per-RDI diagnosis.
  issues <- list()
  for (i in seq_along(rdis_sm)) {
    r  <- rdis_sm[i]
    st <- stats[[r]]
    if (is.null(st)) next
    bucket    <- .sm_classify_unit(unit_sm[i])
    diagnosis <- .sm_diagnose(bucket, st$vmax, st$vmedian, st$vmin)
    if (!nzchar(diagnosis)) next
    issues[[length(issues) + 1L]] <- list(
      rdi = r, unit = unit_sm[i], bucket = bucket,
      vmax = st$vmax, vmin = st$vmin, n = st$n,
      diagnosis = diagnosis,
      meta_row = which(is_sm)[i]
    )
  }

  if (length(issues) == 0L) return(empty_result)

  # Per-row records for the review workbook.
  per_row <- data.frame(
    sheet     = meta_nm,
    row       = vapply(issues, function(x) as.integer(x$meta_row),
                        integer(1)),
    column    = "UNIT",
    flag_code = "SOIL_MOISTURE_UNIT_SUSPICIOUS",
    severity  = "MAJOR",
    detail    = vapply(issues, function(x)
      sprintf("UNIT='%s' on RDI '%s' (range [%s, %s]): %s",
              x$unit, x$rdi, format(x$vmin), format(x$vmax),
              x$diagnosis), character(1)),
    rdi       = vapply(issues, function(x) x$rdi, character(1)),
    stringsAsFactors = FALSE
  )

  # One aggregated MAJOR flag summarising the bucket distribution.
  bucket_counts <- sort(table(vapply(issues, function(x) x$bucket,
                                       character(1))), decreasing = TRUE)
  bucket_summary <- paste(sprintf("%s (n=%d)", names(bucket_counts),
                                    as.integer(bucket_counts)),
                           collapse = ", ")
  sample_detail <- utils::head(unique(vapply(issues, function(x) x$diagnosis,
                                              character(1))), 3L)

  desc <- sprintf(
    paste0("%d of %d Soil moisture sensor(s) have a UNIT declaration ",
           "that is inconsistent with the observed CTS_VALUES range.%s ",
           "Sub-cases: %s. Examples: %s"),
    length(issues), n_sm,
    if (n_handed > 0L)
      sprintf(paste0(" The UNIT of %d more is empty or cannot measure soil ",
                     "moisture, reported as MC_UNIT_MISSING or ",
                     "MC_UNIT_MEASUREMENT_MISMATCH."), n_handed)
    else "",
    bucket_summary,
    paste(sample_detail, collapse = " | ")
  )
  sugg <- paste(
    "You can check each affected sensor's UNIT field. Possible fixes:",
    "(a) TMS-4 raw counts mis-labelled as '%', where UNIT can be changed to",
    "'Count' (or a calibration applied, keeping '%');",
    "(b) m\u00b3/m\u00b3 fractions mis-labelled as '%', where UNIT can be",
    "set to 'm\u00b3/m\u00b3' or values multiplied by 100 if they should",
    "be percentages; (c) non-moisture units (e.g. \u00b0C), where the",
    "UNIT field can be corrected; (d) placeholder text, which can be",
    "replaced with the actual unit string."
  )

  flag_row <- make_flag(
    severity    = "MAJOR",
    flag        = "SOIL_MOISTURE_UNIT_SUSPICIOUS",
    column      = "UNIT",
    description = desc,
    suggestion  = sugg
  )

  list(flags = flag_row, per_row = per_row)
}


#' Run validate_soil_moisture_unit() on every dataset in norm_data. Returns
#' list(results = ...) in the same shape as validate_sensor_height_batch(), so
#' that merge_sh_into_sl() can add the results to the combined per-dataset
#' results. A dataset that fails is skipped with a warning.
#' @noRd
validate_soil_moisture_unit_batch <- function(norm_data, verbose = TRUE) {
  if (is.null(norm_data) || length(norm_data) == 0L) {
    return(list(results = list()))
  }
  ids <- names(norm_data)
  n   <- length(ids)
  results <- setNames(vector("list", n), ids)
  for (i in seq_along(ids)) {
    id <- ids[i]
    tryCatch({
    sheets <- norm_data[[id]]
    res <- validate_soil_moisture_unit(sheets, identifier = id)
    results[[id]] <- res
    if (verbose) {
      n_flagged <- if (is.null(res$flags)) 0L else nrow(res$flags)
      tag <- if (n_flagged == 0L) "OK"
              else sprintf("%d sensor(s) flagged", nrow(res$per_row))
      message(sprintf("  [sm-unit] %d/%d  %-30s %s", i, n, id, tag))
    }
    }, error = function(e) {
      .note_check_error("validate_soil_moisture_unit", id, e)
      warning(sprintf(
      "validate_soil_moisture_unit [%s]: %s (dataset skipped)",
      id, conditionMessage(e)))
    })
  }
  list(results = results)
}
