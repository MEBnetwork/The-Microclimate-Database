# =============================================================================
# validate_sensor_height.R
#
# SENSOR_HEIGHT suspicious-unit check.
#
# The SENSOR_HEIGHT column of the METADATA sheet is meant to be in centimetres,
# but some submitters enter millimetres or metres. The schema does not catch
# this, because it declares no numeric bounds for SENSOR_HEIGHT. This module
# flags values in one of two bands where the unit is probably wrong:
#
#   |SENSOR_HEIGHT| > 1000 cm  (i.e., more than 10 m)
#       The value is probably in mm. (15 m flux-tower deployments exist but are rare.)
#
#   0 < |SENSOR_HEIGHT| < 1 cm
#       The value is probably in m. (Sub-cm surface-contact sensors exist but are rare.)
#
# Neither band is certainly wrong, because legitimate extremes exist in both
# directions. The finding is therefore Minor (advisory) and asks the curator to
# confirm the unit. Values of exactly 0, 1 or 1000 are not flagged, because the
# comparisons are strict. 0 is a legitimate surface-level height, and 1 and 1000
# are plausible as genuine centimetre values, so the boundary respects what the
# submitter entered.
#
# Related cases are checked elsewhere and are not repeated here:
#   * A missing SENSOR_HEIGHT is reported by validate_microclimate (MC_HEIGHT_MISSING) for measurements that need a height, and by the schema check for the others.
#   * A sign that does not fit the measurement is MC_HEIGHT_DOMAIN_MISMATCH, also from validate_microclimate.
#   * SENSOR_LENGTH, a different column, is checked by validate_sensor_length.
# This module only looks at the size of the number as submitted.
#
# phase_validate (phases.R) runs this check right after validate_sensor_length
# and merges its results into the sensor-length results (sl_results) with
# merge_sh_into_sl() below. That way translate_errors, per_row_issues and
# export_annotated, which build the findings, need no new parameter.
# =============================================================================


# =============================================================================
# CONFIGURATION
# =============================================================================

# Size bands (cm) that trigger the suspicious-unit finding. The comparisons are
# strict on both sides, because a submitter who types "1" or "1000" on purpose
# should not be second-guessed.
.SH_UPPER_CM <- 1000    # |value| > UPPER -> probably mm
.SH_LOWER_CM <- 1       # 0 < |value| < LOWER -> probably m

.SH_VALUE_COL <- "SENSOR_HEIGHT"
.SH_RDI_COL   <- "RAW_DATA_IDENTIFIER"


# =============================================================================
# HELPERS - mirror validate_sensor_length's shape
# =============================================================================

# Columns are found with the shared find_col() in flags.R. It ignores capitals,
# surrounding spaces and a trailing `*`, which marks a required field.

.sh_empty_flags <- function() {
  data.frame(severity    = character(0),
             flag        = character(0),
             column      = character(0),
             description = character(0),
             suggestion  = character(0),
             stringsAsFactors = FALSE)
}

.sh_empty_per_row <- function() {
  data.frame(sheet = character(0), row = integer(0), column = character(0),
             flag_code = character(0), severity = character(0),
             detail = character(0), rdi = character(0),
             stringsAsFactors = FALSE)
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Checks SENSOR_HEIGHT for size bands that suggest a unit error, such as mm or
#' m entered as cm. Returns a list with flags and per_row, the same shape as
#' validate_sensor_length() returns, so that merge_sh_into_sl() can combine the
#' two results.
#'
#' @param metadata_df METADATA data.frame.
#' @param identifier  Dataset id (accepted for symmetry; unused).
#' @return list(flags, per_row).
#' @noRd
validate_sensor_height <- function(metadata_df, identifier = NULL) {
  empty_result <- list(flags = .sh_empty_flags(),
                       per_row = .sh_empty_per_row())
  if (is.null(metadata_df) || !is.data.frame(metadata_df) ||
      nrow(metadata_df) == 0L) return(empty_result)

  h_idx <- find_col(metadata_df, .SH_VALUE_COL)
  if (is.na(h_idx)) return(empty_result)  # column absent -> nothing to check

  h_raw <- as.character(metadata_df[[h_idx]])
  h_num <- suppressWarnings(as.numeric(h_raw))

  rdi_idx <- find_col(metadata_df, .SH_RDI_COL)
  rdis    <- if (is.na(rdi_idx)) rep(NA_character_, length(h_raw))
             else as.character(metadata_df[[rdi_idx]])

  # Classify each row into: "mm" (too large), "m" (too small non-zero),
  # or NA (clean / missing / exactly-on-boundary). Vectorised.
  band <- rep(NA_character_, length(h_num))
  is_num <- !is.na(h_num)
  abs_h  <- abs(h_num)
  band[is_num & abs_h > .SH_UPPER_CM]                         <- "mm"
  band[is_num & abs_h > 0 & abs_h < .SH_LOWER_CM]             <- "m"

  hit_idx <- which(!is.na(band))
  if (length(hit_idx) == 0L) return(empty_result)

  # The per-row data frame: one entry per flagged METADATA row, with a detail
  # specific to its band, so the review workbook explains each row by itself.
  per_row <- data.frame(
    sheet     = "METADATA",
    row       = as.integer(hit_idx),
    column    = .SH_VALUE_COL,
    flag_code = "SENSOR_HEIGHT_SUSPICIOUS_UNIT",
    severity  = "MINOR",
    detail    = vapply(hit_idx, function(i) {
      if (identical(band[i], "mm"))
        sprintf("SENSOR_HEIGHT = %s cm (|value| > %g cm). If the value is actually in mm, divide by 10.",
                format(h_num[i]), .SH_UPPER_CM)
      else
        sprintf("SENSOR_HEIGHT = %s cm (0 < |value| < %g cm). If the value is actually in m, multiply by 100.",
                format(h_num[i]), .SH_LOWER_CM)
    }, character(1)),
    rdi       = rdis[hit_idx],
    stringsAsFactors = FALSE
  )

  flags <- .sh_build_summary_flag(h_num, rdis, band, hit_idx)
  list(flags = flags, per_row = per_row)
}


#' Runs validate_sensor_height() on the METADATA sheet of every dataset in
#' `norm_data`. The result has the same shape as validate_sensor_length_batch(),
#' so merge_sh_into_sl() can combine the two for each dataset.
#' @noRd
validate_sensor_height_batch <- function(norm_data) {
  if (is.null(norm_data) || length(norm_data) == 0L) {
    return(list(results = list()))
  }
  results <- setNames(vector("list", length(norm_data)), names(norm_data))
  for (id in names(norm_data)) {
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) {
      results[[id]] <- list(flags = .sh_empty_flags(),
                            per_row = .sh_empty_per_row())
      next
    }
    nms <- names(sheets)
    meta_idx <- which(grepl("^metadata$", nms, ignore.case = TRUE))
    if (length(meta_idx) == 0L) {
      results[[id]] <- list(flags = .sh_empty_flags(),
                            per_row = .sh_empty_per_row())
      next
    }
    sname <- nms[meta_idx[1]]
    res <- validate_sensor_height(sheets[[sname]], identifier = id)
    if (nrow(res$per_row) > 0L) res$per_row$sheet <- sname
    results[[id]] <- res
  }
  list(results = results)
}


#' Merges the per-dataset results in `sh_results` into `sl_results` (both:
#' dataset id -> list(flags, per_row)). phase_validate (phases.R) calls it for
#' several checks, so that translate_errors, per_row_issues and export_annotated
#' read one combined list. A dataset that is in only one of the two lists keeps
#' that result.
#' @noRd
merge_sh_into_sl <- function(sl_results, sh_results) {
  if (length(sh_results) == 0L) return(sl_results)
  for (id in names(sh_results)) {
    sl <- sl_results[[id]]
    sh <- sh_results[[id]]
    if (is.null(sh)) next
    if (is.null(sl)) {
      sl_results[[id]] <- sh
      next
    }
    # rbind only when both parts have rows, otherwise the column-type
    # promotion in rbind can coerce integer row -> character.
    combined_flags <- if (nrow(sh$flags) == 0L) sl$flags
                      else if (nrow(sl$flags) == 0L) sh$flags
                      else rbind(sl$flags, sh$flags)
    combined_pr    <- if (nrow(sh$per_row) == 0L) sl$per_row
                      else if (nrow(sl$per_row) == 0L) sh$per_row
                      else rbind(sl$per_row, sh$per_row)
    sl_results[[id]] <- list(flags = combined_flags, per_row = combined_pr)
  }
  sl_results
}


# =============================================================================
# FLAG BUILDER
# =============================================================================

#' Builds one finding per dataset that describes the bands that fired (mm, m or
#' both), with the number of rows and some sample values for each. This keeps
#' the Errors table in Section 4 of the PDF report compact: one row per dataset
#' for this check.
#' @keywords internal
#' @noRd
.sh_build_summary_flag <- function(h_num, rdis, band, hit_idx) {
  n_mm <- sum(band == "mm", na.rm = TRUE)
  n_m  <- sum(band == "m",  na.rm = TRUE)

  # A sample of the flagged values, most common first (validate_temperature
  # orders its sample the same way).
  mm_vals <- h_num[band == "mm" & !is.na(band)]
  m_vals  <- h_num[band == "m"  & !is.na(band)]
  fmt_sample <- function(vals) {
    if (length(vals) == 0L) return(NA_character_)
    tab <- sort(table(vals), decreasing = TRUE)
    paste(formatC(as.numeric(names(utils::head(tab, 5L))), format = "g"),
          collapse = ", ")
  }
  mm_sample <- fmt_sample(mm_vals)
  m_sample  <- fmt_sample(m_vals)

  # Describe each band that has flagged rows, so the description is a single
  # clause when only one band is active.
  parts <- character(0)
  if (n_mm > 0L) {
    parts <- c(parts, sprintf(
      "%d row%s with |SENSOR_HEIGHT| > %g cm (probable unit: mm; sample values: %s)",
      n_mm, if (n_mm == 1L) "" else "s", .SH_UPPER_CM, mm_sample))
  }
  if (n_m > 0L) {
    parts <- c(parts, sprintf(
      "%d row%s with 0 < |SENSOR_HEIGHT| < %g cm (probable unit: m; sample values: %s)",
      n_m, if (n_m == 1L) "" else "s", .SH_LOWER_CM, m_sample))
  }

  sample_str <- if (exists(".format_rdi_sample", mode = "function"))
    .format_rdi_sample(rdis[hit_idx], n_rows = length(hit_idx))
  else ""

  desc <- sprintf(
    paste0("SENSOR_HEIGHT value(s) in suspicious-unit band(s): %s. ",
           "SENSOR_HEIGHT is expected in cm. Legitimate extremes exist ",
           "(10+ m flux towers, sub-cm surface-contact sensors) so this ",
           "finding is advisory - confirm the unit before correcting. %s"),
    paste(parts, collapse = "; "), sample_str)

  sugg <- paste(
    "Check the affected METADATA rows. If the submitter used mm,",
    "divide SENSOR_HEIGHT by 10 to convert to cm. If they used m,",
    "multiply by 100. If the extreme magnitude is real (e.g. a flux",
    "tower or a surface-contact micro-probe), add a SENSOR_COMMENTS",
    "note about the unusual geometry and leave the value unchanged.")

  make_flag(severity    = "MINOR",
            flag        = "SENSOR_HEIGHT_SUSPICIOUS_UNIT",
            column      = .SH_VALUE_COL,
            description = desc,
            suggestion  = sugg)
}
