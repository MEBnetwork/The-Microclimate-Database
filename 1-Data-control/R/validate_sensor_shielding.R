# =============================================================================
# validate_sensor_shielding.R
#
# Conditional SENSOR_SHIELDING handling, split by sensor type. phase_clean sets
# a default of "NO", and phase_validate sets it again for the sensors whose
# height clean left open. phase_validate also runs a Critical check:
#
#   above-ground temperature or humidity sensor (MICROCLIMATE_MEASUREMENT is
#       temperature or humidity, and SENSOR_HEIGHT > 0): empty SENSOR_SHIELDING ->
#       SENSOR_SHIELDING_MISSING (Critical: a radiation shield materially
#       affects both measurements, so the submitter must state it).
#   everything else (buried, at the surface, or a measurement a shield does not
#       affect): empty SENSOR_SHIELDING -> default "NO" (default_sensor_shielding_batch).
#
# When SENSOR_SHIELDING is absent entirely (e.g., a soil-temperature-only
# dataset), the default step first adds the column, then fills the rows a shield
# does not affect.
#
# The structure follows validate_sensor_length.R. The Critical finding joins the
# results of the other METADATA checks, which are collected in the sl_results
# list by merge_sh_into_sl() in validate_sensor_height.R. translate_errors files
# it under its own severity, in report$METADATA$Critical, so it blocks the
# verdict.
#
# The SENSOR_SHIELDING_TYPE checks, row by row and starting from the shield
# answer, are further down (added in v0.9.100). They cover the value written to
# the submission package (YES, NO or NA), the transformation record of each
# rewrite, and the findings SENSOR_SHIELDING_TYPE_MISSING, _UNEXPECTED,
# _INVALID_VALUE and _ADJUSTED.
# =============================================================================

.SS_SHIELD_COL <- "SENSOR_SHIELDING"
.SS_MEAS_COL   <- "MICROCLIMATE_MEASUREMENT"
.SS_HEIGHT_COL <- "SENSOR_HEIGHT"
.SS_RDI_COL    <- "RAW_DATA_IDENTIFIER"

# Columns are found with the shared find_col() in flags.R. It ignores capitals,
# surrounding spaces and a trailing `*`, which marks a required field.

# Measurements a radiation shield materially affects, so the submitter has to
# say whether one was used instead of the app assuming an answer.
#
# Temperature is the obvious one. Humidity belongs here too: of the above-ground
# humidity rows that carry an answer, 90% say YES (783 of 868, across 30
# datasets), a higher rate than the 74% for temperature. Otherwise, 70 humidity
# rows across 7 datasets would be silently recorded as unshielded, against what
# the other submitters report.
#
# Everything else stays out on the same evidence. Above ground, radiation and
# light sensors answer YES 13% of the time, and wind, precipitation and pressure
# sensors never do, so defaulting those to "NO" answers them correctly.
#
# The pattern has a separate branch for RH, because the canonical vocabulary
# value is RELATIVE_HUMIDITY but submitters write the bare abbreviation, and the
# pattern is applied to whatever survived the canonicalisation. RH must stand
# between non-letters rather than at \b word boundaries, so "ABSOLUTE_RH"
# matches and a word merely containing the letters RH does not.
.SS_SHIELDED_MEASUREMENT_RX <- "temp|humid|(^|[^A-Za-z])RH([^A-Za-z]|$)"

#' TRUE where a radiation shield would materially affect the measurement and the
#' sensor sits above ground: a temperature or humidity measurement with a
#' SENSOR_HEIGHT above 0. The measurement is matched by pattern
#' (.SS_SHIELDED_MEASUREMENT_RX), so "TEMPERATURE", "Air temperature", "Relative
#' humidity" and "RH" all count, and so does "Soil temperature" when its height
#' is above 0. Every other row is left to the default of "NO".
#' @keywords internal
#' @noRd
.ss_needs_shielding <- function(meas, height_num) {
  affected <- !is.na(meas) & grepl(.SS_SHIELDED_MEASUREMENT_RX, meas,
                                   ignore.case = TRUE, perl = TRUE)
  is_above <- !is.na(height_num) & height_num > 0
  affected & is_above
}

#' @keywords internal
#' @noRd
.ss_is_empty <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))

# Values in SENSOR_SHIELDING that are present but say nothing about whether a
# shield was used. On the rows where an empty cell is set to "NO" (every sensor
# except an above-ground temperature or humidity sensor), a matching value is
# set to "NO" too. The step runs twice: during cleaning it skips a temperature
# or humidity sensor whose height is missing or on the wrong side of the
# surface, and phase_validate runs it again once the app's answers are in.
#
# The list is narrow on purpose, and each pattern comes from values found in
# submitted files. A value that says something about shielding must never be
# added, e.g., "UNDER SHRUB". A bare "NOT" is left out too: it is probably a
# cut-off "not shielded", but nothing confirms that. The patterns ignore
# capitals and cover a value that starts with NA as a word (e.g., "NA, sensor
# underground") and wording that says the sensor is underground, buried or
# placed in something or in a soil (e.g., "PLACED IN A SOIL").
# TODO: Narrow the "placed in" pattern, which also matches wording that
# describes a shield.
.SS_NO_CLAIM_RX <- paste(
  "^NA\\b",
  "\\bunderground\\b", "\\bburied\\b",
  "\\bplaced\\s+in\\b", "\\bin\\s+(a|the)\\s+soil\\b",
  sep = "|")

#' TRUE where a SENSOR_SHIELDING cell holds a value that says nothing about
#' whether a shield was used. Two kinds of value count: one that matches the
#' wording patterns above (capitals ignored), and a measurement name pasted into
#' this column by mistake (e.g., "SOIL_MOISTURE"). A pasted measurement is
#' recognised because it is one of the allowed MICROCLIMATE_MEASUREMENT values
#' (`meas_vocab`), so it needs no list of its own. Both sides are compared after
#' normalise_val(), so capitals do not matter and a space counts as an
#' underscore (e.g., "SOIL MOISTURE" matches, "SOILMOISTURE" does not). An NA or
#' blank cell is always FALSE.
#' @param x           SENSOR_SHIELDING values.
#' @param meas_vocab  Allowed MICROCLIMATE_MEASUREMENT values, or NULL to skip
#'                    that half of the test.
#' @keywords internal
#' @noRd
.ss_makes_no_claim <- function(x, meas_vocab = NULL) {
  v <- trimws(as.character(x))
  out <- !is.na(v) & nzchar(v) & grepl(.SS_NO_CLAIM_RX, v, ignore.case = TRUE,
                                       perl = TRUE)
  if (length(meas_vocab)) {
    out <- out | (!is.na(v) & nzchar(v) &
                    normalise_val(v) %in% normalise_val(meas_vocab))
  }
  out
}


# =============================================================================
# PHASE_CLEAN - default-to-NO (and add the column when missing)
# =============================================================================

#' Default empty SENSOR_SHIELDING to "NO" for every row a radiation shield does
#' not affect, across each dataset's METADATA sheet. Adds the column (all NA)
#' first when it is missing entirely. Above-ground temperature and humidity rows
#' are left empty for validate_sensor_shielding() to flag as Critical. Caller
#' assigns the return.
#'
#' A cell holding something that makes no claim about shielding ("NA, sensor
#' underground", "PLACED IN A SOIL", or a value copied from the measurement
#' column) counts as empty here, so it defaults the same way. Otherwise, those
#' rows would be reported as a vocabulary violation and block the submission,
#' over an answer the sensor's own depth already settles.
#'
#' For two kinds of row, the side of the surface the sensor is on is not settled
#' yet, because an answer given in the app after the clean phase can still
#' change it: a sensor whose measurement needs a height and has none (the height
#' question), and a sensor whose height has the wrong sign for its measurement,
#' such as a humidity sensor at -15 cm (the sign question, whose fix changes it
#' to +15). With `defer_open_height = TRUE` (phase_clean), such a row that a
#' shield would affect is left alone. phase_validate runs this function again
#' with the default FALSE once the app's answers are in, and the rule then
#' decides on the side the sensor ends up on, as for any other sensor. At that
#' point an unknown height still counts as not above ground, and a sign left as
#' it is stays below ground and gets "NO".
#'
#' @param norm_data Named list of datasets.
#' @param schema    Optional parse_schema() object. Supplies the
#'                  MICROCLIMATE_MEASUREMENT vocabulary used to spot a value
#'                  copied from that column; omit it and that test is skipped.
#' @param defer_open_height Leave a temperature or humidity sensor for the
#'                  second pass when its measurement needs a height
#'                  (.mc_height_required) and its height is unknown, or when its
#'                  height is on the wrong side of the surface
#'                  (.mc_wrong_sign_rows). Default FALSE.
#' @noRd
default_sensor_shielding_batch <- function(norm_data, schema = NULL,
                                           defer_open_height = FALSE) {
  meas_vocab <- if (!is.null(schema) && !is.null(schema$rules$METADATA))
    schema$rules$METADATA[[.SS_MEAS_COL]]$values else NULL
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (!is.list(sheets)) next
    mnm <- grep("^metadata$", names(sheets), ignore.case = TRUE, value = TRUE)[1]
    if (is.na(mnm)) next
    meta <- sheets[[mnm]]
    if (is.null(meta) || !is.data.frame(meta) || nrow(meta) == 0L) next

    added <- FALSE
    si <- find_col(meta, .SS_SHIELD_COL)
    if (is.na(si)) { meta[[.SS_SHIELD_COL]] <- NA_character_; si <- ncol(meta); added <- TRUE }

    mi <- find_col(meta, .SS_MEAS_COL)
    hi <- find_col(meta, .SS_HEIGHT_COL)
    meas   <- if (is.na(mi)) rep(NA_character_, nrow(meta)) else as.character(meta[[mi]])
    height <- if (is.na(hi)) rep(NA_real_, nrow(meta))
              else suppressWarnings(as.numeric(as.character(meta[[hi]])))

    safe     <- !.ss_needs_shielding(meas, height)
    if (isTRUE(defer_open_height)) {
      shieldable <- grepl(.SS_SHIELDED_MEASUREMENT_RX, meas, ignore.case = TRUE,
                          perl = TRUE)
      open <- (.mc_height_required(meas) & is.na(height)) |
        .mc_wrong_sign_rows(meas, height)
      safe <- safe & !(shieldable & open)
    }
    original <- as.character(meta[[si]])
    blank    <- .ss_is_empty(meta[[si]]) & safe
    noclaim  <- .ss_makes_no_claim(meta[[si]], meas_vocab) & safe
    fill     <- blank | noclaim
    n    <- sum(fill)
    if (n == 0L && !added) next
    if (n > 0L) meta[[si]][fill] <- "NO"
    norm_data[[id]][[mnm]] <- meta

    if (n > 0L && exists("record_transformation", mode = "function")) {
      .row_sample <- function(idx) if (exists(".format_row_index_sample",
                                              mode = "function"))
        .format_row_index_sample(idx) else NA_character_
      if (any(blank)) {
        record_transformation(
          id, stage = "default_sensor_shielding", kind = "coerce_value",
          sheet = "METADATA", column = .SS_SHIELD_COL,
          original = "(empty)", canonical = "NO", n_affected = sum(blank),
          sample = .row_sample(which(blank)),
          note = sprintf(paste0("Empty SENSOR_SHIELDING defaulted to 'NO' for %d ",
                                "sensor(s) a shield does not apply to%s."),
                         sum(blank), if (added) "; column was missing and added" else ""))
      }
      # One record per distinct wording, so the log names what was replaced
      # rather than lumping it under "(empty)".
      for (val in unique(original[noclaim])) {
        idx <- which(noclaim & original == val)
        record_transformation(
          id, stage = "default_sensor_shielding", kind = "coerce_value",
          sheet = "METADATA", column = .SS_SHIELD_COL,
          original = val, canonical = "NO", n_affected = length(idx),
          sample = .row_sample(idx),
          note = sprintf(paste0("SENSOR_SHIELDING read '%s' on %d ",
                                "sensor(s) a shield does not apply to, and does not say ",
                                "whether a shield was used, so it was recorded as 'NO'."),
                         val, length(idx)))
      }
    }
    if (n > 0L || added)
      message(sprintf("  [%s] sensor shielding: %d empty -> 'NO'%s",
                      id, n, if (added) " (added missing column)" else ""))
    }, error = function(e) {
      .note_check_error("default_sensor_shielding", id, e)
      warning(sprintf(
      "default_sensor_shielding [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}


# =============================================================================
# PHASE_VALIDATE - CRITICAL for above-ground temperature and humidity sensors
# =============================================================================

#' Whether a sheet is the one the shield check reads.
#' validate_sensor_shielding_batch() and the schema's hand-off both use it, so a
#' sheet the check never sees (e.g., "Metadata " or "Metadata_") is never handed
#' to it. The default in the clean phase makes the same test with grep().
#' @keywords internal
#' @noRd
.ss_reads_sheet <- function(nm) grepl("^metadata$", nm, ignore.case = TRUE)

#' The rows of one METADATA sheet that SENSOR_SHIELDING_MISSING names: an
#' above-ground temperature or humidity sensor whose SENSOR_SHIELDING is empty
#' (NA, "" or blanks). All FALSE when MICROCLIMATE_MEASUREMENT or SENSOR_HEIGHT
#' is absent, since the check then cannot classify the sensors and skips. The
#' schema hands these rows to this check (`rows_checked_by` in
#' .SCHEMA_RULE_OVERRIDES). A blank shield therefore gives this one Critical
#' finding and not also the schema's empty-column finding.
#' @keywords internal
#' @noRd
.ss_missing_rows <- function(metadata_df) {
  n <- if (is.data.frame(metadata_df)) nrow(metadata_df) else 0L
  if (!n) return(logical(0))
  mi <- find_col(metadata_df, .SS_MEAS_COL)
  hi <- find_col(metadata_df, .SS_HEIGHT_COL)
  if (is.na(mi) || is.na(hi)) return(rep(FALSE, n))   # can't classify -> skip
  si <- find_col(metadata_df, .SS_SHIELD_COL)
  meas   <- as.character(metadata_df[[mi]])
  height <- suppressWarnings(as.numeric(as.character(metadata_df[[hi]])))
  shield <- if (is.na(si)) rep(NA_character_, n) else as.character(metadata_df[[si]])
  .ss_needs_shielding(meas, height) & .ss_is_empty(shield)
}

#' Validate SENSOR_SHIELDING on one METADATA sheet: the missing shield answer of
#' an above-ground temperature or humidity sensor (Critical), and, row by row,
#' the shield type that does not fit the shield answer (.ss_type_findings).
#' @return list(flags, per_row) - same shape as validate_sensor_length().
#' @noRd
validate_sensor_shielding <- function(metadata_df, identifier = NULL) {
  miss <- .ss_missing_result(metadata_df)
  typ  <- .ss_type_findings(metadata_df)
  if (!nrow(typ$per_row)) return(miss)
  if (!nrow(miss$per_row)) return(typ)
  list(flags = rbind(miss$flags, typ$flags),
       per_row = rbind(miss$per_row, typ$per_row))
}

#' The SENSOR_SHIELDING_MISSING finding of one METADATA sheet.
#' @return list(flags, per_row) - same shape as validate_sensor_length().
#' @keywords internal
#' @noRd
.ss_missing_result <- function(metadata_df) {
  empty_pr <- data.frame(sheet=character(0), row=integer(0), column=character(0),
                         flag_code=character(0), severity=character(0),
                         detail=character(0), rdi=character(0), stringsAsFactors=FALSE)
  empty_result <- list(flags = data.frame(), per_row = empty_pr)
  if (is.null(metadata_df) || !is.data.frame(metadata_df) || nrow(metadata_df) == 0L)
    return(empty_result)

  rows <- which(.ss_missing_rows(metadata_df))
  if (!length(rows)) return(empty_result)
  hi <- find_col(metadata_df, .SS_HEIGHT_COL)
  ri <- find_col(metadata_df, .SS_RDI_COL)
  height <- suppressWarnings(as.numeric(as.character(metadata_df[[hi]])))
  rdis   <- if (is.na(ri)) rep(NA_character_, nrow(metadata_df)) else as.character(metadata_df[[ri]])

  per_row <- data.frame(
    sheet = "METADATA", row = rows, column = .SS_SHIELD_COL,
    flag_code = "SENSOR_SHIELDING_MISSING", severity = "CRITICAL",
    detail = sprintf(paste0("Above-ground sensor (SENSOR_HEIGHT = %s cm) with no ",
                            "SENSOR_SHIELDING. A radiation shield materially affects ",
                            "temperature and humidity measurements, so it needs to be ",
                            "stated."),
                     format(height[rows])),
    rdi = ifelse(is.na(rdis[rows]), NA_character_, rdis[rows]),
    stringsAsFactors = FALSE)

  flag <- make_flag(
    severity = "CRITICAL", flag = "SENSOR_SHIELDING_MISSING", column = .SS_SHIELD_COL,
    description = sprintf(paste0("%d temperature or humidity sensor(s) above ground ",
                                "(SENSOR_HEIGHT greater than 0) have no ",
                                "SENSOR_SHIELDING value. Whether a radiation shield ",
                                "was used strongly affects both measurements, so it needs ",
                                "to be stated rather than assumed."),
                         length(rows)),
    suggestion = paste("Fill SENSOR_SHIELDING (Yes/No) for the affected sensors.",
                       "Sensors in the ground, and measurements a shield does not",
                       "affect, are recorded as 'NO' automatically; only",
                       "above-ground temperature and humidity sensors need an",
                       "explicit value."))
  list(flags = flag, per_row = per_row)
}

#' The SENSOR_SHIELDING_TYPE findings of one METADATA sheet, row by row (see the
#' table under the SENSOR_SHIELDING_TYPE header below): _MISSING and _UNEXPECTED
#' (Major) and _INVALID_VALUE (Minor), one finding per code, with its rows in
#' `per_row`. The text of each finding is the glossary entry's. The rows are the
#' sheet's row positions, as for SENSOR_SHIELDING_MISSING.
#' @return list(flags, per_row) - same shape as validate_sensor_length().
#' @keywords internal
#' @noRd
.ss_type_findings <- function(metadata_df) {
  empty_pr <- data.frame(sheet=character(0), row=integer(0), column=character(0),
                         flag_code=character(0), severity=character(0),
                         detail=character(0), rdi=character(0), stringsAsFactors=FALSE)
  empty_result <- list(flags = data.frame(), per_row = empty_pr)
  if (is.null(metadata_df) || !is.data.frame(metadata_df) || nrow(metadata_df) == 0L)
    return(empty_result)

  plan <- .ss_type_plan(metadata_df)
  ri <- find_col(metadata_df, .SS_RDI_COL)
  rdis <- if (is.na(ri)) rep(NA_character_, nrow(metadata_df)) else as.character(metadata_df[[ri]])

  flags <- list(); per_row <- list()
  for (code in c("SENSOR_SHIELDING_TYPE_MISSING", "SENSOR_SHIELDING_TYPE_UNEXPECTED",
                 "SENSOR_SHIELDING_TYPE_INVALID_VALUE")) {
    rows <- which(plan$finding == code)
    if (!length(rows)) next
    g <- .FLAG_GLOSSARY[[code]]
    sev <- toupper(g$severity)
    per_row[[length(per_row) + 1L]] <- data.frame(
      sheet = "METADATA", row = rows, column = .SS_TYPE_COL,
      flag_code = code, severity = sev, detail = g$description,
      rdi = ifelse(is.na(rdis[rows]), NA_character_, rdis[rows]),
      stringsAsFactors = FALSE)
    flags[[length(flags) + 1L]] <- make_flag(
      severity = sev, flag = code, column = .SS_TYPE_COL,
      description = g$description, suggestion = g$suggestion)
  }
  if (!length(flags)) return(empty_result)
  list(flags = do.call(rbind, flags), per_row = do.call(rbind, per_row))
}

#' Batch wrapper - mirror validate_sensor_length_batch().
#' @noRd
validate_sensor_shielding_batch <- function(norm_data) {
  empty_pr <- data.frame(sheet=character(0), row=integer(0), column=character(0),
                         flag_code=character(0), severity=character(0),
                         detail=character(0), rdi=character(0), stringsAsFactors=FALSE)
  if (is.null(norm_data) || length(norm_data) == 0L) return(list(results = list()))
  results <- setNames(vector("list", length(norm_data)), names(norm_data))
  for (id in names(norm_data)) {
    sheets <- norm_data[[id]]
    mi <- which(.ss_reads_sheet(names(sheets)))
    if (!length(mi)) { results[[id]] <- list(flags = data.frame(), per_row = empty_pr); next }
    sname <- names(sheets)[mi[1]]
    res <- validate_sensor_shielding(sheets[[sname]], identifier = id)
    if (nrow(res$per_row) > 0L) res$per_row$sheet <- sname
    results[[id]] <- res
  }
  list(results = results)
}


# =============================================================================
# SENSOR_SHIELDING_TYPE - row by row, shield first
# =============================================================================
#
# BEXIS needs Yes, No or NA in SENSOR_SHIELDING_TYPE. Yes means a homemade
# shield, No a company-provided one and NA no shield, so a sensor without a
# shield has NA and a sensor with one has Yes or No. In the package the type is
# written the way SENSOR_SHIELDING is: YES, NO or NA. With the answers read
# case-insensitively and trimmed, the rows are:
#
#   SENSOR_SHIELDING  type                    package        finding
#   NO                NA or empty             as it is       none
#   NO                "No" (or N)             NA             SENSOR_SHIELDING_TYPE_ADJUSTED
#   NO                "Yes", Y, a Yes word    as sent        SENSOR_SHIELDING_TYPE_UNEXPECTED (MAJOR)
#   YES               Yes or No, any capitals YES / NO       none (a standardised value)
#   YES               Y or N, a Yes word,     YES / NO       SENSOR_SHIELDING_TYPE_ADJUSTED
#                     a No word
#   YES               NA or empty             as it is       SENSOR_SHIELDING_TYPE_MISSING (MAJOR)
#   YES               any other text          as sent        SENSOR_SHIELDING_TYPE_INVALID_VALUE (MINOR)
#   no answer         anything                as it is       none (SENSOR_SHIELDING_MISSING
#                                                            answers a missing shield where needed)
#
# Each rewrite gets a transformation record. A rewrite that only changes the
# capitals or the spaces of the answer is a standardisation and shows on the
# Transformations tab alone. A rewrite to another word (e.g., Y for Yes) or to
# different content (e.g., No as NA, Homemade as YES) is routed to the Adjusted
# finding SENSOR_SHIELDING_TYPE_ADJUSTED by .route_shield_type_adjustments. The
# review workbook's data sheets are written from the submitted copy, so they
# keep the values as sent.
# TODO: Handle a sensor without a shield whose type is a No word or other text.
# For now it is left as it is, with nothing written and no finding.

.SS_TYPE_COL <- "SENSOR_SHIELDING_TYPE"

# The plain words for the two answers. Yes (homemade) and No (company-provided)
# are the template's own words; these are the other ways of saying them that
# we accept. Compared in upper case with runs of blanks as one blank.
.SS_TYPE_YES_WORDS <- c("HOMEMADE", "HOME-MADE", "HOME MADE", "SELF-MADE",
                        "SELFMADE", "DIY")
.SS_TYPE_NO_WORDS  <- c("COMPANY-PROVIDED", "COMPANY PROVIDED", "COMMERCIAL",
                        "MANUFACTURER")

# The stages of the two kinds of rewrite, in the transformation log.
.SS_TYPE_STAGE_STANDARDISED <- "sensor_shield_type_standardised"
.SS_TYPE_STAGE_ADJUSTED     <- "sensor_shield_type_adjusted"

#' TRUE where a SENSOR_SHIELDING_TYPE cell says nothing: NA, blank, or a typed
#' "NA" (clean reads that as empty too, so a caller that has not run it agrees).
#' @keywords internal
#' @noRd
.ss_type_empty <- function(x) {
  v <- toupper(trimws(as.character(x)))
  is.na(v) | !nzchar(v) | v %in% c("NA", "N/A")
}

#' What a SENSOR_SHIELDING_TYPE cell says: "empty", "yes" (Yes or Y), "no" (No
#' or N), "yes_word" (a plain word for a homemade shield), "no_word" (a plain
#' word for a company-provided one), or "other".
#' @keywords internal
#' @noRd
.ss_type_kind <- function(x) {
  v <- toupper(gsub("[[:space:]]+", " ", trimws(as.character(x))))
  out <- rep("other", length(v))
  out[v %in% c("YES", "Y")] <- "yes"
  out[v %in% c("NO", "N")] <- "no"
  out[v %in% .SS_TYPE_YES_WORDS] <- "yes_word"
  out[v %in% .SS_TYPE_NO_WORDS] <- "no_word"
  out[.ss_type_empty(x)] <- "empty"
  out
}

#' The answer a SENSOR_SHIELDING cell gives, "YES" or "NO"; NA for no answer or
#' one that is neither (the schema's own finding, not this check's). Clean has
#' made it YES / NO already; the other spellings are for a caller that has not.
#' @keywords internal
#' @noRd
.ss_shield_answer <- function(x) {
  v <- toupper(gsub("[[:space:]]+", " ", trimws(as.character(x))))
  out <- rep(NA_character_, length(v))
  out[v %in% c("YES", "Y")] <- "YES"
  out[v %in% c("NO", "N", "NO SHIELD", "NO_SHIELD")] <- "NO"
  out
}

#' The plan for the SENSOR_SHIELDING_TYPE of every row of one METADATA sheet
#' (the table above): what the package gets and which finding the row carries.
#' @param metadata_df One METADATA sheet.
#' @return data.frame, a row per sheet row: `shield` ("YES", "NO" or NA), `type`
#'   (the cell as it is), `kind` (.ss_type_kind), `write` (what the package
#'   gets, "YES", "NO" or "NA", or NA where the cell is left as it is),
#'   `adjusted` (the rewrite changes what is written, not how), `finding` (the
#'   code the row carries, or NA).
#' @keywords internal
#' @noRd
.ss_type_plan <- function(metadata_df) {
  n <- if (is.data.frame(metadata_df)) nrow(metadata_df) else 0L
  si <- if (n) find_col(metadata_df, .SS_SHIELD_COL) else NA_integer_
  ti <- if (n) find_col(metadata_df, .SS_TYPE_COL) else NA_integer_
  shield <- if (is.na(si)) rep(NA_character_, n) else .ss_shield_answer(metadata_df[[si]])
  type <- if (is.na(ti)) rep(NA_character_, n) else as.character(metadata_df[[ti]])
  kind <- if (n) .ss_type_kind(type) else character(0)

  no  <- !is.na(shield) & shield == "NO"
  yes <- !is.na(shield) & shield == "YES"
  write <- rep(NA_character_, n)
  adjusted <- rep(FALSE, n)
  finding <- rep(NA_character_, n)

  # No shield: the type should be NA. "No" is written as NA, and "Yes" disagrees
  # with there being no shield.
  # TODO: Handle a No word or other text here. For now it is left as it is.
  write[no & kind == "no"] <- "NA"
  adjusted[no & kind == "no"] <- TRUE
  finding[no & kind %in% c("yes", "yes_word")] <- "SENSOR_SHIELDING_TYPE_UNEXPECTED"

  # A shield: the type is YES or NO. Y and N are another word, not capitals
  # only, so they are Adjusted like the plain words; Yes and No in any
  # capitals are standardised.
  letter <- toupper(trimws(type)) %in% c("Y", "N")
  write[yes & kind %in% c("yes", "yes_word")] <- "YES"
  write[yes & kind %in% c("no", "no_word")] <- "NO"
  adjusted[yes & (kind %in% c("yes_word", "no_word") | letter)] <- TRUE
  finding[yes & kind == "empty"] <- "SENSOR_SHIELDING_TYPE_MISSING"
  finding[yes & kind == "other"] <- "SENSOR_SHIELDING_TYPE_INVALID_VALUE"

  # A cell that already reads YES / NO needs no rewrite.
  same <- !is.na(write) & write != "NA" & !is.na(type) & trimws(type) == write
  write[same] <- NA_character_
  adjusted[is.na(write)] <- FALSE

  data.frame(shield = shield, type = type, kind = kind, write = write,
             adjusted = adjusted, finding = finding, stringsAsFactors = FALSE)
}

# The note of a record: "standardized" for a change of capitals or spaces,
# "changed to" for the two Adjusted rewrites.
.ss_type_note <- function(adjusted, original, written, n) {
  sensors <- sprintf("%d sensor%s", n, if (n == 1L) "" else "s")
  if (!adjusted)
    sprintf(paste0("The submission template answers 'Yes' or 'No' here. For database ",
                   "upload, '%s' was standardized to '%s' on %s with a shield."),
            original, written, sensors)
  else if (identical(written, "NA"))
    sprintf(paste0("The submission template writes NA for a sensor without a shield. For ",
                   "database upload, '%s' was changed to NA on %s whose SENSOR_SHIELDING ",
                   "is 'No'."), original, sensors)
  else
    sprintf(paste0("The submission template answers 'Yes' for a homemade shield and 'No' ",
                   "for a company-provided one. For database upload, '%s' was changed to ",
                   "'%s' on %s with a shield."), original, written, sensors)
}

#' Writes SENSOR_SHIELDING_TYPE in the submission template's form (the table
#' above) on every dataset's METADATA sheet, and records each rewrite. Caller
#' assigns the return. A cell already in that form is left alone and gets no
#' record, so running it twice changes nothing.
#'
#' Runs in phase_validate after the shielding default (step 0b), because the
#' SENSOR_SHIELDING answer of a sensor whose height was still open in the clean
#' phase is only settled there.
#' @param norm_data Named list of datasets, each a named list of sheets.
#' @return `norm_data`, with the cells written.
#' @noRd
normalise_sensor_shielding_type_batch <- function(norm_data) {
  for (id in names(norm_data)) {
    tryCatch({
      sheets <- norm_data[[id]]
      if (!is.list(sheets)) next
      mnm <- names(sheets)[.ss_reads_sheet(names(sheets))][1]
      if (is.na(mnm)) next
      meta <- sheets[[mnm]]
      if (!is.data.frame(meta) || !nrow(meta)) next
      ti <- find_col(meta, .SS_TYPE_COL)
      if (is.na(ti)) next
      plan <- .ss_type_plan(meta)
      hit <- which(!is.na(plan$write))
      if (!length(hit)) next

      col <- as.character(meta[[ti]])
      sent <- trimws(col)
      col[hit] <- ifelse(plan$write[hit] == "NA", NA_character_, plan$write[hit])
      meta[[ti]] <- col
      norm_data[[id]][[mnm]] <- meta

      # One record per distinct value as sent and as written, and kind of rewrite.
      key <- paste(sent[hit], plan$write[hit], plan$adjusted[hit], sep = "\r")
      for (k in unique(key)) {
        idx <- hit[key == k]
        adj <- plan$adjusted[idx[1L]]
        record_transformation(
          id, stage = if (adj) .SS_TYPE_STAGE_ADJUSTED else .SS_TYPE_STAGE_STANDARDISED,
          kind = if (adj) "coerce_value" else "canonicalise",
          sheet = mnm, column = names(meta)[ti],
          original = sent[idx[1L]], canonical = plan$write[idx[1L]],
          n_affected = length(idx),
          sample = .summarise_sample(seq_len(nrow(meta)) %in% idx),
          note = .ss_type_note(adj, sent[idx[1L]], plan$write[idx[1L]], length(idx)))
      }
      message(sprintf("  [%s] sensor shield type: %d value(s) written in the submission template's form",
                      id, length(hit)))
    }, error = function(e) {
      .note_check_error("normalise_sensor_shielding_type", id, e)
      warning(sprintf(
      "normalise_sensor_shielding_type [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}


# Lists the rows that normalise_sensor_shielding_type_batch() is about to
# rewrite as the Adjusted finding SENSOR_SHIELDING_TYPE_ADJUSTED (a "No" written
# as NA, or a plain word or Y / N written as YES / NO). They are returned as
# per-row records in the shape merge_sh_into_sl() takes, so the Your file tab
# and the review workbook can mark them.
#
# The rows are worked out here because the transformation log keeps only the
# first five rows of a rewrite. This function uses the same plan (.ss_type_plan)
# on the same sheet as the rewrite, so it must be called before the rewrite:
# once the cells are rewritten, the plan finds nothing to change. Each row
# carries the line the finding's card shows for its kind of rewrite
# (.shield_type_adjusted_lines), so nothing is worded anew. Only datasets with
# such rows are in the result. Their severity is ADJUSTED, and an Adjusted
# finding alone tints no row, as for the logger type.
#' @param norm_data Named list of datasets, each a named list of sheets.
#' @return Named list: id -> list(flags, per_row).
#' @noRd
.shield_type_results <- function(norm_data) {
  out <- list()
  for (id in names(norm_data)) {
    tryCatch({
      sheets <- norm_data[[id]]
      if (!is.list(sheets)) next
      mnm <- names(sheets)[.ss_reads_sheet(names(sheets))][1]
      if (is.na(mnm)) next
      meta <- sheets[[mnm]]
      if (!is.data.frame(meta) || !nrow(meta)) next
      ti <- find_col(meta, .SS_TYPE_COL)
      if (is.na(ti)) next
      plan <- .ss_type_plan(meta)
      hit <- which(!is.na(plan$write) & plan$adjusted)
      if (!length(hit)) next
      sent <- trimws(as.character(meta[[ti]]))
      key <- paste(sent[hit], plan$write[hit], sep = "\r")
      uk <- unique(key)
      tx <- data.frame(original = vapply(uk, function(k) sent[hit][match(k, key)], ""),
                       canonical = vapply(uk, function(k) plan$write[hit][match(k, key)], ""),
                       n_affected = as.integer(table(factor(key, levels = uk))),
                       stringsAsFactors = FALSE)
      is_na <- tx$canonical == "NA"
      line <- character(length(hit))
      for (i in seq_len(nrow(tx))) {
        same <- if (is_na[i]) is_na else (!is_na & tx$original == tx$original[i] &
                                            tx$canonical == tx$canonical[i])
        line[key == uk[i]] <- .shield_type_adjusted_lines(tx[same, , drop = FALSE])[1L]
      }
      ri <- find_col(meta, .SS_RDI_COL)
      rdis <- if (is.na(ri)) rep(NA_character_, nrow(meta)) else as.character(meta[[ri]])
      out[[id]] <- list(
        flags = data.frame(severity = character(0), flag = character(0),
                           column = character(0), description = character(0),
                           suggestion = character(0), stringsAsFactors = FALSE),
        per_row = data.frame(sheet = mnm, row = hit, column = names(meta)[ti],
                             flag_code = "SENSOR_SHIELDING_TYPE_ADJUSTED",
                             severity = "ADJUSTED", detail = line, rdi = rdis[hit],
                             stringsAsFactors = FALSE))
    }, error = function(e) NULL)
  }
  out
}
