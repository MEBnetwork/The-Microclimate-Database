# =============================================================================
# validate_sensor_length.R
#
# Conditional SENSOR_LENGTH validator.
#
# The METADATA schema treats SENSOR_LENGTH as a Major-severity RANGE column that
# silently accepts NA. That is right for point sensors (e.g., a thermistor or a
# single-depth probe), where a length means nothing. But it hides the opposite
# error on spanning sensors (e.g., a TMS4 TDR moisture probe, a Decagon GS3, an
# EMS soil-moisture rod), where SENSOR_LENGTH matters and an empty cell is a
# real omission.
#
# Approach: a curated lookup table maps (device_family, device_model,
# measurement) to a sensor class. The device is found from LOGGER_BRAND and
# LOGGER_TYPE by recognise_device() (device_db.R), not by comparing those
# free-text columns directly. For each METADATA row whose device is recognised
# and whose key is in the table:
#
#     sensor_class = "spanning":
#         SENSOR_LENGTH NA           -> SENSOR_LENGTH_MISSING
#         SENSOR_LENGTH outside
#             the declared [min,max] -> SENSOR_LENGTH_OUT_OF_RANGE
#     sensor_class = "point":
#         SENSOR_LENGTH non-NA       -> SENSOR_LENGTH_UNEXPECTED
#
# One more check applies whatever the lookup says, because a zero or negative
# length is physically impossible:
#
#     SENSOR_LENGTH numeric and <= 0 -> SENSOR_LENGTH_INVALID_VALUE
#
# Two further checks work row by row and do not need the lookup. A sensor that
# measures soil moisture needs a length whatever its logger brand, and every
# other measurement is a point sensor:
#
#     SOIL_MOISTURE, SENSOR_LENGTH empty -> SENSOR_LENGTH_MISSING (a TMS-4 or
#         TMS-NB row keeps the lookup's finding and is not reported twice)
#     MICROCLIMATE_MEASUREMENT empty or not one of the schema's measurements,
#         SENSOR_LENGTH empty -> SENSOR_LENGTH_UNDETERMINED (Minor): we cannot
#         tell whether the sensor needs a length, and the row's detail says so
#
# With the point sensors, where NA is right, every row is then accounted for, so
# the schema's empty-column finding on SENSOR_LENGTH stands aside
# (.SCHEMA_NA_EXPECTED in validate_schema.R).
# Why the device is recognised instead of matched on exact strings: LOGGER_BRAND
# and LOGGER_TYPE are free text, and the same TMS-4 is written many ways (e.g.,
# "TMS4", "TMS-4", "TMS-4 Standard", "Standard TMS unit", a bare "4"). Measured
# on the text this validator actually sees, which is after phase_clean (its
# LOGGER_TYPE canonicaliser already folds "TMS5".."TMS32" onto "TMS4"), exact
# matching on TOMST/TMS4 reached 78.9% of TMS soil-moisture and temperature
# rows, and the other 21% silently skipped every substantive check. device_db.R
# already matches patterns for each manufacturer family, so this module asks it.
# Coverage after the change was 82.5%, with no regressions.
#
# Which TMS models are checked: only TMS-4 and TMS-NB, because they are the only
# two whose probe geometry is confirmed (the NB is dimensionally identical).
# TMS-1, TMS-2, TMS-3, TMS-4-Extreme, TMS-4-Long and TMS-4-Buriable each resolve
# to their own model and are therefore skipped. Adding one takes a single CSV
# line once TOMST or our own data confirms its probe; a guess about someone's
# published data is not worth the 13 to 171 rows it would cover.
#
# The lookup is keyed on device_family and device_model. The TMS entries use the
# model, so that TMS-1, TMS-2, TMS-3 and TMS-4-Extreme do not inherit the TMS-4
# probe range. A blank device_model makes an entry apply to the whole family,
# which suits families where recognise_device() cannot normalise the model
# (outside TMS it returns the raw LOGGER_TYPE token).
#
# A row whose device is not recognised, or whose key is not in the table, gets
# no finding from the lookup. The check is "conservative on ignorance", as
# validate_microclimate's domain skip is. Extending the lookup is a CSV edit and
# needs no code change.
#
# Severity: every finding is Major, matching the SENSOR_LENGTH entry in the
# schema's Columns_definition, except SENSOR_LENGTH_UNDETERMINED (Minor: nothing
# is known to be wrong yet). The Major findings are not graded further: if the
# length is wrong for any reason, it reaches the curator at the same level.
# Major findings appear in the PDF's Section 4 Errors table and do not block the
# BEXIS verdict.
#
# TODO: Extend sensor_length_lookup.csv with the dictionary of known keys that
# the collaborators maintain. Each key is a device_family, device_model and
# measurement, and comes with its class (spanning or point), plus the expected
# length range for spanning entries. Candidates beyond TMS-4 are the METER
# models 5TM, ZL6 and TEROS, the EMS MicroLog, the CAMPBELL CS616 and the TOMST
# TMS-4-Extreme. They are left out until each hardware specification is
# confirmed, because "conservative on ignorance" accepts false negatives while
# the table grows. For a family whose model strings recognise_device() cannot
# normalise, add a family-wide row with a blank device_model rather than
# guessing model spellings.
#
# phase_validate (phases.R) runs this check after validate_microclimate. It only
# emits findings and never changes a METADATA cell.
# =============================================================================


# =============================================================================
# CONSTANTS
# =============================================================================

.SL_BRAND_COL        <- "LOGGER_BRAND"
.SL_TYPE_COL         <- "LOGGER_TYPE"
.SL_MEASUREMENT_COL  <- "MICROCLIMATE_MEASUREMENT"
.SL_VALUE_COL        <- "SENSOR_LENGTH"
.SL_RDI_COL          <- "RAW_DATA_IDENTIFIER"

# The one measurement whose sensors need a length, whatever the brand.
.SL_SOIL_MOISTURE    <- "SOIL_MOISTURE"

# The per-sensor line of SENSOR_LENGTH_MISSING, for every brand.
.SL_MISSING_LINE     <- "This soil-moisture sensor measures over a length, but SENSOR_LENGTH is empty or NA."

# Separator for the lookup keys: the ASCII unit separator, which cannot occur in
# a string a submitter supplies. It is built with intToUtf8() instead of an
# escape sequence, so the literal never has to survive copy and paste.
.SL_KEY_SEP <- intToUtf8(31L)

.SL_CSV_CANDIDATES <- c(
  file.path("assets",        "sensor_length_lookup.csv")
)


# =============================================================================
# LOOKUP - lazily loaded, cached per session
# =============================================================================

.validate_sensor_length_env <- new.env(parent = emptyenv())

#' Loads the lookup from sensor_length_lookup.csv. It maps (device_family,
#' device_model, measurement) to a sensor class. device_family and device_model
#' are the values recognise_device() returns, not the submitter's LOGGER_BRAND
#' and LOGGER_TYPE; a blank device_model makes the entry apply to the whole
#' family.
#'
#' If the file is missing, the lookup is empty and one warning is given. The
#' lookup-based checks then find nothing, and only the checks that do not need
#' the lookup still run.
#' @keywords internal
#' @noRd
.load_sensor_length_lookup <- function(path = NULL) {
  # The cache covers only the bundled asset. An explicit path always reads
  # from disk, so a caller (or a test) can load an alternative table without
  # a warm cache silently winning.
  use_cache <- is.null(path)
  if (use_cache && !is.null(.validate_sensor_length_env$lookup)) {
    return(.validate_sensor_length_env$lookup)
  }
  if (is.null(path)) {
    path <- .mebr_find_asset("sensor_length_lookup.csv", .SL_CSV_CANDIDATES)
    if (is.na(path)) {
      warning("[validate_sensor_length] sensor_length_lookup.csv not found; ",
              "only the universal negative/zero check will run.")
      .validate_sensor_length_env$lookup <- list()
      return(.validate_sensor_length_env$lookup)
    }
  }
  csv <- utils::read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  required <- c("device_family", "device_model", "measurement", "sensor_class")
  if (!all(required %in% names(csv))) {
    stop("[validate_sensor_length] CSV missing required columns: ",
         paste(setdiff(required, names(csv)), collapse = ", "),
         ". This lookup keys on device_family / device_model (resolved by ",
         "recognise_device); a CSV keyed on logger_brand / logger_type is ",
         "the old format and must be converted.")
  }
  if (!all(csv$sensor_class %in% c("spanning", "point"))) {
    stop("[validate_sensor_length] sensor_class must be 'spanning' or 'point'")
  }
  # Keys are upper-cased and trimmed once, then stored in a named list so that
  # each row can look up its key directly. The key parts are joined with the
  # unit separator, so a key cannot collide with any string a submitter
  # supplied. A blank device_model means the entry applies to the whole family.
  .norm <- function(x) toupper(trimws(ifelse(is.na(x), "", as.character(x))))
  fam  <- .norm(csv$device_family)
  mdl  <- .norm(csv$device_model)
  meas <- .norm(csv$measurement)
  if (any(!nzchar(fam)) || any(!nzchar(meas))) {
    stop("[validate_sensor_length] device_family and measurement must be ",
         "non-empty in every row (device_model may be blank for a ",
         "family-wide entry)")
  }
  key <- paste(fam,
               mdl,
               meas,
               sep = .SL_KEY_SEP)
  if (anyDuplicated(key)) {
    stop("[validate_sensor_length] duplicate lookup key(s) in the CSV: ",
         paste(unique(gsub(.SL_KEY_SEP, " / ", key[duplicated(key)],
                           fixed = TRUE)), collapse = "; "))
  }
  labels <- if ("device_label" %in% names(csv)) trimws(csv$device_label)
            else rep(NA_character_, nrow(csv))
  lookup <- setNames(
    lapply(seq_len(nrow(csv)), function(i) {
      list(sensor_class = csv$sensor_class[i],
           min_cm       = suppressWarnings(as.numeric(
             if ("expected_length_cm_min" %in% names(csv))
               csv$expected_length_cm_min[i] else NA)),
           max_cm       = suppressWarnings(as.numeric(
             if ("expected_length_cm_max" %in% names(csv))
               csv$expected_length_cm_max[i] else NA)),
           family       = fam[i],
           model        = mdl[i],
           # Curator-facing name used in the flag text. Falls back to the
           # key parts so a CSV without the column still reads sensibly.
           device_label = if (!is.na(labels[i]) && nzchar(labels[i])) labels[i]
                          else if (nzchar(mdl[i])) mdl[i] else fam[i],
           measurement  = meas[i])
    }),
    key
  )
  if (use_cache) .validate_sensor_length_env$lookup <- lookup
  lookup
}


# =============================================================================
# HELPERS
# =============================================================================

# Columns are found with the shared find_col() in flags.R. It ignores capitals,
# surrounding spaces and a trailing `*`, which marks a required field.

#' Puts a MICROCLIMATE_MEASUREMENT in the form the checks compare: trimmed,
#' upper case, with each run of spaces as one underscore (e.g., "Soil moisture"
#' and "SOIL_MOISTURE" become the same word). NA for an empty cell. The clean
#' phase has already done this, so it only matters for a caller that skipped the
#' clean phase.
#' @keywords internal
#' @noRd
.sl_word <- function(x) {
  v <- toupper(trimws(as.character(x)))
  v[!nzchar(v)] <- NA_character_
  gsub("[[:space:]]+", "_", v)
}

#' TRUE where a SENSOR_LENGTH cell is empty: NA, blank, or the text "NA". The
#' clean phase already reads the text "NA" as empty; this gives the same result
#' for a caller that has not run it.
#' @keywords internal
#' @noRd
.sl_is_empty <- function(x) {
  v <- trimws(as.character(x))
  is.na(v) | !nzchar(v) | toupper(v) == "NA"
}

#' The measurements the submission template allows in MICROCLIMATE_MEASUREMENT.
#' They come from `schema` when it is given, which is the run's own schema with
#' overrides applied, otherwise from the bundled columns_v3.xlsx. That file is
#' read once per session. character(0) when neither can be read.
#' @keywords internal
#' @noRd
.sl_measurement_levels <- function(schema = NULL) {
  lv <- if (!is.null(schema))
    schema$rules$METADATA[[.SL_MEASUREMENT_COL]]$values else NULL
  if (length(lv)) return(lv)
  if (!is.null(.validate_sensor_length_env$levels))
    return(.validate_sensor_length_env$levels)
  sch <- tryCatch(.apply_schema_overrides(parse_schema(
    .mebr_asset("extdata/columns_v3.xlsx"))), error = function(e) NULL)
  lv <- if (is.null(sch)) character(0)
        else sch$rules$METADATA[[.SL_MEASUREMENT_COL]]$values
  .validate_sensor_length_env$levels <- lv
  lv
}

#' What a row's MICROCLIMATE_MEASUREMENT says about whether the sensor needs a
#' SENSOR_LENGTH: "soil_moisture" (it does), "point" (a measurement the template
#' lists, other than soil moisture: it measures at a single point and does not),
#' or "undetermined" (empty, or not one of the template's measurements: we cannot
#' tell). Without any levels to compare against, a non-empty measurement is read
#' as a point sensor rather than called undetermined for every row.
#' @param meas   MICROCLIMATE_MEASUREMENT values.
#' @param levels The schema's allowed measurements (.sl_measurement_levels).
#' @keywords internal
#' @noRd
.sl_measurement_class <- function(meas, levels) {
  w <- .sl_word(meas)
  lv <- .sl_word(levels)
  lv <- lv[!is.na(lv)]
  known <- !is.na(w) & (if (length(lv)) w %in% lv else TRUE)
  out <- rep("undetermined", length(w))
  out[known] <- "point"
  out[known & w == .SL_SOIL_MOISTURE] <- "soil_moisture"
  out
}

#' Formats row numbers for a sentence, e.g., "5, 8, 9, 12, 13 (+2 more)": the
#' first few (five by default), then how many more there are, as
#' .format_rdi_sample does for the other sensor-length findings. The numbers are
#' those of the review workbook's Metadata tab, where the column names are row
#' 1.
#' @param rows Row positions in the sheet (1 is the first row of data).
#' @keywords internal
#' @noRd
.sl_rows_text <- function(rows, k = .SAMPLE_HEAD_N) {
  rows <- sort(unique(as.integer(rows))) + .REVIEW_TAB_HEADER_ROW
  pick <- utils::head(rows, k)
  paste0(paste(pick, collapse = ", "),
         if (length(rows) > length(pick))
           sprintf(" (+%d more)", length(rows) - length(pick)) else "")
}

#' Finds the device profile (as recognise_device() returns it) of every row from
#' its LOGGER_BRAND and LOGGER_TYPE.
#'
#' recognise_device() is pure but runs about 30 regex tests per call, and a
#' METADATA sheet repeats the same brand and type on every row of a logger, so
#' it is called once for each distinct pair and the result is reused. A row with
#' only a brand or only a type is recognised too, because .device_key() leaves
#' out the empty part (e.g., "TMS4" alone is recognised).
#'
#' @return list of length(brands), each element a recognise_device() profile.
#' @keywords internal
#' @noRd
.sl_resolve_devices <- function(brands, types) {
  pair <- paste(brands, types, sep = .SL_KEY_SEP)
  uniq <- unique(pair)
  profiles <- lapply(uniq, function(p) {
    i <- match(p, pair)
    recognise_device(brands[i], types[i])
  })
  names(profiles) <- uniq
  unname(profiles[pair])
}

#' Candidate lookup keys for one row, most specific first: the
#' model-specific key, then the family-wide key (blank model). An
#' unrecognised device or a blank measurement disqualifies the row.
#' @return character vector of keys, or NA_character_ if the row cannot match.
#' @keywords internal
#' @noRd
.sl_row_keys <- function(device, measurement) {
  if (is.null(device) || !isTRUE(device$recognised)) return(NA_character_)
  fam <- device$family
  if (is.null(fam) || length(fam) != 1L || is.na(fam) || !nzchar(fam)) {
    return(NA_character_)
  }
  if (is.na(measurement) || !nzchar(trimws(measurement))) return(NA_character_)
  meas <- toupper(trimws(measurement))
  mdl  <- device$model
  mdl  <- if (is.null(mdl) || length(mdl) != 1L || is.na(mdl)) ""
          else toupper(trimws(mdl))
  fam  <- toupper(trimws(fam))
  keys <- paste(fam, "", meas, sep = .SL_KEY_SEP)          # family-wide
  if (nzchar(mdl)) {
    keys <- c(paste(fam, mdl, meas, sep = .SL_KEY_SEP), keys)
  }
  keys
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Validate SENSOR_LENGTH on one METADATA sheet.
#'
#' @param metadata_df METADATA data.frame.
#' @param identifier  Dataset id (accepted for symmetry; not currently used).
#' @param schema      The run's parsed schema, which names the measurements the
#'   template lists (.sl_measurement_levels); the bundled one when omitted.
#' @return list(flags, per_row) - same shape as validate_microclimate,
#'   so translate_errors can consume it via the same merge-append pattern
#'   and per_row_issues can pipe it to the xlsx.
#' @noRd
validate_sensor_length <- function(metadata_df, identifier = NULL, schema = NULL) {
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
  empty_result <- list(flags = empty_flags, per_row = empty_per_row)

  if (is.null(metadata_df) || !is.data.frame(metadata_df) ||
      nrow(metadata_df) == 0L) {
    return(empty_result)
  }

  sl_idx    <- find_col(metadata_df, .SL_VALUE_COL)
  brand_idx <- find_col(metadata_df, .SL_BRAND_COL)
  type_idx  <- find_col(metadata_df, .SL_TYPE_COL)
  mc_idx    <- find_col(metadata_df, .SL_MEASUREMENT_COL)
  rdi_idx   <- find_col(metadata_df, .SL_RDI_COL)

  # A sheet without a SENSOR_LENGTH column has an empty length on every row. The
  # schema's missing-column finding stands aside for the rows this check reports
  # (.SCHEMA_NA_EXPECTED), so the rows are checked here in the same way.
  sl_raw <- if (is.na(sl_idx)) rep(NA_character_, nrow(metadata_df))
            else as.character(metadata_df[[sl_idx]])
  sl_num <- suppressWarnings(as.numeric(sl_raw))
  sl_empty <- .sl_is_empty(sl_raw)

  brands <- if (is.na(brand_idx)) rep(NA_character_, length(sl_raw))
            else as.character(metadata_df[[brand_idx]])
  types  <- if (is.na(type_idx))  rep(NA_character_, length(sl_raw))
            else as.character(metadata_df[[type_idx]])
  meas   <- if (is.na(mc_idx))    rep(NA_character_, length(sl_raw))
            else as.character(metadata_df[[mc_idx]])
  rdis   <- if (is.na(rdi_idx))   rep(NA_character_, length(sl_raw))
            else as.character(metadata_df[[rdi_idx]])

  lookup  <- .load_sensor_length_lookup()
  devices <- .sl_resolve_devices(brands, types)
  # What each row's measurement says about whether it needs a length (soil
  # moisture does, any other listed measurement does not, anything else: unknown).
  meas_class <- .sl_measurement_class(meas, .sl_measurement_levels(schema))

  issues <- list()
  add_issue <- function(flag_code, i, detail, device_label = NA_character_,
                        severity = "MAJOR") {
    issues[[length(issues) + 1L]] <<- list(
      flag_code = flag_code,
      severity  = severity,   # MAJOR matches the column's Columns_definition
                              # level; only SENSOR_LENGTH_UNDETERMINED is MINOR.
      row       = as.integer(i),
      sl_raw    = sl_raw[i],
      sl_num    = sl_num[i],
      # brand and type are the strings as submitted, kept so a curator can find
      # the row; device_label is the device the app recognised.
      brand     = brands[i],
      type      = types[i],
      device_label = device_label,
      measurement = meas[i],
      rdi       = if (!is.na(rdis[i])) rdis[i] else NA_character_,
      detail    = detail
    )
  }

  for (i in seq_along(sl_raw)) {
    # Universal rule: any provided value that's <= 0 is physically wrong,
    # regardless of lookup match.
    if (!is.na(sl_num[i]) && sl_num[i] <= 0) {
      add_issue("SENSOR_LENGTH_INVALID_VALUE", i,
                sprintf("SENSOR_LENGTH = %s is not a positive value. Length is a magnitude and must be > 0 cm.",
                        format(sl_num[i])))
      # Don't also fire other checks on this row - the underlying value is
      # unusable, so the follow-up checks would be noisy speculation.
      next
    }

    # The lookup, for the devices it knows (TMS-4, TMS-NB). A device or a
    # measurement it does not know leaves `entry` NULL, and the row goes on to
    # the rule for every soil-moisture sensor below.
    reported <- FALSE
    keys <- .sl_row_keys(devices[[i]], meas[i])
    entry <- NULL
    if (!all(is.na(keys))) {
      for (k in keys) {             # model-specific first, then family-wide
        entry <- lookup[[k]]
        if (!is.null(entry)) break
      }
    }

    if (is.null(entry)) {
      # unknown sensor config: nothing from the lookup
    } else if (identical(entry$sensor_class, "spanning")) {
      if (is.na(sl_num[i])) {
        reported <- TRUE
        add_issue("SENSOR_LENGTH_MISSING", i,
                  .SL_MISSING_LINE,
                  entry$device_label)
      } else if (!is.na(entry$min_cm) && !is.na(entry$max_cm) &&
                 (sl_num[i] < entry$min_cm || sl_num[i] > entry$max_cm)) {
        add_issue("SENSOR_LENGTH_OUT_OF_RANGE", i,
                  sprintf("SENSOR_LENGTH %s cm is outside the expected range [%s, %s] cm for %s + %s.",
                          format(sl_num[i]),
                          format(entry$min_cm), format(entry$max_cm),
                          entry$device_label, entry$measurement),
                  entry$device_label)
      }
    } else if (identical(entry$sensor_class, "point")) {
      if (!is.na(sl_num[i])) {
        add_issue("SENSOR_LENGTH_UNEXPECTED", i,
                  sprintf("%s + %s is a point sensor - SENSOR_LENGTH was expected to be NA but is %s cm.",
                          entry$device_label, entry$measurement,
                          format(sl_num[i])),
                  entry$device_label)
      }
    }

    # Every sensor that measures soil moisture needs a length, whatever its
    # logger brand, not only the ones the lookup knows. A row the lookup
    # reported above is not reported twice.
    if (!reported && sl_empty[i]) {
      if (identical(meas_class[i], "soil_moisture")) {
        add_issue("SENSOR_LENGTH_MISSING", i,
                  .SL_MISSING_LINE)
      } else if (identical(meas_class[i], "undetermined")) {
        # An empty length on a sensor whose measurement cannot be read: we
        # cannot tell whether it needs one.
        add_issue("SENSOR_LENGTH_UNDETERMINED", i,
                  sprintf(paste0("We cannot tell whether this sensor needs a ",
                                 "SENSOR_LENGTH until its MICROCLIMATE_MEASUREMENT is ",
                                 "one we can read: row %s."),
                          .sl_rows_text(i)),
                  severity = "MINOR")
      }
    }
  }

  if (length(issues) == 0L) return(empty_result)

  list(flags   = .sl_aggregate_issues(issues),
       per_row = .sl_per_row_dataframe(issues))
}


#' Batch wrapper: runs validate_sensor_length() on the METADATA sheet of every
#' dataset in norm$data. The result has the same shape as
#' validate_microclimate_batch()'s, so translate_errors can pass it through the
#' same slot.
#' @noRd
validate_sensor_length_batch <- function(norm_data, schema = NULL) {
  empty_pr <- data.frame(
    sheet = character(0), row = integer(0), column = character(0),
    flag_code = character(0), severity = character(0),
    detail = character(0), rdi = character(0),
    stringsAsFactors = FALSE
  )
  if (is.null(norm_data) || length(norm_data) == 0L) {
    return(list(results = list()))
  }

  results <- setNames(vector("list", length(norm_data)), names(norm_data))
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) {
      results[[id]] <- list(flags = data.frame(), per_row = empty_pr)
      next
    }
    nms <- names(sheets)
    meta_idx <- which(grepl("^metadata$", nms, ignore.case = TRUE))
    if (length(meta_idx) == 0L) {
      results[[id]] <- list(flags = data.frame(), per_row = empty_pr)
      next
    }
    sname <- nms[meta_idx[1]]
    res <- validate_sensor_length(sheets[[sname]], identifier = id, schema = schema)
    if (nrow(res$per_row) > 0L) res$per_row$sheet <- sname
    results[[id]] <- res
    }, error = function(e) {
      .note_check_error("validate_sensor_length", id, e)
      warning(sprintf(
      "validate_sensor_length [%s]: %s (dataset skipped)",
      id, conditionMessage(e)))
    })
  }

  list(results = results)
}


# =============================================================================
# AGGREGATION
# =============================================================================

#' Flatten per-row issues into the canonical per_row data.frame.
#' @keywords internal
#' @noRd
.sl_per_row_dataframe <- function(issues) {
  if (length(issues) == 0L) {
    return(data.frame(
      sheet = character(0), row = integer(0), column = character(0),
      flag_code = character(0), severity = character(0),
      detail = character(0), rdi = character(0),
      stringsAsFactors = FALSE
    ))
  }
  data.frame(
    sheet     = "METADATA",
    row       = vapply(issues, function(x) x$row, integer(1)),
    column    = .SL_VALUE_COL,
    flag_code = vapply(issues, function(x) x$flag_code, character(1)),
    severity  = vapply(issues, function(x) x$severity,  character(1)),
    detail    = vapply(issues, function(x) x$detail,    character(1)),
    rdi       = vapply(issues, function(x) x$rdi,       character(1)),
    stringsAsFactors = FALSE
  )
}

#' Combines the issues with the same flag code into one summary row per code,
#' not one per (brand, type, measurement) combination. The detail of each row
#' already names the sensor, and one row per combination would split the Errors
#' table in Section 4 of the PDF report into many small rows for a dataset with
#' many kinds of sensors.
#' @keywords internal
#' @noRd
.sl_aggregate_issues <- function(issues) {
  if (length(issues) == 0L) return(data.frame())

  codes <- vapply(issues, function(x) x$flag_code, character(1))
  out   <- list()
  for (code in unique(codes)) {
    grp <- issues[codes == code]
    out[[length(out) + 1L]] <- .sl_build_summary_flag(code, grp)
  }
  do.call(rbind, out)
}

#' Build description + suggestion for one aggregated flag code.
#' @keywords internal
#' @noRd
.sl_build_summary_flag <- function(code, grp) {
  n <- length(grp)
  severity <- grp[[1]]$severity

  rdis <- vapply(grp, function(x) if (is.na(x$rdi)) NA_character_ else x$rdi,
                  character(1))
  sample_str <- .format_rdi_sample(rdis, n_rows = n)

  # sensor_tag names every distinct device in the group (its label and
  # measurement), joined by "; ". The issues are combined per flag code (see
  # .sl_aggregate_issues), so a group can hold sensors of several models, and
  # naming only the first would give the wrong hardware for the others. A
  # soil-moisture sensor the lookup does not know (any other brand) has no
  # recognised device to name, so it is named by its measurement alone. The
  # INVALID_VALUE and UNDETERMINED descriptions do not use the tag.
  sensor_tag <- paste(unique(vapply(grp, function(x) {
    lab <- x$device_label %||% NA_character_
    meas <- x$measurement %||% NA_character_
    if (is.na(lab)) .sl_word(meas) else sprintf("%s + %s", lab, meas)
  }, character(1))), collapse = "; ")

  desc <- switch(code,
    SENSOR_LENGTH_MISSING = sprintf(
      paste0("%d row%s where SENSOR_LENGTH is missing on a sensor declared ",
             "as spanning (%s). Spanning sensors measure over a vertical ",
             "extent and require SENSOR_LENGTH in cm. %s"),
      n, if (n == 1L) "" else "s", sensor_tag, sample_str),

    SENSOR_LENGTH_INVALID_VALUE = sprintf(
      paste0("%d row%s where SENSOR_LENGTH is zero or negative. Length is ",
             "a physical magnitude and must be strictly positive. %s"),
      n, if (n == 1L) "" else "s", sample_str),

    SENSOR_LENGTH_UNEXPECTED = sprintf(
      paste0("%d row%s where SENSOR_LENGTH is declared on a sensor that ",
             "is normally treated as a point sensor (%s). Double-check ",
             "whether this sensor actually spans a range. %s"),
      n, if (n == 1L) "" else "s", sensor_tag, sample_str),

    SENSOR_LENGTH_OUT_OF_RANGE = sprintf(
      paste0("%d row%s where SENSOR_LENGTH falls outside the expected ",
             "range for %s. %s"),
      n, if (n == 1L) "" else "s", sensor_tag, sample_str),

    # The finding card's own line. It names the rows by their row numbers in the
    # review workbook's Metadata tab.
    SENSOR_LENGTH_UNDETERMINED = {
      rows <- vapply(grp, function(x) x$row, integer(1))
      if (n == 1L)
        paste0("We cannot tell whether this sensor needs a SENSOR_LENGTH until its ",
               "MICROCLIMATE_MEASUREMENT is one we can read: row ",
               .sl_rows_text(rows), ".")
      else
        sprintf(paste0("We cannot tell whether %d sensors need a SENSOR_LENGTH until ",
                       "their MICROCLIMATE_MEASUREMENT is one we can read: rows %s."),
                n, .sl_rows_text(rows))
    },

    sprintf("%d row(s) flagged: %s.", n, code)
  )

  sugg <- switch(code,
    # The glossary's How to fix, word for word, so the PDF report and the app
    # agree. It does not quote a device's length, because the app cannot vouch
    # for it. The submitter takes the length from the manufacturer's
    # specifications or measures it.
    SENSOR_LENGTH_MISSING = .FLAG_GLOSSARY[["SENSOR_LENGTH_MISSING"]]$suggestion,

    # Same text as the glossary entry, so the PDF report and the app agree. It
    # used to say "the physical length of the sensor", which is not what this
    # column holds: SENSOR_LENGTH is the vertical span the measurement covers.
    SENSOR_LENGTH_INVALID_VALUE = paste(
      "The zero / negative SENSOR_LENGTH can be replaced with the length over",
      "which the sensor takes its measurement, in cm (a positive number), if it",
      "measures over a range of heights (for example a TOMST TMS4 soil",
      "moisture probe), or left NA if it is a point sensor that sits at one",
      "height (for example a temperature sensor)."),

    SENSOR_LENGTH_UNEXPECTED = paste(
      "Confirm the sensor type. If it really is a point sensor, leave",
      "SENSOR_LENGTH NA. If it's a different, spanning model, correct",
      "LOGGER_TYPE / MICROCLIMATE_MEASUREMENT so it is classified",
      "correctly."),

    SENSOR_LENGTH_OUT_OF_RANGE = paste(
      "Verify SENSOR_LENGTH. The value is outside the range typical for",
      "this sensor model; check for typos (e.g. mm vs cm) or confirm the",
      "deployed sensor matches the declared LOGGER_TYPE."),

    # The glossary's How to fix, word for word, so the two cannot drift.
    SENSOR_LENGTH_UNDETERMINED = .FLAG_GLOSSARY[["SENSOR_LENGTH_UNDETERMINED"]]$suggestion,

    NA_character_
  )

  make_flag(
    severity    = severity,
    flag        = code,
    column      = .SL_VALUE_COL,
    description = desc,
    suggestion  = sugg
  )
}
