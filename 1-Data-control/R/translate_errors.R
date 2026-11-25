# =============================================================================
# translate_errors.R
# Translates the flag data.frames of the checks into the L.ERRORS and report
# structures that pipeline_report.Rmd renders from.
#
# Depends on:
#   - make_flag()         from flags.R
#   - normalise_colname() from validate_schema.R  (used for sheet/column matching)
#   - extract_data_list() from ingest.R (used in batch wrapper)
#
# Our pipeline stores validation results as:
#   validate_schema  -> make_flag() data.frames + $details (bad-row tibbles)
#   validate_crossref -> make_flag() data.frames
#   validate_geo     -> per-check result lists
#
# The report structure the Rmd reads:
#   report$METADATA$Critical$MISSING  - character vector of all-NA or absent columns
#   report$METADATA$Critical$ERRORS   - named list of list(errors=<df>, reference=<sev>)
#   ... same for Major/Minor (and Adjusted), for PEOPLE, and for TIMESERIES and any other sheet that gets findings
#
# FULL.OUTPUT$ERRORS carries the raw L.ERRORS, three tiers deep:
#   Compatibility (sheet presence), Structure (column presence), Format (values)
# =============================================================================

#' Schema flags that belong to a whole sheet rather than to one of its columns.
#'
#' These flags take a different route into the report than column-level
#' findings, and that decides whether anyone sees them. The report is assembled
#' column by column for METADATA and PEOPLE only (see the loop in
#' `translate_errors`), so a column-level finding on any other sheet is computed
#' and then dropped. The flags listed here are added to the report for every
#' sheet that has a schema result. These are METADATA, PEOPLE and the vegetation
#' and species sheets. They reach the verdict, `_FLAGS.csv`, the PDF and the
#' summary whichever of these sheets raised them.
#'
#' The flags are:
#'   * SCHEMA_HEADERLESS_SHEET: a checked sheet (typically a Vegetation sheet) that arrived without a header row.
#'   * `disambig_colname` (shown as SCHEMA_DISAMBIG_COLNAME): readxl's
#'     auto-renamed `name...N` columns, caused by duplicate or blank headers in
#'     the source. Nothing reads its parallel Structure$NameColumn.Added path,
#'     so without this route it would be ignored.
#'   * `habitat_pair_incomplete`: `.check_habitat_pair` emits this as MAJOR with
#'     no per-column details tibble, so it is the same kind of flag as the two
#'     above.
#'   * SHEET_ROLE_* and SHEET_CONTENT_DUPLICATE: a sheet whose columns match a
#'     different schema role than its name. A CRITICAL duplicate that loses a
#'     required sheet must block the verdict, which only happens through this
#'     route.
#' @noRd
.SYNTHETIC_SCHEMA_FLAGS <- c("SCHEMA_HEADERLESS_SHEET",
                             "disambig_colname",
                             "habitat_pair_incomplete",
                             "SHEET_ROLE_MISLABELLED", "SHEET_ROLE_SWAPPED",
                             "SHEET_CONTENT_DUPLICATE", "SHEET_ROLE_UNCERTAIN")

#' Translate pipeline validation results into the report structures the Rmd reads.
#'
#' Builds both `L.ERRORS` (the three-tier error structure) and `report` (the
#' error lists for each severity, which pipeline_report.Rmd renders).
#'
#' @param schema_results  Output of validate_schema_batch() for ONE dataset.
#'   Named list keyed by "identifier/sheet" with each element containing
#'   $flags, $details, $all_na_cols, $unmatched_schema, $unmatched_data, $key_col.
#' @param crossref_result Output of validate_crossref() for this dataset.
#' @param schema          Parsed schema from parse_schema().
#' @param columns_path    Path to columns.xlsx (default "columns.xlsx").
#'   Only used if \code{columns_def} is NULL.
#' @param geo_result      Optional output of validate_geo(). Its CRS, range,
#'   swap, country and outlier findings are routed into report, and it is also
#'   returned in $geo.
#' @param columns_def     Optional pre-read Columns_definition data.frame. When
#'   supplied, avoids re-reading columns.xlsx (used by batch wrapper).
#' @return A list with:
#'   $L.ERRORS  - the three-tier error structure
#'   $report    - extracted error lists for Rmd rendering
#'   $geo       - geo validation result (pass-through, NULL if not provided)
#'   $notes     - geo advisory notes from geo_to_notes()
#' Convert a severity string to the key the report tree uses for that level.
#'
#' Accepts the severity of a flag in upper, lower or mixed case and returns the
#' key: "Critical", "Major", "Minor" or "Adjusted". For an unknown or NA
#' severity it returns `default`. Most callers pass `NULL`, which makes the
#' caller skip the row. The geo CRS mismatch route passes "Major", which treats
#' an unrecognised severity as Major instead of dropping it.
#' @keywords internal
#' @noRd
.to_level_word <- function(sev_raw, default = NULL) {
  s <- toupper(trimws(as.character(sev_raw)))
  if (length(s) != 1L || is.na(s)) return(default)
  switch(s,
         CRITICAL = "Critical",
         MAJOR    = "Major",
         MINOR    = "Minor",
         ADJUSTED = "Adjusted",
         default)
}


#' Route a GEO_CRS_MISMATCH finding from geo_result into the report tree.
#'
#' This puts the finding where any_critical_error() and bexis_eval read it.
#' Without this, a CRS mismatch would only appear as an advisory note
#' (geo_to_notes) and never affect the verdict, so a dataset could pass despite
#' declaring EPSG:4326 for coordinates of magnitude ~42M. Coordinates that are
#' geographically impossible should block ingest.
#'
#' The severity is set in check_crs_plausibility (validate_geo.R):
#'   * CRITICAL when, under a geographic EPSG, max(|lat|) or max(|lon|) is above 1000 (definitely wrong), or when, under a projected EPSG, more than half of the coordinates do not reproject to a real place
#'   * MAJOR otherwise (the curator should look, but it does not block)
#'
#' This is a separate helper so it can be unit-tested without the full
#' translate_errors scaffolding (L.ERRORS, raw_data, schema, etc.).
#'
#' @param report      Report tree (as built by translate_errors up to section
#'   5b). Must have a METADATA entry (section 5 guarantees this) OR this
#'   function creates one.
#' @param geo_result  Per-dataset geo_result from validate_geo.
#' @return            The (possibly-mutated) report tree.
#' @keywords internal
#' @noRd
.route_geo_crs_mismatch <- function(report, geo_result) {
  if (is.null(geo_result)) return(report)
  # For a swap where the coordinates are impossible as submitted (see
  # .geo_defer_to_post_swap), prefer the CRS check made after the swap. Such a
  # swap also trips the CRS check on the submitted coordinates ("values exceed
  # degree range"), but the swap is the real cause and is reported as
  # GEO_LATLON_SWAP. So a passing post-swap CRS check avoids a redundant
  # GEO_CRS_MISMATCH. Any other swap that is still flagged uses the CRS check on
  # the submitted coordinates, which are what gets exported.
  crs <- .geo_effective(geo_result, "crs_plausibility")
  if (is.null(crs) || !isTRUE(crs$status == "flag")) {
    return(report)
  }
  mismatch <- crs$issues$mismatch
  if (is.null(mismatch)) return(report)

  sev_raw <- if (!is.null(mismatch$severity) && nzchar(mismatch$severity))
    mismatch$severity
  else
    "MAJOR"
  level <- .to_level_word(sev_raw, default = "Major")

  if (is.null(report[["METADATA"]])) {
    geo_empty <- list(MISSING = character(0), ERRORS = list())
    report[["METADATA"]] <- list(Critical = geo_empty,
                                  Major    = geo_empty,
                                  Minor    = geo_empty)
  }
  err_df <- data.frame(
    row         = NA_integer_,
    column      = "Latitude/Longitude",
    value       = NA_character_,
    description = mismatch$message,
    suggestion  = if (!is.null(crs$suggestion))
                    crs$suggestion
                  else paste0("Verify the declared EPSG against the ",
                               "coordinate value range. Correct the CRS ",
                               "code before BEXIS upload."),
    stringsAsFactors = FALSE
  )
  report[["METADATA"]][[level]]$ERRORS[["GEO_CRS_MISMATCH"]] <- list(
    errors    = err_df,
    reference = tolower(level)
  )
  report
}


#' Route the remaining geolocation checks (range, lat/lon swap, country mismatch
#' and spatial outlier) into the report tree, so they reach _FLAGS.csv, the app
#' and the verdict. Without this they would only appear as advisory notes
#' (geo_to_notes), and a swapped or impossible coordinate could pass unflagged.
#'
#' GEO_RANGE_VIOLATION is CRITICAL (it blocks) for an impossible latitude or a
#' (0, 0) placeholder, and MAJOR when the only problem is a longitude outside
#' -180 to 180 that was not wrapped automatically. The swap and the country
#' mismatch are MAJOR: the curator should look, but they do not block. The
#' spatial outlier is MINOR, because a legitimately spread-out network trips it.
#'
#' When the swap was found because a latitude lies beyond +/-90, the range,
#' country and outlier results come from the re-check made after the swap (see
#' .geo_defer_to_post_swap). So a problem that is only a consequence of the swap
#' is not reported twice, because the swap finding carries it. This does not
#' apply when the submitter chose to review the data as submitted (option
#' mebr.geo_review_as_submitted). In that case the submitted coordinates are
#' checked as they are.
#' @noRd
.route_geo_flags <- function(report, geo_result) {
  if (is.null(geo_result)) return(report)

  add_geo <- function(report, level, code, description, suggestion, rows = NULL) {
    if (is.null(report[["METADATA"]])) {
      geo_empty <- list(MISSING = character(0), ERRORS = list())
      report[["METADATA"]] <- list(Critical = geo_empty, Major = geo_empty,
                                    Minor = geo_empty)
    }
    err_df <- data.frame(
      row         = if (length(rows)) as.integer(rows) else NA_integer_,
      column      = "Latitude/Longitude",
      value       = NA_character_,
      description = description,
      suggestion  = suggestion,
      stringsAsFactors = FALSE)
    report[["METADATA"]][[level]]$ERRORS[[code]] <- list(
      errors = err_df, reference = tolower(level))
    report
  }

  swap_detected <- !is.null(geo_result$latlon_swap) &&
    isTRUE(geo_result$latlon_swap$status == "flag")

  # Lat/lon swap (MAJOR). Reported whenever the check flagged a swap, including
  # the simple case of a latitude beyond +/-90, which has no per-country row
  # lists. Without this, the most blatant swaps would be lost in the per-row
  # extractor's loop over those row lists.
  if (swap_detected) {
    report <- add_geo(report, "Major", "GEO_LATLON_SWAP",
      "Latitude and longitude appear to be swapped.",
      geo_result$latlon_swap$suggestion %||%
        "Swap the Latitude and Longitude columns, then re-check.")
  }

  # Range violation. An impossible latitude or a (0, 0) placeholder is CRITICAL
  # and blocks; a longitude out of range alone is MAJOR (see below). If the swap
  # was found because a latitude lies beyond +/-90, the range check made after
  # the swap is used (see .geo_defer_to_post_swap), because only an
  # impossibility that survives the swap is an independent error worth blocking
  # on. For any other swap the coordinates are in range anyway, so the check on
  # the submitted coordinates is used. The same happens when the submitter chose
  # to review the data as submitted, so that the impossible coordinates block.
  rng <- .geo_effective(geo_result, "range")
  if (!is.null(rng) && isTRUE(rng$status == "flag")) {
    oor <- rng$issues$out_of_range
    zz  <- rng$issues$zero_zero
    lat_rows <- if (!is.null(oor)) oor$lat_rows else integer(0)
    lon_rows <- if (!is.null(oor)) oor$lon_rows else integer(0)
    zz_rows  <- if (!is.null(zz)) zz$rows else integer(0)
    # An impossible latitude, which cannot wrap around a pole, or a (0, 0)
    # placeholder blocks (CRITICAL). A longitude outside +/-180 still denotes a
    # real meridian, because longitudes wrap. If normalise_longitude_batch did
    # not wrap it automatically, because the declared country did not confirm
    # the wrapped point, it is MAJOR: a request to check, not an impossibility.
    blocking <- length(lat_rows) > 0L || length(zz_rows) > 0L
    msg <- c(
      if (length(lat_rows)) "A latitude is outside -90 to 90, which cannot be a real location.",
      if (length(zz_rows))  "Coordinates are (0, 0), a likely placeholder.",
      if (length(lon_rows)) paste("A longitude is outside -180 to 180. It still maps",
        "to a real meridian, but we could not confirm it against your declared",
        "country, so please check it."))
    if (length(msg)) {
      report <- add_geo(report,
        if (blocking) "Critical" else "Major", "GEO_RANGE_VIOLATION",
        paste(msg, collapse = " "),
        if (blocking)
          "Correct the impossible or placeholder coordinates before submitting."
        else
          "Check the longitude; a correct country code lets us normalise a wrapped value automatically.",
        rows = unique(c(lat_rows, lon_rows, zz_rows)))
    }
  }

  # Country mismatch (MAJOR). The check made after the swap takes precedence
  # only for a swap where the coordinates are impossible as submitted (see
  # .geo_defer_to_post_swap). For any other swap that is still flagged, the
  # mismatch is reported on the submitted coordinates, which are the ones that
  # get built, so a real mismatch cannot hide behind a passing check made after
  # the swap.
  cm <- .geo_effective(geo_result, "country_match")
  if (!is.null(cm) && isTRUE(cm$status == "flag") &&
      length(cm$outside_rows) > 0L) {
    report <- add_geo(report, "Major", "GEO_COUNTRY_MISMATCH",
      sprintf("%d site(s) fall outside the declared country.",
              length(cm$outside_rows)),
      "Check the coordinates against the declared COUNTRY_CODE.",
      rows = cm$outside_rows)
  }

  # Spatial outlier (MINOR). As for the range, the check made after the swap is
  # used if the swap was found because a latitude lies beyond +/-90.
  so <- .geo_effective(geo_result, "spatial_outliers")
  if (!is.null(so) && isTRUE(so$status == "flag")) {
    oi <- so$issues$outliers
    if (!is.null(oi) && length(oi$rows) > 0L) {
      # The wording of the finding depends on whether one site or several
      # distinct sites are flagged. The finding carries its own text and advice
      # (GEO_SPATIAL_OUTLIER is in .OWN_FIX_FLAGS), so that _FLAGS.csv, the PDF,
      # the review workbook and the app's Findings and Locations tabs show the
      # same sentence. The distances stay in the PDF's location section and the
      # review workbook's Location review tab.
      txt <- .geo_outlier_text(oi$n_sites %||% length(oi$rows))
      report <- add_geo(report, "Minor", "GEO_SPATIAL_OUTLIER",
        txt$description, txt$suggestion, rows = oi$rows)
    }
  }

  report
}


#' Route automatic coordinate corrections into the report tree as ADJUSTED
#' entries.
#'
#' Decimal recovery, longitude wrapping, a confirmed lat/lon swap and setting
#' the CRS to WGS84 all run in phase_clean, before validate_geo. The check
#' therefore sees the already corrected coordinates and raises no flag, so
#' without this the flag count would read "no geo issue" even though a
#' coordinate was rewritten. This reads the transformation log (the before and
#' after of each correction) and adds each correction as an ADJUSTED finding on
#' METADATA. ADJUSTED never blocks (bexis_eval only looks at the Critical level)
#' and is not a problem: it records that something was fixed, so the submitter
#' can confirm the moved coordinate on the Locations tab before the build.
#'
#' A three-letter Country_code written as its two-letter code (stage
#' "validate_geo_cc") is routed in the same way, as GEO_COUNTRY_CODE_ADJUSTED.
#'
#' @param report  Report tree from translate_errors().
#' @param id      Dataset identifier (keys the transformation log).
#' @return        The (possibly-mutated) report tree.
#' @keywords internal
#' @noRd
.route_geo_adjustments <- function(report, id) {
  if (is.null(id) || !length(id) || !nzchar(id)) return(report)
  if (!exists("get_transformations", mode = "function")) return(report)
  tx <- tryCatch(get_transformations(id), error = function(e) NULL)
  if (is.null(tx) || !nrow(tx)) return(report)

  # Only these correction steps get an ADJUSTED finding. Each entry gives the
  # flag code, the column the correction touched and a plain-language clause
  # that includes the reason, so that the reason about the declared country is
  # not applied to the CRS fix.
  spec <- list(
    repair_coordinates  = list(code = "GEO_DECIMAL_ADJUSTED", col = "Latitude/Longitude",
      what = "recovered a misplaced decimal point in a coordinate so it falls inside your declared country"),
    normalise_longitude = list(code = "GEO_LONGITUDE_ADJUSTED", col = "Longitude",
      what = "wrapped a longitude into the -180 to 180 range so it matches your declared country"),
    apply_geo_swap      = list(code = "GEO_SWAP_ADJUSTED", col = "Latitude/Longitude",
      what = "swapped latitude and longitude so the sites fall inside your declared country"),
    apply_crs_wgs84     = list(code = "GEO_CRS_ADJUSTED", col = "EPSG",
      what = "set the coordinate system to WGS84 (EPSG 4326) because your coordinates are already in degrees"),
    # A three-letter Country_code that the package rewrote as its two-letter
    # code (normalise_country_code_batch, stage "validate_geo_cc"). No
    # coordinate changes, so there is no location for the submitter to confirm:
    # the finding says what was done in the glossary's words and asks nothing
    # (`own_text`). Its column is the file's own header, as the log records it,
    # and its rows are the ones the log lists.
    validate_geo_cc     = list(code = "GEO_COUNTRY_CODE_ADJUSTED", col = "Country_code",
      own_text = TRUE))

  ensure_adjusted <- function(report) {
    if (is.null(report[["METADATA"]])) {
      empty <- list(MISSING = character(0), ERRORS = list())
      report[["METADATA"]] <- list(Critical = empty, Major = empty, Minor = empty)
    }
    if (is.null(report[["METADATA"]][["Adjusted"]])) {
      report[["METADATA"]][["Adjusted"]] <-
        list(MISSING = character(0), ERRORS = list())
    }
    report
  }

  for (stage in names(spec)) {
    rows_tx <- tx[tx$stage == stage, , drop = FALSE]
    if (!nrow(rows_tx)) next
    s <- spec[[stage]]
    befores <- rows_tx$original[nzchar(rows_tx$original)]
    afters  <- rows_tx$canonical[nzchar(rows_tx$canonical)]
    # One example per distinct change: several rows often share a pair.
    if (length(befores) == length(afters)) {
      keep <- !duplicated(paste(befores, afters, sep = "\r"))
      befores <- befores[keep]; afters <- afters[keep]
    } else {
      befores <- unique(befores); afters <- unique(afters)
    }
    ba <- if (length(befores) && length(afters))
      sprintf(" Original: %s. Adjusted to: %s.",
              paste(utils::head(befores, 3L), collapse = "; "),
              paste(utils::head(afters, 3L), collapse = "; "))
    else ""
    desc <- sprintf("During cleaning we %s.%s", s$what, ba)
    sugg <- "Confirm this on the Locations tab before building."
    err_row <- NA_integer_; err_val <- NA_character_; err_col <- s$col
    if (isTRUE(s$own_text)) {
      # The description and advice are the glossary's, word for word, followed
      # by the usual "Original: ... Adjusted to: ..." tail. The rows are the
      # ones the transformations log lists. A record keeps the first five rows
      # of a code, written like "3;7;12 (+2 more)". Each row is shown with the
      # country code as it was submitted.
      g <- .FLAG_GLOSSARY[[s$code]]
      desc <- paste0(g$description, ba)
      sugg <- g$suggestion
      cols <- unique(rows_tx$column[!is.na(rows_tx$column) & nzchar(rows_tx$column)])
      if (length(cols)) err_col <- cols[1L]
      smp <- sub(" \\(\\+[0-9]+ more\\)$", "", as.character(rows_tx$sample))
      rr <- lapply(seq_len(nrow(rows_tx)), function(i) {
        r <- suppressWarnings(as.integer(strsplit(smp[i], ";", fixed = TRUE)[[1]]))
        r <- r[!is.na(r)]
        list(row = r, value = rep(as.character(rows_tx$original[i]), length(r)))
      })
      r_all <- unlist(lapply(rr, `[[`, "row"))
      if (length(r_all)) {
        err_row <- as.integer(r_all)
        err_val <- unlist(lapply(rr, `[[`, "value"))
      }
    }
    report <- ensure_adjusted(report)
    err_df <- data.frame(
      row = err_row, column = err_col, value = err_val,
      description = desc, suggestion = sugg,
      stringsAsFactors = FALSE)
    # The EPSG that the file declared, which the correction replaced with 4326.
    # The Locations tab's "Build as EPSG:... (metres)" carries this number, so
    # the finding's How to fix names it as well (build_error_table,
    # .crs_adjusted_fix). If the file declared several, the first is used, as on
    # the Locations tab.
    if (identical(s$code, "GEO_CRS_ADJUSTED"))
      err_df$declared_epsg <- if (length(befores)) befores[1L] else NA_character_
    report[["METADATA"]][["Adjusted"]]$ERRORS[[s$code]] <-
      list(errors = err_df, reference = "adjusted")
  }
  report
}

#' The lines of the SENSOR_SHIELDING_TYPE_ADJUSTED finding, one for each kind of
#' rewrite in the transformation records of stage "sensor_shield_type_adjusted".
#' The line for a "No" written as NA on sensors without a shield comes first,
#' followed by one line for each plain word written as YES or NO. Row counts
#' read "1 row" or "n rows".
#' @param tx The dataset's transformation records of that stage.
#' @return Character vector, one line per kind of rewrite.
#' @keywords internal
#' @noRd
.shield_type_adjusted_lines <- function(tx) {
  n_rows <- function(n) sprintf("%d %s", n, if (n == 1L) "row" else "rows")
  n_aff <- ifelse(is.na(tx$n_affected), 1L, tx$n_affected)
  to_na <- !is.na(tx$canonical) & tx$canonical == "NA"
  out <- character(0)
  if (any(to_na))
    out <- sprintf(paste0("We wrote 'No' as NA on %s: these sensors have no shield ",
                          "(SENSOR_SHIELDING 'No'), and the submission template writes NA for them."),
                   n_rows(sum(n_aff[to_na])))
  word <- tx[!to_na, , drop = FALSE]
  key <- paste(word$original, word$canonical, sep = "\r")
  for (k in unique(key)) {
    hit <- which(key == k)
    canon <- word$canonical[hit[1L]]
    out <- c(out, sprintf("We wrote '%s' as '%s' on %s: %s is the answer for a %s shield.",
                          word$original[hit[1L]], canon,
                          n_rows(sum(n_aff[!to_na][hit])), canon,
                          if (identical(canon, "YES")) "homemade" else "company-provided"))
  }
  out
}

#' Route the SENSOR_SHIELDING_TYPE values that were rewritten to the template's
#' form into the report tree as an ADJUSTED entry
#' (SENSOR_SHIELDING_TYPE_ADJUSTED), in the same way as the country code
#' (.route_geo_adjustments). The entry is built from the dataset's
#' transformation records of stage "sensor_shield_type_adjusted", once per
#' dataset, with the rows the records list. Its text is the glossary's general
#' description followed by one line per kind of rewrite
#' (.shield_type_adjusted_lines). A value that was only standardised (Yes or No
#' in other capitals or spacing) has its own stage and is not routed; Y and N
#' count as another word and are routed. The verdict does not change, because
#' Adjusted is not Critical.
#' @param report  Report tree from translate_errors().
#' @param id      Dataset identifier (keys the transformation log).
#' @return        The (possibly-mutated) report tree.
#' @keywords internal
#' @noRd
.route_shield_type_adjustments <- function(report, id) {
  if (is.null(id) || !length(id) || !nzchar(id)) return(report)
  if (!exists("get_transformations", mode = "function")) return(report)
  tx <- tryCatch(get_transformations(id), error = function(e) NULL)
  if (is.null(tx) || !nrow(tx)) return(report)
  tx <- tx[tx$stage == .SS_TYPE_STAGE_ADJUSTED, , drop = FALSE]
  if (!nrow(tx)) return(report)

  code <- "SENSOR_SHIELDING_TYPE_ADJUSTED"
  g <- .FLAG_GLOSSARY[[code]]
  desc <- paste(c(g$description, .shield_type_adjusted_lines(tx)), collapse = "\n")
  cols <- unique(tx$column[!is.na(tx$column) & nzchar(tx$column)])
  err_col <- if (length(cols)) cols[1L] else .SS_TYPE_COL
  # The rows are the ones the transformations log lists. A record keeps the
  # first five of its rows, written like "3;7;12 (+2 more)". Each row is shown
  # with the value as it was submitted.
  smp <- sub(" \\(\\+[0-9]+ more\\)$", "", as.character(tx$sample))
  rr <- lapply(seq_len(nrow(tx)), function(i) {
    r <- suppressWarnings(as.integer(strsplit(smp[i], ";", fixed = TRUE)[[1]]))
    r <- r[!is.na(r)]
    list(row = r, value = rep(as.character(tx$original[i]), length(r)))
  })
  r_all <- unlist(lapply(rr, `[[`, "row"))
  err_row <- if (length(r_all)) as.integer(r_all) else NA_integer_
  err_val <- if (length(r_all)) unlist(lapply(rr, `[[`, "value")) else NA_character_

  if (is.null(report[["METADATA"]])) {
    empty <- list(MISSING = character(0), ERRORS = list())
    report[["METADATA"]] <- list(Critical = empty, Major = empty, Minor = empty)
  }
  if (is.null(report[["METADATA"]][["Adjusted"]]))
    report[["METADATA"]][["Adjusted"]] <- list(MISSING = character(0), ERRORS = list())
  err_df <- data.frame(row = err_row, column = err_col, value = err_val,
                       description = desc, suggestion = g$suggestion,
                       stringsAsFactors = FALSE)
  report[["METADATA"]][["Adjusted"]]$ERRORS[[code]] <-
    list(errors = err_df, reference = "adjusted")
  report
}

#' The lines of one SCHEMA_ALIAS_ADJUSTED finding, for one sheet and column. A
#' single rewritten value gives "We read 'RH' as RELATIVE_HUMIDITY (12 rows)."
#' Several values give a heading, "We read 2 values in this column as the
#' submission template's values:", with one bullet for each, e.g., "'RH' as
#' RELATIVE_HUMIDITY (12 rows)". The word is "row" for one and "rows" for more.
#' Each value is shown as it was submitted, with the word it was read as.
#'
#' A column whose rewrite has a reason to give (`closing`), e.g., the species
#' promises, keeps it with the line: "YES records that the data exists; it does
#' not claim the data has been sent." For a single value the reason follows the
#' line after a colon: "We read 'Not yet' as YES (124 rows): YES records that
#' the data exists; ...". For several values it is a separate line under the
#' list.
#' @param tx The alias records of that sheet and column.
#' @param closing The sentence the column's rewrite adds, or NULL for none.
#' @return Character vector, one element per line.
#' @keywords internal
#' @noRd
.alias_adjusted_lines <- function(tx, closing = NULL) {
  n_rows <- function(n) sprintf("%d %s", n, if (n == 1L) "row" else "rows")
  n_aff <- ifelse(is.na(tx$n_affected), 1L, tx$n_affected)
  key <- paste(tx$original, tx$canonical, sep = "\r")
  item <- vapply(unique(key), function(k) {
    hit <- which(key == k)
    sprintf("'%s' as %s (%s)", tx$original[hit[1L]], tx$canonical[hit[1L]],
            n_rows(sum(n_aff[hit])))
  }, character(1), USE.NAMES = FALSE)
  has_closing <- length(closing) == 1L && !is.na(closing) && nzchar(closing)
  if (length(item) == 1L)
    return(if (has_closing) sprintf("We read %s: %s", item, closing)
           else sprintf("We read %s.", item))
  # The closing sentence on its own line under the list (several values in a
  # column whose rewrite gives a reason).
  c(sprintf("We read %d values in this column as the submission template's values:",
            length(item)),
    paste0(.BULLET, item),
    if (has_closing) closing)
}

#' Route the values that the alias table (.LEVEL_ALIASES) read as another word
#' into the report tree as ADJUSTED entries, SCHEMA_ALIAS_ADJUSTED, in the same
#' way as the country code is routed by .route_geo_adjustments. The entries are
#' built from the dataset's transformation records with stage
#' "canonicalise_levels" and note "via alias match": one entry for each sheet
#' and column, with the rows the records list. Each entry's text is the
#' glossary's general description followed by the lines from
#' .alias_adjusted_lines.
#'
#' Only a rewrite to another word is routed (see .alias_is_adjusted). A rewrite
#' that changes only capitals, spaces, underscores, slashes or superscripts is a
#' standardised value and stays on the Transformations tab, and so does a
#' rewrite by case alone. Nothing is asked of the submitter and the verdict does
#' not change, because Adjusted is not Critical.
#'
#' The same rule holds for the column rewrites that run before the alias table:
#' LICENCE_ACCEPTED_FORMS and the "promised" species answers. These are the
#' .PRE_VALIDATION_REWRITES entries flagged `alias_finding`, with stage
#' "canonicalise_special". E.g., "CC-BY 4.0", "CC0 1.0", "CC-Zero" and "Not yet"
#' are routed, while "CC BY" and "cc-by" are standardised. Their records are
#' joined to the alias records of the same sheet and column in one entry, with
#' the template's value in capitals (e.g., YES for the rewrite's "Yes"). The
#' species columns also add the reason to the line (.alias_adjusted_lines). An
#' empty cell set to NO (clean_values.R, section 1D) is not routed and only
#' appears as a line on the Transformations tab.
#'
#' A second entry on the same sheet gets the key SCHEMA_ALIAS_ADJUSTED__2 (and
#' so on), which the error table strips. Routing again replaces the existing
#' entries.
#' @param report  Report tree from translate_errors().
#' @param id      Dataset identifier (keys the transformation log).
#' @return        The (possibly-mutated) report tree.
#' @keywords internal
#' @noRd
.route_alias_adjustments <- function(report, id) {
  if (is.null(id) || !length(id) || !nzchar(id)) return(report)
  if (!exists("get_transformations", mode = "function")) return(report)
  tx <- tryCatch(get_transformations(id), error = function(e) NULL)
  if (is.null(tx) || !nrow(tx)) return(report)
  kept <- .alias_adjusted_records(tx)
  tx <- kept$tx
  rule_of <- kept$rule_of
  if (!nrow(tx)) return(report)
  special_note <- .alias_special_rules()$card_note

  code <- "SCHEMA_ALIAS_ADJUSTED"
  g <- .FLAG_GLOSSARY[[code]]
  sheet <- normalise_colname(tx$sheet)
  sheet[is.na(sheet) | !nzchar(sheet)] <- "METADATA"
  col <- as.character(tx$column)
  col[is.na(col)] <- ""
  grp <- paste(sheet, col, sep = "\r")
  empty <- list(MISSING = character(0), ERRORS = list())
  cleared <- character(0)

  for (k in unique(grp)) {
    rec <- tx[grp == k, , drop = FALSE]
    sh <- sheet[grp == k][1L]
    if (is.null(report[[sh]]))
      report[[sh]] <- list(Critical = empty, Major = empty, Minor = empty)
    if (is.null(report[[sh]][["Adjusted"]]))
      report[[sh]][["Adjusted"]] <- empty
    # Routing again replaces this sheet's entries rather than adding to them.
    if (!(sh %in% cleared)) {
      have <- as.character(names(report[[sh]][["Adjusted"]]$ERRORS))
      report[[sh]][["Adjusted"]]$ERRORS[have == code | startsWith(have, paste0(code, "__"))] <- NULL
      cleared <- c(cleared, sh)
    }

    # The rows are the ones the transformations log lists. A record keeps the
    # first five of its rows, written like "3;7;12 (+2 more)". Each row is shown
    # with the value as it was submitted.
    smp <- sub(" \\(\\+[0-9]+ more\\)$", "", as.character(rec$sample))
    rr <- lapply(seq_len(nrow(rec)), function(i) {
      r <- suppressWarnings(as.integer(strsplit(smp[i], ";", fixed = TRUE)[[1]]))
      r <- r[!is.na(r)]
      list(row = r, value = rep(as.character(rec$original[i]), length(r)))
    })
    r_all <- unlist(lapply(rr, `[[`, "row"))
    err_row <- if (length(r_all)) as.integer(r_all) else NA_integer_
    err_val <- if (length(r_all)) unlist(lapply(rr, `[[`, "value")) else NA_character_
    # The reason a rewrite gives with its line (the species promises), if one of
    # this column's records is such a rewrite.
    closing <- unique(special_note[rule_of[grp == k]])
    closing <- closing[!is.na(closing) & nzchar(closing)]
    err_df <- data.frame(
      row = err_row, column = col[grp == k][1L], value = err_val,
      description = paste(c(g$description,
                            .alias_adjusted_lines(rec, if (length(closing)) closing[1L])),
                          collapse = "\n"),
      suggestion = g$suggestion, stringsAsFactors = FALSE)

    have <- as.character(names(report[[sh]][["Adjusted"]]$ERRORS))
    key <- if (code %in% have) {
      sprintf("%s__%d", code, sum(startsWith(have, paste0(code, "__"))) + 2L)
    } else code
    report[[sh]][["Adjusted"]]$ERRORS[[key]] <-
      list(errors = err_df, reference = "adjusted")
  }
  report
}

#' Route the ORCIDs that were rewritten with hyphens (normalise_orcid_batch,
#' stage "orcid_adjusted") into the report tree as an ADJUSTED entry
#' (SCHEMA_ORCID_ADJUSTED), in the same way as a value read through the alias
#' table (.route_alias_adjustments). The entries are built from the dataset's
#' transformation records: one entry for each sheet and column, with the rows
#' the records list. The records hold no ORCID, so the entry shows none either.
#' Its text is the glossary's general description followed by the number of
#' ORCIDs (.orcid_adjusted_line), which comes from the records' counts and not
#' from the rows they list. A second entry on the same sheet gets the key
#' SCHEMA_ORCID_ADJUSTED__2, which the error table strips. Routing again
#' replaces the entries. The verdict does not change, because Adjusted is not
#' Critical.
#' @param report  Report tree from translate_errors().
#' @param id      Dataset identifier (keys the transformation log).
#' @return        The (possibly-mutated) report tree.
#' @keywords internal
#' @noRd
.route_orcid_adjustments <- function(report, id) {
  if (is.null(id) || !length(id) || !nzchar(id)) return(report)
  if (!exists("get_transformations", mode = "function")) return(report)
  tx <- tryCatch(get_transformations(id), error = function(e) NULL)
  if (is.null(tx) || !nrow(tx)) return(report)
  tx <- tx[tx$stage == .ORCID_STAGE_ADJUSTED, , drop = FALSE]
  if (!nrow(tx)) return(report)

  code <- "SCHEMA_ORCID_ADJUSTED"
  g <- .FLAG_GLOSSARY[[code]]
  sheet <- normalise_colname(tx$sheet)
  sheet[is.na(sheet) | !nzchar(sheet)] <- "PEOPLE"
  col <- as.character(tx$column)
  col[is.na(col)] <- ""
  grp <- paste(sheet, col, sep = "\r")
  empty <- list(MISSING = character(0), ERRORS = list())
  cleared <- character(0)

  for (k in unique(grp)) {
    rec <- tx[grp == k, , drop = FALSE]
    sh <- sheet[grp == k][1L]
    if (is.null(report[[sh]]))
      report[[sh]] <- list(Critical = empty, Major = empty, Minor = empty)
    if (is.null(report[[sh]][["Adjusted"]]))
      report[[sh]][["Adjusted"]] <- empty
    # Routing again replaces this sheet's entries rather than adding to them.
    if (!(sh %in% cleared)) {
      have <- as.character(names(report[[sh]][["Adjusted"]]$ERRORS))
      report[[sh]][["Adjusted"]]$ERRORS[have == code | startsWith(have, paste0(code, "__"))] <- NULL
      cleared <- c(cleared, sh)
    }

    # The rows are the ones the transformations log lists. A record keeps the
    # first five of its rows, written like "3;7;12 (+2 more)".
    smp <- sub(" \\(\\+[0-9]+ more\\)$", "", as.character(rec$sample))
    r_all <- unlist(lapply(smp, function(s) {
      r <- suppressWarnings(as.integer(strsplit(s, ";", fixed = TRUE)[[1]]))
      r[!is.na(r)]
    }))
    err_row <- if (length(r_all)) as.integer(r_all) else NA_integer_
    n <- sum(ifelse(is.na(rec$n_affected), 1L, rec$n_affected))
    err_df <- data.frame(
      row = err_row, column = col[grp == k][1L], value = NA_character_,
      description = paste(c(g$description, .orcid_adjusted_line(n)), collapse = "\n"),
      suggestion = g$suggestion, stringsAsFactors = FALSE)

    have <- as.character(names(report[[sh]][["Adjusted"]]$ERRORS))
    key <- if (code %in% have) {
      sprintf("%s__%d", code, sum(startsWith(have, paste0(code, "__"))) + 2L)
    } else code
    report[[sh]][["Adjusted"]]$ERRORS[[key]] <-
      list(errors = err_df, reference = "adjusted")
  }
  report
}


translate_errors <- function(schema_results,
                             crossref_result,
                             schema,
                             columns_path = "columns.xlsx",
                             geo_result = NULL,
                             columns_def = NULL,
                             ts_result = NULL,
                             mc_result = NULL,
                             sl_result = NULL,
                             hb_result = NULL) {

  # ---- 0. Read Columns_definition for complete column inventory --------------
  #
  # schema$rules has only the controlled columns, because NO_CONTROL columns are
  # skipped. L.ERRORS$Format needs an entry for every column defined in
  # columns.xlsx, including the NO_CONTROL ones, which get "all good". A
  # data.frame that was read earlier is accepted, which avoids re-reading in
  # batch mode.
  if (is.null(columns_def)) {
    def <- readxl::read_excel(columns_path, sheet = "Columns_definition",
                              col_types = "text")
    def <- def[!is.na(def$Sheet) & !is.na(def$Column), ]
  } else {
    def <- columns_def
  }

  report_sheets <- c("METADATA", "PEOPLE", "VEGETATION_METADATA",
                     "VEGETATION_DATA", "SPECIES_DETAILS")


  # ---- 1. Build L.ERRORS skeleton -------------------------------------------
  L.ERRORS <- list(
    Compatibility = list(
      Open_sheet = setNames(
        lapply(report_sheets, function(s) list()),
        report_sheets
      )
    ),
    Structure = list(
      NameColumn = setNames(
        lapply(report_sheets, function(s) {
          list(Missing = character(0), Added = character(0))
        }),
        report_sheets
      )
    ),
    Format = list()
  )

  # Initialise Format: one entry per column per sheet, from columns.xlsx.
  for (sheet_name in report_sheets) {
    idx <- def$Sheet == sheet_name
    if (!any(idx)) next
    cols <- def$Column[idx]
    levs <- tolower(trimws(def$Level[idx]))
    L.ERRORS$Format[[sheet_name]] <- setNames(
      lapply(seq_along(cols), function(k) {
        list(errors = list(), reference = levs[k])
      }),
      cols
    )
  }


  # ---- 2. Map schema_results into which sheets we have results for ----------
  #
  # schema_results is keyed by "identifier/SheetName".
  # We need to match each key to a report_sheet by normalised name.
  schema_by_sheet <- list()
  for (key in names(schema_results)) {
    res   <- schema_results[[key]]
    parts <- strsplit(key, "/", fixed = TRUE)[[1]]
    sheet_raw  <- parts[length(parts)]
    sheet_norm <- normalise_colname(sheet_raw)
    # Match to the report_sheet names (already normalised/uppercase)
    if (sheet_norm %in% report_sheets) {
      schema_by_sheet[[sheet_norm]] <- res
    }
  }


  # ---- 3. Populate Format from schema validation ----------------------------
  for (sheet_norm in names(L.ERRORS$Format)) {
    res <- schema_by_sheet[[sheet_norm]]

    if (is.null(res)) {
      # There is no schema result for this sheet. If the cross-reference check
      # flagged the sheet as missing, mark all its columns "Empty". Otherwise
      # leave them as initialised (an empty list, which extract_errors_local
      # ignores).
      is_missing <- !is.null(crossref_result) &&
        nrow(crossref_result$flags) > 0 &&
        any(crossref_result$flags$flag == "missing_sheet" &
            toupper(gsub(" ", "_", crossref_result$flags$column)) == sheet_norm)

      if (is_missing) {
        for (cn in names(L.ERRORS$Format[[sheet_norm]])) {
          L.ERRORS$Format[[sheet_norm]][[cn]]$errors <- "Empty"
        }
      }
      next
    }

    # Structure: Missing and Added columns
    if (sheet_norm %in% names(L.ERRORS$Structure$NameColumn)) {
      if (length(res$unmatched_schema) > 0) {
        raw_missing <- vapply(res$unmatched_schema, function(cn) {
          rule <- schema$rules[[sheet_norm]][[cn]]
          if (!is.null(rule)) rule$col_raw else cn
        }, character(1), USE.NAMES = FALSE)
        L.ERRORS$Structure$NameColumn[[sheet_norm]]$Missing <- raw_missing
      }
      if (length(res$unmatched_data) > 0) {
        L.ERRORS$Structure$NameColumn[[sheet_norm]]$Added <- res$unmatched_data
      }
    }

    # Format: per-column results
    # L.ERRORS$Format keys come from columns.xlsx; res$details/all_na_cols
    # come from the actual data columns - may differ in case/spacing.
    # Build normalised lookups to bridge the gap.
    detail_norms <- if (length(res$details) > 0) {
      setNames(names(res$details), normalise_colname(names(res$details)))
    } else {
      character(0)
    }
    allna_norms  <- normalise_colname(res$all_na_cols)

    for (col_name in names(L.ERRORS$Format[[sheet_norm]])) {
      col_norm <- normalise_colname(col_name)

      if (col_norm %in% allna_norms) {
        # Column exists but entirely NA
        L.ERRORS$Format[[sheet_norm]][[col_name]]$errors <- "Empty"

      } else if (col_norm %in% names(detail_norms)) {
        # Column has bad rows - store the tibble
        raw_key <- detail_norms[[col_norm]]
        L.ERRORS$Format[[sheet_norm]][[col_name]]$errors <- res$details[[raw_key]]

      } else if (col_norm %in% res$unmatched_schema) {
        # Column missing from data entirely
        L.ERRORS$Format[[sheet_norm]][[col_name]]$errors <- "Empty"

      } else {
        # Passed validation or NO_CONTROL type
        L.ERRORS$Format[[sheet_norm]][[col_name]]$errors <- "all good"
      }
    }
  }


  # ---- 4. Compatibility from crossref flags -----------------------------------
  if (!is.null(crossref_result) && nrow(crossref_result$flags) > 0) {
    miss <- crossref_result$flags[crossref_result$flags$flag == "missing_sheet", ,
                                  drop = FALSE]
    for (i in seq_len(nrow(miss))) {
      sheet_key <- toupper(gsub(" ", "_", miss$column[i]))
      if (sheet_key %in% names(L.ERRORS$Compatibility$Open_sheet)) {
        L.ERRORS$Compatibility$Open_sheet[[sheet_key]] <- "Missing"
      }
    }
  }


  # ---- 4b. Conditional-Critical suppression: PEOPLE.SURVEY_ID ---------------
  #
  # SURVEY_ID in PEOPLE is tagged Critical in columns_v3.xlsx because it anchors
  # who collected vegetation-survey data. It only matters when the submitter
  # declared a survey in VEGETATION_METADATA.SURVEY_ID. So PEOPLE.SURVEY_ID is
  # required only if the VEGETATION_METADATA sheet exists and its SURVEY_ID
  # column has at least one non-NA value. The requirement is suppressed in three
  # cases:
  #   * the VEGETATION_METADATA sheet is absent, e.g., a submission with only logger data that happens to have a stub VEGETATION_DATA sheet
  #   * the VEGETATION_METADATA sheet is present but has no SURVEY_ID column, because the submitter did not use SURVEY_ID to link surveys
  #   * the VEGETATION_METADATA sheet is present but its SURVEY_ID column is entirely NA
  # When the VEGETATION_METADATA sheet is present and its SURVEY_ID column has
  # data, PEOPLE.SURVEY_ID stays required, e.g., when surveys are declared there
  # but none is linked to a person, which the curator needs to see.
  #
  # Scope: SURVEY_ID is the only column that is conditionally Critical in the
  # schema today. META_ID, RAW_DATA_IDENTIFIER, FIRSTNAME and LASTNAME are
  # always required. If the schema gets more conditional columns, extend this
  # block.
  require_ppl_survey_id <- FALSE
  for (key in names(schema_results)) {
    parts <- strsplit(key, "/", fixed = TRUE)[[1]]
    sheet_raw <- parts[length(parts)]
    if (normalise_colname(sheet_raw) != "VEGETATION_METADATA") next
    res <- schema_results[[key]]
    raw_allna <- if (is.null(res$all_na_cols)) character(0) else res$all_na_cols
    raw_unmsh <- if (is.null(res$unmatched_schema)) character(0) else res$unmatched_schema
    allna_norms <- normalise_colname(raw_allna)
    sid_absent  <- "SURVEY_ID" %in% raw_unmsh
    sid_all_na  <- "SURVEY_ID" %in% allna_norms
    if (!sid_absent && !sid_all_na) {
      require_ppl_survey_id <- TRUE
    }
    break  # first VEGETATION_METADATA entry is authoritative
  }
  if (!require_ppl_survey_id) {
    sid <- L.ERRORS$Format$PEOPLE[["SURVEY_ID"]]
    if (!is.null(sid) && identical(sid$errors, "Empty")) {
      L.ERRORS$Format$PEOPLE[["SURVEY_ID"]]$errors <- "all good"
    }
  }


  # ---- 5. Build report from L.ERRORS$Format ---------------------------------
  #
  # extract_errors_local splits one sheet's Format entries by severity.
  # For each sheet + severity level, splits entries into:
  #   MISSING - character vector of column names where errors == "Empty"
  #   ERRORS  - named list of the full list(errors=<df>, reference=<sev>)
  #             entries, for columns with bad-row tibbles
  extract_errors_local <- function(lst, level) {
    # 1. Filter to entries whose reference matches the severity level
    matching <- lst[vapply(lst, function(x) {
      identical(x$reference, level)
    }, logical(1))]

    # 2. Remove "all good" and uninitialised (empty list) entries
    matching <- matching[vapply(matching, function(x) {
      e <- x$errors
      if (is.data.frame(e))                          return(TRUE)
      if (is.character(e) && identical(e, "all good")) return(FALSE)
      if (is.character(e) && identical(e, "Empty"))    return(TRUE)
      if (is.list(e) && length(e) == 0)               return(FALSE)
      TRUE
    }, logical(1))]

    # 3. MISSING: columns where errors == "Empty" (all-NA or absent)
    is_missing <- vapply(matching, function(x) {
      is.character(x$errors) && identical(x$errors, "Empty")
    }, logical(1))
    L.MISSING <- names(matching)[is_missing]

    # 4. ERRORS: columns with bad-row data.frames (keep the full
    #    list(errors=, reference=) wrapper)
    L.ERROR.DF <- matching[vapply(matching, function(x) {
      is.data.frame(x$errors)
    }, logical(1))]

    list(MISSING = L.MISSING, ERRORS = L.ERROR.DF)
  }

  # Build the report for METADATA and PEOPLE, the two sheets that the Rmd reads
  # column-level findings from. Findings on any other sheet reach the report
  # only through the whole-sheet route below (.SYNTHETIC_SCHEMA_FLAGS) or the
  # TIMESERIES entries further down. Per-column findings on the vegetation and
  # species sheets are computed and then dropped.
  report <- list()
  for (sheet in c("METADATA", "PEOPLE")) {
    fmt <- L.ERRORS$Format[[sheet]]
    if (is.null(fmt)) {
      # Sheet has no columns at all in columns.xlsx (shouldn't happen)
      empty <- list(MISSING = character(0), ERRORS = list())
      report[[sheet]] <- list(Critical = empty, Major = empty, Minor = empty)
    } else {
      report[[sheet]] <- list(
        Critical = extract_errors_local(fmt, "critical"),
        Major    = extract_errors_local(fmt, "major"),
        Minor    = extract_errors_local(fmt, "minor")
      )
    }
  }

  # ---- 5-schema-synthetic. Route synthetic schema flags into report ---------
  #
  # validate_schema() also emits flags for a whole sheet. They do not fit the
  # per-column L.ERRORS$Format path, which is keyed by column name, so the
  # existing schema handling drops them. They are added here to
  # `report[[sheet]][[level]]$ERRORS`, so that the verdict gate sees them.
  # `.SYNTHETIC_SCHEMA_FLAGS` at the top of this file lists which flags these
  # are and why. `disambig_colname` is shown in Section 4 of the PDF report as
  # SCHEMA_DISAMBIG_COLNAME, through .BUILD_ERROR_TABLE_FLAG_RENAME.
  for (sheet_norm in names(schema_by_sheet)) {
    res <- schema_by_sheet[[sheet_norm]]
    if (is.null(res$flags) || nrow(res$flags) == 0L) next
    hit <- res$flags$flag %in% .SYNTHETIC_SCHEMA_FLAGS
    if (!any(hit)) next

    if (is.null(report[[sheet_norm]])) {
      sch_empty <- list(MISSING = character(0), ERRORS = list())
      report[[sheet_norm]] <- list(Critical = sch_empty,
                                     Major    = sch_empty,
                                     Minor    = sch_empty)
    }
    for (i in which(hit)) {
      level <- .to_level_word(res$flags$severity[i])
      if (is.null(level)) next
      err_df <- data.frame(
        row         = NA_integer_,
        column      = res$flags$column[i],
        value       = NA_character_,
        description = res$flags$description[i],
        suggestion  = res$flags$suggestion[i],
        stringsAsFactors = FALSE
      )
      key <- res$flags$flag[i]
      existing <- names(report[[sheet_norm]][[level]]$ERRORS)
      if (key %in% existing) {
        n_existing <- sum(startsWith(existing, paste0(key, "__"))) + 1L
        key <- sprintf("%s__%d", key, n_existing)
      }
      report[[sheet_norm]][[level]]$ERRORS[[key]] <- list(
        errors    = err_df,
        reference = tolower(level)
      )
    }
  }

  # ---- 5a. TIMESERIES-level flags (validate_timeseries) --------------------
  # The timeseries checks, e.g., TS_DATE_USABILITY, produce make_flag() rows
  # outside the columns.xlsx per-column Format path. They get their own report
  # entry instead of going through L.ERRORS$Format. any_critical_error() looks
  # at every sheet in `report`, so a Critical flag added here is enough to make
  # the verdict FAIL.
  #
  # Each flag becomes one entry in
  # report$TIMESERIES$Critical/Major/Minor$ERRORS, with a one-row errors
  # data.frame so that build_error_table() shows it like any other column-level
  # error. The entry's key is the flag code followed by the flag's position in
  # the flags table, e.g., "TS_DATE_USABILITY__1".
  if (!is.null(ts_result) && is.data.frame(ts_result$flags) &&
      nrow(ts_result$flags) > 0L) {
    ts_empty <- list(MISSING = character(0), ERRORS = list())
    ts_section <- list(Critical = ts_empty, Major = ts_empty, Minor = ts_empty)
    for (i in seq_len(nrow(ts_result$flags))) {
      sev_raw <- ts_result$flags$severity[i]
      level   <- .to_level_word(sev_raw)
      if (is.null(level)) next
      err_df <- data.frame(
        row         = NA_integer_,
        column      = ts_result$flags$column[i],
        value       = NA_character_,
        description = ts_result$flags$description[i],
        suggestion  = ts_result$flags$suggestion[i],
        stringsAsFactors = FALSE
      )
      # The key gets a sequence number as a suffix, as in the METADATA loop
      # below, so two rows with the same flag code at one level can never
      # overwrite each other silently. This matters, e.g., for the
      # TS_REGIME_CHANGE_AMPLITUDE rows, which are made for each sensor and
      # value column, and for any future conflict message split per RDI.
      flag_key <- sprintf("%s__%d", ts_result$flags$flag[i], i)
      ts_section[[level]]$ERRORS[[ flag_key ]] <- list(
        errors    = err_df,
        reference = tolower(level)
      )
    }
    report[["TIMESERIES"]] <- ts_section
  }

  # ---- 5a-bis. METADATA-level flags (validate_microclimate) -----------------
  # The cross-column checks in validate_microclimate (temperature names whose
  # sensor height does not agree, e.g., "Soil temperature" at a height above 0;
  # height consistency; and the two unit checks) return flags in the same
  # make_flag() form as the timeseries checks. A height that looks wrong for its
  # measurement is MAJOR and only advises. A missing height and the unit flags
  # are CRITICAL and block. Each flag reaches the verdict through the level word
  # below, which comes from the flag's own severity. Unlike TIMESERIES, the
  # METADATA entry has usually been filled by the schema step above (section 5),
  # so the flags are merged into the existing report$METADATA$<level>$ERRORS,
  # each as a new entry.
  if (!is.null(mc_result) && is.data.frame(mc_result$flags) &&
      nrow(mc_result$flags) > 0L) {
    if (is.null(report[["METADATA"]])) {
      mc_empty <- list(MISSING = character(0), ERRORS = list())
      report[["METADATA"]] <- list(Critical = mc_empty,
                                    Major    = mc_empty,
                                    Minor    = mc_empty)
    }
    for (i in seq_len(nrow(mc_result$flags))) {
      sev_raw <- mc_result$flags$severity[i]
      level   <- .to_level_word(sev_raw)
      if (is.null(level)) next
      err_df <- data.frame(
        row         = NA_integer_,
        column      = mc_result$flags$column[i],
        value       = NA_character_,
        description = mc_result$flags$description[i],
        suggestion  = mc_result$flags$suggestion[i],
        stringsAsFactors = FALSE
      )
      # The key ends in the flag's position in the flags table, so two flags
      # with the same flag code cannot overwrite each other. The check makes one
      # flag for each combination of code, measurement, height and, for a wrong
      # unit, the unit given.
      flag_key <- sprintf("%s__%d", mc_result$flags$flag[i], i)
      report[["METADATA"]][[level]]$ERRORS[[ flag_key ]] <- list(
        errors    = err_df,
        reference = tolower(level)
      )
    }
  }

  # ---- 5a-bis-I-bis. METADATA-level flags (validate_crossref) --------------
  # Besides missing_sheet, the crossref check emits several flags
  # (duplicate_key, duplicate_meta_id, rdi_ts_not_in_meta, rdi_meta_not_in_ts).
  # They belong in the errors table in Section 4 of the PDF report, and
  # any_critical_error() has to see them for the verdict. They exist only in
  # crossref_result$flags, and the Section 4 filter above reads only the
  # missing_sheet flags. Without routing them here, a CRITICAL duplicate_meta_id
  # (e.g., several Metadata rows sharing META_ID = 1) would be raised by the
  # check but never block the verdict.
  if (!is.null(crossref_result) && is.data.frame(crossref_result$flags) &&
      nrow(crossref_result$flags) > 0L) {
    # missing_sheet already flows into L.ERRORS$Compatibility above; skip
    # it here to avoid double-reporting.
    cr_flags <- crossref_result$flags[crossref_result$flags$flag !=
                                        "missing_sheet", , drop = FALSE]
    if (nrow(cr_flags) > 0L) {
      if (is.null(report[["METADATA"]])) {
        cr_empty <- list(MISSING = character(0), ERRORS = list())
        report[["METADATA"]] <- list(Critical = cr_empty,
                                      Major    = cr_empty,
                                      Minor    = cr_empty)
      }
      for (i in seq_len(nrow(cr_flags))) {
        sev_raw <- cr_flags$severity[i]
        level   <- .to_level_word(sev_raw)
        if (is.null(level)) next
        err_df <- data.frame(
          row         = NA_integer_,
          column      = cr_flags$column[i],
          value       = NA_character_,
          description = cr_flags$description[i],
          suggestion  = cr_flags$suggestion[i],
          stringsAsFactors = FALSE
        )
        flag_key <- sprintf("%s__%d", cr_flags$flag[i], i)
        report[["METADATA"]][[level]]$ERRORS[[ flag_key ]] <- list(
          errors    = err_df,
          reference = tolower(level)
        )
      }
    }
  }


  # ---- 5a-bis-II. METADATA-level flags (validate_sensor_length and more) ----
  # sl_result collects the flags of many checks, not only the SENSOR_LENGTH
  # check (phase_validate merges them in). They are merged into the report in
  # the same way as mc_result, and each flag's own severity decides its level.
  # The SENSOR_LENGTH flags are MAJOR, matching its level in columns.xlsx
  # (Columns_definition), except SENSOR_LENGTH_UNDETERMINED, which is MINOR.
  if (!is.null(sl_result) && is.data.frame(sl_result$flags) &&
      nrow(sl_result$flags) > 0L) {
    if (is.null(report[["METADATA"]])) {
      sl_empty <- list(MISSING = character(0), ERRORS = list())
      report[["METADATA"]] <- list(Critical = sl_empty,
                                    Major    = sl_empty,
                                    Minor    = sl_empty)
    }
    for (i in seq_len(nrow(sl_result$flags))) {
      sev_raw <- sl_result$flags$severity[i]
      level   <- .to_level_word(sev_raw)
      if (is.null(level)) next
      # The advisory about collapsed duplicate timeseries rows arrives through
      # the sl_results channel (merged in phase_validate), but it is about the
      # timeseries sheet, not about Metadata. It is filed under TIMESERIES with
      # a blank column, so that it never appears as a METADATA row with a logger
      # sheet name in the Column cell. The breakdown per logger stays in the
      # description.
      this_flag <- sl_result$flags$flag[i]
      # Rows left out because they hold only a sensor name
      # (drop_empty_timeseries_rows in clean_values.R) are filed under
      # TIMESERIES too, for the same reason. So are columns without a header
      # that hold only text (headerless_text_columns.R), which are also about
      # the timeseries sheet.
      is_ts_dup <- this_flag %in% c("ts_duplicate_row_collapsed", "ts_empty_rows_removed",
                                    "headerless_text_columns_removed")
      target    <- if (is_ts_dup) "TIMESERIES" else "METADATA"
      # The example rows of the submission template that were left out
      # (template_rows.R) are filed under the sheet they were on. The code that
      # produces this finding puts that sheet (TIMESERIES, PEOPLE or METADATA)
      # in the column slot, and the column itself stays blank, since the note is
      # about whole rows. The note itself names the sheet.
      is_tpl <- identical(this_flag, "template_example_rows")
      if (is_tpl) {
        sec <- sl_result$flags$column[i]
        target <- if (!is.na(sec) && sec %in% c("TIMESERIES", "PEOPLE")) sec else "METADATA"
      }
      if (is.null(report[[target]])) {
        tgt_empty <- list(MISSING = character(0), ERRORS = list())
        report[[target]] <- list(Critical = tgt_empty,
                                  Major    = tgt_empty,
                                  Minor    = tgt_empty)
      }
      err_df <- data.frame(
        row         = NA_integer_,
        column      = if (is_ts_dup || is_tpl) NA_character_ else sl_result$flags$column[i],
        value       = NA_character_,
        description = sl_result$flags$description[i],
        suggestion  = sl_result$flags$suggestion[i],
        stringsAsFactors = FALSE
      )
      flag_key <- sprintf("%s__%d", this_flag, i)
      report[[target]][[level]]$ERRORS[[ flag_key ]] <- list(
        errors    = err_df,
        reference = tolower(level)
      )
    }
  }

  # ---- 5a-bis-III. METADATA-level flags (validate_habitat) -----------------
  # HABITAT_TYPE x HABITAT_SUB_TYPE cross-check. Same merge-append
  # pattern as the other METADATA-level validators.
  if (!is.null(hb_result) && is.data.frame(hb_result$flags) &&
      nrow(hb_result$flags) > 0L) {
    if (is.null(report[["METADATA"]])) {
      hb_empty <- list(MISSING = character(0), ERRORS = list())
      report[["METADATA"]] <- list(Critical = hb_empty,
                                    Major    = hb_empty,
                                    Minor    = hb_empty)
    }
    for (i in seq_len(nrow(hb_result$flags))) {
      sev_raw <- hb_result$flags$severity[i]
      level   <- .to_level_word(sev_raw)
      if (is.null(level)) next
      err_df <- data.frame(
        row         = NA_integer_,
        column      = hb_result$flags$column[i],
        value       = NA_character_,
        description = hb_result$flags$description[i],
        suggestion  = hb_result$flags$suggestion[i],
        stringsAsFactors = FALSE
      )
      flag_key <- sprintf("%s__%d", hb_result$flags$flag[i], i)
      report[["METADATA"]][[level]]$ERRORS[[ flag_key ]] <- list(
        errors    = err_df,
        reference = tolower(level)
      )
    }
  }

  # ---- 5b-geo. GEO_CRS_MISMATCH as a structured flag ------------------------
  report <- .route_geo_crs_mismatch(report, geo_result)

  # ---- 5b-geo2. Range / swap / country / outlier as structured flags --------
  # An impossible range (CRITICAL) blocks. The swap, the country mismatch and a
  # longitude outside -180 to 180 (all MAJOR) and the outlier (MINOR) show up in
  # the app and the PDF.
  report <- .route_geo_flags(report, geo_result)

  # ---- 5b. Geo-derived advisory notes ---------------------------------------
  #
  # These are not schema errors. They are advisory notes on each geo check,
  # e.g., "we changed your three-letter country code to its two-letter code"
  # (the clean step has already rewritten it, so the schema LEVELS check does
  # not flag it). Stored in $notes for Rmd rendering.

  notes <- geo_to_notes(geo_result)

  # ---- 6. Return -------------------------------------------------------------
  list(
    L.ERRORS = L.ERRORS,
    report   = report,
    geo      = geo_result,  # pass-through for future Rmd sections
    notes    = notes        # advisory messages from geo
  )
}

#' Convenience: evaluate the BEXIS pass/fail criterion.
#'
#' @param report  A report object from translate_errors().
#' @return Logical - TRUE means FAIL (data has critical issues), FALSE means PASS.
#'
#' @note Uses `> 0`, not `> 1`: a dataset with exactly one critical error
#'   column must fail, not pass.
#'
#'   Walks every sheet in `report`, not just METADATA + PEOPLE. Mirrors
#'   `any_critical_error()` in report_helpers.R (the PDF gate) so the
#'   console PASS/FAIL counters agree with the PDF verdict on
#'   TIMESERIES-only failures (e.g. TS_DATE_USABILITY).
#' @noRd
bexis_eval <- function(report) {
  if (is.null(report) || length(report) == 0L) return(FALSE)
  for (sheet_name in names(report)) {
    sheet_rep <- report[[sheet_name]]
    if (is.null(sheet_rep) || is.null(sheet_rep$Critical)) next
    if (length(sheet_rep$Critical$MISSING) > 0L ||
        length(sheet_rep$Critical$ERRORS)  > 0L) {
      return(TRUE)
    }
  }
  FALSE
}


# =============================================================================
# GEO ADVISORY NOTES
# =============================================================================
#' Convert geo validation results into human-readable advisory notes.
#'
#' Walks through all checks in a validate_geo() result and produces
#' a character vector of plain-language notes for data submitters.
#'
#' @param geo_result  Output of validate_geo() for one dataset.
#' @return Character vector of notes (empty if all checks passed).
#' @noRd
geo_to_notes <- function(geo_result) {
  
  if (is.null(geo_result) || length(geo_result) == 0) return(character(0))
  # Skip error results (failed validation)
  if (!is.null(geo_result$error)) return(character(0))
  
  notes <- character(0)
  hr    <- function(title) c("", sprintf("== %s ==", title))
  # The meta_id of each row the checks read, taken from where the pipeline put
  # them on the result (.geo_attach_meta_ids). The row lists below show it
  # beside each row number.
  meta_ids <- attr(geo_result, "meta_ids")

  # --- 1. Normalised country codes -------------------------------------------
  # The package keeps the two-letter country code
  # (normalise_country_code_batch), so the note says what was done and that
  # nothing is asked of the submitter. The first two sentences are the Finding,
  # the last one is the Action, and there is no Why.
  nc <- geo_result$normalised_codes
  if (!is.null(nc) && nc$status == "flag") {
    notes <- c(notes, hr("COUNTRY CODE FORMAT"))
    for (i in seq_along(nc$mapping)) {
      notes <- c(notes, sprintf(
        paste0("  '%s' is a three-letter country code. The template uses two-letter ",
               "codes, so we changed it to '%s' in your submission."),
        names(nc$mapping)[i], unname(nc$mapping)[i]
      ))
    }
    notes <- c(notes,
               paste0("  Action: Nothing to do; you can use two-letter codes in your ",
                      "file next time.")
    )
  }
  
  # --- 2. CRS plausibility ---------------------------------------------------
  crs <- geo_result$crs_plausibility
  if (!is.null(crs) && crs$status == "flag") {
    notes <- c(notes, hr("CRS / EPSG MISMATCH"))
    for (nm in names(crs$issues)) {
      notes <- c(notes, sprintf("  %s", crs$issues[[nm]]$message))
    }
    notes <- c(notes,
               "  Why: The declared EPSG code describes a coordinate reference system",
               "  that does not match the actual coordinate values. Geographic CRS",
               "  (e.g. WGS84) uses degrees (-90 to 90 lat, -180 to 180 lon), while",
               "  projected CRS (e.g. UTM) uses metres (values in the thousands)."
    )
    if (!is.null(crs$suggestion)) {
      notes <- c(notes, sprintf("  Action: %s", crs$suggestion))
    }
  }
  
  # --- 3. Range issues -------------------------------------------------------
  rng <- geo_result$range
  if (!is.null(rng) && rng$status == "flag") {
    notes <- c(notes, hr("COORDINATE RANGE"))
    iss <- rng$issues
    
    if (!is.null(iss$missing)) {
      notes <- c(notes, sprintf("  %s", iss$missing$message))
      notes <- c(notes,
                 "  Why: Every row in Metadata must have both a Latitude and Longitude",
                 "  value. Missing coordinates prevent the location checks."
      )
    }
    
    if (!is.null(iss$out_of_range)) {
      notes <- c(notes, sprintf("  %s", iss$out_of_range$message))
      n_show <- min(10, length(c(iss$out_of_range$lat_rows,
                                 iss$out_of_range$lon_rows)))
      bad_rows <- unique(c(iss$out_of_range$lat_rows, iss$out_of_range$lon_rows))
      notes <- c(notes, sprintf(
        "  Affected rows: %s%s",
        paste(.row_with_meta_id(head(bad_rows, 10), meta_ids), collapse = ", "),
        if (length(bad_rows) > 10) sprintf(" ... (%d total)", length(bad_rows)) else ""
      ))
      notes <- c(notes,
                 "  Why: Valid latitude ranges from -90 to +90 and longitude from -180",
                 "  to +180 (WGS84). Values outside these ranges often indicate a lost",
                 "  decimal separator (e.g. -49.755 entered as -49755) or a unit error.",
                 "  Action: Check the original coordinate values for formatting errors."
      )
    }
    
    if (!is.null(iss$zero_zero)) {
      notes <- c(notes, sprintf("  %s", iss$zero_zero$message))
      notes <- c(notes,
                 "  Why: Coordinates (0, 0) point to the Gulf of Guinea, off the coast",
                 "  of West Africa. This is almost always a placeholder or default value",
                 "  rather than a real measurement location.",
                 "  Action: Replace (0, 0) coordinates with the actual site location."
      )
    }
  }
  
  # --- 4. Lat/lon swap -------------------------------------------------------
  swap <- geo_result$latlon_swap
  if (!is.null(swap) && swap$status == "flag") {
    notes <- c(notes, hr("LATITUDE / LONGITUDE SWAP"))
    for (nm in names(swap$issues)) {
      notes <- c(notes, sprintf("  %s", swap$issues[[nm]]$message))
    }
    notes <- c(notes,
               "  Why: This check compares coordinate values against valid ranges and",
               "  (where available) declared country polygons. When swapping the Latitude",
               "  and Longitude columns produces a better match, the columns are likely",
               "  in the wrong order.",
               "  Action: Swap the Latitude and Longitude columns in your Metadata sheet."
    )
    
    # Post-swap residual issues
    ps <- geo_result$post_swap
    if (!is.null(ps)) {
      ps_flags <- vapply(ps, function(r) r$status == "flag", logical(1))
      if (any(ps_flags)) {
        notes <- c(notes, "",
                   "  Note: After correcting the swap, the following findings remain:",
                   sprintf("  - %s", names(which(ps_flags)))
        )
      } else {
        notes <- c(notes,
                   "  Note: After correcting the swap, all other location checks pass."
        )
      }
    }
  }
  
  # --- 5. Country match ------------------------------------------------------
  # The results of the check made after the swap are used only for a swap where
  # the coordinates as submitted are impossible (Case A, see
  # .geo_defer_to_post_swap). For a Case B swap that is still flagged, the notes
  # describe the submitted coordinates, so they match the exported data.
  cm <- .geo_effective(geo_result, "country_match")

  if (!is.null(cm) && cm$status == "flag") {
    notes <- c(notes, hr("COUNTRY MATCH"))

    fmt_cc <- function(code, name) {
      if (is.null(name) || is.na(name) || !nzchar(name) ||
          identical(as.character(code), as.character(name))) {
        as.character(code)
      } else {
        sprintf("%s (%s)", code, name)
      }
    }

    # Overall finding - total sites + mismatch count + %. Denominator
    # is explicit in the sentence and carried by the table below.
    total    <- if (!is.null(cm$total_checked)) cm$total_checked else
                  max(1L, length(cm$outside_rows) +
                          (sum(cm$fraction_inside * 0) + 1L))
    n_out    <- length(cm$outside_rows)
    pct_out  <- if (total > 0L) 100 * n_out / total else 0
    notes <- c(notes, sprintf(paste0(
      "  Of the %d site(s) with valid coordinates and country code, ",
      "%d (%.1f%%) fall inside a different country polygon than the ",
      "METADATA COUNTRY_CODE column declares."),
      total, n_out, pct_out
    ))

    # Markdown table - declared vs detected per country. Pass-through
    # via the Rmd geo-notes parser's table-state handling.
    cs <- cm$country_summary
    if (!is.null(cs) && nrow(cs) > 0L) {
      # Cap at ~10 rows to keep PDF compact; collapse remainder into
      # an "(N other countries)" row.
      cs_show <- cs
      extra   <- NULL
      if (nrow(cs) > 10L) {
        cs_show <- cs[seq_len(10L), , drop = FALSE]
        tail    <- cs[-seq_len(10L), , drop = FALSE]
        extra   <- data.frame(
          code = sprintf("(%d other countries)", nrow(tail)),
          name = "",
          declared = sum(tail$declared),
          detected = sum(tail$detected),
          stringsAsFactors = FALSE
        )
      }
      notes <- c(notes, "",
                 "  | Country | Declared | Detected |",
                 "  |:---|---:|---:|")
      for (i in seq_len(nrow(cs_show))) {
        label <- fmt_cc(cs_show$code[i], cs_show$name[i])
        notes <- c(notes, sprintf("  | %s | %d | %d |",
                                   label,
                                   cs_show$declared[i],
                                   cs_show$detected[i]))
      }
      if (!is.null(extra)) {
        notes <- c(notes, sprintf("  | %s | %d | %d |",
                                   extra$code, extra$declared, extra$detected))
      }
      # Totals row
      notes <- c(notes, sprintf("  | **Total** | **%d** | **%d** |",
                                 sum(cs$declared), sum(cs$detected)))
      notes <- c(notes, "")
    }

    # Specific mismatches - one bullet per (declared, detected, n).
    mm <- cm$mismatches
    if (!is.null(mm) && nrow(mm) > 0L) {
      notes <- c(notes, "  Specific mismatches:")
      n_show <- min(10L, nrow(mm))
      for (j in seq_len(n_show)) {
        decl_l <- fmt_cc(mm$declared_cc[j], mm$declared_name[j])
        det_l  <- fmt_cc(mm$detected_cc[j], mm$detected_name[j])
        plural <- if (mm$n[j] == 1L) "site was" else "sites were"
        notes <- c(notes, sprintf(
          "  - %d %s declared **%s**, detected in **%s**.",
          mm$n[j], plural, decl_l, det_l
        ))
      }
      if (nrow(mm) > 10L) {
        notes <- c(notes, sprintf("  - ... (%d other mismatch patterns)",
                                   nrow(mm) - 10L))
      }
    }

    # Countries that were skipped because no polygon was found for them in the
    # Natural Earth data are listed as plain lines, because they do not fit the
    # table above.
    for (cc in names(cm$per_country)) {
      pc <- cm$per_country[[cc]]
      if (!is.null(pc$status) && pc$status == "skip") {
        notes <- c(notes, sprintf(
          "  - Polygon lookup skipped for %s: %s", cc, pc$message))
      }
    }

    notes <- c(notes,
               "  Why: Each site's coordinates are checked against a polygon of",
               "  the declared country (with a ~5 km buffer for coastal/border",
               "  sites). A low match rate may indicate: wrong country code,",
               "  swapped lat/lon, lost decimal separators, or coordinates in a",
               "  different CRS.",
               "  Action: Verify that coordinates and country codes are correct."
    )
  } else if (!is.null(cm_why <- .geo_country_not_checked(geo_result))) {
    # Nothing was compared. Say so, so the report does not count the check as
    # passed.
    notes <- c(notes, hr("COUNTRY MATCH"),
               paste0("  Not checked. No site could be compared with its country: ", cm_why))
  }

  # --- 6. Spatial outliers ---------------------------------------------------
  # The results of the check made after the swap are used only for a swap where
  # the coordinates as submitted are impossible (Case A, see
  # .geo_defer_to_post_swap).
  so <- .geo_effective(geo_result, "spatial_outliers")

  if (!is.null(so) && so$status == "flag") {
    notes <- c(notes, hr("SPATIAL OUTLIERS"))
    oi <- so$issues$outliers
    notes <- c(notes, sprintf("  %s", oi$message))
    
    # Show individual outlier distances (up to 10)
    n_show <- min(10, oi$n_flagged)
    for (j in seq_len(n_show)) {
      notes <- c(notes, sprintf(
        "  - Row %s: %.1f km from spatial median",
        .row_with_meta_id(oi$rows[j], meta_ids), oi$distances_km[j]
      ))
    }
    if (oi$n_flagged > 10) {
      notes <- c(notes, sprintf("  ... (%d outliers total)", oi$n_flagged))
    }
    
    # The limit is the larger of Q3 + 3*IQR of the distances and a 10 km floor.
    # When the floor set the limit (so$floor_applied), the limit is not based on
    # Q3 + 3*IQR, so the second sentence says what it is instead: "the shortest
    # distance we treat as a possible location error". When the spread of the
    # distances set the limit, the sentence gives the Q3 + 3*IQR rule.
    limit_lines <- if (isTRUE(so$floor_applied)) {
      paste0("  are computed. Points beyond %.1f km (the shortest distance we treat\n",
             "  as a possible location error) are flagged. This does not necessarily mean\n")
    } else {
      paste0("  are computed. Points beyond %.1f km (based on Q3 + 3*IQR of all\n",
             "  inter-point distances) are flagged. This does not necessarily mean\n")
    }
    notes <- c(notes,
               sprintf(paste0(
                 "  Why: Distances from each point to the spatial median of all points\n",
                 limit_lines,
                 "  the data is wrong - widely dispersed networks will trigger this.\n",
                 "  Action: Verify that flagged sites are at their intended locations."
               ), so$threshold_km)
    )
  } else if (!is.null(so_why <- .geo_outlier_not_checked(geo_result))) {
    # The check was skipped because there are too few places. Say so, in the
    # same form as the country check, so the report does not count it as passed.
    notes <- c(notes, hr("SPATIAL OUTLIERS"),
               paste0("  Not checked. ", so_why))
  }

  # Clean up: remove leading empty line if present
  if (length(notes) > 0 && notes[1] == "") notes <- notes[-1]
  
  notes
}

#' Write the geo advisory notes to a text file, <identifier>_geo_notes.txt, in
#' `output_dir`. The notes are advice for the submitter and do not affect the
#' verdict.
#'
#' @param notes      Character vector from translate_errors()$notes.
#' @param identifier Dataset identifier.
#' @param output_dir Output directory.
#' @return Path to the written file (invisibly), or NULL if no notes.
#' @noRd
write_geo_notes <- function(notes, identifier, output_dir) {
  if (length(notes) == 0) return(invisible(NULL))
  clean_id <- tools::file_path_sans_ext(identifier)
  path <- file.path(output_dir, paste0(clean_id, "_geo_notes.txt"))
  header <- sprintf("Geo advisory notes for: %s\nGenerated: %s\n",
                     clean_id, Sys.time())
  writeLines(c(header, notes), path)
  message(sprintf("  [geo] Notes written: %s", path))
  invisible(path)
}

# =============================================================================
# BATCH TRANSLATION
# =============================================================================

#' Translate validation results for all datasets in a normalised_data object.
#'
#' Returns the results for every dataset (see @return). Its `report` and
#' `errors` elements, named lists keyed by dataset identifier, plug directly
#' into export_bexis_batch():
#'   export_bexis_batch(assembled, output_dir,
#'                      report = batch_tr$report,
#'                      errors = batch_tr$errors)
#'
#' @param norm             A normalised_data object (for dataset identifiers).
#' @param schema_results   Output of validate_schema_batch().
#' @param crossref_results Named list of validate_crossref() results, one per
#'                         dataset identifier.  If NULL, crossref is skipped.
#' @param schema           Parsed schema from parse_schema().
#' @param columns_path     Path to columns.xlsx.
#' @param geo_results      Named list of validate_geo() results (optional).
#' @param verbose          Print progress (default TRUE).
#'
#' @return A list with:
#'   $report  - named list of report objects (for FULL.OUTPUT$REPORT)
#'   $errors  - named list of L.ERRORS objects (for FULL.OUTPUT$ERRORS)
#'   $geo     - named list of geo results (pass-through)
#'   $notes   - named list of geo advisory notes (geo_to_notes())
#'   $bexis_eval - named logical vector (TRUE = FAIL)
#'   $summary - data.frame overview
#' @noRd
translate_errors_batch <- function(norm,
                                   schema_results,
                                   crossref_results = NULL,
                                   schema,
                                   columns_path = "columns.xlsx",
                                   geo_results  = NULL,
                                   ts_results   = NULL,
                                   mc_results   = NULL,
                                   sl_results   = NULL,
                                   hb_results   = NULL,
                                   verbose = TRUE) {

  data_list <- extract_data_list(norm)
  ids <- names(data_list)

  # Read Columns_definition once for the whole batch, rather than re-reading
  # columns.xlsx for every dataset in the loop.
  columns_def <- readxl::read_excel(columns_path, sheet = "Columns_definition",
                                     col_types = "text")
  columns_def <- columns_def[!is.na(columns_def$Sheet) &
                               !is.na(columns_def$Column), ]

  reports   <- setNames(vector("list", length(ids)), ids)
  errors    <- setNames(vector("list", length(ids)), ids)
  geo_out   <- setNames(vector("list", length(ids)), ids)
  evals     <- setNames(logical(length(ids)), ids)
  notes_out <- setNames(vector("list", length(ids)), ids)

  for (id in ids) {
    if (verbose) message(sprintf("  [translate] %-40s", id), appendLF = FALSE)

    # Filter schema_results to this dataset
    ds_keys <- names(schema_results)[startsWith(names(schema_results),
                                                paste0(id, "/"))]
    ds_sv <- schema_results[ds_keys]

    # Cross-ref for this dataset
    cr <- if (!is.null(crossref_results)) crossref_results[[id]] else NULL

    # Geo for this dataset
    geo <- if (!is.null(geo_results)) geo_results[[id]] else NULL

    # TIMESERIES-level validator output for this dataset
    tsr <- if (!is.null(ts_results)) ts_results[[id]] else NULL

    # METADATA-level microclimate-consistency validator output
    mcr <- if (!is.null(mc_results)) mc_results[[id]] else NULL

    # METADATA-level SENSOR_LENGTH conditional-validator output
    slr <- if (!is.null(sl_results)) sl_results[[id]] else NULL

    # METADATA-level HABITAT type x sub-type cross-check
    hbr <- if (!is.null(hb_results)) hb_results[[id]] else NULL

    # Translate
    tr <- tryCatch(
      translate_errors(ds_sv, cr, schema, columns_path, geo,
                       columns_def = columns_def, ts_result = tsr,
                       mc_result = mcr, sl_result = slr, hb_result = hbr),
      error = function(e) {
        .note_check_error("translate_errors", id, e)
        warning(sprintf("translate_errors [%s]: %s", id, e$message))
        NULL
      }
    )

    if (is.null(tr)) {
      if (verbose) message(" ERROR")
      evals[id] <- NA
      next
    }

    # Add the coordinate corrections that were applied automatically as ADJUSTED
    # flags. This is done here and not inside translate_errors() because it
    # needs the dataset id to read the transformation log. It never affects the
    # verdict, because Adjusted is not Critical.
    tr$report     <- .route_geo_adjustments(tr$report, id)
    # The same for a SENSOR_SHIELDING_TYPE that was rewritten to the template's
    # form.
    tr$report     <- .route_shield_type_adjustments(tr$report, id)
    # The same for a value that was read through the alias table as another
    # word.
    tr$report     <- .route_alias_adjustments(tr$report, id)
    # The same for an ORCID that was submitted with spaces, dots or missing
    # hyphens and rewritten with hyphens.
    tr$report     <- .route_orcid_adjustments(tr$report, id)
    reports[[id]] <- tr$report
    errors[[id]]  <- tr$L.ERRORS
    geo_out[[id]] <- tr$geo
    notes_out[[id]] <- tr$notes
    evals[id]     <- bexis_eval(tr$report)

    if (verbose) {
      tag <- if (evals[id]) "FAIL" else "PASS"
      # Count issues across all sheets (METADATA, PEOPLE, TIMESERIES, ...)
      # so the console counters agree with the widened BEXIS verdict.
      count_level <- function(rep, level) {
        total <- 0L
        for (sh in names(rep)) {
          entry <- rep[[sh]][[level]]
          if (is.null(entry)) next
          total <- total + length(entry$MISSING) + length(entry$ERRORS)
        }
        total
      }
      n_crit <- count_level(tr$report, "Critical")
      n_maj  <- count_level(tr$report, "Major")
      message(sprintf(" %s  (crit:%d  maj:%d)", tag, n_crit, n_maj))
    }
  }

  # Summary data.frame
  summary_df <- data.frame(
    identifier  = ids,
    bexis_eval  = evals,
    crit_missing = vapply(ids, function(id) {
      r <- reports[[id]]
      if (is.null(r)) return(NA_integer_)
      length(r$METADATA$Critical$MISSING) + length(r$PEOPLE$Critical$MISSING)
    }, integer(1)),
    crit_errors = vapply(ids, function(id) {
      r <- reports[[id]]
      if (is.null(r)) return(NA_integer_)
      length(r$METADATA$Critical$ERRORS) + length(r$PEOPLE$Critical$ERRORS)
    }, integer(1)),
    maj_missing = vapply(ids, function(id) {
      r <- reports[[id]]
      if (is.null(r)) return(NA_integer_)
      length(r$METADATA$Major$MISSING) + length(r$PEOPLE$Major$MISSING)
    }, integer(1)),
    maj_errors = vapply(ids, function(id) {
      r <- reports[[id]]
      if (is.null(r)) return(NA_integer_)
      length(r$METADATA$Major$ERRORS) + length(r$PEOPLE$Major$ERRORS)
    }, integer(1)),
    stringsAsFactors = FALSE
  )
  rownames(summary_df) <- NULL

  # Console summary
  n_fail <- sum(evals, na.rm = TRUE)
  n_pass <- sum(!evals, na.rm = TRUE)
  n_err  <- sum(is.na(evals))
  if (verbose) {
    message(sprintf("\ntranslate_errors_batch: %d PASS, %d FAIL, %d errors out of %d",
                    n_pass, n_fail, n_err, length(ids)))
  }

  list(
    report     = reports,
    errors     = errors,
    geo        = geo_out,
    notes      = notes_out,
    bexis_eval = evals,
    summary    = summary_df
  )
}
