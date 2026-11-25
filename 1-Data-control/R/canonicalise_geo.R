# =============================================================================
# canonicalise_geo.R
#
# Single decision point for "given a sheet with LATITUDE/LONGITUDE values
# and a declared EPSG, what coordinates should the consumer use, and was
# anything rewritten?".
#
# Background. Three real-world failure modes drive this module:
#
#   A. Declared = projected, values = projected (EPSG:21781
#      with CH1903 metres). Hardcoded crs=4326 in the plot functions throws
#      the markers off the map. We must reproject -> WGS84.
#
#   B. Declared = projected, values = WGS84 degrees (EPSG:3857
#      declared, lat/lon already in degrees). The DECLARATION is wrong, the
#      VALUES are fine. Reprojecting would corrupt correct data, so we must
#      NOT reproject; we treat the values as WGS84 and warn loudly.
#
#   C. Declared = geographic, values = degrees. Trivial pass-through, no
#      record, no warning.
#
# `validate_geo.R` already knows how to distinguish these via
# `check_crs_plausibility()`. This module applies the same range test (it does
# not call that function) as a shared before-check so the validator's decision
# and the plot functions in `report_plots.R` agree, instead of a plot hardcoding
# crs=4326 on whatever values it sees.
#
# This module is the shared decision surface. Both consumers
# (validate_geo + the plot functions) feed their data through
# `canonicalise_geo_coords()` and use the returned, possibly-reprojected,
# data.frame.
#
# Pipeline position: the load order of the files does not matter, because
# record_transformation() (transformation_log.R, called on the reprojection
# path) is looked up only when it runs; validate_geo.R and report_plots.R both
# consume the helper.
# =============================================================================

# ---- dependencies -----------------------------------------------------------
# sf functions are called with the sf:: prefix throughout. sf is declared in
# DESCRIPTION Imports, so this module does not check that it is installed.


# =============================================================================
# DECISION VOCABULARY
# =============================================================================
# The fixed set of values that the helper returns. Callers should compare
# against these values, not free-form strings, so that a typo is a hard error.
.GEO_DECISIONS <- c(
  "wgs84_native",          # declared CRS geographic (not only 4326), values look like degrees; also an already canonicalised frame
  "reprojected",           # declared CRS == projected, values consistent;
                           # coordinates were rewritten to WGS84
  "mismatch_kept_values",  # declaration disagrees with value range; values
                           # left as-is and a warning is surfaced
  "no_coords",             # no usable coordinates to inspect
  "invalid_epsg"           # declared EPSG could not be parsed; treated as 4326
)


# =============================================================================
# PUBLIC API
# =============================================================================

#' Canonicalise sensor coordinates to WGS84, gating on a value-range check.
#'
#' Uses the same range test as `check_crs_plausibility()` in validate_geo.R: a
#' latitude up to 90 and a longitude up to 180 look like degrees. It reprojects
#' only when a projected CRS is declared and the values do not look like
#' degrees; otherwise it leaves the values as they are, and warns when the
#' declared CRS and the values disagree or the reprojection fails.
#'
#' @param metadata    A data.frame with at least the lat/lon columns
#'                    (typically `assembled[[id]]$METADATA`).
#' @param epsg        Declared EPSG code. If NULL, the helper looks for an
#'                    `EPSG` column on `metadata` and falls back to 4326.
#' @param identifier  Dataset identifier; used when calling
#'                    `record_transformation()`. Pass NULL to skip the
#'                    transformation-log call (useful for tests).
#' @param lat_col     Latitude column name. Default LATITUDE (post-assembly
#'                    casing). Validators that work pre-assembly pass
#'                    "Latitude".
#' @param lon_col     Longitude column name. Default LONGITUDE.
#' @param sheet_label Sheet name to record on the transformation entry.
#'                    Default "METADATA". Validator path passes the actual
#'                    data sheet name (typically a TIMESERIES variant).
#'
#' @return A list:
#'   * `metadata`      data.frame; coordinates rewritten when reprojected,
#'                     otherwise returned unchanged. An attribute
#'                     `geo_canonicalised = TRUE` is set so a second call
#'                     on the same metadata is a no-op (idempotency guard).
#'   * `declared_epsg` integer; the EPSG actually used for the decision
#'                     (4326 when invalid / missing).
#'   * `decision`      one of `.GEO_DECISIONS`.
#'   * `message`       single human-readable sentence describing the decision.
#'   * `warning`       logical; TRUE only for `mismatch_kept_values`.
#' @noRd
canonicalise_geo_coords <- function(metadata,
                                    epsg        = NULL,
                                    identifier  = NULL,
                                    lat_col     = "LATITUDE",
                                    lon_col     = "LONGITUDE",
                                    sheet_label = "METADATA") {

  # ---- Idempotency -----------------------------------------------------------
  # If the helper has already run on this frame, short-circuit. Without this
  # guard a caller that wraps both the validator and a plot would emit two
  # transformation records for one logical reprojection.
  if (isTRUE(attr(metadata, "geo_canonicalised"))) {
    return(.geo_decision(
      metadata, epsg %||% 4326L, "wgs84_native",
      "Coordinates already canonicalised earlier in this run.",
      warning_flag = FALSE
    ))
  }

  # ---- Trivial / defensive paths --------------------------------------------
  if (is.null(metadata) || !is.data.frame(metadata) || nrow(metadata) == 0L) {
    return(.geo_decision(
      metadata, epsg %||% 4326L, "no_coords",
      "No metadata rows available; coordinates left unchanged.",
      warning_flag = FALSE
    ))
  }

  if (!all(c(lat_col, lon_col) %in% names(metadata))) {
    return(.geo_decision(
      metadata, epsg %||% 4326L, "no_coords",
      sprintf("Lat/lon columns (%s / %s) absent; coordinates left unchanged.",
              lat_col, lon_col),
      warning_flag = FALSE
    ))
  }

  # ---- Resolve declared EPSG -------------------------------------------------
  resolved <- .resolve_epsg(metadata, epsg)
  declared_epsg <- resolved$epsg
  if (resolved$invalid) {
    return(.geo_decision(
      metadata, declared_epsg, "invalid_epsg",
      sprintf("Declared EPSG %s could not be parsed; treating as WGS84 (no reprojection).",
              resolved$raw),
      warning_flag = FALSE
    ))
  }

  # ---- Coerce coords to numeric and gate on completeness --------------------
  lat <- suppressWarnings(as.numeric(as.character(metadata[[lat_col]])))
  lon <- suppressWarnings(as.numeric(as.character(metadata[[lon_col]])))
  coord_ok <- !is.na(lat) & !is.na(lon)

  if (!any(coord_ok)) {
    return(.geo_decision(
      metadata, declared_epsg, "no_coords",
      "No non-NA lat/lon pairs available; coordinates left unchanged.",
      warning_flag = FALSE
    ))
  }

  # ---- Inspect declared CRS class -------------------------------------------
  is_longlat <- isTRUE(sf::st_is_longlat(sf::st_crs(declared_epsg)))
  max_abs_lat <- max(abs(lat[coord_ok]))
  max_abs_lon <- max(abs(lon[coord_ok]))
  looks_like_degrees <- max_abs_lat <= 90 && max_abs_lon <= 180

  # Case C: declared geographic + values look like degrees -> trivial pass.
  if (is_longlat && looks_like_degrees) {
    msg <- if (declared_epsg == 4326L) {
      "EPSG:4326 declared; values are degrees. No reprojection."
    } else {
      sprintf("EPSG:%d declared (geographic); values are degrees. No reprojection.",
              declared_epsg)
    }
    return(.geo_decision(metadata, declared_epsg, "wgs84_native",
                         msg, warning_flag = FALSE))
  }

  # A geographic CRS is declared but the values are too large for degrees.
  # Without the right EPSG nothing can be corrected, so the values are kept and
  # a warning is returned. This is rare; it is the reverse of case B (projected
  # declared, degrees as values).
  if (is_longlat && !looks_like_degrees) {
    return(.geo_decision(
      metadata, declared_epsg, "mismatch_kept_values",
      sprintf(paste0("Declared CRS (EPSG:%d) is geographic but coordinate ",
                     "values are too large for degrees (max |lat|=%.1f, ",
                     "max |lon|=%.1f). Values left as-is; please verify ",
                     "the declared EPSG."),
              declared_epsg, max_abs_lat, max_abs_lon),
      warning_flag = TRUE
    ))
  }

  # Case B: a projected CRS is declared, but the values look like degrees. The
  # declaration is wrong and the values are fine, so they are not reprojected:
  # corrupting correct data is the worst possible failure. The check only gives
  # a warning.
  if (!is_longlat && looks_like_degrees) {
    return(.geo_decision(
      metadata, declared_epsg, "mismatch_kept_values",
      sprintf(paste0("Declared CRS (EPSG:%d) is projected but coordinate ",
                     "values look like degrees (max |lat|=%.4f, ",
                     "max |lon|=%.4f). Values interpreted as WGS84; ",
                     "please verify the declared EPSG."),
              declared_epsg, max_abs_lat, max_abs_lon),
      warning_flag = TRUE
    ))
  }

  # Case A: a projected CRS is declared and the values are projected, so they
  # are reprojected to WGS84. Only the rows with complete coordinates are
  # converted, because st_as_sf() does not accept missing coordinates by
  # default, and the result is written back to those same rows.
  reproj <- tryCatch({
    df_sub  <- metadata[coord_ok, , drop = FALSE]
    pts     <- sf::st_as_sf(df_sub, coords = c(lon_col, lat_col),
                             crs = declared_epsg)
    pts_wgs <- sf::st_transform(pts, 4326)
    sf::st_coordinates(pts_wgs)
  }, error = function(e) {
    # sf::st_transform can fail for exotic / unsupported CRSes. Fall through
    # to mismatch-kept-values rather than crashing the report.
    NULL
  })

  if (is.null(reproj)) {
    return(.geo_decision(
      metadata, declared_epsg, "mismatch_kept_values",
      sprintf(paste0("Could not reproject from EPSG:%d to WGS84 (sf returned ",
                     "an error). Values left as-is."),
              declared_epsg),
      warning_flag = TRUE
    ))
  }

  metadata[[lon_col]][coord_ok] <- reproj[, 1]
  metadata[[lat_col]][coord_ok] <- reproj[, 2]
  n_affected <- sum(coord_ok)

  if (!is.null(identifier) &&
      exists("record_transformation", mode = "function")) {
    record_transformation(
      identifier = identifier,
      stage      = "canonicalise_geo",
      kind       = "reproject",
      sheet      = sheet_label,
      column     = sprintf("%s/%s", lat_col, lon_col),
      original   = sprintf("EPSG:%d (declared)", declared_epsg),
      canonical  = "EPSG:4326",
      n_affected = n_affected,
      sample     = NA_character_,
      note       = sprintf(paste0("Coordinates reprojected from declared ",
                                   "CRS (EPSG:%d) to WGS84 for the PDF map ",
                                   "and downstream geo checks."),
                           declared_epsg)
    )
  }

  .geo_decision(
    metadata, declared_epsg, "reprojected",
    sprintf("Reprojected %d coordinate pair(s) from EPSG:%d to WGS84.",
            n_affected, declared_epsg),
    warning_flag = FALSE
  )
}


# =============================================================================
# INTERNAL HELPERS
# =============================================================================

#' Resolve the declared EPSG to an integer.
#'
#' An explicit `epsg` is used as given. When it is NULL, the first value of the
#' sheet's EPSG column that can be read as a number is used, and 4326 when the
#' sheet has no such column or it is empty.
#'
#' Returns list(epsg, invalid, raw). `invalid` is TRUE when a value was given
#' but none can be read as a number (e.g., "foo", "21781bis"); epsg is then 4326
#' and `raw` holds the text as submitted.
#' @keywords internal
#' @noRd
.resolve_epsg <- function(metadata, epsg) {
  if (!is.null(epsg)) {
    parsed <- suppressWarnings(as.integer(epsg))
    if (is.na(parsed)) {
      return(list(epsg = 4326L, invalid = TRUE,
                  raw = paste(as.character(epsg), collapse = ", ")))
    }
    return(list(epsg = parsed, invalid = FALSE, raw = as.character(parsed)))
  }

  if ("EPSG" %in% names(metadata)) {
    raw <- metadata$EPSG
    parsed_all <- suppressWarnings(as.integer(raw))
    valid_idx <- which(!is.na(parsed_all))
    if (length(valid_idx)) {
      return(list(epsg = parsed_all[valid_idx[1]], invalid = FALSE,
                  raw = as.character(parsed_all[valid_idx[1]])))
    }
    raw_str <- paste(unique(stats::na.omit(as.character(raw))),
                     collapse = ", ")
    if (nzchar(raw_str)) {
      return(list(epsg = 4326L, invalid = TRUE, raw = raw_str))
    }
  }

  list(epsg = 4326L, invalid = FALSE, raw = "4326")
}


#' Build the helper's return list and stamp the idempotency attribute.
#' @keywords internal
#' @noRd
.geo_decision <- function(metadata, epsg, decision, message,
                          warning_flag = FALSE) {
  if (!(decision %in% .GEO_DECISIONS)) {
    stop(sprintf(".geo_decision: unknown decision '%s'", decision))
  }
  if (is.data.frame(metadata)) {
    attr(metadata, "geo_canonicalised") <- TRUE
  }
  list(
    metadata      = metadata,
    declared_epsg = as.integer(epsg),
    decision      = decision,
    message       = message,
    warning       = isTRUE(warning_flag)
  )
}


# =============================================================================
# COORDINATE DECIMAL REPAIR (country-confirmed)
# =============================================================================
# A lost or misplaced decimal separator turns a value such as 47.234561 into
# 47234561. That is a power-of-10 shift that keeps every digit, so when a
# coordinate is out of degree range, the true value is `garbled / 10^k` for some
# k. The repair generates the shifts that bring the value back in range, also
# with the sign flipped (see repair_coordinate_decimals). It accepts a result
# that lands inside the row's declared country, with a 5 km buffer. If no result
# lands in the country, or several do and the other rows of the same country
# cannot decide between them, the row is left unchanged for the submitter. The
# repair is deliberately conservative: it can only reduce what is corrected
# automatically.
#
# It runs as a phase_clean step, after the exact longitude wrap
# (normalise_longitude_batch) and before validate_geo and the plots, so repaired
# coordinates go through the normal checks. Only a geographic CRS is handled
# here. A projected CRS with correct coordinates is reprojected by
# canonicalise_geo_coords(); one with dropped decimals is restored by
# repair_projected_coordinate_decimals() below, after the submitter confirms.

#' Decimal-shift candidates for one out-of-range coordinate value.
#' Already-in-range values are returned unchanged (a single candidate), so an
#' axis that is already valid is held fixed while the out-of-range one varies.
#' @keywords internal
#' @noRd
.coord_decimal_candidates <- function(value, limit) {
  if (is.na(value)) return(numeric(0))
  if (abs(value) <= limit) return(value)
  out <- numeric(0)
  for (k in 1:12) {
    v <- value / (10^k)
    if (abs(v) <= limit) out <- c(out, v)
    if (abs(v) < 1e-9) break
  }
  out
}

#' Picks one of several in-country candidates, using the other rows of the same
#' country that have valid coordinates (the neighbours) as a tie-breaker.
#' Returns the row index in `cand`, or NA when the choice is ambiguous. A single
#' candidate is accepted as it is. With several, the one nearest to the centre
#' of the neighbours (mean latitude and longitude) is accepted only if the
#' second nearest is at least twice as far away; with no neighbours, none is
#' accepted.
#' @keywords internal
#' @noRd
.coord_resolve_candidate <- function(cand, neigh_lat, neigh_lon) {
  if (nrow(cand) == 1L) return(1L)
  if (length(neigh_lat) == 0L) return(NA_integer_)
  clat <- mean(neigh_lat); clon <- mean(neigh_lon)
  d <- sqrt((cand$lat - clat)^2 + (cand$lon - clon)^2)
  ord <- order(d)
  if (length(d) >= 2L && d[ord[2]] < 2 * d[ord[1]]) return(NA_integer_)
  ord[1]
}

#' Which candidate (lat, lon) pairs fall inside a country polygon?
#' @keywords internal
#' @noRd
.coord_points_in_country <- function(lat, lon, country_sf) {
  pts <- sf::st_as_sf(data.frame(lon = lon, lat = lat),
                      coords = c("lon", "lat"), crs = 4326)
  inside <- suppressMessages(sf::st_within(pts, country_sf, sparse = FALSE))
  rowSums(inside) > 0
}

#' Repair out-of-range coordinates on one sheet via country cross-reference.
#'
#' @param df         A sheet carrying lat/lon/country columns (e.g. Metadata).
#' @param epsg        Declared EPSG. Decimal repair runs only for geographic CRS.
#' @param identifier  Dataset id for the transformation log (NULL to skip).
#' @return list(df, n_repaired, n_ambiguous).
#' @noRd
repair_coordinate_decimals <- function(df, epsg, identifier = "unknown",
                                       lat_col = "Latitude",
                                       lon_col = "Longitude",
                                       cc_col  = "Country_code",
                                       buffer_m = 5000) {
  res <- list(df = df, n_repaired = 0L, n_ambiguous = 0L)
  if (!all(c(lat_col, lon_col, cc_col) %in% names(df))) return(res)
  is_longlat <- isTRUE(tryCatch(sf::st_is_longlat(sf::st_crs(epsg)),
                                error = function(e) FALSE))
  if (!is_longlat) return(res)

  lat <- suppressWarnings(as.numeric(as.character(df[[lat_col]])))
  lon <- suppressWarnings(as.numeric(as.character(df[[lon_col]])))
  cc  <- tryCatch(toupper(trimws(as.character(normalise_country_code(df[[cc_col]])))),
                  error = function(e) toupper(trimws(as.character(df[[cc_col]]))))

  out_rows <- which((!is.na(lat) & abs(lat) > 90) |
                    (!is.na(lon) & abs(lon) > 180))
  if (length(out_rows) == 0L) return(res)

  in_range <- !is.na(lat) & !is.na(lon) & abs(lat) <= 90 & abs(lon) <= 180

  for (i in out_rows) {
    cc_i <- cc[i]
    if (is.na(cc_i) || nchar(cc_i) != 2L) next
    poly <- tryCatch(get_country_sf_buffered(cc_i, buffer_m),
                     error = function(e) {
                       .note_check_error("geo_country_outline", identifier, e)
                       NULL
                     })
    if (is.null(poly)) next

    lat_c <- .coord_decimal_candidates(lat[i], 90)
    lon_c <- .coord_decimal_candidates(lon[i], 180)
    if (length(lat_c) == 0L || length(lon_c) == 0L) next

    # The candidates also include sign-flipped versions: a dropped minus sign is
    # as common a transcription error as a dropped decimal point (e.g., a
    # southern or western logger keyed without its hemisphere sign). This does
    # not loosen the decision. The country-polygon check below is still the only
    # gate, so a flipped candidate is accepted only when it lands inside the
    # submitter's own declared country, and an ambiguous case is still left
    # alone. The repair never invents a location. For example, 41234567 /
    # 70487222 with declared country AR becomes -41.235 / -70.487, which is in
    # Patagonia.
    lat_c <- unique(c(lat_c, -lat_c))
    lon_c <- unique(c(lon_c, -lon_c))

    grid   <- expand.grid(lat = lat_c, lon = lon_c)
    inside <- .coord_points_in_country(grid$lat, grid$lon, poly)
    cand   <- grid[inside, , drop = FALSE]
    if (nrow(cand) == 0L) next                          # no candidate lands in the country

    nb   <- setdiff(which(in_range & !is.na(cc) & cc == cc_i), i)
    pick <- .coord_resolve_candidate(cand, lat[nb], lon[nb])
    if (is.na(pick)) { res$n_ambiguous <- res$n_ambiguous + 1L; next }  # no clear choice among the candidates: counted as ambiguous

    new_lat <- cand$lat[pick]; new_lon <- cand$lon[pick]
    orig <- sprintf("(%s, %s)", format(lat[i], scientific = FALSE),
                                format(lon[i], scientific = FALSE))
    newv <- sprintf("(%.6f, %.6f)", new_lat, new_lon)

    df[[lat_col]][i] <- new_lat
    df[[lon_col]][i] <- new_lon
    lat[i] <- new_lat; lon[i] <- new_lon
    in_range[i] <- TRUE
    res$n_repaired <- res$n_repaired + 1L

    if (!is.null(identifier) && exists("record_transformation", mode = "function")) {
      record_transformation(
        identifier, stage = "repair_coordinates", kind = "coerce_value",
        sheet = NA_character_, column = sprintf("%s/%s", lat_col, lon_col),
        original = orig, canonical = newv, n_affected = 1L,
        sample = as.character(i),
        note = sprintf(paste0("Corrected the coordinate to a location inside the ",
                              "declared country (%s), by fixing the decimal place ",
                              "and/or a missing minus sign."), cc_i)
      )
    }
  }
  res$df <- df
  res
}

#' Repair coordinates across all datasets, on whichever sheet carries
#' Latitude/Longitude (same sheet-location order as validate_geo).
#' @noRd
repair_coordinate_decimals_batch <- function(norm_data,
                                             meta_sheet = "Metadata",
                                             lat_col = "Latitude",
                                             lon_col = "Longitude",
                                             cc_col  = "Country_code") {
  # When the submitter chose to review the data as submitted (option
  # mebr.geo_review_as_submitted), the coordinates stay as sent, so the report
  # shows the data as it is and flags the decimal error instead of repairing it.
  # The swap path does the same (.geo_defer_to_post_swap in validate_geo.R).
  if (isTRUE(getOption("mebr.geo_review_as_submitted", FALSE))) return(norm_data)
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    cands  <- names(sheets)
    target <- NULL
    for (s in c(setdiff(cands, meta_sheet), intersect(cands, meta_sheet))) {
      if (is.data.frame(sheets[[s]]) &&
          all(c(lat_col, lon_col) %in% names(sheets[[s]]))) { target <- s; break }
    }
    if (is.null(target)) next
    epsg <- .resolve_epsg(sheets[[target]], NULL)$epsg
    rr <- repair_coordinate_decimals(sheets[[target]], epsg, identifier = id,
                                     lat_col = lat_col, lon_col = lon_col, cc_col = cc_col)
    norm_data[[id]][[target]] <- rr$df
    if (rr$n_repaired > 0L || rr$n_ambiguous > 0L) {
      message(sprintf("  [%s] geo: %d coordinate(s) decimal-repaired%s",
                      id, rr$n_repaired,
                      if (rr$n_ambiguous > 0L)
                        sprintf("; %d left flagged (ambiguous)", rr$n_ambiguous) else ""))
    }
    }, error = function(e) {
      .note_check_error("repair_coordinate_decimals", id, e)
      warning(sprintf(
      "repair_coordinate_decimals [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}


# =============================================================================
# PROJECTED-COORDINATE DECIMAL RESTORATION (country-confirmed, per row)
# =============================================================================
# The counterpart of repair_coordinate_decimals() for a projected CRS. A
# submitter declares a projected CRS (e.g., EPSG:25832, in metres), but a
# decimal separator was dropped from the coordinate values (5282521,49 became
# 528252149), which makes them far too large to reproject. The loss differs per
# row: a value with two decimals loses two digits and one with none loses
# nothing, so a single divisor cannot fix the whole set. Each value is therefore
# restored on its own. For each easting and northing, the repair accepts the one
# power-of-10 shift that lands it in the plausible band for the declared
# country. That band is the country's bounding box in the declared CRS, widened
# by a margin. The recovered metres are reprojected to WGS84 only to show them
# on a map. A value with no shift or several shifts in the band is left
# unresolved for the submitter. Only the declared CRS is used (the repair does
# not guess between metres and degrees), and the app shows the result on a map
# for the submitter to confirm before it is accepted.

#' The unique power-of-10 shift of `value` that lands inside [lo, hi], or NA when
#' none or several do (ambiguous -> declined).
#' @keywords internal
#' @noRd
.proj_decimal_shift <- function(value, lo, hi) {
  if (!is.finite(value)) return(NA_real_)
  hits <- numeric(0)
  for (k in 0:10) {
    w <- value / (10^k)
    if (is.finite(w) && w >= lo && w <= hi) hits <- c(hits, w)
    if (abs(w) < 1e-9) break
  }
  if (length(hits) == 1L) hits[1] else NA_real_
}

#' Restore dropped decimals in projected easting and northing values. A restored
#' value must fall in the metric band of the declared country: its bounding box
#' in the declared EPSG, widened on each side by `margin` times its width or
#' height. `east` is LONGITUDE (X) and `north` is LATITUDE (Y). The restored
#' values stay in the declared projected CRS, in metres: SoilTemp accepts native
#' coordinate systems and packages them in their declared EPSG (validate_geo
#' reprojects only for its checks). The WGS84 pair is returned as well, only so
#' the app can show the sites on a web map and confirm they land in the country.
#' @return list(east, north [restored metres], lat, lon [WGS84, for display],
#'   resolved [logical]).
#' @keywords internal
#' @noRd
.restore_projected_decimals <- function(east, north, epsg, country_sf,
                                        margin = 0.2) {
  n <- length(east)
  out <- list(east = rep(NA_real_, n), north = rep(NA_real_, n),
              lat = rep(NA_real_, n), lon = rep(NA_real_, n),
              resolved = rep(FALSE, n))
  bb <- tryCatch(sf::st_bbox(sf::st_transform(country_sf, epsg)),
                 error = function(e) NULL)
  if (is.null(bb) || any(!is.finite(as.numeric(bb)))) return(out)
  ex <- as.numeric(bb["xmax"] - bb["xmin"]); ey <- as.numeric(bb["ymax"] - bb["ymin"])
  x_lo <- bb["xmin"] - margin * ex; x_hi <- bb["xmax"] + margin * ex
  y_lo <- bb["ymin"] - margin * ey; y_hi <- bb["ymax"] + margin * ey
  ne <- vapply(east,  .proj_decimal_shift, numeric(1), x_lo, x_hi)
  nn <- vapply(north, .proj_decimal_shift, numeric(1), y_lo, y_hi)
  ok <- is.finite(ne) & is.finite(nn)
  if (any(ok)) {
    out$east[ok] <- ne[ok]; out$north[ok] <- nn[ok]
    g <- tryCatch(sf::st_coordinates(sf::st_transform(sf::st_as_sf(
      data.frame(X = ne[ok], Y = nn[ok]), coords = c("X", "Y"), crs = epsg), 4326)),
      error = function(e) NULL)
    if (!is.null(g)) { out$lon[ok] <- g[, 1]; out$lat[ok] <- g[, 2] }
    out$resolved[ok] <- TRUE
  }
  out
}

#' Restores projected-coordinate decimals on one sheet. The recovered metres
#' stay in the declared projected CRS and the declared EPSG is kept. The country
#' band comes from the first valid two-letter Country_code on the sheet and is
#' used for all rows.
#' @return list(df, n_restored, n_unresolved).
#' @noRd
repair_projected_coordinate_decimals <- function(df, epsg, identifier = "unknown",
                                                 lat_col = "Latitude",
                                                 lon_col = "Longitude",
                                                 cc_col  = "Country_code",
                                                 epsg_col = "EPSG",
                                                 buffer_m = 5000) {
  res <- list(df = df, n_restored = 0L, n_unresolved = 0L)
  if (!all(c(lat_col, lon_col, cc_col) %in% names(df))) return(res)
  is_longlat <- isTRUE(tryCatch(sf::st_is_longlat(sf::st_crs(epsg)),
                                error = function(e) NA))
  if (!isFALSE(is_longlat)) return(res)          # projected CRS only
  north <- suppressWarnings(as.numeric(as.character(df[[lat_col]])))   # Y
  east  <- suppressWarnings(as.numeric(as.character(df[[lon_col]])))   # X
  cc <- tryCatch(toupper(trimws(as.character(normalise_country_code(df[[cc_col]])))),
                 error = function(e) toupper(trimws(as.character(df[[cc_col]]))))
  cc1 <- cc[which(!is.na(cc) & nchar(cc) == 2L)][1]
  if (is.na(cc1)) return(res)
  poly <- tryCatch(get_country_sf_buffered(cc1, buffer_m), error = function(e) {
    .note_check_error("geo_country_outline", identifier, e)
    NULL
  })
  if (is.null(poly)) return(res)

  orig_north <- north; orig_east <- east    # submitted values, for the record
  rec <- .restore_projected_decimals(east, north, epsg, poly)
  if (!any(rec$resolved)) { res$n_unresolved <- length(east); return(res) }

  # The recovered metres are written back (LATITUDE holds the northing,
  # LONGITUDE the easting) and the declared EPSG is kept. The coordinates stay
  # in the submitter's projected system, so there is no reprojection and no EPSG
  # change. Rows that could not be resolved keep their submitted values and stay
  # flagged.
  keep <- rec$resolved
  north[keep] <- rec$north[keep]; east[keep] <- rec$east[keep]
  df[[lat_col]] <- north
  df[[lon_col]] <- east
  res$n_restored   <- sum(rec$resolved)
  res$n_unresolved <- sum(!rec$resolved)
  res$df <- df

  if (!is.null(identifier) && exists("record_transformation", mode = "function")) {
    ex_i <- which(rec$resolved)[1]
    record_transformation(
      # This change has its own stage, not the automatic "repair_coordinates"
      # one. The restore only runs when the submitter has confirmed it in the
      # app, and the report's provenance section has to tell a confirmed change
      # from an unrequested one.
      identifier, stage = "restore_projected_decimals", kind = "coerce_value",
      sheet = NA_character_, column = sprintf("%s/%s", lat_col, lon_col),
      original  = sprintf("(%s, %s)", format(orig_north[ex_i], scientific = FALSE),
                                      format(orig_east[ex_i], scientific = FALSE)),
      canonical = sprintf("(%.2f, %.2f)", rec$north[ex_i], rec$east[ex_i]),
      n_affected = res$n_restored, sample = as.character(ex_i),
      note = sprintf(paste("Restored a dropped decimal separator in the projected",
                           "coordinates, per site, keeping the declared EPSG:%s. %d",
                           "site(s) placed inside %s%s."),
                     as.character(epsg), res$n_restored, cc1,
                     if (res$n_unresolved > 0L)
                       sprintf("; %d left flagged (could not be placed)", res$n_unresolved)
                     else ""))
  }
  res
}

#' Batch driver for the restoration of projected-coordinate decimals. Used only
#' in the app flow: it is off unless the submitter confirms (option
#' mebr.geo_apply_decimal_restore). Batch and command-line runs just flag the
#' mismatch (GEO_CRS_MISMATCH). It mirrors repair_coordinate_decimals_batch.
#' @noRd
repair_projected_coordinate_decimals_batch <- function(norm_data,
                                                       meta_sheet = "Metadata",
                                                       lat_col = "Latitude",
                                                       lon_col = "Longitude",
                                                       cc_col  = "Country_code") {
  if (isTRUE(getOption("mebr.geo_review_as_submitted", FALSE))) return(norm_data)
  for (id in names(norm_data)) {
    tryCatch({
      sheets <- norm_data[[id]]
      cands  <- names(sheets)
      target <- NULL
      for (s in c(setdiff(cands, meta_sheet), intersect(cands, meta_sheet))) {
        if (is.data.frame(sheets[[s]]) &&
            all(c(lat_col, lon_col) %in% names(sheets[[s]]))) { target <- s; break }
      }
      if (is.null(target)) next
      epsg <- .resolve_epsg(sheets[[target]], NULL)$epsg
      rr <- repair_projected_coordinate_decimals(sheets[[target]], epsg,
              identifier = id, lat_col = lat_col, lon_col = lon_col, cc_col = cc_col)
      norm_data[[id]][[target]] <- rr$df
      if (rr$n_restored > 0L)
        message(sprintf("  [%s] geo: restored decimals in %d projected coordinate(s)%s",
                        id, rr$n_restored,
                        if (rr$n_unresolved > 0L)
                          sprintf("; %d left flagged", rr$n_unresolved) else ""))
    }, error = function(e) {
      .note_check_error("repair_projected_coordinate_decimals", id, e)
      warning(sprintf(
      "repair_projected_coordinate_decimals [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}


# The Note of the "Standardised country codes" record, on the Transformations tab
# of the review workbook, in the PDF's table and in the transformations csv. The
# Adjusted finding GEO_COUNTRY_CODE_ADJUSTED is routed from this record
# (.route_geo_adjustments).
.COUNTRY_CODE_NOTE <- paste0("The template uses two-letter country codes, so we wrote ",
                             "the three-letter code as its two-letter code.")

#' Write a three-letter Country_code as its two-letter code in the data that is
#' packaged, for every dataset.
#'
#' The template uses two-letter codes (ISO 3166-1 alpha-2). The location checks
#' convert a three-letter code to two letters, but only on a working copy
#' (validate_geo, and the probes of the steps in this file). Without this step,
#' the package would hold "ARG" with no finding to say that the template does
#' not allow it. This step makes the same conversion on the cleaned data itself,
#' so the package, the checks and the app all hold "AR". It records the change
#' as an automatic correction (stage "validate_geo_cc", labelled "Standardised
#' country codes"). The review workbook's data sheets are written from the
#' sheets as submitted (norm_orig), so they keep the value as sent.
#'
#' Only a three-letter code that has a two-letter code is written. Everything
#' else in the column stays exactly as sent: this step does not touch a code the
#' template does not know, a blank, or a lowercase "ar". This is not a
#' coordinate answer, so it runs whatever the review-as-submitted setting is,
#' and a report and a package then say the same about the column.
#'
#' It looks at the Metadata sheet and at the sheet the location checks read (the
#' one with Latitude and Longitude). It finds the column the way the cleaning
#' steps do, through .is_country_code_name: any casing, "Country code" or
#' "COUNTRY_CODE*". The location checks still read the column `cc_col` by its
#' exact name, as before, so which files get a country match is unchanged.
#' @param norm_data Named list of datasets, each a named list of sheets.
#' @return `norm_data`, with the codes written.
#' @noRd
normalise_country_code_batch <- function(norm_data, meta_sheet = "Metadata",
                                          lat_col = "Latitude", lon_col = "Longitude") {
  for (id in names(norm_data)) {
    tryCatch({
      sheets <- norm_data[[id]]
      cands  <- names(sheets)
      # The Metadata sheet, and the sheet the location checks read (as
      # validate_geo and the steps above choose it).
      geo_sheet <- NULL
      for (s in c(setdiff(cands, meta_sheet), intersect(cands, meta_sheet))) {
        if (is.data.frame(sheets[[s]]) &&
            all(c(lat_col, lon_col) %in% names(sheets[[s]]))) { geo_sheet <- s; break }
      }
      targets <- unique(c(cands[grepl("^metadata$", cands, ignore.case = TRUE)], geo_sheet))
      for (s in targets) {
        df <- sheets[[s]]
        if (!is.data.frame(df) || !nrow(df)) next
        for (col in names(df)[vapply(names(df), function(nm) isTRUE(.is_country_code_name(nm)),
                                     logical(1))]) {
          x <- df[[col]]
          if (!is.character(x)) next
          sent <- toupper(trimws(x))
          to2  <- normalise_country_code(x)
          # normalise_country_code() also trims and upper-cases every value; only
          # the three-letter codes that have a two-letter code are written.
          hit <- which(!is.na(sent) & nchar(sent) == 3L & !is.na(to2) & nchar(to2) == 2L)
          if (!length(hit)) next
          for (code in unique(sent[hit])) {
            rows <- hit[sent[hit] == code]
            x[rows] <- to2[rows]
            if (exists("record_transformation", mode = "function")) {
              mask <- seq_along(x) %in% rows
              record_transformation(id, stage = "validate_geo_cc", kind = "canonicalise",
                sheet = s, column = col, n_affected = length(rows),
                original = code, canonical = to2[rows[1]],
                sample = .summarise_sample(mask),
                note = .COUNTRY_CODE_NOTE)
            }
            message(sprintf("  [%s] geo: country code %s written as %s (%d row%s)",
                            id, code, to2[rows[1]], length(rows),
                            if (length(rows) == 1L) "" else "s"))
          }
          df[[col]] <- x
        }
        norm_data[[id]][[s]] <- df
        sheets[[s]] <- df
      }
    }, error = function(e) {
      .note_check_error("normalise_country_code", id, e)
      warning(sprintf(
      "normalise_country_code [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}


#' Wrap an out-of-range longitude into [-180, 180] across all datasets.
#'
#' Longitude repeats every 360 degrees, so a value beyond +/-180 that is a
#' single wrap (e.g., -212.7 is 147.3) names the same meridian, and the
#' conversion is exact. Whether the submitter meant a wrap, rather than a typo
#' that landed out of range, cannot be told from the value. So the wrap is
#' applied only when the wrapped point falls inside the declared country, using
#' the same country check as the decimal repair, here with a 25 km buffer. With
#' no country, an invalid country, or a point outside it, the value is left
#' unchanged for validate_geo to flag. Only rows with |lat| <= 90 and |lon| <=
#' 540 are considered, so projected metres and swapped columns are handled by
#' their own steps. It runs before the decimal repair
#' (repair_coordinate_decimals_batch), which then only sees what the wrap left
#' out of range, and before validate_geo.
#' @noRd
normalise_longitude_batch <- function(norm_data, meta_sheet = "Metadata",
                                      lat_col = "Latitude", lon_col = "Longitude",
                                      cc_col = "Country_code", buffer_m = 25000) {
  # See repair_coordinate_decimals_batch: skip the normalisation when the
  # submitter asked to review their data as submitted, so the out-of-range
  # longitude is shown and flagged rather than wrapped.
  if (isTRUE(getOption("mebr.geo_review_as_submitted", FALSE))) return(norm_data)
  for (id in names(norm_data)) {
    tryCatch({
      sheets <- norm_data[[id]]
      cands  <- names(sheets)
      target <- NULL
      for (s in c(setdiff(cands, meta_sheet), intersect(cands, meta_sheet))) {
        if (is.data.frame(sheets[[s]]) &&
            all(c(lat_col, lon_col) %in% names(sheets[[s]]))) { target <- s; break }
      }
      if (is.null(target)) next
      df  <- sheets[[target]]
      if (!(cc_col %in% names(df))) next   # no country column -> cannot confirm
      lat <- suppressWarnings(as.numeric(as.character(df[[lat_col]])))
      lon <- suppressWarnings(as.numeric(as.character(df[[lon_col]])))
      cc  <- tryCatch(toupper(trimws(as.character(normalise_country_code(df[[cc_col]])))),
                      error = function(e) toupper(trimws(as.character(df[[cc_col]]))))
      cand_rows <- which(is.finite(lat) & is.finite(lon) &
                         abs(lat) <= 90 & abs(lon) > 180 & abs(lon) <= 540)
      if (!length(cand_rows)) next
      origs <- numeric(0); news <- numeric(0)
      for (i in cand_rows) {
        cc_i <- cc[i]
        if (is.na(cc_i) || nchar(cc_i) != 2L) next        # no / invalid country
        poly <- tryCatch(get_country_sf_buffered(cc_i, buffer_m),
                         error = function(e) {
                           .note_check_error("geo_country_outline", id, e)
                           NULL
                         })
        if (is.null(poly)) next
        new_lon <- ((lon[i] + 180) %% 360) - 180
        if (!isTRUE(.coord_points_in_country(lat[i], new_lon, poly)[1])) next  # the point with the new longitude must be inside the country
        if (is.numeric(df[[lon_col]])) df[[lon_col]][i] <- new_lon
        else df[[lon_col]][i] <- as.character(round(new_lon, 6))
        origs <- c(origs, lon[i]); news <- c(news, new_lon)
      }
      if (!length(news)) next
      norm_data[[id]][[target]] <- df
      if (exists("record_transformation", mode = "function")) {
        smp <- function(x) paste(utils::head(round(x, 4), 3), collapse = "; ")
        record_transformation(id, stage = "normalise_longitude", kind = "coerce_value",
          sheet = target, column = lon_col, n_affected = length(news),
          original = smp(origs), canonical = smp(news),
          note = paste("Longitude outside +/-180 wrapped to the standard range",
                       "(same location, confirmed inside your declared country)."))
      }
      message(sprintf("  [%s] geo: %d longitude(s) normalised (country-confirmed)",
                      id, length(news)))
    }, error = function(e) {
      .note_check_error("normalise_longitude", id, e)
      warning(sprintf(
      "normalise_longitude [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}


#' Swap the Latitude and Longitude columns across all datasets, after the
#' submitter has confirmed the swap in the app ("build with the swapped
#' coordinates").
#'
#' The caller invokes this only after that confirmation. The whole columns of a
#' sheet are then swapped only when the validator's own swap detector,
#' check_latlon_swap(), flags a swap for that dataset. That covers both of its
#' signals, which validate_geo.R calls swap Case A and Case B (these are not the
#' CRS cases in the header of this file). Case A is a latitude outside +/-90
#' that swapping brings into range. Case B is in-range coordinates that fall
#' inside the declared country only when the columns are swapped. Using the
#' detector, rather than swapping whenever the option is set, means a stale or
#' wrong option cannot corrupt coordinates that do not look swapped.
#'
#' It runs in phase_clean, before validation, so the swapped coordinates go
#' through the checks, the assembled BEXIS archive and the transformations log,
#' and validate_geo no longer flags the swap. The sheet is chosen in the same
#' order as in validate_geo and repair_coordinate_decimals_batch.
#' @noRd
apply_geo_swap_batch <- function(norm_data, meta_sheet = "Metadata",
                                 lat_col = "Latitude", lon_col = "Longitude",
                                 cc_col  = "Country_code") {
  for (id in names(norm_data)) {
    tryCatch({
      sheets <- norm_data[[id]]
      cands  <- names(sheets)
      target <- NULL
      for (s in c(setdiff(cands, meta_sheet), intersect(cands, meta_sheet))) {
        if (is.data.frame(sheets[[s]]) &&
            all(c(lat_col, lon_col) %in% names(sheets[[s]]))) { target <- s; break }
      }
      if (is.null(target)) next
      df  <- sheets[[target]]
      # The swap is detected on a copy with numeric coordinates and two-letter
      # country codes, as validate_geo does. Instruction rows leave the raw
      # columns as text, and the country-polygon test only works with two-letter
      # codes. The swap itself is applied to the raw columns, so their storage
      # type is kept.
      probe <- df
      probe[[lat_col]] <- suppressWarnings(as.numeric(as.character(df[[lat_col]])))
      probe[[lon_col]] <- suppressWarnings(as.numeric(as.character(df[[lon_col]])))
      if (cc_col %in% names(probe)) {
        probe[[cc_col]] <- tryCatch(normalise_country_code(probe[[cc_col]]),
                                    error = function(e) probe[[cc_col]])
      }
      swap <- tryCatch(check_latlon_swap(probe, lat_col, lon_col, cc_col),
                       error = function(e) list(status = "skip"))
      if (!isTRUE(swap$status == "flag")) next
      n_ok <- sum(is.finite(probe[[lat_col]]) & is.finite(probe[[lon_col]]))
      tmp <- df[[lat_col]]; df[[lat_col]] <- df[[lon_col]]; df[[lon_col]] <- tmp
      norm_data[[id]][[target]] <- df
      if (exists("record_transformation", mode = "function")) {
        record_transformation(id, stage = "apply_geo_swap", kind = "swap_columns",
          sheet = target, column = sprintf("%s/%s", lat_col, lon_col),
          n_affected = n_ok,
          note = "Submitter confirmed: Latitude and Longitude columns swapped.")
      }
      message(sprintf(
        "  [%s] geo: Latitude/Longitude columns swapped (submitter confirmed)", id))
    }, error = function(e) {
      .note_check_error("apply_geo_swap", id, e)
      warning(sprintf(
      "apply_geo_swap [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}


#' Set the declared EPSG to 4326 after the submitter confirmed that the
#' coordinates are already WGS84.
#'
#' This is off by default. The app sets mebr.geo_apply_crs4326 when the
#' submitter confirms the GEO_CRS_MISMATCH case "may already be WGS84" (a
#' projected EPSG is declared, but the values are already in the range of
#' degrees). The coordinates are not changed, because they are already degrees.
#' Only the declared code is corrected, so validate_geo stops flagging the
#' mismatch and no reprojection happens. It runs after the swap step and before
#' validate_geo. It records the EPSG before and after, so that
#' .route_geo_adjustments can report it as the Adjusted finding
#' GEO_CRS_ADJUSTED.
#' @noRd
apply_crs_wgs84_batch <- function(norm_data, meta_sheet = "Metadata",
                                  epsg_col = "EPSG") {
  for (id in names(norm_data)) {
    tryCatch({
      sheets <- norm_data[[id]]
      cands  <- names(sheets)
      # EPSG lives in the metadata sheet (extract_epsg checks it first), so look
      # there first, then any other sheet carrying an inline EPSG column.
      target <- NULL
      for (s in c(intersect(cands, meta_sheet), setdiff(cands, meta_sheet))) {
        if (is.data.frame(sheets[[s]]) && epsg_col %in% names(sheets[[s]])) {
          target <- s; break
        }
      }
      if (is.null(target)) next
      df  <- sheets[[target]]
      cur <- suppressWarnings(as.integer(as.character(df[[epsg_col]])))
      have <- which(!is.na(cur))
      old  <- if (length(have)) cur[have[1]] else NA_integer_
      if (is.na(old) || old == 4326L) next   # nothing to correct
      df[[epsg_col]][have] <- 4326L
      norm_data[[id]][[target]] <- df
      if (exists("record_transformation", mode = "function")) {
        record_transformation(id, stage = "apply_crs_wgs84", kind = "coerce_value",
          sheet = target, column = epsg_col,
          original = as.character(old), canonical = "4326",
          n_affected = length(have),
          note = "Submitter confirmed: coordinates are WGS84; EPSG set to 4326.")
      }
      message(sprintf(
        "  [%s] geo: EPSG %s -> 4326 (submitter confirmed WGS84)", id, old))
    }, error = function(e) {
      .note_check_error("apply_crs_wgs84", id, e)
      warning(sprintf(
      "apply_crs_wgs84 [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}
