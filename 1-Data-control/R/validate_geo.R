# =============================================================================
# validate_geo.R
# Geolocation plausibility checks for loaded data.
# Validates coordinates against declared CRS, country, and spatial consistency.
#
# Designed to slot in after ingest.R.
#
# Expects the uniform nested list structure produced by normalise_structure():
#   all_data[["identifier"]][["sheet"]] -> data.frame
#
# Coordinate columns: Latitude, Longitude (consistent across files)
# Country_code column: ISO 3166-1 alpha-2, checked per row (not per dataset)
# EPSG column: integer CRS code (dataset-level)
# =============================================================================

# ---- dependencies -----------------------------------------------------------
# sf, rnaturalearth, rnaturalearthdata are declared in DESCRIPTION Imports.
# rnaturalearthhires (higher-res borders) is an optional Suggests, guarded at
# its call site below.

# sf functions are called with sf:: prefix throughout; no library() needed.

# For a declared CRS in degrees, GEO_CRS_MISMATCH is Critical (which blocks the
# verdict) when a coordinate is larger than this value, far beyond what a typo
# or unit slip would give. A coordinate outside the range of degrees (90 for
# latitude, 180 for longitude) but not larger than this value is Major, because
# correcting the EPSG may still fix it.
.GEO_IMPOSSIBLE_THRESHOLD <- 1000

# ---- polygon resolution ----------------------------------------------------
#' Session-level cache for world polygons and resolution choice.
#' @noRd
.geo_env <- new.env(parent = emptyenv())

#' Drop every cached polygon, scale choice, and alpha-3-to-alpha-2 map
#' held in `.geo_env`. Exposed so a Shiny server can clear the cache on
#' session teardown, or a test can force a fresh load. Cached entries
#' populate lazily on first use, so clearing only costs the next call.
#' @export
clear_geo_cache <- function() {
  rm(list = ls(envir = .geo_env), envir = .geo_env)
  invisible(NULL)
}

#' Determine best available Natural Earth scale.
#'
#' Scale 10 (1:10M, from rnaturalearthhires) gives accurate borders and avoids
#' false flags on tortuous boundaries (e.g. CZ/PL Broumov panhandle).
#' Scale 50 (1:50M, from rnaturalearthdata) is the fallback - usable but
#' can deviate several km on complex borders.
#'
#' The result is cached; the warning is emitted once per session.
#' @noRd
.get_ne_scale <- function() {
  if (!is.null(.geo_env$ne_scale)) return(.geo_env$ne_scale)

  if (requireNamespace("rnaturalearthhires", quietly = TRUE)) {
    .geo_env$ne_scale <- 10
  } else {
    warning(
      "rnaturalearthhires not installed - falling back to scale-50 ",
      "(1:50M) country polygons.\n",
      "  This may cause false flags near complex borders ",
      "(e.g. CZ/PL Broumov panhandle).\n",
      "  For accurate validation, install the high-res package:\n",
      "    install.packages(\"rnaturalearthhires\", ",
      "repos = \"https://ropensci.r-universe.dev\")",
      call. = FALSE
    )
    .geo_env$ne_scale <- 50
  }
  .geo_env$ne_scale
}


# ---- Country polygon lookup (cached) ----------------------------------------

#' Look up a country polygon by ISO 3166-1 alpha-2 code.
#'
#' rnaturalearth has broken iso_a2 values ("-99") for some countries
#' (Norway, France, Kosovo, etc.). Falls back to the iso_a2_eh
#' (estimated/harmonized) field which has correct values.
#'
#' An outline that is invalid on the sphere is repaired once and cached (see
#' `.geo_outline_on_sphere`), so every containment test against one country, the
#' coordinate repairs and the buffered outlines all start from the repaired one.
#' The lookup of the detected country in check_country_match() reads Natural
#' Earth's unrepaired outlines instead, with s2 switched off.
#'
#' @param country_code  ISO 3166-1 alpha-2 code (e.g. "SE", "NO").
#' @return An sf object with the country polygon, or NULL if not found.
#' @noRd
get_country_sf <- function(country_code) {
  # The code is upper-cased and trimmed because rnaturalearth's iso_a2 column
  # holds upper-case two-letter codes (e.g., "BE", "FR"). Submitters sometimes
  # write a lower-case code ("be") or leave stray spaces. Without this, the ==
  # lookup would fail, get_country_sf() would return NULL, and the country check
  # (GEO_COUNTRY_MISMATCH) would skip those rows without any finding, so the
  # typo would go unnoticed. The callers also upper-case the code, so this is a
  # second safeguard.
  country_code <- toupper(trimws(as.character(country_code)))
  if (length(country_code) != 1L || is.na(country_code)) return(NULL)
  if (is.null(.geo_env$outline_cache)) .geo_env$outline_cache <- list()
  hit <- .geo_env$outline_cache[[country_code]]
  if (!is.null(hit)) return(hit)
  match <- .get_country_sf_raw(country_code)
  if (is.null(match)) return(NULL)
  match <- .geo_outline_on_sphere(match)
  .geo_env$outline_cache[[country_code]] <- match
  match
}

# Natural Earth's outline for one country, as Natural Earth has it.
#' @noRd
.get_country_sf_raw <- function(country_code) {
  if (is.null(.geo_env$world)) {
    .geo_env$world <- rnaturalearth::ne_countries(
      scale = .get_ne_scale(), returnclass = "sf"
    )
  }
  w <- .geo_env$world

  match <- w[w$iso_a2 == country_code, ]
  if (nrow(match) == 0) match <- w[w$iso_a2_eh == country_code, ]
  
  # Natural Earth splits some disputed or sub-sovereign territories into
  # separate features with iso_a2 = "-99". ISO 3166 still assigns them to the
  # parent country, so they are added to that country's features here. They are
  # found by Natural Earth's `name` field, so if Natural Earth renames one, the
  # lookup silently misses it. That is safe, but that part of the country is
  # then left out.
  ne_fragments <- list(
    SO = "Somaliland",           # Unrecognised state, ISO part of Somalia
    CY = "Northern Cyprus",      # ISO covers whole island
    MA = "Western Sahara",       # Disputed, ISO practice assigns to Morocco
    RS = "Kosovo"                # XK is user-assigned, not in ISO 3166-1
  )
  
  extra_name <- ne_fragments[[country_code]]
  if (!is.null(extra_name)) {
    extra <- w[w$name == extra_name, ]
    if (nrow(extra) > 0) match <- rbind(match, extra)
  }
  
  if (nrow(match) == 0) return(NULL)
  match
}

# The sphere engine (s2, which sf uses for coordinates in degrees) rejects some
# outlines, and every containment test against such an outline then stops with
# an error. Natural Earth's outline for Egypt is one of them, because it
# contains a duplicate vertex. It is the only one among Natural Earth's 258
# outlines at scale 10. Such an outline is repaired once here, with s2 switched
# on, so the containment tests use the same repair. A valid outline is returned
# unchanged. This does not fix the buffered outlines of Russia, Antarctica and
# Fiji: st_make_valid() there either leaves them invalid or, when told to split
# the crossing edges, puts Fijian land at the antimeridian outside Fiji. Their
# fix is in get_country_sf_buffered().
#' @noRd
.geo_outline_on_sphere <- function(g) {
  prev <- sf::sf_use_s2()
  on.exit(suppressMessages(sf::sf_use_s2(prev)), add = TRUE)
  suppressMessages(sf::sf_use_s2(TRUE))
  ok <- tryCatch(isTRUE(all(sf::st_is_valid(g))), error = function(e) FALSE)
  if (ok) return(g)
  suppressMessages(sf::st_make_valid(g))
}

# The extent of EPSG:6933, the equal-area projection the buffered outlines are
# drawn in: x reaches +/-17,367,530 m at the antimeridian and y +/-7,342,230 m
# at the poles. Worked out from the projection itself, by projecting (180, 0)
# and (0, 90), rather than written in. Cached like the outlines.
#' @noRd
.geo_6933_extent <- function() {
  if (!is.null(.geo_env$extent_6933)) return(.geo_env$extent_6933)
  xy <- sf::st_coordinates(sf::st_transform(
    sf::st_sfc(sf::st_point(c(180, 0)), sf::st_point(c(0, 90)), crs = 4326), 6933))
  x <- abs(unname(xy[1L, "X"])); y <- abs(unname(xy[2L, "Y"]))
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = -x, ymin = -y, xmax = x, ymax = y),
                                   crs = sf::st_crs(6933)))
  .geo_env$extent_6933 <- box
  box
}

# Does a buffer drawn in EPSG:6933 stay inside that projection's extent?
#' @noRd
.geo_inside_6933 <- function(buf) {
  bb <- sf::st_bbox(buf); eb <- sf::st_bbox(.geo_6933_extent())
  isTRUE(bb[["xmin"]] >= eb[["xmin"]] && bb[["xmax"]] <= eb[["xmax"]] &&
         bb[["ymin"]] >= eb[["ymin"]] && bb[["ymax"]] <= eb[["ymax"]])
}

# A buffer drawn in EPSG:6933 around an outline that reaches the edge of the
# projection (Russia and Fiji at the antimeridian, Antarctica there and at the
# South Pole) grows past that edge. Coordinates beyond the edge have no place in
# degrees: turned back, they wrap around, the outline crosses itself, and the
# sphere engine rejects it. So the buffer is cut at the edge before it is turned
# back. This also drops the part of the margin that would continue across the
# antimeridian. For example, at 25 km the buffers of the United States and
# Tuvalu also reach the edge and are cut, so sea within 25 km of their land on
# the other side of the line is no longer inside. A buffer that stays inside the
# edge, which is every other country's at both distances used, is returned
# unchanged.
#' @noRd
.geo_clip_to_6933 <- function(buf) {
  if (.geo_inside_6933(buf)) return(buf)
  buf <- suppressWarnings(suppressMessages(
    sf::st_intersection(buf, .geo_6933_extent())))
  if (any(sf::st_geometry_type(buf) == "GEOMETRYCOLLECTION"))
    buf <- sf::st_collection_extract(buf, "POLYGON")
  buf
}

# Turned back into degrees, the cut edge lands at +/-179.99999999999997 instead
# of +/-180, which leaves a sliver along the antimeridian itself. This puts
# every longitude within 1e-9 degrees of the line back on it, which prevents
# land written at exactly 180 or -180 from falling outside the margin. Only
# outlines that were cut are passed through here. A site at exactly 180 lies on
# the outline's edge, where the result of the sphere engine still depends on
# rounding. For example, a site on Fiji's Taveuni written as -180 instead of 180
# stays outside, as it does with Natural Earth's own outline.
#' @noRd
.geo_snap_antimeridian <- function(g) {
  snap <- function(m) {
    x <- m[, 1]
    e <- abs(abs(x) - 180) < 1e-9 & abs(x) != 180
    if (any(e)) m[e, 1] <- sign(x[e]) * 180
    m
  }
  geom <- sf::st_geometry(g)
  parts <- lapply(geom, function(s) {
    out <- rapply(unclass(s), snap, classes = "matrix", how = "replace")
    attributes(out) <- attributes(s)
    out
  })
  sf::st_geometry(g) <- sf::st_sfc(parts, crs = sf::st_crs(geom))
  g
}


#' Buffered country polygon (cached per country + buffer distance).
#'
#' Returns the country polygon expanded by `dist_m` metres, projected back to
#' EPSG:4326. The buffer absorbs coastal and border edge cases; elsewhere the
#' default is about 5 km. Transforming a multi-polygon to EPSG:6933 and back is
#' expensive, so the result is cached in `.geo_env` per country code and
#' distance. With about 75 datasets and the re-check after a lat/lon swap, this
#' saves dozens of repeated transform and buffer runs per batch.
#'
#' @param country_code  ISO 3166-1 alpha-2 code (e.g. "SE").
#' @param dist_m        Buffer distance in metres (default 5000).
#' @return An sf object in EPSG:4326, or NULL if the country isn't found.
#' @noRd
get_country_sf_buffered <- function(country_code, dist_m = 5000) {
  if (is.null(.geo_env$buf_cache)) .geo_env$buf_cache <- list()
  key <- paste0(country_code, "_", dist_m)
  if (!is.null(.geo_env$buf_cache[[key]])) return(.geo_env$buf_cache[[key]])

  country_sf <- get_country_sf(country_code)
  if (is.null(country_sf)) return(NULL)

  # The buffer is drawn in an equal-area projection (EPSG:6933), which avoids
  # Web Mercator's distortion at high latitudes (e.g., Norway, Finland, Russia).
  # A buffer that grows past the edge of that projection is cut there before it
  # is turned back (.geo_clip_to_6933), and the cut edge is put back on the
  # antimeridian (.geo_snap_antimeridian).
  buf <- sf::st_buffer(sf::st_transform(country_sf, 6933), dist = dist_m)
  cut <- !.geo_inside_6933(buf)
  if (cut) buf <- .geo_clip_to_6933(buf)
  buf <- sf::st_transform(buf, 4326)
  if (cut) buf <- .geo_snap_antimeridian(buf)
  .geo_env$buf_cache[[key]] <- buf
  buf
}


#' Normalise country codes to ISO 3166-1 alpha-2.
#'
#' Converts alpha-3 codes (e.g. "ARG") to alpha-2 ("AR") using
#' rnaturalearth's world dataset. Already-valid alpha-2 codes pass through.
#' Unrecognised codes are left as-is (downstream checks will flag them).
#'
#' @param cc_vec  Character vector of country codes.
#' @return Character vector with alpha-3 codes replaced by alpha-2.
#' @noRd
normalise_country_code <- function(cc_vec) {
  if (is.null(.geo_env$a3_to_a2)) {
    w <- if (!is.null(.geo_env$world)) .geo_env$world
    else rnaturalearth::ne_countries(scale = .get_ne_scale(), returnclass = "sf")
    if (is.null(.geo_env$world)) .geo_env$world <- w
    
    # Build the lookup from alpha-3 to alpha-2 codes. Where Natural Earth has
    # "-99", the iso_a2_eh and iso_a3_eh values are used instead.
    a2 <- ifelse(w$iso_a2 == "-99", w$iso_a2_eh, w$iso_a2)
    a3 <- ifelse(w$iso_a3 == "-99", w$iso_a3_eh, w$iso_a3)
    lut <- setNames(a2, a3)
    lut <- lut[!is.na(names(lut)) & !is.na(lut)]
    .geo_env$a3_to_a2 <- lut
  }
  
  cc <- trimws(toupper(as.character(cc_vec)))
  is_a3 <- nchar(cc) == 3 & !is.na(cc)
  mapped <- .geo_env$a3_to_a2[cc[is_a3]]
  cc[is_a3] <- ifelse(is.na(mapped), cc[is_a3], mapped)
  cc
}


#' The three-letter country codes the cleaning step wrote as two-letter codes in
#' one dataset, from the transformation log (stage "validate_geo_cc"): a named
#' character vector, c(ARG = "AR"). Empty when the dataset has none, or no
#' identifier is given (a direct call on raw data, which converts on its own
#' working copy).
#' @param identifier Dataset identifier, or NULL.
#' @noRd
.geo_logged_cc_mapping <- function(identifier) {
  if (is.null(identifier) || length(identifier) != 1L || is.na(identifier) ||
      !exists("get_transformations", mode = "function")) return(character(0))
  tx <- tryCatch(get_transformations(identifier), error = function(e) NULL)
  if (!is.data.frame(tx) || !nrow(tx)) return(character(0))
  tx <- tx[tx$stage %in% "validate_geo_cc" & !is.na(tx$original) & !is.na(tx$canonical),
           , drop = FALSE]
  if (!nrow(tx)) return(character(0))
  m <- setNames(as.character(tx$canonical), as.character(tx$original))
  m[!duplicated(names(m))]
}


# ---- the meta_id beside a row
# -------------------------------------------------
# A row number alone is vague, so the location findings that list rows also give
# the meta_id the submitter wrote on each row, e.g., "row 5 (meta_id 12)", using
# the template's own name for the column. The location checks read the cleaned
# sheet, but the meta_ids are read from the submitted copy of the same sheet
# (norm_orig), where no cleaning step has renumbered them. They are kept on the
# result as the attribute "meta_ids", one per row of the sheet the checks read.
# The PDF's location section and the review workbook's Summary use this
# attribute.

# The template's own name for the column.
.META_ID_LABEL <- "meta_id"

#' Put the meta_id of each row of the sheet the location checks read on the
#' result, as the attribute "meta_ids". Nothing is added where the submitted
#' sheet cannot be matched to the checked one (another row count) or has no
#' meta_id column.
#' @param geo_results Named list of validate_geo() results.
#' @param norm_orig   Submitted copies of the sheets, per dataset.
#' @param norm        The cleaned data (a normalised_data object or its $data).
#' @noRd
.geo_attach_meta_ids <- function(geo_results, norm_orig, norm) {
  nd <- if (inherits(norm, "normalised_data") || (is.list(norm) && !is.null(norm$data)))
    norm$data else norm
  for (id in names(geo_results)) {
    res <- geo_results[[id]]
    if (!is.list(res) || !is.null(res$error)) next
    ds <- attr(res, "data_sheet")
    if (is.null(ds) || is.na(ds)) next
    sent  <- tryCatch(norm_orig[[id]][[ds]], error = function(e) NULL)
    clean <- tryCatch(nd[[id]][[ds]], error = function(e) NULL)
    if (!is.data.frame(sent) || !is.data.frame(clean) || nrow(sent) != nrow(clean)) next
    k <- find_col(sent, "META_ID")
    if (is.na(k)) next
    attr(res, "meta_ids") <- trimws(as.character(sent[[k]]))
    geo_results[[id]] <- res
  }
  geo_results
}

#' The columns of the location checks as the submitted sheet writes them.
#' validate_geo() reads the columns by the names it was given and keeps them as
#' the "loc_cols" attribute of its result; this respells each in the spelling of
#' the sheet as submitted (norm_orig), matched the way the schema compares names
#' (case, spaces and punctuation set aside), so a finding names the column the
#' submitter will look for. A name the submitted sheet does not have stays as it
#' was.
#' @param geo_results Named list of validate_geo() results.
#' @param norm_orig   Submitted copies of the sheets, per dataset.
#' @noRd
.geo_attach_columns <- function(geo_results, norm_orig) {
  for (id in names(geo_results)) {
    res <- geo_results[[id]]
    if (!is.list(res) || !is.null(res$error)) next
    lc <- attr(res, "loc_cols")
    ds <- attr(res, "data_sheet")
    if (is.null(lc) || is.null(ds) || is.na(ds)) next
    sent <- tryCatch(norm_orig[[id]][[ds]], error = function(e) NULL)
    if (!is.data.frame(sent)) next
    nm <- names(sent)
    lc[] <- vapply(seq_along(lc), function(i) {
      if (is.na(lc[[i]])) return(NA_character_)
      hit <- match(normalise_colname(lc[[i]]), normalise_colname(nm))
      if (is.na(hit)) lc[[i]] else nm[hit]
    }, character(1))
    attr(res, "loc_cols") <- lc
    geo_results[[id]] <- res
  }
  geo_results
}

#' "5 (meta_id 12)" for each of `rows` (rows of the sheet the checks read),
#' where `meta_ids` gives that row's meta_id; the plain number where it does
#' not (no meta_ids, or that row's cell is blank). `shown` is the number to
#' print when it is not the row itself (the review workbook's tab row, one
#' more than the data row).
#' @noRd
.row_with_meta_id <- function(rows, meta_ids = NULL, shown = rows) {
  out <- as.character(shown)
  if (is.null(meta_ids) || !length(rows)) return(out)
  m <- meta_ids[suppressWarnings(as.integer(rows))]
  ok <- !is.na(m) & nzchar(m)
  out[ok] <- sprintf("%s (%s %s)", out[ok], .META_ID_LABEL, m[ok])
  out
}


# ---- 1. Basic range check ---------------------------------------------------
#' Check whether Latitude and Longitude values fall within valid global ranges.
#'
#' @param df        Data frame with Latitude and Longitude columns.
#' @param lat_col   Name of the latitude column  (default "Latitude").
#' @param lon_col   Name of the longitude column (default "Longitude").
#' @return A list with status, counts, and row indices of out-of-range values.
#' @noRd
check_range_geo <- function(df, lat_col = "Latitude", lon_col = "Longitude") {
  
  lat <- df[[lat_col]]
  lon <- df[[lon_col]]
  
  issues <- list()
  
  # --- missing values --------------------------------------------------------
  na_lat <- which(is.na(lat))
  na_lon <- which(is.na(lon))
  if (length(na_lat) || length(na_lon)) {
    issues$missing <- list(
      lat_na_rows = na_lat,
      lon_na_rows = na_lon,
      message     = sprintf("%d missing lat, %d missing lon",
                            length(na_lat), length(na_lon))
    )
  }
  
  # --- out of range ----------------------------------------------------------
  bad_lat <- which(lat < -90  | lat > 90)
  bad_lon <- which(lon < -180 | lon > 180)
  if (length(bad_lat) || length(bad_lon)) {
    issues$out_of_range <- list(
      lat_rows = bad_lat,
      lon_rows = bad_lon,
      message  = sprintf("%d lat outside [-90,90], %d lon outside [-180,180]",
                         length(bad_lat), length(bad_lon))
    )
  }
  
  # --- zero-zero coordinates (common placeholder / error) --------------------
  zero_zero <- which(lat == 0 & lon == 0)
  if (length(zero_zero)) {
    issues$zero_zero <- list(
      rows    = zero_zero,
      message = sprintf("%d rows with (0, 0) - likely placeholder",
                        length(zero_zero))
    )
  }
  
  status <- if (length(issues) == 0) "pass" else "flag"
  list(check = "range", status = status, issues = issues)
}


# ---- 2. CRS plausibility ----------------------------------------------------
#' Check whether coordinate values are consistent with the declared EPSG code.
#'
#' @param df          Data frame with coordinate columns.
#' @param epsg        Declared EPSG code (integer).
#' @param lat_col     Name of the latitude / y column.
#' @param lon_col     Name of the longitude / x column.
#' @return A list with status, diagnosis, and a suggested fix.
#' @noRd
check_crs_plausibility <- function(df, epsg,
                                   lat_col = "Latitude",
                                   lon_col = "Longitude") {
  
  lat <- df[[lat_col]]
  lon <- df[[lon_col]]
  
  ok   <- !is.na(lat) & !is.na(lon)
  lat  <- lat[ok]
  lon  <- lon[ok]
  
  if (length(lat) == 0) {
    return(list(check = "crs_plausibility", status = "skip",
                message = "No non-NA coordinates to check."))
  }
  
  crs_obj    <- sf::st_crs(epsg)
  is_longlat <- isTRUE(sf::st_is_longlat(sf::st_crs(epsg)))
  
  max_abs_lat <- max(abs(lat))
  max_abs_lon <- max(abs(lon))
  looks_like_degrees <- max_abs_lat <= 90 && max_abs_lon <= 180
  
  issues  <- list()
  suggest <- NULL
  
  if (is_longlat && !looks_like_degrees) {
    # The severity depends on the magnitude of the values. The threshold,
    # .GEO_IMPOSSIBLE_THRESHOLD, is defined at the top of this file.
    severity <- if (max_abs_lat > .GEO_IMPOSSIBLE_THRESHOLD ||
                     max_abs_lon > .GEO_IMPOSSIBLE_THRESHOLD) {
      "CRITICAL"
    } else {
      "MAJOR"
    }
    issues$mismatch <- list(
      message = sprintf(
        paste0("Declared CRS is geographic (EPSG:%d) but values are too large ",
               "for degrees (max |lat|=%.1f, max |lon|=%.1f). ",
               "These look like projected coordinates."),
        epsg, max_abs_lat, max_abs_lon
      ),
      severity = severity,
      max_abs_lat = max_abs_lat,
      max_abs_lon = max_abs_lon,
      epsg        = epsg
    )
    suggest <- paste0(
      "Suggested fix: verify the true CRS of the source data. ",
      "If coordinates are in metres, update the EPSG code accordingly."
    )
  } else if (!is_longlat && looks_like_degrees) {
    # The declared CRS is projected, but the values are in the range of degrees.
    # The declaration is wrong, but the coordinates are plausible degrees, so a
    # curator can almost certainly fix this by changing the EPSG to 4326. This
    # is Major: the submitter has to act, but no data is lost.
    issues$mismatch <- list(
      message = sprintf(
        paste0("Declared CRS is projected (EPSG:%d) but values look like ",
               "degrees (max |lat|=%.4f, max |lon|=%.4f). ",
               "These may already be WGS84."),
        epsg, max_abs_lat, max_abs_lon
      ),
      severity = "MAJOR",
      max_abs_lat = max_abs_lat,
      max_abs_lon = max_abs_lon,
      epsg        = epsg
    )
    suggest <- paste0(
      "Suggested fix: if these are indeed lon/lat degrees, change EPSG to ",
      "4326 (WGS84). Then no reprojection is needed."
    )
  } else if (!is_longlat && !looks_like_degrees) {
    # The declared CRS is projected and the values are large, which is normally
    # fine. But a large value is not necessarily a valid one. If the decimal
    # comma of a projected coordinate was dropped (e.g., a UTM coordinate
    # "5282521,49" read as 528252149, about 100 times too large), the value
    # still looks like a projected one but lies outside the projection's valid
    # area. This check prevents such coordinates from being reprojected to NaN
    # (a blank map) or to a nonsense location, where check_country_match() could
    # only report a country mismatch. So the values are reprojected here, and
    # the check flags when more than half of them do not land at a real place on
    # Earth.
    bad_frac <- tryCatch({
      p <- sf::st_as_sf(data.frame(X = lon, Y = lat), coords = c("X", "Y"),
                        crs = crs_obj)
      g <- suppressWarnings(sf::st_coordinates(sf::st_transform(p, 4326)))
      mean(!is.finite(g[, 1]) | !is.finite(g[, 2]) |
             abs(g[, 2]) > 90 | abs(g[, 1]) > 180)
    }, error = function(e) 1)   # a reprojection that fails outright = all invalid
    if (isTRUE(bad_frac > 0.5)) {
      issues$mismatch <- list(
        message = sprintf(
          paste0("Declared CRS is projected (EPSG:%d) but %.0f%% of the ",
                 "coordinates do not reproject to a valid location on Earth ",
                 "(largest value %.0f). The values are far too large for this ",
                 "CRS - a lost decimal separator in projected coordinates is the ",
                 "usual cause."),
          epsg, bad_frac * 100, max(max_abs_lat, max_abs_lon)),
        severity    = "CRITICAL",
        max_abs_lat = max_abs_lat,
        max_abs_lon = max_abs_lon,
        epsg        = epsg
      )
      suggest <- paste0(
        "Suggested fix: check the Latitude/Longitude values for a missing ",
        "decimal separator (for example a European comma dropped from projected ",
        "metres), correct your file and upload it again. Confirm the EPSG ",
        "code matches the units.")
    }
  }

  status <- if (length(issues) == 0) "pass" else "flag"
  out <- list(check = "crs_plausibility", status = status, issues = issues)
  if (!is.null(suggest)) out$suggestion <- suggest
  out
}


# ---- 3. Lat / lon swap detection ---------------------------------------------
#' Detect whether Latitude and Longitude columns may be swapped.
#'
#' Two-stage approach:
#'   1. Simple heuristic: if Latitude values exceed +/-90 while all Longitude
#'      values are within +/-90, they're likely swapped.
#'   2. Country-polygon check: for each declared country, compare what
#'      fraction of that country's points fall inside with normal vs swapped
#'      column order. If, over all countries, the swapped order fits more points
#'      than the normal order and more than half of them, flag.
#'
#' @param df        Data frame with coordinate columns.
#' @param lat_col   Name of the latitude column.
#' @param lon_col   Name of the longitude column.
#' @param cc_col    Name of the Country_code column (default "Country_code").
#' @return A list with status and, if flagged, a suggestion.
#' @noRd
check_latlon_swap <- function(df,
                              lat_col = "Latitude",
                              lon_col = "Longitude",
                              cc_col  = "Country_code") {
  
  lat <- df[[lat_col]]
  lon <- df[[lon_col]]
  ok  <- !is.na(lat) & !is.na(lon)
  lat_ok <- lat[ok]
  lon_ok <- lon[ok]
  
  if (length(lat_ok) == 0) {
    return(list(check = "latlon_swap", status = "skip",
                message = "No non-NA coordinates to check."))
  }
  
  issues  <- list()
  suggest <- NULL
  
  # --- Simple heuristic (always applicable) ----------------------------------
  lat_in_range <- all(abs(lat_ok) <= 90)
  lon_in_range <- all(abs(lon_ok) <= 90)
  
  if (!lat_in_range && lon_in_range) {
    issues$heuristic <- list(
      # The rows the rule fires on: those with a latitude beyond +/-90 and also
      # a longitude. The Your file tab and the review workbook use them to mark
      # those rows.
      rows = which(ok & abs(lat) > 90),
      message = paste0("Latitude values exceed +/-90 while Longitude values ",
                       "fit in +/-90 - columns are very likely swapped.")
    )
    suggest <- "Suggested fix: swap Latitude and Longitude columns."
    return(list(check = "latlon_swap", status = "flag",
                issues = issues, suggestion = suggest))
  }
  
  # --- Country-polygon check (per country) -----------------------------------
  # Uppercase as well as trim - rnaturalearth's iso_a2 codes are
  # uppercase, and a submitter writing "be" lowercase would otherwise
  # silently bypass the country-match check.
  if (cc_col %in% names(df) && lat_in_range) {
    cc_raw <- toupper(trimws(as.character(df[[cc_col]])))
    cc_valid <- nchar(cc_raw) == 2 & !is.na(cc_raw)
    check_idx <- which(ok & cc_valid)
    
    if (length(check_idx) > 0) {
      unique_cc <- unique(cc_raw[check_idx])
      
      total_normal  <- 0L
      total_swapped <- 0L
      total_checked <- 0L
      # The rows that lie inside their declared country only when latitude and
      # longitude are switched, and not as submitted. The Your file tab and the
      # review workbook use them to mark those rows.
      swapped_only <- integer(0)

      for (cc in unique_cc) {
        country_sf <- get_country_sf(cc)
        if (is.null(country_sf)) next
        
        cc_idx <- check_idx[cc_raw[check_idx] == cc]
        cc_lat <- lat[cc_idx]
        cc_lon <- lon[cc_idx]
        
        # Normal order
        pts_normal <- sf::st_as_sf(
          data.frame(lon = cc_lon, lat = cc_lat),
          coords = c("lon", "lat"), crs = 4326
        )
        inside_normal <- suppressMessages(
          sf::st_within(pts_normal, country_sf, sparse = FALSE)
        )
        n_normal <- sum(rowSums(inside_normal) > 0)
        
        # Swapped order (only if valid coordinates)
        swap_valid <- all(abs(cc_lon) <= 90) && all(abs(cc_lat) <= 180)
        if (swap_valid) {
          pts_swapped <- sf::st_as_sf(
            data.frame(lon = cc_lat, lat = cc_lon),
            coords = c("lon", "lat"), crs = 4326
          )
          inside_swapped <- suppressMessages(
            sf::st_within(pts_swapped, country_sf, sparse = FALSE)
          )
          n_swapped <- sum(rowSums(inside_swapped) > 0)
          swapped_only <- c(swapped_only,
                            cc_idx[rowSums(inside_swapped) > 0 & rowSums(inside_normal) == 0])
        } else {
          n_swapped <- 0L
        }
        
        total_normal  <- total_normal  + n_normal
        total_swapped <- total_swapped + n_swapped
        total_checked <- total_checked + length(cc_idx)
      }
      
      if (total_checked > 0) {
        frac_normal  <- total_normal  / total_checked
        frac_swapped <- total_swapped / total_checked
        
        if (frac_swapped > frac_normal && frac_swapped > 0.5) {
          issues$polygon_test <- list(
            frac_normal  = round(frac_normal,  3),
            frac_swapped = round(frac_swapped, 3),
            rows         = sort(swapped_only),
            # The country code each of those rows declares (upper case, as compared).
            declared     = cc_raw[sort(swapped_only)],
            message = sprintf(
              paste0("%.1f%% of points match their declared country with ",
                     "normal column order, but %.1f%% match when swapped."),
              frac_normal * 100, frac_swapped * 100
            )
          )
          suggest <- "Suggested fix: swap Latitude and Longitude columns."
        }
      }
    }
  }
  
  status <- if (length(issues) == 0) "pass" else "flag"
  out <- list(check = "latlon_swap", status = status, issues = issues)
  if (!is.null(suggest)) out$suggestion <- suggest
  out
}


# ---- 4. Country match (per row) ---------------------------------------------
#' Check what fraction of points fall inside their declared country.
#'
#' Each row's Country_code is checked individually, so multi-country datasets
#' are handled correctly. A small buffer (~5 km) is applied to handle points
#' near coastlines or borders.
#'
#' @param df            Data frame with coordinate and Country_code columns.
#' @param lat_col       Name of the latitude column.
#' @param lon_col       Name of the longitude column.
#' @param cc_col        Name of the Country_code column.
#' @param warn_below    Fraction threshold below which a warning is raised
#'                      (default 0.80).
#' @return A list with status, per-country results, and flagged row indices.
#' @noRd
check_country_match <- function(df,
                                lat_col    = "Latitude",
                                lon_col    = "Longitude",
                                cc_col     = "Country_code",
                                warn_below = 0.80) {
  
  # When this check cannot compare anything, it returns a `reason`. The app, the
  # review workbook and the PDF then show "Not checked" with that reason instead
  # of "Clear" (see .geo_country_not_checked).
  if (!cc_col %in% names(df)) {
    return(list(check = "country_match", status = "skip", reason = "no_column",
                message = "No Country_code column found."))
  }
  
  lat    <- df[[lat_col]]
  lon    <- df[[lon_col]]
  # The codes are upper-cased and trimmed, as in get_country_sf(). Without this,
  # a code with a stray space would be skipped by this check without any
  # message, and a lower-case code such as "be" would not match the detected
  # "BE" in the cross-tabulation.
  cc_raw <- toupper(trimws(as.character(df[[cc_col]])))

  coord_ok  <- !is.na(lat) & !is.na(lon)
  cc_ok     <- nchar(cc_raw) == 2 & !is.na(cc_raw)
  check_idx <- which(coord_ok & cc_ok)
  
  if (length(check_idx) == 0) {
    return(list(check = "country_match", status = "skip", reason = "no_rows",
                message = "No rows with valid coordinates and country code."))
  }
  
  unique_cc   <- unique(cc_raw[check_idx])
  all_outside <- integer(0)
  per_country <- list()
  
  for (cc in unique_cc) {
    country_buf <- get_country_sf_buffered(cc, dist_m = 5000)
    if (is.null(country_buf)) {
      per_country[[cc]] <- list(
        status  = "skip",
        message = sprintf("No polygon found for '%s'.", cc)
      )
      next
    }

    cc_idx <- check_idx[cc_raw[check_idx] == cc]

    pts <- sf::st_as_sf(
      data.frame(lon = lon[cc_idx], lat = lat[cc_idx]),
      coords = c("lon", "lat"), crs = 4326
    )

    inside <- suppressMessages(
      sf::st_within(pts, country_buf, sparse = FALSE)
    )
    is_inside   <- rowSums(inside) > 0
    frac_inside <- mean(is_inside)
    outside     <- cc_idx[!is_inside]
    
    per_country[[cc]] <- list(
      n_points        = length(cc_idx),
      fraction_inside = round(frac_inside, 3),
      n_outside       = length(outside),
      outside_rows    = outside
    )
    
    all_outside <- c(all_outside, outside)
  }
  # If none of the codes has an outline (e.g., "UK" instead of "GB"), nothing
  # was compared. Without this, the sites would count as inside their country.
  if (length(per_country) &&
      all(vapply(per_country, function(p) identical(p$status, "skip"), logical(1))))
    return(list(check = "country_match", status = "skip", reason = "no_outline",
                codes = unique_cc,
                message = sprintf("No polygon found for %s.", paste(sprintf("'%s'", unique_cc),
                                                                    collapse = ", "))))

  # Overall stats
  total_checked <- length(check_idx)
  total_inside  <- total_checked - length(all_outside)
  frac_overall  <- total_inside / total_checked

  # ---- Cross-tabulation: declared vs detected countries ---------------------
  # For every site with valid coordinates and a country code, look up which
  # country polygon it actually falls in, not only whether it is in the declared
  # one. This produces:
  #   * country_summary: one row per country code, with the number of sites declared in that country and the number detected in it. The PDF's Section 7 shows them side by side.
  #   * mismatches: one row per pair of declared and detected country that differ, with the number of sites. It gives the "N sites declared X were detected in Y" lines.
  #   * cc_to_name: country code to Natural Earth name, used by .geo_country_label().
  # Points that fall in no country polygon at all (e.g., ocean, gaps between
  # polygons, disputed areas) are counted as "(no polygon match)". When there
  # are any, they get a row in country_summary and a line in mismatches.
  # A single line of text such as "DE: 40.4% of 198 point(s) inside" does not
  # show the denominator, how the remaining points are distributed or where
  # unmatched sites go. This cross-tabulation shows all three.
  country_summary <- data.frame(
    code = character(0), name = character(0),
    declared = integer(0), detected = integer(0),
    stringsAsFactors = FALSE
  )
  mismatches <- data.frame(
    declared_cc = character(0), declared_name = character(0),
    detected_cc = character(0), detected_name = character(0),
    n = integer(0),
    stringsAsFactors = FALSE
  )
  cc_to_name <- character(0)

  if (total_checked > 0L &&
      requireNamespace("sf", quietly = TRUE) &&
      requireNamespace("rnaturalearth", quietly = TRUE)) {
    # Ensure the world sf cache is populated (same loader as
    # get_country_sf). Subsequent reverse-geocode queries reuse it.
    if (is.null(.geo_env$world)) {
      .geo_env$world <- rnaturalearth::ne_countries(
        scale = .get_ne_scale(), returnclass = "sf"
      )
    }
    world <- .geo_env$world
    # Mirror get_country_sf's iso_a2_eh fallback for NE's "-99" gaps.
    world_iso <- ifelse(
      is.na(world$iso_a2) | world$iso_a2 == "-99",
      as.character(world$iso_a2_eh),
      as.character(world$iso_a2)
    )

    pts_all <- sf::st_as_sf(
      data.frame(lon = lon[check_idx], lat = lat[check_idx]),
      coords = c("lon", "lat"), crs = 4326
    )
    # Natural Earth's outline for Egypt contains a duplicate vertex (see
    # .geo_outline_on_sphere), and the default s2 geometry engine stops with an
    # error on it. Switch to GEOS for this single query - fast enough for a
    # world-scale point-in-polygon against 240-ish countries.
    prev_s2 <- sf::sf_use_s2()
    suppressMessages(sf::sf_use_s2(FALSE))
    hits <- tryCatch(
      suppressMessages(sf::st_intersects(pts_all, world, sparse = TRUE)),
      error = function(e) rep(list(integer(0)), length(check_idx))
    )
    suppressMessages(sf::sf_use_s2(prev_s2))
    detected_iso <- vapply(hits, function(h) {
      if (length(h) == 0L) NA_character_
      else {
        val <- world_iso[h[1L]]
        if (is.na(val) || !nzchar(val)) NA_character_ else val
      }
    }, character(1))

    cc_to_name <- setNames(as.character(world$name), world_iso)
    cc_to_name <- cc_to_name[!duplicated(names(cc_to_name)) &
                               !is.na(names(cc_to_name)) &
                               nzchar(names(cc_to_name))]

    name_of <- function(code) {
      if (is.na(code) || !nzchar(code)) return(NA_character_)
      if (code %in% names(cc_to_name)) unname(cc_to_name[code])
      else code
    }

    declared_vec <- cc_raw[check_idx]
    detected_vec <- detected_iso
    detected_vec[is.na(detected_vec)] <- "(no polygon match)"

    all_codes <- sort(unique(c(declared_vec, detected_vec)))
    decl_counts <- table(declared_vec)
    det_counts  <- table(detected_vec)
    country_summary <- data.frame(
      code     = all_codes,
      name     = vapply(all_codes, name_of, character(1)),
      declared = as.integer(decl_counts[all_codes]),
      detected = as.integer(det_counts[all_codes]),
      stringsAsFactors = FALSE
    )
    country_summary$declared[is.na(country_summary$declared)] <- 0L
    country_summary$detected[is.na(country_summary$detected)] <- 0L
    country_summary <- country_summary[
      order(-(country_summary$declared + country_summary$detected),
            country_summary$code), , drop = FALSE
    ]
    rownames(country_summary) <- NULL

    cross_tab <- as.data.frame(
      table(declared = declared_vec, detected = detected_vec),
      stringsAsFactors = FALSE
    )
    cross_tab <- cross_tab[cross_tab$Freq > 0L, , drop = FALSE]
    mism <- cross_tab[as.character(cross_tab$declared) !=
                        as.character(cross_tab$detected), , drop = FALSE]
    if (nrow(mism) > 0L) {
      mism <- mism[order(-mism$Freq), , drop = FALSE]
      mismatches <- data.frame(
        declared_cc   = as.character(mism$declared),
        declared_name = vapply(as.character(mism$declared), name_of,
                                character(1)),
        detected_cc   = as.character(mism$detected),
        detected_name = vapply(as.character(mism$detected), name_of,
                                character(1)),
        n             = as.integer(mism$Freq),
        stringsAsFactors = FALSE
      )
      rownames(mismatches) <- NULL
    }
  }

  # Build issues
  issues <- list()
  
  # Flag overall if below threshold
  if (frac_overall < warn_below) {
    issues$low_match_overall <- list(
      fraction_inside = round(frac_overall, 3),
      n_outside       = length(all_outside),
      outside_rows    = all_outside,
      message = sprintf(
        "Overall %.1f%% of points match their declared country (threshold: %.0f%%).",
        frac_overall * 100, warn_below * 100
      )
    )
  }
  
  # Also flag individual countries below threshold
  for (cc in names(per_country)) {
    pc <- per_country[[cc]]
    if (!is.null(pc$fraction_inside) &&
        pc$fraction_inside < warn_below &&
        pc$n_points >= 1) {
      issues[[paste0("country_", cc)]] <- list(
        country_code    = cc,
        fraction_inside = pc$fraction_inside,
        n_points        = pc$n_points,
        n_outside       = pc$n_outside,
        outside_rows    = pc$outside_rows,
        message = sprintf(
          "%s: %.1f%% of %d point(s) inside country.",
          cc, pc$fraction_inside * 100, pc$n_points
        )
      )
    }
  }
  
  status <- if (length(issues) == 0) "pass" else "flag"

  # The country detected for each row, as a vector named by row number, holding
  # the ISO alpha-2 code or "(no polygon match)". The review workbook, the app
  # and the Your file tab show the detected country per site from it. It is
  # empty when the detection did not run.
  per_row_detected <- character(0)
  if (exists("detected_vec", inherits = FALSE) &&
      length(detected_vec) == length(check_idx)) {
    per_row_detected <- setNames(detected_vec, as.character(check_idx))
  }

  list(
    check           = "country_match",
    status          = status,
    fraction_inside = round(frac_overall, 3),
    n_outside       = length(all_outside),
    outside_rows    = all_outside,
    per_country     = per_country,
    issues          = issues,
    # Extra entries for the cross-table of declared and detected countries in
    # the PDF's Section 7. country_summary and mismatches are read by
    # geo_to_notes() (translate_errors.R) and are empty data frames when sf or
    # rnaturalearth is not available.
    country_summary  = country_summary,
    mismatches       = mismatches,
    total_checked    = total_checked,
    cc_to_name       = cc_to_name,
    per_row_detected = per_row_detected
  )
}


# ---- 5. Spatial outlier detection --------------------------------------------
#' Counts how many distinct sites the given rows of a sheet stand for. Rows are
#' counted by SITE_ID; a row with no SITE_ID (no such column, or a blank cell)
#' counts by its coordinates, one site per distinct coordinate pair. The spatial
#' outlier finding words itself by this number (one site, or several) and not by
#' the number of rows, because a site can have a row for each of its sensors.
#'
#' @param df       Data frame with the coordinate columns.
#' @param rows     Row indices of `df` to count.
#' @param lat_col  Name of the latitude column.
#' @param lon_col  Name of the longitude column.
#' @return An integer: 0 for no rows.
#' @noRd
.geo_n_sites <- function(df, rows, lat_col = "Latitude", lon_col = "Longitude") {
  rows <- unique(as.integer(rows[!is.na(rows)]))
  if (!length(rows)) return(0L)
  nm <- gsub("[^A-Z0-9]", "", toupper(names(df)))
  sc <- which(nm == "SITEID")
  site <- if (length(sc)) trimws(as.character(df[[sc[1L]]][rows])) else rep(NA_character_, length(rows))
  site[!is.na(site) & !nzchar(site)] <- NA_character_
  has <- !is.na(site)
  loose <- !has
  n_loose <- if (any(loose))
    nrow(unique(data.frame(lat = df[[lat_col]][rows[loose]], lon = df[[lon_col]][rows[loose]])))
  else 0L
  length(unique(site[has])) + n_loose
}

#' The shortest distance, in km, that the spatial outlier check treats as a
#' possible location error, and the fewest distinct places it needs to run. The
#' reasons for both are given in check_spatial_outliers().
#' @noRd
.GEO_OUTLIER_MIN_KM     <- 10
.GEO_OUTLIER_MIN_PLACES <- 5L

#' What the Locations tab, the PDF's location section and the review workbook
#' say of a spatial outlier check that was skipped for too few places (see
#' .geo_outlier_not_checked).
#' @noRd
.GEO_OUTLIER_FEW_PLACES_NOTE <- sprintf(
  paste("Your sites are at fewer than %d distinct places, too few to tell whether",
        "one of them lies far from the rest."), .GEO_OUTLIER_MIN_PLACES)

#' Flag places that are unusually far from the rest of the group.
#'
#' Uses an IQR-based rule on the distances (in km) from the spatial median. The
#' distances are worked out per distinct place, not per row. A place is one
#' coordinate pair (rounded to 6 decimals, about 0.1 m), so a site with many
#' sensors is one place and counts once. Otherwise the centre and the spread
#' would describe where the sensors are crowded instead of where the sites are,
#' and a site with few sensors could look far from the rest only because another
#' site has many. The distance of every row is still reported, and every row at
#' a flagged place is flagged.
#'
#' The limit is the larger of Q3 + k x IQR of the places' distances and a floor
#' of `min_km` km, so a tight cluster cannot make a few kilometres look like a
#' location error. `floor_applied` is TRUE when the floor set the limit (the
#' rule's own limit was below it). With fewer than `min_places` distinct places
#' there is no spread to speak of (with four the rule can never flag anything),
#' and the check is skipped.
#'
#' @param df         Data frame with coordinate columns.
#' @param lat_col    Name of the latitude column.
#' @param lon_col    Name of the longitude column.
#' @param k          IQR multiplier for outlier threshold (default 3).
#' @param min_km     The floor of the limit, in km (default 10).
#' @param min_places Fewest distinct places the check runs on (default 5).
#' @return A list with status, threshold_km (the limit), floor_applied, the
#'   number of distinct places, and the flagged row indices with their
#'   distances.
#' @noRd
check_spatial_outliers <- function(df,
                                   lat_col = "Latitude",
                                   lon_col = "Longitude",
                                   k = 3,
                                   min_km = .GEO_OUTLIER_MIN_KM,
                                   min_places = .GEO_OUTLIER_MIN_PLACES) {
  
  lat <- df[[lat_col]]
  lon <- df[[lon_col]]
  ok  <- !is.na(lat) & !is.na(lon)
  lat <- lat[ok]
  lon <- lon[ok]
  ok_idx <- which(ok)
  
  # The places: each distinct coordinate pair once. `+ 0` turns a negative zero
  # into a zero, so (0, 5) and (-0, 5) are one place.
  key   <- paste(sprintf("%.6f", round(lat, 6) + 0),
                 sprintf("%.6f", round(lon, 6) + 0))
  first <- !duplicated(key)
  pid   <- match(key, key[first])        # the place of each row
  plat  <- lat[first]
  plon  <- lon[first]
  n_places <- length(plat)
  
  if (n_places < min_places) {
    return(list(check = "spatial_outliers", status = "skip",
                n_places = n_places,
                message = "Too few points for outlier detection."))
  }
  
  cent_lat <- median(plat)
  cent_lon <- median(plon)
  
  pts <- sf::st_as_sf(data.frame(lon = plon, lat = plat),
                      coords = c("lon", "lat"), crs = 4326)
  centre <- sf::st_sfc(sf::st_point(c(cent_lon, cent_lat)), crs = 4326)
  
  place_km <- as.numeric(sf::st_distance(pts, centre)) / 1000
  
  q   <- unname(quantile(place_km, c(0.25, 0.75)))
  iqr <- q[2] - q[1]
  rule_km       <- q[2] + k * iqr
  threshold_km  <- max(rule_km, min_km)
  floor_applied <- rule_km < min_km
  
  # Every row at a flagged place is flagged, with the distance of its place.
  dists_km     <- place_km[pid]
  flagged      <- which(dists_km > threshold_km)
  flagged_rows <- ok_idx[flagged]
  
  issues <- list()
  if (length(flagged) > 0) {
    issues$outliers <- list(
      n_flagged    = length(flagged),
      # The finding's text depends on this number (.geo_outlier_text).
      n_sites      = .geo_n_sites(df, flagged_rows, lat_col, lon_col),
      n_places_flagged = length(unique(pid[flagged])),
      rows         = flagged_rows,
      distances_km = round(dists_km[flagged], 1),
      threshold_km = round(threshold_km, 1),
      floor_applied = floor_applied,
      message = sprintf(
        "%d point(s) farther than %.1f km from the spatial median.",
        length(flagged), threshold_km
      )
    )
  }
  
  status <- if (length(issues) == 0) "pass" else "flag"
  list(
    check         = "spatial_outliers",
    status        = status,
    threshold_km  = round(threshold_km, 1),
    floor_applied = floor_applied,
    n_places      = n_places,
    issues        = issues
  )
}


# ---- Helper: extract EPSG ---------------------------------------------------
#' Extract EPSG from either a separate Metadata sheet or inline columns.
#'
#' Defensively finds the first parseable integer value rather than blindly
#' taking row 1, which may contain template instruction text.
#'
#' @param file_data   Named list of sheets.
#' @param data_df     The data sheet data.frame (used for inline fallback).
#' @param meta_sheet  Name of the metadata sheet.
#' @return An integer EPSG code (default 4326 if not found).
#' @noRd
extract_epsg <- function(file_data, data_df = NULL, meta_sheet = "Metadata") {
  
  epsg   <- 4326L
  source <- "default"
  
  first_valid_epsg <- function(x) {
    if (is.null(x)) return(NULL)
    parsed <- suppressWarnings(as.integer(x))
    # EPSG codes are positive; 0, negative and non-numeric values mean "no valid
    # CRS". Such a value must not reach sf, because st_crs(0) can crash
    # GDAL/PROJ, so it is treated as not declared and the default 4326 (WGS84)
    # is used.
    valid  <- which(!is.na(parsed) & parsed > 0L)
    if (length(valid)) parsed[valid[1]] else NULL
  }
  
  # 1. Try the dedicated metadata sheet
  meta <- file_data[[meta_sheet]]
  if (!is.null(meta) && is.data.frame(meta) && "EPSG" %in% names(meta)) {
    found <- first_valid_epsg(meta$EPSG)
    if (!is.null(found)) {
      epsg   <- found
      source <- "metadata sheet"
    }
  }
  
  # 2. Fallback: inline columns in the data sheet
  if (epsg == 4326L && !is.null(data_df) && "EPSG" %in% names(data_df)) {
    found <- first_valid_epsg(data_df$EPSG)
    if (!is.null(found)) {
      epsg   <- found
      source <- "inline columns"
    }
  }
  
  message(sprintf("  [geo] EPSG (from %s): %s", source, as.character(epsg)))
  epsg
}


# ---- Main entry point -------------------------------------------------------
#' Run all geolocation checks on a single dataset.
#'
#' @param file_data   A named list of sheets (one element of norm$data).
#' @param data_sheet  Name of the sheet containing coordinates
#'                    (default: auto-detected).
#' @param meta_sheet  Name of the metadata sheet (default "Metadata").
#' @param lat_col     Latitude column name (default "Latitude").
#' @param lon_col     Longitude column name (default "Longitude").
#' @param cc_col      Country_code column name (default "Country_code").
#' @param country_threshold  Min fraction of points that should match their
#'                           declared country (default 0.80).
#' @param outlier_k          IQR multiplier for spatial outlier detection
#'                           (default 3).
#' @param identifier Optional dataset identifier. Read for two things: the
#'   three-letter country codes the cleaning step already wrote as two-letter
#'   codes (.geo_logged_cc_mapping), so the location note can still name them,
#'   and the dataset named when an outline check stops with an error
#'   (.geo_outline_check). The CRS reprojection path deliberately passes
#'   identifier = NULL to canonicalise_geo_coords() to avoid a duplicate
#'   transformation record (the curator-facing record is emitted from
#'   generate_report_plots()); validate_geo itself records no transformation.
#' @return A list of check results, one per validation step.
#' @noRd
validate_geo <- function(file_data,
                         data_sheet  = NULL,
                         meta_sheet  = "Metadata",
                         lat_col     = "Latitude",
                         lon_col     = "Longitude",
                         cc_col      = "Country_code",
                         country_threshold = 0.80,
                         outlier_k   = 3,
                         identifier  = NULL) {
  
  results <- list()
  
  # --- Locate the data sheet -------------------------------------------------
  if (is.null(data_sheet)) {
    candidates <- names(file_data)
    preferred  <- setdiff(candidates, meta_sheet)
    search_order <- c(preferred, intersect(candidates, meta_sheet))
    
    for (cand in search_order) {
      if (is.data.frame(file_data[[cand]]) &&
          all(c(lat_col, lon_col) %in% names(file_data[[cand]]))) {
        data_sheet <- cand
        break
      }
    }
    if (is.null(data_sheet)) {
      message("  [geo] No sheet contains both '", lat_col,
              "' and '", lon_col, "' columns.")
      return(results)
    }
  }
  
  df <- file_data[[data_sheet]]
  
  # --- Coerce coordinate columns to numeric (instruction rows make them char)
  if (is.character(df[[lat_col]])) {
    df[[lat_col]] <- suppressWarnings(as.numeric(df[[lat_col]]))
  }
  if (is.character(df[[lon_col]])) {
    df[[lon_col]] <- suppressWarnings(as.numeric(df[[lon_col]]))
  }
  
  message("  [geo] Validating sheet '", data_sheet, "' (",
          nrow(df), " rows)")
  
  # --- Normalise country codes (alpha-3 → alpha-2) --------------------------
  # The mapping from original to normalised codes is worked out once and used
  # for both the message and the record for downstream reporting. All of this
  # stays inside the check for a Country_code column, so a dataset without that
  # column does not crash.
  if (cc_col %in% names(df)) {
    original_cc     <- df[[cc_col]]
    df[[cc_col]]    <- normalise_country_code(df[[cc_col]])
    original_vals   <- trimws(toupper(as.character(original_cc)))
    normalised_vals <- as.character(df[[cc_col]])
    changed         <- which(normalised_vals != original_vals & !is.na(original_cc))
    n_converted     <- length(changed)
    mapping <- character(0)
    if (n_converted > 0)
      mapping <- setNames(normalised_vals[changed], original_vals[changed])

    # The cleaning step (normalise_country_code_batch) has usually written the
    # two-letter code already, so the data here usually holds nothing to
    # convert. What the cleaning step converted is in the transformation log.
    # The PDF's location note reports the conversion from this result.
    mapping <- c(mapping, .geo_logged_cc_mapping(identifier))
    mapping <- mapping[!duplicated(names(mapping))]

    if (n_converted > 0) {
      message(sprintf("  [geo] Normalised %d country code(s) from alpha-3: %s",
                      n_converted, paste(names(mapping), collapse = ", ")))
    }
    if (length(mapping) > 0) {
      results$normalised_codes <- list(
        status  = "flag",
        mapping = mapping,  # e.g. c(ARG = "AR")
        rows    = changed,
        message = sprintf(
          "Country_code uses ISO alpha-3 format (%s). Expected alpha-2 (%s).",
          paste(names(mapping), collapse = ", "),
          paste(unname(mapping), collapse = ", ")
        )
      )
    }
  }
  
  # --- Extract EPSG ----------------------------------------------------------
  epsg <- extract_epsg(file_data, data_df = df, meta_sheet = meta_sheet)
  
  # --- Log country codes found -----------------------------------------------
  if (cc_col %in% names(df)) {
    cc_raw <- trimws(as.character(df[[cc_col]]))
    cc_valid <- unique(cc_raw[nchar(cc_raw) == 2 & !is.na(cc_raw)])
    message(sprintf("  [geo] Country codes found: %s",
                    if (length(cc_valid)) paste(cc_valid, collapse = ", ")
                    else "none"))
  }
  
  # --- CRS plausibility, then reprojection when it is safe -------------------
  # The plausibility check always runs. The decision to reproject is made by
  # canonicalise_geo_coords() in canonicalise_geo.R, which applies the same
  # range test as check_crs_plausibility() in this file, so the report's plot
  # functions decide the same way. The shape of `results$crs_plausibility` is
  # unchanged, so translate_errors.R reads it as before.
  results$crs_plausibility <- check_crs_plausibility(df, epsg, lat_col, lon_col)

  if (epsg != 4326L && results$crs_plausibility$status == "pass") {
    # The plausibility check passed, so the values fit the declared projected
    # CRS and can be reprojected safely. The helper is passed identifier = NULL
    # so that it does not write a transformation record from this call: here the
    # reprojection only serves this function's own range and country checks, and
    # is not a rewrite the user sees. The record the curator sees is written by
    # generate_report_plots(), where the same reprojection draws the PDF map.
    # Recording from both places would give two records per dataset for one
    # reprojection (one for "Metadata" in lower case, one for "METADATA" in
    # upper case).
    canon <- canonicalise_geo_coords(
      metadata    = df,
      epsg        = epsg,
      identifier  = NULL,
      lat_col     = lat_col,
      lon_col     = lon_col,
      sheet_label = data_sheet
    )
    df <- canon$metadata
    if (canon$decision == "reprojected") {
      message("  [geo] Reprojected from EPSG:", epsg, " to WGS84 for checks.")
    }
  }
  
  # --- Run checks sequentially -----------------------------------------------
  # The lat/lon swap check and the country match test the sites against country
  # outlines, so each runs inside .geo_outline_check(). An outline that cannot
  # be used stops that check alone (status "error"). The range, CRS and spatial
  # outlier checks need no outline, so they still run and report. Without this,
  # one broken outline would throw the whole result away, including the Critical
  # for a (0, 0) placeholder.
  results$range           <- check_range_geo(df, lat_col, lon_col)
  results$latlon_swap     <- .geo_outline_check("latlon_swap",
    check_latlon_swap(df, lat_col, lon_col, cc_col), id = identifier)
  results$country_match   <- .geo_outline_check("country_match",
    check_country_match(df, lat_col, lon_col, cc_col, warn_below = country_threshold),
    id = identifier)
  results$spatial_outliers <- check_spatial_outliers(df, lat_col, lon_col,
                                                     k = outlier_k)
  
  # --- Post-swap re-validation -----------------------------------------------
  # When swap is detected, range/country/outlier flags may just be consequences
  # of the swap. Re-run those checks on swapped coordinates so we can
  # distinguish swap-caused flags from independent issues.
  if (results$latlon_swap$status == "flag") {
    message("  [geo] Swap detected - re-checking with corrected coordinates...")
    df_swapped <- df
    df_swapped[[lat_col]] <- df[[lon_col]]
    df_swapped[[lon_col]] <- df[[lat_col]]
    
    ps <- list()
    ps$range           <- check_range_geo(df_swapped, lat_col, lon_col)
    ps$country_match   <- .geo_outline_check("country_match",
      check_country_match(df_swapped, lat_col, lon_col, cc_col,
                          warn_below = country_threshold), id = identifier)
    ps$spatial_outliers <- check_spatial_outliers(df_swapped, lat_col, lon_col,
                                                  k = outlier_k)
    # The CRS plausibility is checked on the swapped coordinates too. After a
    # plain swap (the Latitude column holds longitudes, so a latitude can read,
    # e.g., 90.3), the check on the submitted coordinates also fails, because
    # the values are too large for degrees. That failure is the swap showing
    # through and not a wrong EPSG. Where the swap is deferred to (Case A, see
    # .geo_defer_to_post_swap), the routing uses this re-check, so the swap is
    # reported once, as GEO_LATLON_SWAP.
    ps$crs_plausibility <- check_crs_plausibility(df_swapped, epsg, lat_col, lon_col)

    ps_flags <- vapply(ps, function(r) r$status == "flag", logical(1))
    if (sum(ps_flags) == 0) {
      message("  [geo] After swap correction: all checks pass.")
    } else {
      message(sprintf("  [geo] After swap correction: %d issue(s) remain: %s",
                      sum(ps_flags), paste(names(which(ps_flags)), collapse = ", ")))
    }
    
    results$post_swap <- ps
  }
  
  # --- Summary ---------------------------------------------------------------
  check_names <- setdiff(names(results), "post_swap")
  flags  <- vapply(results[check_names], function(r) r$status == "flag", logical(1))
  n_flag <- sum(flags)
  
  not_run <- .geo_checks_not_run(results)
  if (n_flag == 0 && !length(not_run)) {
    message("  [geo] All checks passed.")
  } else if (n_flag > 0) {
    message(sprintf("  [geo] %d check(s) flagged: %s",
                    n_flag, paste(names(which(flags)), collapse = ", ")))
  }
  if (length(not_run))
    message(sprintf("  [geo] Could not be run: %s", paste(not_run, collapse = ", ")))

  # These attributes record which sheet the row indices refer to, and whether
  # the checks ran on reprojected coordinates. The report's advisory map has to
  # mark the flagged rows on the same sheet and coordinates that the checks
  # used. This function deliberately gives "Metadata" a lower priority when
  # another sheet has coordinates, and it reprojects to WGS84 before checking,
  # so a consumer that works out either rule itself would silently get a
  # mismatch. They are attributes so that names(), the $status iteration and the
  # results[check_names] subset stay exactly as they were.
  attr(results, "data_sheet") <- data_sheet
  attr(results, "epsg")       <- epsg
  # The columns the checks read, so the per-row records can name them
  # (.geo_to_per_row): latitude, longitude and, when the sheet has one, the
  # country code column.
  attr(results, "loc_cols")   <- c(lat = lat_col, lon = lon_col,
                                   cc = if (cc_col %in% names(df)) cc_col else NA_character_)
  results
}


# ---- Batch wrapper ----------------------------------------------------------
#' Run validate_geo on every file in all_data.
#'
#' @param all_data  Either a named list of files (each a named list of sheets),
#'                  or a \code{normalised_data} object from
#'                  \code{normalise_structure()} (uses the \code{$data} slot).
#' @param ...       Additional arguments forwarded to validate_geo().
#' @return A named list of validation reports, one per file.
#' @noRd
validate_geo_batch <- function(all_data, ...) {
  
  # Accept normalised_data objects directly
  if (inherits(all_data, "normalised_data")) {
    if (length(all_data$collisions) > 0) {
      warning(length(all_data$collisions),
              " unresolved collision(s). Resolve with resolve_collisions() ",
              "before validating for best results.")
    }
    all_data <- all_data$data
  }
  
  out <- lapply(seq_along(all_data), function(i) {
    nm <- names(all_data)[i]
    message("\n[validate_geo] ", nm)
    res <- tryCatch(
      validate_geo(all_data[[i]], identifier = nm, ...),
      error = function(e) {
        .note_check_error("validate_geo", nm, e)
        warning("  Geo validation failed for '", nm, "': ", e$message)
        list(error = e$message)
      }
    )
    not_run <- if (is.null(res$error)) .geo_checks_not_run(res) else character(0)
    if (length(not_run))
      warning("  Location checks not run for '", nm, "': ",
              paste(not_run, collapse = ", "))
    res
  })
  names(out) <- names(all_data)
  out
}

#' Runs one check that tests sites against a country outline (the lat/lon swap
#' check or the country match). An error from it stops that check alone, e.g.,
#' when the sphere engine rejects an outline, which is the only cause seen so
#' far. The error is recorded with status "error" and its message, and the
#' checks that need no outline still run. `expr` is evaluated here, inside the
#' tryCatch. `id` is the dataset, used for the record kept of the error
#' (check_errors.R).
#' @noRd
.geo_outline_check <- function(check, expr, id = NULL) {
  tryCatch(expr, error = function(e) {
    .note_check_error(paste0("geo_", check), id, e)
    message(sprintf("  [geo] The %s check could not be run: %s",
                    check, conditionMessage(e)))
    list(check = check, status = "error", message = conditionMessage(e))
  })
}

#' The location checks that could not be run on one dataset, from its
#' validate_geo() result: all five when the whole result is an error (what
#' validate_geo_batch() keeps when validate_geo() stops), else the checks whose
#' result as submitted or whose effective result (see `.geo_effective`) has
#' status "error". Empty when every check ran, or when there were no coordinates
#' to check.
#' @noRd
.geo_checks_not_run <- function(geo_result) {
  checks <- c("range", "crs_plausibility", "latlon_swap", "country_match",
              "spatial_outliers")
  if (!is.list(geo_result) || !length(geo_result)) return(character(0))
  if (!is.null(geo_result$error)) return(checks)
  hit <- vapply(checks, function(k) {
    isTRUE(geo_result[[k]]$status == "error") ||
      isTRUE(.geo_effective(geo_result, k)$status == "error")
  }, logical(1))
  checks[hit]
}


# =============================================================================
# SWAP-DEFERRAL POLICY (shared across every geo-result consumer)
# =============================================================================
# When a lat/lon swap is detected, the range, country, spatial outlier and CRS
# decisions can be taken from the coordinates as submitted
# (`geo_result$<check>`) or from the re-check on the swapped coordinates
# (`geo_result$post_swap$<check>`). The rule is to describe the coordinates that
# will actually be exported. Validation runs on the cleaned data, so the
# coordinates being validated are the ones that get built. The re-check is
# therefore used in exactly one case:
#
#   * Case A: the coordinates are impossible as submitted (the simple heuristic: a latitude beyond +/-90 that swapping brings into range). They cannot be placed on Earth, so the only buildable outcome is the swapped coordinates, and the post-swap checks are the meaningful ones.
#
# Every other detected swap is a Case B (in range, caught only by the country
# polygon test). When the submitter confirms "build swapped",
# apply_geo_swap_batch() in canonicalise_geo.R swaps the columns before
# validation, so an applied swap is gone by the time validation runs (no flag)
# and the ordinary checks run on the already corrected data. A Case B swap that
# is still flagged here has therefore not been applied (a check-only run, the
# submitter kept the originals, or applying failed). Using a passing post-swap
# country check then would hide a real mismatch on the coordinates that get
# exported, so Case B never uses the re-check.
#
# The option mebr.geo_review_as_submitted overrides this: when it is TRUE, the
# re-check is never used (see .geo_defer_to_post_swap). Apart from that option,
# the geo result alone decides, whatever the apply option is. The consumers
# (.route_geo_flags, .route_geo_crs_mismatch, geo_to_notes and .geo_to_per_row)
# read the checks through .geo_effective(), so the flags, the verdict, the PDF
# notes and the review workbook agree with the exported data. .geo_to_per_row
# reads the CRS check as submitted.

#' TRUE when routing should use the post-swap re-check for a swap-deferrable
#' check: only for an impossible-as-submitted (Case A) swap, whose only
#' buildable outcome is the swapped coordinates, and never when the option
#' mebr.geo_review_as_submitted is TRUE. A Case B swap that is still flagged has
#' not been applied, so its flags describe the submitted coordinates that get
#' exported.
#' @keywords internal
#' @noRd
.geo_defer_to_post_swap <- function(geo_result) {
  # When the submitter has chosen to review their data as submitted, never defer:
  # the impossible-as-submitted coordinates are reported at face value (so the
  # range violation blocks) rather than hidden behind the swap they declined.
  if (isTRUE(getOption("mebr.geo_review_as_submitted", FALSE))) return(FALSE)
  swap <- geo_result$latlon_swap
  if (is.null(swap) || !isTRUE(swap$status == "flag")) return(FALSE)
  !is.null(swap$issues$heuristic)
}

#' The effective per-check result for a swap-deferrable check
#' (range / country_match / spatial_outliers / crs_plausibility): the post-swap
#' re-check when deferral is warranted (see `.geo_defer_to_post_swap`),
#' otherwise the coordinates-as-submitted check.
#' @keywords internal
#' @noRd
.geo_effective <- function(geo_result, check) {
  if (.geo_defer_to_post_swap(geo_result) &&
      !is.null(geo_result$post_swap[[check]])) {
    geo_result$post_swap[[check]]
  } else {
    geo_result[[check]]
  }
}

#' The reason the country match compared no site with its country, written to
#' follow the words "No site could be compared with its country: ". NULL when it
#' did compare some sites, or when it could not be run at all
#' (.geo_checks_not_run reports that). The app, the review workbook and the PDF
#' show it in place of "Clear".
#' @keywords internal
#' @noRd
.geo_country_not_checked <- function(geo_result) {
  if (!is.list(geo_result) || !is.null(geo_result$error)) return(NULL)
  cm <- .geo_effective(geo_result, "country_match")
  if (!is.list(cm) || !identical(cm$status, "skip")) return(NULL)
  codes <- as.character(cm$codes %||% character(0))
  switch(cm$reason %||% "",
    no_column = "your Metadata has no Country_code column.",
    no_rows = "no site has both coordinates and a two-letter country code.",
    # The text does not point to the finding on Country_code, because a code
    # that is in the vocabulary can also lack an outline, and then there is no
    # such finding.
    no_outline = sprintf("we have no outline for the code%s %s.",
                         if (length(codes) == 1L) "" else "s",
                         if (length(codes) <= 1L) codes
                         else paste(paste(codes[-length(codes)], collapse = ", "), "and", codes[length(codes)])),
    "no site has a country code we can compare.")
}

#' The sentence for a spatial outlier check that was skipped because the sites
#' are at fewer than 5 distinct places (see .GEO_OUTLIER_FEW_PLACES_NOTE), or
#' NULL when it was not skipped for that reason. `so` is one
#' check_spatial_outliers() result. A check skipped because no row has both
#' coordinates (no place at all) gets no sentence here and keeps what was said
#' of it before.
#' @keywords internal
#' @noRd
.geo_outlier_few_places <- function(so) {
  if (!is.list(so) || !identical(so$status, "skip")) return(NULL)
  if (!isTRUE(so$n_places >= 1L)) return(NULL)
  .GEO_OUTLIER_FEW_PLACES_NOTE
}

#' The same sentence for a whole validate_geo() result, taken from the effective
#' check (the post-swap one where the swap is deferred to). The app and the PDF
#' show it in place of "Clear", and the review workbook shows it as a note.
#' @keywords internal
#' @noRd
.geo_outlier_not_checked <- function(geo_result) {
  if (!is.list(geo_result) || !is.null(geo_result$error)) return(NULL)
  .geo_outlier_few_places(.geo_effective(geo_result, "spatial_outliers"))
}


# =============================================================================
# PER-ROW EXTRACTOR
# =============================================================================
# Converts validate_geo's nested per-check structure (`$range`, `$latlon_swap`,
# `$crs_plausibility`, `$country_match`, `$spatial_outliers`, plus `$post_swap`
# precedence) into the per-row-record shape consumed by per_row_issues.R and
# the review workbook. Kept here so the geo validator owns the translation
# of its own output shape.
# =============================================================================

#' The name of a country for its code, for the lines that name a country. It is
#' taken from the location result's own table (Natural Earth names, which the
#' Findings card for the same finding also uses), else from iso2_to_name() in
#' the report code, else the code itself is returned.
#' @param geo_result validate_geo() output for the dataset (or NULL).
#' @param code A two-letter country code.
#' @keywords internal
#' @noRd
.geo_country_label <- function(geo_result, code) {
  code <- toupper(trimws(as.character(code)))
  if (length(code) != 1L || is.na(code) || !nzchar(code)) return(NA_character_)
  nm <- geo_result$country_match$cc_to_name
  if (length(nm) && code %in% names(nm) && !is.na(nm[[code]]) && nzchar(nm[[code]]))
    return(unname(nm[[code]]))
  x <- tryCatch(iso2_to_name(code), error = function(e) NA_character_)
  if (length(x) == 1L && !is.na(x) && nzchar(x) && !identical(x, code)) x else code
}

#' Extract per-row-shaped records from a single-dataset geo validation result.
#' Parses the nested per-check structure directly and emits one per-row record
#' per affected site, per geo flag code. The severity is set here, and
#' GEO_CRS_MISMATCH keeps the Critical/Major tier carried on
#' `crs_plausibility$issues$mismatch$severity`.
#'
#' Post-swap precedence: for the range, country match and spatial outlier
#' checks, the re-check on the swapped coordinates replaces the result as
#' submitted only for an impossible-as-submitted swap (Case A, see
#' .geo_defer_to_post_swap). geo_to_notes() in translate_errors.R does the same.
#'
#' Routing notes:
#'   * The records attach to the sheet the checks read (the "data_sheet"
#'     attribute of the result, "Metadata" if it has none).
#'   * The column of a per-site record names the columns the finding is about,
#'     as the submitted sheet writes them, joined with ", ": e.g., "Latitude,
#'     Longitude", plus the country code column for a site outside its country.
#'     A record with no row has its own column. For the CRS mismatch it is
#'     "Latitude/Longitude", and the spatial outlier record that carries the
#'     finding's text has none.
#'   * GEO_CRS_MISMATCH is also routed into the report tree of translate_errors.R
#'     for the PDF and the verdict, by .route_geo_crs_mismatch(). Emitting it here
#'     as well shows it on the review workbook's Summary tab. It is not counted
#'     twice, because the two consumers are separate. The report tree feeds the
#'     PDF and the verdict, and these records feed the review workbook and the
#'     Your file tab.
#'
#' @param id          Dataset identifier.
#' @param geo_result  validate_geo() output for this dataset (or NULL).
#' @return A per-row-record data.frame. Empty when geo validation
#'         produced no findings.
#' @keywords internal
#' @noRd
.geo_to_per_row <- function(id, geo_result) {
  if (is.null(geo_result) || length(geo_result) == 0L) {
    return(.empty_per_row_df())
  }

  # The columns a site's finding is about, as the submitted sheet writes them
  # (.geo_attach_columns), are joined, e.g., "Latitude, Longitude", with the
  # country code column added for a site outside its country. This makes one
  # record per site, so the Summary keeps one row per finding and the Your file
  # tab (.yf_record_cols) and the review workbook read the same record.
  loc <- attr(geo_result, "loc_cols")
  if (is.null(loc)) loc <- c(lat = "Latitude", lon = "Longitude", cc = "Country_code")
  col_ll  <- paste(loc[c("lat", "lon")][!is.na(loc[c("lat", "lon")])], collapse = ", ")
  col_llc <- paste(loc[c("lat", "lon", "cc")][!is.na(loc[c("lat", "lon", "cc")])], collapse = ", ")
  # The sheet the checks read, under the name it has in the file ("Metadata",
  # "METADATA", ...): the rows are rows of that sheet, and the workbook and the
  # Your file tab match a record to a sheet by its exact name.
  sheet_nm <- attr(geo_result, "data_sheet")
  if (is.null(sheet_nm) || length(sheet_nm) != 1L || is.na(sheet_nm) || !nzchar(sheet_nm))
    sheet_nm <- "Metadata"
  parts <- list()
  add_rows <- function(flag_code, severity, rows, detail, column = col_ll) {
    rows <- rows[!is.na(rows)]
    if (length(rows) == 0L) return(invisible())
    parts[[length(parts) + 1L]] <<- data.frame(
      identifier = rep(id, length(rows)),
      sheet      = rep(sheet_nm, length(rows)),
      row        = as.integer(rows),
      column     = rep(column, length(rows)),
      flag_code  = rep(flag_code, length(rows)),
      severity   = rep(severity, length(rows)),
      detail     = rep(detail %||% "", length.out = length(rows)),
      stringsAsFactors = FALSE
    )
    invisible()
  }

  # 1. Range: out-of-range coordinates and (0, 0) placeholders. An impossible
  #   coordinate that only a swap fixes (Case A) is part of the swap finding and
  #   not a separate range violation, so the effective range result is used (the
  #   post-swap one in that case), as in .route_geo_flags.
  rng <- .geo_effective(geo_result, "range")
  if (!is.null(rng) && isTRUE(rng$status == "flag")) {
    oor <- rng$issues$out_of_range
    zz <- rng$issues$zero_zero
    # The severity is the same as on the finding's card (.route_geo_flags):
    # Critical for an impossible latitude or a (0, 0) placeholder, Major for a
    # longitude outside -180 to 180 alone. This prevents the Critical card from
    # finding no rows, which happened when every record was Major.
    sev <- if (length(oor$lat_rows) > 0L || length(zz$rows) > 0L) "CRITICAL" else "MAJOR"
    if (!is.null(oor)) {
      add_rows("GEO_RANGE_VIOLATION", sev,
               unique(c(oor$lat_rows, oor$lon_rows)),
               oor$message %||% "Coordinates outside valid range")
    }
    if (!is.null(zz) && !is.null(zz$rows)) {
      add_rows("GEO_RANGE_VIOLATION", sev, zz$rows,
               zz$message %||% "Coordinates are (0, 0)")
    }
  }

  # 2. Lat/lon swap: one record per row listed under the heuristic or the
  #   polygon test.
  swap <- geo_result$latlon_swap
  if (!is.null(swap) && isTRUE(swap$status == "flag")) {
    for (cc in names(swap$issues)) {
      bucket <- swap$issues[[cc]]
      if (is.null(bucket$rows) || length(bucket$rows) == 0L) next
      if (identical(cc, "polygon_test")) {
        # The country test marks the rows that fit their country only when
        # swapped, each with the country it declares.
        add_rows("GEO_LATLON_SWAP", "MAJOR", bucket$rows,
                 sprintf(paste("This site is inside %s (%s), the country in COUNTRY_CODE, only",
                               "when LATITUDE and LONGITUDE are swapped."),
                         vapply(bucket$declared, function(code)
                           .geo_country_label(geo_result, code), character(1)),
                         bucket$declared),
                 column = col_llc)
        next
      }
      add_rows("GEO_LATLON_SWAP", "MAJOR", bucket$rows,
               bucket$message %||%
                 sprintf("Lat/lon swap suspected for country %s", cc))
    }
  }

  # 3. CRS plausibility (CRITICAL / MAJOR tiered).
  crs <- geo_result$crs_plausibility
  if (!is.null(crs) && isTRUE(crs$status == "flag")) {
    mm <- crs$issues$mismatch
    if (!is.null(mm)) {
      sev <- if (!is.null(mm$severity) && nzchar(mm$severity)) {
        toupper(mm$severity)
      } else "MAJOR"
      parts[[length(parts) + 1L]] <- data.frame(
        identifier = id, sheet = sheet_nm, row = NA_integer_,
        column     = "Latitude/Longitude",
        flag_code  = "GEO_CRS_MISMATCH",
        severity   = sev,
        detail     = mm$message %||%
          "Declared EPSG incompatible with observed coordinate range",
        stringsAsFactors = FALSE
      )
    }
  }

  # 4. Country match. The post-swap result is used only for an
  #   impossible-as-submitted (Case A) swap (see .geo_defer_to_post_swap). A
  #   Case B swap that is still flagged reports the mismatch on the submitted
  #   coordinates, because those are the ones that get built.
  cm <- .geo_effective(geo_result, "country_match")
  if (!is.null(cm) && isTRUE(cm$status == "flag")) {
    if (length(cm$outside_rows) > 0L) {
      add_rows("GEO_COUNTRY_MISMATCH", "MAJOR", cm$outside_rows,
               sprintf("Site falls outside declared country polygon (%d total)",
                       length(cm$outside_rows)),
               column = col_llc)
    }
  }

  # 5. Spatial outliers. The post-swap result is used only for a Case A swap
  #   (see .geo_defer_to_post_swap).
  so <- .geo_effective(geo_result, "spatial_outliers")
  if (!is.null(so) && isTRUE(so$status == "flag")) {
    oi <- so$issues$outliers
    if (!is.null(oi) && length(oi$rows) > 0L) {
      add_rows("GEO_SPATIAL_OUTLIER", "MINOR", oi$rows,
               oi$message %||%
                 sprintf("%d site(s) flagged as spatial outliers",
                         length(oi$rows)))
      # A separate record without a row holds the finding's own text and advice,
      # worded for one site or for several. The review workbook's Summary reads
      # it the same way it reads the other findings that write their own advice
      # (GEO_SPATIAL_OUTLIER is in .OWN_FIX_FLAGS), so its Description and
      # Suggested action say the same as in the other places.
      txt <- .geo_outlier_text(oi$n_sites %||% length(oi$rows))
      parts[[length(parts) + 1L]] <- data.frame(
        identifier = id, sheet = sheet_nm, row = NA_integer_,
        column = NA_character_, flag_code = "GEO_SPATIAL_OUTLIER",
        severity = "MINOR",
        detail = paste0(txt$description, " Fix: ", txt$suggestion),
        stringsAsFactors = FALSE)
    }
  }

  if (length(parts) == 0L) return(.empty_per_row_df())
  do.call(rbind, parts)
}
