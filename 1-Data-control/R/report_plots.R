# =============================================================================
# report_plots.R
#
# Standalone plot generation for the BEXIS PDF report. Five plots, no Shiny.
#
#   - Uses terra rather than raster (raster is in maintenance mode).
#   - Uses rnaturalearth rather than maptools::wrld_simpl (maptools was removed
#     from CRAN in 2023).
#   - Most plot_*() functions take the assembled DATA, or part of it, and return
#     ggplot objects. plot_timeseries() returns a list of them. plot_geo_advisory()
#     takes a sheet and a validate_geo() result, and plot_leaflet_map() writes an
#     HTML file instead.
#   - generate_report_plots() builds all five plots and saves them as PNG files.
#
# The packages used here are declared in DESCRIPTION (see "dependencies" below).
# This file does not check up front that they are installed. leaflet and
# htmlwidgets are used for the interactive map, png only when plot_height() is
# given a bg_path, and ragg or R's Cairo support provides the PNG device.
#
# Pipeline position: runs after assemble_bexis.R, before report rendering.
# =============================================================================

# ---- dependencies -----------------------------------------------------------
# ggplot2, sf, rnaturalearth, rnaturalearthdata, terra, cowplot and ggspatial
# are declared in DESCRIPTION under Imports. plotbiomes is only a Suggests entry
# and is not checked up front, so a missing plotbiomes cannot stop the package
# from loading. Instead, the Whittaker panel is skipped: the per-figure tryCatch
# in generate_report_plots() catches the error and writes biomes.error.txt.


# =============================================================================
# UTF-8-SAFE PNG DEVICE
# =============================================================================
# On Windows, the default device grDevices::png() draws text through GDI, which
# reads the UTF-8 bytes of non-ASCII characters, e.g., ®, °, ±, μ, as
# Windows-1252. "Pendant®" then comes out as "PendantÂ®". ggsave() therefore
# uses a UTF-8-aware device instead.
#
# Preference order:
#   1. ragg::agg_png (preferred: fast, UTF-8 native, no system dependencies).
#   2. grDevices::png with type = "cairo" (fallback: R 4.0+ on Windows bundles
#      Cairo, which handles UTF-8 cleanly).
# The device is resolved once per session. If ragg is not installed and Cairo is
# not available either, the base png() is used and a warning is given once. The
# plot still renders, but non-ASCII text comes out garbled on Windows.
.resolve_utf8_png_device <- function() {
  if (requireNamespace("ragg", quietly = TRUE)) return(ragg::agg_png)
  caps <- tryCatch(capabilities(), error = function(e) character(0))
  if (isTRUE(unname(caps["cairo"]))) {
    return(function(filename, ...) grDevices::png(filename,
                                                     type = "cairo", ...))
  }
  warning("No UTF-8-safe PNG device available (ragg absent AND Cairo ",
          "not compiled into R). High-bit characters in plot titles/",
          "labels may mojibake on Windows. Install ragg: ",
          "install.packages('ragg').", call. = FALSE)
  grDevices::png
}
# The device is looked up the first time it is needed and kept in .plot_env, not
# when the package is built, because that would store the build machine's choice
# in the installed package, e.g., a reference to ragg. Any "no UTF-8 device"
# warning is raised at that first use too. Where possible the function returned
# is the device itself, i.e., ragg::agg_png or grDevices::png. ggplot2::ggsave()
# inspects the arguments of the device, and a generic wrapper with a (filename,
# ...) signature makes it mis-size some plots, which shows up as "Viewport has
# zero dimension(s)". The Cairo fallback above is still such a wrapper. Call
# sites use `device = .utf8_png_device()`.
.utf8_png_device <- function() {
  if (is.null(.plot_env$png_device)) {
    .plot_env$png_device <- .resolve_utf8_png_device()
  }
  .plot_env$png_device
}


# =============================================================================
# REFERENCE-DATA CACHE
# =============================================================================
# The Natural Earth polygons, the coastline, the Whittaker biomes raster and the
# background scatter of 10,000 points (used in the biomes plot) are the same for
# every dataset. They are kept in an environment that lives as long as the R
# session (like .geo_env in validate_geo.R), so the first dataset loads them and
# the others reuse them. Rebuilding them for each dataset was the largest cost
# of
# the plot step in a batch of about 75 datasets.
.plot_env <- new.env(parent = emptyenv())

#' Drop every cached plot asset. Exposed so a Shiny server function can
#' clear the cache on session teardown, or a test can ensure a fresh
#' load. The cache is opportunistic: callers populate it lazily, so
#' clearing simply means the next call pays the load again.
#' @export
clear_plot_cache <- function() {
  rm(list = ls(envir = .plot_env), envir = .plot_env)
  invisible(NULL)
}

#' Filled country polygons used as the land layer of the maps and for the biomes
#' background points. plot_map() hides the country borders (colour = NA);
#' plot_geo_advisory() draws them in light grey.
#' @noRd
.get_world_land <- function() {
  if (is.null(.plot_env$world_land)) {
    .plot_env$world_land <- rnaturalearth::ne_countries(
      scale = "medium", returnclass = "sf"
    )
  }
  .plot_env$world_land
}

#' Coastline geometry (MULTILINESTRING). Returns NULL on offline failure;
#' callers that draw the coastline guard for that case.
#' @noRd
.get_coastline <- function() {
  if (!exists("coastline", envir = .plot_env)) {
    .plot_env$coastline <- tryCatch(
      rnaturalearth::ne_coastline(scale = "medium", returnclass = "sf"),
      error = function(e) NULL
    )
  }
  .plot_env$coastline
}

#' Whittaker temperature/precipitation raster from plotbiomes::temp_pp.tif.
#' @noRd
.get_biomes_raster <- function() {
  if (is.null(.plot_env$biomes_raster)) {
    path <- system.file("extdata", "temp_pp.tif", package = "plotbiomes")
    r <- terra::rast(path)
    names(r) <- c("temperature", "precipitation")
    .plot_env$biomes_raster <- r
  }
  .plot_env$biomes_raster
}

#' Temperature and precipitation read from the biomes raster at 10,000 random
#' points on land (Antarctica excluded), drawn with seed 42 so they are the same
#' on every run. They do not depend on the dataset, so they are extracted once
#' and reused, which saves 10,000 raster extractions for each later dataset.
#' @noRd
.get_biomes_bg_extract <- function() {
  if (is.null(.plot_env$biomes_bg_extract)) {
    world   <- .get_world_land()
    world   <- world[world$name != "Antarctica", ]
    # Save .Random.seed and restore it afterwards, so that filling the cache
    # does not change the caller's random number state. set.seed() below assigns
    # a fresh seed whether or not one existed, so the restore either reassigns
    # the saved value or removes the variable that was created.
    has_seed <- exists(".Random.seed", envir = .GlobalEnv)
    old_seed <- if (has_seed) get(".Random.seed", envir = .GlobalEnv) else NULL
    on.exit(
      if (has_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv)
      else if (exists(".Random.seed", envir = .GlobalEnv))
        rm(".Random.seed", envir = .GlobalEnv),
      add = TRUE
    )
    set.seed(42L)
    bg_pts  <- sf::st_sample(world, size = 10000, type = "random")
    bg_vect <- terra::vect(bg_pts)
    bg_ext  <- terra::extract(.get_biomes_raster(), bg_vect, ID = FALSE)
    bg_ext$temperature   <- bg_ext$temperature   / 10
    bg_ext$precipitation <- bg_ext$precipitation / 10
    .plot_env$biomes_bg_extract <- bg_ext
  }
  .plot_env$biomes_bg_extract
}


# =============================================================================
# COORDINATE COERCION (shared by plot_map / plot_leaflet_map / plot_biomes)
# =============================================================================
# These three plot functions need the same coercion. as.numeric() on a factor
# returns the level indices instead of the values, so the columns go through
# as.character() first. Rows with a missing coordinate are then dropped.

#' Coerce LONGITUDE/LATITUDE to numeric and drop rows with missing coords.
#'
#' @param metadata  METADATA data.frame.
#' @param fail_msg  Optional error message - when supplied and zero rows
#'                  survive, stops with this message. NULL returns an
#'                  empty metadata frame (caller decides how to handle).
#' @noRd
.coerce_coords <- function(metadata, fail_msg = NULL) {
  metadata$LONGITUDE <- as.numeric(as.character(metadata$LONGITUDE))
  metadata$LATITUDE  <- as.numeric(as.character(metadata$LATITUDE))
  metadata <- metadata[!is.na(metadata$LONGITUDE) &
                       !is.na(metadata$LATITUDE), ]
  if (nrow(metadata) == 0 && !is.null(fail_msg)) stop(fail_msg)
  metadata
}


# =============================================================================
# DEVICE-LEVEL AGGREGATION (shared by plot_map / plot_leaflet_map)
# =============================================================================
# A TMS-4 logger has 3 thermistors and 1 soil-moisture probe, so it has 4
# Metadata rows but is one physical device at one latitude and longitude.
# Plotting every row as its own dot would give an unreadable overplot on dense
# deployments, e.g., one with 288 rows. The rows are therefore combined per
# unique (LAT, LON), rounded to 6 decimals (about 11 cm), and each device keeps
# a summary of what it measures.
.DEVICE_COORD_PRECISION <- 6L

.device_summary_fields <- c(
  SITE_ID                   = "site_ids",
  LOGGER_TYPE               = "loggers",
  SENSOR_CODE               = "sensor_codes",
  MICROCLIMATE_MEASUREMENT  = "measurements",
  SENSOR_HEIGHT             = "heights",
  COUNTRY_CODE              = "country"
)

#' Collapse duplicate strings, dropping NA/empty, truncating if too many.
#' @noRd
.summarise_uniq <- function(v, max_items = 4L) {
  if (is.null(v)) return(NA_character_)
  u <- unique(stats::na.omit(as.character(v)))
  u <- u[nzchar(u)]
  if (length(u) == 0L) return(NA_character_)
  if (length(u) > max_items) {
    sprintf("%s (+%d more)",
            paste(u[seq_len(max_items)], collapse = ", "),
            length(u) - max_items)
  } else paste(u, collapse = ", ")
}

#' Aggregate METADATA rows to one row per unique (LAT, LON).
#'
#' Expects metadata that has already passed through .coerce_coords(). Returns a
#' data frame with LONGITUDE, LATITUDE, n_sensors (the number of Metadata rows
#' at
#' that location) and one summary column per field in .device_summary_fields,
#' which is NA when the Metadata sheet lacks that field.
#' @noRd
.aggregate_devices <- function(metadata) {
  if (nrow(metadata) == 0L) {
    return(data.frame(LONGITUDE = numeric(0), LATITUDE = numeric(0),
                      n_sensors = integer(0), stringsAsFactors = FALSE))
  }
  lon_r <- round(metadata$LONGITUDE, .DEVICE_COORD_PRECISION)
  lat_r <- round(metadata$LATITUDE,  .DEVICE_COORD_PRECISION)
  key   <- paste(lon_r, lat_r, sep = "|")
  # Preserve submission order: first occurrence of each key drives row order.
  key_order <- unique(key)
  idx   <- split(seq_len(nrow(metadata)), factor(key, levels = key_order))

  rows <- lapply(idx, function(ii) {
    df <- metadata[ii, , drop = FALSE]
    out <- data.frame(
      LONGITUDE = lon_r[ii[1L]],
      LATITUDE  = lat_r[ii[1L]],
      n_sensors = nrow(df),
      stringsAsFactors = FALSE
    )
    for (col in names(.device_summary_fields)) {
      out[[.device_summary_fields[[col]]]] <-
        if (col %in% names(df)) .summarise_uniq(df[[col]]) else NA_character_
    }
    out
  })
  do.call(rbind, rows)
}

#' Point size for devices with n_sensors sensors: base * sqrt(n_sensors), at
#' most
#' cap. The square root stops devices with many sensors from getting much larger
#' points than devices with a few.
#' @noRd
.device_size <- function(n_sensors, base = 2.5, cap = 7) {
  pmin(cap, base * sqrt(n_sensors))
}

# plot_map() renders at 17cm x 10cm (set in generate_report_plots). Bottom
# panels occupy 50%x50% slots -> 8.5cm x 5cm each -> width/height = 1.7.
# Used for extent padding so the rendered panels fill their cowplot slots.
.BOTTOM_PANEL_ASPECT <- 17 / 10

# Thresholds for a "global-scale" dataset: sensors that span more than 60
# degrees of longitude or more than 30 degrees of latitude. For such a dataset
# the continental and dataset bottom panels would only be smaller copies of the
# global view, with a footprint rectangle too small to see. The Robinson world
# map is therefore drawn over the full canvas instead.
.GLOBAL_LON_SPAN_THRESHOLD <- 60
.GLOBAL_LAT_SPAN_THRESHOLD <- 30


# =============================================================================
# EXTENT UTILITIES (dateline-wrap, polar clip, aspect padding, min-rect)
# =============================================================================

#' Detect a longitude span that only looks wide because range() goes the long
#' way
#' round the dateline (e.g., sites at 179 and -179 give a span of 358, not 2).
#' If the span is over 180 and adding 360 to the negative longitudes makes it
#' smaller, the shifted longitudes and their range (0 to 360) are returned, with
#' wrapped = TRUE.
#' @noRd
.dateline_safe_lon_range <- function(lon) {
  r <- range(lon)
  if (diff(r) <= 180) return(list(lon = lon, range = r, wrapped = FALSE))
  shifted <- ifelse(lon < 0, lon + 360, lon)
  r_shift <- range(shifted)
  if (diff(r_shift) < diff(r)) {
    list(lon = shifted, range = r_shift, wrapped = TRUE)
  } else {
    list(lon = lon, range = r, wrapped = FALSE)
  }
}

#' Pad (xlim, ylim) so the rendered panel's pixel width/height ratio
#' matches target_ratio. coord_sf() applies latitude compression when
#' its CRS is lat/lon (1deg lon ≈ cos(lat) * 1deg lat in screen width),
#' so we scale the degree-space target by 1/cos(lat_mid) to produce the
#' intended pixel aspect. Keeps data centred. Clips lat to [-90, 90].
#' @noRd
.pad_to_aspect <- function(xlim, ylim, target_ratio,
                           lat_lim = c(-90, 90),
                           max_lon_span = 360) {
  w <- diff(xlim); h <- diff(ylim)
  if (!is.finite(w) || !is.finite(h) || h <= 0 || w <= 0) {
    return(list(xlim = xlim, ylim = ylim))
  }
  lat_mid <- mean(ylim)
  cos_lat <- max(cos(lat_mid * pi / 180), 0.05)     # guard near the poles
  degree_target <- target_ratio / cos_lat           # lat-compensated
  cur_ratio <- w / h
  if (cur_ratio < degree_target) {
    # too tall -> widen x
    want_w <- h * degree_target
    pad <- (want_w - w) / 2
    xlim <- c(xlim[1] - pad, xlim[2] + pad)
  } else {
    # too wide -> heighten y
    want_h <- w / degree_target
    pad <- (want_h - h) / 2
    ylim <- c(ylim[1] - pad, ylim[2] + pad)
  }
  # Keep the latitude within lat_lim. The part cut off at one end is added at
  # the
  # other end (as far as lat_lim allows), so the panel keeps its height.
  if (ylim[1] < lat_lim[1]) {
    deficit <- lat_lim[1] - ylim[1]
    ylim[1] <- lat_lim[1]; ylim[2] <- min(lat_lim[2], ylim[2] + deficit)
  }
  if (ylim[2] > lat_lim[2]) {
    excess  <- ylim[2] - lat_lim[2]
    ylim[2] <- lat_lim[2]; ylim[1] <- max(lat_lim[1], ylim[1] - excess)
  }
  # If latitude got clipped AFTER padding, re-shrink x to preserve
  # target ratio centred on the data (using the lat-compensated
  # degree_target computed above).
  new_h <- diff(ylim)
  x_mid <- mean(xlim)
  xlim  <- c(x_mid - new_h * degree_target / 2,
             x_mid + new_h * degree_target / 2)
  # Clamp lon span (no wrapping here - caller decides).
  if (diff(xlim) > max_lon_span) {
    x_mid <- mean(xlim)
    xlim  <- c(x_mid - max_lon_span / 2, x_mid + max_lon_span / 2)
  }
  list(xlim = xlim, ylim = ylim)
}

#' Ensure a rectangle is visible in its parent panel by inflating it to a
#' minimum fraction of panel span. Prevents the red "zoom-footprint" rect
#' from vanishing to a single pixel on tightly-clustered datasets.
#' @noRd
.inflate_rect <- function(rect, xlim, ylim, min_frac = 0.02) {
  min_w <- diff(xlim) * min_frac
  min_h <- diff(ylim) * min_frac
  w <- rect$xmax - rect$xmin
  h <- rect$ymax - rect$ymin
  if (w < min_w) {
    pad <- (min_w - w) / 2
    rect$xmin <- rect$xmin - pad; rect$xmax <- rect$xmax + pad
  }
  if (h < min_h) {
    pad <- (min_h - h) / 2
    rect$ymin <- rect$ymin - pad; rect$ymax <- rect$ymax + pad
  }
  rect
}


# =============================================================================
# 1. MAP - global Robinson + continental + dataset with sensor locations
# =============================================================================

#' Sensor location map - three zoom levels, coastlines only (no country borders).
#'
#' Composite layout:
#'   - Top (full width, 50% height): Robinson world projection (same on
#'     every dataset), without a footprint rectangle.
#'   - Bottom-left (50% x 50%): continental/regional view with scale bar
#'     and a red rectangle marking the dataset footprint.
#'   - Bottom-right (50% x 50%): dataset-scale view with scale bar, tight
#'     fit to sensors.
#'
#' A dataset that spans more than 60 degrees of longitude or 30 degrees of
#' latitude gets only the Robinson world map, over the full canvas.
#'
#' Sensors are combined into "devices" (one per unique latitude and longitude),
#' so a TMS-4 with 4 Metadata rows is drawn as one point, not four overplotted
#' ones. The point size grows with the square root of the number of sensors.
#'
#' No political borders are drawn, only coastlines, because borders can be
#' misleading near disputed areas and are not relevant to ecological
#' microclimate data.
#'
#' @param metadata  METADATA data.frame from assembled DATA.
#' @return          A ggplot object (assembled via cowplot).
#' @noRd
plot_map <- function(metadata) {

  # --- Reference geometry (session-cached) ---
  world_land <- .get_world_land()
  coast      <- .get_coastline()

  # --- Coerce + aggregate to devices ---
  metadata <- .coerce_coords(metadata, fail_msg = "No valid coordinates to plot")
  devices  <- .aggregate_devices(metadata)
  devices$.pt_size <- .device_size(devices$n_sensors)

  dev_sf <- sf::st_as_sf(devices,
                          coords = c("LONGITUDE", "LATITUDE"),
                          crs = 4326)

  # --- Extents (dateline-aware) ---
  lon_fix   <- .dateline_safe_lon_range(devices$LONGITUDE)
  lon_range <- lon_fix$range
  lat_range <- range(devices$LATITUDE)
  lon_span  <- diff(lon_range)
  lat_span  <- diff(lat_range)

  # Global-scale short-circuit: skip the bottom panels and render a single
  # full-canvas Robinson map. Avoids the degenerate continental + dataset
  # zoom where both panels just show the whole world.
  if (lon_span > .GLOBAL_LON_SPAN_THRESHOLD ||
      lat_span > .GLOBAL_LAT_SPAN_THRESHOLD) {
    return(
      ggplot2::ggplot() +
        ggplot2::geom_sf(data = world_land, fill = "#E8E5DA", colour = NA) +
        (if (!is.null(coast))
           ggplot2::geom_sf(data = coast, colour = "grey45", linewidth = 0.2)
         else NULL) +
        ggplot2::geom_sf(data = dev_sf, colour = "#0471DB",
                         size = .device_size(devices$n_sensors,
                                              base = 2.5, cap = 5.5),
                         alpha = 0.9) +
        ggplot2::coord_sf(crs = "ESRI:54030", expand = FALSE) +
        ggplot2::theme_void() +
        ggplot2::theme(
          panel.background = ggplot2::element_rect(fill = "white", colour = NA),
          plot.background  = ggplot2::element_rect(fill = "white", colour = NA),
          plot.margin      = ggplot2::margin(0, 0, 0, 0)
        )
    )
  }

  # Dataset-scale: at least 2deg buffer, or 30% of span.
  lon_buf_d <- max(2, lon_span * 0.3)
  lat_buf_d <- max(2, lat_span * 0.3)
  xlim_d <- c(lon_range[1] - lon_buf_d, lon_range[2] + lon_buf_d)
  ylim_d <- c(max( -90, lat_range[1] - lat_buf_d),
              min(  90, lat_range[2] + lat_buf_d))

  # Continental-scale: ~5x the data extent with a 20deg minimum span.
  lon_mid <- mean(lon_range)
  lat_mid <- mean(lat_range)
  lon_half_c <- max(10, lon_span * 2.5)
  lat_half_c <- max(10, lat_span * 2.5)
  xlim_c <- c(lon_mid - lon_half_c, lon_mid + lon_half_c)
  ylim_c <- c(max( -90, lat_mid - lat_half_c),
              min(  90, lat_mid + lat_half_c))

  # Pad extents so each panel fills its cowplot slot edge-to-edge. Slot
  # aspect = .BOTTOM_PANEL_ASPECT (defined against the report's 17x10 cm
  # canvas: two 8.5x5 cm slots -> 1.7:1 each). Without padding, ggplot2
  # preserves the data's geographic aspect and shrinks the rendered panel,
  # leaving asymmetric whitespace between the two bottom panels.
  pad_d <- .pad_to_aspect(xlim_d, ylim_d, target_ratio = .BOTTOM_PANEL_ASPECT)
  pad_c <- .pad_to_aspect(xlim_c, ylim_c, target_ratio = .BOTTOM_PANEL_ASPECT)
  xlim_d <- pad_d$xlim; ylim_d <- pad_d$ylim
  xlim_c <- pad_c$xlim; ylim_c <- pad_c$ylim

  # --- Panel builder (coastlines-only, scale bar optional) ---
  make_panel <- function(xlim, ylim, sensors = TRUE,
                         border_rect = NULL, scale_bar = FALSE,
                         points_sf = dev_sf, sizes = devices$.pt_size) {
    p <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = world_land, fill = "#E8E5DA",
                       colour = NA)
    if (!is.null(coast)) {
      p <- p + ggplot2::geom_sf(data = coast, colour = "grey45",
                                linewidth = 0.2)
    }
    if (!is.null(border_rect)) {
      rect <- .inflate_rect(border_rect, xlim, ylim, min_frac = 0.025)
      p <- p + ggplot2::geom_rect(
        data = rect,
        ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
        fill = NA, colour = "#D62828", linewidth = 0.6
      )
    }
    if (sensors) {
      p <- p + ggplot2::geom_sf(data = points_sf, colour = "#0471DB",
                                size = sizes, alpha = 0.8)
    }
    if (scale_bar) {
      # ggspatial emits a draw-time "Scale varies by more than 10%" warning
      # on any continental-scale panel (longitude compresses with latitude -
      # expected). The scale renders at the panel's centre latitude, which
      # is the right reference for a coastline-level sanity check.
      p <- p + ggspatial::annotation_scale(
        location = "br", width_hint = 0.25,
        height = grid::unit(0.18, "cm"),
        text_cex = 0.65, pad_x = grid::unit(0.15, "cm"),
        pad_y = grid::unit(0.15, "cm")
      )
    }
    p +
      ggplot2::coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
      ggplot2::theme_void() +
      ggplot2::theme(
        panel.background = ggplot2::element_rect(fill = "#D6EAF8", colour = NA),
        panel.border     = ggplot2::element_rect(colour = "grey40",
                                                  fill = NA, linewidth = 0.4),
        plot.margin      = ggplot2::margin(0, 0, 0, 0)
      )
  }

  # --- Bottom panels (continental + dataset) ---
  p_dataset <- make_panel(xlim_d, ylim_d, scale_bar = TRUE)
  rect_dataset <- data.frame(xmin = xlim_d[1], xmax = xlim_d[2],
                             ymin = ylim_d[1], ymax = ylim_d[2])
  p_continent <- make_panel(xlim_c, ylim_c,
                             border_rect = rect_dataset,
                             scale_bar = TRUE,
                             sizes = pmin(devices$.pt_size, 2.2))

  # --- Global Robinson panel ---
  # Same projection on every dataset (Robinson, ESRI:54030). No zoom rect
  # here - the continental panel already marks dataset position.
  p_global <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = world_land, fill = "#E8E5DA", colour = NA) +
    (if (!is.null(coast))
       ggplot2::geom_sf(data = coast, colour = "grey45", linewidth = 0.2)
     else NULL) +
    ggplot2::geom_sf(data = dev_sf, colour = "#0471DB",
                     size = .device_size(devices$n_sensors,
                                          base = 2.0, cap = 4.5),
                     alpha = 0.9) +
    ggplot2::coord_sf(crs = "ESRI:54030", expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.background  = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin      = ggplot2::margin(0, 0, 0, 0)
    )

  # --- Composite (top: global 100% width × 50% height; bottom: 50/50 split) ---
  cowplot::ggdraw() +
    cowplot::draw_plot(p_global,    x = 0.00, y = 0.50, width = 1.00, height = 0.50) +
    cowplot::draw_plot(p_continent, x = 0.00, y = 0.00, width = 0.50, height = 0.50) +
    cowplot::draw_plot(p_dataset,   x = 0.50, y = 0.00, width = 0.50, height = 0.50)
}


#' Advisory map: the sites, with the geolocation-flagged ones called out.
#'
#' The PDF report's site map (section 3) shows where the data is, but not which
#' point a geolocation advisory is about. This map draws every site in grey and
#' the rows flagged by a geolocation check in one colour per check, so the
#' flagged rows can be found next to the advisory text. It is only made when the
#' option mebr.report_geo_advisory_map is TRUE. The default is FALSE; see
#' phase_report() in phases.R.
#'
#' It follows validate_geo() closely, because any difference would give a map
#' that contradicts the advisory text next to it:
#'   * The sheet is the one validate_geo() used (its `data_sheet` attribute), which is not Metadata when another sheet carries coordinates.
#'   * Coordinates are reprojected under the same condition as in validate_geo(): the declared EPSG is not 4326 and the CRS plausibility check passed. The checks ran on WGS84 values, while the sheet still holds projected metres. Without the reprojection, every point would fall outside the latitude/longitude range and the map would be empty.
#'   * Coordinates are drawn as submitted, never corrected for a swap, because the advisory text describes the positions as submitted.
#'
#' @param sheet      The coordinate sheet validate_geo used.
#' @param geo_result One dataset's validate_geo result (carrying its attributes).
#' @return A ggplot, or NULL when there is nothing plottable (no coordinates in
#'   range, or no flagged row to call out).
#' @keywords internal
#' @noRd
plot_geo_advisory <- function(sheet, geo_result) {
  if (is.null(sheet) || !is.data.frame(sheet) || !nrow(sheet)) return(NULL)
  # validate_geo addresses these columns by their exact names, so match that.
  lat_col <- "Latitude"; lon_col <- "Longitude"
  if (!all(c(lat_col, lon_col) %in% names(sheet))) return(NULL)

  df <- sheet
  df$.row_id <- seq_len(nrow(df))
  df[[lat_col]] <- suppressWarnings(as.numeric(as.character(df[[lat_col]])))
  df[[lon_col]] <- suppressWarnings(as.numeric(as.character(df[[lon_col]])))

  # Mirror validate_geo's reprojection gate (see the function comment above).
  epsg <- attr(geo_result, "epsg")
  crs_ok <- !is.null(geo_result$crs_plausibility) &&
            identical(geo_result$crs_plausibility$status, "pass")
  if (!is.null(epsg) && !is.na(epsg) && epsg != 4326L && crs_ok) {
    canon <- tryCatch(canonicalise_geo_coords(
      metadata = df, epsg = epsg, identifier = NULL,
      lat_col = lat_col, lon_col = lon_col,
      sheet_label = attr(geo_result, "data_sheet") %||% NA_character_),
      error = function(e) NULL)
    if (!is.null(canon) && is.data.frame(canon$metadata)) df <- canon$metadata
  }

  # Classify each row by the check that flagged it. Range first: those are the
  # rows most likely to be un-plottable, and they are exactly what the advisory
  # is about, so they must be counted even when they cannot be drawn.
  df$issue <- "OK"
  rng <- geo_result$range
  if (!is.null(rng) && identical(rng$status, "flag")) {
    ri  <- rng$issues
    bad <- unique(c(ri$missing$lat_na_rows, ri$missing$lon_na_rows,
                    ri$out_of_range$lat_rows, ri$out_of_range$lon_rows,
                    ri$zero_zero$rows))
    df$issue[df$.row_id %in% bad] <- "Out of range"
  }
  cm <- geo_result$country_match
  if (!is.null(cm) && identical(cm$status, "flag"))
    df$issue[df$.row_id %in% cm$outside_rows & df$issue == "OK"] <- "Outside declared country"
  so <- geo_result$spatial_outliers
  if (!is.null(so) && identical(so$status, "flag"))
    df$issue[df$.row_id %in% so$issues$outliers$rows & df$issue == "OK"] <- "Spatial outlier"
  sw <- geo_result$latlon_swap
  if (!is.null(sw) && identical(sw$status, "flag"))
    df$issue[df$issue == "OK"] <- "Fits only when swapped"

  n_flagged <- sum(df$issue != "OK")
  if (n_flagged == 0L) return(NULL)   # nothing to call out; section 7 stays text

  # Only rows that can actually be placed are drawn. Some flagged rows (missing
  # or out-of-range coordinates) cannot be, so the caption says so rather than
  # letting the map imply the advisory covers fewer sites than it does.
  plt <- df[!is.na(df[[lat_col]]) & !is.na(df[[lon_col]]) &
            abs(df[[lat_col]]) <= 90 & abs(df[[lon_col]]) <= 180, , drop = FALSE]
  if (!nrow(plt)) return(NULL)
  n_undrawn <- n_flagged - sum(plt$issue != "OK")

  ok  <- plt[plt$issue == "OK", , drop = FALSE]
  bad <- plt[plt$issue != "OK", , drop = FALSE]
  bad$issue <- factor(bad$issue)
  pal <- c("Out of range" = "#C0392B", "Outside declared country" = "#E67E22",
           "Spatial outlier" = "#8E44AD", "Fits only when swapped" = "#2980B9")

  world <- tryCatch(.get_world_land(), error = function(e) NULL)
  p <- ggplot2::ggplot()
  if (!is.null(world))
    p <- p + ggplot2::geom_sf(data = world, fill = "grey93", colour = "grey75",
                              linewidth = 0.2)
  if (nrow(ok))
    p <- p + ggplot2::geom_point(
      data = ok, ggplot2::aes(x = .data[[lon_col]], y = .data[[lat_col]]),
      colour = "grey55", size = 1.4, alpha = 0.65)
  p <- p + ggplot2::geom_point(
      data = bad, ggplot2::aes(x = .data[[lon_col]], y = .data[[lat_col]],
                               colour = .data$issue),
      size = 2.6, alpha = 0.95) +
    ggplot2::scale_colour_manual(values = pal, drop = TRUE, name = NULL)

  # Frame on the flagged points (with the other sites for context), not the world:
  # a single bad point in an otherwise tight dataset is invisible at world scale.
  xr <- range(plt[[lon_col]], na.rm = TRUE); yr <- range(plt[[lat_col]], na.rm = TRUE)
  padx <- max(diff(xr) * 0.25, 2); pady <- max(diff(yr) * 0.25, 2)
  xlim <- c(max(xr[1] - padx, -180), min(xr[2] + padx, 180))
  ylim <- c(max(yr[1] - pady,  -90), min(yr[2] + pady,  90))
  p <- p +
    # The breaks are given explicitly instead of with n.breaks, because
    # coord_sf() builds its own graticule and ignores the number of breaks of a
    # scale, but it does follow an explicit break vector. Otherwise, on a tight
    # extent there would be a label every half degree and the labels would run
    # together (e.g., "2.5 E3.0 E3.5 E...").
    ggplot2::scale_x_continuous(breaks = pretty(xlim, n = 4)) +
    ggplot2::scale_y_continuous(breaks = pretty(ylim, n = 5)) +
    ggplot2::coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::labs(
      x = NULL, y = NULL,
      subtitle = sprintf("%d of %d site rows flagged%s", n_flagged, nrow(df),
        if (n_undrawn > 0L)
          sprintf("; %d cannot be placed on a map and are not shown", n_undrawn)
        else "")) +
    ggplot2::theme_minimal(base_size = 9) +
    ggplot2::theme(legend.position = "bottom",
                   plot.subtitle = ggplot2::element_text(size = 8, colour = "grey30"),
                   panel.grid = ggplot2::element_line(colour = "grey92", linewidth = 0.2))
  p
}


#' Interactive leaflet map of sensor locations.
#'
#' Markers are combined per unique (LAT, LON) "device" (a TMS-4 with 4 Metadata
#' rows becomes one marker). Overlapping markers collapse into cluster bubbles
#' that expand on zoom. A layer control offers three basemaps: CartoDB Voyager
#' (the default), CartoDB Positron and OpenTopoMap.
#'
#' @param metadata    METADATA data.frame from assembled DATA.
#' @param output_path Path for the HTML file.
#' @param identifier  Dataset identifier (for the title).
#' @return The output path (invisibly), or NA (invisibly, with a warning) when
#'   the folder cannot be created or the write fails.
#' @noRd
plot_leaflet_map <- function(metadata, output_path, identifier = "unknown") {

  metadata <- .coerce_coords(metadata,
                             fail_msg = "No valid coordinates for leaflet map")
  devices  <- .aggregate_devices(metadata)

  # Per-field render helper for popup lines - skip rows whose value is NA.
  .row <- function(label, value) {
    if (is.null(value) || is.na(value) || !nzchar(value)) return("")
    sprintf("<b>%s:</b> %s<br>", label, value)
  }

  popup_text <- vapply(seq_len(nrow(devices)), function(i) {
    d <- devices[i, , drop = FALSE]
    paste0(
      .row("Site",           d$site_ids),
      .row("Country",        d$country),
      .row("Logger",         d$loggers),
      .row("Sensor code",    d$sensor_codes),
      .row("Measurements",   d$measurements),
      .row("Heights (cm)",   d$heights),
      sprintf("<b>Sensors at this device:</b> %d<br>", d$n_sensors),
      sprintf("<b>Coords:</b> %.5f, %.5f",
              d$LATITUDE, d$LONGITUDE)
    )
  }, character(1))

  label_text <- vapply(seq_len(nrow(devices)), function(i) {
    d <- devices[i, , drop = FALSE]
    site <- if (!is.na(d$site_ids)) d$site_ids else
            sprintf("%.4f, %.4f", d$LATITUDE, d$LONGITUDE)
    sprintf("%s (%d sensor%s)", site, d$n_sensors,
            if (d$n_sensors == 1L) "" else "s")
  }, character(1))

  # Why these basemaps: the map tiles of OpenStreetMap.Mapnik, Esri.WorldImagery
  # and Esri.WorldTopoMap check the HTTP Referer, which is missing when the HTML
  # file is opened from disk (file://), the usual way curators open it. OSM then
  # answers "403 Access blocked, Referer is required by tile usage policy".
  # CartoDB and OpenTopoMap are the remaining major free providers that serve
  # requests without a Referer, and the three basemaps used here cover the whole
  # world.
  m <- leaflet::leaflet(devices) |>
    leaflet::addProviderTiles("CartoDB.Voyager",
                              group = "CartoDB Voyager") |>
    leaflet::addProviderTiles("CartoDB.Positron",
                              group = "CartoDB Positron (light)") |>
    leaflet::addProviderTiles("OpenTopoMap",
                              group = "OpenTopoMap (terrain)") |>
    leaflet::addCircleMarkers(
      lat = ~LATITUDE, lng = ~LONGITUDE,
      radius = pmin(14, 5 + sqrt(devices$n_sensors) * 1.5),
      color = "#0F3D6E", weight = 1,
      fillColor = "#0471DB", fillOpacity = 0.8,
      popup = popup_text, label = label_text,
      clusterOptions = leaflet::markerClusterOptions(
        showCoverageOnHover = FALSE,
        spiderfyOnMaxZoom   = TRUE,
        disableClusteringAtZoom = 12
      )
    ) |>
    leaflet::addLayersControl(
      baseGroups = c("CartoDB Voyager",
                     "CartoDB Positron (light)",
                     "OpenTopoMap (terrain)"),
      options = leaflet::layersControlOptions(collapsed = FALSE)
    ) |>
    leaflet::addScaleBar(position = "bottomleft",
                         options = leaflet::scaleBarOptions(imperial = FALSE))

  # The output folder is created again right before the write, because the
  # dir.create() in generate_report_plots() can fail silently (e.g., under
  # OneDrive sync, antivirus software or Windows path quirks). The
  # non-interactive guards below stop the htmlwidgets, htmltools and pandoc
  # chain from asking "Cannot find directory - Would you like to create a new
  # directory?", which would hang a batch run.
  out_dir <- dirname(output_path)
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  }
  if (!dir.exists(out_dir)) {
    warning(sprintf(
      "[plot_leaflet_map] cannot create output dir '%s' - skipping map.html",
      out_dir))
    return(invisible(NA_character_))
  }
  # Save current options + restore on exit so we don't leak into the
  # rest of the pipeline.
  prev_menu_graphics  <- getOption("menu.graphics")
  prev_R_INTERACTIVE  <- Sys.getenv("R_INTERACTIVE", unset = NA)
  options(menu.graphics = FALSE)
  Sys.setenv(R_INTERACTIVE = "FALSE")
  on.exit({
    options(menu.graphics = prev_menu_graphics)
    if (is.na(prev_R_INTERACTIVE)) Sys.unsetenv("R_INTERACTIVE")
    else Sys.setenv(R_INTERACTIVE = prev_R_INTERACTIVE)
  }, add = TRUE)

  ok <- tryCatch({
    htmlwidgets::saveWidget(
      m,
      file          = normalizePath(output_path, mustWork = FALSE),
      selfcontained = TRUE,
      title         = paste("Sensor map -", identifier))
    TRUE
  }, error = function(e) {
    warning(sprintf("[plot_leaflet_map] saveWidget failed for %s: %s",
                    identifier, conditionMessage(e)))
    FALSE
  })
  if (!isTRUE(ok)) return(invisible(NA_character_))
  invisible(output_path)
}


# =============================================================================
# 2. BIOMES - Whittaker biome diagram with sensor locations
# =============================================================================

#' Whittaker biome plot with sensor locations.
#'
#' @param metadata  METADATA data.frame from assembled DATA.
#' @return          A ggplot object.
#' @noRd
plot_biomes <- function(metadata) {

  # --- Extract temperature/precipitation at sensor locations ---
  # The raster and the background scatter come from the session cache, because
  # they are the same for every dataset: the first call loads them and the later
  # calls only read the cached copy. This saves about 75 raster loads and 75 ×
  # 10k extractions per batch.
  temp_pp <- .get_biomes_raster()

  metadata <- .coerce_coords(metadata)
  pts_sf <- sf::st_as_sf(metadata,
                          coords = c("LONGITUDE", "LATITUDE"),
                          crs = 4326)
  # terra::extract wants a SpatVector or matrix
  pts_vect <- terra::vect(pts_sf)
  ext      <- terra::extract(temp_pp, pts_vect, ID = FALSE)
  ext$temperature   <- ext$temperature / 10
  ext$precipitation <- ext$precipitation / 10

  # Cached background scatter (deterministic seed 42, world land minus
  # Antarctica, 10,000 points). Identical for every dataset.
  bg_ext <- .get_biomes_bg_extract()

  # --- Plot ---
  #   whittaker_base_plot() fails because data() can't find the datasets
  #   in the GitHub-installed plotbiomes package.  Build manually from
  #   namespace-accessible objects instead.
  biomes <- plotbiomes::Whittaker_biomes
  colors <- plotbiomes::Ricklefs_colors

  p <- ggplot2::ggplot() +
    # Filled biome polygons (base layer)
    ggplot2::geom_polygon(data = biomes,
                          ggplot2::aes(x = temp_c, y = precp_cm,
                                       fill = biome, group = biome_id),
                          colour = "gray98", linewidth = 1) +
    ggplot2::scale_fill_manual(name = "Biome",
                               values = colors) +
    # Background scatter (world land in climate space)
    ggplot2::geom_point(data = bg_ext,
                        ggplot2::aes(x = temperature, y = precipitation),
                        size = 0.1, alpha = 0.1) +
    # Biome outlines (transparent fill, visible borders)
    ggplot2::geom_polygon(data = biomes,
                          ggplot2::aes(x = temp_c, y = precp_cm,
                                       group = biome_id),
                          fill = NA, colour = "gray98", linewidth = 1) +
    # Sensor locations ON TOP of outlines
    ggplot2::geom_point(data = ext,
                        ggplot2::aes(x = temperature, y = precipitation),
                        alpha = 0.9, size = 2.5, color = "#0471DB",
                        stroke = 0.3, shape = 21, fill = "#0471DB") +
    ggplot2::lims(y = c(0, 500)) +
    ggplot2::labs(x = "Temperature (\u00B0C)", y = "Precipitation (cm)") +
    ggplot2::theme_bw()

  # Warn if sensor locations are missing from the plot
  n_valid <- sum(!is.na(ext$temperature) & !is.na(ext$precipitation))
  n_total <- nrow(ext)
  if (n_valid == 0) {
    p <- p + ggplot2::labs(caption = sprintf(
      "Warning: no sensor locations plotted - %d point(s) had missing climate data (check coordinates)",
      n_total
    )) + ggplot2::theme(plot.caption = ggplot2::element_text(
      colour = "#D62828", size = 7, hjust = 0))
  } else if (n_valid < n_total) {
    p <- p + ggplot2::labs(caption = sprintf(
      "Note: %d of %d sensor location(s) missing climate data (not shown)",
      n_total - n_valid, n_total
    )) + ggplot2::theme(plot.caption = ggplot2::element_text(
      colour = "#D62828", size = 7, hjust = 0))
  }

  p
}


# =============================================================================
# 3. TYPE - Pie chart of microclimate measurement types
# =============================================================================

#' Microclimate measurement type distribution (pie chart).
#'
#' @param metadata  METADATA data.frame from assembled DATA.
#' @return          A ggplot object.
#' @noRd
plot_type <- function(metadata) {

  df <- as.data.frame(table(metadata$MICROCLIMATE_MEASUREMENT),
                      stringsAsFactors = FALSE)
  names(df) <- c("MICROCLIMATE_MEASUREMENT", "n")
  df$perc   <- df$n / sum(df$n)
  df$labels <- paste0(round(df$perc * 100, 2), "%")

  ggplot2::ggplot(df, ggplot2::aes(x = "", y = perc,
                                    fill = MICROCLIMATE_MEASUREMENT)) +
    ggplot2::geom_col(alpha = 0.5) +
    ggplot2::geom_text(ggplot2::aes(label = labels),
                       position = ggplot2::position_stack(vjust = 0.5),
                       size = 3) +
    ggplot2::coord_polar(theta = "y") +
    ggplot2::scale_fill_viridis_d(labels = function(x) gsub("_", " ", x)) +
    ggplot2::labs(fill = "Microclimate variable") +
    ggplot2::theme_void() +
    ggplot2::theme(
      legend.position  = "bottom",
      legend.text      = ggplot2::element_text(size = 7),
      legend.title     = ggplot2::element_text(size = 8),
      legend.key.size  = ggplot2::unit(0.4, "cm")
    ) +
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2))
}


# =============================================================================
# 4. HEIGHT - Sensor positions on a silhouette landscape
# =============================================================================

# --- Sensor-height background ---
# By default the background is a landscape silhouette, drawn with ggplot layers
# by draw_silhouette() below. It fits any plot width without stretching, and the
# vegetation is drawn at real heights in cm. An external PNG can be used instead
# by passing bg_path = "path/to/image.png" to plot_height().

#' Draw a procedural ecological silhouette as ggplot layers.
#'
#' Returns a list of ggplot layer objects (sky, earth, roots, grass tufts,
#' shrubs, optional trees) that can be added to a height plot. Vegetation
#' is drawn at actual sensor-height coordinates so it doubles as a visual
#' reference, and elements are distributed continuously across the x-axis
#' rather than clustered into discrete grass/shrub/tree columns.
#'
#' @param y_lo    Y-axis lower bound (roots are drawn only below -10 cm, and
#'   their depth scales with it).
#' @param y_hi    Y-axis upper bound (used to scale and clip vegetation).
#' @param avoid_x Numeric vector of x positions where data dots will be
#'                drawn. Shrubs and tree canopies are kept at least
#'                \code{avoid_margin} away from these positions so the
#'                data sits on a clean background.
#' @param avoid_margin Half-width of the keep-clear zone around each
#'                     \code{avoid_x} position (in normalised x units).
#' @param seed    Integer for deterministic positioning across runs.
#' @return A list of ggplot Layer objects.
#' @keywords internal
#' @noRd
draw_silhouette <- function(y_lo, y_hi,
                            avoid_x      = numeric(0),
                            avoid_margin = 0.07,
                            seed         = 42L) {

  # Reject-sample n positions in (xmin, xmax) that stay > margin away
  # from every position in `avoid`. Falls back to plain runif after
  # max_tries to avoid infinite loops if the keep-clear zones cover
  # too much of the axis.
  sample_clear <- function(n, xmin, xmax, avoid, margin, max_tries = 50L) {
    if (length(avoid) == 0) return(stats::runif(n, xmin, xmax))
    out <- numeric(0)
    tries <- 0L
    while (length(out) < n && tries < max_tries) {
      cand <- stats::runif(n * 3, xmin, xmax)
      ok <- vapply(cand, function(x) all(abs(x - avoid) >= margin), logical(1))
      out <- c(out, cand[ok])
      tries <- tries + 1L
    }
    if (length(out) < n) {
      # Fallback: pad with unconstrained samples rather than erroring.
      out <- c(out, stats::runif(n - length(out), xmin, xmax))
    }
    out[seq_len(n)]
  }

  withr_seed <- function(seed, expr) {
    old <- if (exists(".Random.seed", envir = .GlobalEnv))
      get(".Random.seed", envir = .GlobalEnv) else NULL
    on.exit({
      if (is.null(old)) rm(".Random.seed", envir = .GlobalEnv)
      else assign(".Random.seed", old, envir = .GlobalEnv)
    }, add = TRUE)
    set.seed(seed)
    expr
  }

  withr_seed(seed, {
    # --- Muted, desaturated palette: vegetation recedes behind data ---
    col_earth   <- "#D4C4AB"   # pale tan
    col_sky     <- "#E6EFF5"   # very pale blue-grey
    col_root    <- "#6B4F35"   # warm dark brown (roots stand out)
    col_grass   <- "#A8C088"   # pale sage
    col_shrub   <- "#B5C99A"   # soft olive
    col_trunk   <- "#8A6F5C"   # muted bark
    col_canopy  <- "#90A878"   # dusty green
    col_cloud   <- "#FFFFFF"   # white, low alpha

    layers <- list(
      ggplot2::annotate("rect", xmin = -Inf, xmax = Inf,
                        ymin = -Inf, ymax = 0,
                        fill = col_earth, alpha = 0.7),
      ggplot2::annotate("rect", xmin = -Inf, xmax = Inf,
                        ymin = 0, ymax = Inf,
                        fill = col_sky, alpha = 0.6)
    )

    # --- Clouds: 3 wispy ellipse polygons in the upper sky, only if there
    # is enough headroom (y_hi >= 100 cm). Drawn early so they sit behind
    # vegetation and data. ---
    if (y_hi >= 100) {
      n_clouds <- 3
      cx <- stats::runif(n_clouds, 0.1, 0.9)
      cy <- stats::runif(n_clouds, y_hi * 0.65, y_hi * 0.92)
      # Wider than tall - cloud-like proportions
      cw <- stats::runif(n_clouds, 0.10, 0.18)
      ch <- y_hi * stats::runif(n_clouds, 0.04, 0.08)
      cloud_df <- do.call(rbind, lapply(seq_len(n_clouds), function(i) {
        theta <- seq(0, 2 * pi, length.out = 21)
        data.frame(.group = i,
                   .gx = cx[i] + cw[i] / 2 * cos(theta),
                   .gy = cy[i] + ch[i] / 2 * sin(theta))
      }))
      layers <- c(layers, list(
        ggplot2::geom_polygon(
          data = cloud_df,
          mapping = ggplot2::aes(x = .gx, y = .gy, group = .group),
          fill = col_cloud, alpha = 0.6, colour = NA,
          inherit.aes = FALSE
        )
      ))
    }

    # --- Roots: near-vertical rootlets growing straight down from the
    # surface. The x-axis is normalised [0,1] while y is in cm, so on a wide
    # panel with a tall sky a large horizontal jitter reads as steep diagonal
    # "matchsticks". The lean is therefore kept small (they only tilt a
    # little), and each root carries one short lateral rootlet so the result
    # looks organic rather than like a picket fence. ---
    if (y_lo < -10) {
      n_roots <- 11
      rx     <- stats::runif(n_roots, 0.05, 0.95)
      # Depth varies; kept clear of the very bottom so tips don't touch the
      # axis. y_lo is negative, so y_lo*0.75 is the deeper (smaller) bound and
      # must be runif's min - reversed bounds return NaN and nothing draws.
      rdepth <- stats::runif(n_roots, y_lo * 0.75, y_lo * 0.28)
      rlean  <- stats::runif(n_roots, -0.012, 0.012)   # gentle lean only
      # One short lateral rootlet per root, branching about halfway down and
      # angling outward and a little deeper.
      bx0  <- rx + rlean * 0.5
      by0  <- rdepth * 0.5
      bdir <- sample(c(-1, 1), n_roots, replace = TRUE)
      layers <- c(layers, list(
        ggplot2::annotate("segment",
          x = rx, xend = rx + rlean,
          y = 0, yend = rdepth,
          colour = col_root, linewidth = 0.6, alpha = 0.5),
        ggplot2::annotate("segment",
          x = bx0, xend = bx0 + bdir * stats::runif(n_roots, 0.012, 0.022),
          y = by0, yend = by0 + rdepth * stats::runif(n_roots, 0.12, 0.24),
          colour = col_root, linewidth = 0.4, alpha = 0.4)
      ))
    }

    # --- Grass tufts: distributed across the x-axis ---
    n_grass <- 16
    gx  <- stats::runif(n_grass, 0.03, 0.97)
    gh  <- stats::runif(n_grass, 6, 16)        # cm above soil
    grass_df <- do.call(rbind, lapply(seq_len(n_grass), function(i) {
      data.frame(.group = i,
                 .gx = gx[i] + c(-0.005, 0, 0.005),
                 .gy = c(0, gh[i], 0))
    }))
    layers <- c(layers, list(
      ggplot2::geom_polygon(
        data = grass_df,
        mapping = ggplot2::aes(x = .gx, y = .gy, group = .group),
        fill = col_grass, alpha = 0.55, colour = NA,
        inherit.aes = FALSE
      )
    ))

    # --- Shrubs: only if there's room above the grass. Placed away from
    # data-dot x-positions so the dots sit on a clean background. ---
    if (y_hi >= 50) {
      n_shrubs <- 4
      sx <- sample_clear(n_shrubs, 0.08, 0.92, avoid_x, avoid_margin)
      shrub_max <- min(100, y_hi * 0.35)
      sh <- stats::runif(n_shrubs, 35, max(40, shrub_max))
      sw <- stats::runif(n_shrubs, 0.05, 0.09)
      shrub_df <- do.call(rbind, lapply(seq_len(n_shrubs), function(i) {
        theta <- seq(0, 2 * pi, length.out = 17)
        data.frame(.group = i,
                   .gx = sx[i] + sw[i] / 2 * cos(theta),
                   .gy = sh[i] / 2 + sh[i] / 2 * sin(theta))
      }))
      layers <- c(layers, list(
        ggplot2::geom_polygon(
          data = shrub_df,
          mapping = ggplot2::aes(x = .gx, y = .gy, group = .group),
          fill = col_shrub, alpha = 0.4, colour = NA,
          inherit.aes = FALSE
        )
      ))
    }

    # --- Trees: trunk + canopy. Only if y_hi >= 250 cm so they don't
    # dominate short-range plots; canopies clipped below y_hi - 30 to keep
    # headroom for axis labels. Trunks/canopies also avoid data-dot x. ---
    if (y_hi >= 250) {
      n_trees <- 3
      tx <- sample_clear(n_trees, 0.1, 0.9, avoid_x, avoid_margin)
      canopy_top <- stats::runif(n_trees, y_hi * 0.45,
                                  min(y_hi - 30, y_hi * 0.85))
      canopy_diam <- y_hi * 0.18
      trunk_top   <- canopy_top - canopy_diam * 0.55

      layers <- c(layers, list(
        ggplot2::annotate("segment",
                          x = tx, xend = tx, y = 0, yend = trunk_top,
                          colour = col_trunk, linewidth = 1.4, alpha = 0.55)
      ))

      canopy_df <- do.call(rbind, lapply(seq_len(n_trees), function(i) {
        theta <- seq(0, 2 * pi, length.out = 25)
        data.frame(.group = i,
                   .gx = tx[i] + 0.045 * cos(theta),
                   .gy = (canopy_top[i] - canopy_diam / 2) +
                          canopy_diam / 2 * sin(theta))
      }))
      layers <- c(layers, list(
        ggplot2::geom_polygon(
          data = canopy_df,
          mapping = ggplot2::aes(x = .gx, y = .gy, group = .group),
          fill = col_canopy, alpha = 0.45, colour = NA,
          inherit.aes = FALSE
        )
      ))
    }

    layers
  })
}

#' Sensor positions plotted against a landscape silhouette.
#'
#' Y-axis is sensor height in cm relative to the soil surface (negative =
#' buried, positive = aboveground). A grass / shrub / tree silhouette sits
#' behind the data as visual context. A dashed line at y = 0 marks the true
#' soil surface for calibration.
#'
#' Two background modes:
#'   - \code{bg_path = NULL} (default): procedural silhouette drawn with
#'     ggplot geoms (see \code{draw_silhouette}). Always fits the plot.
#'   - \code{bg_path = "path/to/image.png"}: external PNG via
#'     \code{annotation_raster}. Falls back to procedural with a message if
#'     the file or the \code{png} package is missing.
#'
#' @param metadata  METADATA data.frame from assembled DATA.
#' @param bg_path   Optional path to a PNG silhouette. NULL = procedural.
#' @return          A ggplot object.
#' @noRd
plot_height <- function(metadata, bg_path = NULL) {

  df <- metadata
  df$SENSOR_HEIGHT <- suppressWarnings(
    as.numeric(as.character(df$SENSOR_HEIGHT))
  )
  df <- df[!is.na(df$SENSOR_HEIGHT), , drop = FALSE]
  if (nrow(df) == 0) {
    return(
      ggplot2::ggplot() +
        ggplot2::annotate("text", x = 0, y = 0,
                          label = "No SENSOR_HEIGHT values available",
                          size = 4, colour = "grey40") +
        ggplot2::theme_void()
    )
  }

  # --- Aggregate: one row per (variable, height) combination ---
  # One dot per (variable, height) combination; the count is shown as
  # a label next to the dot.
  agg <- aggregate(
    list(n = seq_len(nrow(df))),
    by = list(MICROCLIMATE_MEASUREMENT = df$MICROCLIMATE_MEASUREMENT,
              SENSOR_HEIGHT            = df$SENSOR_HEIGHT),
    FUN = length
  )

  # --- X positions: the variables are spread across [0.15, 0.85] (a single
  # variable sits at 0.5). Dots of one variable share the same x, so each
  # variable forms a vertical column. ---
  vars <- sort(unique(agg$MICROCLIMATE_MEASUREMENT))
  n_vars <- length(vars)
  x_pos <- if (n_vars == 1L) {
    setNames(0.5, vars)
  } else {
    setNames(seq(0.15, 0.85, length.out = n_vars), vars)
  }
  agg$.x <- x_pos[agg$MICROCLIMATE_MEASUREMENT]

  # --- Y-axis range ---
  # Fit to the data with breathing room, but anchor a sensible minimum
  # ceiling so a dataset with only ground-level sensors doesn't render as
  # a flat line. Floor at -60 cm so the soil-surface dashed line has
  # something below it.
  data_max <- max(agg$SENSOR_HEIGHT, na.rm = TRUE)
  data_min <- min(agg$SENSOR_HEIGHT, na.rm = TRUE)
  y_lo <- min(-60, data_min - 20)
  # Headroom for labels above the highest sensor; minimum ceiling 200 cm
  # so the silhouette has room for tree/shrub context.
  y_hi <- max(200, data_max * 1.4 + 50)

  # --- Resolve background mode ---
  # Default = procedural silhouette. PNG path = external image; falls back
  # to procedural with a message on any failure (missing file, missing
  # `png` package, decode error).
  bg_layers <- NULL
  use_png   <- !is.null(bg_path)
  if (use_png) {
    if (!requireNamespace("png", quietly = TRUE)) {
      message("[plot_height] 'png' package not installed - falling back to ",
              "procedural silhouette. Install with install.packages('png').")
    } else if (!file.exists(bg_path)) {
      message(sprintf(
        "[plot_height] Background image not found at '%s' - falling back to procedural silhouette",
        normalizePath(bg_path, mustWork = FALSE)
      ))
    } else {
      bg_raster <- tryCatch(png::readPNG(bg_path), error = function(e) {
        message(sprintf("[plot_height] png::readPNG failed: %s - falling back to procedural",
                        e$message))
        NULL
      })
      if (!is.null(bg_raster)) {
        # Stretch the PNG so its baked-in ground line (assumed at ~55% from
        # the top of the source PNG, i.e. 45% from the bottom) lands at y=0.
        img_height_total <- (y_hi - 0) / 0.55
        img_ymin <- 0 - img_height_total * 0.45
        img_ymax <- 0 + img_height_total * 0.55
        bg_layers <- list(
          ggplot2::annotation_raster(bg_raster,
                                      xmin = 0, xmax = 1,
                                      ymin = img_ymin, ymax = img_ymax,
                                      interpolate = TRUE)
        )
      }
    }
  }
  if (is.null(bg_layers)) {
    # Pass the data-dot x-positions so vegetation avoids them, keeping
    # the dots on a clean background regardless of variable count.
    bg_layers <- draw_silhouette(y_lo, y_hi,
                                 avoid_x = unname(x_pos))
  }

  p <- ggplot2::ggplot(agg, ggplot2::aes(x = .x, y = SENSOR_HEIGHT,
                                          colour = MICROCLIMATE_MEASUREMENT))
  for (layer in bg_layers) p <- p + layer

  # theme_minimal() must be added before the theme() call that sets the
  # backgrounds, otherwise it replaces them. theme_minimal() makes both the
  # panel and the plot background transparent. A transparent PNG embedded in a
  # PDF shows as black in some viewers, which turns the legend and axis labels
  # into black on black. The backgrounds are therefore set to opaque colours
  # below: white for the plot and the sky colour for the panel.
  p <- p + ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = "white", colour = NA),
      # Panel background = sky tone so any area above the silhouette
      # blends with the sky strip drawn by draw_silhouette().
      panel.background = ggplot2::element_rect(fill = "#E6EFF5", colour = NA)
    )

  p <- p +
    # Soil-surface reference line
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed",
                        colour = "#4E342E", linewidth = 0.5) +
    # One dot per (variable, height) combination, sized for visibility
    ggplot2::geom_point(size = 6, alpha = 0.9, stroke = 0.8) +
    # Count label inside each dot (white text on a coloured fill).
    # ggrepel::geom_text_repel() moves apart labels that would otherwise stack
    # on top of each other, and joins each label to its dot with a thin line.
    # Labels stack when several sensors in the same variable column are at close
    # heights, because their dots overlap. The dots stay at their true heights.
    # force = 0.4 keeps the shift small, and min.segment.length = 0 always draws
    # the line, so a label can always be matched to its dot. Plain geom_text()
    # is used if ggrepel is not installed.
    (if (requireNamespace("ggrepel", quietly = TRUE))
        ggrepel::geom_text_repel(
          ggplot2::aes(label = n),
          size = 3, fontface = "bold", colour = "white",
          bg.colour = "black", bg.r = 0.12,    # halo for legibility on light dots
          force = 0.4, min.segment.length = 0,
          segment.colour = "grey40", segment.size = 0.3,
          max.overlaps = Inf, seed = 1L,
          show.legend = FALSE)
      else
        ggplot2::geom_text(
          ggplot2::aes(label = n),
          hjust = 0.5, vjust = 0.5, size = 3, fontface = "bold",
          colour = "white", show.legend = FALSE)) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(y_lo, y_hi),
                             expand = FALSE) +
    ggplot2::scale_y_continuous(
      breaks = function(limits) {
        # Pick breaks that fit the actual y-range so we don't print
        # 5m / 10m labels when the data only goes to 1m.  Includes
        # negative breaks so underground sensors get tick labels.
        all_breaks <- c(-200, -150, -100, -50, 0, 50, 100, 200, 500, 1000)
        all_breaks[all_breaks >= limits[1] & all_breaks <= limits[2]]
      },
      labels = function(x) ifelse(x == 0, "0 (soil)",
                                   ifelse(abs(x) >= 100,
                                          paste0(round(x / 100, 1), " m"),
                                          paste0(x, " cm")))
    ) +
    # The default viridis palette ends in bright yellow, where the white count
    # labels are unreadable. The "mako" option of the same palette family stays
    # dark (from blue through teal to grey-green), and end = 0.85 stops before
    # its very light end, so the white labels stay readable however many
    # categories there are.
    ggplot2::scale_colour_viridis_d(
      name   = "Microclimate variable",
      option = "mako",
      end    = 0.85,
      labels = function(x) gsub("_", " ", x)
    ) +
    ggplot2::labs(
      y = "Sensor height (cm)",
      caption = paste0(
        "Y axis: sensor height relative to the soil surface ",
        "(negative values are below-ground). ",
        "Numbers indicate sensor count at each height \u00d7 variable combination."
      )
    ) +
    ggplot2::theme(
      axis.title.x       = ggplot2::element_blank(),
      axis.text.x        = ggplot2::element_blank(),
      axis.ticks.x       = ggplot2::element_blank(),
      # Smaller y-axis title so it reads as a normal axis label rather
      # than a banner; the explanatory text lives in the caption instead.
      axis.title.y       = ggplot2::element_text(size = 9),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor.x = ggplot2::element_blank(),
      panel.grid.minor.y = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "grey75",
                                                  linetype = "dotted",
                                                  linewidth = 0.3),
      legend.position    = "bottom",
      legend.text        = ggplot2::element_text(size = 8),
      legend.title       = ggplot2::element_text(size = 9),
      plot.caption       = ggplot2::element_text(size = 7, hjust = 0,
                                                  colour = "grey30")
    )

  p
}


# =============================================================================
# 5. TIMESERIES - Line plot faceted by measurement type
# =============================================================================

#' Timeseries figures, one per (measurement, logger type, sensor code).
#'
#' Copies MICROCLIMATE_MEASUREMENT, LOGGER_TYPE and SENSOR_CODE from the
#' Metadata sheet into the timeseries. In the multi-sensor case,
#' RAW_DATA_IDENTIFIER in the timeseries has a _SENSOR_ID suffix that the
#' Metadata sheet does not have, so those rows are matched again without the
#' suffix.
#'
#' @param data_list  Full assembled DATA list (needs $TIMESERIES and $METADATA).
#' @return A list with one figure per combination (see plot_timeseries()).
#' @noRd
# The highest number of distinct RDIs (raw data identifiers) in one plot that
# still gets a legend. With more, the legend would fill the canvas and the
# colours could not be told apart anyway, so the legend is left out and the
# lines keep their different colours.
.TS_LEGEND_MAX_RDI <- 12L

# Pattern for the instruction-text placeholder that some submitters
# leave in SENSOR_CODE ("(e.g. identifier of specific sensors ...)").
# Treated as a missing SENSOR_CODE so the split falls back to
# (MEASUREMENT, LOGGER_TYPE) for that sheet's rows.
.TS_INSTR_PATTERN <- "^[[:space:]]*[(]e[.]g[.]"

#' Turns a text into a slug that is safe to use in a file name. The text is
#' lower-cased and each run of characters other than a-z and 0-9, non-ASCII ones
#' included, becomes a single dash. Dashes at both ends are removed and the
#' result is cut to 40 characters. An empty result becomes "unknown", so
#' ggsave() never gets an invalid file name. Used for the parts of the figure
#' file name after ts_NN_ (ts_NN_<measurement>_<logger>_<code>.png).
#' @keywords internal
#' @noRd
.ts_slugify <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(trimws(x))) return("unknown")
  s <- tolower(trimws(as.character(x)))
  s <- gsub("[^a-z0-9]+", "-", s)
  s <- gsub("(^-+|-+$)", "", s)
  if (!nzchar(s)) "unknown" else substr(s, 1, 40)
}

#' Build the title of one figure from its measurement, logger type, sensor code
#' and number of sensors. A missing or empty part is shown as "(unknown
#' measurement)", "(unknown logger)" or "(any sensor)" instead of being left
#' out.
#' @keywords internal
#' @noRd
.ts_combo_title <- function(measurement, logger_type, sensor_code, n_rdi) {
  m <- if (is.null(measurement) || is.na(measurement) || !nzchar(trimws(measurement)))
         "(unknown measurement)" else trimws(measurement)
  l <- if (is.null(logger_type) || is.na(logger_type) || !nzchar(trimws(logger_type)))
         "(unknown logger)" else trimws(logger_type)
  c <- if (is.null(sensor_code) || is.na(sensor_code) || !nzchar(trimws(sensor_code)))
         "(any sensor)" else trimws(sensor_code)
  rdi_label <- sprintf("n=%d sensor%s", n_rdi, if (n_rdi == 1L) "" else "s")
  # Separated with a middot, not an em-dash: em-dashes are out of the house style
  # for curator-facing text, and a title like "TEMPERATURE - EL-USB 1 - Celsius"
  # reads as a range or a subtraction when the parts are codes and units.
  sprintf("%s \u00b7 %s \u00b7 %s  (%s)", m, l, c, rdi_label)
}

#' Humanise an underscored measurement name for plot labels.
#' "SOIL_TEMPERATURE" -> "Soil temperature"; "RELATIVE_HUMIDITY" -> "Relative humidity".
#' @noRd
.ts_humanise_measurement <- function(x) {
  s <- gsub("[_.]+", " ", as.character(x))
  s <- tolower(trimws(s))
  # Capitalise first letter only (sentence case).
  if (nchar(s) > 0L) paste0(toupper(substr(s, 1L, 1L)), substr(s, 2L, nchar(s)))
  else s
}

#' Build a y-axis label from the UNIT column of METADATA rows belonging to
#' a (measurement, logger_type, sensor_code) combo. When multiple distinct
#' units appear across the combo's RDIs, the label flags the inconsistency
#' so curators notice.
#' @noRd
.ts_y_label <- function(meta, rdis, measurement) {
  mlabel <- .ts_humanise_measurement(measurement)
  if (!("UNIT" %in% names(meta))) return(mlabel)
  u <- unique(trimws(as.character(
    meta$UNIT[meta$RAW_DATA_IDENTIFIER %in% rdis]
  )))
  u <- u[!is.na(u) & nzchar(u) & toupper(u) != "NA"]
  if (length(u) == 0L) return(mlabel)
  if (length(u) == 1L) return(sprintf("%s (%s)", mlabel, u[1L]))
  sprintf("%s (mixed units: %s)", mlabel, paste(u, collapse = ", "))
}

#' Note for the plot subtitle when SOIL_MOISTURE_UNIT_SUSPICIOUS fired on
#' a soil-moisture combo. validate_soil_moisture_unit emits a dataset-level
#' flag (not RDI-scoped), so this applies to every soil-moisture plot for
#' the dataset when the flag is present. Returns "" when the flag didn't
#' fire or the combo isn't a soil-moisture measurement.
#' @noRd
.ts_suspicious_unit_note <- function(flags, measurement) {
  if (is.null(flags) || !is.data.frame(flags) || nrow(flags) == 0L) return("")
  # Measurement check - only surface on soil-moisture plots.
  if (!grepl("soil[_. ]moisture", measurement, ignore.case = TRUE)) return("")
  hit <- flags[toupper(flags$flag) == "SOIL_MOISTURE_UNIT_SUSPICIOUS", ,
                drop = FALSE]
  if (nrow(hit) == 0L) return("")
  "\u26A0 Soil moisture unit looks mislabelled. See the SOIL_MOISTURE_UNIT_SUSPICIOUS finding for details."
}

#' Note for the plot subtitle about UNIT values that were canonicalised (changed
#' to their standard spelling) in this dataset, taken from the transformations
#' log. Returns one string, "Unit labels canonicalised: 'original' ->
#' 'canonical';
#' ...", or character(0) when there is nothing to report. The `rdis` argument is
#' not used, because the log entries are not tied to an RDI.
#' @noRd
.ts_unit_canon_notes <- function(identifier, rdis) {
  if (!exists("get_transformations", mode = "function")) return(character(0))
  tx <- tryCatch(get_transformations(identifier), error = function(e) NULL)
  if (is.null(tx) || !is.data.frame(tx) || nrow(tx) == 0L) return(character(0))
  hit <- tx[tx$stage == "canonicalise_levels" &
             toupper(tx$column) == "UNIT" &
             !is.na(tx$original) & !is.na(tx$canonical) &
             tx$original != tx$canonical, , drop = FALSE]
  if (nrow(hit) == 0L) return(character(0))
  # The canonicalise_levels records belong to a column, not to an RDI, so the
  # note can only say that UNIT was canonicalised in this dataset, not which
  # RDIs were affected. It is still useful context where the affected RDIs are
  # drawn.
  pairs <- unique(sprintf("'%s' -> '%s'", hit$original, hit$canonical))
  sprintf("Unit labels canonicalised: %s", paste(pairs, collapse = "; "))
}

# The most points drawn per RDI line in a timeseries figure. A 6-inch axis at
# 150 dpi is about 900 pixels wide, so more than about 2,000 points per line
# only overplot. Without a cap, the largest files (40 to 83 million rows) would
# send tens of millions of points through geom_line() in every figure.
.TS_PLOT_SAMPLE_CAP <- 2000L

#' Reduce a timeseries slice to fewer points, for drawing only: the data used by
#' the checks and the export is not changed. For each RDI with more than `cap`
#' points, `cap` rows are kept, spread evenly over the rows in time order, so
#' the first and last rows survive. The rows with the lowest and highest value
#' are kept as well, so the range and any spike survive. geom_line() orders
#' points by x within each group, so the kept points are still connected in time
#' order. At report resolution the line looks the same.
#' @keywords internal
#' @noRd
.ts_downsample_for_plot <- function(sub, cap = .TS_PLOT_SAMPLE_CAP) {
  if (is.null(sub) || nrow(sub) <= cap) return(sub)
  groups <- split(seq_len(nrow(sub)), sub$RAW_DATA_IDENTIFIER)
  keep <- unlist(lapply(groups, function(idx) {
    n <- length(idx)
    if (n <= cap) return(idx)
    ord <- idx[order(sub$.DATETIME[idx])]
    sel <- ord[unique(round(seq(1, n, length.out = cap)))]  # even stride, incl. ends
    v   <- sub$CTS_VALUES[idx]
    ext <- if (any(!is.na(v))) idx[c(which.min(v), which.max(v))] else integer(0)
    unique(c(sel, ext))
  }), use.names = FALSE)
  sub[sort(keep), , drop = FALSE]
}

#' Build time series plots, one per (MEASUREMENT, LOGGER_TYPE, SENSOR_CODE)
#' combination found in METADATA.
#'
#' Why one plot per combination: a single plot with a facet row for each
#' MICROCLIMATE_MEASUREMENT and a colour for each RAW_DATA_IDENTIFIER would be
#' unreadable for a dense dataset (e.g., 288 RDIs across several measurement
#' types). The split gives one plot per logical channel. A TMS-4 deployment, for
#' example, gives four plots (Temperature/TMS4/T1, T2 and T3, and Soil
#' moisture/TMS4/Soil_moisture_raw) instead of one crowded stack of panels.
#'
#' SENSOR_CODE is the finest-grained split key, with two guards:
#'   * instruction-text placeholder values ("(e.g. identifier ..." - see
#'     .TS_INSTR_PATTERN) are treated as missing; those rows fall back to
#'     the (MEASUREMENT, LOGGER_TYPE) combo.
#'   * NA / empty SENSOR_CODE behaves the same way.
#'
#' LOGGER_TYPE canonicalisation happens upstream (in clean_values.R) -
#' this function sees the already-cleaned values.
#'
#' @param data_list  Full assembled DATA list (needs $TIMESERIES and
#'                    $METADATA).
#' @return A list with one element per combo. Each element is a list with:
#'   $slug  filesystem-safe identifier (no extension)
#'   $title human-readable title rendered on the plot
#'   $plot  the ggplot object
#'   $n_rdi number of distinct RDIs contributing to this combo
#' Stops with an error when no timeseries row has both a valid date and a
#' measurement type; generate_report_plots() records that error as ts.error.txt.
#' @noRd
plot_timeseries <- function(data_list, identifier = "unknown",
                             flags = NULL) {

  ts   <- data_list$TIMESERIES
  meta <- data_list$METADATA

  # DATE is produced during assembly (add_ts_derived_cols); fall back to
  # deriving it from YEAR/MONTH/DAY for legacy RDS inputs.
  if (!"DATE" %in% names(ts)) {
    if (!all(c("YEAR", "MONTH", "DAY") %in% names(ts))) {
      stop("TIMESERIES is missing DATE and cannot be built: YEAR/MONTH/DAY absent")
    }
    good <- !is.na(ts$YEAR) & !is.na(ts$MONTH) & !is.na(ts$DAY)
    ts$DATE <- as.Date(NA)
    if (any(good)) {
      date_str <- sprintf("%04d-%02d-%02d",
                          as.integer(ts$YEAR[good]),
                          as.integer(ts$MONTH[good]),
                          as.integer(ts$DAY[good]))
      ts$DATE[good] <- suppressWarnings(
        as.Date(date_str, format = "%Y-%m-%d")
      )
    }
  }

  # Copy MICROCLIMATE_MEASUREMENT, LOGGER_TYPE and SENSOR_CODE from the Metadata
  # sheet into the timeseries by matching RAW_DATA_IDENTIFIER. A column of the
  # same
  # name already in the timeseries is replaced. If a row finds no match and the
  # timeseries has a SENSOR_ID column, the match is tried again with the
  # identifier without its last "_suffix" (the multi-sensor case).
  ts$RAW_DATA_IDENTIFIER   <- as.character(ts$RAW_DATA_IDENTIFIER)
  meta$RAW_DATA_IDENTIFIER <- as.character(meta$RAW_DATA_IDENTIFIER)
  join_cols <- intersect(c("MICROCLIMATE_MEASUREMENT", "LOGGER_TYPE",
                             "SENSOR_CODE"), names(meta))
  lookup <- unique(meta[, c("RAW_DATA_IDENTIFIER", join_cols),
                          drop = FALSE])
  for (col in join_cols) {
    if (col %in% names(ts)) ts[[col]] <- NULL
    ts[[col]] <- lookup[[col]][match(ts$RAW_DATA_IDENTIFIER,
                                       lookup$RAW_DATA_IDENTIFIER)]
    na_mask <- is.na(ts[[col]])
    if (any(na_mask) && "SENSOR_ID" %in% names(ts)) {
      base_rdi <- sub("_[^_]+$", "", ts$RAW_DATA_IDENTIFIER[na_mask])
      ts[[col]][na_mask] <- lookup[[col]][match(base_rdi,
                                                 lookup$RAW_DATA_IDENTIFIER)]
    }
  }

  # Filter out the instruction-text placeholder in SENSOR_CODE.
  if ("SENSOR_CODE" %in% names(ts)) {
    ts$SENSOR_CODE[grepl(.TS_INSTR_PATTERN, ts$SENSOR_CODE,
                          ignore.case = TRUE)] <- NA
  }

  # Drop rows with no valid DATE OR no measurement type.
  n_before <- nrow(ts)
  date_ok  <- !is.na(ts$DATE)
  meas_ok  <- !is.na(ts$MICROCLIMATE_MEASUREMENT)
  n_bad_date <- sum(!date_ok)
  if (n_bad_date > 0) {
    warning(sprintf("[plot_timeseries] %d rows with invalid DATE excluded from plot",
                    n_bad_date))
  }
  n_dropped <- sum(date_ok & !meas_ok)
  ts <- ts[date_ok & meas_ok, , drop = FALSE]
  if (nrow(ts) == 0) {
    stop("No valid dates - all YEAR/MONTH/DAY values are NA or invalid. ",
         "Correct the date columns in your file to plain whole numbers and ",
         "upload it again.")
  }

  # Build a DATETIME column from DATE and TIME when TIME is present. Without
  # this column, the x-axis would use DATE only, which is midnight of each day.
  # That stacks sub-daily measurements into vertical lines and hides the daily
  # variation at short zoom levels, e.g., a TMS-4 at 15-minute intervals gives
  # 96 measurements per day. TIME is already in HH:MM:SS form, from
  # canonicalise_time(). A row without TIME gets midnight.
  if ("TIME" %in% names(ts)) {
    # The datetime is computed arithmetically: DATE is a Date (days since
    # 1970-01-01), so the datetime is days * 86400 plus the seconds since
    # midnight
    # taken from TIME. Pasting DATE and TIME into strings and parsing them again
    # gives the same values but was about 19 times slower in a benchmark, which
    # mattered for files with tens of millions of rows. Identical values also
    # keep
    # the figures unchanged: .ts_downsample_for_plot() orders rows by .DATETIME,
    # so
    # the same points are selected.
    #
    # TIME is already in HH:MM:SS form, so reading fixed character positions is
    # safe. A TIME that cannot be read gives NA and is treated as midnight, as
    # the
    # earlier string parsing did.
    tc  <- as.character(ts$TIME)
    tod <- suppressWarnings(
      as.integer(substr(tc, 1L, 2L)) * 3600L +
      as.integer(substr(tc, 4L, 5L)) * 60L   +
      as.integer(substr(tc, 7L, 8L)))
    tod[is.na(tod)] <- 0L                      # missing/unparsable TIME -> midnight
    ts$.DATETIME <- .POSIXct(as.numeric(ts$DATE) * 86400 + tod, tz = "UTC")
    # Rows with an NA DATE were already removed above, so this fallback should
    # not
    # be needed. It is kept as a safeguard.
    bad_dt <- is.na(ts$.DATETIME)
    if (any(bad_dt)) {
      ts$.DATETIME[bad_dt] <- as.POSIXct(ts$DATE[bad_dt], tz = "UTC")
    }
  } else {
    ts$.DATETIME <- as.POSIXct(ts$DATE, tz = "UTC")
  }

  # Numeric coerce only if needed (the common path after pivot_timeseries).
  if (!is.numeric(ts$CTS_VALUES)) {
    ts$CTS_VALUES <- as.numeric(ts$CTS_VALUES)
  }

  # Build the key that splits the rows into plots. MICROCLIMATE_MEASUREMENT and
  # LOGGER_TYPE are the main parts of the key; SENSOR_CODE is optional, and rows
  # without one fall into a single "any sensor" group for their (measurement,
  # logger type).
  # trimws() is run once per column and the result reused. Written inline, it
  # appears twice per column, once in the ifelse() condition and once in its
  # "no" branch, and ifelse() evaluates both, so LOGGER_TYPE and SENSOR_CODE
  # would each be trimmed twice. trimws() makes two perl sub() calls internally,
  # so on a sheet of 41.9 million rows the inline version made fourteen
  # regular-expression passes over the full column, measured at 45 s, 15% of
  # this function's runtime.
  lt_trim <- if ("LOGGER_TYPE" %in% names(ts)) trimws(ts$LOGGER_TYPE) else NULL
  sc_trim <- if ("SENSOR_CODE" %in% names(ts)) trimws(ts$SENSOR_CODE) else NULL

  lt_vec <- if (!is.null(lt_trim))
              ifelse(is.na(ts$LOGGER_TYPE) | !nzchar(lt_trim),
                     "(unknown logger)", lt_trim)
            else rep("(unknown logger)", nrow(ts))
  sc_vec <- if (!is.null(sc_trim))
              ifelse(is.na(ts$SENSOR_CODE) | !nzchar(sc_trim),
                     "(any sensor)", sc_trim)
            else rep("(any sensor)", nrow(ts))
  mc_vec <- trimws(ts$MICROCLIMATE_MEASUREMENT)

  combo_key <- paste(mc_vec, lt_vec, sc_vec, sep = "\u001f")
  # The distinct combinations come from unique() on the key vector plus one
  # lookup per combination: match() gives the first row with each key, and the
  # three parts are read from that row. The result is the same as unique() on a
  # data frame of the three columns, row for row and in the same order (unique()
  # also returns them in order of first appearance). unique() on the data frame
  # is not used because duplicated.data.frame() goes through do.call(Map, ...),
  # i.e., mapply() over every row: on a 41.9 million row data frame this was
  # measured at about 71 s, 24% of this function, to find a single combination.
  key_u  <- unique(combo_key)
  first  <- match(key_u, combo_key)
  combos <- data.frame(mc = mc_vec[first], lt = lt_vec[first],
                       sc = sc_vec[first], key = key_u,
                       stringsAsFactors = FALSE)

  plots <- list()
  for (i in seq_len(nrow(combos))) {
    row_mask <- combo_key == combos$key[i]
    sub      <- ts[row_mask, , drop = FALSE]
    if (nrow(sub) == 0L) next
    n_rdi <- length(unique(sub$RAW_DATA_IDENTIFIER))

    title <- .ts_combo_title(combos$mc[i], combos$lt[i], combos$sc[i], n_rdi)
    slug  <- paste(.ts_slugify(combos$mc[i]),
                    .ts_slugify(combos$lt[i]),
                    .ts_slugify(combos$sc[i]), sep = "_")

    # Axis label + subtitle: surface the UNIT so the plot is self-describing,
    # and note any canonicalisation the pipeline applied to UNIT labels so
    # the curator isn't surprised by "°C" appearing where the submitter
    # typed "Celsius". Soil-moisture plots also surface the
    # SOIL_MOISTURE_UNIT_SUSPICIOUS flag as a warning subtitle when fired
    # - the y-axis label still reads the declared unit but the subtitle
    # flags the mismatch with the observed range.
    y_label <- .ts_y_label(meta, unique(sub$RAW_DATA_IDENTIFIER),
                            combos$mc[i])
    unit_note <- .ts_unit_canon_notes(identifier,
                                       unique(sub$RAW_DATA_IDENTIFIER))
    sus_note  <- .ts_suspicious_unit_note(flags, combos$mc[i])
    subtitle_lines <- c(unit_note, sus_note)
    subtitle_lines <- subtitle_lines[nzchar(subtitle_lines)]
    subtitle_text  <- if (length(subtitle_lines) == 0L) NULL
                      else paste(subtitle_lines, collapse = "\n")

    # Downsample for the DRAW only (metadata counts above still use full `sub`).
    sub_plot <- .ts_downsample_for_plot(sub)
    p <- ggplot2::ggplot(data = sub_plot,
                          ggplot2::aes(x = .DATETIME,
                                        y = CTS_VALUES,
                                        color = RAW_DATA_IDENTIFIER)) +
      ggplot2::geom_line(alpha = 0.6, linewidth = 0.2) +
      ggplot2::labs(x = "Date", y = y_label, title = title,
                     subtitle = subtitle_text) +
      ggplot2::theme_bw(base_size = 10) +
      ggplot2::scale_x_datetime(date_labels = "%Y.%m") +
      ggplot2::theme(plot.title = ggplot2::element_text(size = 10),
                      plot.subtitle = ggplot2::element_text(
                        size = 8, colour = "grey30", face = "italic"))

    # The legend is drawn only when there are few enough RDIs for it to be
    # useful. With more, the legend is left out and the lines keep their
    # different colours. The theme and the guides are added in separate
    # statements: `theme(...) + guides(...)` inside one if-branch has no ggplot
    # object on its left, so R evaluates it on its own and it fails at render
    # time.
    #
    # Legend layout:
    #   * The legend has 3 columns (ncol = 3), so it grows downward instead of sideways, and the figure can extend vertically at render time. With a fixed nrow = 2, ggplot added as many columns as needed, and long logger names ran off the right edge of the figure.
    #   * The plot lines are thin (0.2) so that dense data stays readable, which would make the legend keys too thin to read. `override.aes = list(linewidth = 1.5)` therefore draws the legend keys thick, so their colours are easy to tell apart.
    #   * Long RDI names get a soft wrap at the first underscore after the 24th character, so one entry does not span the page.
    if (n_rdi <= .TS_LEGEND_MAX_RDI) {
      p <- p + ggplot2::theme(legend.position = "bottom",
                               legend.title = ggplot2::element_text(size = 8),
                               legend.text  = ggplot2::element_text(size = 7),
                               legend.key.height = grid::unit(0.6, "lines"))
      p <- p + ggplot2::guides(color = ggplot2::guide_legend(
        title    = "Sensor (RDI)",
        ncol     = 3,
        byrow    = TRUE,
        # Thicker swatches so the colour mapping is readable at the
        # legend's small vertical scale; alpha bumped to 1 so the
        # dim 0.6 plot-line alpha doesn't carry over to the swatches.
        override.aes = list(linewidth = 1.5, alpha = 1)
      )) +
        ggplot2::scale_color_discrete(
          labels = function(x) {
            # Insert a newline after the first underscore past char 24
            # so a 40-char RDI wraps onto two lines instead of pushing
            # neighbours off the right edge. Short names are unaffected.
            sub("^(.{24,}?)_", "\\1_\n", x)
          })
    } else {
      p <- p + ggplot2::theme(legend.position = "none")
    }

    # Dropped-rows caption is a dataset-wide quality signal - attach to
    # the FIRST plot so it still surfaces even when there are many plots.
    if (i == 1L && n_dropped > 0) {
      pct <- round(n_dropped / n_before * 100, 1)
      warn_text <- sprintf(
        "Warning: %s rows (%s%%) dropped across the dataset - measurement type could not be determined",
        format(n_dropped, big.mark = ","), pct)
      p <- p +
        ggplot2::labs(caption = warn_text) +
        ggplot2::theme(plot.caption = ggplot2::element_text(
          colour = "#D62828", size = 7, hjust = 0))
    }

    plots[[length(plots) + 1L]] <- list(slug  = slug,
                                         title = title,
                                         plot  = p,
                                         n_rdi = n_rdi)
  }
  plots
}


# =============================================================================
# BATCH: generate all plots and save PNGs
# =============================================================================

#' Generate all report plots for a single assembled dataset.
#'
#' @param data_list   Output of assemble_bexis() (one dataset).
#' @param output_dir  Directory to save PNGs into. Created if missing.
#' @param identifier  Dataset identifier (for messages).
#' @return  A named list of file paths (map, map_html, biomes, type, height, ts).
#'          Failed plots have NA paths with warnings, except map_html, which keeps its path when plot_leaflet_map() fails to write the file. map_html is left out unless
#'          the option mebr.export_interactive_map is TRUE (all six slots are NA when the output
#'          folder cannot be created), and ts holds one path for each figure.
#' @noRd
generate_report_plots <- function(data_list, output_dir, identifier = "unknown",
                                   flags = NULL) {

  # dir.create() runs with showWarnings = FALSE, because it can fail for a
  # moment when another process touches the same parent folder, e.g., under
  # OneDrive sync. Whether the folder exists is checked right after.
  # plot_leaflet_map() creates its folder again just before it writes, because a
  # silent failure here could make htmlwidgets ask for the folder interactively.
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  if (!dir.exists(output_dir)) {
    warning(sprintf(
      "[generate_report_plots] cannot create '%s' - plots will be skipped",
      output_dir))
    return(list(map = NA_character_, map_html = NA_character_,
                 biomes = NA_character_, type = NA_character_,
                 height = NA_character_, ts = NA_character_))
  }

  # Delete the plot files that an earlier run left in this folder. Otherwise a
  # plot that worked in a previous batch but fails now would leave its old PNG
  # on disk, and the Rmd would silently embed that stale image. The .error.txt
  # and .warning.txt files are deleted too, so they only describe the current
  # run.
  # geo.png is in the list although phase_report() writes it, and only when the
  # option mebr.report_geo_advisory_map is TRUE. Otherwise a re-run into an
  # existing folder would leave the previous run's advisory map next to a
  # dataset that is now clean, and the report could embed it.
  .stale_artifacts <- c("map.png", "map.html", "biomes.png", "type.png",
                        "height.png", "ts.png", "geo.png",
                        "map.error.txt", "biomes.error.txt", "type.error.txt",
                        "height.error.txt", "ts.error.txt",
                        "map_html.error.txt",
                        "map.warning.txt", "biomes.warning.txt",
                        "map_html.warning.txt")
  for (f in file.path(output_dir, .stale_artifacts)) {
    if (file.exists(f)) unlink(f)
  }
  # The ts_*.png files from an earlier run are deleted too, so a dataset that
  # earlier produced more timeseries figures does not leave unused images
  # behind. The pattern needs "ts_" at the start, so it does not match ts.png,
  # which the single-file cleanup above already handles.
  stale_ts <- list.files(output_dir, pattern = "^ts_.*\\.png$",
                          full.names = TRUE)
  for (f in stale_ts) unlink(f)

  # Helper: record a plot failure both as a console warning AND as a
  # `<name>.error.txt` sibling file the Rmd can read at render time so
  # the "[plot not available]" placeholder can explain *why*.
  .record_plot_error <- function(name, e) {
    writeLines(conditionMessage(e), file.path(output_dir, paste0(name, ".error.txt")))
    warning(sprintf("[%s] %s plot failed: %s", identifier, name, conditionMessage(e)))
  }

  meta <- data_list$METADATA
  paths <- list(map = NA_character_, map_html = NA_character_,
                biomes = NA_character_, type = NA_character_,
                height = NA_character_, ts = NA_character_)

  # --- CRS canonicalisation (gates the three coordinate-consuming plots) ----
  # One decision per dataset, made by canonicalise_geo_coords():
  #   * The declared CRS is geographic and the values look like degrees: the values are used as they are.
  #   * The declared CRS is projected and the values are projected: they are reprojected to WGS84.
  #   * The declared CRS is projected but the values look like degrees: the values are kept and a warning is shown under the affected plots.
  # The warning is written to <plot>.warning.txt, which works like .error.txt.
  # pipeline_report.Rmd reads it through plot_status_message() and shows it as a
  # note under the (still valid) PNG.
  canon <- if (exists("canonicalise_geo_coords", mode = "function")) {
    canonicalise_geo_coords(meta, identifier = identifier)
  } else {
    list(metadata = meta, decision = "wgs84_native",
         message = "", warning = FALSE)
  }
  meta <- canon$metadata
  if (isTRUE(canon$warning)) {
    for (nm in c("map", "map_html", "biomes")) {
      writeLines(canon$message,
                 file.path(output_dir, paste0(nm, ".warning.txt")))
    }
    message(sprintf("  [%s] geo: %s", identifier, canon$message))
  }

  # --- Static map (auto-zoomed) ---
  # ggspatial::annotation_scale() warns "Scale varies by more than 10%" when a
  # panel covers a wide band of latitudes, as the continental panel typically
  # does. The warning is expected. It is raised while ggsave() draws the plot,
  # so
  # all warnings from this ggsave() call are suppressed.
  tryCatch({
    p <- plot_map(meta)
    f <- file.path(output_dir, "map.png")
    suppressWarnings(
      ggplot2::ggsave(f, p, width = 17, height = 10, units = "cm", dpi = 150,
                       device = .utf8_png_device())
    )
    paths$map <- f
  }, error = function(e) .record_plot_error("map", e))

  # --- Leaflet map (interactive HTML) ---
  # Off by default: it duplicates the app's own interactive Geolocation map, and
  # nothing uses the file (not the PDF, the workbook or the bundle), so building
  # it on every run would only cost time. It is kept behind an option.
  # TODO: Offer this as an opt-in feature, e.g., "export an interactive map of
  # my data".
  if (isTRUE(getOption("mebr.export_interactive_map", FALSE))) {
    tryCatch({
      f <- file.path(output_dir, "map.html")
      plot_leaflet_map(meta, f, identifier = identifier)
      paths$map_html <- f
    }, error = function(e) .record_plot_error("map_html", e))
  }

  # --- Biomes ---
  tryCatch({
    p <- plot_biomes(meta)
    f <- file.path(output_dir, "biomes.png")
    ggplot2::ggsave(f, p, height = 10, width = 17, units = "cm", dpi = 150,
                     device = .utf8_png_device())
    paths$biomes <- f
  }, error = function(e) .record_plot_error("biomes", e))

  # --- Type ---
  tryCatch({
    p <- plot_type(meta)
    f <- file.path(output_dir, "type.png")
    ggplot2::ggsave(f, p, height = 12, width = 12, units = "cm", dpi = 150,
                     device = .utf8_png_device())
    paths$type <- f
  }, error = function(e) .record_plot_error("type", e))

  # --- Height ---
  tryCatch({
    p <- plot_height(meta)
    f <- file.path(output_dir, "height.png")
    ggplot2::ggsave(f, p, height = 10, width = 20, units = "cm", dpi = 150,
                     device = .utf8_png_device())
    paths$height <- f
  }, error = function(e) .record_plot_error("height", e))

  # --- Timeseries - one PNG per (measurement, logger_type, sensor_code)
  # combo. The return value at paths$ts becomes a character
  # vector of file paths (or NA on failure / empty plot list). Downstream
  # consumers (the Rmd) enumerate the ts_*.png files in output_dir rather
  # than relying on the paths list entry.
  tryCatch({
    ts_plots <- plot_timeseries(data_list, identifier = identifier,
                                 flags = flags)
    if (length(ts_plots) == 0L) {
      paths$ts <- NA_character_
    } else {
      written <- character(0)
      for (i in seq_along(ts_plots)) {
        f <- file.path(output_dir,
                        sprintf("ts_%02d_%s.png", i, ts_plots[[i]]$slug))
        # Taller canvas when a legend is drawn (up to 12 RDIs, in 3 columns, so
        # up
        # to 4 rows), standard otherwise.
        h <- if (ts_plots[[i]]$n_rdi <= .TS_LEGEND_MAX_RDI) 9 else 7.5
        ggplot2::ggsave(f, ts_plots[[i]]$plot,
                        height = h, width = 15, units = "cm", dpi = 150,
                        device = .utf8_png_device())
        written <- c(written, f)
      }
      paths$ts <- written
    }
  }, error = function(e) .record_plot_error("ts", e))

  # The interactive-map slot is opt-in (above); when it is off, drop it entirely
  # so it is not counted or reported as a failed output.
  if (!isTRUE(getOption("mebr.export_interactive_map", FALSE)))
    paths$map_html <- NULL

  # Count per slot, not per file. The slots are map, [map_html], biomes, type,
  # height and ts. paths$ts holds one path for each ts_NN_*.png figure, so
  # counting unlist(paths) would give too many outputs and names of the wrong
  # length, e.g., a message such as "7/6 outputs generated (..., NA)".
  ok_slot <- vapply(paths, function(p) any(!is.na(p)), logical(1))
  n_ok    <- sum(ok_slot)
  n_total <- length(paths)
  ok_names   <- names(paths)[ok_slot]
  fail_names <- names(paths)[!ok_slot]
  status_str <- paste(ok_names, collapse = ", ")
  if (length(fail_names) > 0) {
    status_str <- paste0(status_str, " | FAILED: ",
                         paste(fail_names, collapse = ", "))
  }
  message(sprintf("  [%s] %d/%d outputs generated (%s)",
                  identifier, n_ok, n_total, status_str))

  paths
}
