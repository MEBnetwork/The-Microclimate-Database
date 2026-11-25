#' mebr: Check microclimate data submissions and package them for BEXIS
#'
#' The Shiny app that checks a microclimate data submission before it goes into
#' the MEB Network database and, when it passes, builds the encrypted package
#' that the BEXIS repository takes in, together with a PDF report and a review
#' workbook. Start the app with [mdb_run_app()]. The same steps can also be run
#' from R with [run_pipeline()], using the settings from [mdb_config()].
#'
#' @import data.table
#' @importFrom stats aggregate median na.omit quantile setNames
#' @importFrom utils head unzip zip
#' @keywords internal
"_PACKAGE"

# NSE column names (data.table / ggplot2 aes) and data.table special symbols
# used unqualified across the pipeline; declared so R CMD check does not report
# "no visible binding for global variable". None are real globals.
utils::globalVariables(c(
  ".", "..keys", ".DATETIME", ".cc", ".dt", ".dt_end", ".group", ".gx", ".gy",
  ".plot_lat", ".plot_lon", ".v", ".x", ".ymax", ".ymin", "CTS_VALUES",
  "MICROCLIMATE_MEASUREMENT", "N", "RAW_DATA_IDENTIFIER", "SENSOR_HEIGHT",
  "SheetName", "all_in", "any_sent", "art_reason", "artifact", "artifact_row",
  "artifact_type", "biome", "biome_id", "blank_time", "d", "date_max",
  "date_min", "date_na", "day_n", "daynum", "dom_reason", "flag_code", "frac",
  "gap", "hi", "i.daynum", "i.dom_reason", "i.median_gap_secs", "i.rdi_ntd",
  "i.rows", "interval_too_long", "is_sent", "is_time_artifact", "issue", "keep",
  "key_", "label", "lo", "m", "median_gap_secs", "midnight", "n",
  "n_artifact_rows", "n_days", "n_nonsent", "n_rows", "n_sent", "n_stamps",
  "n_time_distinct", "nd", "nrows", "on_multi_day", "perc", "precipitation",
  "precp_cm", "rdi", "rdi_ntd", "resolvable", "rows", "rows_per_day", "sc",
  "series_days", "series_too_short", "stamp", "survivor", "temp_c",
  "temperature", "text", "tm", "tsec", "tsnum", "unusable_time", "xmax", "xmin",
  "y", "ymax", "ymin",
  # cadence_probe.R: column names of the probe's tables. `unread` marks the rows
  # whose written TIME could not be read and was emptied when the clean step
  # read the TIME column.
  "reported_row", "n_reported_rows", "unread",
  # validate_duplicate_series.R and campaign_split.R
  "sid", "sr", "k", "fs", "vs", "val", "ymd_g", "mn", "mx", "ch",
  # validate_duplicate_timeframe.R
  "ch0", "f1", "f2", "g", "ng", "ctr", "n_win", "seg",
  # the plots of the copied pairs (copied_plots.R)
  "shade", "sensor"
))

# Null-coalescing operator, shared across the whole package. Base R gained
# `%||%` only in 4.4.0, so defining it here keeps the R >= 4.1 floor.
#' @noRd
`%||%` <- function(a, b) if (is.null(a)) b else a

# Package load hook. It runs when the namespace is loaded, e.g., by
# library(mebr) or by a parallel render worker that loads mebr, and not when the
# package is built. Its only action is the pandoc lookup below.
.onLoad <- function(libname, pkgname) {
  # Find pandoc for sessions that were not started from RStudio, e.g., Rscript,
  # schedulers and cluster workers. When pandoc is installed in a known place,
  # .ensure_pandoc_env() (render_report.R) sets the RSTUDIO_PANDOC environment
  # variable to it. It does nothing when pandoc is already found. try() makes
  # sure an error during this lookup cannot stop the package from loading.
  try(.ensure_pandoc_env(), silent = TRUE)
  invisible()
}
