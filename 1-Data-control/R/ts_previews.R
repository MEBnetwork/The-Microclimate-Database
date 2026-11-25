# =============================================================================
# ts_previews.R
# The timeseries plots drawn at the end of a check, from the state the check
# kept. There are two kinds: a picture for each sensor flagged by the
# temperature and regime checks (.build_flagged_ts_plots, review_workbook.R),
# and a picture for each pair of sensors with identical measurements
# (.build_copied_pair_plots, copied_plots.R). The build draws both as well. The
# Review tab asks whether a copied pair is a copy after the check and before any
# build, so these pictures have to exist by then.
#
# The app's worker draws both at the end of every check. The Timeseries findings
# tab and the question card about copies in the Review tab show them
# (.app_timeseries_panel and .app_verify_card_dup_series in app_server.R). They
# are previews. The flagged-sensor plots are drawn at 150 dpi, which takes a
# quarter of the bytes of the images in the review workbook. Those images keep
# their own resolution and are drawn by the build, which does not depend on
# anything here. The copied-pair plots are the same pictures the build draws,
# and a build takes one from here when it exists.
#
# A plot is an extra. Nothing in this file can fail, block or change a check:
# every plot, and the whole step, is wrapped in tryCatch, and what cannot be
# drawn is left out and counted. The step is logged on a line of its own,
# [mebr-plot] (.app_plot_log_line, app_backend.R), never through
# .note_check_error, so it can never raise checks_failed= or cause a
# CHECK_NOT_RUN. The ggplot objects are not kept, because they would keep alive
# the frame of .render_flagged_ts_plot, which holds a copy of the sensor's rows.
#
# The pictures are redrawn only when something that is plotted changes. They are
# kept in the session's folder (<session>/ts_previews) under a name that is a
# hash of their inputs. The flagged-sensor plots are one set, keyed on the
# temperature records, the regime shifts, what Metadata says about the sensors
# and the sheet's size (.flagged_set_key). The copied pairs are kept one by one,
# keyed on the pair's rows of the table, what Metadata says about the sensors
# and the sheets' size (.copied_pair_key). This way, when a pair is answered,
# the cap of 20 pairs can move on to others without the remaining pairs being
# drawn again. The severity is in neither key, because answering "not a copy" or
# giving a licence changes no picture. Both keys include .TS_PREVIEW_VERSION,
# which is raised when the drawing changes. Nothing is deleted before the
# session ends, because the Back button restores an earlier check's pointer.
# This takes a few MB for each set at 150 dpi.
#
# Switch: options(mebr.app_ts_plots_at_check = FALSE), or the environment
# variable MEBR_APP_TS_PLOTS_AT_CHECK=0, read when a session starts. Off means
# nothing is drawn at a check and plots then come only with a build. The plots
# are also skipped for a file that the app's size estimate says may not fit
# (app_server.R).
# =============================================================================

# Raised when the drawing changes, so pictures kept by the old drawing are drawn again.
.TS_PREVIEW_VERSION <- 1L
# The resolution of the flagged-sensor previews (the workbook's images are 350 to 450).
.TS_PREVIEW_DPI <- 150L
# No further plot is started after this many seconds of drawing at one check, so a
# very large file cannot make the check much longer (the rest are left out).
.TS_PREVIEW_BUDGET_SECS <- 90


# ---- the switches -------------------------------------------------------------

# Are the plots drawn at a check? The option wins when it is set; otherwise the
# environment variable, where 0, false, no and off switch it off; otherwise on.
# Anything else in the variable is taken as on, so a typo cannot switch it off by
# accident (the same rule as .yf_enabled).
#' @noRd
.ts_previews_enabled <- function() {
  opt <- getOption("mebr.app_ts_plots_at_check", NULL)
  if (!is.null(opt)) return(isTRUE(opt))
  env <- tolower(trimws(Sys.getenv("MEBR_APP_TS_PLOTS_AT_CHECK", "")))
  !(env %in% c("0", "false", "no", "off"))
}

# Are the interactive (plotly) versions of the flagged-sensor plots made by a
# build? Off unless options(mebr.review_ts_widgets = TRUE). Nobody gets these
# versions, because the app shows the PNG pictures and a download holds the
# report and the workbook. They also cost the build 0.3 to 5.7 s.
#' @noRd
.review_ts_widgets <- function() isTRUE(getOption("mebr.review_ts_widgets", FALSE))

# The folder of the copied pairs' kept pictures, for a build in the app's worker
# (which is told where the session keeps them); NULL when there is none, and the
# build then draws every pair itself.
#' @noRd
.ts_preview_copied_cache <- function() {
  root <- getOption("mebr.ts_preview_root")
  if (!is.character(root) || length(root) != 1L || is.na(root) || !nzchar(root)) return(NULL)
  d <- file.path(root, "copied")
  if (dir.exists(d)) d else NULL
}


# ---- the keys -----------------------------------------------------------------

#' @noRd
.ts_hash <- function(x) digest::digest(x, algo = "xxhash64")

#' What the plots say about the sensors, taken from a Metadata sheet: the
#' identifier, sensor code, measurement, height and unit, which the captions,
#' titles and axis titles are made of. Other columns are left out: a licence
#' answer, for one, is written to another column and changes no picture.
#' @noRd
.ts_label_sig <- function(md) {
  if (!is.data.frame(md) || !nrow(md)) return("")
  col <- function(nm) {
    i <- find_col(md, nm)
    if (is.na(i)) NULL else trimws(as.character(md[[i]]))
  }
  .ts_hash(lapply(c("RAW_DATA_IDENTIFIER", "SENSOR_CODE", "MICROCLIMATE_MEASUREMENT",
                    "SENSOR_HEIGHT", "UNIT"), col))
}

#' The size (rows and columns) of each timeseries sheet the measurements are
#' read from. It guards against a key that stays the same while the data
#' changes.
#' @noRd
.ts_sheet_sig <- function(sheets) {
  if (is.data.frame(sheets)) sheets <- list(Data = sheets)
  nm <- tryCatch(find_ts_sheets(sheets), error = function(e) character(0))
  .ts_hash(lapply(stats::setNames(nm, nm), function(n) dim(sheets[[n]])))
}

#' The key of a copied pair's picture. It is made from the pair's rows of the
#' table, without the number the table gives the pair, which moves when another
#' pair is answered, and without its severity. It also includes `shape`, what
#' Metadata and the sheets say (.ts_label_sig, .ts_sheet_sig).
#' @param f The pair's rows, from .copied_frames.
#' @noRd
.copied_pair_key <- function(f, shape) {
  keep <- c("name_a", "name_b", "words_a", "words_b", "nth", "of", "run",
            "day0", "sec0", "day1", "sec1")
  .ts_hash(list(v = .TS_PREVIEW_VERSION, f = as.list(f[, keep, drop = FALSE]), shape = shape))
}

#' The key of the set of flagged-sensor previews of a dataset.
#' @param tb The temperature bundle (its per-row records are the sensors and the
#'   points); @param shifts The regime shifts; @param dsheets The sheets as sent (the
#'   titles take the heights from their Metadata); @param cleaned The cleaned sheets
#'   (the lines are drawn from the time series sheet of these when it has rows);
#'   @param ts_name The name of that sheet.
#' @noRd
.flagged_set_key <- function(tb, shifts, dsheets, cleaned, ts_name) {
  raw <- dsheets[[ts_name]]
  cl <- if (!is.null(cleaned) && is.data.frame(cleaned[[ts_name]]) && nrow(cleaned[[ts_name]]) > 0L)
          cleaned[[ts_name]] else NULL
  used <- if (is.null(cl)) raw else cl
  pr <- tb$per_row
  # The number of measurements in each plotted column, which changes when rows
  # are removed.
  sc <- unique(as.character(pr$sensor_col))
  sc <- sc[sc %in% names(used)]
  mi <- grep("^metadata$", names(dsheets), ignore.case = TRUE)[1L]
  md <- if (is.na(mi)) NULL else dsheets[[mi]]
  .ts_hash(list(
    v = .TS_PREVIEW_VERSION, dpi = .TS_PREVIEW_DPI, cap = .TEMP_FLAG_PLOT_CAP_PER_DATASET,
    per_row = as.list(pr),
    shifts = if (is.data.frame(shifts)) as.list(shifts),
    sheet = ts_name, cleaned = !is.null(cl), cols = names(used),
    rows = c(nrow(raw), if (!is.null(cl)) nrow(cl)),
    measured = vapply(sc, function(s) sum(!is.na(used[[s]])), 0L),
    labels = .ts_label_sig(md)))
}


# ---- the drawing --------------------------------------------------------------

#' The flagged-sensor previews of a dataset: the set kept for these inputs, or a new
#' one drawn into a folder of its own.
#' @return list(dir, n, planned, total, capped, failed, reused, errors); `dir` is NA
#'   when there is nothing to draw.
#' @noRd
.ts_previews_flagged <- function(tb, shifts, dsheets, cleaned, root, deadline) {
  none <- list(dir = NA_character_, n = 0L, planned = 0L, total = 0L, capped = FALSE,
               failed = 0L, reused = FALSE, errors = character(0))
  if (is.null(tb) || !NROW(tb$per_row) || !length(dsheets)) return(none)
  ts_name <- .find_ts_sheet_name(dsheets)
  if (is.null(ts_name)) return(none)
  dir <- file.path(root, paste0("flagged_", .flagged_set_key(tb, shifts, dsheets, cleaned, ts_name)))
  mark <- file.path(dir, "_done.csv")
  # A finished set (marked by _done.csv) is reused when its folder still holds
  # as many pictures as were drawn.
  if (file.exists(mark)) {
    d <- tryCatch(utils::read.csv(mark, stringsAsFactors = FALSE), error = function(e) NULL)
    pngs <- list.files(dir, "[.]png$")
    if (!is.null(d) && nrow(d) == 1L && length(pngs) == d$drawn && d$drawn > 0L)
      return(list(dir = dir, n = d$drawn, planned = d$planned, total = d$total,
                  capped = isTRUE(as.logical(d$capped)), failed = 0L, reused = TRUE,
                  errors = character(0)))
  }
  unlink(dir, recursive = TRUE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  st <- new.env()
  pl <- .build_flagged_ts_plots(tb, dsheets, dir, regime_shifts = shifts, cleaned_sheets = cleaned,
                                dpi = .TS_PREVIEW_DPI, deadline = deadline, stats = st)
  n <- length(pl)
  capped <- isTRUE(attr(pl, "capped"))
  if (n == 0L) { unlink(dir, recursive = TRUE); dir <- NA_character_ }
  # A set with a plot missing is not kept: the next check tries again.
  else if (st$failed == 0L)
    try(utils::write.csv(data.frame(drawn = n, planned = st$planned, total = st$total,
                                    capped = capped), mark, row.names = FALSE), silent = TRUE)
  list(dir = dir, n = n, planned = st$planned, total = st$total, capped = capped,
       failed = st$failed, reused = FALSE, errors = st$errors)
}

#' The copied-pair previews of a dataset, each pair's picture kept for these inputs.
#' @return list(items, total, planned, failed, reused (how many came from the kept
#'   pictures), errors).
#' @noRd
.ts_previews_copied <- function(dup_table, sheets, root, deadline) {
  st <- new.env()
  res <- .build_copied_pair_plots(dup_table, sheets, outdir = NULL, cache = file.path(root, "copied"),
                                  deadline = deadline, stats = st)
  keep <- c("path", "pair", "caption", "alt", "severity", "code", "name_a", "name_b")
  list(items = lapply(res, function(x) x[keep]), total = as.integer(attr(res, "total") %||% 0L),
       planned = st$planned, failed = st$failed,
       reused = sum(vapply(res, function(x) isTRUE(x$reused), TRUE)), errors = st$errors)
}

#' Draw the time series previews of a checked dataset. Called by the app's worker at
#' the end of a check. It never raises an error: a plot that fails, or the whole step
#' failing, leaves plots out and says so in the result.
#'
#' @param state The state the check kept (`.mdb_state`).
#' @param id The dataset.
#' @param root The session's folder for the kept pictures.
#' @param budget Seconds after which no further plot is started.
#' @return list(previews, stats). `previews` is what the tab reads, or NULL when the
#'   step failed: list(flagged_dir, flagged_n, flagged_more (sensors with a finding
#'   beyond the cap of 30),
#'   copied (items: path, pair, caption, alt, severity, code, name_a, name_b),
#'   copied_total, planned, failed). `stats` is for the [mebr-plot] line: flagged and
#'   copied (how many are shown), reused (of those, kept from an earlier check), failed,
#'   secs, cache ("hit", "miss", "partial" or "none") and error (the first message,
#'   scrubbed, or NA).
#' @noRd
.ts_previews_draw <- function(state, id, root,
                              budget = getOption("mebr.ts_preview_budget_secs",
                                                 .TS_PREVIEW_BUDGET_SECS)) {
  t0 <- proc.time()[["elapsed"]]
  secs <- function() round(proc.time()[["elapsed"]] - t0, 1)
  tryCatch({
    deadline <- t0 + budget
    dsheets <- state$norm_orig[[id]]
    cleaned <- state$norm$data[[id]]
    dir.create(root, recursive = TRUE, showWarnings = FALSE)
    fl <- tryCatch(.ts_previews_flagged(state$temp_out$results[[id]], state$regime_out$results[[id]]$shifts,
                                        dsheets, cleaned, root, deadline),
                   error = function(e) list(dir = NA_character_, n = 0L, planned = NA_integer_, total = 0L,
                                            capped = FALSE, failed = NA_integer_, reused = FALSE,
                                            errors = conditionMessage(e)))
    # The sheets the copied-pair plots read: the cleaned ones, which the checks
    # ran on, or the sheets as submitted when there are no cleaned sheets or
    # they have no timeseries sheet.
    cs <- if (!is.null(cleaned) && length(find_ts_sheets(cleaned))) cleaned else dsheets
    cp <- tryCatch(.ts_previews_copied(state$ts_validate_results[[id]]$dup_table, cs, root, deadline),
                   error = function(e) list(items = list(), total = 0L, planned = NA_integer_,
                                            failed = NA_integer_, reused = 0L,
                                            errors = conditionMessage(e)))
    failed <- sum(fl$failed, cp$failed)   # NA when a part stopped altogether
    errs <- c(fl$errors, cp$errors)
    shown <- fl$n + length(cp$items)
    reused <- (if (isTRUE(fl$reused)) fl$n else 0L) + cp$reused
    list(previews = list(
           flagged_dir = fl$dir, flagged_n = fl$n, flagged_more = max(0L, fl$total - fl$planned, na.rm = TRUE),
           copied = cp$items, copied_total = cp$total,
           planned = sum(fl$planned, cp$planned), failed = failed),
         stats = list(flagged = fl$n, copied = length(cp$items), reused = reused,
                      failed = failed, secs = secs(),
                      cache = if (shown == 0L) "none" else if (reused == shown) "hit"
                              else if (reused == 0L) "miss" else "partial",
                      error = if (length(errs)) .scrub_check_message(errs[1L]) else NA_character_))
  }, error = function(e) {
    list(previews = NULL,
         stats = list(flagged = 0L, copied = 0L, reused = 0L, failed = NA_integer_, secs = secs(),
                      cache = "none", error = .scrub_check_message(conditionMessage(e))))
  })
}
