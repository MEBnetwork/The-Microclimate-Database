# =============================================================================
# copied_plots.R
# One plot for each pair of sensors found by the copied-series check
# (TS_DUPLICATE_SERIES) or the copied-timeframe check (TS_DUPLICATE_TIMEFRAME),
# for the app's Timeseries findings tab. The top panel shows the two sensors
# over the period they share, with the copied timeframe(s) shaded. Under it, two
# zoomed panels show the start and the end of the timeframe (the longest one,
# when a pair has several), so a reader can see which sensor jumps at the edges.
# A sensor's line is not drawn across a gap in its measurements, and the shading
# covers only where both sensors have measurements.
#
# The plots are made like the flagged-sensor plots: by a build, in the review
# workbook's writer (.write_for_review_xlsx_styled), under
# <dataset>/figures/review-ts/copied/. The app's worker also draws them as
# previews at the end of a check, when the plots at the check are switched on
# and the size estimate allows them (.ts_previews_copied in ts_previews.R), and
# a build takes a kept preview when there is one. They have the same ggplot2
# look (theme_minimal, base size 10, a white PNG, .decimate_flagged_line for a
# long line).
#
# Nothing is detected again here. The pairs and timeframes are read from the
# table the checks leave on the dataset's timeseries result (`dup_table`, from
# which the review workbook's "Identical measurements" tab is made; it has two
# rows per pair or timeframe, one for each sensor). The measurements are read
# from the sheets by the checks' own reader (.dup_series_table), cut down to the
# rows of the sensors that are drawn.
# =============================================================================

# The most pairs plotted for a dataset. .copied_pick chooses them: the copied
# series that still block first, then the largest timeframes. The other pairs
# are only on the Identical measurements sheet of the review workbook.
.COPIED_PLOT_CAP <- 20L
# How many pairs' measurements are read from the sheets at once.
.COPIED_READ_PAIRS <- 5L
# A zoomed panel shows this many days on either side of the edge, or 12
# measurements of the coarser sensor when that covers more time, as with daily
# data.
.COPIED_ZOOM_DAYS  <- 3
.COPIED_ZOOM_STEPS <- 12
# A sensor has a gap where two consecutive measurements are further apart than
# this many times the sensor's own median step. Its line is not drawn across a
# gap, and the shading leaves the gap out. The copied-timeframe check finds gaps
# with the same function (.copied_segments) but with its own, longer limit
# (.COPIED_RUN_GAP_STEPS, 24 steps), so one timeframe can be shaded in several
# blocks.
.COPIED_GAP_STEPS  <- 3
# Colour-blind safe (Okabe and Ito: blue and vermillion), and also told apart
# without colour: sensor A is a thick solid line, and sensor B a thinner dashed
# line drawn over it.
.COPIED_COLOURS    <- c(A = "#0072B2", B = "#D55E00")
.COPIED_LINETYPES  <- c(A = "solid", B = "42")
.COPIED_LINEWIDTHS <- c(A = 1.0, B = 0.55)
.COPIED_SHADE      <- "grey55"
# The columns of the dup table that this file reads. validate_duplicate_series.R
# and validate_duplicate_timeframe.R write them. test-copied-plots.R reads the
# tables the checks really make, so a renamed column makes that test fail.
.COPIED_TABLE_COLS <- c("Pair", "Finding", "Timeframe", "Raw_data_identifier",
                        "Measurement and height (Metadata)",
                        "Same value as the other sensor", "From", "To")

# In the picture: the legend entry of the shaded area, the title of the top panel
# (the two sensors, so the lines can be told apart without a legend), the titles of
# the zoomed panels and the axis title (.copied_yaxis).
.COPIED_TXT_SHADE <- "Identical measurements in both sensors"
.COPIED_TXT_YAXIS <- "Value"
.copied_txt_top <- function(name_a, name_b)
  sprintf("%s (solid blue line) and %s (dashed orange line)", name_a, name_b)
.copied_txt_zoom <- function(edge = c("Start", "End"), k = NA_integer_, m = 1L) {
  edge <- match.arg(edge)
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  paste0("Where the identical measurements ", if (edge == "Start") "begin" else "end",
         if (m > 1L) sprintf(" (timeframe %s of %s)", big(k), big(m)) else "")
}

#' The day and time of a From or To cell of the dup table ("2023-06-13 12:00",
#' "2023-06-13 12:00:30", "2023-06-13 (date only)", "" when not known), as a Date
#' and the seconds of the day (NA when the file gives no time).
#' @keywords internal
#' @noRd
.copied_parse_when <- function(x) {
  x <- trimws(as.character(x))
  day <- suppressWarnings(as.Date(substr(x, 1L, 10L), format = "%Y-%m-%d"))
  hit <- regmatches(x, regexec("^[0-9]{4}-[0-9]{2}-[0-9]{2} ([0-9]{2}):([0-9]{2})(:([0-9]{2}))?$", x))
  sec <- vapply(hit, function(z) {
    if (length(z) < 3L) return(NA_real_)
    s <- if (length(z) >= 5L && nzchar(z[5L])) as.numeric(z[5L]) else 0
    as.numeric(z[2L]) * 3600 + as.numeric(z[3L]) * 60 + s
  }, numeric(1))
  list(day = day, sec = sec)
}

#' The timeframes that the dup table lists, one row for each. A row has the pair
#' the timeframe belongs to, whether it is a copied series (the whole shared
#' period) or a timeframe, and its number among the pair's timeframes (`nth` of
#' `of`). It also has the names of the two sensors as the findings give them,
#' what Metadata says about them, the measurements in the timeframe (`run`), and
#' where it begins and ends (`day0`/`sec0`, `day1`/`sec1`). NULL when the table
#' is not one the checks made.
#' @param dup_table The table of `.dup_series_findings()`: two rows per pair or
#'   timeframe, the first of them for sensor A.
#' @keywords internal
#' @noRd
.copied_frames <- function(dup_table) {
  tb <- dup_table
  if (!is.data.frame(tb) || nrow(tb) < 2L || nrow(tb) %% 2L != 0L ||
      !all(.COPIED_TABLE_COLS %in% names(tb))) return(NULL)
  a <- seq(1L, nrow(tb) - 1L, by = 2L); b <- a + 1L
  if (any(tb$Pair[a] != tb$Pair[b])) return(NULL)
  num <- function(x) suppressWarnings(as.numeric(gsub(",", "", as.character(x), fixed = TRUE)))
  of <- regmatches(as.character(tb$Timeframe[a]),
                   regexec("^([0-9,]+) of ([0-9,]+)$", as.character(tb$Timeframe[a])))
  nth <- vapply(of, function(z) if (length(z) == 3L) num(z[2L]) else 1, numeric(1))
  tot <- vapply(of, function(z) if (length(z) == 3L) num(z[3L]) else 1, numeric(1))
  from <- .copied_parse_when(tb$From[a]); to <- .copied_parse_when(tb$To[a])
  finding <- as.character(tb$Finding[a])
  data.frame(pair = as.integer(tb$Pair[a]),
             series = startsWith(finding, "TS_DUPLICATE_SERIES"),
             # A copied series the submitter has not answered "not a copy" for: the
             # table words it "TS_DUPLICATE_SERIES, Critical: ...", and it blocks.
             critical = startsWith(finding, "TS_DUPLICATE_SERIES, Critical"),
             nth = as.integer(nth), of = as.integer(tot),
             name_a = as.character(tb$Raw_data_identifier[a]),
             name_b = as.character(tb$Raw_data_identifier[b]),
             words_a = as.character(tb[["Measurement and height (Metadata)"]][a]),
             words_b = as.character(tb[["Measurement and height (Metadata)"]][b]),
             run = num(tb[["Same value as the other sensor"]][a]),
             day0 = from$day, sec0 = from$sec, day1 = to$day, sec1 = to$sec,
             stringsAsFactors = FALSE)
}

#' Chooses which pairs to plot, at most `cap`. Only pairs whose timeframe can be
#' placed in time are considered. The copied series that still block (Critical:
#' not yet answered "not a copy") come first, then the rest with the largest
#' first, where a pair's size is the number of measurements in its longest
#' timeframe. Pairs that block go first so that the cap never leaves out a pair
#' the submitter is asked about while drawing one that does not block.
#' @param fr .copied_frames().
#' @return list(pairs = the chosen pairs' numbers, in that order; total = how many
#'   pairs the table lists).
#' @keywords internal
#' @noRd
.copied_pick <- function(fr, cap = .COPIED_PLOT_CAP) {
  all_pairs <- unique(fr$pair)
  fr <- fr[!is.na(fr$day0) & !is.na(fr$day1), , drop = FALSE]
  size <- tapply(fr$run, fr$pair, max)
  blocks <- tapply(fr$critical, fr$pair, any)[names(size)]
  size <- size[order(!blocks, -size, as.integer(names(size)))]
  list(pairs = as.integer(names(size))[seq_len(min(length(size), cap))],
       total = length(all_pairs))
}

#' The measurements of the sensors whose identifiers are in `want`, read the way
#' the checks read them. The rows of those identifiers are cut out of each
#' timeseries sheet and passed to .dup_series_table, the checks' reader. It
#' decides which sheets, which value columns and which timestamps are readable.
#' Time is in seconds since 1970 on the file's own clock, as `.dup_stamp_keys`
#' reads it.
#' @return A named list of data.frames (t, v) in time order, one value to a
#'   time;
#'   the names are the identifier and the value column joined with the unit
#'   separator character (\u001f). NULL when none was found.
#' @keywords internal
#' @noRd
.copied_series <- function(sheets, want) {
  if (is.data.frame(sheets)) sheets <- list(Data = sheets)
  cut <- list()
  for (nm in find_ts_sheets(sheets)) {
    df <- sheets[[nm]]
    hit <- which(as.character(df[[find_rdi_col(df)]]) %in% want)
    if (length(hit)) cut[[nm]] <- as.data.frame(df)[hit, , drop = FALSE]
  }
  if (!length(cut)) return(NULL)
  tb <- .dup_series_table(cut)
  rm(cut)
  if (is.null(tb)) return(NULL)
  s <- tb$s
  k <- tb$tkey[s$sid]
  ok <- !is.na(k)
  s <- s[ok]; k <- k[ok]
  day <- k %/% 1e5
  ud <- unique(day)
  t <- as.numeric(.dup_key_date(ud))[match(day, ud)] * 86400 + k %% 1e5
  sr <- tb$series[match(s$sr, tb$series$sr), ]
  id <- paste(sr$rdi, sr$col, sep = "\u001f")
  out <- list()
  for (g in unique(id)) {
    i <- which(id == g)
    x <- data.frame(t = t[i], v = s$val[i])
    x <- x[order(x$t), , drop = FALSE]
    out[[g]] <- x[!duplicated(x$t), , drop = FALSE]
  }
  out
}

#' The series a sensor's name in the dup table stands for: the finding names a
#' sensor "X" or, in a file with several value columns, "X, column c".
#' @param name The name; @param have The names of the series read.
#' @return The name of the series in `have` ("identifier<US>column"), or NA.
#' @keywords internal
#' @noRd
.copied_resolve <- function(name, have) {
  hit <- regmatches(name, regexec("^(.*), column (.*)$", name))[[1L]]
  if (length(hit) == 3L) {
    g <- paste(hit[2L], hit[3L], sep = "\u001f")
    if (g %in% have) return(g)
  }
  g <- have[startsWith(have, paste0(name, "\u001f"))]
  if (length(g) == 1L) g else NA_character_
}

#' Gives the stretch that each of a sensor's measurements belongs to: a new
#' stretch starts where the step from the previous measurement is longer than
#' `steps` times the sensor's own median step (a gap). The stretches are worked
#' out on the whole series, before any thinning for the plot, and are carried
#' with the measurements, so thinning neither creates nor hides a gap.
#' @param t The times of the sensor's measurements (seconds since 1970), no two
#'   alike, in any order.
#' @param steps How many median steps make a gap.
#' @return An integer per measurement, 1 for the first stretch in time, 2 for the
#'   next, and so on. One stretch when the series has fewer than 2 measurements.
#' @keywords internal
#' @noRd
.copied_segments <- function(t, steps = .COPIED_GAP_STEPS) {
  n <- length(t)
  if (n < 2L) return(rep(1L, n))
  o <- order(t)
  d <- diff(t[o])
  limit <- steps * stats::median(d)
  seg <- rep(1L, n)
  if (is.finite(limit) && limit > 0) seg[o] <- 1L + c(0L, cumsum(d > limit))
  seg
}

#' Where a sensor has measurements: each stretch of .copied_segments, from its
#' first measurement to its last.
#' @param t The times of the measurements; @param seg Their stretches.
#' @return A data.frame (xmin, xmax; seconds since 1970), one row per stretch, in
#'   time order.
#' @keywords internal
#' @noRd
.copied_covered <- function(t, seg) {
  if (!length(t)) return(data.frame(xmin = numeric(0), xmax = numeric(0)))
  out <- data.frame(xmin = as.numeric(tapply(t, seg, min)),
                    xmax = as.numeric(tapply(t, seg, max)))
  out[order(out$xmin), , drop = FALSE]
}

#' The stretches to shade: in each timeframe, where both sensors have measurements.
#' That is the timeframe cut to the stretches of the first sensor and to those of
#' the second. A timeframe with nothing left (it should not happen: both sensors
#' have a measurement at its start and its end) is shaded whole.
#' @param frames The pair's timeframes, with `t0` and `t1` (seconds since 1970).
#' @param cov_a,cov_b Where each sensor has measurements (.copied_covered).
#' @return A data.frame (xmin, xmax), in time order.
#' @keywords internal
#' @noRd
.copied_shade <- function(frames, cov_a, cov_b) {
  none <- data.frame(xmin = numeric(0), xmax = numeric(0))
  if (!nrow(frames)) return(none)
  # The parts of (lo, hi) that lie in one of the stretches `cov`.
  inside <- function(lo, hi, cov) {
    if (!nrow(cov)) return(none)
    x0 <- pmax(lo, cov$xmin); x1 <- pmin(hi, cov$xmax)
    data.frame(xmin = x0[x1 > x0], xmax = x1[x1 > x0])
  }
  out <- lapply(seq_len(nrow(frames)), function(i) {
    ra <- inside(frames$t0[i], frames$t1[i], cov_a)
    rab <- do.call(rbind, lapply(seq_len(nrow(ra)), function(k) inside(ra$xmin[k], ra$xmax[k], cov_b)))
    if (is.null(rab) || !nrow(rab)) data.frame(xmin = frames$t0[i], xmax = frames$t1[i]) else rab
  })
  out <- do.call(rbind, out)
  out <- out[order(out$xmin), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' The axis of a panel over `span` days: the breaks and the labels of its dates.
#' @keywords internal
#' @noRd
.copied_axis <- function(span) {
  if (!is.finite(span) || span <= 0) span <- 1
  if (span <= 60) list(breaks = sprintf("%d day", as.integer(max(1, ceiling(span / 6)))),
                       labels = "%d %b")
  else if (span <= 800) list(breaks = sprintf("%d month", as.integer(max(1, ceiling(span / 30.4 / 6)))),
                             labels = "%b %Y")
  else list(breaks = sprintf("%d year", as.integer(max(1, ceiling(span / 365 / 6)))), labels = "%Y")
}

#' A unit as the app writes it: "\u00b0C" for CELSIUS, C and \u00b0C, "m\u00b3/m\u00b3",
#' "%" and "Count"; any other unit as the file gives it.
#' @keywords internal
#' @noRd
.copied_unit_label <- function(u) {
  u <- trimws(as.character(u))
  lab <- c(celsius = "\u00b0C", c = "\u00b0C", "\u00b0c" = "\u00b0C", "m3/m3" = "m\u00b3/m\u00b3",
           "%" = "%", count = "Count")[tolower(u)]
  ifelse(is.na(lab), u, unname(lab))
}

#' The y axis title of a pair's panels: the measurement and its unit when both
#' sensors have them in common, "Temperature (\u00b0C)", "Soil moisture (%)"; the
#' measurement alone when the file gives no unit for either; "Value" when the two
#' sensors differ in measurement or unit, or Metadata does not say. The measurement
#' is written as the findings write it (.dup_measurement_words), the unit as
#' .copied_unit_label.
#' @param md The Metadata sheet; @param rdi_a,col_a,rdi_b,col_b The two sensors.
#' @keywords internal
#' @noRd
.copied_yaxis <- function(md, rdi_a, col_a, rdi_b, col_b) {
  none <- .COPIED_TXT_YAXIS
  if (!is.data.frame(md) || !nrow(md)) return(none)
  ri <- find_col(md, "RAW_DATA_IDENTIFIER"); mi <- find_col(md, "MICROCLIMATE_MEASUREMENT")
  ui <- find_col(md, "UNIT")
  if (is.na(ri) || is.na(mi)) return(none)
  find <- .dup_row_finder(md, md[[ri]])
  # The distinct values a sensor's Metadata rows give in a column.
  values <- function(rdi, col, ci) {
    if (is.na(ci)) return(character(0))
    v <- trimws(as.character(md[[ci]][find(rdi, col)$rows]))
    unique(v[!is.na(v) & nzchar(v)])
  }
  meas <- list(values(rdi_a, col_a, mi), values(rdi_b, col_b, mi))
  if (any(lengths(meas) != 1L) || !identical(toupper(meas[[1L]]), toupper(meas[[2L]]))) return(none)
  words <- .dup_measurement_words(meas[[1L]])
  unit <- list(values(rdi_a, col_a, ui), values(rdi_b, col_b, ui))
  if (all(lengths(unit) == 0L)) return(words)
  if (any(lengths(unit) != 1L)) return(none)
  lab <- .copied_unit_label(c(unit[[1L]], unit[[2L]]))
  if (lab[1L] != lab[2L]) return(none)
  sprintf("%s (%s)", words, lab[1L])
}

#' One panel: the two sensors, A thick and solid, B thinner and dashed over it,
#' with the shaded stretches behind. The ggplot2 look of the flagged-sensor plots.
#' The lines have no legend (the top panel's title names them); only the shaded
#' area has a key, in the top panel.
#' @param a,b The sensors (t, v), already cut to what is drawn, with `seg`, the stretch
#'   of each measurement (.copied_segments): a line is drawn within a stretch only,
#'   never across a gap. Without `seg` the sensor is one stretch.
#' @param rects The shaded stretches (data.frame xmin, xmax, seconds since 1970).
#' @param xlim The time range shown (seconds since 1970).
#' @param legend TRUE for the key of the shaded area.
#' @param ylab The title of the y axis (.copied_yaxis).
#' @keywords internal
#' @noRd
.copied_panel <- function(a, b, rects, xlim, title, legend = FALSE, lw = 1, edge = NULL,
                          ylab = .COPIED_TXT_YAXIS) {
  to_t <- function(x) as.POSIXct(x, origin = "1970-01-01", tz = "UTC")
  seg_of <- function(s) if (is.null(s$seg)) rep(1L, nrow(s)) else s$seg
  df <- rbind(data.frame(.dt = to_t(a$t), .v = a$v, .seg = seg_of(a), sensor = "A",
                         stringsAsFactors = FALSE),
              data.frame(.dt = to_t(b$t), .v = b$v, .seg = seg_of(b), sensor = "B",
                         stringsAsFactors = FALSE))
  rc <- data.frame(xmin = to_t(rects$xmin), xmax = to_t(rects$xmax), shade = .COPIED_TXT_SHADE)
  ax <- .copied_axis((xlim[2L] - xlim[1L]) / 86400)
  p <- ggplot2::ggplot() +
    ggplot2::geom_rect(data = rc, inherit.aes = FALSE,
                       ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = shade),
                       alpha = 0.35) +
    # One line for each stretch of measurements (group = .seg), so a gap is left open.
    ggplot2::geom_line(data = df[df$sensor == "A", , drop = FALSE],
                       ggplot2::aes(x = .dt, y = .v, group = .seg, colour = sensor,
                                    linetype = sensor, linewidth = sensor)) +
    ggplot2::geom_line(data = df[df$sensor == "B", , drop = FALSE],
                       ggplot2::aes(x = .dt, y = .v, group = .seg, colour = sensor,
                                    linetype = sensor, linewidth = sensor)) +
    # The edge a zoomed panel is about: a thin dark line (not dashed, B is).
    (if (!is.null(edge)) ggplot2::geom_vline(xintercept = to_t(edge), colour = "grey25",
                                             linewidth = 0.3)) +
    # No legend for the lines: the title of the top panel says which is which.
    ggplot2::scale_colour_manual(values = .COPIED_COLOURS, name = NULL, drop = FALSE,
                                 guide = "none") +
    ggplot2::scale_linetype_manual(values = .COPIED_LINETYPES, name = NULL, drop = FALSE,
                                   guide = "none") +
    ggplot2::scale_linewidth_manual(values = .COPIED_LINEWIDTHS * lw, name = NULL, drop = FALSE,
                                    guide = "none") +
    ggplot2::scale_fill_manual(values = stats::setNames(.COPIED_SHADE, .COPIED_TXT_SHADE),
                               name = NULL,
                               guide = if (legend) ggplot2::guide_legend(override.aes = list(alpha = 0.35))
                                       else "none") +
    ggplot2::scale_x_datetime(date_breaks = ax$breaks, date_labels = ax$labels,
                              expand = ggplot2::expansion(mult = 0.01)) +
    ggplot2::coord_cartesian(xlim = to_t(xlim)) +
    ggplot2::labs(x = NULL, y = ylab, title = title) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 10, face = "bold"),
      plot.title.position = "plot",
      axis.text.x = ggplot2::element_text(size = 9),
      legend.position = if (legend) "top" else "none",
      legend.justification = "left",
      legend.text = ggplot2::element_text(size = 9),
      legend.key.width = ggplot2::unit(1.5, "cm"),
      legend.key.height = ggplot2::unit(0.4, "cm"))
  p
}

#' The caption of a plot, in the words of the findings: the two sensors with
#' what Metadata says about them, and the timeframe from ... to ..., with the
#' dates written by `.dup_when_phrase` as the findings write them. This is so
#' for a copied series and for a pair with one timeframe; for a pair with
#' several timeframes, the words are as built.
#' @param fr The pair's timeframes (.copied_frames rows); @param j The one the
#'   zoomed panels show (the longest).
#' @keywords internal
#' @noRd
.copied_caption <- function(fr, j) {
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  who <- paste0(fr$name_a[j], " (", fr$words_a[j], ") and ", fr$name_b[j], " (", fr$words_b[j], ")")
  when <- .dup_when_phrase(fr$day0[j], fr$sec0[j], fr$day1[j], fr$sec1[j], ", ")
  m <- nrow(fr)
  if (isTRUE(fr$series[j]))
    return(paste0(who, ": identical measurements at every time both sensors have a measurement",
                  when, "."))
  if (m == 1L)
    return(paste0(who, ": identical measurements at ", big(fr$run[j]), " consecutive times", when, "."))
  paste0(who, ": ", big(m), " timeframes of consecutive measurements that are the same in both ",
         "sensors, all shaded in the top plot. The two zoomed plots show the longest, timeframe ",
         big(fr$nth[j]), " of ", big(fr$of[j]), ": ", big(fr$run[j]), " consecutive measurements", when, ".")
}

#' The alt text of a plot.
#' @keywords internal
#' @noRd
.copied_alt <- function(fr, j) {
  paste0("Line plot of ", fr$name_a[j], " (solid line) and ", fr$name_b[j],
         " (dashed line) over the period both have measurements, with their identical ",
         "measurements shaded. Below it, two zoomed plots: where the identical measurements ",
         "begin (left) and where they end (right). ", .copied_caption(fr, j))
}

#' Draw one pair to a PNG: the top panel (both sensors over the period they
#' share, every timeframe shaded where both sensors have measurements; the line
#' decimated as the flagged-sensor plots do when long) and the two zoomed panels
#' (the start and the end of the longest timeframe, `.COPIED_ZOOM_DAYS` either
#' side, or `.COPIED_ZOOM_STEPS` steps of the coarser sensor when that is
#' longer, never decimated). A sensor's line is broken where it has a gap
#' (.copied_segments).
#' @param fr The pair's timeframes, with `t0` and `t1` (seconds since 1970) added.
#' @param sa,sb The two sensors (t, v).
#' @param ylab The title of the y axis (.copied_yaxis).
#' @return The path, or NULL when the pair cannot be drawn.
#' @keywords internal
#' @noRd
.copied_render_pair <- function(fr, sa, sb, png_path, ylab = .COPIED_TXT_YAXIS) {
  if (is.null(sa) || is.null(sb) || nrow(sa) < 2L || nrow(sb) < 2L) return(NULL)
  lo <- min(max(min(sa$t), min(sb$t)), fr$t0)
  hi <- max(min(max(sa$t), max(sb$t)), fr$t1)
  if (!is.finite(lo) || !is.finite(hi) || hi <= lo) return(NULL)
  # The stretches of measurements of each sensor (a gap is a step longer than 3 of its
  # own median steps), worked out on the whole series before anything is thinned, and
  # carried in `seg`. The shading is each timeframe where both sensors have measurements.
  sa$seg <- .copied_segments(sa$t); sb$seg <- .copied_segments(sb$t)
  rects <- .copied_shade(fr, .copied_covered(sa$t, sa$seg), .copied_covered(sb$t, sb$seg))
  # The top panel: the period both have measurements in, the line decimated. The first
  # and the last measurement of every stretch are kept, so a short stretch stays.
  thin <- function(s) {
    x <- s[s$t >= lo & s$t <= hi, , drop = FALSE]
    if (nrow(x) < 2L) return(x)
    ends <- which(c(TRUE, diff(x$seg) != 0L) | c(diff(x$seg) != 0L, TRUE))
    keep <- sort(unique(c(.decimate_flagged_line(seq_len(nrow(x)), x$v), ends)))
    x[keep, , drop = FALSE]
  }
  # The zoomed panels show every measurement in the window, plus one measurement
  # before the window and one after it, so the lines reach the panel's edges.
  # These two are included whether or not they lie in the same stretch, and a
  # gap there stays open.
  window <- function(s, from, to) {
    i <- which(s$t >= from & s$t <= to)
    if (!length(i)) return(s[0L, , drop = FALSE])
    s[max(1L, min(i) - 1L):min(nrow(s), max(i) + 1L), , drop = FALSE]
  }
  step <- function(s) {
    d <- diff(s$t[s$t >= lo & s$t <= hi])
    if (length(d)) stats::median(d) else NA_real_
  }
  cad <- max(step(sa), step(sb), na.rm = TRUE)
  if (!is.finite(cad) || cad <= 0) cad <- 3600
  half <- max(.COPIED_ZOOM_DAYS * 86400, .COPIED_ZOOM_STEPS * cad)
  j <- which.max(fr$run)
  m <- nrow(fr)
  # The top panel's title names the two sensors (wrapped when the names are long).
  top_title <- paste(strwrap(.copied_txt_top(fr$name_a[j], fr$name_b[j]), width = 105L),
                     collapse = "\n")
  p_top <- .copied_panel(thin(sa), thin(sb), rects, c(lo, hi), top_title, legend = TRUE, lw = 0.6,
                         ylab = ylab)
  zoom <- function(edge, at)
    .copied_panel(window(sa, at - half, at + half), window(sb, at - half, at + half), rects,
                  c(at - half, at + half), .copied_txt_zoom(edge, fr$nth[j], m), edge = at,
                  ylab = ylab)
  p_start <- zoom("Start", fr$t0[j]); p_end <- zoom("End", fr$t1[j])
  all_p <- cowplot::plot_grid(
    p_top, cowplot::plot_grid(p_start, p_end, ncol = 2, align = "h"),
    ncol = 1, rel_heights = c(1.15, 1))
  device <- if (exists(".utf8_png_device", mode = "function")) .utf8_png_device() else NULL
  ok <- tryCatch({
    if (is.null(device))
      ggplot2::ggsave(png_path, all_p, width = 8.5, height = 6, dpi = 130, units = "in", bg = "white")
    else
      ggplot2::ggsave(png_path, all_p, width = 8.5, height = 6, dpi = 130, units = "in", bg = "white",
                      device = device)
    TRUE
  }, error = function(e) FALSE)
  if (isTRUE(ok) && file.exists(png_path)) png_path else NULL
}


#' The plots of the copied pairs of a dataset: one PNG per pair, drawn from the table
#' of the "Identical measurements" tab. Two ways to call it:
#'
#' * the build (`outdir` given): the PNGs are written to `outdir`
#'   (copied_01.png, ...) with a `_manifest.csv` (file, pair, caption, alt,
#'   severity, code, name_a, name_b) and a `_summary.csv` (pairs_total,
#'   pairs_shown), which the app's Timeseries findings tab reads when a build
#'   has made them (.app_copied_ts_section). Files of an earlier run are removed
#'   first, so a dataset with nothing to plot never shows an old plot.
#' * the check's previews (`outdir` NULL, `cache` given): the PNGs are kept in `cache`
#'   under a name that is a key of what they show (.copied_pair_key), drawn once and
#'   found again by a later check that would draw the same; nothing else is written.
#'
#' With a `cache` the build also takes a pair from it when it is there (it is copied to
#' the build's folder) and draws it itself when it is not: a build never needs the
#' previews. The key leaves out the severity, so a pair answered "not a copy" (Critical
#' to Major) is the same picture.
#'
#' At most `cap` pairs, the copied series that still block first, then the largest
#' timeframes; a pair with several timeframes is drawn with all of them shaded and the
#' zoomed panels on the longest. Nothing is detected here: the pairs and their
#' timeframes are the rows of `dup_table`.
#'
#' @param dup_table The table the checks leave on the time series result
#'   (`dup_table`): two rows per pair or timeframe. NULL or empty draws nothing.
#' @param sheets The dataset's sheets as the checks saw them (the cleaned ones).
#' @param outdir The build's folder, or NULL for the previews.
#' @param cap The most pairs drawn.
#' @param cache The folder of the kept pictures, or NULL.
#' @param deadline A time (on the clock of `proc.time()[["elapsed"]]`) after which no
#'   further pair is started; the rest count as not drawn.
#' @param stats An environment, or NULL. It is given `planned` (the pairs chosen),
#'   `failed` (those not drawn, for whatever reason) and `errors` (the message of each
#'   error), which a NULL result cannot carry. Without it a plot that fails is a warning.
#' @return A list, one entry per plot (path, pair, caption, alt, key, reused,
#'   severity, code, name_a, name_b), with the attributes `total` (the pairs in
#'   the table) and `shown`; NULL when none was drawn.
#' @keywords internal
#' @noRd
.build_copied_pair_plots <- function(dup_table, sheets, outdir, cap = .COPIED_PLOT_CAP,
                                     cache = NULL, deadline = NULL, stats = NULL) {
  if (!is.null(outdir)) {
    stale <- c(list.files(outdir, "^copied_[0-9]+[.]png$", full.names = TRUE),
               file.path(outdir, c("_manifest.csv", "_summary.csv")))
    unlink(stale[file.exists(stale)])
  }
  note <- function(...) if (is.environment(stats)) list2env(list(...), envir = stats)
  note(planned = 0L, failed = 0L, errors = character(0))
  if (is.null(outdir) && is.null(cache)) return(NULL)   # nowhere to put a picture
  if (!requireNamespace("ggplot2", quietly = TRUE) ||
      !requireNamespace("cowplot", quietly = TRUE)) return(NULL)
  fr <- .copied_frames(dup_table)
  if (is.null(fr) || !nrow(fr) || is.null(sheets)) return(NULL)
  pick <- .copied_pick(fr, cap)
  if (!length(pick$pairs)) return(NULL)
  fr <- fr[fr$pair %in% pick$pairs & !is.na(fr$day0) & !is.na(fr$day1), , drop = FALSE]
  # The position of each timeframe in time: the day and the second of the day.
  # The second of the day is 0 (midnight) for a file that gives only dates.
  at <- function(day, sec) as.numeric(day) * 86400 + ifelse(is.na(sec), 0, sec)
  fr$t0 <- at(fr$day0, fr$sec0); fr$t1 <- at(fr$day1, fr$sec1)
  if (!is.null(outdir)) dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
  if (!is.null(cache)) dir.create(cache, recursive = TRUE, showWarnings = FALSE)
  mi <- if (is.list(sheets) && !is.data.frame(sheets))
          grep("^metadata$", names(sheets), ignore.case = TRUE)[1L] else NA_integer_
  md <- if (is.na(mi)) NULL else sheets[[mi]]
  # What a picture depends on besides the pair's own rows: what Metadata says about the
  # sensors (the axis title) and the size of the sheets the measurements are read from.
  shape <- list(.ts_label_sig(md), .ts_sheet_sig(sheets))
  frame_of <- function(p) { f <- fr[fr$pair == p, , drop = FALSE]; f[order(f$t0), , drop = FALSE] }
  kept <- function(k) if (is.na(k)) NA_character_ else file.path(cache, paste0(k, ".png"))
  late <- function() !is.null(deadline) && proc.time()[["elapsed"]] > deadline
  out <- list(); errs <- character(0); planned <- length(pick$pairs)
  # The measurements are read a few pairs at a time, and only for the sensors of
  # those pairs. This way a long timeseries sheet never gives up the rows of 40
  # sensors at once.
  for (ps in split(pick$pairs, ceiling(seq_along(pick$pairs) / .COPIED_READ_PAIRS))) {
    if (late()) { errs <- c(errs, "no time left to draw the rest"); break }
    keys <- vapply(ps, function(p) if (is.null(cache)) NA_character_
                                   else .copied_pair_key(frame_of(p), shape), "")
    have <- file.exists(vapply(keys, kept, ""))
    names_ab <- unique(unlist(fr[fr$pair %in% ps[!have], c("name_a", "name_b")]))
    ser <- if (any(!have))
      .copied_series(sheets, unique(c(names_ab, sub("^(.*), column .*$", "\\1", names_ab))))
    for (i in seq_along(ps)) {
      p <- ps[i]
      if (late()) { errs <- c(errs, "no time left to draw the rest"); break }
      f <- frame_of(p)
      j <- which.max(f$run)
      path <- if (is.null(outdir)) kept(keys[i])
              else file.path(outdir, sprintf("copied_%02d.png", length(out) + 1L))
      if (have[i]) {
        # Drawn before, by a check or by a build: nothing to read or draw.
        if (!is.null(outdir) && !isTRUE(file.copy(kept(keys[i]), path, overwrite = TRUE))) next
      } else {
        if (is.null(ser)) next
        ga <- .copied_resolve(f$name_a[1L], names(ser)); gb <- .copied_resolve(f$name_b[1L], names(ser))
        if (is.na(ga) || is.na(gb)) next
        # The axis title: the measurement and unit the two sensors have in common.
        ka <- strsplit(ga, "\u001f", fixed = TRUE)[[1L]]; kb <- strsplit(gb, "\u001f", fixed = TRUE)[[1L]]
        ylab <- tryCatch(.copied_yaxis(md, ka[1L], ka[2L], kb[1L], kb[2L]),
                         error = function(e) .COPIED_TXT_YAXIS)
        done <- tryCatch(.muffle_text_aes_warning(.copied_render_pair(f, ser[[ga]], ser[[gb]], path,
                                                                      ylab = ylab)),
                         error = function(e) {
                           errs <<- c(errs, conditionMessage(e))
                           if (!is.environment(stats))
                             warning(sprintf("[copied plots] plot failed for pair %d: %s", p,
                                             conditionMessage(e)))
                           NULL
                         })
        if (is.null(done)) { unlink(path); next }
      }
      out[[length(out) + 1L]] <- list(
        path = path, pair = p, caption = .copied_caption(f, j), alt = .copied_alt(f, j),
        key = keys[i], reused = isTRUE(have[i]),
        severity = if (any(f$critical)) "Critical" else "Major",
        code = if (any(f$series)) "TS_DUPLICATE_SERIES" else "TS_DUPLICATE_TIMEFRAME",
        name_a = f$name_a[j], name_b = f$name_b[j])
    }
    rm(ser)
  }
  note(planned = planned, failed = planned - length(out), errors = errs)
  if (!length(out)) return(NULL)
  if (!is.null(outdir)) {
    man <- data.frame(file = basename(vapply(out, `[[`, "", "path")),
                      pair = vapply(out, `[[`, 0L, "pair"),
                      caption = vapply(out, `[[`, "", "caption"),
                      alt = vapply(out, `[[`, "", "alt"),
                      severity = vapply(out, `[[`, "", "severity"),
                      code = vapply(out, `[[`, "", "code"),
                      # The two sensors, for the Findings tab's count of the sensors plotted.
                      name_a = vapply(out, `[[`, "", "name_a"),
                      name_b = vapply(out, `[[`, "", "name_b"), stringsAsFactors = FALSE)
    try(utils::write.csv(man, file.path(outdir, "_manifest.csv"), row.names = FALSE,
                         fileEncoding = "UTF-8"), silent = TRUE)
    try(utils::write.csv(data.frame(pairs_total = pick$total, pairs_shown = length(out)),
                         file.path(outdir, "_summary.csv"), row.names = FALSE), silent = TRUE)
  }
  attr(out, "total") <- pick$total
  attr(out, "shown") <- length(out)
  out
}
