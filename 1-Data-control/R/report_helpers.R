# =============================================================================
# report_helpers.R
#
# Helper functions for the PDF report templates (pipeline_report.Rmd and
# rejection_report.Rmd). render_report.R copies every function of the package,
# these included, into the environment in which the template is knitted.
#
# Apart from the functions that print for knitr, namely render_meta_table,
# render_sev_tables and render_rejection_sheets_table, these functions have no
# side effects. Each can be tried at the console with the package loaded,
# although several call helpers from other files, such as flags.R. For example:
#     dedup_by_values(data.frame(META_ID = c("A", "B"), HAB = c("F", "F")))
# =============================================================================


# -- Shared display constants ------------------------------------------------
# The universal "no value" sentinel in PDF tables and the Rmd: a hyphen. It was
# an em-dash until v0.9.98 (house style: no em-dashes in what a submitter reads).
# Defined once so a typography change happens in a single place.
.NO_VALUE <- "-"


# -- Plot status message (italicised inline message under a missing plot) ----
# Each plot chunk in pipeline_report.Rmd uses this as the caption under its
# plot:
#   `r plot_status_message("ts", "Time series")`
#
# generate_report_plots() leaves up to three files per plot in the plot
# directory: <name>.png, <name>.warning.txt and <name>.error.txt. The caption
# depends on which of them exist:
#   1. <name>.png and <name>.warning.txt: a coloured "Note:" box with the
#      warning text. It is as heavy as the status banner of the rejection PDF,
#      so a caveat on a successful plot is not skimmed past. It is raw LaTeX,
#      which pandoc preserves verbatim, because the inline R output lands
#      inside markdown text.
#   2. <name>.png alone: "". The plot succeeded, so no caption is needed.
#   3. No png but <name>.error.txt: a coloured "Error:" box saying the plot
#      could not be generated, followed by the reason that
#      generate_report_plots() wrote when the plot failed.
#   4. Neither a png nor <name>.error.txt: "*<DisplayName> plot not
#      available.*", e.g., for a clean dataset where the plot was not attempted.
plot_status_message <- function(name, display_name) {
  png_file  <- paste0(name, ".png")
  warn_file <- paste0(name, ".warning.txt")
  err_file  <- paste0(name, ".error.txt")

  # The "ts" plot emits one PNG per
  # (measurement, logger_type, sensor_code) combo - ts_NN_*.png files.
  # Treat the presence of ANY ts_*.png as "the ts plot was generated"
  # so the success branch below fires and no "not available" message is
  # emitted. Other plots (map, biomes, type, height) still use the
  # single-file convention; this short-circuit is name-gated to "ts".
  has_png <- file.exists(png_file)
  if (!has_png && identical(name, "ts")) {
    has_png <- length(list.files(".", pattern = "^ts_.*\\.png$")) > 0L
  }

  if (has_png) {
    if (file.exists(warn_file)) {
      msg <- paste(readLines(warn_file, warn = FALSE), collapse = " ")
      # Pandoc inline context: a blank line above and below the `r expr`
      # lets pandoc treat the output as its own paragraph, so the
      # \colorbox renders block-level (full text-width bar) rather than
      # being squeezed inline next to other content.
      return(sprintf(
        paste0(
          "\\begin{center}",
          "\\colorbox{notebg}{",
            "\\parbox{\\dimexpr\\linewidth-2\\fboxsep\\relax}{",
              "\\color{notefg}\\textbf{Note:} \\textit{%s}",
            "}",
          "}",
          "\\end{center}"
        ),
        msg))
    }
    return("")
  }
  if (file.exists(err_file)) {
    msg <- paste(readLines(err_file, warn = FALSE), collapse = " ")
    # Render the error in the same red-on-pale-red colorbox that the
    # Note: path uses, but with an "Error:" prefix so curators skimming
    # the PDF don't miss a failed plot. Pandoc-safe block-level output.
    return(sprintf(
      paste0(
        "\\begin{center}",
        "\\colorbox{notebg}{",
          "\\parbox{\\dimexpr\\linewidth-2\\fboxsep\\relax}{",
            "\\color{notefg}\\textbf{Error:} %s plot could not be generated. \\textit{%s}",
          "}",
        "}",
        "\\end{center}"
      ),
      display_name, msg))
  }
  sprintf("*%s plot not available.*", display_name)
}

# Convert SCREAMING_SNAKE_CASE column names to space-separated tokens so that
# kableExtra's fixed-width cells can word-wrap on natural breaks (LaTeX refuses
# to break on "_"). Used by render_meta_table for its column headers.
.humanise_underscore <- function(x) gsub("_", " ", x, fixed = TRUE)


# -- BEXIS.eval gate: any CRITICAL flag anywhere -----------------------------
# Returns TRUE if any sheet has a Critical finding. It checks every sheet, so a
# Critical check added later for any sheet (e.g., TIMESERIES, VEGETATION or
# SPECIES) automatically counts toward the BEXIS PASS/FAIL decision. The
# VEGETATION and SPECIES schema sheets have no Critical columns at the moment.
# Today the result is therefore the same as checking only METADATA, PEOPLE and
# TIMESERIES.
#
# `report` is the translate_errors()$report structure: a named list keyed by
# sheet (METADATA, PEOPLE, TIMESERIES, VEGETATION.METADATA, VEGETATION.DATA,
# SPECIES.DETAILS). Each entry has Critical, Major and Minor sub-lists with
# MISSING (character) and ERRORS (list). A missing sheet or sub-list counts as
# having no findings.
#
# @param report  The report object from translate_errors().
# @return        Logical scalar: TRUE if ANY sheet has at least one
#                entry in Critical$MISSING or Critical$ERRORS.
any_critical_error <- function(report) {
  if (is.null(report) || length(report) == 0L) return(FALSE)
  for (sheet_name in names(report)) {
    sheet_rep <- report[[sheet_name]]
    if (is.null(sheet_rep) || is.null(sheet_rep$Critical)) next
    if (length(sheet_rep$Critical$MISSING %||% character(0)) > 0L ||
        length(sheet_rep$Critical$ERRORS  %||% list())       > 0L) {
      return(TRUE)
    }
  }
  FALSE
}


# -- Text sanitation: strip control chars that break LaTeX -------------------
sanitize <- function(x) {
  if (is.null(x) || length(x) == 0) return("")
  x <- as.character(x)
  gsub("[\\x00-\\x1f\\x7f-\\x9f]", "", x, perl = TRUE)
}


# -- Opening single quotes ----------------------------------------------------
# The app's record of answers puts a sheet name or a value in straight quotes
# (e.g., "Treat the 'Vegetation data' sheet as ..."). LaTeX sets every straight
# ' as a closing quote, so without this both quotes around Vegetation data would
# be set as closing ones in the PDFs (check, section 6 and the rejection PDF).
# This turns a ' into the opening quote character (U+2018), which xelatex sets
# as an opening quote, when the ' is at the start of the text or after a space
# or an opening bracket, and is followed by a character that is not a space. An
# apostrophe inside a word (e.g., "sensor's", "sensors'") and a closing quote
# stay as they are, and LaTeX still sets those as closing quotes. It runs before
# the LaTeX escape, which leaves the character alone.
#' @noRd
.pdf_open_quotes <- function(x) {
  x <- as.character(x)
  x <- gsub("(^|[[:space:](\\[])'(?=[^[:space:]'])", "\\1\u2018", x, perl = TRUE)
  # The same for a straight double quote, which LaTeX also sets as a closing
  # one: a question title with quotes of its own is quoted in double quotes in
  # the record's "still unanswered" line (.app_titles_phrase).
  gsub("(^|[[:space:](\\[])\"(?=[^[:space:]\"])", "\\1\u201C", x, perl = TRUE)
}


# -- LaTeX escape + soft break at underscores -------------------------------
# Long SCREAMING_SNAKE identifiers (VEGETATION_METADATA, MULTILAYER_VEGETATION,
# MICROCLIMATE_MEASUREMENT, ...) overflow fixed-width table cells, because LaTeX
# treats them as one unbreakable token and has no break point at `_`. This
# function lets them wrap inside the cells of the Section 5 Transformations
# table without widening the column. Compared with a bare gsub it does two
# things:
#   1. It escapes the LaTeX special characters first, so arbitrary submitter
#      text (which can contain `%`, `&`, `$`, ...) doesn't crash xelatex.
#      Callers must therefore use `kable(..., escape = FALSE)`, because the
#      returned string is already LaTeX-ready.
#   2. It inserts `\allowbreak{}` after each escaped underscore. This is a
#      zero-width break opportunity, so the line can break there when the
#      identifier does not fit.
#
# The backslash is first replaced by a placeholder, and turned into
# \textbackslash{} only at the very end. Replacing it up front would be the
# obvious move, because it stops the backslashes added by the other rules from
# being escaped again. But \textbackslash{} contains braces, and the brace rules
# would then escape those, giving \textbackslash\{\}, which is typeset as "\{}"
# instead of a backslash. The placeholder keeps those braces out of the brace
# rules and still avoids the double escaping. The rules for ~, ^ and _ also add
# braces, but they run after the brace rules, so they are safe.
latex_break_at_underscore <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  # \001 is the sentinel. sanitize() strips the C0 control range from the cells
  # of render_meta_table() before this runs, but not from the Finding cells of
  # render_sev_tables(), where a \001 would print as a backslash.
  sentinel <- "\001"
  x <- gsub("\\", sentinel,              x, fixed = TRUE)
  x <- gsub("&",  "\\&",                 x, fixed = TRUE)
  x <- gsub("%",  "\\%",                 x, fixed = TRUE)
  x <- gsub("#",  "\\#",                 x, fixed = TRUE)
  x <- gsub("$",  "\\$",                 x, fixed = TRUE)
  x <- gsub("{",  "\\{",                 x, fixed = TRUE)
  x <- gsub("}",  "\\}",                 x, fixed = TRUE)
  x <- gsub("~",  "\\textasciitilde{}",  x, fixed = TRUE)
  x <- gsub("^",  "\\textasciicircum{}", x, fixed = TRUE)
  # Underscores: escape AND insert a zero-width break opportunity so
  # paragraph filler can wrap inside long identifiers.
  x <- gsub("_", "\\_\\allowbreak{}", x, fixed = TRUE)
  gsub(sentinel, "\\textbackslash{}", x, fixed = TRUE)
}


# -- LaTeX escape for INLINE `r ... ` interpolation ---------------------------
# knitr does not escape the output of an inline expression (`r ...`): it is put
# into the .tex as it is. Table cells are protected by
# latex_break_at_underscore() before kable(escape = FALSE), but inline text had
# no such protection, so any LaTeX special character in it produced broken TeX
# and a failed render. The pipeline survives a failed render by design, which
# left the submitter with a run that had no PDF and no stated reason.
#
# This escapes the same ten special characters as latex_break_at_underscore(),
# but without its \allowbreak{}, which lets long identifiers wrap in narrow
# table cells and would only clutter running text.
#
# Use it on the final composed string of an inline helper, not on its parts. The
# literal text around the submitter's text is plain prose with no LaTeX markup,
# and it has special characters of its own (e.g., the "#[NNNN]" placeholder and
# "arrow::read_parquet()"), so escaping the whole sentence once is simpler and
# covers them.
latex_escape_inline <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  # Backslash is parked as a sentinel rather than replaced outright. Its
  # replacement (\textbackslash{}) CONTAINS braces, so escaping it first and
  # then escaping braces turns it into \textbackslash\{\}, which renders as
  # "\{}" instead of a backslash. Parking it, escaping everything else, then
  # substituting at the end keeps the introduced braces out of the brace pass.
  #
  # \001 is the sentinel. sanitize() strips the C0 control range from most
  # submitter text before this runs, but not from all of it (LOGGER_TYPE and
  # UNIT in build_abstract_tail(), for one), where a \001 would print as a
  # backslash.
  sentinel <- "\001"
  x <- gsub("\\", sentinel, x, fixed = TRUE)
  x <- gsub("&",  "\\&", x, fixed = TRUE)
  x <- gsub("%",  "\\%", x, fixed = TRUE)
  x <- gsub("#",  "\\#", x, fixed = TRUE)
  x <- gsub("$",  "\\$", x, fixed = TRUE)
  x <- gsub("_",  "\\_", x, fixed = TRUE)
  x <- gsub("{",  "\\{", x, fixed = TRUE)
  x <- gsub("}",  "\\}", x, fixed = TRUE)
  # These two also introduce braces, so they must follow the brace pass.
  x <- gsub("~",  "\\textasciitilde{}",  x, fixed = TRUE)
  x <- gsub("^",  "\\textasciicircum{}", x, fixed = TRUE)
  gsub(sentinel, "\\textbackslash{}", x, fixed = TRUE)
}

# An email address as a clickable mailto link: the MDB contact address in both
# report templates, and an author's plain address in the Authorship block of
# pipeline_report.Rmd. The link target takes the address as it is: hyperref
# reads an underscore there correctly even inside another command's argument
# (checked with xelatex), and .mdb_contact_ok(), like the Authorship block's own
# check, admits nothing else that LaTeX treats specially. The visible text is
# escaped, and \mbox keeps the address on one line.
latex_mailto <- function(addr) {
  sprintf("\\href{mailto:%s}{\\mbox{%s}}", addr, latex_escape_inline(addr))
}


# -- Extra soft breaks at URL delimiters -------------------------------------
# DOIs with the full https:// prefix can run past 40 characters (e.g.,
# "https://doi.org/10.1000/j.soilex.2023.100001"). Widening the URL column does
# not scale to longer DOIs, so this inserts a zero-width break opportunity after
# each URL delimiter, and TeX can wrap inside the URL.
#
# It runs after latex_break_at_underscore(), which has already escaped the LaTeX
# specials. `&` is one of them: by then it is written as `\&`, and the break
# goes after it. The other delimiters are not LaTeX specials, so this is only a
# visual wrapping step.
#
# The break points are:
#   - `/`, `.` and `:`: the separators of the scheme and the path
#   - `?`, `&` and `=`: the separators of the query string
#   - `-`: the hyphen, common in DOI suffixes and paper slugs
latex_break_at_url_delims <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  # Character class `[/.:?&=-]` - the trailing `-` is literal (not a range
  # marker) because it's at the end of the class.
  gsub("([/.:?&=-])", "\\1\\\\allowbreak{}", x)
}


# -- Safe column accessor: sanitized unique non-empty values or fallback -----
safe_col <- function(df, col, sep = "; ", fallback = .NO_VALUE) {
  if (!col %in% names(df)) return(fallback)
  vals <- unique(sanitize(df[[col]]))
  vals <- vals[vals != "" & !is.na(vals)]
  if (length(vals) == 0) return(fallback)
  # Escaped here, not by the caller: every use of this is an inline `r ` in the
  # report, so the result goes straight into the .tex. It never feeds a kable,
  # so there is no double-escaping risk.
  latex_escape_inline(paste(vals, collapse = sep))
}


# -- Dedup rows by value columns; concatenate key column values --------------
#  Used by categorized metadata tables: collapse identical rows, preserve the
#  list of META_IDs that share those values in the key column.
dedup_by_values <- function(df, key_col = "META_ID") {
  if (!is.data.frame(df) || nrow(df) == 0) return(df)
  if (!key_col %in% names(df)) return(unique(df))
  val_cols <- setdiff(names(df), key_col)
  if (length(val_cols) == 0) return(unique(df))

  # Group by value-column tuple; aggregate keys per group.
  key_str <- do.call(paste, c(lapply(df[val_cols], function(x) {
    ifelse(is.na(x), "\u0002NA\u0002", as.character(x))
  }), sep = "\u0001"))
  grp <- match(key_str, unique(key_str))

  out <- df[!duplicated(grp), , drop = FALSE]
  agg_keys <- tapply(as.character(df[[key_col]]), grp,
                     function(x) paste(unique(x), collapse = "; "))
  out[[key_col]] <- unname(agg_keys[as.character(seq_along(unique(grp)))])
  rownames(out) <- NULL
  out[, c(key_col, val_cols), drop = FALSE]
}


# -- Build a compact date string (YYYY-MM-DD) from Y/M/D columns, or dash ----
# Uses the same approach as build_date_from_components() in assemble_bexis.R.
# The assembled string is parsed with `as.Date(..., format = "%Y-%m-%d")`, so an
# impossible combination, such as Feb 30, day 32 or month 13, comes back as NA.
# It is then shown as .NO_VALUE instead of a misleading "2020-02-30". This is a
# separate copy of that approach, not a call to that function.
compose_date <- function(df, y, m, d) {
  if (!all(c(y, m, d) %in% names(df))) return(rep(.NO_VALUE, nrow(df)))
  yi <- suppressWarnings(as.integer(df[[y]]))
  mi <- suppressWarnings(as.integer(df[[m]]))
  di <- suppressWarnings(as.integer(df[[d]]))
  good <- !is.na(yi) & !is.na(mi) & !is.na(di)

  out <- rep(.NO_VALUE, length(yi))
  if (any(good)) {
    str <- sprintf("%04d-%02d-%02d", yi[good], mi[good], di[good])
    parsed <- suppressWarnings(as.Date(str, format = "%Y-%m-%d"))
    out[good] <- ifelse(is.na(parsed), .NO_VALUE, format(parsed, "%Y-%m-%d"))
  }
  out
}


# -- Pick columns that exist; missing ones silently dropped ------------------
pick_cols <- function(df, cols) {
  present <- intersect(cols, names(df))
  if (length(present) == 0) return(df[, character(0), drop = FALSE])
  df[, present, drop = FALSE]
}


# -- Render a kable with safe defaults for multi-page categorized tables -----
# Renders a longtable and uses kableExtra::column_spec to force text wrapping in
# the key column (the first one, usually META_ID) and in any other column whose
# widest entry is longer than `wide_col_threshold` characters. Without this, a
# single wide cell (e.g., "1; 2; ...; 144" for a deduplicated row spanning all
# sites, or a long EXPERIMENT_DESIGN string) silently pushes every following
# column off the right edge of the page. A longtable does not shrink to fit, and
# lets the table run past the text width.
#
# Parameters:
#    df                  data.frame to render.
#    caption             optional table caption.
#    key_width           fixed width of the first (key) column (default 3cm).
#    wide_col_width      fixed width of the other long-content columns
#                        (default 2.5cm).
#    url_col_width       fixed width of columns that look like URLs or DOIs
#                        (default 4cm). A DOI is an unbreakable token to LaTeX,
#                        about 25 characters, that does not fit in
#                        wide_col_width and would overflow into the next cell.
#    wide_col_threshold  columns whose widest entry, header included, is longer
#                        than this many characters get a fixed width
#                        (default 15).
#    font_size           table font size (default 9pt; the body text is 11pt).
#    cell_truncate_chars, max_rows
#                        the cell cut (default 250 characters) and the row cap
#                        (default 45 rows). Inf means the table is never cut, as
#                        for section 6's record of the submitter's answers. The
#                        footers of a cut table point to the review workbook and
#                        the metadata CSV, which hold the Metadata, not the record.
#    csv                 FALSE when the reader has no metadata CSV (the report
#                        and workbook built in the app), so the footer of a
#                        capped table names the review workbook alone.
render_meta_table <- function(df, caption = NULL,
                              key_width = "3cm",
                              wide_col_width = "2.5cm",
                              url_col_width = "4cm",
                              wide_col_threshold = 15L,
                              font_size = 9,
                              cell_truncate_chars = 250L,
                              max_rows = 45L,
                              csv = TRUE) {
  if (is.null(df) || nrow(df) == 0 || ncol(df) == 0) {
    cat("\n*No data available for this section.*\n\n")
    return(invisible(NULL))
  }

  # Cap very long metadata tables so one section can't run for pages. The
  # rows beyond the cap are never lost: the full set is in the METADATA tab
  # of the review workbook and in the metadata CSV. We keep the first
  # `max_rows` rows and append a single footer row that says where the rest
  # is (all columns coerced to character so the text row rbinds cleanly).
  if (is.finite(max_rows) && max_rows > 0L && nrow(df) > max_rows) {
    n_more <- nrow(df) - max_rows
    df <- df[seq_len(max_rows), , drop = FALSE]
    for (j in seq_along(df)) df[[j]] <- as.character(df[[j]])
    footer <- rep("", ncol(df))
    footer[1] <- sprintf(
      "... and %d more row%s - see the METADATA tab of the review workbook%s.",
      n_more, if (n_more == 1L) "" else "s",
      if (isTRUE(csv)) " and the metadata CSV" else "")
    df <- rbind(df, footer, stringsAsFactors = FALSE)
  }
  # Sanitize every character column to protect against LaTeX-unsafe content.
  for (j in seq_along(df)) {
    if (is.character(df[[j]]) || is.factor(df[[j]])) {
      df[[j]] <- sanitize(df[[j]])
    }
  }
  # Replace NA with .NO_VALUE (a hyphen) for display.
  for (j in seq_along(df)) {
    df[[j]][is.na(df[[j]])] <- .NO_VALUE
  }

  # Cells longer than `cell_truncate_chars` are cut, so that a single
  # multi-paragraph submitter note does not fill a whole PDF page. The full text
  # stays in the review workbook (every build has one), and the table only needs
  # to be a legible summary. A long SITE_COMMENTS cell is a typical case: one
  # such cell filled a full page.
  cut_note <- " [...truncated; the full text is in the review workbook]"
  if (is.finite(cell_truncate_chars) &&
      cell_truncate_chars > nchar(cut_note) + 10L) {
    for (j in seq_along(df)) {
      if (!is.character(df[[j]])) next
      too_long <- !is.na(df[[j]]) & nchar(df[[j]]) > cell_truncate_chars
      if (any(too_long)) {
        df[[j]][too_long] <- paste0(
          substr(df[[j]][too_long], 1L, cell_truncate_chars - nchar(cut_note)),
          cut_note
        )
      }
    }
  }

  # Replace underscores with spaces in the DISPLAYED column names so that
  # long headers (e.g. "SENSOR_SHIELDING_TYPE") word-wrap within their
  # fixed-width cell. Without this, LaTeX refuses to break on "_" and the
  # header text bleeds horizontally into the adjacent column's space,
  # producing visible overlap like "SENSOR_SHIELDINGSENSOR_SHIELDING_TYPE".
  # The underlying data column names are untouched - only the display.
  display_names <- .humanise_underscore(names(df))

  # Detect URL/DOI-shape columns + compute width decisions BEFORE the
  # escape pass. Done on ORIGINAL values because once we insert
  # `\allowbreak{}` between every URL delimiter, a simple grepl for
  # `doi.org` on the escaped string no longer matches reliably.
  # Also captures max char count per column for the width-threshold gate.
  #
  # DOI / URL column detection:
  #   (a) header contains "DOI" / "URL" / "LINK" (case-insensitive), OR
  #   (b) any cell matches a URL-like pattern (doi.org, http://, www.)
  .looks_like_url_col <- function(nm, values) {
    if (grepl("(DOI|URL|LINK)", toupper(nm))) return(TRUE)
    vals <- as.character(values)
    vals <- vals[!is.na(vals) & nzchar(vals) & vals != .NO_VALUE]
    if (length(vals) == 0L) return(FALSE)
    any(grepl("(doi\\.org|https?://|www\\.)", vals, ignore.case = TRUE))
  }
  is_url_col   <- logical(ncol(df))
  max_chars    <- integer(ncol(df))
  for (j in seq_along(df)) {
    col <- as.character(df[[j]])
    max_chars[j]  <- max(c(nchar(col), nchar(names(df)[j])), na.rm = TRUE)
    is_url_col[j] <- .looks_like_url_col(names(df)[j], df[[j]])
  }

  # Escape every character cell and insert `\allowbreak{}` at every underscore,
  # so that long SCREAMING_SNAKE identifiers wrap inside fixed-width cells. In
  # URL or DOI columns, also insert breaks at the URL delimiters (/ . : ? & =
  # -), so that a long DOI such as
  # `https://doi.org/10.1000/j.soilex.2023.100001`, which is 43+ characters
  # long, wraps inside the cell instead of overflowing. Widening the column
  # alone would not help with longer URLs.
  #
  # kable gets `escape = FALSE` because every cell is already LaTeX-ready.
  for (j in seq_along(df)) {
    if (is.character(df[[j]])) {
      df[[j]] <- latex_break_at_underscore(df[[j]])
      if (is_url_col[j]) {
        df[[j]] <- latex_break_at_url_delims(df[[j]])
      }
    }
  }

  kt <- knitr::kable(df, format = "latex", booktabs = TRUE,
                     longtable = TRUE, caption = caption,
                     linesep = "", escape = FALSE,
                     col.names = display_names)
  kt <- kableExtra::kable_styling(kt,
                                  latex_options = c("repeat_header"),
                                  font_size = font_size,
                                  full_width = FALSE)

  # Always force the first (key) column to a fixed width with wrapping -
  # this is the primary overflow driver when many META_IDs are concatenated.
  kt <- kableExtra::column_spec(kt, 1, width = key_width)

  # Force any other column whose widest entry exceeds the threshold to a
  # fixed width too, so long prose (SITE_COMMENTS, EXPERIMENT_DESIGN, DOIs)
  # can't blow the table out either. URL/DOI columns get a WIDER width
  # (4cm) on top of the URL-delimiter break hints above - the extra hints
  # are belt-and-braces for tokens with no natural delimiters, and the
  # width keeps short URLs on one line.
  for (j in seq_along(df)[-1]) {
    if (max_chars[j] > wide_col_threshold) {
      width_j <- if (is_url_col[j]) url_col_width else wide_col_width
      kt <- kableExtra::column_spec(kt, j, width = width_j)
    }
  }

  print(kt)
  cat("\n")
}


# -- Render the "what we found" table for a rejection report ----------------
#  Used by rejection_report.Rmd. Takes the sheets_present slot from a rejection
#  diagnostic (a named list of {cols, n_rows} per sheet) and renders a tidy
#  three-column table (sheet | size | columns). Long column lists wrap inside
#  the cell so very wide submissions don't overflow the page.
render_rejection_sheets_table <- function(sheets_present) {
  if (is.null(sheets_present) || length(sheets_present) == 0) {
    cat("\n*The submission contains no readable sheets.*\n\n")
    return(invisible(NULL))
  }

  rows <- lapply(names(sheets_present), function(nm) {
    sp <- sheets_present[[nm]]
    cols   <- sp$cols
    n_cols <- length(cols)
    n_rows <- if (is.null(sp$n_rows)) 0L else sp$n_rows
    cols_str <- if (n_cols == 0) "(no columns)" else paste(cols, collapse = ", ")
    data.frame(
      `Sheet`   = sanitize(nm),
      `Size`    = sprintf("%d cols x %d rows", n_cols, n_rows),
      `Columns` = sanitize(cols_str),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  })
  df <- do.call(rbind, rows)

  kt <- knitr::kable(df, format = "latex", booktabs = TRUE,
                     longtable = TRUE, linesep = "")
  kt <- kableExtra::kable_styling(kt,
                                  latex_options = c("repeat_header"),
                                  font_size = 9,
                                  full_width = FALSE)
  kt <- kableExtra::column_spec(kt, 1, width = "3cm")
  kt <- kableExtra::column_spec(kt, 2, width = "3cm")
  kt <- kableExtra::column_spec(kt, 3, width = "9cm")

  print(kt)
  cat("\n")
}


# Maps the old lowercase flag codes, which are the keys of the report object, to
# the flag codes of the glossary (in capitals). flags.R has the same map as
# .FLAG_RENAME, and the two copies should stay identical.
.BUILD_ERROR_TABLE_FLAG_RENAME <- c(
  rdi_ts_not_in_meta            = "CROSSREF_RDI_NOT_IN_METADATA",
  rdi_meta_not_in_ts            = "CROSSREF_RDI_NOT_IN_TIMESERIES",
  rdi_multisensor_unresolved    = "CROSSREF_RDI_MULTISENSOR_UNRESOLVED",
  duplicate_key                 = "CROSSREF_DUPLICATE_KEY",
  duplicate_meta_id             = "CROSSREF_DUPLICATE_META_ID",
  people_meta_id_invalid        = "CROSSREF_PEOPLE_META_ID_INVALID",
  people_linkage_incomplete     = "CROSSREF_PEOPLE_LINKAGE_INCOMPLETE",
  no_contactable_email          = "CROSSREF_NO_CONTACTABLE_EMAIL",
  missing_sheet                 = "CROSSREF_MISSING_SHEET",
  date_order_invalid            = "DATE_ORDER_INVALID",
  metadata_date_recovered       = "METADATA_DATE_RECOVERED",
  metadata_date_backfilled      = "METADATA_DATE_BACKFILLED",
  metadata_date_ts_mismatch     = "METADATA_DATE_TS_MISMATCH",
  ts_duplicate_row_collapsed       = "TS_DUPLICATE_ROW_COLLAPSED",
  ts_empty_rows_removed            = "TS_EMPTY_ROWS_REMOVED",
  headerless_text_columns_removed  = "TS_HEADERLESS_TEXT_COLUMNS_REMOVED",
  template_example_rows            = "TEMPLATE_EXAMPLE_ROWS_REMOVED",
  people_linkage_autofilled        = "PEOPLE_LINKAGE_AUTOFILLED",
  people_linkage_recovered         = "PEOPLE_LINKAGE_RECOVERED",
  duplicate_survey_id           = "CROSSREF_DUPLICATE_SURVEY_ID",
  survey_id_data_not_in_meta    = "CROSSREF_SURVEY_ID_DATA_NOT_IN_META",
  survey_id_people_not_in_meta  = "CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META",
  disambig_colname              = "SCHEMA_DISAMBIG_COLNAME",
  # Mirrors the additions to flags.R::.FLAG_RENAME.
  schema_missing_col            = "SCHEMA_MISSING_COLUMN",
  missing_rdi_col               = "CROSSREF_MISSING_RDI_COLUMN",
  no_timeseries                 = "CROSSREF_NO_TIMESERIES",
  habitat_pair_incomplete       = "HABITAT_PAIR_INCOMPLETE",
  # Per-type schema flags. Mirrors the additions to
  # flags.R::.FLAG_RENAME - the two maps must stay identical.
  schema_numeric                = "SCHEMA_NUMERIC_INVALID",
  schema_email                  = "SCHEMA_EMAIL_INVALID",
  schema_orcid                  = "SCHEMA_ORCID_INVALID",
  schema_doi                    = "SCHEMA_DOI_INVALID",
  # Not a rename. The finding has no column, and listing its code in this map
  # keeps build_error_table() from showing the code in the Column cell.
  CHECK_NOT_RUN                 = "CHECK_NOT_RUN"
)

# =============================================================================
# CURATOR-FACING DE-JARGON (shared by the PDF report + the review workbook)
# =============================================================================
# The transformation log records carry internal stage/kind tokens and notes
# with R type names and function syntax. Both the PDF (pipeline_report.Rmd) and
# the workbook (review_workbook.R) render these, so the plain-language mapping
# lives here as one source of truth. The raw _TRANSFORMATIONS.csv is untouched.

# What an Adjusted finding is, as opposed to a transformation. The app shows
# this text above its findings (.app_adjusted_note), and the PDF shows it in the
# "Automatic corrections" section, after "Adjusted:".
.ADJUSTED_MEANING <- paste(
  "we changed something in your data on an assumption, such as a coordinate or",
  "rows we left out. Please check each one. Transformations only change how a",
  "value is written (spelling, capitals, layout), never what it means.")

#' @keywords internal
#' @noRd
.STAGE_LABELS <- c(
  load                               = "Loaded the data",
  clean_ghosts                       = "Removed empty rows and columns",
  normalise_structure                = "Standardised the data layout",
  classify_sheets                    = "Identified the sheet types",
  check_date_components              = "Repaired year values",
  normalise_mojibake                 = "Fixed mis-encoded characters",
  canonicalise_time                  = "Standardised the time format",
  canonicalise_levels                = "Standardised category values",
  canonicalise_special               = "Standardised special fields",
  canonicalise_geo                   = "Reprojected coordinates to WGS84",
  repair_coordinates                 = "Repaired coordinate formatting",
  recover_ymd_from_excel_date        = "Recovered dates from Excel date values",
  recover_ts_date_components         = "Recovered timeseries dates",
  recover_metadata_dates             = "Recovered metadata dates",
  derive_date_components             = "Derived year, month and day parts",
  reconcile_multisensor_rdi          = "Made sensor identifiers unique",
  pad_schema_columns                 = "Added missing schema columns",
  reclassify_sheet                   = "Matched a sheet to the right type by its columns",
  backfill_rdi                       = "Filled in blank identifiers",
  owner_linkage                      = "Linked data owners",
  default_veg_trait                  = "Filled blank yes/no availability fields",
  default_sensor_shielding           = "Filled blank sensor shielding",
  canonicalise_meta_id               = "Renumbered duplicate row IDs",
  drop_na_ghost_rows                 = "Removed blank placeholder rows",
  normalise_na_sentinels             = "Standardised blank and missing values",
  recover_decimal_comma              = "Fixed decimal commas",
  canonicalise_logger_type           = "Standardised logger type names",
  validate_microclimate              = "Standardised measurement names",
  validate_geo_cc                    = "Standardised country codes",
  orcid_adjusted                    = "Fixed the ORCID formatting (hyphens and spaces)",
  split_habitat                      = "Split combined habitat type",
  pivot_timeseries                   = "Reshaped the timeseries",
  add_ts_derived_cols                = "Added derived timeseries columns",
  normalise_struct_cols              = "Standardised column names",
  normalise_ts_cols                  = "Standardised column names",
  omit_empty_optional                = "Omitted an empty optional sheet",
  collapse_duplicate_timeseries_rows = "Removed duplicate timeseries rows",
  # Submitter-confirmed changes. Each of these runs only because the submitter
  # asked for it in the app, so the label says so, and the same rows are the
  # evidence behind the report's "What you confirmed" section.
  apply_geo_swap                     = "Swapped latitude and longitude, as you confirmed",
  apply_crs_wgs84                    = "Set the coordinate system to WGS84, as you confirmed",
  restore_projected_decimals         = "Restored a dropped decimal in your coordinates, as you confirmed",
  remove_duplicate_sheet             = "Removed the duplicate sheet, as you asked",
  # The copy the submitter chose of a sheet given twice or, in a run without the
  # app, the copy that was read first. The record's note says which of the two.
  choose_sheet_copy                  = "Used one copy of a sheet given twice",
  drop_template_rows                 = "Left out the submission template's example rows",
  # Written with "time series" in two words.
  drop_empty_ts_rows                 = "Left out time series rows that hold only a Raw_data_identifier",
  drop_headerless_text_cols          = "Left out columns without a header that hold only text",
  sensor_height_convert              = "Converted the sensor heights to centimetres, as you asked",
  sensor_height_sign_flip            = "Moved the sensor heights to the other side of the soil surface, as you asked",
  licence_answer                     = "Recorded the licence you chose",
  campaign_split                     = "Gave each campaign of a logger its own Raw_data_identifier",
  # The wording follows the app: the shared-day question says "measurements",
  # and the campaign card says "a day shared between two campaigns".
  campaign_shared_day                = "Left out the measurements of a day shared between two campaigns, as you chose",
  height_answer                      = "Recorded the sensor height you entered",
  ts_conflict_step                   = "Resolved conflicting timeseries values",
  normalise_longitude                = "Wrapped an out-of-range longitude")

#' Plain-language label for a transformation stage token (vectorised).
#' @keywords internal
#' @noRd
plain_stage_label <- function(s) {
  s <- as.character(s)
  lab <- unname(.STAGE_LABELS[s])
  miss <- is.na(lab)
  spaced <- gsub("_", " ", s[miss], fixed = TRUE)
  lab[miss] <- paste0(toupper(substring(spaced, 1, 1)), substring(spaced, 2))
  lab
}

#' Plain-language label for a transformation kind token (vectorised).
#' @keywords internal
#' @noRd
plain_kind_label <- function(k) {
  map <- c(coerce_value = "value fix", canonicalise = "standardised",
           drop_row = "row removed", pad = "column added", rename = "renamed",
           split = "split into columns", derive = "derived",
           reproject = "reprojected", drop_column = "column removed",
           drop_sheet = "sheet removed", pivot = "reshaped",
           pivot_year = "year fix")
  out <- unname(map[as.character(k)])
  miss <- is.na(out)
  out[miss] <- gsub("_", " ", as.character(k)[miss], fixed = TRUE)
  out
}

#' Scrub developer jargon from free-text notes / value cells (vectorised).
#' Purely cosmetic; the _TRANSFORMATIONS.csv keeps the raw text.
#' @keywords internal
#' @noRd
plainify_transform_text <- function(x) {
  x <- as.character(x)
  x <- gsub("NA_character_", "blank", x, fixed = TRUE)
  # "Ghost" rows are empty placeholder rows (all NA) that the wide-to-long
  # reshape leaves behind. The note about dropping them reads "Dropped N
  # synthetic NA_* ghost row(s) (empty, not in metadata) from the upstream
  # wide->long conversion." The rewrites below replace that whole sentence with
  # plain language, keeping the count, and then replace any remaining bare
  # mention of ghost rows. The patterns must match the literal "NA_*" and
  # "row(s)".
  x <- gsub("^Dropped ([0-9,]+) synthetic NA_\\S* ghost rows?(\\(s\\))?[^.]*\\.",
            "Removed \\1 blank placeholder rows that were empty and not listed in the metadata.",
            x, perl = TRUE)
  x <- gsub("synthetic NA_\\S* ghost rows?(\\(s\\))?", "blank placeholder rows", x, perl = TRUE)
  x <- gsub("ghost rows?(\\(s\\))?", "blank placeholder rows", x, perl = TRUE)
  # The NA-sentinel note reads "Replaced N cell(s) containing literal
  # NA-sentinel string(s) (NA) with real NA. Downstream type / range / levels
  # checks now skip these rows correctly." Rewrite plainly, keeping the count
  # and the placeholder text that was treated as blank.
  x <- gsub(paste0("^Replaced ([0-9,]+) cell\\(s\\) containing literal NA-sentinel ",
                   "string\\(s\\) \\(([^)]*)\\) with real NA\\..*"),
            "Treated \\1 cell(s) written as '\\2' as blank, so later checks skip them.",
            x, perl = TRUE)
  x <- gsub("<POSIXct>|<POSIXlt>|<Date>|<difftime>", "date/time value", x)
  x <- gsub("POSIXct", "time value", x, fixed = TRUE)
  x <- gsub(" via format\\(\\)", "", x)
  x <- gsub("wide-?(>|to-)long", "reshaping", x, ignore.case = TRUE)
  # The encoding-repair note is developer-oriented ("double-encoded UTF-8
  # ... bytes misread as Latin-1 ..."). Replace the whole note with a plain
  # sentence and a concrete example (Â°C = the mis-encoded degree sign).
  enc <- grepl("mojibake|double-encoded", x, ignore.case = TRUE)
  enc[is.na(enc)] <- FALSE
  x[enc] <- paste0("Fixed garbled text from an encoding mismatch ",
                   "(for example '\u00c2\u00b0C' shown instead of '\u00b0C').")
  out <- trimws(gsub("[[:space:]]+", " ", x))
  out[is.na(x)] <- NA_character_
  out
}

# When a key of the report is not a known flag code, validate_schema has stored
# the table of bad rows under a column name (e.g., "START_DATE_MONTH") instead.
# The table's `error` column holds the schema-type error string, and this map
# turns it into the glossary's schema flag code, so the Flag column reads
# "SCHEMA_RANGE_VIOLATION, Column = START_DATE_MONTH" rather than "Flag =
# START_DATE_MONTH".
.SCHEMA_ERR_MSG_TO_CODE <- c(
  "Should be a number."                                 = "SCHEMA_NUMERIC_INVALID",
  "Values out of range"                                 = "SCHEMA_RANGE_VIOLATION",
  "Values should be \"YES\" or \"NO\""                  = "SCHEMA_LEVELS_VIOLATION",
  "Values should be in the list"                        = "SCHEMA_LEVELS_VIOLATION",
  "The email isn't valid"                               = "SCHEMA_EMAIL_INVALID",
  "This ORCID structure should be XXXX-XXXX-XXXX-XXXX"  = "SCHEMA_ORCID_INVALID",
  "Invalid DOI format"                                  = "SCHEMA_DOI_INVALID",
  # Generic fallback stays SCHEMA_TYPE_MISMATCH so a type check that
  # failed without a specific reason still lands on a real glossary code.
  "Check failed"                                        = "SCHEMA_TYPE_MISMATCH"
)

# -- Per-sensor flag collapse ------------------------------------------------
# These flags fire once per sensor, and the full per-sensor detail (dates,
# ratios, offending values) is in the "Temperature findings" tab of the review
# workbook. When one of them fires for many sensors, the PDF would otherwise
# print a full row for every sensor, which can add up to hundreds of pages for a
# large dataset. Groups larger than the threshold are collapsed into one summary
# row that points to the workbook.
.PER_SENSOR_COLLAPSE_FLAGS <- c(
  "TS_REGIME_CHANGE_AMPLITUDE",
  "TEMP_RANGE_UNUSUAL",
  "TEMP_SPIKE_SUSPECTED",
  "TEMP_FLATLINE_SUSPECTED",
  "TEMP_FAILURE_SENTINEL"
)
.PER_SENSOR_COLLAPSE_THRESHOLD <- 8L

# One short plain sentence per collapsible flag, kept deliberately brief so
# the collapsed row's "see the review workbook" pointer always survives the
# Issue-cell character cap. The full glossary text is still shown when the
# flag fires on few sensors (no collapse).
.PER_SENSOR_COLLAPSE_MEANING <- c(
  TS_REGIME_CHANGE_AMPLITUDE = paste(
    "This code marks a sustained change in a sensor's daily temperature",
    "swing, which can mean the sensor was moved, buried, snow-covered,",
    "recalibrated, or has failed."),
  TEMP_RANGE_UNUSUAL = paste(
    "This code marks temperature values that fall outside the plausible",
    "range for the sensor's placement."),
  TEMP_SPIKE_SUSPECTED = paste(
    "This code marks sudden jumps between consecutive measurements that look",
    "like glitches rather than real temperature change."),
  TEMP_FLATLINE_SUSPECTED = paste(
    "This code marks long runs of identical values, which can mean a",
    "stuck or failed sensor."),
  TEMP_FAILURE_SENTINEL = paste(
    "This code marks the error codes that loggers use to stand in for a",
    "failed measurement.")
)

#' Collapse large per-sensor flag groups into a single summary row.
#'
#' Operates on the assembled (Sheet, Severity, Kind, Flag, Column, Issue)
#' table. For any (Sheet, Severity, Flag) group of a per-sensor flag with
#' more than `.PER_SENSOR_COLLAPSE_THRESHOLD` rows, drops the per-sensor
#' rows and appends one summary row. Nothing is lost: the per-sensor detail
#' is in the review workbook's "Temperature findings" tab.
#' @keywords internal
#' @noRd
.collapse_per_sensor_flag_rows <- function(tbl,
                                           glossary_lookup = function(code) NULL) {
  if (is.null(tbl) || !is.data.frame(tbl) || nrow(tbl) == 0L) return(tbl)
  grp  <- paste(tbl$Sheet, tbl$Severity, tbl$Flag, sep = "")
  keep <- rep(TRUE, nrow(tbl))
  add_rows <- list()
  for (g in unique(grp)) {
    idx  <- which(grp == g)
    flag <- tbl$Flag[idx[1L]]
    if (!(flag %in% .PER_SENSOR_COLLAPSE_FLAGS)) next
    if (length(idx) <= .PER_SENSOR_COLLAPSE_THRESHOLD) next
    keep[idx] <- FALSE
    n  <- length(idx)
    meaning <- unname(.PER_SENSOR_COLLAPSE_MEANING[flag])
    if (is.na(meaning) || !nzchar(meaning)) {
      # Fallback: first sentence of the glossary description.
      gl <- glossary_lookup(flag)
      d  <- if (!is.null(gl) && !is.null(gl$description)) gl$description else ""
      meaning <- if (nzchar(d)) sub("([.!?]).*$", "\\1", d) else
                 "This check flagged unusual values on these sensors."
    }
    meaning <- sub("\\s+$", "", meaning)
    if (!grepl("[.!?]$", meaning)) meaning <- paste0(meaning, ".")
    issue <- sprintf(paste0("%s %d sensors affected. The full per-sensor ",
                            "list (with dates and ratios) is in the ",
                            "'Temperature findings' tab of the review workbook."),
                     meaning, n)
    add_rows[[length(add_rows) + 1L]] <- data.frame(
      Sheet    = tbl$Sheet[idx[1L]],
      Severity = tbl$Severity[idx[1L]],
      Kind     = tbl$Kind[idx[1L]],
      Flag     = flag,
      Column   = sprintf("(%d sensors)", n),
      Issue    = issue,
      stringsAsFactors = FALSE)
  }
  out <- tbl[keep, , drop = FALSE]
  if (length(add_rows) > 0L) out <- rbind(out, do.call(rbind, add_rows))
  rownames(out) <- NULL
  out
}

#' Print each flag's how-to-fix hint once per group.
#'
#' The glossary "Fix: ..." suggestion is appended to every row's Issue by
#' build_error_table. When the same flag fires on several rows in the same
#' Sheet+Severity group the hint is identical, so we blank the trailing
#' "Fix: ..." on all but the first row of each group. The hint still prints
#' once, so nothing is lost.
#' @keywords internal
#' @noRd
.dedupe_group_fix_hints <- function(tbl) {
  if (is.null(tbl) || !is.data.frame(tbl) || nrow(tbl) < 2L) return(tbl)
  # The hint may start on a line of its own (.join_fix).
  has_fix <- grepl("[ \n]Fix: ", tbl$Issue, perl = TRUE)
  if (!any(has_fix)) return(tbl)
  grp <- paste(tbl$Sheet, tbl$Severity, tbl$Flag, sep = "")
  seen <- character(0)
  for (i in which(has_fix)) {
    sp <- .split_own_fix(tbl$Issue[i])
    fix_tail <- sp$fix
    key <- paste(grp[i], fix_tail, sep = "")
    if (key %in% seen) {
      tbl$Issue[i] <- sp$issue
    } else {
      seen <- c(seen, key)
    }
  }
  tbl
}


# -- Per-severity flag tables for the PDF ------------------------------------
#
# The tiers the PDF draws a table for, in order. Adjusted must be here: it is
# the status every automatic correction carries, so leaving it out drops the
# whole "Automatic corrections" table in Section 5 without a word.
.REPORT_TABLE_SEVERITIES <- c("Critical", "Major", "Minor", "Adjusted")

#' A table cell's line breaks as LaTeX line breaks. Some findings write their
#' description and advice over several lines (an opening, group headings, "• "
#' bullets, numbered advice lines), e.g., those whose advice is built with
#' .advice_lines() (own_advice.R), and in LaTeX a bare line break is a space, so
#' the lines ran together. Every column of these tables is a p{} column, where
#' \newline breaks the line. Blank lines are left out, because \newline with
#' nothing before it stops xelatex ("There's no line here to end"). In a cell of
#' several lines the advice starts on a line of its own, since "Fix:" straight
#' after the last bullet read as part of it.
#'
#' @param x Character, already escaped (latex_break_at_underscore()).
#' @keywords internal
#' @noRd
.latex_cell_lines <- function(x) {
  x <- as.character(x)
  multi <- !is.na(x) & grepl("\n", x, fixed = TRUE)
  x[multi] <- vapply(x[multi], function(s) {
    s <- sub(" Fix: ", "\nFix: ", s, fixed = TRUE)
    l <- trimws(strsplit(s, "\n", fixed = TRUE)[[1]])
    paste(l[nzchar(l)], collapse = "\\newline{}")
  }, character(1), USE.NAMES = FALSE)
  x
}

#' Splits a Finding cell of the PDF's tables into LaTeX lines, one per line of
#' the text, so that render_sev_tables() can give each line a table row. A
#' finding of several lines, e.g., one whose advice is built with
#' .advice_lines(), can be longer than a page. A longtable breaks pages only
#' between rows, so with one row per line the finding continues on the next page
#' instead of running off the bottom of this one. A bullet ("• ") or a numbered
#' advice line ("1. ") wraps under its own text, as in the app. Blank lines are
#' left out, and the advice starts on a line of its own (.join_fix).
#'
#' @param s One cell, already escaped (latex_break_at_underscore()).
#' @return Character, one LaTeX line per line of the text; `s` itself when it
#'   is one line.
#' @keywords internal
#' @noRd
.latex_finding_lines <- function(s) {
  s <- as.character(s)[1]
  if (is.na(s) || !grepl("\n", s, fixed = TRUE)) return(s)
  s <- sub(" Fix: ", "\nFix: ", s, fixed = TRUE)
  l <- trimws(strsplit(s, "\n", fixed = TRUE)[[1]])
  l <- l[nzchar(l)]
  hang <- function(l, mark, width) {
    rest <- substr(l, nchar(mark) + 1L, nchar(l))
    sprintf("\\hangindent=%s\\hangafter=1\\makebox[%s][l]{%s}%s", width, width, trimws(mark), rest)
  }
  b <- startsWith(l, .BULLET)
  l[b] <- hang(l[b], .BULLET, "1em")
  n <- !b & grepl("^[0-9]+[.] ", l)
  if (any(n)) l[n] <- vapply(l[n], function(x)
    hang(x, regmatches(x, regexpr("^[0-9]+[.] ", x)), "1.5em"), character(1), USE.NAMES = FALSE)
  l
}

#' The Finding cells of the PDF's tables, each shortened by .cut_issue() except
#' for the findings that write their text for the file (.OWN_FIX_FLAGS), which
#' are shown whole. Their line breaks and advice are written for the PDF too,
#' their lists already stop at 10 bullets, and a cut at 350 characters left out
#' the advice of nearly all of them. render_sev_tables() gives such a finding a
#' table row per line, so a long one continues on the next page.
#' Three other findings are shown whole as well. SCHEMA_LEVELS_VIOLATION: with
#' five values listed, the cut fell in its closing sentence ("If your value is
#' something the list does not have yet, please get in touch with the MDB team
#' ..."). SENSOR_SHIELDING_TYPE_ADJUSTED (shown whole since 0.9.100): its
#' finding has a line for each kind of rewrite, and a cut would leave out its
#' advice. SCHEMA_ALIAS_ADJUSTED: it has a bullet for each value.
#'
#' @param issue The Issue cells of build_error_table().
#' @param flag  Their codes (its Flag column).
#' @keywords internal
#' @noRd
.pdf_cut_issue <- function(issue, flag, width = 350L, suffix = "... (*)") {
  issue <- as.character(issue)
  whole <- .is_own_fix(as.character(flag)) |
    as.character(flag) %in% c("SCHEMA_LEVELS_VIOLATION", "SENSOR_SHIELDING_TYPE_ADJUSTED",
                              "SCHEMA_ALIAS_ADJUSTED")
  issue[!whole] <- .cut_issue(issue[!whole], width, suffix)
  issue
}

#' A Finding cell of the PDF's tables (pipeline_report.Rmd) shortened to `width`
#' characters, ending in `suffix`. A cell of one line is cut at `width`. A cell
#' of several lines is cut where a line ends, or where its advice starts (" Fix:
#' "), with the suffix on a line of its own, so a bullet or an advice line is
#' never cut in two. The cut is made on the plain text, before the LaTeX
#' escaping, so it can never fall inside an escape.
#' @keywords internal
#' @noRd
.cut_issue <- function(x, width = 350L, suffix = "... (*)") {
  room <- width - nchar(suffix)
  vapply(as.character(x), function(s) {
    if (is.na(s) || nchar(s) <= width) return(s)
    if (!grepl("\n", s, fixed = TRUE)) return(paste0(substr(s, 1L, room), suffix))
    ends <- c(gregexpr("\n", s, fixed = TRUE)[[1]], regexpr(" Fix: ", s, fixed = TRUE))
    ends <- ends[ends > 1L & ends <= room]
    if (!length(ends)) return(paste0(substr(s, 1L, room), suffix))
    paste0(substr(s, 1L, max(ends) - 1L), "\n", suffix)
  }, character(1), USE.NAMES = FALSE)
}

#' Renders the per-severity tables, with four columns, for a subset of the rows
#' of build_error_table() (pipeline_report.Rmd, Sections 4 and 5). The Kind
#' column is dropped because the section heading already says it, which keeps
#' the tuned Sheet / Code / Column / Finding layout (15.5cm in total).
#' The headers use the words the submitter sees. The label shown with a finding
#' is its code, and the thing itself is a finding. build_error_table() keeps its
#' own Flag and Issue column names, because the batch summary and _FLAGS.csv
#' read them.
#' @keywords internal
#' @noRd
render_sev_tables <- function(df) {
  for (sev in .REPORT_TABLE_SEVERITIES) {
    sub <- df[df$Severity == sev, , drop = FALSE]
    if (nrow(sub) == 0L) next
    cat(sprintf("\n\n### %s\n\n", sev))
    sub$Severity <- NULL
    sub$Kind <- NULL
    rownames(sub) <- NULL
    names(sub)[names(sub) == "Flag"]  <- "Code"
    names(sub)[names(sub) == "Issue"] <- "Finding"
    # Escape LaTeX specials AND insert `\allowbreak{}` at every underscore so
    # long SNAKE_CASE flag codes wrap inside the Code column. kable gets
    # `escape = FALSE` because cells are now LaTeX-ready. A finding of several
    # lines gets a table row per line (.latex_finding_lines), its other cells
    # on the first; any other cell's line breaks are kept (.latex_cell_lines).
    fnd <- if ("Finding" %in% names(sub))
      lapply(latex_break_at_underscore(sub$Finding), .latex_finding_lines) else NULL
    for (j in seq_along(sub)) {
      if (is.character(sub[[j]]))
        sub[[j]] <- .latex_cell_lines(latex_break_at_underscore(sub[[j]]))
    }
    linesep <- ""
    if (!is.null(fnd)) {
      at <- rep(seq_len(nrow(sub)), lengths(fnd))
      first <- !duplicated(at)
      sub <- sub[at, , drop = FALSE]
      for (j in setdiff(names(sub), "Finding")) {
        sub[[j]] <- as.character(sub[[j]])
        sub[[j]][!first] <- ""
      }
      sub$Finding <- unlist(fnd, use.names = FALSE)
      rownames(sub) <- NULL
      # A little space after a finding of several rows, so its last line is
      # not read as the start of the next finding.
      n_at <- length(at)
      if (n_at > 1L) {
        ends_long <- c(at[-n_at] != at[-1L], FALSE) & at %in% at[duplicated(at)]
        linesep <- ifelse(ends_long, "\\addlinespace", "")[-n_at]
      }
    }
    kt <- knitr::kable(sub, format = "latex", booktabs = TRUE,
                       longtable = TRUE, linesep = linesep, escape = FALSE)
    kt <- kableExtra::kable_styling(kt, font_size = 9,
                                    latex_options = c("repeat_header"))
    kt <- kableExtra::column_spec(kt, 1, width = "2cm")    # Sheet
    kt <- kableExtra::column_spec(kt, 2, width = "5cm")    # Code
    kt <- kableExtra::column_spec(kt, 3, width = "3cm")    # Column
    kt <- kableExtra::column_spec(kt, 4, width = "5.5cm")  # Finding
    print(kt)
    cat("\n")
  }
}


# -- How-to-fix hints for a report made after the build ---------------------
#
# The glossary's hint for a coordinate correction is written for the app, where
# the check comes before the build: it asks the submitter to confirm the change
# on the Locations tab, or to keep their original values. The PDF and the
# review workbook are only written by a build, from the corrected coordinates,
# so there the same hint points at a step that is already behind them. Only the
# flags whose hint depends on that order are listed; every other flag keeps its
# glossary hint everywhere.
.SUGGESTION_AFTER_BUILD <- c(
  GEO_DECIMAL_ADJUSTED   = paste("Check that the adjusted location is where the site",
                                 "really is. If it is not, correct the coordinates in",
                                 "your file and upload it again, or contact the MDB team."),
  GEO_LONGITUDE_ADJUSTED = paste("Check that the location is right. If the declared",
                                 "country is wrong, correct it in your file and upload",
                                 "it again."),
  GEO_SWAP_ADJUSTED      = paste("Check that the swapped coordinates place your sites",
                                 "correctly. If they do not, correct the coordinates in",
                                 "your file and upload it again, or contact the MDB team."),
  # The dots stand for the EPSG number the file declared, put in by
  # .crs_adjusted_fix() where the finding is written for a file. The choice is made
  # on the Locations tab of a new check, so after a build the submitter uploads the
  # file again.
  GEO_CRS_ADJUSTED       = paste("Please check that your coordinates are longitude and",
                                 "latitude in degrees. If they are really projected",
                                 "metres, please upload your file again and choose",
                                 "\"Build as EPSG:... (metres)\" on the Locations tab.")
)

#' The EPSG number that a GEO_CRS_ADJUSTED finding names, put in place of the
#' dots in the general text: "Build as EPSG:... (metres)" becomes "Build as
#' EPSG:31370 (metres)". The number is the one the Locations tab's choice
#' carries, which is the EPSG the file declared, and the correction replaced it
#' with 4326. The text comes back unchanged when the number is missing or is not
#' above 0; a number with decimals is cut to its whole part.
#' @param text  A GEO_CRS_ADJUSTED How to fix with the dots.
#' @param epsg  The declared EPSG, as a number or text.
#' @keywords internal
#' @noRd
.crs_adjusted_fix <- function(text, epsg) {
  e <- suppressWarnings(as.integer(as.character(epsg)[1]))
  if (length(e) != 1L || is.na(e) || e <= 0L) return(text)
  sub("EPSG:...", sprintf("EPSG:%d", e), text, fixed = TRUE)
}


# -- Build error summary table from report object ---------------------------
#
# Returns one row per (Sheet, Severity, Flag, Column, Issue) - split Flag
# and Column so curators can tell a glossary code (e.g. UNPROCESSABLE_SHEETS)
# from a data column (e.g. GPS_ACCURACY).
#
# after_build = TRUE swaps in .SUGGESTION_AFTER_BUILD for the flags it lists.
# The PDF and the review workbook pass it; _FLAGS.csv, which a check writes as
# well as a build, keeps the glossary's hint.
build_error_table <- function(report, after_build = FALSE) {
  # Each Issue cell gets the glossary's description and how-to-fix hint, so that
  # curators and submitters see why a flag matters and how to fix it, not only a
  # terse label such as "Empty (all NA)" or "N invalid value(s)". When
  # .flag_glossary_lookup is not available (e.g., unit tests that don't source
  # flags.R), the bare label is used.
  glossary_lookup <- if (exists(".flag_glossary_lookup",
                                mode = "function")) {
    .flag_glossary_lookup
  } else {
    function(code, severity = NULL) NULL
  }
  # Advisory (auto-corrected) vs issue (needs action) - single source in flags.R.
  kind_of <- if (exists("flag_kind", mode = "function")) flag_kind else
    function(code) rep("issue", length(code))
  # The general line for an empty column depends on the finding's severity, so
  # the Issue is written per level, and its Fix is looked up for that level too
  # (.glossary_suggestion). The Issue starts with that line, without the
  # technical "Empty (all NA). " in front, as in the review workbook's Summary.
  missing_issue <- function(level) {
    gl <- glossary_lookup("SCHEMA_EMPTY_COLUMN", level)
    if (!is.null(gl) && !is.null(gl$description)) {
      sugg <- if (!is.null(gl$suggestion) && nzchar(gl$suggestion)) {
        paste(" Fix:", gl$suggestion)
      } else ""
      sprintf("%s%s", gl$description, sugg)
    } else {
      "Empty (all NA)"
    }
  }

  rows <- list()
  for (sheet in names(report)) {
    for (level in c("Critical", "Major", "Minor", "Adjusted")) {
      entry <- report[[sheet]][[level]]
      if (is.null(entry)) next
      for (col in entry$MISSING) {
        rows[[length(rows) + 1L]] <- data.frame(
          Sheet = sheet, Severity = level,
          Kind = kind_of("SCHEMA_EMPTY_COLUMN"),
          Flag  = "SCHEMA_EMPTY_COLUMN",
          Column = col,
          Issue = missing_issue(level), stringsAsFactors = FALSE)
      }
      for (col in names(entry$ERRORS)) {
        err <- entry$ERRORS[[col]]$errors
        # Strip the `__N` disambiguator suffix that translate_errors appends
        # to flag keys (e.g. `no_contactable_email__2`). The suffix exists to
        # avoid dict-key collisions when the same flag code fires more than
        # once for a dataset; it should not leak into curator-facing output.
        col_display <- sub("__\\d+$", "", col)
        # Flag code resolution, in order:
        #   1. Legacy lowercase rename map (crossref / ts / etc).
        #   2. Schema-style: the dict key is a column name and the data.frame's `error` column carries the schema-type message - map back to the glossary's UPPER_SNAKE SCHEMA_* code via .SCHEMA_ERR_MSG_TO_CODE, so the Flag column shows the code rather than a bare column name like "START_DATE_MONTH".
        #   3. Bare key (matches a glossary code or a known synthetic).
        renamed <- .BUILD_ERROR_TABLE_FLAG_RENAME[col_display]
        if (!is.na(renamed)) {
          flag_code <- unname(renamed)
        } else if (is.data.frame(err) && "error" %in% names(err) &&
                    nrow(err) >= 1L) {
          err_msg_first <- as.character(err$error[1L])
          # Try an exact match first, then a known prefix, since the range and
          # year errors append the column bounds, e.g., "Values out of range
          # (must be between 1 and 12)".
          inferred <- .SCHEMA_ERR_MSG_TO_CODE[err_msg_first]
          if (is.na(inferred)) {
            hit <- which(startsWith(err_msg_first,
                                    names(.SCHEMA_ERR_MSG_TO_CODE)))
            if (length(hit)) inferred <- .SCHEMA_ERR_MSG_TO_CODE[hit[1L]]
          }
          flag_code <- if (!is.na(inferred)) unname(inferred) else col_display
        } else {
          flag_code <- col_display
        }
        # Column: use err$column when the producer supplied one. Otherwise use
        # the dict key (col_display) when the flag code was inferred from
        # .SCHEMA_ERR_MSG_TO_CODE above, because then it is the column name.
        # When the flag code came from the legacy rename map, col_display is a
        # flag key (e.g., ts_duplicate_row_collapsed), not a column name, so a
        # missing err$column leaves the Column cell blank instead of showing the
        # flag key.
        if (is.data.frame(err) && "column" %in% names(err) &&
            nrow(err) >= 1L &&
            !is.na(err$column[1L]) && nzchar(as.character(err$column[1L]))) {
          column_str <- as.character(err$column[1L])
        } else if (!is.na(renamed)) {
          column_str <- ""
        } else {
          column_str <- col_display
        }
        if (is.data.frame(err)) {
          # Prefer a summary-style `description` column when the flag
          # producer wrote one (e.g. validate_timeseries TS_DATE_USABILITY
          # puts a rich per-column breakdown there). Schema-style flags
          # don't write that column - their data.frame is one row per
          # bad value - so build "N invalid (e.g. v1, v2, v3) - <reason>"
          # from the value column + error message.
          if ("description" %in% names(err) &&
              nrow(err) >= 1L &&
              is.character(err$description[1L]) &&
              nzchar(err$description[1L])) {
            issue <- err$description[1L]
          } else {
            n <- nrow(err)
            # The table of bad rows has one row per bad value: the value column,
            # named as submitted (col_raw in validate_schema), a key column and
            # an "error" column. Up to 5 distinct sample values are shown, so
            # that the submitter can recognise them.
            issue <- sprintf("%d invalid value%s", n,
                              if (n == 1L) "" else "s")
            # col_display is the schema's upper-case name, e.g.,
            # MICROCLIMATE_MEASUREMENT. The detail data frame's column is named
            # as submitted, e.g., Microclimate_measurement. The two are matched
            # the way normalise_colname() does, so the flagged values are shown.
            # The value column follows the key column, so the last match wins.
            # The People sheet is skipped: its cells are names, email addresses
            # and ORCIDs, and neither _FLAGS.csv (which goes to the whole team)
            # nor the PDF shows contact details. Its count and reason stay, and
            # the values of the Metadata findings are shown.
            val_col <- if (identical(toupper(as.character(sheet)), "PEOPLE")) integer(0)
              else which(names(err) != "error" &
                         normalise_colname(names(err)) == normalise_colname(col_display))
            if (length(val_col)) {
              vals <- as.character(err[[val_col[length(val_col)]]])
              vals <- vals[!is.na(vals) & nzchar(vals)]
              vals <- unique(vals)
              if (length(vals) > 0L) {
                shown <- head(vals, 5L)
                more <- length(vals) - length(shown)
                sample_str <- paste0("'", shown, "'", collapse = ", ")
                if (more > 0L) {
                  sample_str <- paste0(sample_str,
                                        sprintf(" (+%d more, see the review workbook)",
                                                more))
                }
                issue <- sprintf("%s (e.g. %s)", issue, sample_str)
              }
            }
            # Append the schema-style error reason if present.
            if ("error" %in% names(err) && nrow(err) >= 1L) {
              reason <- as.character(err$error[1L])
              if (!is.na(reason) && nzchar(reason) &&
                  !grepl(reason, issue, fixed = TRUE)) {
                # A full stop closes the reason, so the advice after it ("Fix:
                # ...") starts a sentence of its own.
                if (!grepl("[.!?]$", reason)) reason <- paste0(reason, ".")
                issue <- sprintf("%s: %s", issue, reason)
              }
            }
          }
        } else if (is.character(err)) {
          issue <- err
        } else {
          issue <- "Error"
        }
        # Add the glossary's how-to-fix hint, unless the Issue already contains
        # it. Some producers (validate_geo, validate_timeseries) write a
        # per-case suggestion into err$suggestion, which may already be part of
        # the description. The hint is the one for the finding's own severity
        # where the glossary gives one per severity (TS_DUPLICATE_SERIES); for
        # every other flag it is the same at every level.
        gl <- glossary_lookup(flag_code, level)
        sugg <- if (!is.null(gl)) gl$suggestion else NULL
        if (isTRUE(after_build) && flag_code %in% names(.SUGGESTION_AFTER_BUILD))
          sugg <- unname(.SUGGESTION_AFTER_BUILD[flag_code])
        # The hint of a GEO_CRS_ADJUSTED finding names the EPSG that the file
        # declared, in the words of the "Build as EPSG:... (metres)" choice on
        # the Locations tab. The number travels with the finding as
        # err$declared_epsg.
        if (identical(flag_code, "GEO_CRS_ADJUSTED") && !is.null(sugg) &&
            is.data.frame(err) && "declared_epsg" %in% names(err) && nrow(err))
          sugg <- .crs_adjusted_fix(sugg, err$declared_epsg[1L])
        # A finding whose advice the check wrote for this file (.OWN_FIX_FLAGS)
        # uses that advice. The line breaks of the advice (one line per kind
        # found) and of the description are kept, because the app, the review
        # workbook, _FLAGS.csv and the PDF's table (.latex_finding_lines) all
        # show them as separate lines. When there are several lines, the advice
        # starts on a line of its own (.join_fix).
        own <- if (is.list(err)) .own_fix(flag_code, err$suggestion) else NULL
        if (!is.null(own)) sugg <- own
        if (!is.null(sugg) && nzchar(sugg) &&
            !grepl(sugg, issue, fixed = TRUE)) {
          issue <- .join_fix(issue, sugg)
        }
        rows[[length(rows) + 1L]] <- data.frame(
          Sheet = sheet, Severity = level,
          Kind = kind_of(flag_code),
          Flag  = flag_code,
          Column = column_str,
          Issue = issue, stringsAsFactors = FALSE)
      }
    }
  }
  if (length(rows) == 0L) {
    return(data.frame(Sheet = character(0), Severity = character(0),
                      Kind = character(0), Flag = character(0),
                      Column = character(0), Issue = character(0),
                      stringsAsFactors = FALSE))
  }
  tbl <- do.call(rbind, rows)
  # The identical how-to-fix hint should print once per flag group,
  # not on every per-row line.
  tbl <- .dedupe_group_fix_hints(tbl)
  # Collapse many-sensor flag spam into a single summary row that
  # points at the review workbook's "Temperature findings" tab.
  tbl <- .collapse_per_sensor_flag_rows(tbl, glossary_lookup)
  tbl
}


# -- ISO-2 country code -> long name lookup (cached) -------------------------
# Reuses `rnaturalearth` (already a pipeline dependency via plot_map()) to
# avoid adding a new R package. The lookup is cached on first call per R
# session, so the natural-earth data is materialised at most once per batch.
.iso2_to_name_map <- local({
  cache <- NULL
  function() {
    if (!is.null(cache)) return(cache)
    if (!requireNamespace("rnaturalearth", quietly = TRUE)) return(NULL)
    w <- tryCatch(
      rnaturalearth::ne_countries(scale = "small", returnclass = "sf"),
      error = function(e) NULL
    )
    if (is.null(w)) return(NULL)
    cache <<- setNames(as.character(w$name_long), as.character(w$iso_a2))
    cache
  }
})

#' Convert ISO-2 country codes to long country names.
#'
#' @param codes  Character vector of ISO-2 country codes (e.g. "IT", "BE").
#' @return       Character vector of long names (e.g. "Italy", "Belgium").
#'               Unknown codes / NAs fall through as the original string so
#'               malformed data doesn't crash the caller.
#' @noRd
iso2_to_name <- function(codes) {
  m <- .iso2_to_name_map()
  if (is.null(m)) return(as.character(codes))  # fallback: codes unchanged
  out <- m[as.character(codes)]
  out[is.na(out)] <- as.character(codes)[is.na(out)]  # unknown -> keep code
  unname(out)
}


# -- Auto-build BEXIS dataset title ------------------------------------------
# Builds the "what, where, when" part of the dataset title suggested for the
# BEXIS metadata, e.g., "Temperature, soil moisture, Italy (3 sites) from 2022
# to 2023", with full country names rather than ISO-2 codes. The BEXIS title
# template is "Microclimate Database submission #0001: what, where, when"; the
# part before the colon is not written here, so there is no "#[NNNN]"
# placeholder in this title.
build_dataset_title <- function(DF) {
  M <- DF$METADATA
  # Humanise underscored measurement codes for display ("SOIL_MOISTURE" ->
  # "soil moisture"), then sentence-case the whole list so the title reads
  # "Temperature, soil moisture" rather than "temperature, soil moisture".
  types <- if (!is.null(M) && "MICROCLIMATE_MEASUREMENT" %in% names(M)) {
    unique(.humanise_name(sanitize(M$MICROCLIMATE_MEASUREMENT)))
  } else character(0)
  types <- types[nzchar(types) & types != "na"]
  types_str <- if (length(types) == 0L) "microclimate measurements" else {
    if (length(types) > 3L) sprintf("%s and %d other variables",
                                     paste(types[1:3], collapse = ", "),
                                     length(types) - 3L)
    else paste(types, collapse = ", ")
  }
  types_str <- .sentence_case(types_str)

  country_codes <- if (!is.null(M) && "COUNTRY_CODE" %in% names(M)) {
    unique(sanitize(M$COUNTRY_CODE))
  } else character(0)
  country_codes <- country_codes[nzchar(country_codes) & country_codes != "NA"]
  countries_str <- if (length(country_codes) == 0L) "unknown location(s)" else {
    paste(iso2_to_name(country_codes), collapse = ", ")
  }

  # Site count and inclusive year clause. "southeast" style sub-country region
  # refinement is left to the curator; the auto-generated title gives the
  # country. Format: "<measures>, <region> (<N> sites) <in|from year(s)>".
  n_sites   <- .distinct_site_count(M)
  sites_str <- if (is.na(n_sites)) "" else
    sprintf(" (%d site%s)", n_sites, if (n_sites == 1L) "" else "s")
  yr <- .year_clause(M)   # "in 2023" / "from 2022 to 2023" / ""

  out <- sprintf("%s, %s%s", types_str, countries_str, sites_str)
  if (nzchar(yr)) out <- paste0(out, " ", yr)
  # Inline-interpolated into the report, so escape before it reaches the .tex.
  latex_escape_inline(out)
}


# -- Auto-build abstract (suggested for BEXIS submission) --------------------
# Builds the abstract that is suggested for the BEXIS submission. It follows the
# format the BEXIS curators asked for:
#   "The Microclimate Database submission (#[NNNN]) contains 155 time series of
#    temperature (°C) and soil moisture (raw counts from TMS-4 data loggers)
#    collected using HOBO data loggers from 3 sites across United States, from
#    2022 to 2023. Metadata of this dataset are summarised in <id>-report.pdf,
#    and the raw data are provided as the accompanying source file. The
#    soil-moisture count data can be translated ... using the TOMST calibration
#    tool (...). The attachment <id>-BEXIS.zip is a formatted version ...
#    internal use only."
#
# Each measurement type has its unit(s) in parentheses. The number of timeseries
# and the file names are arguments of build_abstract_tail(). "#[NNNN]" is a
# placeholder that the MDB team fills in. Vegetation survey, species trait and
# soil bulk density data are added when present.

#' Humanise an underscored identifier: "soil_moisture" -> "soil moisture".
#' @noRd
.humanise_name <- function(x) {
  tolower(gsub("[_.]+", " ", trimws(as.character(x))))
}

#' Oxford-comma join: c("a","b","c") -> "a, b, and c"; c("a","b") -> "a and b".
#' @noRd
.oxford <- function(items) {
  items <- items[nzchar(items)]
  n <- length(items)
  if (n == 0L) return("")
  if (n == 1L) return(items)
  if (n == 2L) return(paste(items, collapse = " and "))
  paste0(paste(items[seq_len(n - 1L)], collapse = ", "), ", and ", items[n])
}

#' Aggregate UNIT strings for one MICROCLIMATE_MEASUREMENT.
#' @noRd
.unit_string_for <- function(M, measurement) {
  if (!("UNIT" %in% names(M))) return("")
  mask <- tolower(as.character(M$MICROCLIMATE_MEASUREMENT)) ==
          tolower(measurement)
  u <- unique(trimws(as.character(M$UNIT[mask])))
  u <- u[!is.na(u) & nzchar(u) & toupper(u) != "NA"]
  if (length(u) == 0L) return("")
  if (length(u) == 1L) return(u)
  # Multiple units for the same measurement - rare, usually a submission
  # inconsistency; surface it plainly so curators notice.
  sprintf("mixed: %s", paste(u, collapse = ", "))
}

#' Detects the auxiliary data present in DF, as a character vector of short
#' phrases (empty if there is none).
#'
#' A sheet counts as having data only if at least one of its substantive key
#' columns holds a value that is not NA or blank. A sheet whose rows are all NA
#' apart from an automatically filled bookkeeping column such as SITE_ID does
#' not count and does not show up at the end of the abstract, because claiming
#' data the submitter did not provide would be misleading. A SPECIES.DETAILS
#' sheet with only SITE_ID filled in, for example, does not count as species
#' trait data.
#' @noRd
.detect_aux_data <- function(DF) {
  aux <- character(0)

  # Does `nm` have at least one row where any of `key_cols` is populated?
  .has_content <- function(nm, key_cols) {
    df <- DF[[nm]]
    if (!is.data.frame(df) || nrow(df) == 0L) return(FALSE)
    hit_cols <- intersect(key_cols, names(df))
    if (length(hit_cols) == 0L) return(FALSE)
    for (col in hit_cols) {
      vals <- df[[col]]
      if (any(!is.na(vals) & nzchar(as.character(vals)))) return(TRUE)
    }
    FALSE
  }

  # Vegetation metadata: SITE_ID + SURVEY_ID alone are bookkeeping. Need
  # something substantive like PLOT_SIZE, TOTAL_PLANT_COVER, SURVEY_METHOD_*,
  # or at least one cover/height column to count as vegetation data.
  veg_meta_keys <- c("PLOT_SIZE", "TOTAL_PLANT_COVER", "SURVEY_METHOD_SHORT",
                      "SURVEY_METHOD_LONG", "TOTAL_BIOMASS",
                      "COVER_E3_TREE_LAYER", "COVER_E2_SHRUB_LAYER",
                      "COVER_E1_HERB_LAYER", "COVER_E0_MOSS_LAYER",
                      "SPECIES_RICHNESS", "SOIL_BULK_DENSITY")
  veg_data_keys <- c("SPECIES_NAME", "PRESENCE", "COVER", "BIOMASS",
                      "DENSITY", "LAI")
  if (.has_content("VEGETATION.METADATA", veg_meta_keys) ||
      .has_content("VEGETATION.DATA",     veg_data_keys)) {
    aux <- c(aux, "vegetation survey data")
  }

  # Species details: SITE_ID is bookkeeping. Need SPECIES_NAME or a trait
  # column with a real value to count.
  species_keys <- c("SPECIES_NAME", "SPECIES_TRAIT",
                     "SPECIES_TRAIT_VALUE", "SPECIES_TRAIT_UNIT")
  if (.has_content("SPECIES.DETAILS", species_keys)) {
    aux <- c(aux, "species trait data")
  }

  # Soil bulk density - check the specific column for substantive values.
  if (.has_content("VEGETATION.METADATA", "SOIL_BULK_DENSITY")) {
    aux <- c(aux, "soil bulk density measurements")
  }
  aux
}

# -- Shared title/abstract helpers ------------------------------------------

#' Capitalise the first character of a string; leave the rest untouched.
#' @noRd
.sentence_case <- function(x) {
  if (length(x) != 1L || is.na(x) || !nzchar(x)) return(x)
  paste0(toupper(substr(x, 1L, 1L)), substr(x, 2L, nchar(x)))
}

#' Distinct non-blank SITE_ID count; NA when the column is absent or empty.
#' @noRd
.distinct_site_count <- function(M) {
  if (is.null(M) || !("SITE_ID" %in% names(M))) return(NA_integer_)
  s <- trimws(as.character(M$SITE_ID))
  s <- s[!is.na(s) & nzchar(s) & toupper(s) != "NA"]
  if (!length(s)) return(NA_integer_)
  length(unique(s))
}

#' Inclusive year clause from START/END_DATE_YEAR: "in 2023" / "from 2021 to
#' 2023" / "" when neither bound parses. A single usable bound is echoed on
#' both sides so a half-populated span still reads sensibly.
#' @noRd
.year_clause <- function(M) {
  if (is.null(M)) return("")
  y1 <- suppressWarnings(min(as.integer(M$START_DATE_YEAR), na.rm = TRUE))
  y2 <- suppressWarnings(max(as.integer(M$END_DATE_YEAR),   na.rm = TRUE))
  if (!is.finite(y1) && !is.finite(y2)) return("")
  if (!is.finite(y1)) y1 <- y2
  if (!is.finite(y2)) y2 <- y1
  if (y1 == y2) sprintf("in %d", y1) else sprintf("from %d to %d", y1, y2)
}

#' Distinct LOGGER_TYPE values, trimmed and blank-stripped. Kept verbatim (not
#' humanised) because these are proper hardware names ("TMS-4").
#' @noRd
.logger_types <- function(M) {
  if (is.null(M) || !("LOGGER_TYPE" %in% names(M))) return(character(0))
  lt <- trimws(as.character(M$LOGGER_TYPE))
  lt <- lt[!is.na(lt) & nzchar(lt) & toupper(lt) != "NA"]
  if (!length(lt)) return(character(0))
  unique(lt)
}

#' Measurement phrases for the abstract, e.g.,
#'   c("temperature (°C)", "soil moisture (raw counts from TMS-4 data loggers)")
#' Returns list(phrases=, count_from_tms4=logical). The "raw counts from TMS-4"
#' phrasing is used only when a soil-moisture measurement has a unit containing
#' "count" and a TMS-4 logger is present. This keeps a calibrated (percentage or
#' volumetric) soil-moisture submission from being labelled as counts.
#' @noRd
.measurement_phrases <- function(M) {
  types_raw <- if ("MICROCLIMATE_MEASUREMENT" %in% names(M)) {
    unique(sanitize(M$MICROCLIMATE_MEASUREMENT))
  } else character(0)
  types_raw <- types_raw[nzchar(types_raw) & tolower(types_raw) != "na"]
  if (length(types_raw) == 0L) {
    return(list(phrases = "microclimate measurements", count_from_tms4 = FALSE))
  }

  has_tms4    <- any(grepl("tms.?4", .logger_types(M), ignore.case = TRUE))
  count_fired <- FALSE
  phrases <- vapply(types_raw, function(t) {
    human <- .humanise_name(t)
    u     <- .unit_string_for(M, t)
    is_moisture <- grepl("soil.?moist", human, ignore.case = TRUE)
    if (is_moisture && has_tms4 && nzchar(u) &&
        grepl("count", u, ignore.case = TRUE)) {
      count_fired <<- TRUE
      # The phrase is always "raw counts", whatever the UNIT says ("Count", "raw
      # count" and "counts" all mean the same raw ADC data). It reads clearly as
      # a type of data and cannot be mistaken for the number of timeseries, as
      # in "155 time series ... soil moisture (count ...)". Other units are
      # copied as written, in the general case below.
      return(sprintf("%s (raw counts from TMS-4 data loggers)", human))
    }
    if (nzchar(u)) sprintf("%s (%s)", human, u) else human
  }, character(1))

  list(phrases = unname(phrases), count_from_tms4 = count_fired)
}

# `n_timeseries` (the number of distinct RAW_DATA_IDENTIFIER values, one per
# sensor stream) is passed in rather than read from DF. render_report drops the
# multi-GB TIMESERIES sheet before the report is made, so the count is computed
# earlier, while the sheet still exists. `identifier` is used for the file
# references. Both default to NA, so the function gives the same result, without
# needing the TIMESERIES sheet, when it is called without them.
build_abstract_tail <- function(DF, n_timeseries = NA_integer_,
                                identifier = NA_character_,
                                source_files = character(0)) {
  M <- DF$METADATA
  if (is.null(M) || nrow(M) == 0L) {
    return("The Microclimate Database submission (#[NNNN]) contains microclimate measurements from unspecified location(s).")
  }

  mp        <- .measurement_phrases(M)
  types_str <- .oxford(mp$phrases)

  # Time-series count (NA -> unquantified "time series").
  ts_clause <- if (is.na(n_timeseries)) "time series" else
    sprintf("%s time series", format(as.integer(n_timeseries), big.mark = ","))

  # Loggers used ("sensors used"). When the soil-moisture-count phrase already
  # named TMS-4, drop it here so "TMS-4 data loggers" is not repeated.
  loggers <- .logger_types(M)
  if (isTRUE(mp$count_from_tms4)) {
    loggers <- loggers[!grepl("tms.?4", loggers, ignore.case = TRUE)]
  }
  loggers_clause <- if (!length(loggers)) "" else
    sprintf(" using %s data loggers", .oxford(loggers))

  # Sites, region, years.
  n_sites <- .distinct_site_count(M)
  sites_clause <- if (is.na(n_sites)) "multiple sites" else
    sprintf("%d site%s", n_sites, if (n_sites == 1L) "" else "s")

  country_codes <- if ("COUNTRY_CODE" %in% names(M)) {
    unique(sanitize(M$COUNTRY_CODE))
  } else character(0)
  country_codes <- country_codes[nzchar(country_codes) &
                                  toupper(country_codes) != "NA"]
  region <- if (length(country_codes) == 0L) "unspecified location(s)" else
    .oxford(iso2_to_name(country_codes))

  yr        <- .year_clause(M)
  yr_suffix <- if (nzchar(yr)) paste0(", ", yr) else ""

  main <- sprintf(
    "The Microclimate Database submission (#[NNNN]) contains %s of %s collected%s from %s across %s%s.",
    ts_clause, types_str, loggers_clause, sites_clause, region, yr_suffix)

  # Auxiliary-data sentence.
  aux <- .detect_aux_data(DF)
  aux_sentence <- if (length(aux) == 0L) "" else
    sprintf(" The submission also includes %s.", .oxford(aux))

  # File references and boilerplate, only when the dataset id is known. When
  # source file names are passed in, the text names them and, for a parquet
  # file, adds how to open it in R. render_report resolves the names from the
  # naming of the submission package. Otherwise the text refers to the
  # accompanying source file in general terms.
  id <- if (is.na(identifier) || !nzchar(identifier)) "" else sanitize(identifier)
  sf <- source_files[!is.na(source_files) & nzchar(source_files)]
  raw_clause <- if (length(sf)) {
    pq <- if (any(grepl("[.]parquet$", sf, ignore.case = TRUE)))
      sprintf(" (the parquet format was chosen for the dataset size; open the parquet file in R with %s)",
              sanitize("arrow::read_parquet()")) else ""
    sprintf("the raw data can be found in %s%s", .oxford(sanitize(sf)), pq)
  } else "the raw data are provided as the accompanying source file"
  files_sentence <- if (nzchar(id)) sprintf(
    " Metadata of this dataset are summarised in %s-report.pdf, and %s.",
    id, raw_clause) else ""

  tomst_sentence <- if (isTRUE(mp$count_from_tms4))
    " The soil-moisture count data can be translated into volumetric soil moisture using the TOMST calibration tool (https://tomst.com)." else ""

  bexis_sentence <- if (nzchar(id)) sprintf(
    " The attachment %s-BEXIS.zip is a formatted version of the data for MDB processing, encoded for traceability and internal use only.", id) else ""

  # The sentence is inserted inline into the report. Escaping the whole composed
  # sentence also handles the LaTeX special characters in the literal text: the
  # "#[NNNN]" curator placeholder and "arrow::read_parquet()".
  latex_escape_inline(
    paste0(main, aux_sentence, files_sentence, tomst_sentence, bexis_sentence))
}
