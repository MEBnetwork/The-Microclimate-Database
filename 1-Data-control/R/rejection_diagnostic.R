# =============================================================================
# rejection_diagnostic.R
#
# Builds a structured description of why a dataset could not be assembled: which
# required sheets are missing and what the submitter did provide. It makes the
# same checks as assemble_bexis(). Where assemble_bexis() only returns NULL for
# a missing required sheet, the diagnostic records which sheets are missing.
#
# Pipeline position:
#   ingest.R -> ... -> assemble_bexis.R (returns NULL) ->
#   rejection_diagnostic.R -> render_report.R
#
# render_rejection_report() and rejection_report.Rmd use the diagnostic to
# produce a per-dataset rejection PDF. The file also holds
# .reject_unassemblable_verdicts(), which marks such datasets REJECTED during
# the check, and list_rejections(), which lists the rejections of a finished
# run.
#
# The diagnostic calls classify_sheets() from assemble_bexis.R instead of
# repeating its sheet detection, so its verdict agrees with what
# assemble_bexis() decides: a sheet either passes both checks or fails both. The
# exception is a sheet role the submitter confirmed (option
# mebr.sheet_reclassify): assemble_bexis() applies it and the diagnostic does
# not.
# =============================================================================


# -----------------------------------------------------------------------------
# Rejection reason vocabulary (single source of truth)
# -----------------------------------------------------------------------------

# Machine-readable reason codes. They are defined once, as a constant, so that
# the code that produces them (build_rejection_diagnostic) and the code that
# uses them (rejection_report.Rmd, the _REJECTIONS.csv manifest,
# list_rejections()) all work with the same strings, and a typo cannot creep
# into one file and not the others.
REJECTION_REASONS <- list(
  MISSING_METADATA         = "missing_metadata",
  MISSING_PEOPLE           = "missing_people",
  MISSING_TIMESERIES       = "missing_timeseries",
  # A near miss of missing_timeseries: no sheet was accepted as a timeseries,
  # but at least one sheet has a Time-like column and a candidate identifier
  # column (Sensor, Logger, Device_ID, Device or Station).
  # try_accept_timeseries_synonyms() in assemble_bexis.R could not confirm that
  # column as Raw_data_identifier. Three cases give this one code:
  #   * there is no Metadata sheet to compare the candidate values with
  #   * the candidate values do not all appear in the Raw_data_identifier
  #     column of Metadata, where all of them must appear
  #   * two or more candidate columns all match Metadata, so it is ambiguous
  #     which one is the identifier
  #
  # The message names the sheets and candidate columns involved, so the curator
  # and the submitter see which fix to apply.
  RDI_CANDIDATE_UNCONFIRMED = "rdi_candidate_unconfirmed",
  # A timeseries sheet is recognised, because it has Raw_data_identifier and
  # Time, but it has only key columns and no value column. There is then nothing
  # to pivot, and assembly returns NULL. .ts_has_value_columns() applies exactly
  # the same test as pivot_timeseries(), so this case is detected only when the
  # assembler finds no value column either.
  TIMESERIES_NO_VALUES      = "timeseries_no_values",
  NO_SHEETS                 = "no_sheets"
)

# Human-readable strings keyed by reason code. The curator-facing wording
# (.REASON_CURATOR) and submitter-facing wording (.REASON_SUBMITTER) differ in
# tone (technical vs. polite); both live here so wording changes happen in
# one place rather than scattered across the Rmd template.
.REASON_CURATOR <- list()
.REASON_CURATOR[[REJECTION_REASONS$MISSING_METADATA]] <-
  "Required Metadata sheet not found in submission."
.REASON_CURATOR[[REJECTION_REASONS$MISSING_PEOPLE]] <-
  "Required People sheet not found in submission."
.REASON_CURATOR[[REJECTION_REASONS$MISSING_TIMESERIES]] <-
  paste("No timeseries sheet detected. At least one sheet has to contain",
        "both a Raw_data_identifier column and a Time-like column (e.g.",
        "'Time', 'Time (24h)', 'Time (UTC)').")
# General wording for the near-miss case. When the diagnostic is built, this
# text is replaced with the message from .format_unrescued_curator(), which
# names the offending sheets and synonym columns. It is used only as a fallback,
# if that detail somehow comes out empty (defensive).
.REASON_CURATOR[[REJECTION_REASONS$RDI_CANDIDATE_UNCONFIRMED]] <-
  paste("An identifier-like column was detected on one or more",
        "timeseries-shaped sheets but could not be confirmed as",
        "Raw_data_identifier.")
.REASON_CURATOR[[REJECTION_REASONS$TIMESERIES_NO_VALUES]] <-
  paste("A timeseries sheet was recognised (Raw_data_identifier + Time), but it",
        "has no value column to assemble - only key columns (Raw_data_identifier,",
        "Year, Month, Day, Time). There is no measurement data to pivot.")
.REASON_CURATOR[[REJECTION_REASONS$NO_SHEETS]] <-
  "Submission contains no readable sheets (file may be empty, corrupt, or in an unsupported format)."

# Submitter-facing bullets are LaTeX-formatted (with \textbf{}) because they
# render inside a `snugshade*` environment in rejection_report.Rmd, which
# pandoc treats opaquely (markdown inside isn't parsed).
.REASON_SUBMITTER <- list()
.REASON_SUBMITTER[[REJECTION_REASONS$MISSING_METADATA]] <-
  "The submission is missing a \\textbf{Metadata} sheet describing the experiment, sensor locations, timeframes, and other contextual information."
.REASON_SUBMITTER[[REJECTION_REASONS$MISSING_PEOPLE]] <-
  "The submission is missing a \\textbf{People} sheet listing the contributors (authors, contacts, acknowledgements)."
.REASON_SUBMITTER[[REJECTION_REASONS$MISSING_TIMESERIES]] <-
  paste("The data sheets do not contain a recognisable timeseries",
        "structure. Each timeseries sheet needs a",
        "\\textbf{Raw\\_data\\_identifier} column, a \\textbf{Time} column",
        "(alongside \\textbf{YEAR}, \\textbf{MONTH}, \\textbf{DAY}), and",
        "at least one value column. Both long-format (single value",
        "column) and wide-format (one column per sensor, e.g.\\ TMS-4",
        "\\textbf{T1}/\\textbf{T2}/\\textbf{T3}/\\textbf{moisture}) are",
        "accepted.")
# A fallback, used only when the near-miss detail is missing. It must not refer
# the reader to a curator's note, because the submitter never sees one: neither
# the email a curator forwards nor the app's report holds it.
.REASON_SUBMITTER[[REJECTION_REASONS$RDI_CANDIDATE_UNCONFIRMED]] <-
  paste("An identifier-like column was detected on one or more of your",
        "data sheets but could not be confirmed as",
        "\\textbf{Raw\\_data\\_identifier}. Please name the column that",
        "identifies each sensor \\textbf{Raw\\_data\\_identifier}, and list",
        "every identifier in the \\textbf{Metadata} sheet.")
.REASON_SUBMITTER[[REJECTION_REASONS$TIMESERIES_NO_VALUES]] <-
  paste("Your data sheet has the \\textbf{Raw\\_data\\_identifier} and",
        "\\textbf{Time} columns, but no \\textbf{value} column with the actual",
        "measurements. Each timeseries needs at least one column of measurements",
        "(for example temperature or soil moisture) alongside the identifier",
        "and date/time columns. Both long-format (a single value column) and",
        "wide-format (one column per sensor, e.g.\\ TMS-4",
        "\\textbf{T1}/\\textbf{T2}/\\textbf{T3}/\\textbf{moisture}) are accepted.")
.REASON_SUBMITTER[[REJECTION_REASONS$NO_SHEETS]] <-
  "The submitted file appears to be empty, corrupt, or in an unsupported format."


#' Format the near-miss detail of each sheet into one sentence for the curator.
#'
#' Sheets are grouped by resolution status, and each sheet is listed with the
#' candidate column(s) found on it. Naming the real column that was already
#' detected is more useful than a generic "Sensor-like" phrase.
#'
#' Output shape per status group:
#'   "'data_sheet_1' (candidate: 'Sensor'), 'data_sheet_2' (candidate:
#'    'Sensor') - Metadata sheet missing, cross-reference to the canonical
#'    Raw_data_identifier list is impossible."
#' @keywords internal
#' @noRd
.format_unrescued_curator <- function(unrescued) {
  if (length(unrescued) == 0L) {
    return(.REASON_CURATOR[[REJECTION_REASONS$RDI_CANDIDATE_UNCONFIRMED]])
  }

  # Build per-sheet "'sheet' (candidate: 'col' [, 'col2'])" descriptors.
  sheet_desc <- vapply(names(unrescued), function(s) {
    cols <- unrescued[[s]]$detail
    if (length(cols) == 0L) return(sprintf("'%s'", s))
    col_list <- paste(sprintf("'%s'", cols), collapse = ", ")
    sprintf("'%s' (candidate%s: %s)",
            s, if (length(cols) > 1L) "s" else "", col_list)
  }, character(1))

  by_status <- split(names(unrescued),
                     vapply(unrescued, function(u) u$status, character(1)))

  parts <- character(0)
  if (!is.null(by_status[["synonym_no_metadata"]])) {
    affected <- paste(sheet_desc[by_status[["synonym_no_metadata"]]],
                      collapse = ", ")
    parts <- c(parts, sprintf(
      "%s - Metadata sheet missing, cross-reference to the canonical Raw_data_identifier list is impossible",
      affected))
  }
  if (!is.null(by_status[["synonym_no_crossref"]])) {
    affected <- paste(sheet_desc[by_status[["synonym_no_crossref"]]],
                      collapse = ", ")
    parts <- c(parts, sprintf(
      "%s - candidate values do not all match Metadata's Raw_data_identifier (100%% match required)",
      affected))
  }
  if (!is.null(by_status[["synonym_ambiguous"]])) {
    affected <- paste(sheet_desc[by_status[["synonym_ambiguous"]]],
                      collapse = ", ")
    parts <- c(parts, sprintf(
      "%s - multiple candidate columns all cross-reference to Metadata (ambiguous; rename exactly one to Raw_data_identifier to disambiguate)",
      affected))
  }

  paste0("Identifier-like column(s) detected but could not be confirmed ",
         "as Raw_data_identifier: ",
         paste(parts, collapse = "; "), ".")
}

#' LaTeX-escape a string for use inside \\texttt{...} or as the argument of any
#' other non-verbatim LaTeX command. It escapes the special characters that
#' commonly appear in sheet and column names. An underscore outside math mode
#' starts a subscript, which makes xelatex fail. The others are ampersand,
#' percent, hash, dollar, tilde, caret, braces and backslash.
#'
#' Only the submitter path needs this helper. The curator path emits markdown
#' instead of raw LaTeX, which has different escape rules.
#' @keywords internal
#' @noRd
.latex_escape_tt <- function(x) {
  x <- as.character(x)
  # The backslash is replaced first, so the backslashes added by the later
  # replacements are not escaped again. The braces added by \textbackslash{},
  # \textasciitilde{} and \textasciicircum{} are still escaped by the last two
  # replacements, so those three come out as e.g. \textasciitilde\{\}.
  x <- gsub("\\", "\\textbackslash{}", x, fixed = TRUE)
  x <- gsub("_",  "\\_",                x, fixed = TRUE)
  x <- gsub("&",  "\\&",                x, fixed = TRUE)
  x <- gsub("%",  "\\%",                x, fixed = TRUE)
  x <- gsub("#",  "\\#",                x, fixed = TRUE)
  x <- gsub("$",  "\\$",                x, fixed = TRUE)
  x <- gsub("~",  "\\textasciitilde{}", x, fixed = TRUE)
  x <- gsub("^",  "\\textasciicircum{}", x, fixed = TRUE)
  x <- gsub("{",  "\\{",                x, fixed = TRUE)
  x <- gsub("}",  "\\}",                x, fixed = TRUE)
  x
}

#' Submitter-facing version of the near-miss message. Its LaTeX-escaped bullets
#' go into the forwardable snugshade* box of the rejection PDF.
#'
#' It names the sheets and columns, so the submitter sees which fix to apply
#' instead of a generic "Sensor- or Logger-style" hint.
#' @keywords internal
#' @noRd
.format_unrescued_submitter <- function(unrescued) {
  if (length(unrescued) == 0L) {
    return(.REASON_SUBMITTER[[REJECTION_REASONS$RDI_CANDIDATE_UNCONFIRMED]])
  }

  # Build per-sheet "\texttt{sheet} (uses \texttt{col}[, \texttt{col2}])".
  # Sheet and column names come from submitter data - they routinely contain
  # underscores (e.g. "data_sheet_1", "Device_ID") which crash xelatex when
  # dropped raw into \texttt{}. Escape every dynamic token through
  # .latex_escape_tt() before wrapping.
  sheet_desc <- vapply(names(unrescued), function(s) {
    cols <- unrescued[[s]]$detail
    s_tt <- sprintf("\\texttt{%s}", .latex_escape_tt(s))
    if (length(cols) == 0L) return(s_tt)
    col_list <- paste(sprintf("\\texttt{%s}", .latex_escape_tt(cols)),
                      collapse = ", ")
    sprintf("%s (uses %s)", s_tt, col_list)
  }, character(1))

  by_status <- split(names(unrescued),
                     vapply(unrescued, function(u) u$status, character(1)))

  parts <- character(0)
  if (!is.null(by_status[["synonym_no_metadata"]])) {
    affected <- paste(sheet_desc[by_status[["synonym_no_metadata"]]],
                      collapse = ", ")
    parts <- c(parts, sprintf(paste0(
      "Sheet(s) %s look like timeseries data, but the \\textbf{Metadata} ",
      "sheet is missing. Metadata is what couples each identifier in the ",
      "timeseries data to its site-level context (location, sensor type, ",
      "height, deployment details) that the database stores alongside the ",
      "measurements - without it the data can't be ingested. Please ",
      "add a Metadata sheet (and, if possible, rename the identifier ",
      "column to \\textbf{Raw\\_data\\_identifier})"),
      affected))
  }
  if (!is.null(by_status[["synonym_no_crossref"]])) {
    affected <- paste(sheet_desc[by_status[["synonym_no_crossref"]]],
                      collapse = ", ")
    parts <- c(parts, sprintf(paste0(
      "Sheet(s) %s have an identifier column, but some values in it don't ",
      "appear in the Metadata sheet - those measurements can't be ",
      "coupled to a site. Please rename the column to ",
      "\\textbf{Raw\\_data\\_identifier} and make sure every identifier ",
      "in the data is also listed in Metadata (one row per site)"),
      affected))
  }
  if (!is.null(by_status[["synonym_ambiguous"]])) {
    affected <- paste(sheet_desc[by_status[["synonym_ambiguous"]]],
                      collapse = ", ")
    parts <- c(parts, sprintf(paste0(
      "Sheet(s) %s have more than one column that could serve as the ",
      "identifier, so we can't tell which one couples the timeseries to ",
      "Metadata. Please keep only one identifier column and rename it ",
      "to \\textbf{Raw\\_data\\_identifier}"),
      affected))
  }

  paste(parts, collapse = ". ")
}


#' Guess a first name from a dataset identifier (a file name without extension).
#'
#' Leading characters that are not letters (e.g., a number) are removed first.
#' The name is then cut before the second capital letter, so "FirstnameLastname"
#' gives "Firstname". If there is no second capital, or the identifier does not
#' start with a capital, the whole remainder is returned when it consists of
#' letters only; otherwise the result is NULL.
#'
#' The guess is only used for the salutation ("Hi Firstname,") in the message
#' the curator forwards to the submitter. The curator can edit it before
#' sending, so a good default is enough.
#'
#' @param identifier  Dataset identifier (filename stem).
#' @return            A first-name guess, or NULL if extraction fails.
#' @noRd
.guess_first_name <- function(identifier) {
  if (is.null(identifier) || !nzchar(identifier)) return(NULL)
  # Strip non-alpha leading chars (e.g. numbers from "01-Smith")
  s <- sub("^[^A-Za-z]+", "", identifier)
  if (!nzchar(s)) return(NULL)
  # Find the second uppercase letter; everything before it is the first name.
  caps <- gregexpr("[A-Z]", s)[[1]]
  first <- if (length(caps) < 2 || caps[1] != 1L) {
    # No CamelCase pattern found - return the leading word if it's purely alpha
    if (grepl("^[A-Za-z]+$", s)) s else return(NULL)
  } else {
    substr(s, 1L, caps[2] - 1L)
  }
  # Trim trailing non-letters (e.g. "Anne-MarieDupont" → "Anne-" → "Anne")
  sub("[^A-Za-z]+$", "", first)
}


#' Build a structured rejection diagnostic for a dataset that failed assembly.
#'
#' Re-runs the same structural checks `assemble_bexis()` performs and captures
#' which required sheets are missing, plus an inspection of what the submitter
#' actually provided. The result is consumed by render_rejection_report().
#'
#' @param sheets      Named list of data.frames - the per-dataset sheets as
#'   produced by normalise_structure() / extract_data_list.
#' @param identifier  Dataset identifier (filename stem).
#' @return A list with:
#'   \item{identifier}{Dataset identifier.}
#'   \item{first_name_guess}{Best-guess first name for the salutation.}
#'   \item{reason_codes}{Character vector of machine-readable reason codes
#'     drawn from REJECTION_REASONS. Multiple can be present.}
#'   \item{reasons_curator}{Character vector of curator-facing human-readable
#'     explanations, parallel to reason_codes (technical tone).}
#'   \item{reasons_submitter}{Character vector of submitter-facing
#'     LaTeX-formatted bullets, parallel to reason_codes (polite tone, ready
#'     to drop into the rejection PDF's snugshade* box).}
#'   \item{sheets_present}{Named list of per-sheet inspection records, each
#'     with $cols (column names) and $n_rows (row count).}
#'   \item{detected_at}{POSIXct timestamp of when this diagnostic was built.}
#' @noRd
build_rejection_diagnostic <- function(sheets, identifier) {

  finalise <- function(d) {
    # Resolve human-readable strings from the central reason vocabulary.
    d$reasons_curator   <- unlist(.REASON_CURATOR[d$reason_codes],
                                  use.names = FALSE) %||% character(0)
    d$reasons_submitter <- unlist(.REASON_SUBMITTER[d$reason_codes],
                                  use.names = FALSE) %||% character(0)
    # When RDI_CANDIDATE_UNCONFIRMED was raised, the per-sheet detail is spliced
    # into both the curator and the submitter message. This keeps the fixed
    # message templates free of dynamic fields, while the final messages still
    # say which sheet and which synonym column failed, and how.
    idx <- which(d$reason_codes == REJECTION_REASONS$RDI_CANDIDATE_UNCONFIRMED)
    if (length(idx) == 1L && length(d$unrescued_timeseries) > 0L) {
      d$reasons_curator[idx]   <- .format_unrescued_curator(d$unrescued_timeseries)
      d$reasons_submitter[idx] <- .format_unrescued_submitter(d$unrescued_timeseries)
    }
    d
  }

  diag <- list(
    identifier       = identifier,
    first_name_guess = .guess_first_name(identifier),
    reason_codes     = character(0),
    sheets_present   = list(),
    detected_at      = Sys.time()
  )

  if (is.null(sheets) || length(sheets) == 0) {
    diag$reason_codes <- REJECTION_REASONS$NO_SHEETS
    return(finalise(diag))
  }

  diag$sheets_present <- lapply(sheets, function(df) {
    if (is.null(df)) {
      return(list(cols = character(0), n_rows = 0L))
    }
    list(
      cols   = if (is.null(names(df))) character(0) else names(df),
      n_rows = if (is.data.frame(df)) nrow(df) else length(df)
    )
  })

  # Calling classify_sheets() directly (rather than reimplementing) keeps the
  # diagnostic in line with the assembler. Otherwise a sheet named e.g.
  # "EXTRA_METADATA_NOTES" could pass a loose grepl("METADATA") check but fail
  # classify_sheets's stricter "^METADATA$" - producing a contradictory PDF. It
  # is called without the confirmed sheet roles (option mebr.sheet_reclassify)
  # that assemble_bexis() passes, so a confirmed role correction can still make
  # the two disagree.
  roles <- classify_sheets(sheets)

  # Repeat the assembler's second chance for sheets whose identifier column has
  # another name (e.g., Sensor). For a sheet with a Time-like column,
  # try_accept_timeseries_synonyms() renames that column to Raw_data_identifier
  # when it is the only candidate column whose values all appear in Metadata. A
  # sheet accepted this way moves from $skipped to $timeseries and is no longer
  # a reason to reject. A sheet that fails, because there is no Metadata, no
  # candidate has all its values in Metadata, or several candidates all match,
  # is kept in $unrescued and gives a more specific reason. Without this, the
  # diagnostic would still report "missing_timeseries" after the assembler's
  # retry had succeeded.
  rescue <- try_accept_timeseries_synonyms(sheets, roles, identifier = NULL)
  sheets <- rescue$sheets
  roles  <- rescue$roles
  diag$unrescued_timeseries <- rescue$unrescued

  if (is.null(roles$metadata)) {
    diag$reason_codes <- c(diag$reason_codes, REJECTION_REASONS$MISSING_METADATA)
  }
  if (is.null(roles$people)) {
    diag$reason_codes <- c(diag$reason_codes, REJECTION_REASONS$MISSING_PEOPLE)
  }
  if (length(roles$timeseries) == 0L) {
    # Prefer the near-miss reason when we actually have synonym-shaped
    # candidate sheets - it tells the submitter the specific fix (rename
    # their Sensor/Logger column) rather than the generic "no timeseries".
    if (length(rescue$unrescued) > 0L) {
      diag$reason_codes <- c(diag$reason_codes,
                             REJECTION_REASONS$RDI_CANDIDATE_UNCONFIRMED)
    } else {
      diag$reason_codes <- c(diag$reason_codes,
                             REJECTION_REASONS$MISSING_TIMESERIES)
    }
  } else if (!.ts_has_value_columns(sheets[roles$timeseries])) {
    # A timeseries sheet was recognised but has no value column, so assembly
    # returns NULL with nothing to pivot. Otherwise the rejection would have no
    # reason at all: its message would be empty and the rejection PDF blank.
    diag$reason_codes <- c(diag$reason_codes,
                           REJECTION_REASONS$TIMESERIES_NO_VALUES)
  }

  finalise(diag)
}

# TRUE if at least one recognised timeseries sheet has a value column to pivot.
# Mirrors pivot_timeseries exactly (normalise_ts_colnames + .TS_KEY_COLS) so the
# TIMESERIES_NO_VALUES reason fires if and only if the assembler would find
# nothing to assemble - the diagnostic cannot drift from the assembler.
#' @noRd
.ts_has_value_columns <- function(ts_sheets) {
  vc <- unique(unlist(lapply(ts_sheets, function(df) {
    if (is.null(df)) return(character(0))
    setdiff(names(normalise_ts_colnames(df)), .TS_KEY_COLS)
  })))
  length(vc) > 0L
}

# Sets the verdict to REJECTED for every dataset that cannot be assembled: no
# timeseries sheet, a timeseries sheet without value columns, or a missing
# required sheet. It runs during validation, on the cleaned sheets (by then a
# combined Date column has already been split into Year, Month and Day), and
# uses the same structural detection as the rejection report. This makes the
# check reject such a submission, as a build would, instead of passing it and
# failing only when a build is run.
#' @noRd
.reject_unassemblable_verdicts <- function(verdicts, norm_data) {
  if (!length(verdicts) || is.null(norm_data)) return(verdicts)
  for (id in names(verdicts)) {
    unassemblable <- tryCatch(
      length(build_rejection_diagnostic(norm_data[[id]], id)$reason_codes) > 0L,
      error = function(e) {
        .note_check_error("reject_unassemblable", id, e)
        FALSE
      })
    if (isTRUE(unassemblable)) verdicts[[id]] <- "REJECTED"
  }
  verdicts
}


# =============================================================================
# REJECTION INSPECTION
# =============================================================================

#' List rejected datasets from a reports directory.
#'
#' Returns a tidy data.frame describing every rejected submission visible in
#' \code{reports_dir}. Useful for ad-hoc queries at the R console
#' (\code{list_rejections()}) and as a programmatic entry point for any
#' downstream tooling that needs to act on rejections (e.g. a script that
#' emails the submitter).
#'
#' Resolution order:
#'   1. If \code{<reports_dir>/_REJECTIONS.csv} exists, read it. The manifest
#'      written by \code{render_report_batch()} has the richest information
#'      (reason codes, generated timestamp).
#'   2. Otherwise fall back to a scan for \code{*_REJECTED.pdf} files directly in \code{reports_dir} (not in subfolders, so the PDFs a batch writes under REJECTED/<id>/ are not found). Reason codes won't be available in this path, but identifier and pdf_path will.
#'
#' Empty data.frames (no rejections) are returned with the full column set
#' so downstream consumers can rely on the schema.
#'
#' @param reports_dir  Directory containing rejection PDFs and/or the
#'                     \code{_REJECTIONS.csv} manifest. Defaults to
#'                     \code{getwd()}.
#' @return A data.frame with columns: \code{identifier}, \code{reason_codes}
#'         (semicolon-separated, may be NA on filesystem fallback),
#'         \code{pdf_path}, \code{generated_at} (from the manifest, or the
#'         file's modification time on the filesystem fallback) and
#'         \code{source} ("manifest" or "filesystem").
#' @noRd
list_rejections <- function(reports_dir = getwd()) {
  empty <- data.frame(
    identifier   = character(0),
    reason_codes = character(0),
    pdf_path     = character(0),
    generated_at = character(0),
    source       = character(0),
    stringsAsFactors = FALSE
  )

  if (!dir.exists(reports_dir)) {
    warning(sprintf("Reports directory does not exist: %s", reports_dir))
    return(empty)
  }

  manifest_path <- file.path(reports_dir, "_REJECTIONS.csv")

  # --- Preferred path: read the manifest -----------------------------------
  if (file.exists(manifest_path)) {
    df <- tryCatch(
      {
        if (requireNamespace("readr", quietly = TRUE)) {
          suppressMessages(
            as.data.frame(readr::read_csv(manifest_path,
                                           show_col_types = FALSE,
                                           na = c("", "NA")))
          )
        } else {
          utils::read.csv(manifest_path, stringsAsFactors = FALSE,
                           na.strings = c("", "NA"))
        }
      },
      error = function(e) {
        warning(sprintf("Failed to read manifest %s: %s",
                        manifest_path, conditionMessage(e)))
        NULL
      }
    )
    if (!is.null(df)) {
      # Ensure expected columns exist even if the manifest is empty
      for (col in c("identifier", "reason_codes", "pdf_path", "generated_at")) {
        if (!col %in% names(df)) df[[col]] <- character(nrow(df))
      }
      df$source <- rep("manifest", nrow(df))
      return(df[, c("identifier", "reason_codes", "pdf_path",
                    "generated_at", "source"), drop = FALSE])
    }
  }

  # --- Fallback: scan the filesystem ---------------------------------------
  files <- list.files(reports_dir, pattern = "_REJECTED\\.pdf$",
                      full.names = TRUE)
  if (length(files) == 0L) return(empty)

  data.frame(
    identifier   = sub("_REJECTED\\.pdf$", "", basename(files)),
    reason_codes = NA_character_,
    pdf_path     = files,
    generated_at = format(file.info(files)$mtime, "%Y-%m-%d %H:%M:%S %Z"),
    source       = "filesystem",
    stringsAsFactors = FALSE
  )
}
