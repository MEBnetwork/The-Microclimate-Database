# =============================================================================
# explain.R
#
# "What does the pipeline do with this value, and would anyone be told?"
# A submitted value passes through several steps before anything decides it is
# wrong, and each step can change it, remove it, or discard the finding about
# it. Reading a value out of a workbook tells you what a submitter typed, not
# what the pipeline objects to, and confusing the two is the mistake this file
# exists to stop. The order of the steps is set in phases.R.
#
# Two entry points answer a question without needing a dataset:
#   mdb_explain(sheet, column, value)  - trace one value through the steps
#   mdb_explain_flag(code)             - what a flag means and where it lands
#
# Scope: mdb_explain() covers the rules that depend only on (sheet, column,
# value). That is the vocabulary and alias tables, the numeric and date bounds,
# and the email / ORCID / DOI patterns. It cannot answer for checks that need
# other rows, other columns or other sheets: cross-references, duplicates, sheet
# roles, elevation against country, sensor length against device, height against
# measurement, the timeseries checks. The trace names such a step only for the
# timeseries and for the rows of SENSOR_HEIGHT and SENSOR_SHIELDING that another
# check reports; the other checks are not mentioned.
# =============================================================================

# The code a submitter sees for each schema type check. validate_schema emits a
# lowercase token, which the report turns into a code through .FLAG_RENAME and
# .SCHEMA_ERR_MSG_TO_CODE. This table is keyed on the check type instead,
# because that is what a question about a single value can know.
.EXPLAIN_TYPE_CODE <- c(
  LEVELS   = "SCHEMA_LEVELS_VIOLATION",
  BINOMIAL = "SCHEMA_LEVELS_VIOLATION",
  RANGE    = "SCHEMA_RANGE_VIOLATION",
  YEAR     = "SCHEMA_RANGE_VIOLATION",
  NUMERIC  = "SCHEMA_NUMERIC_INVALID",
  EMAIL    = "SCHEMA_EMAIL_INVALID",
  ORCID    = "SCHEMA_ORCID_INVALID",
  DOI      = "SCHEMA_DOI_INVALID")

#' TRUE for a timeseries sheet, by name. The report calls it TIMESERIES, but the
#' workbook tab is named "Raw time series data", so matching only the report's
#' name would miss the timeseries sheet of every real submission.
#' @keywords internal
#' @noRd
.explain_is_timeseries <- function(sheet_norm) {
  grepl("TIME_?SERIES", sheet_norm)
}

#' Does a finding on this sheet reach the submitter?
#'
#' The report is assembled for METADATA and PEOPLE only, plus the timeseries
#' section and any whole-sheet finding. A column-level finding on any other
#' sheet is computed and then dropped, so it changes nothing anyone sees.
#' @keywords internal
#' @noRd
.explain_surfaces <- function(sheet_norm, code) {
  if (!is.null(code) && code %in% .SYNTHETIC_SCHEMA_FLAGS)
    return(list(yes = TRUE,
                why = "whole-sheet findings are re-attached for any sheet"))
  if (sheet_norm %in% c("METADATA", "PEOPLE"))
    return(list(yes = TRUE,
                why = sprintf(paste("%s is one of the two sheets whose column",
                                    "findings are reported"), sheet_norm)))
  if (.explain_is_timeseries(sheet_norm))
    return(list(yes = TRUE, why = "the timeseries has its own report section"))
  list(yes = FALSE,
       why = sprintf(paste("column findings on %s are computed and then dropped;",
                           "the report covers METADATA and PEOPLE only"),
                     sheet_norm))
}

#' Columns whose blank cells a later clean step fills in, which a value-level
#' trace would otherwise miss. Read from those steps' own constants rather than
#' restated here, so this cannot drift away from what they do.
#' @keywords internal
#' @noRd
.explain_default_note <- function(sheet_norm, col_norm) {
  if (!identical(sheet_norm, "METADATA")) return(NULL)
  if (col_norm %in% .VEG_TRAIT_YESNO_COLS)
    return(paste("a blank cell here is filled with NO by",
                 "default_veg_trait_no_batch, since no answer means no such",
                 "data"))
  if (identical(col_norm, .SS_SHIELD_COL))
    return(paste("a blank cell here is filled with NO by",
                 "default_sensor_shielding_batch, unless the row is an",
                 "above-ground temperature or humidity sensor, which is asked",
                 "instead (that depends on other columns)"))
  NULL
}

#' Trace one submitted value through the pipeline.
#'
#' Runs the value through the real cleaning and validation steps and reports
#' what each does to it, ending with whether the result is a finding and whether
#' that finding reaches the submitter. Needs no dataset.
#'
#' Only the rules that depend on the value alone can be answered this way. Of
#' the checks that need other rows, columns or sheets, the trace names the
#' timeseries checks and the row checks of SENSOR_HEIGHT and SENSOR_SHIELDING.
#' The others (cross-references, duplicates, sheet roles, elevation against
#' country, sensor length against device, and height against measurement) are
#' not mentioned.
#'
#' @param sheet   Sheet name, e.g. "Metadata". Matched case-insensitively.
#' @param column  Column name, e.g. "SENSOR_SHIELDING".
#' @param value   A single submitted value, as the submitter typed it.
#' @param schema  Optional schema object from the internal template parser.
#'                Parsed from the bundled template when omitted.
#' @return An `mdb_explain` object (printed as a trace), invisibly.
#' @examples
#' \dontrun{
#' mdb_explain("Metadata", "SENSOR_SHIELDING", "SHIELD")
#' mdb_explain("Species details", "SPECIES_TRAIT", "x")
#' }
#' @export
mdb_explain <- function(sheet, column, value, schema = NULL) {
  if (length(sheet) != 1L || length(column) != 1L || length(value) != 1L)
    stop("sheet, column and value must each be a single value.", call. = FALSE)
  if (is.null(schema))
    schema <- parse_schema(.mebr_asset("extdata/columns_v3.xlsx"))
  # The rules a run validates with, which include the overrides set in code
  # (.SCHEMA_RULE_OVERRIDES) and so are not just the file's own. phase_clean
  # applies the same overrides. Applying them twice changes nothing, so a schema
  # that is passed in already overridden is left as it is.
  schema <- .apply_schema_overrides(schema)

  # Asking a question must not change anything. The steps below that rewrite a
  # value call record_transformation, which adds an "explain" entry to the
  # session's transformation records, and those records are read later
  # (write_transformations_manifest() writes every identifier it holds when
  # given none). The records are saved here and put back on exit, also after an
  # error.
  if (is.environment(.transform_env)) {
    .explain_snapshot <- .transform_env$records
    on.exit(.transform_env$records <- .explain_snapshot, add = TRUE)
  }

  sheet_norm <- normalise_colname(sheet)
  col_norm   <- normalise_colname(column)
  rule       <- schema$rules[[sheet_norm]][[col_norm]]
  inventory  <- schema$all_cols[[sheet_norm]]
  known_col  <- !is.null(inventory) && col_norm %in% inventory

  steps <- list()
  add <- function(stage, what, detail = NA_character_)
    steps[[length(steps) + 1L]] <<- data.frame(
      stage = stage, what = what, detail = detail, stringsAsFactors = FALSE)

  # ---- schema --------------------------------------------------------------
  ts <- .explain_is_timeseries(sheet_norm)
  # severity_map is a named character vector, so `[[` stops with an error on a
  # name that is absent instead of returning NULL. `[` gives NA instead, and the
  # code then falls back to the same default (MINOR) as validate_schema.
  free_sev <- unname(schema$severity_map[paste0(sheet_norm, ".", col_norm)])
  if (length(free_sev) != 1L || is.na(free_sev) || !nzchar(free_sev))
    free_sev <- "MINOR"
  if (ts) {
    add("schema", "the timeseries, which has no column rules",
        paste("readings are checked by the timeseries validators (dates,",
              "conflicts, cadence, temperature), and every one of those needs",
              "the whole series, so a single value cannot answer for them"))
  } else if (is.null(inventory)) {
    add("schema", "sheet not in the template",
        "nothing below applies: the sheet is not checked against a column list")
  } else if (!known_col) {
    add("schema", "column not in the template",
        "an extra column: not checked, and not carried into the submission")
  } else if (is.null(rule)) {
    add("schema", sprintf("free text (NO_CONTROL), severity %s", free_sev),
        paste("no vocabulary or format to violate. A column that is empty on",
              "EVERY row is still reported, at that severity."))
  } else {
    add("schema", sprintf("%s, severity %s", rule$type, rule$severity),
        if (length(rule$values))
          paste0("allowed: ", paste(rule$values, collapse = " | "),
                 if (!is.null(rule$checked_by))
                   sprintf(". Checked by %s, one finding per value, not by the schema",
                           rule$checked_by))
        else if (!is.na(rule$min) || !is.na(rule$max))
          if (isTRUE(rule$min_exclusive))
            sprintf("range: %s", .rule_bounds_words(rule))
          else
            sprintf("range: %s to %s",
                    ifelse(is.na(rule$min), "-Inf", rule$min),
                    ifelse(is.na(rule$max), "Inf", rule$max))
        else NA_character_)
  }

  # ---- run the real steps --------------------------------------------------
  one <- function(v) {
    d <- data.frame(x = v, stringsAsFactors = FALSE)
    names(d) <- column
    d
  }
  cur   <- as.character(value)
  blank <- is.na(cur) || !nzchar(trimws(cur))
  add("load", if (blank) "blank" else "kept",
      if (blank) paste("an empty cell reads as missing, and a column blank on",
                       "EVERY row is dropped before any checking")
      else NA_character_)
  # An empty string is missing, not a bad value. Leaving it as "" would run it
  # through the checker and report a violation the pipeline never raises, since
  # the reader gives an empty cell as NA and the checkers skip NA.
  if (blank) cur <- NA_character_

  after_sent <- suppressMessages(
    normalise_na_sentinels_one(one(cur), "explain", sheet))[[1]]
  if (!blank && !identical(after_sent, cur))
    add("sentinel", sprintf("%s becomes missing", cur),
        "an NA sentinel: it turns into a real missing value and is not checked")
  else
    add("sentinel", "unchanged")
  cur <- after_sent

  if (!is.na(cur)) {
    after_sp <- suppressMessages(
      canonicalise_special_columns(one(cur), sheet, "explain"))[[1]]
    add("rewrite",
        if (identical(after_sp, cur)) "unchanged"
        else sprintf("%s becomes %s", cur, after_sp),
        if (identical(after_sp, cur)) NA_character_
        else "rewritten by .PRE_VALIDATION_REWRITES")
    cur <- after_sp

    after_al <- suppressMessages(
      canonicalise_levels(one(cur), sheet, schema, "explain"))[[1]]
    add("alias",
        if (identical(after_al, cur)) "unchanged"
        else sprintf("%s becomes %s", cur, after_al),
        if (identical(after_al, cur)) NA_character_
        else "an alias in .LEVEL_ALIASES, so this is not a violation")
    cur <- after_al

    # A three-letter country code is written as its two-letter code by the clean
    # step (normalise_country_code_batch), so it reaches the schema's vocabulary
    # check as two letters.
    if (identical(sheet_norm, "METADATA") && identical(col_norm, "COUNTRY_CODE")) {
      after_cc <- suppressMessages(normalise_country_code_batch(
        list(explain = stats::setNames(list(one(cur)), sheet))))$explain[[1]][[1]]
      add("rewrite",
          if (identical(after_cc, cur)) "unchanged"
          else sprintf("%s becomes %s", cur, after_cc),
          if (identical(after_cc, cur)) NA_character_
          else paste("a three-letter country code, written as its two-letter code",
                     "by the cleaning step (the package carries it), so this is",
                     "not a violation"))
      cur <- after_cc
    }

    # An ORCID written with spaces, dots or missing hyphens, or with hyphens and
    # stray spaces, is rewritten as XXXX-XXXX-XXXX-XXXX by the clean step
    # (normalise_orcid_batch) when its check character is right. It therefore
    # reaches the schema's ORCID check in the hyphenated form. The note is the
    # finding's own line (SCHEMA_ORCID_ADJUSTED).
    if (known_col && !is.null(rule) && identical(rule$type, "ORCID")) {
      after_or <- .orcid_hyphenated(cur)
      if (!is.na(after_or)) {
        add("rewrite", sprintf("%s becomes %s", cur, after_or),
            .FLAG_GLOSSARY[["SCHEMA_ORCID_ADJUSTED"]]$description)
        cur <- after_or
      }
    }
  }

  dn <- .explain_default_note(sheet_norm, col_norm)
  if (!is.null(dn)) add("default", "this column has a fill step", dn)

  # ---- validate ------------------------------------------------------------
  code <- NULL
  severity <- NULL
  if (!known_col || is.null(rule)) {
    add("validate", "not checked")
  } else if (identical(rule$checked_by, "validate_licence")) {
    # The licence check, not the schema's: an empty licence is a finding too.
    if (!is.na(cur) && .licence_accepted(cur)) {
      add("validate", "accepted")
    } else {
      code     <- "LICENCE_NOT_ACCEPTED"
      severity <- "CRITICAL"
      sug <- if (is.na(cur)) NA_character_ else .licence_suggest(cur)
      add("validate", sprintf("%s, %s", code, severity),
          paste0(if (is.na(cur)) "no licence given"
                 else sprintf("not CC-BY, CC0 or C: %s", cur),
                 if (is.na(sug)) ". No nearest option is suggested"
                 else sprintf(". The app suggests %s", sug),
                 ", and the submitter chooses"))
    }
  } else if (is.na(cur)) {
    add("validate", "missing, so not checked",
        "only a column empty on EVERY row is reported")
  } else {
    problems <- switch(
      rule$type,
      RANGE    = check_range_schema(cur, rule),
      LEVELS   = check_levels(cur, rule),
      BINOMIAL = check_levels(cur, rule),
      NUMERIC  = check_numeric(cur),
      YEAR     = check_year(cur, rule),
      EMAIL    = check_email(cur),
      ORCID    = check_orcid(cur),
      DOI      = check_doi(cur),
      character(0))
    if (length(problems)) {
      code     <- unname(.EXPLAIN_TYPE_CODE[rule$type])
      severity <- rule$severity
      add("validate", sprintf("%s, %s", code, severity),
          paste(problems, collapse = "; "))
    } else {
      add("validate", "accepted")
    }
  }

  # For some columns, another check reports certain rows, depending on the value
  # of another column (e.g., SENSOR_HEIGHT: the rows whose measurement needs a
  # height). The trace names that check instead of guessing, because the
  # measurement is not part of the question.
  if (known_col && !is.null(rule) &&
      identical(rule$rows_checked_by, "validate_microclimate")) {
    add("rows", "depends on the row's MICROCLIMATE_MEASUREMENT",
        paste0("for a sensor that measures ",
               paste(.HEIGHT_REQUIRED_MEASUREMENTS, collapse = ", "),
               ", a height that is empty or not a number is MC_HEIGHT_MISSING ",
               "(CRITICAL, from validate_microclimate) instead of the schema's ",
               "finding, and the app can ask for it. The result above is for ",
               "the other measurements"))
  }
  # SENSOR_SHIELDING: the rows of above-ground temperature and humidity sensors
  # with no answer belong to the shield check (one Critical, not two).
  if (known_col && !is.null(rule) &&
      identical(rule$rows_checked_by, "validate_sensor_shielding")) {
    add("rows", "depends on the row's MICROCLIMATE_MEASUREMENT and SENSOR_HEIGHT",
        paste0("for a temperature or humidity sensor above ground, an empty ",
               "shield is SENSOR_SHIELDING_MISSING (CRITICAL, from ",
               "validate_sensor_shielding) instead of the schema's finding, ",
               "and a column left empty on every row is that finding alone. ",
               "The result above is for the other sensors"))
  }

  # ---- surfaces ------------------------------------------------------------
  surf <- NULL
  if (!is.null(code)) {
    surf <- .explain_surfaces(sheet_norm, code)
    add("surfaces", if (surf$yes) "yes" else "NO", surf$why)
  }

  structure(list(
    sheet = sheet, column = column, value = value, final = cur,
    code = code, severity = severity,
    # TRUE for a timeseries sheet, whose real checks all need the whole series,
    # so "no finding" would overstate what was tested. The other
    # context-dependent checks do not set it.
    out_of_scope = ts,
    surfaces = if (is.null(surf)) NA else surf$yes,
    blocks = !is.null(severity) && identical(toupper(severity), "CRITICAL") &&
             !is.null(surf) && isTRUE(surf$yes),
    steps = do.call(rbind, steps)),
    class = "mdb_explain")
}

#' @export
print.mdb_explain <- function(x, ...) {
  shown <- if (is.na(x$value)) "<missing>" else sprintf("\"%s\"", x$value)
  cat(sprintf("%s.%s = %s\n\n", x$sheet, x$column, shown))
  for (i in seq_len(nrow(x$steps))) {
    cat(sprintf("  %-9s %s\n", x$steps$stage[i], x$steps$what[i]))
    if (!is.na(x$steps$detail[i]))
      cat(strwrap(x$steps$detail[i], width = 74, prefix = "            "),
          sep = "\n")
  }
  cat("\n  result    ")
  if (isTRUE(x$out_of_scope))     cat("not answerable from one value\n")
  else if (is.null(x$code))       cat("no finding\n")
  else if (isTRUE(x$blocks))      cat("BLOCKS the submission\n")
  else if (isTRUE(x$surfaces))    cat(sprintf("reported as %s, does not block\n",
                                              x$severity))
  else                            cat("computed, then dropped: no one is told\n")
  cat("
")
  invisible(x)
}

#' What a flag means, and where it lands.
#'
#' Reads the glossary a submitter sees, plus the two things that glossary does
#' not say: whether the finding attaches to a sheet rather than a column, and
#' whether it blocks the submission.
#'
#' @param code A flag code, e.g. "SCHEMA_LEVELS_VIOLATION".
#' @return An `mdb_explain_flag` object (printed), invisibly.
#' @examples
#' \dontrun{
#' mdb_explain_flag("SENSOR_SHIELDING_MISSING")
#' }
#' @export
mdb_explain_flag <- function(code) {
  if (length(code) != 1L)
    stop("code must be a single flag code.", call. = FALSE)
  code <- toupper(trimws(code))
  g <- .FLAG_GLOSSARY[[code]]
  if (is.null(g)) {
    known <- sort(names(.FLAG_GLOSSARY))
    near  <- known[agrepl(code, known, max.distance = 0.3, ignore.case = TRUE)]
    stop(sprintf("Unknown flag code '%s'.%s", code,
                 if (length(near))
                   paste0(" Did you mean: ",
                          paste(utils::head(near, 5), collapse = ", "), "?")
                 else " See mdb_flag_glossary() for the full list."),
         call. = FALSE)
  }
  # Some flags give their general line per severity (e.g., SCHEMA_EMPTY_COLUMN).
  # Such a line is each of its texts, each named by the severities it is for, as
  # in the glossary's rows.
  desc <- if (length(g$severity_descriptions))
    .glossary_severity_groups(g$severity_descriptions) else g$description
  # The fix is also given per severity.
  sugg <- if (length(g$severity_suggestions))
    .glossary_severity_groups(g$severity_suggestions) else g$suggestion
  # `blocks` means that Critical is the flag's only severity. A flag with
  # several severities that include Critical (e.g., "CRITICAL/MAJOR") blocks
  # only when it is Critical.
  tiers <- strsplit(toupper(trimws(g$severity)), "/", fixed = TRUE)[[1L]]
  # The example is shown under the severities it is for, as mdb_flag_glossary()
  # gives it (.glossary_example). A severity can have no example or one of its
  # own. For TS_DUPLICATE_SERIES, the Major finding is a pair confirmed not to
  # be a copy, so the copy example is the Critical's and the Major has one of
  # its own. One text for every severity is the plain example; texts that differ
  # are each named by their severities. A code with no example has no entry, and
  # `[[` on a named vector stops on a name it does not have.
  ex <- if (code %in% names(.FLAG_EXAMPLES)) .FLAG_EXAMPLES[[code]] else NULL
  if (!is.null(ex) && length(tiers)) {
    per <- vapply(tiers, function(t) .glossary_example(code, t), character(1))
    per <- per[nzchar(per)]
    if (!length(per)) ex <- NULL
    else if (length(unique(per)) > 1L || length(per) < length(tiers)) {
      ex <- vapply(unique(unname(per)), function(txt) txt, character(1))
      names(ex) <- vapply(unique(unname(per)), function(txt)
        paste(names(per)[per == txt], collapse = "/"), character(1))
    }
  }
  structure(list(
    code = code, severity = g$severity, source = g$source,
    description = desc, suggestion = sugg,
    where = .FLAG_LOCATIONS[[code]], example = ex,
    whole_sheet = code %in% .SYNTHETIC_SCHEMA_FLAGS,
    # A finding on the timeseries is reported in that section of the report, not
    # on the Metadata and People sheets. This prevents TS_DUPLICATE_SERIES from
    # being described as reported on the Metadata and People sheets.
    timeseries = isTRUE(grepl("^Timeseries sheet", unname(.FLAG_LOCATIONS[code]))),
    blocks = identical(tiers, "CRITICAL"),
    blocks_when_critical = length(tiers) > 1L && "CRITICAL" %in% tiers),
    class = "mdb_explain_flag")
}

#' @export
print.mdb_explain_flag <- function(x, ...) {
  cat(x$code, "\n\n", sep = "")
  f <- function(label, txt) {
    if (is.null(txt) || length(txt) != 1L || is.na(txt) || !nzchar(txt)) return(invisible())
    wrapped <- strwrap(txt, width = 74, prefix = strrep(" ", 14))
    cat(sprintf("  %-12s", label),
        sub("^\\s+", "", paste(wrapped, collapse = "\n")), "\n", sep = "")
  }
  cat(sprintf("  %-12s%s%s\n", "severity", x$severity,
              if (isTRUE(x$blocks)) "  (blocks the submission)"
              else if (isTRUE(x$blocks_when_critical)) "  (blocks the submission when Critical)"
              else "  (does not block)"))
  f("raised by", x$source)
  f("where", x$where)
  # When the meaning depends on the severity, there is one text per group of
  # severities, each under the severities it is for.
  if (length(x$description) > 1L) {
    cat("  means\n")
    for (s in names(x$description)) f(s, x$description[[s]])
  } else f("means", x$description)
  # The fix is treated the same way.
  if (length(x$suggestion) > 1L) {
    cat("  fix\n")
    for (s in names(x$suggestion)) f(s, x$suggestion[[s]])
  } else f("fix", x$suggestion)
  # An example for some of the tiers only, or one for each, is printed under them.
  if (length(names(x$example)) >= 1L && all(nzchar(names(x$example)))) {
    cat("  example\n")
    for (s in seq_along(x$example)) f(names(x$example)[s], unname(x$example)[s])
  } else f("example", x$example)
  cat(sprintf("  %-12s%s\n", "attached to",
              if (x$whole_sheet)
                "the sheet: reported whichever sheet raises it"
              else if (isTRUE(x$timeseries))
                "the timeseries: reported in its own report section"
              else "a column: reported only on the Metadata and People sheets"))
  invisible(x)
}
