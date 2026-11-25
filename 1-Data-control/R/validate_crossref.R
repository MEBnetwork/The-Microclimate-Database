# =============================================================================
# validate_crossref.R
# Table presence checks and RAW_DATA_IDENTIFIER cross-referencing.
#
# Checks that the required sheets are present and that RAW_DATA_IDENTIFIER
# agrees between Metadata and the timeseries in both directions. It also checks
# that an identifier reused for several sensors can be matched to them, and that
# the natural unique key, META_ID and the SURVEY_ID of Vegetation metadata do
# not repeat. Further, it checks that at least one People row has a valid email
# address, that every Metadata row is owned by a People row, and that each
# META_ID and SURVEY_ID link points to a row that exists. It reports sheets
# outside the template and species data declared but not supplied.
#
# Uses make_flag() (defined in flags.R, same package namespace).
#
# Usage:
#   result <- validate_crossref(norm$data[[id]], id = id)
#   # or batch:
#   results <- validate_crossref_batch(norm)
# =============================================================================


# The opening sentence of the UNPROCESSABLE_SHEETS finding (sheets that are left
# out), for one sheet or several. The glossary text in flags.R opens with the
# same sentence.
.UNPROC_OPENING <- "Only the sheets of the submission template are checked and packaged."


# ---- Helper: find the Raw_data_identifier column ---------------------------
#' @keywords internal
#' @noRd
find_rdi_col <- function(df) {
  grep("raw[_. ]data[_. ]ident", names(df), ignore.case = TRUE, value = TRUE)[1]
}


# ---- Helper: find the Sensor_code column -----------------------------------
#' @keywords internal
#' @noRd
find_sensor_col <- function(df) {
  grep("^sensor[_. ]code$", names(df), ignore.case = TRUE, value = TRUE)[1]
}


# ---- Helper: row numbers as ranges -----------------------------------------
#' Writes Metadata row numbers as ranges, e.g., "1-80" or "1-5, 7, 9-80". A
#' range covers only consecutive numbers that are all present, so "1-80" can be
#' copied into the People meta_id column as it stands. After `max_runs` runs of
#' numbers, the rest is summarised as "... (N more rows)".
#' @keywords internal
#' @noRd
.id_ranges <- function(x, max_runs = 10L) {
  x <- sort(unique(as.integer(x)))
  if (!length(x)) return("")
  brk    <- c(0L, which(diff(x) != 1L), length(x))
  starts <- x[brk[-length(brk)] + 1L]
  ends   <- x[brk[-1L]]
  runs   <- ifelse(starts == ends, as.character(starts), paste0(starts, "-", ends))
  if (length(runs) <= max_runs) return(paste(runs, collapse = ", "))
  rest <- sum(ends[-seq_len(max_runs)] - starts[-seq_len(max_runs)] + 1L)
  paste(c(runs[seq_len(max_runs)], sprintf("... (%d more rows)", rest)), collapse = ", ")
}


# ---- Helper: identify timeseries sheets ------------------------------------
#' A sheet is timeseries if it has a Raw_data_identifier column
#' and is not the Metadata sheet.
#'
#' @param sheets  Named list of data.frames (one dataset).
#' @return Character vector of timeseries sheet names.
#' @keywords internal
#' @noRd
find_ts_sheets <- function(sheets) {
  ts_names <- character(0)
  for (sname in names(sheets)) {
    if (grepl("^metadata$", sname, ignore.case = TRUE)) next
    df <- sheets[[sname]]
    if (is.null(df) || ncol(df) == 0) next
    if (!is.na(find_rdi_col(df))) {
      ts_names <- c(ts_names, sname)
    }
  }
  ts_names
}


# ---- Identifiers on one side only: the kinds and their texts ---------------
# CROSSREF_RDI_NOT_IN_METADATA (identifiers on the time series sheet without a
# Metadata row) and CROSSREF_RDI_NOT_IN_TIMESERIES (Metadata identifiers without
# measurements) list their identifiers as bullets, grouped by the likely reason,
# at most 10 in all, and give one advice line per reason found. The lists are
# put together from the texts below by .bullet_groups() and .advice_lines()
# (own_advice.R). Each side lists its kinds in the order shown, which is the
# order of the groups and of the numbered advice lines.
#
# "ts" is the time series side (CROSSREF_RDI_NOT_IN_METADATA), "meta" the
# Metadata side (CROSSREF_RDI_NOT_IN_TIMESERIES). `other` names the sheet a
# bullet's partner is on: "• {id} (Metadata: {partner})".
#
# The two one-kind sentences of the Metadata side (used when a finding has only
# one kind) mirror those of the time series side with the sheets swapped. The
# 'NA_' kind has no one-kind sentence, so a lone group of them follows the
# opening sentence directly, as the "Not in Metadata at all" group does.
#' @noRd
.UNMATCHED_TEXTS <- list(
  ts = list(
    other   = "Metadata",
    opening = c("%s identifier on the time series sheet has no row in Metadata.",
                "%s identifiers on the time series sheet have no row in Metadata."),
    kinds = list(
      written = list(
        heading = "Probably written another way in Metadata ({n}):",
        alone   = "Each looks like a Metadata identifier written another way:",
        prefix  = "Written another way",
        advice  = "if they are the same sensor, use one identifier for it in both sheets."),
      capitals = list(
        heading = "Only the capitals differ from Metadata ({n}):",
        alone   = "Each matches a Metadata identifier apart from its capitals:",
        prefix  = "Only the capitals differ",
        advice  = "use the same spelling, capitals included, in both sheets."),
      none = list(
        heading = "Not in Metadata at all ({n}):",
        alone   = NULL,
        prefix  = "Not in Metadata at all",
        advice  = paste("add a Metadata row describing each of these sensors, or remove",
                        "their measurements if they do not belong in this submission.")),
      left_empty = list(
        heading = "Identifiers that were left empty ({n}):",
        alone   = NULL,
        prefix  = "Left empty",
        advice  = paste("an identifier starting with 'NA_' is what remains when an",
                        "identifier was missing when measurement data was put together.",
                        "Give these measurements the identifier corresponding to the",
                        "sensor that measured them.")))),
  meta = list(
    other   = "time series sheet",
    opening = c("%s identifier in Metadata has no measurements in the time series sheet.",
                "%s identifiers in Metadata have no measurements in the time series sheet."),
    kinds = list(
      written = list(
        heading = "Probably written another way on the time series sheet ({n}):",
        alone   = "Each looks like an identifier on the time series sheet written another way:",
        prefix  = "Written another way",
        advice  = "if they are the same sensor, use one identifier for it in both sheets."),
      capitals = list(
        heading = "Only the capitals differ from the time series sheet ({n}):",
        alone   = "Each matches an identifier on the time series sheet apart from its capitals:",
        prefix  = "Only the capitals differ",
        advice  = "use the same spelling, capitals included, in both sheets."),
      none = list(
        heading = "No measurements at all ({n}):",
        alone   = NULL,
        prefix  = "No measurements at all",
        advice  = paste("add these sensors' measurements. If a sensor recorded nothing",
                        "for this submission, remove its Metadata row.")))))

#' Why each identifier on one side has no counterpart on the other. The kinds
#' are tried in this order, so a name with a partner is never called empty.
#' "capitals": the other side has it in other capitals. "written": the other
#' side has exactly one unmatched identifier whose letters and digits start this
#' one's, or the other way round. The shared start has at least four letters and
#' digits, and what follows it is not a digit. "left_empty": see
#' .unmatched_left_empty(); only when `file_ids` is given (the timeseries side).
#' "none": no counterpart.
#'
#' @param missing_ids     The identifiers without a counterpart, in order.
#' @param other_ids       Every identifier on the other side.
#' @param other_unmatched The other side's identifiers without a counterpart.
#' @param file_ids        Every identifier in the file, or NULL to skip 'NA_'.
#' @return data.frame(id, kind, partner), one row per `missing_ids`, in order;
#'   `partner` is NA for "left_empty" and "none".
#' @noRd
.unmatched_kinds <- function(missing_ids, other_ids, other_unmatched, file_ids = NULL) {
  missing_ids <- as.character(missing_ids)
  n <- length(missing_ids)
  kind <- rep("none", n); partner <- rep(NA_character_, n)
  if (!n) return(data.frame(id = character(0), kind = character(0),
                            partner = character(0), stringsAsFactors = FALSE))
  twin <- match(tolower(missing_ids), tolower(as.character(other_ids)))
  kind[!is.na(twin)] <- "capitals"
  partner[!is.na(twin)] <- as.character(other_ids)[twin[!is.na(twin)]]
  other_unmatched <- as.character(other_unmatched)
  if (length(other_unmatched)) {
    norm <- function(x) tolower(gsub("[^A-Za-z0-9]+", "", x))
    nu <- norm(other_unmatched)
    starts <- function(long, short) nchar(short) >= 4L & startsWith(long, short) &
      !grepl("^[0-9]", substring(long, nchar(short) + 1L))
    for (i in which(kind == "none")) {
      m <- norm(missing_ids[i])
      if (!nzchar(m)) next
      hit <- other_unmatched[nzchar(nu) & (starts(nu, m) | starts(m, nu))]
      # Named only when it is the one such name: of two, either could be meant.
      if (length(hit) == 1L) { kind[i] <- "written"; partner[i] <- hit }
    }
  }
  if (!is.null(file_ids)) {
    empty <- kind == "none" & .unmatched_left_empty(missing_ids, file_ids)
    kind[empty] <- "left_empty"
  }
  data.frame(id = missing_ids, kind = kind, partner = partner, stringsAsFactors = FALSE)
}

#' TRUE for each identifier that is what remains of an empty one. Upstream tools
#' built each identifier as paste0(base, "_", sensor), so an empty base became
#' "NA", giving e.g., "NA_Temperature". The clean step drops such rows only if
#' they have no date and are not in Metadata. This is done by
#' drop_na_ghost_rows() in clean_values.R. An identifier counts only if the text
#' after "NA_" is the sensor ending of another identifier in the file (e.g.,
#' "AB01_Temperature"), so that a Namibian plot such as "NA_PLOT01" is not
#' taken. Two more guards apply. The text after "NA_" must contain a letter, as
#' a sensor name does (e.g., "T1", "Temperature"), because "NA_1" is more likely
#' a plot. And identifiers that themselves start with "NA_" are not used as
#' evidence, since in a Namibian file every identifier may.
#' @noRd
.unmatched_left_empty <- function(ids, file_ids) {
  ids <- as.character(ids)
  file_ids <- unique(as.character(file_ids[!is.na(file_ids)]))
  others <- file_ids[!startsWith(file_ids, "NA_")]
  vapply(ids, function(x) {
    if (is.na(x) || !startsWith(x, "NA_")) return(FALSE)
    rest <- substring(x, 4L)
    if (!grepl("[[:alpha:]]", rest)) return(FALSE)
    any(endsWith(others, paste0("_", rest)) & nchar(others) > nchar(rest) + 1L)
  }, logical(1), USE.NAMES = FALSE)
}

#' Each identifier as its bullet shows it, without the "• ": "{id}", or
#' "{id} ({other sheet}: {partner})" where it has a likely partner.
#' @noRd
.unmatched_line <- function(kinds, side = c("ts", "meta")) {
  side <- match.arg(side)
  if (!nrow(kinds)) return(character(0))
  ifelse(is.na(kinds$partner), kinds$id,
         sprintf("%s (%s: %s)", kinds$id, .UNMATCHED_TEXTS[[side]]$other, kinds$partner))
}

#' The description and the "How to fix" of one unmatched-identifier finding.
#' @param kinds A .unmatched_kinds() frame with at least one row.
#' @param side  "ts" (CROSSREF_RDI_NOT_IN_METADATA) or "meta"
#'              (CROSSREF_RDI_NOT_IN_TIMESERIES).
#' @return list(description, advice).
#' @noRd
.unmatched_finding <- function(kinds, side = c("ts", "meta")) {
  side <- match.arg(side)
  tx <- .UNMATCHED_TEXTS[[side]]
  n <- nrow(kinds)
  opening <- sprintf(tx$opening[if (n == 1L) 1L else 2L],
                     format(n, big.mark = ",", scientific = FALSE, trim = TRUE))
  line <- .unmatched_line(kinds, side)
  groups <- lapply(names(tx$kinds), function(k)
    .bullet_group(tx$kinds[[k]]$heading, line[kinds$kind == k], alone = tx$kinds[[k]]$alone))
  found <- tx$kinds[names(tx$kinds) %in% kinds$kind]
  list(description = .bullet_groups(opening, groups),
       advice = .advice_lines(text = vapply(found, `[[`, character(1), "advice"),
                              prefix = vapply(found, `[[`, character(1), "prefix"),
                              about = "identifiers"))
}


# =============================================================================
# SINGLE-DATASET CROSS-REFERENCE
# =============================================================================

#' Validate table presence and RAW_DATA_IDENTIFIER cross-references
#' for one dataset.
#'
#' Checks:
#'   1. Required sheets exist (Metadata, People), Metadata has a
#'      Raw_data_identifier column, and there is at least one timeseries sheet.
#'   2. Sheets outside the submission template are reported as left out.
#'   3. Species data declared in Metadata but not supplied.
#'   4. RAW_DATA_IDENTIFIER on a measurement sheet but not in Metadata, and
#'      the other way round. Both read the sheets .ts_check_sheets() keeps and
#'      the sheets the assembler packages as a timeseries, not every sheet with
#'      an identifier column.
#'   5. A Raw_data_identifier reused for several sensors that cannot be matched
#'      to the timeseries columns.
#'   6. Duplicate Raw_data_identifier + Sensor_code in Metadata, which is the
#'      natural unique key, and duplicate META_ID.
#'   7. No People row with a valid email address.
#'   8. SURVEY_ID: unique in Vegetation metadata, and the values in Vegetation
#'      data and People are listed in Vegetation metadata.
#'   9. Metadata rows that no People row owns, and People meta_id values that
#'      are not Metadata row numbers.
#'
#' @param sheets  Named list of data.frames for one identifier.
#' @param id      Character; identifier name (for messages).
#' @return A list with $flags (data.frame of make_flag() entries),
#'   $meta_ids, $ts_ids, $ts_sheets. $ts_sheets and $ts_ids cover every sheet
#'   find_ts_sheets() takes, measurement sheet or not.
#' @noRd
validate_crossref <- function(sheets, id = "unknown", frozen = NULL, cases = NULL) {

  flags <- list()
  # The findings that are about specific rows, so that the Your file tab and the
  # review workbook can mark those rows (.crossref_locate_finding_rows). Each
  # entry holds the flag code, severity, sheet, column, the row numbers in the
  # sheet as this check read it, and the text shown for each row (detail). It
  # also holds `verify`, which says how the rows are checked against the
  # submitted sheet before they are marked: "nrow" (same number of rows) or
  # "rdi" (also the same identifier on each row).
  row_findings <- list()
  add_rows <- function(code, severity, sheet, column, rows, detail, verify = "nrow",
                       check = NULL) {
    rows <- as.integer(rows)
    if (!length(rows)) return(invisible())
    row_findings[[length(row_findings) + 1L]] <<- list(
      code = code, severity = severity, sheet = sheet, column = column, rows = rows,
      detail = detail, verify = verify, check = check,
      n = nrow(sheets[[sheet]]))
    invisible()
  }

  # Normalise: if bare data.frame, wrap it
  if (is.data.frame(sheets)) sheets <- list(Data = sheets)

  sheet_names <- names(sheets)
  sheet_names_upper <- toupper(sheet_names)

  # ---- 1. Required sheet presence ------------------------------------------
  has_metadata <- any(grepl("^metadata$", sheet_names, ignore.case = TRUE))
  has_people   <- any(grepl("^people$", sheet_names, ignore.case = TRUE))

  if (!has_metadata) {
    flags[[length(flags) + 1]] <- make_flag(
      "CRITICAL", "missing_sheet", "Metadata",
      "Required sheet 'Metadata' not found",
      "Dataset must include a Metadata sheet"
    )
  }

  if (!has_people) {
    flags[[length(flags) + 1]] <- make_flag(
      "CRITICAL", "missing_sheet", "People",
      "Required sheet 'People' not found",
      "Dataset must include a People sheet"
    )
  }

  # ---- 1-bis. Unprocessable sheets ----------------------------------------
  # Submitters sometimes include sheets outside the current schema
  # (PEATLAND METADATA, GROUNDWATER AND PEAT DATA, custom add-ons).
  # Without this check those sheets are silently skipped by classify_sheets,
  # and the submitter has no signal that their data was dropped. Fires
  # MAJOR per dataset naming the affected sheets + row counts.
  #
  # Intentional-scaffold sheets (README, APP HABITAT TYPES) are NOT flagged:
  # they are template scaffolding and contain no submitter data. Same for
  # empty-row sheets - if there's nothing to drop, there's nothing to flag.
  .INTENTIONAL_SCAFFOLD <- c("README", "APP HABITAT TYPES")
  .SCHEMA_KNOWN_SHEETS  <- c("METADATA", "PEOPLE", "VEGETATION METADATA",
                              "VEGETATION DATA", "SPECIES DETAILS")
  # The sheets that hold measurements, found by .ts_check_sheets(), the rule
  # that the Time and date checks use too. The identifier checks (4 and 5 below)
  # use the result as well. If the rule itself fails, every sheet with an
  # identifier column is used instead, so that an error in the rule does not
  # turn into a finding.
  meas_sheets <- tryCatch(.ts_check_sheets(sheets), error = function(e) {
    .note_check_error("crossref_sheet_rule", id, e)
    message(sprintf(paste0("  [crossref] %s: the measurement-sheet rule failed ",
                           "(%s); every sheet with an identifier column ",
                           "counts as a timeseries"),
                    id, conditionMessage(e)))
    find_ts_sheets(sheets)
  })
  # The role the assembler gives each sheet, together with the roles the
  # submitter confirmed in the app's Sheets review (the option
  # mebr.sheet_reclassify, which assemble_bexis reads too). asm_ts_sheets are
  # the sheets it packages as a timeseries (an identifier and a Time column),
  # nearly always among meas_sheets. asm_role_sheets are the sheets it packages
  # as Metadata, People, Vegetation or Species details. Both are used so that a
  # sheet that is packaged is not reported as left out. One gap remains: a sheet
  # whose identifier column is a synonym (Sensor, Logger, ...) that the
  # assembler accepts in try_accept_timeseries_synonyms is still reported. If
  # the classification fails, both are empty and only the name test applies.
  asm_roles <- tryCatch(
    classify_sheets(sheets, reclassify = getOption("mebr.sheet_reclassify", NULL)),
    error = function(e) {
      .note_check_error("crossref_classify_sheets", id, e)
      NULL
    })
  asm_ts_sheets   <- if (is.null(asm_roles)) character(0) else
    as.character(asm_roles$timeseries)
  asm_role_sheets <- if (is.null(asm_roles)) character(0) else
    as.character(unlist(asm_roles[c("metadata", "people", "veg_meta",
                                    "veg_data", "species")]))
  # The sheets reported in the Major UNPROCESSABLE_SHEETS finding below are the
  # sheets left out of the archive the MDB processes. A sheet is reported when
  # it is not empty and is none of: a known template sheet (by its name, or by
  # the role classify_sheets() gives it, which takes into account the roles the
  # submitter confirmed in the app), template scaffolding (README, APP HABITAT
  # TYPES), or a timeseries.
  #
  # A timeseries here is a sheet with measurements (meas_sheets), or a sheet
  # that classify_sheets() gives the timeseries role and that assemble_bexis,
  # which builds the package, therefore packages as a timeseries. A sheet with
  # measurements that assemble_bexis leaves out because it has no Time column is
  # reported by the Critical TS_TIME_MISSING instead.
  #
  # The check looks for measurements, not for a Raw_data_identifier column.
  # Skipping every sheet with an identifier column would leave out a sheet that
  # only lists something per identifier (e.g., a "DOI" sheet) with no note to
  # the submitter at all. Such a sheet has no measurements, so it is reported:
  # classify_sheets() puts it in `skipped`, so it is not in the archive,
  # although the package (the zip the submitter downloads) still has the
  # submitter's own file with the sheet in it. Species details and Vegetation
  # sheets that have an identifier column are packaged under their own roles, so
  # they are not reported.
  unproc <- character(0)
  for (sname in sheet_names) {
    upper <- toupper(sname)
    if (upper %in% .SCHEMA_KNOWN_SHEETS || sname %in% asm_role_sheets) next
    if (upper %in% .INTENTIONAL_SCAFFOLD) next
    if (sname %in% meas_sheets || sname %in% asm_ts_sheets) next
    df <- sheets[[sname]]
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) next
    unproc <- c(unproc, sname)
  }
  if (length(unproc) > 0L) {
    detail <- vapply(unproc, function(s) {
      sprintf("'%s' (%d row%s)", s, nrow(sheets[[s]]),
              if (nrow(sheets[[s]]) == 1L) "" else "s")
    }, character(1))
    one <- length(unproc) == 1L
    flags[[length(flags) + 1]] <- make_flag(
      "MAJOR", "UNPROCESSABLE_SHEETS", paste(unproc, collapse = ", "),
      # The finding's text says the sheet is not in the archive the MDB
      # processes, rather than that nothing from it reaches the package: the
      # package keeps the submitter's own file, and the review workbook keeps
      # the sheet. The opening sentence is .UNPROC_OPENING.
      if (one)
        sprintf(paste(.UNPROC_OPENING, "1 sheet in your file is not part of the submission",
                      "template, so we left it out: %s. It is not in the archive",
                      "the MDB processes. The copy of your file in the package",
                      "still has it."), detail)
      else
        sprintf(paste(.UNPROC_OPENING, "%d sheets in your file are not part of the submission",
                      "template, so we left them out: %s. They are not in the",
                      "archive the MDB processes. The copy of your file in the",
                      "package still has them."),
                length(unproc), paste(detail, collapse = ", ")),
      # The note that there is nothing to do comes first, because the check has
      # already left the sheet out.
      if (one)
        paste("If you do not need this sheet, there is nothing to do. If it holds",
              "data you want included, put that data into the sheets of the",
              "submission template, or contact the MDB team.")
      else
        paste("If you do not need these sheets, there is nothing to do. If they hold",
              "data you want included, put that data into the sheets of the",
              "submission template, or contact the MDB team.")
    )
  }

  # ---- 1-ter. Species data declared in Metadata but not supplied -----------
  # SPECIES_COMPOSITION and SPECIES_TRAIT in Metadata hold the submitter's own
  # YES or NO answer to "do you have this data". A sheet with no rows under its
  # header is dropped when the workbook is read, so a YES with nothing behind it
  # looks like a sheet that was never included, and without this check it would
  # pass unnoticed. A blank optional sheet on its own says nothing; only the
  # contradiction with the submitter's YES is worth raising.
  #
  # Both columns accept only YES or NO (a Critical schema check). The answers
  # listed in .SPECIES_PROMISED_YES (clean_values.R), which promise the data
  # later (e.g., "not yet"), are read as YES in the clean step, because YES
  # records that the data exists, not that it has arrived. This finding is what
  # those submissions get instead, and it makes them findable: when someone
  # needs the species data, they can select the YES rows whose Vegetation data
  # or Species details sheet is empty and contact those submitters.
  #
  # The finding is MAJOR, not CRITICAL: only Critical findings decide the
  # verdict, and a submitter may knowingly send the rest of a dataset before the
  # vegetation survey is done. This tells the submitter what is missing without
  # blocking the submission.
  .DECLARED_SPECIES <- list(
    list(col = "SPECIES_COMPOSITION", sheet = "VEGETATION_DATA",
         label = "Vegetation data", holds = "which species are present"),
    list(col = "SPECIES_TRAIT", sheet = "SPECIES_DETAILS",
         label = "Species details", holds = "the measured species traits"))

  meta_idx <- which(grepl("^metadata$", sheet_names, ignore.case = TRUE))[1]
  if (!is.na(meta_idx)) {
    meta_df    <- sheets[[meta_idx]]
    sheets_norm <- normalise_colname(sheet_names)
    if (is.data.frame(meta_df) && ncol(meta_df) > 0L) {
      meta_cols <- normalise_colname(names(meta_df))
      for (spec in .DECLARED_SPECIES) {
        ci <- match(spec$col, meta_cols)
        if (is.na(ci)) next
        vals <- toupper(trimws(as.character(meta_df[[ci]])))
        if (!any(vals == "YES", na.rm = TRUE)) next

        si <- match(spec$sheet, sheets_norm)
        target <- if (is.na(si)) NULL else sheets[[si]]
        if (!is.null(target) && is.data.frame(target) && nrow(target) > 0L) next

        flags[[length(flags) + 1]] <- make_flag(
          "MAJOR", "CROSSREF_SPECIES_DATA_DECLARED_MISSING", spec$col,
          sprintf(paste0(
            "The Metadata sheet answers YES to %s, but the '%s' sheet, which ",
            "holds %s, has no records in this submission. Either the data was ",
            "left out of the file, or the answer should be NO."),
            spec$col, spec$label, spec$holds),
          sprintf(paste0(
            "Add the species data to the '%s' sheet, or set %s to NO if you ",
            "are not submitting it."), spec$label, spec$col)
        )
        # One record for each Metadata row that answers YES, with the text shown
        # for that row.
        add_rows("CROSSREF_SPECIES_DATA_DECLARED_MISSING", "MAJOR", sheet_names[meta_idx],
                 names(meta_df)[ci], which(vals == "YES"),
                 sprintf(paste("This answers YES, but the '%s' sheet has no records in this",
                               "submission. Either the data was left out of the file, or the",
                               "answer should be NO."), spec$label))
      }
    }
  }

  # ---- 2. Vegetation sheet consistency -------------------------------------
  # We deliberately do not require both vegetation sheets to be present:
  #   * The schema has only a one-way vegetation key: Vegetation data refers to
  #     Vegetation metadata through SURVEY_ID. A submission with Vegetation
  #     metadata only is therefore structurally valid.
  #   * assemble_bexis.R already leaves out empty optional sheets without error.
  #   * The downstream SQL formatter guards every vegetation block with
  #     `if (!is.na(dataRDS$DATA$VEGETATION.X))` and sets the corresponding SQL
  #     table to NA when the block is absent.
  # The check that remains is the SURVEY_ID cross-reference further down, which
  # raises CROSSREF_SURVEY_ID_DATA_NOT_IN_META when Vegetation data refers to a
  # SURVEY_ID that Vegetation metadata does not define. That is the broken case.
  # Every sheet that is present is also written to the review workbook, so
  # curators see a partial vegetation sheet without a finding to nag them.

  # If no Metadata, can't do cross-ref - return early
  if (!has_metadata) {
    flag_df <- if (length(flags) > 0) do.call(rbind, flags) else {
      data.frame(severity = character(), flag = character(),
                 column = character(), description = character(),
                 suggestion = character(), stringsAsFactors = FALSE)
    }
    return(list(flags = flag_df, meta_ids = character(0),
                ts_ids = character(0), ts_sheets = character(0)))
  }

  # ---- 3. Locate Metadata and its Raw_data_identifier ----------------------
  meta_name <- sheet_names[grepl("^metadata$", sheet_names, ignore.case = TRUE)][1]
  meta      <- sheets[[meta_name]]
  rdi_col   <- find_rdi_col(meta)

  if (is.na(rdi_col)) {
    flags[[length(flags) + 1]] <- make_flag(
      "CRITICAL", "missing_rdi_col", "Metadata",
      "Raw_data_identifier column not found in Metadata",
      "Metadata must have a Raw_data_identifier column"
    )
    flag_df <- do.call(rbind, flags)
    return(list(flags = flag_df, meta_ids = character(0),
                ts_ids = character(0), ts_sheets = character(0)))
  }

  meta_ids <- unique(na.omit(as.character(meta[[rdi_col]])))

  # ---- 4. Identify timeseries sheets and collect their IDs -----------------
  ts_sheets <- find_ts_sheets(sheets)

  if (length(ts_sheets) == 0) {
    flags[[length(flags) + 1]] <- make_flag(
      "CRITICAL", "no_timeseries", NA_character_,
      "No timeseries sheets found (no sheets with Raw_data_identifier column besides Metadata)",
      "Dataset must include timeseries data sheets"
    )
    flag_df <- do.call(rbind, flags)
    return(list(flags = flag_df, meta_ids = meta_ids,
                ts_ids = character(0), ts_sheets = character(0)))
  }

  # Collect all unique Raw_data_identifier values from the given sheets
  .ids_on <- function(snames) {
    ids <- character(0)
    for (sname in snames) {
      df <- sheets[[sname]]
      rdi <- find_rdi_col(df)
      if (!is.na(rdi)) {
        ids <- c(ids, unique(na.omit(as.character(df[[rdi]]))))
      }
    }
    unique(ids)
  }
  ts_ids <- .ids_on(ts_sheets)

  # The identifiers that the two checks below compare with Metadata come from
  # the measurement sheets only: .ts_check_sheets(), the rule the Time and date
  # checks use. find_ts_sheets() also takes a Species details, Vegetation or DOI
  # sheet that has an identifier column, but the identifiers on such a sheet are
  # not measurements and never reach the package's timeseries. Otherwise, they
  # would give a Critical for identifiers that were never measured. Both
  # directions use the same set, so they cannot disagree about which identifiers
  # have measurements. meas_sheets is set in section 1-bis, and falls back to
  # every sheet with an identifier column if the rule itself fails.
  #
  # A sheet the assembler packages as a timeseries (asm_ts_sheets, also from
  # 1-bis) counts too, with or without measurements: an identifier and a
  # Time-like column are enough for it to be packaged, so its identifiers reach
  # the package's timeseries, and one that Metadata lacks must be reported. This
  # is the same idea of a timeseries as in the left-out-sheets check in 1-bis.
  chk_ids <- .ids_on(union(meas_sheets, asm_ts_sheets))

  # ---- 5. Cross-reference (both directions) --------------------------------
  # Identifiers with measurements but no Metadata row, and Metadata identifiers
  # without measurements. Each finding groups its identifiers by the likely
  # reason (.unmatched_kinds): only the capitals differ, written another way,
  # left empty ('NA_', time series side only), or no counterpart. The capitals
  # are tried first because in Excel's narrow columns an upper-case 'O' and a
  # lower-case 'o' look the same: a submitter told that "SiteO1_*" is missing
  # from Metadata cannot easily see "Siteo1_*" there.
  ts_not_in_meta <- setdiff(chk_ids, meta_ids)
  meta_not_in_ts <- setdiff(meta_ids, chk_ids)
  ts_kinds <- .unmatched_kinds(ts_not_in_meta, meta_ids, meta_not_in_ts,
                               file_ids = union(union(meta_ids, ts_ids), chk_ids))
  meta_kinds <- .unmatched_kinds(meta_not_in_ts, chk_ids, ts_not_in_meta)
  # Kept on the result so that the app can list every identifier with its rows
  # in the submitted file (.unmatched_context_for). The review workbook can also
  # mark the Metadata rows (.crossref_locate_rows). The text of each identifier
  # is its bullet in the finding, with its likely partner. The kinds give the
  # order of the app's list, which is also the order of the groups.
  unmatched <- list(
    meta_sheet = meta_name, ts_sheets = union(meas_sheets, asm_ts_sheets),
    meta_not_in_ts = meta_not_in_ts, ts_not_in_meta = ts_not_in_meta,
    meta_kinds = meta_kinds, ts_kinds = ts_kinds,
    meta_text = stats::setNames(.unmatched_line(meta_kinds, "meta"), meta_not_in_ts),
    ts_text = stats::setNames(.unmatched_line(ts_kinds, "ts"), ts_not_in_meta))
  if (length(ts_not_in_meta) > 0) {
    f <- .unmatched_finding(ts_kinds, "ts")
    flags[[length(flags) + 1]] <- make_flag(
      "CRITICAL", "rdi_ts_not_in_meta", NA_character_, f$description, f$advice)
  }

  # Check the other direction too: an identifier in Metadata with no measurements.
  # Critical since v0.9.99: the measurements may not have made it into the file,
  # and only the submitter can say whether to add them or remove the rows. Nothing
  # is removed here.
  if (length(meta_not_in_ts) > 0) {
    f <- .unmatched_finding(meta_kinds, "meta")
    flags[[length(flags) + 1]] <- make_flag(
      "CRITICAL", "rdi_meta_not_in_ts", NA_character_, f$description, f$advice)
  }

  # ---- 5-bis. Multi-sensor RDI resolvability (pre-verdict) -----------------
  # A Raw_data_identifier in Metadata can be reused for several sensors on one
  # logger (the natural key is Raw_data_identifier + Sensor_code, not the
  # identifier alone). Such a dataset can only be assembled if the sensor
  # identifiers that the wide-to-long pivot creates from the timeseries columns
  # can be matched back to the Metadata rows. reconcile_multisensor_rdi() in
  # assemble_bexis.R does this automatically when the timeseries sensor columns
  # line up one to one with the sensor keys of each logger's Metadata rows. When
  # they cannot, the join either leaves the measurement blank or gives every
  # sensor the measurement of the first row (e.g., relative-humidity rows
  # labelled as temperature). This only shows up after the pivot, in assembly,
  # which runs after the verdict has been decided. We predict it here so that a
  # dataset that cannot be resolved fails instead of being silently exported.
  #
  # The prediction is deliberately conservative. A reused identifier is flagged
  # only when it has more than one distinct measurement, because with a single
  # measurement the sensor can be inferred. In addition, neither its Sensor_code
  # values nor its measurement values may line up one to one with the timeseries
  # value columns. Anything the pipeline can resolve on its own is left alone.
  .ts_value_cols <- function(df) {
    if (is.null(df) || !is.data.frame(df)) return(character(0))
    nm <- toupper(trimws(names(df)))
    nm <- gsub("\\*$", "", nm)
    tp <- if (exists(".TIME_COL_PATTERN", mode = "character"))
            get(".TIME_COL_PATTERN") else "^TIME($|[^A-Z])"
    keyish <- nm %in% c("RAW_DATA_IDENTIFIER", "YEAR", "MONTH", "DAY", "TIME") |
              grepl(tp, nm)
    unique(nm[!keyish])
  }
  micro_col <- grep("^microclimate[_. ]?measurement$", names(meta),
                    ignore.case = TRUE, value = TRUE)[1]
  scode_col <- find_sensor_col(meta)
  rdi_vals  <- trimws(as.character(meta[[rdi_col]]))
  reused_rdi <- unique(rdi_vals[duplicated(rdi_vals) &
                                  !is.na(rdi_vals) & nzchar(rdi_vals)])
  if (length(reused_rdi) > 0L && !is.na(micro_col)) {
    # Predict the sensor identifiers (SENSOR_ID) that the pivot will create,
    # from the value columns of the timeseries sheets. This is only reliable
    # when every timeseries sheet has the same value columns (one uniform wide
    # layout). If the sheets differ, we cannot tell which sensors belong to
    # which logger, so no prediction is made, rather than risk a false failure.
    val_sets <- lapply(ts_sheets, function(s) sort(.ts_value_cols(sheets[[s]])))
    homogeneous <- length(val_sets) > 0L &&
      all(vapply(val_sets, function(v) identical(v, val_sets[[1]]), logical(1)))
    sid_pred <- if (length(val_sets) > 0L) val_sets[[1]] else character(0)

    .bijection <- function(keys, sensors) {
      keys <- toupper(trimws(keys)); sensors <- toupper(trimws(sensors))
      keys <- keys[!is.na(keys) & nzchar(keys)]
      if (length(keys) == 0L || length(keys) != length(sensors)) return(FALSE)
      if (anyDuplicated(keys) || anyDuplicated(sensors)) return(FALSE)
      setequal(keys, sensors)
    }

    unresolved <- character(0)
    if (homogeneous && length(sid_pred) > 1L) {
      for (r in reused_rdi) {
        rows  <- which(rdi_vals == r)
        micros <- unique(toupper(trimws(as.character(meta[[micro_col]][rows]))))
        micros <- micros[!is.na(micros) & nzchar(micros)]
        if (length(micros) <= 1L) next   # single measurement -> inferable, fine
        ok_code  <- !is.na(scode_col) &&
          .bijection(as.character(meta[[scode_col]][rows]), sid_pred)
        ok_micro <- .bijection(as.character(meta[[micro_col]][rows]), sid_pred)
        if (!ok_code && !ok_micro) unresolved <- c(unresolved, r)
      }
    }

    # The description of the Critical rdi_multisensor_unresolved finding lists
    # the names that do not match, so the submitter sees what to rename. It does
    # so for the reused identifiers (one Raw_data_identifier on several Metadata
    # rows) whose rows the multi-sensor check above cannot match one to one to
    # the timeseries columns (`unresolved`). The names are the Sensor_code
    # values with no timeseries column of the same name, and the columns with no
    # Sensor_code, compared ignoring case and a trailing "*" and spelled as the
    # file spells them. When one Sensor_code and one column are all that is
    # left, they are probably the same sensor written two ways (e.g.,
    # Sensor_code "Soil_moisture", column "Soil_moisture_raw"), and the
    # description says so. Identifiers with the same mismatch share one line,
    # and only three such lines are given, with no note about the rest.
    mismatch_txt <- character(0)
    if (length(unresolved) > 0L && !is.na(scode_col)) {
      d1 <- sheets[[ts_sheets[1]]]
      up <- toupper(trimws(gsub("\\*$", "", trimws(names(d1)))))
      col_name <- function(u) { j <- match(u, up); ifelse(is.na(j), u, names(d1)[j]) }
      left <- vapply(unresolved, function(r) {
        codes <- trimws(as.character(meta[[scode_col]][rdi_vals == r]))
        no_col <- unique(codes[!toupper(codes) %in% sid_pred & !is.na(codes) & nzchar(codes)])
        no_code <- col_name(sid_pred[!sid_pred %in% toupper(codes)])
        q <- function(x) paste0("'", x, "'", collapse = ", ")
        if (!length(no_col) && !length(no_code)) return("")
        if (length(no_col) == 1L && length(no_code) == 1L)
          return(sprintf(paste("Sensor_code %s has no timeseries column of that name, and the column %s",
                               "has no Sensor_code: they are probably the same sensor, so give them the",
                               "same name."), q(no_col), q(no_code)))
        q_and <- function(x) {
          x <- paste0("'", x, "'")
          if (length(x) <= 1L) x else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
        }
        paste0(if (length(no_col)) sprintf("Sensor_code%s %s %s no timeseries column of the same name",
                                           if (length(no_col) == 1L) "" else "s", q_and(no_col),
                                           if (length(no_col) == 1L) "has" else "have"),
               if (length(no_col) && length(no_code)) "; " else "",
               if (length(no_code)) sprintf("the column%s %s %s no Sensor_code",
                                            if (length(no_code) == 1L) "" else "s", q_and(no_code),
                                            if (length(no_code) == 1L) "has" else "have"), ".")
      }, character(1))
      by_txt <- split(unresolved[nzchar(left)], left[nzchar(left)])
      mismatch_txt <- vapply(utils::head(names(by_txt), 3L), function(txt) {
        ids <- by_txt[[txt]]
        sprintf("For %s: %s", if (length(ids) == 1L) ids
                else paste(paste(ids[-length(ids)], collapse = ", "), "and", ids[length(ids)]), txt)
      }, character(1))
    }

    if (length(unresolved) > 0L) {
      show <- if (length(unresolved) > 5L)
        paste(c(head(unresolved, 5L),
                sprintf("... (%d more)", length(unresolved) - 5L)), collapse = ", ")
      else paste(unresolved, collapse = ", ")
      flags[[length(flags) + 1]] <- make_flag(
        "CRITICAL", "rdi_multisensor_unresolved", "Raw_data_identifier",
        sprintf(paste0(
          "%d Raw_data_identifier value(s) are reused for several different ",
          "measurements on the same logger, but the timeseries sensor columns ",
          "do not line up with the sensors listed in Metadata: %s. When this ",
          "happens the measurement type cannot be assigned to each timeseries, ",
          "so the data would be exported with blank or wrong measurement labels.%s"),
          length(unresolved), show,
          if (length(mismatch_txt)) paste0(" ", paste(mismatch_txt, collapse = " ")) else ""),
        paste(
          "Give each sensor its own Raw_data_identifier (for example add the",
          "measurement or the Sensor_code as a suffix), or name the timeseries",
          "value columns to match the Sensor_code values in Metadata, so every",
          "sensor can be matched to its Metadata row.")
      )
      # One record for each Metadata row with one of those identifiers, with the
      # text shown for that row.
      ms_rows <- which(rdi_vals %in% unresolved)
      add_rows("CROSSREF_RDI_MULTISENSOR_UNRESOLVED", "CRITICAL", meta_name,
               rdi_col, ms_rows,
               paste("This Raw_data_identifier is used for several measurements on one logger,",
                     "but the columns of the time series sheet do not match the Sensor_code",
                     "values. We cannot tell which measurement is which."),
               verify = "rdi", check = rdi_vals[ms_rows])
    }
  }

  # ---- 6. Duplicate key check ----------------------------------------------
  # The natural unique key is Raw_data_identifier + Sensor_code.
  # If Sensor_code is absent, Raw_data_identifier alone should be unique.
  # Reuses the column found above. find_sensor_col() has no side effects and
  # `meta` is unchanged, so a second lookup would give the same result.
  sensor_col <- scode_col

  # The parts of the key are trimmed, because a space at the start or end is
  # never part of an identifier: "R1" and "R1 " are the same sensor and must
  # count as duplicates. Without the trim, they would give different keys and
  # escape the CRITICAL duplicate_key finding, so a genuinely duplicated sensor
  # row would go unreported.
  if (!is.na(sensor_col)) {
    combo <- paste(trimws(as.character(meta[[rdi_col]])),
                   trimws(as.character(meta[[sensor_col]])), sep = "|")
  } else {
    combo <- trimws(as.character(meta[[rdi_col]]))
  }

  # Exclude NAs from dup check
  combo_nona <- combo[!is.na(meta[[rdi_col]])]
  dupes <- combo_nona[duplicated(combo_nona)]
  dup_key <- NULL
  dup_cases <- list()
  # The Metadata rows that share a key with another row, so that the Your file
  # tab and the review workbook can mark them (.crossref_locate_dup_rows). The
  # result also keeps the identifier of each of these rows (dup_row_ids) and the
  # number of Metadata rows (dup_meta_rows), so that the locator can check that
  # the submitted sheet has the same rows.
  dup_rows <- if (length(dupes) > 0)
    which(!is.na(meta[[rdi_col]]) & combo %in% unique(dupes)) else integer(0)

  if (length(dupes) > 0) {
    # The cases: each repeated identifier with its rows and likely reason,
    # grouped by kind. There is one line of advice per kind found. `frozen`
    # holds what the clean step found, so the text agrees with the Review
    # question. `cases`, when given, were already worked out in step 4e
    # (phases.R). If they cannot be worked out, the finding lists the
    # identifiers alone and uses the glossary's general advice.
    dup_used <- tryCatch(if (!is.null(cases)) cases else .campaign_cases(sheets, frozen),
                         error = function(e) NULL)
    dup_key <- tryCatch(.dup_key_finding(dup_used), error = function(e) NULL)
    if (is.null(dup_key) || is.na(dup_key$description)) {
      dup_key <- .dup_key_plain(trimws(as.character(meta[[rdi_col]]))[!is.na(meta[[rdi_col]])][duplicated(combo_nona)])
      dup_used <- NULL
    }
    # What the Your file tab needs to describe each of these rows
    # (.yfl_dup_case). For each case, that is its rows, the group the finding
    # lists it under, the columns in which the rows differ, and the rows that
    # have no measurements in the file.
    dup_cases <- lapply(dup_used, function(cs) list(
      id = cs$id, code = cs$code, rows = as.integer(cs$rows), group = .dup_key_group(cs),
      differ = as.character(cs$differ %||% character(0)),
      empty = as.integer(cs$rows[as.integer(cs$empty %||% integer(0))])))
    flags[[length(flags) + 1]] <- make_flag(
      "CRITICAL", "duplicate_key", "Metadata", dup_key$description, dup_key$advice)
  }

  # ---- 6-bis. META_ID uniqueness -------------------------------------------
  # The submission template asks for "a unique number for each row" in META_ID.
  # The schema checks (REQUIRED, LEVELS) do not enforce this, as they only check
  # that a value is present and of the right type. The duplicate check on
  # Raw_data_identifier plus Sensor_code above does not catch it either: rows
  # with different Raw_data_identifiers pass that check even when they share a
  # META_ID (e.g., 4 Metadata rows with META_ID 1 and 4 different identifiers).
  meta_id_col <- grep("^META_ID$", names(meta), ignore.case = TRUE,
                       value = TRUE)[1]
  if (!is.na(meta_id_col)) {
    mid <- trimws(as.character(meta[[meta_id_col]]))
    # NA + empty-string rows are already covered by the schema's REQUIRED
    # check on META_ID; don't double-flag.
    mid_present <- mid[!is.na(mid) & nzchar(mid)]
    # Numeric identifiers are normalised so that "1", "1.0" and "1.00" count as
    # the same key. The join that links People to Metadata by META_ID (in
    # clean_values.R) works on integers and treats them as one, so such a pair
    # is a real collision that a text comparison would miss. Identifiers that
    # are not numbers are compared as trimmed text.
    mid_num <- suppressWarnings(as.numeric(mid_present))
    mid_key <- ifelse(is.na(mid_num), mid_present, as.character(mid_num))
    dup_keys <- unique(mid_key[duplicated(mid_key)])
    if (length(dup_keys) > 0) {
      # Show the original spellings involved in each collision (e.g. "1, 1.0").
      uniq_mid_dupes <- unique(mid_present[mid_key %in% dup_keys])
      show_mid <- if (length(uniq_mid_dupes) > 5) {
        paste(c(head(uniq_mid_dupes, 5),
                sprintf("... (%d more)", length(uniq_mid_dupes) - 5)),
              collapse = ", ")
      } else {
        paste(uniq_mid_dupes, collapse = ", ")
      }
      flags[[length(flags) + 1]] <- make_flag(
        "CRITICAL", "duplicate_meta_id", "META_ID",
        sprintf("%d META_ID value(s) appear on more than one Metadata row: %s. META_ID is the primary key of the Metadata sheet and must be unique per row.",
                length(dup_keys), show_mid),
        paste("Re-number the duplicate rows so every Metadata row has a",
              "distinct META_ID. The submission template's instruction",
              "for this column is 'Add a unique number for each row'.")
      )
      # One record for each Metadata row with a repeated META_ID, with the text
      # shown for that row.
      mid_all <- trimws(as.character(meta[[meta_id_col]]))
      mid_num_all <- suppressWarnings(as.numeric(mid_all))
      mid_key_all <- ifelse(is.na(mid_num_all), mid_all, as.character(mid_num_all))
      add_rows("CROSSREF_DUPLICATE_META_ID", "CRITICAL", meta_name, meta_id_col,
               which(!is.na(mid_all) & nzchar(mid_all) & mid_key_all %in% dup_keys),
               "This META_ID is also on another Metadata row, and each row needs its own.")
    }
  }

  # ---- 6-ter. PEOPLE email-for-contact -------------------------------------
  # People rows without an email are kept, but at least one row must have a
  # valid email address, so that the submitter can be reached for curator
  # follow-up. If neither EMAIL nor SECOND_EMAIL has a valid entry anywhere on
  # the People sheet, the finding is Major: it does not block the export and
  # appears in the PDF report.
  #
  # The pattern is .EMAIL_PATTERN from validate_schema.R, the same one
  # check_email() uses in the schema check, so the two cannot drift apart.
  if (has_people) {
    people_name <- sheet_names[grepl("^people$", sheet_names,
                                     ignore.case = TRUE)][1]
    people_df <- sheets[[people_name]]

    if (!is.null(people_df) && is.data.frame(people_df) &&
        nrow(people_df) > 0L &&
        exists(".EMAIL_PATTERN", mode = "character")) {

      # The column lookup ignores capitals. People headers can be mixed-case
      # (e.g., "Email", "Second_email"), and this check runs on data whose
      # column names have not been upper-cased yet. normalise_struct_colnames()
      # upper-cases them only when the assembler builds the structured tables,
      # after this check. Otherwise, every dataset with mixed-case People
      # headers would get a false no_contactable_email finding.
      .p_col <- function(pattern) {
        hits <- grep(pattern, names(people_df),
                      ignore.case = TRUE, value = TRUE)
        if (length(hits) == 0L) NA_character_ else hits[1L]
      }
      email_col <- .p_col("^email$")
      sec_col   <- .p_col("^second[_. ]email$")

      collect_valid <- function(col) {
        if (is.na(col)) return(character(0))
        vals <- as.character(people_df[[col]])
        vals <- vals[!is.na(vals) & nzchar(trimws(vals))]
        if (length(vals) == 0L) return(character(0))
        vals[grepl(.EMAIL_PATTERN, trimws(vals))]
      }

      valid_primary   <- collect_valid(email_col)
      valid_secondary <- collect_valid(sec_col)

      if (length(valid_primary) + length(valid_secondary) == 0L) {
        # Build a useful column descriptor for the flag.
        present <- c(email_col, sec_col)
        present <- present[!is.na(present)]
        col_desc <- if (length(present) == 0L) "EMAIL" else {
          paste(present, collapse = ", ")
        }
        flags[[length(flags) + 1]] <- make_flag(
          "MAJOR", "no_contactable_email", col_desc,
          sprintf(paste0(
            "No PEOPLE row has a parseable email address (checked %s). ",
            "The submitter cannot be contacted for follow-up."
          ), col_desc),
          "Add at least one PEOPLE row with a valid email address."
        )
      }
    }
  }

  # ---- 7. SURVEY_ID cross-reference ----------------------------------------
  # Only runs when Vegetation metadata exists and has at least one SURVEY_ID
  # filled in. Three checks:
  #   (a) Vegetation data SURVEY_IDs must exist in Vegetation metadata.
  #   (b) People SURVEY_IDs (if filled in) must exist in Vegetation metadata.
  #   (c) Vegetation metadata SURVEY_IDs must be unique (primary key).
  # The findings are Major and do not block the verdict.
  .get_sheet <- function(nm_pattern) {
    hit <- sheet_names[grepl(nm_pattern, sheet_names, ignore.case = TRUE)][1]
    if (is.na(hit)) NULL else sheets[[hit]]
  }
  # Expand human-friendly multi-ID notation into individual IDs:
  #   "1 - 3"      -> c("1", "2", "3")        (range with hyphen)
  #   "1-3"        -> c("1", "2", "3")        (no spaces)
  #   "1, 2, 3"    -> c("1", "2", "3")        (comma-separated list)
  #   "1; 2; 3"    -> c("1", "2", "3")        (semicolon-separated)
  # "1, 3-5" -> c("1", "3", "4", "5") (mixed) An en dash (U+2013, as a range pasted
  # out of Word has it) counts as the hyphen, for META_ID and SURVEY_ID alike: the
  # cleaner reads "1-3" with either as the clean reference it is
  # (.pmi_parse_clean_refs, [-\u2013]), and this check must read what the cleaner
  # passed the same way, or it raised the Critical CROSSREF_PEOPLE_META_ID_INVALID
  # and CROSSREF_PEOPLE_LINKAGE_INCOMPLETE for a reference the cleaner had called
  # clean. The minus sign (U+2212) is not accepted by the cleaner, so it is not
  # here either: the two readers keep the same set. Without expansion, a
  # PEOPLE.SURVEY_ID of "1 - 3" fires CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META even
  # when vegetation_metadata has separate rows for 1, 2, 3, because the literal "1
  # - 3" string is compared against the set c("1","2","3") and finds no match.
  # Range expansion is gated on purely-integer endpoints + a max span of 10000 to
  # avoid accidentally expanding e.g. "ABC-001" (single id with a hyphen in it) or
  # pathological "1-999999". Non-numeric ids without separators pass through
  # unchanged.
  .expand_survey_ids <- function(x) {
    if (length(x) == 0L) return(character(0))
    # Split on commas and semicolons (not hyphens - those are
    # range markers handled below).
    parts <- unlist(strsplit(x, "\\s*[,;]\\s*", perl = TRUE),
                     use.names = FALSE)
    parts <- trimws(parts)
    parts <- parts[nzchar(parts)]
    out <- character(0)
    for (p in parts) {
      m <- regmatches(p, regexec("^(\\d+)\\s*[-\u2013]\\s*(\\d+)$", p))[[1L]]
      if (length(m) == 3L) {
        lo <- suppressWarnings(as.integer(m[2L]))
        hi <- suppressWarnings(as.integer(m[3L]))
        if (!is.na(lo) && !is.na(hi) && hi >= lo &&
            (hi - lo) < 10000L) {
          out <- c(out, as.character(seq.int(lo, hi)))
          next
        }
      }
      out <- c(out, p)
    }
    out
  }

  .survey_vals <- function(df) {
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(character(0))
    col <- grep("^survey[_. ]id$", names(df), ignore.case = TRUE, value = TRUE)[1]
    if (is.na(col)) return(character(0))
    v <- trimws(as.character(df[[col]]))
    v <- v[!is.na(v) & nzchar(v)]
    .expand_survey_ids(v)
  }
  .sample_ids <- function(x, n = 5L) {
    u <- unique(x)
    if (length(u) > n)
      paste(c(head(u, n), sprintf("... (%d more)", length(u) - n)), collapse = ", ")
    else paste(u, collapse = ", ")
  }

  veg_meta_df <- .get_sheet("^vegetation[_. ]metadata$")
  if (!is.null(veg_meta_df) && nrow(veg_meta_df) > 0L) {
    meta_sids <- .survey_vals(veg_meta_df)

    if (length(meta_sids) > 0L) {

      # (c) Uniqueness in Vegetation metadata - primary-key violation
      dupes <- meta_sids[duplicated(meta_sids)]
      if (length(dupes) > 0L) {
        flags[[length(flags) + 1]] <- make_flag(
          "MAJOR", "duplicate_survey_id", "Vegetation metadata",
          sprintf("%d SURVEY_ID value(s) appear on more than one Vegetation metadata row: %s. SURVEY_ID is the primary key linking to People / Vegetation data.",
                  length(unique(dupes)), .sample_ids(dupes)),
          "Re-number duplicate SURVEY_ID rows so each survey has a unique identifier."
        )
      }

      meta_sids_unique <- unique(meta_sids)

      # (a) Vegetation data -> Vegetation metadata
      veg_data_df <- .get_sheet("^vegetation[_. ]data$")
      vd_sids <- .survey_vals(veg_data_df)
      vd_unknown <- setdiff(vd_sids, meta_sids_unique)
      if (length(vd_unknown) > 0L) {
        flags[[length(flags) + 1]] <- make_flag(
          "MAJOR", "survey_id_data_not_in_meta", "Vegetation data",
          sprintf("%d SURVEY_ID value(s) in Vegetation data are not listed in Vegetation metadata: %s. Each vegetation-data row must reference a survey defined in Vegetation metadata.",
                  length(unique(vd_unknown)), .sample_ids(vd_unknown)),
          "Either add the missing SURVEY_IDs to Vegetation metadata, or fix the Vegetation data rows to use an existing SURVEY_ID."
        )
      }

      # (b) People -> Vegetation metadata (only if People carries SURVEY_ID)
      people_df <- .get_sheet("^people$")
      p_sids <- .survey_vals(people_df)
      p_unknown <- setdiff(p_sids, meta_sids_unique)
      if (length(p_unknown) > 0L) {
        flags[[length(flags) + 1]] <- make_flag(
          "MAJOR", "survey_id_people_not_in_meta", "People",
          sprintf("%d SURVEY_ID value(s) in People are not listed in Vegetation metadata: %s. People rows tagged with a SURVEY_ID should reference a survey defined in Vegetation metadata.",
                  length(unique(p_unknown)), .sample_ids(p_unknown)),
          "Either add the missing SURVEY_IDs to Vegetation metadata, or correct the People rows."
        )
        # One record for each People row that names one of them, with the text
        # shown for that row.
        p_name <- sheet_names[grepl("^people$", sheet_names, ignore.case = TRUE)][1]
        p_col <- grep("^survey[_. ]id$", names(people_df), ignore.case = TRUE, value = TRUE)[1]
        p_hit <- vapply(as.character(people_df[[p_col]]), function(v) {
          v <- trimws(v)
          !is.na(v) && nzchar(v) && any(.expand_survey_ids(v) %in% p_unknown)
        }, logical(1), USE.NAMES = FALSE)
        add_rows("CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META", "MAJOR", p_name, p_col, which(p_hit),
                 "This SURVEY_ID is not listed in the Vegetation metadata sheet.")
      }
    }
  }

  # ---- 8. META_ID owner-linkage coverage + validity ------------------------
  # Every METADATA row must be owned by at least one PEOPLE row, and every
  # PEOPLE.META_ID value must reference a real metadata row number. phase_clean
  # (canonicalise_meta_id + owner-linkage recovery) fixes the safe cases
  # upstream, so anything reaching here genuinely could not be completed.
  # Skipped when META_ID is not an integer key or is duplicated (the
  # duplicate_meta_id CRITICAL is then the blocker).
  people_sheet <- .get_sheet("^people$")
  meta_mid_idx <- if (!is.null(meta))
    grep("^meta[_. ]?id$", names(meta), ignore.case = TRUE)[1] else NA_integer_
  if (!is.null(meta) && !is.na(meta_mid_idx) &&
      !is.null(people_sheet) && nrow(people_sheet) > 0L) {
    mid_ints <- suppressWarnings(as.integer(trimws(as.character(meta[[meta_mid_idx]]))))
    mid_ints <- mid_ints[!is.na(mid_ints)]
    p_mid_idx <- grep("^meta[_. ]?id$", names(people_sheet), ignore.case = TRUE)[1]
    if (length(mid_ints) > 0L && !anyDuplicated(mid_ints) && !is.na(p_mid_idx)) {
      max_row  <- max(mid_ints)
      meta_set <- sort(unique(mid_ints))
      p_vals <- trimws(as.character(people_sheet[[p_mid_idx]]))
      p_vals <- p_vals[!is.na(p_vals) & nzchar(p_vals)]
      referenced <- integer(0); invalid <- character(0)
      for (v in p_vals) {
        toks <- .expand_survey_ids(v)
        ints <- suppressWarnings(as.integer(toks))
        good <- !is.na(ints) & ints >= 1L & ints <= max_row
        referenced <- c(referenced, ints[good])
        invalid    <- c(invalid, toks[!good])
      }
      if (length(invalid) > 0L) {
        flags[[length(flags) + 1]] <- make_flag(
          "CRITICAL", "people_meta_id_invalid", "META_ID",
          sprintf(paste0("%d PEOPLE meta_id value(s) are not valid references to a Metadata ",
                         "row (rows are numbered 1-%d): %s. The People meta_id should list the ",
                         "row numbers from the Metadata sheet, not dates, logger identifiers or ",
                         "other text."),
                  length(unique(invalid)), max_row, .sample_ids(unique(invalid))),
          sprintf(paste0("Set each person's meta_id to the Metadata row numbers they own. Use ",
                         "'1-%d' when a person is associated with all of the data."), max_row))
        # One record for each People row whose meta_id has such a value, with
        # the text shown for that row.
        p_all <- trimws(as.character(people_sheet[[p_mid_idx]]))
        p_bad <- vapply(p_all, function(v) {
          if (is.na(v) || !nzchar(v)) return(FALSE)
          ints <- suppressWarnings(as.integer(.expand_survey_ids(v)))
          any(is.na(ints) | ints < 1L | ints > max_row)
        }, logical(1), USE.NAMES = FALSE)
        p_nm <- sheet_names[grepl("^people$", sheet_names, ignore.case = TRUE)][1]
        add_rows("CROSSREF_PEOPLE_META_ID_INVALID", "CRITICAL", p_nm, names(people_sheet)[p_mid_idx],
                 which(p_bad),
                 sprintf("This meta_id is not a Metadata row number. The rows are numbered 1 to %s.",
                         format(max_row, big.mark = ",", scientific = FALSE, trim = TRUE)))
      }
      uncovered <- setdiff(meta_set, referenced)
      if (length(uncovered) > 0L) {
        flags[[length(flags) + 1]] <- make_flag(
          "CRITICAL", "people_linkage_incomplete", "META_ID",
          sprintf(paste0("%d Metadata row(s) are owned by no one (their meta_id is not referenced ",
                         "by any People row): %s. Every timeseries needs a data owner."),
                  length(uncovered), .id_ranges(uncovered)),
          sprintf(paste0("Extend the People meta_id references so every Metadata row (1-%d) is ",
                         "covered by at least one person."), max_row))
        # One record for each Metadata row that nobody owns, with the text shown
        # for that row.
        add_rows("CROSSREF_PEOPLE_LINKAGE_INCOMPLETE", "CRITICAL", meta_name,
                 names(meta)[meta_mid_idx],
                 which(suppressWarnings(as.integer(trimws(as.character(meta[[meta_mid_idx]])))) %in%
                         uncovered),
                 "No row of the People sheet lists this row's meta_id, so no one owns it.")
      }
    }
  }

  # ---- Assemble -------------------------------------------------------------
  if (length(flags) == 0) {
    flag_df <- data.frame(severity = character(), flag = character(),
                          column = character(), description = character(),
                          suggestion = character(), stringsAsFactors = FALSE)
  } else {
    flag_df <- do.call(rbind, flags)
    rownames(flag_df) <- NULL
  }

  list(
    flags     = flag_df,
    meta_ids  = meta_ids,
    ts_ids    = ts_ids,
    ts_sheets = ts_sheets,
    unmatched = unmatched,
    # Every repeated identifier, one line each, for the app's list under
    # CROSSREF_DUPLICATE_KEY (.dup_key_context_for): the description shows ten.
    dup_key   = if (!is.null(dup_key)) dup_key$lines else character(0),
    # The identifier each of those lines is about (same order), the rows that
    # share a key, those rows' identifiers, and the number of rows of the sheet.
    dup_key_ids   = if (!is.null(dup_key)) as.character(dup_key$ids %||% character(0)) else character(0),
    dup_rows      = dup_rows,
    dup_cases     = dup_cases,
    row_findings  = row_findings,
    dup_row_ids   = if (length(dup_rows)) trimws(as.character(meta[[rdi_col]]))[dup_rows] else character(0),
    dup_meta_rows = if (length(dup_rows)) nrow(meta) else 0L
  )
}


# =============================================================================
# BATCH CROSS-REFERENCE
# =============================================================================

#' Run cross-reference checks across all datasets in a normalised_data object.
#'
#' @param norm    A normalised_data object, or a raw nested list.
#' @param verbose Logical; print progress (default TRUE).
#' @return A named list keyed by identifier with validate_crossref() results.
#'   Has attribute "summary" - a data.frame overview.
#' @noRd
validate_crossref_batch <- function(norm, verbose = TRUE, frozen = NULL, cases = NULL) {

  data_list <- extract_data_list(norm)

  results <- list()
  summary_rows <- list()

  for (id in names(data_list)) {
    sheets <- data_list[[id]]

    if (verbose) message(sprintf("  [crossref] %-40s", id), appendLF = FALSE)

    res <- tryCatch(
      validate_crossref(sheets, id = id, frozen = frozen[[id]], cases = cases[[id]]),
      error = function(e) {
        .note_check_error("validate_crossref", id, e)
        warning(sprintf("validate_crossref [%s]: %s", id, e$message))
        list(
          flags = data.frame(severity = "CRITICAL", flag = "crossref_error",
                             column = NA_character_,
                             description = paste("Cross-reference check error:", e$message),
                             suggestion = "Check dataset structure",
                             stringsAsFactors = FALSE),
          meta_ids = character(0), ts_ids = character(0),
          ts_sheets = character(0)
        )
      }
    )
    # Build `$per_row` in the common shape with .flag_rows_to_per_row(), so that
    # per_row_issues.R can read the cross-reference findings with the generic
    # .per_row_from_result(). For codes that are about a whole sheet
    # (.CROSSREF_SHEET_SCOPED, e.g., missing_sheet), the `column` field of the
    # finding holds sheet names, so .flag_rows_to_per_row() moves it to the
    # sheet field and leaves the column empty.
    res$per_row <- .flag_rows_to_per_row(
      id = id, flags = res$flags, default_sheet = "Metadata",
      sheet_scoped_codes = .CROSSREF_SHEET_SCOPED
    )
    results[[id]] <- res

    n_flags <- nrow(res$flags)
    if (verbose) {
      if (n_flags == 0) {
        message(sprintf(" OK (%d meta IDs, %d ts sheets)",
                        length(res$meta_ids), length(res$ts_sheets)))
      } else {
        sev_tbl <- table(res$flags$severity)
        sev_str <- paste(names(sev_tbl), sev_tbl, sep = ":", collapse = " ")
        message(" ", n_flags, " flag(s) [", sev_str, "]")
      }
    }

    summary_rows[[length(summary_rows) + 1]] <- data.frame(
      identifier   = id,
      has_metadata = length(res$meta_ids) > 0,
      n_meta_ids   = length(res$meta_ids),
      n_ts_ids     = length(res$ts_ids),
      n_ts_sheets  = length(res$ts_sheets),
      n_flags      = n_flags,
      stringsAsFactors = FALSE
    )
  }

  summary_df <- if (length(summary_rows) > 0) {
    do.call(rbind, summary_rows)
  } else {
    data.frame(identifier = character(), has_metadata = logical(),
               n_meta_ids = integer(), n_ts_ids = integer(),
               n_ts_sheets = integer(), n_flags = integer(),
               stringsAsFactors = FALSE)
  }
  rownames(summary_df) <- NULL

  attr(results, "summary") <- summary_df
  results
}
