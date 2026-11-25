# =============================================================================
# validate_schema.R
# Schema-driven value validation from columns.xlsx
#
# Uses make_flag() (defined in flags.R, same package namespace).
#
# Workflow:
#   schema <- .apply_schema_overrides(parse_schema("columns.xlsx"))
#   flags  <- validate_schema(df, "Metadata", schema)
#   # or batch:
#   results <- validate_schema_batch(norm, schema)
#
# Validation types handled:
#   RANGE      - numeric min/max bounds
#   LEVELS     - enumerated allowed values
#   BINOMIAL   - YES/NO only
#   NUMERIC    - must be coercible to numeric (also catches NUMERICAL typo)
#   YEAR       - integer in [min, current_year]
#   EMAIL      - basic email regex
#   ORCID      - ORCID pattern (0000-0000-0000-000X)
#   DOI        - DOI pattern (10.XXXX/...)
#   NO_CONTROL - skipped
# =============================================================================


# =============================================================================
# COLUMN NAME NORMALISATION
# =============================================================================

#' Normalise a column name for fuzzy matching between Columns_definition
#' (uses underscores: COVER_E3_TREE_LAYER) and actual sheet headers
#' (may use spaces/colons: "COVER E3: TREE LAYER ").
#'
#' Strategy: uppercase, trim, replace non-alphanumeric with "_",
#' collapse runs of underscores, strip trailing underscores.
#'
#' @param x  Character vector of column names.
#' @return   Normalised character vector.
#' @noRd
normalise_colname <- function(x) {
  x <- toupper(trimws(x))
  x <- gsub("[^A-Z0-9]+", "_", x)    # non-alphanum -> underscore
  x <- gsub("_+", "_", x)            # collapse runs
  x <- gsub("^_|_$", "", x)          # strip leading/trailing
  x
}


# =============================================================================
# SHARED REGEX + FORMATTER CONSTANTS
# =============================================================================
# The patterns below are used in two places. The `check_*` functions use them to
# build the readable summary, and the `bad_mask` switch inside validate_schema
# uses them to find the offending rows for the PDF report. Keeping each pattern
# in one place prevents the two from drifting apart.

# A deliberately loose structural email check: some text, an @, a domain and a
# final part after the last dot, with no spaces anywhere. It is not full RFC
# validation, which is not practical with a regular expression. It catches typos
# and garbage, and accepts internationalised addresses (e.g., an accented
# character before the @, or a non-ASCII domain). This is because the negated
# classes match any character that is not a space or @. It needs no perl-style
# regular expression (such as \p{L}), so every grepl() call that uses it behaves
# the same.
.EMAIL_PATTERN  <- "^[^[:space:]@]+@[^[:space:]@]+\\.[^[:space:]@.]+$"
.ORCID_PATTERN  <- "^\\d{4}-\\d{4}-\\d{4}-\\d{3}[0-9X]$"
.DOI_PATTERN    <- "^10\\.\\d{4,}/.+"
.ORCID_URL_RX   <- "^https?://orcid\\.org/"
.DOI_URL_RX     <- "^https?://doi\\.org/"

# SCHEMA_HEADERLESS_SHEET is raised when fewer than this fraction of a sheet's
# data columns match a column of the schema sheet it is checked against.
# .resolve_sheet_role() uses the same fraction to decide whether a sheet's name
# fits its columns. The text of the finding takes the number from this constant,
# so it is defined in one place.
.SCHEMA_HEADER_MATCH_THRESHOLD <- 0.20

# =============================================================================
# SHEET-ROLE MISMATCH DETECTION
# =============================================================================
# A submitter can put a sheet's content under the wrong name, e.g., Vegetation
# metadata columns in a sheet called "Vegetation data", the two vegetation
# sheets swapped, or a copy of the Metadata pasted into another sheet. The
# schema sheets barely overlap: only about 10 of the 99 columns appear on more
# than one sheet. Each also has strong signature columns, so a sheet's role can
# be identified reliably from its columns. The score uses only the
# discriminating columns, that is, those that appear on one schema sheet only,
# because shared columns such as SITE_ID and COMMENTS carry no signal. Each
# mismatch is then classified as mislabel, swap, duplicate or uncertain.

# Roles identified here by their schema columns. TIMESERIES is detected structurally
# (is_timeseries_sheet), not by column vocabulary, so it is not in this set.
.SHEET_ROLE_ROLES    <- c("METADATA", "PEOPLE", "VEGETATION_METADATA",
                          "VEGETATION_DATA", "SPECIES_DETAILS")
.SHEET_ROLE_REQUIRED <- c("METADATA", "PEOPLE")
.SHEET_ROLE_MIN_FIT  <- 0.30   # a confident role match needs this on discriminating cols
                               # (The ratio is the share of the sheet's columns
                               # that belong only to that role. Columns the
                               # schema does not know, such as a submitter's own
                               # extra columns, also count in it and lower it,
                               # so the bar is kept modest: e.g., a sheet with
                               # extra columns of its own came out at 33%.)

#' @noRd
.sheet_role_flag_code <- function(case) switch(case,
  mislabel  = "SHEET_ROLE_MISLABELLED", swap = "SHEET_ROLE_SWAPPED",
  duplicate = "SHEET_CONTENT_DUPLICATE", uncertain = "SHEET_ROLE_UNCERTAIN",
  "SHEET_ROLE_MISMATCH")

#' @noRd
.sheet_role_suggestion <- function(case) switch(case,
  mislabel  = paste("Confirm the sheet's type on the Review tab, or rename it in",
                    "your file and upload it again."),
  swap      = paste("Confirm the switch on the Review tab, or swap the two sheets",
                    "in your file and upload it again."),
  duplicate = paste("Remove the duplicated sheet, or add the data that is missing,",
                    "then upload your file again."),
  uncertain = "Check the sheet's name and columns against the submission template.",
  "Check the sheet against the submission template.")

#' @noRd
.sheet_role_pretty <- function(r) {
  m <- c(METADATA = "Metadata", PEOPLE = "People",
         VEGETATION_METADATA = "Vegetation metadata",
         VEGETATION_DATA = "Vegetation data", SPECIES_DETAILS = "Species details")
  if (r %in% names(m)) unname(m[[r]]) else r
}

#' A plain-language, one-line description of what a sheet type holds. The app
#' uses it to explain the difference between the two sheet types when it asks
#' the submitter to confirm which type a sheet is. The wording is based on the
#' template's columns for that sheet type.
#' @noRd
.sheet_role_describe <- function(r) {
  m <- c(
    METADATA = paste("One row per site or logger: where it is (country,",
                     "coordinates, elevation, habitat) and how it was set up."),
    PEOPLE = "The people to credit for the data, with their names, emails, and roles.",
    VEGETATION_METADATA = paste("How and where a vegetation survey was done: survey",
                     "date, plot size, method, and plot-level totals such as total",
                     "cover or species richness."),
    VEGETATION_DATA = paste("One row per plant species recorded at a site, with its",
                     "cover, biomass, presence, or density."),
    SPECIES_DETAILS = paste("Extra detail about the species recorded, such as a",
                     "measured trait and its value."))
  if (r %in% names(m)) unname(m[[r]]) else ""
}

#' Column inventories of each schema role: `inv` holds all its columns and
#' `disc` its discriminating columns, which are those not shared with another
#' role (`shared`). Built from the raw Columns_definition frame (its Sheet and
#' Column columns), not from parse_schema()'s $all_cols.
#' @noRd
.sheet_role_maps <- function(columns_def) {
  inv <- lapply(.SHEET_ROLE_ROLES, function(r) unique(normalise_colname(
    columns_def$Column[toupper(trimws(columns_def$Sheet)) == r &
                         !is.na(columns_def$Column)])))
  names(inv) <- .SHEET_ROLE_ROLES
  inv <- inv[lengths(inv) > 0]
  tab <- table(unlist(inv, use.names = FALSE))
  shared <- names(tab[tab >= 2])
  list(roles = names(inv), shared = shared, inv = inv,
       disc = lapply(inv, function(c) setdiff(c, shared)))
}

#' The columns of a submitted sheet, as the submitter spelled them, that appear
#' in the schema for `role` only (its discriminating columns). The app shows
#' them as chips. `m` is the result of .sheet_role_maps().
#' @noRd
.sheet_role_only_in <- function(raw_cols, role, m) {
  if (is.null(role) || is.na(role) || !length(raw_cols)) return(character(0))
  raw_cols[normalise_colname(raw_cols) %in% m$disc[[role]]]
}

#' The evidence for one detection: the discriminating columns of the detected
#' role (shown as chips), a count for each schema role, and the totals. The app
#' uses it to draw the chips, the contrast line and the "and N more", without
#' recomputing anything.
#' @noRd
.sheet_role_evidence <- function(raw_cols, detected, m) {
  # The discriminating columns of this sheet, grouped by the role they point to.
  # The app uses `by_role` to list an uncertain sheet's columns under the sheet
  # type they point to (e.g., LATITUDE and LONGITUDE under Metadata). `counts`
  # is the number of columns in each group.
  by_role <- lapply(m$roles, function(r) .sheet_role_only_in(raw_cols, r, m))
  names(by_role) <- m$roles
  counts <- vapply(by_role, length, integer(1))
  chips <- if (!is.null(detected) && !is.na(detected))
    by_role[[detected]] %||% character(0) else character(0)
  list(chips = chips, counts = counts, n_total = length(raw_cols), by_role = by_role)
}

#' A small sample of a sheet's own contents, so the submitter can recognise the
#' sheet when asked to confirm its type. The columns come in this order: first
#' the discriminating columns (the chips), then the other columns of the
#' detected role (`role_cols`, normalised), then everything else. The second
#' group brings in columns such as SPECIES_NAME, which several roles share and
#' which are therefore not chips, but which make a Vegetation data sheet
#' obviously species-level. Only the first 5 rows and 8 columns are used, and
#' each cell is turned into text and cut to 32 characters. Returns NULL for an
#' empty sheet.
#' @noRd
.sheet_role_excerpt <- function(df, chips, role_cols = character(0),
                                max_rows = 5L, max_cols = 8L) {
  if (!is.data.frame(df) || !nrow(df) || !ncol(df)) return(NULL)
  role_present <- if (length(role_cols))
    names(df)[normalise_colname(names(df)) %in% role_cols] else character(0)
  cols <- utils::head(unique(c(intersect(chips, names(df)),
                               role_present,
                               setdiff(names(df), chips))), max_cols)
  sub <- df[seq_len(min(max_rows, nrow(df))), cols, drop = FALSE]
  as.data.frame(lapply(sub, function(x) {
    v <- trimws(as.character(x)); v[is.na(v)] <- ""
    ifelse(nchar(v) > 32, paste0(substr(v, 1, 31), "…"), v)
  }), stringsAsFactors = FALSE, check.names = FALSE)
}

#' The offending values behind each SCHEMA_LEVELS_VIOLATION for one dataset,
#' recomputed from the normalised data and schema the run used, because the
#' machine-readable _FLAGS manifest records only that a column was invalid, not
#' which values were. Returns a data.frame with one row per column that has
#' values outside the allowed list, or NULL when there are none. Its columns are
#' sheet and column (both canonical names) and submitted (the values as the
#' submitter wrote them, joined). The app looks the rows up by sheet and column
#' to show "You submitted: ..." beside the allowed list. The comparison is the
#' same as in check_levels, which uses normalise_val() and setdiff, so it agrees
#' with the finding, but the values are kept as the submitter spelled them, for
#' display.
#' @noRd
.levels_offenders_for <- function(state, id) {
  schema <- state$schema
  if (is.null(schema) || is.null(schema$rules)) return(NULL)
  dl <- tryCatch(extract_data_list(state$norm), error = function(e) NULL)
  if (is.null(dl) || is.null(dl[[id]])) return(NULL)
  sheets <- dl[[id]]
  if (!length(sheets)) return(NULL)
  canon <- stats::setNames(sheets,
                           vapply(names(sheets), .canonical_sheet_name, character(1)))
  rows <- list()
  for (sheet_canon in names(schema$rules)) {
    df <- canon[[sheet_canon]]
    if (is.null(df) || !is.data.frame(df) || !nrow(df) || !ncol(df)) next
    rules <- schema$rules[[sheet_canon]]
    raw_by_norm <- stats::setNames(names(df), normalise_colname(names(df)))
    for (col_norm in names(rules)) {
      rule <- rules[[col_norm]]
      if (is.null(rule$values) || !length(rule$values)) next
      # These columns are handed to another check (.SCHEMA_RULE_OVERRIDES),
      # which raises no SCHEMA_LEVELS_VIOLATION for them, so there is nothing
      # for these values to sit beside.
      if (!is.null(rule$checked_by)) next
      if (!(col_norm %in% names(raw_by_norm))) next
      raw_col <- raw_by_norm[[col_norm]]
      if (is.null(raw_col) || is.na(raw_col)) next
      vals <- df[[raw_col]]
      keep <- !is.na(vals) & nzchar(trimws(as.character(vals)))
      rawu <- unique(as.character(vals[keep]))
      if (!length(rawu)) next
      bad <- rawu[!(normalise_val(rawu) %in% normalise_val(rule$values))]
      if (length(bad))
        rows[[length(rows) + 1L]] <- data.frame(
          sheet = sheet_canon, column = col_norm,
          submitted = paste(bad, collapse = ", "), stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(NULL)
  do.call(rbind, rows)
}

#' Detect submitted sheets whose columns match a different schema role than
#' their name suggests. Returns a list of detections, each a list with: sheet,
#' named, detected, fit, case ("mislabel" | "swap" | "duplicate" | "uncertain"),
#' severity and message. It only detects and never changes the data.
#' `columns_def` is the raw Columns_definition frame, as the assembler uses it.
#' `confirmed` is an optional named map (sheet -> role) of corrections the
#' submitter has already confirmed. Those sheets are treated as resolved and not
#' flagged again.
#' @noRd
detect_sheet_role_mismatches <- function(sheets, columns_def, confirmed = NULL) {
  if (is.null(sheets) || !length(sheets) || is.null(columns_def) ||
      is.null(columns_def$Sheet)) return(list())
  if (length(confirmed))
    sheets <- sheets[setdiff(names(sheets), names(confirmed))]
  if (!length(sheets)) return(list())
  m <- .sheet_role_maps(columns_def); roles <- m$roles
  if (!length(roles)) return(list())
  fitrow <- function(cols) {
    dc <- setdiff(unique(normalise_colname(cols)), m$shared)
    if (!length(dc)) return(stats::setNames(rep(NA_real_, length(roles)), roles))
    vapply(m$disc, function(iv) length(intersect(dc, iv)) / length(dc), numeric(1))
  }
  present <- normalise_colname(names(sheets))
  S <- list()
  for (sn in names(sheets)) {
    nr <- normalise_colname(sn)
    if (!(nr %in% roles) || !is.data.frame(sheets[[sn]])) next
    fr <- fitrow(names(sheets[[sn]]))
    best <- if (all(is.na(fr))) NA_character_ else names(which.max(replace(fr, is.na(fr), -1)))
    S[[sn]] <- list(sheet = sn, named = nr, fits = fr, best = best,
                    raw = names(sheets[[sn]]),
                    best_fit = if (all(is.na(fr))) NA_real_ else max(fr, na.rm = TRUE),
                    named_fit = fr[[nr]])
  }
  confident <- function(s) !is.na(s$best) && s$best != s$named &&
    isTRUE(s$best_fit >= .SHEET_ROLE_MIN_FIT) &&
    (is.na(s$named_fit) || s$named_fit < 0.20) &&
    all(s$fits[setdiff(roles, s$best)] < 0.15, na.rm = TRUE)
  # Roles that a sheet genuinely, correctly fills (best-fit == its own name).
  well <- unique(vapply(S, function(s)
    if (!is.na(s$best) && identical(s$best, s$named) && isTRUE(s$best_fit >= .SHEET_ROLE_MIN_FIT))
      s$named else NA_character_, character(1)))
  well <- well[!is.na(well)]

  out <- list()
  for (s in S) {
    if (confident(s)) {
      # Swap: another sheet is named after the role this sheet's columns match,
      # and its own columns match the role this sheet is named after.
      partner <- NULL
      for (t in S) if (identical(t$named, s$best) && confident(t) &&
                       identical(t$best, s$named)) partner <- t
      if (!is.null(partner)) {
        # Emit one detection per sheet; the message names both.
        case <- "swap"; sev <- "MAJOR"
        msg <- sprintf(paste("Your '%s' and '%s' sheets look swapped: '%s' holds %s",
                             "columns and '%s' holds %s columns. If that is right we can",
                             "package them the correct way round; otherwise swap them",
                             "in your file and upload it again."),
                       s$sheet, partner$sheet, s$sheet, .sheet_role_pretty(s$best),
                       partner$sheet, .sheet_role_pretty(partner$best))
      } else if (s$best %in% present) {
        case <- "duplicate"
        lost <- s$named %in% .SHEET_ROLE_REQUIRED && !(s$named %in% well)
        sev  <- if (lost) "CRITICAL" else "MAJOR"
        msg  <- if (lost)
          sprintf(paste("Your '%s' sheet holds %s data, and you already have a %s",
                        "sheet, so your %s information appears to be missing. Please",
                        "add your %s data and upload your file again."),
                  s$sheet, .sheet_role_pretty(s$best), .sheet_role_pretty(s$best),
                  .sheet_role_pretty(s$named), .sheet_role_pretty(s$named))
        else
          sprintf(paste("Your '%s' sheet's columns match the %s fields, and you already",
                        "have a %s sheet, so this looks like a duplicate. We keep the",
                        "original; please remove or fix this one if it was not intended."),
                  s$sheet, .sheet_role_pretty(s$best), .sheet_role_pretty(s$best))
      } else {
        case <- "mislabel"; sev <- "MAJOR"
        msg <- sprintf(paste("Your '%s' sheet's columns match the %s fields, not %s, so",
                             "it looks like %s. We can package it as %s; otherwise rename",
                             "it or move the data in your file and upload it again."),
                       s$sheet, .sheet_role_pretty(s$best), .sheet_role_pretty(s$named),
                       .sheet_role_pretty(s$best), .sheet_role_pretty(s$best))
      }
      ev <- .sheet_role_evidence(s$raw, s$best, m)
      out[[length(out) + 1L]] <- list(sheet = s$sheet, named = s$named,
        detected = s$best, fit = s$best_fit, case = case, severity = sev, message = msg,
        pretty_named = .sheet_role_pretty(s$named),
        pretty_detected = .sheet_role_pretty(s$best),
        evidence = ev,
        excerpt = .sheet_role_excerpt(sheets[[s$sheet]], ev$chips, m$inv[[s$best]]))
    } else if (!is.na(s$named_fit) && s$named_fit < 0.20 &&
               !is.na(s$best_fit) && s$best_fit >= 0.20) {
      ev <- .sheet_role_evidence(s$raw, NA_character_, m)
      out[[length(out) + 1L]] <- list(sheet = s$sheet, named = s$named,
        detected = NA_character_, fit = s$best_fit, case = "uncertain", severity = "MINOR",
        message = sprintf(paste("We could not confidently identify your '%s' sheet from",
                               "its columns (they are a mix). Please check its name and",
                               "columns against the submission template."), s$sheet),
        pretty_named = .sheet_role_pretty(s$named),
        pretty_detected = NA_character_,
        evidence = ev,
        excerpt = .sheet_role_excerpt(sheets[[s$sheet]], ev$chips))
    }
  }
  out
}

#' Decide which schema role the columns of a submitted sheet match, when the
#' role given by the sheet's name is a poor fit. The declared role is returned
#' unchanged unless its match rate is below the header-match threshold and
#' another schema sheet matches clearly better: at least the threshold, and at
#' least `margin` higher than the declared role. In that case the
#' better-matching role is returned. A sheet without a header row is not
#' re-labelled, because its first data row, read as column names, matches no
#' schema sheet, so no role reaches the threshold.
#' @param data_col_names  Raw data column names (names(df)).
#' @param declared        Normalised sheet role from the sheet name.
#' @param schema          parse_schema() object (uses $all_cols inventories).
#' @noRd
.resolve_sheet_role <- function(data_col_names, declared, schema,
                                margin = 0.15) {
  inv <- schema$all_cols
  if (is.null(inv) || !length(inv) || !length(data_col_names)) return(declared)
  dcn <- normalise_colname(data_col_names)
  dcn <- dcn[!duplicated(dcn)]
  rate <- function(sn) {
    cols <- inv[[sn]]
    if (is.null(cols) || !length(cols)) return(0)
    length(intersect(cols, dcn)) / length(dcn)
  }
  declared_rate <- if (declared %in% names(inv)) rate(declared) else 0
  # Only reconsider a poor-fitting declared role; a decent fit is left alone.
  if (declared_rate >= .SCHEMA_HEADER_MATCH_THRESHOLD) return(declared)
  rates <- vapply(names(inv), rate, numeric(1))
  best  <- names(inv)[which.max(rates)]
  if (!identical(best, declared) &&
      rates[[best]] >= .SCHEMA_HEADER_MATCH_THRESHOLD &&
      rates[[best]] >= declared_rate + margin) {
    return(best)
  }
  declared
}

#' Strip a leading `https?://orcid.org/` prefix from an ORCID string.
#' @noRd
.strip_orcid_url <- function(x) sub(.ORCID_URL_RX, "", x)

#' The check character of an ORCID, worked out from its first 15 digits (ISO 7064
#' Mod 11-2, the rule ORCID itself publishes): "0" to "9", or "X" for 10.
#' @param digits Character vector, each element 15 digits.
#' @return Character vector, one check character for each element.
#' @noRd
.orcid_check_char <- function(digits) {
  vapply(as.character(digits), function(s) {
    total <- 0
    for (d in as.integer(strsplit(s, "", fixed = TRUE)[[1L]])) total <- (total + d) * 2
    r <- (12 - total %% 11) %% 11
    if (r == 10) "X" else as.character(r)
  }, character(1), USE.NAMES = FALSE)
}

#' An ORCID written with spaces, dots or missing hyphens, put in the form
#' XXXX-XXXX-XXXX-XXXX (SCHEMA_ORCID_ADJUSTED). A value is rewritten only when
#' it does not already match .ORCID_PATTERN as the schema check reads it, which
#' is after trimws() and the removal of a URL prefix. First the spaces are
#' removed, including the no-break space and other Unicode spaces, together with
#' the dots and the hyphens (the ASCII hyphen-minus only). What is left must be
#' exactly 16 characters: 15 digits, then a digit or X (a lower-case x too) that
#' is the correct ORCID check character for the first 15. Anything else comes
#' back NA and keeps SCHEMA_ORCID_INVALID, e.g., a wrong check character, 15 or
#' 17 digits, letters, another kind of dash such as an en dash, or a URL prefix.
#' The written form has an upper-case X.
#' @param x Character vector of ORCID cells.
#' @return Character vector: the written form, or NA where the rule does not apply.
#' @noRd
.orcid_hyphenated <- function(x) {
  x <- as.character(x)
  out <- rep(NA_character_, length(x))
  todo <- which(!is.na(x) & !grepl(.ORCID_PATTERN, .strip_orcid_url(trimws(x))))
  if (!length(todo)) return(out)
  compact <- gsub("[\\s\\p{Z}.-]", "", enc2utf8(x[todo]), perl = TRUE)
  shaped <- grepl("^[0-9]{15}[0-9Xx]$", compact)
  compact <- compact[shaped]
  if (!length(compact)) return(out)
  valid <- .orcid_check_char(substr(compact, 1L, 15L)) == toupper(substr(compact, 16L, 16L))
  compact <- toupper(compact[valid])
  out[todo[shaped][valid]] <- paste(substr(compact, 1L, 4L), substr(compact, 5L, 8L),
                                    substr(compact, 9L, 12L), substr(compact, 13L, 16L),
                                    sep = "-")
  out
}

#' Strip a leading `https?://doi.org/` prefix from a DOI string.
#' @noRd
.strip_doi_url   <- function(x) sub(.DOI_URL_RX, "", x)

#' Remove all Unicode white space from both ends of a string. That is the
#' characters trimws() removes (space, tab, line breaks), plus the no-break
#' space (U+00A0), the other Unicode space separators (U+1680, U+2000 to U+200A,
#' U+2028, U+2029, U+202F, U+205F, U+3000) and the next-line character (U+0085),
#' which trimws() leaves in place. A DOI copied from a web page often starts
#' with a U+00A0. The cell looks right, but without this trim it would be
#' reported as an invalid DOI (SCHEMA_DOI_INVALID). It is used by the DOI check,
#' by normalise_val() and by dataset_doi.R. The email and ORCID checks still
#' call trimws() themselves.
#' @noRd
.trim_unicode_space <- function(x) {
  x <- as.character(x)
  gsub("^[\\s\\p{Z}\\x{0085}]+|[\\s\\p{Z}\\x{0085}]+$", "", enc2utf8(x), perl = TRUE)
}

#' A DOI cell as the DOI rule reads it: the white space at both ends removed
#' (.trim_unicode_space) and a leading `https?://doi.org/` stripped.
#' @noRd
.doi_for_check <- function(x) .strip_doi_url(.trim_unicode_space(x))


#' Format a sample of bad values as "a, b, c, ... (N more)".
#'
#' Used by check_levels, check_numeric, check_email, check_orcid, check_doi and
#' .check_habitat_pair() to show a bounded sample of the invalid values, so the
#' format is defined in one place.
#'
#' @param bad     Character vector of offending values.
#' @param n_show  Maximum number to show before truncating (default 5).
#' @return        A single string like "a, b, c, ... (7 more)".
#' @noRd
.format_bad_sample <- function(bad, n_show = 5L) {
  if (length(bad) > n_show) {
    paste(c(head(bad, n_show),
            sprintf("... (%d more)", length(bad) - n_show)),
          collapse = ", ")
  } else {
    paste(bad, collapse = ", ")
  }
}


# =============================================================================
# SCHEMA PARSER
# =============================================================================

#' Parse columns.xlsx into a structured schema object.
#'
#' Returns a list with four elements:
#'   $rules: named list keyed by normalised sheet name.
#'           Each element is a list of per-column rule lists:
#'             list(col_raw, col_norm, type, severity, values, min, max)
#'   $severity_map: flat lookup, "SHEET.COL_NORM" -> severity string
#'   $key_cols: the first column of each sheet, including NO_CONTROL columns
#'   $all_cols: every normalised column name per sheet, including NO_CONTROL columns
#'
#' @param path  Path to columns.xlsx.
#' @return A list of class "schema" with $rules, $severity_map, $key_cols and
#'   $all_cols.
#' @noRd
parse_schema <- function(path) {

  if (!requireNamespace("readxl", quietly = TRUE))
    stop("readxl is required to parse columns.xlsx")

  # ---- 1. Read Columns_definition for severity mapping ----------------------
  def <- readxl::read_excel(path, sheet = "Columns_definition",
                            col_types = "text")
  # Drop ghost rows
  def <- def[!is.na(def$Sheet) & !is.na(def$Column), ]

  # Build severity lookup: normalised "SHEET.COL" -> level
  severity_map <- setNames(
    toupper(trimws(def$Level)),
    paste0(normalise_colname(def$Sheet), ".", normalise_colname(def$Column))
  )

  # ---- 2. Read each schema sheet --------------------------------------------
  schema_sheets <- c("METADATA", "PEOPLE", "VEGETATION_METADATA",
                     "VEGETATION_DATA", "SPECIES_DETAILS")

  all_sheets <- readxl::excel_sheets(path)
  schema_sheets <- intersect(schema_sheets, all_sheets)

  rules    <- list()
  key_cols <- list()   # first column per sheet (including NO_CONTROL)
  all_cols <- list()   # full normalised column inventory per sheet
                        # (typed + NO_CONTROL) - used by SCHEMA_HEADERLESS_SHEET match-rate test

  for (sname in schema_sheets) {
    ws <- readxl::read_excel(path, sheet = sname, col_types = "text")
    # One row is enough: that row holds the validation types. A sheet whose
    # columns are all NO_CONTROL has nothing below it, so it has exactly one row
    # (SPECIES_DETAILS is such a sheet). Requiring two rows would drop the sheet
    # and its column inventory, and a submitted Species details sheet would then
    # be matched to VEGETATION_DATA and get nine missing-column findings.
    if (nrow(ws) < 1) next

    col_names_raw  <- names(ws)             # row 1: column names
    val_types_raw  <- as.character(ws[1, ]) # row 2: validation types
    value_rows     <- ws[-1, , drop = FALSE] # rows 3+: allowed values

    sheet_norm <- normalise_colname(sname)
    col_rules  <- list()
    all_cols[[sheet_norm]] <- normalise_colname(col_names_raw)

    # Store the first column name; it identifies the row in error tibbles.
    # Must happen before the NO_CONTROL skip.
    key_cols[[sheet_norm]] <- col_names_raw[1]

    for (i in seq_along(col_names_raw)) {
      col_raw  <- col_names_raw[i]
      col_norm <- normalise_colname(col_raw)
      vtype    <- trimws(toupper(val_types_raw[i]))

      # Treat NUMERICAL as NUMERIC (typo in source)
      if (identical(vtype, "NUMERICAL")) vtype <- "NUMERIC"

      # Skip uncontrolled columns
      if (is.na(vtype) || vtype == "NO_CONTROL" || vtype == "") next

      # Severity from Columns_definition; fall back to MINOR
      sev_key  <- paste0(sheet_norm, ".", col_norm)
      severity <- if (sev_key %in% names(severity_map)) {
        severity_map[[sev_key]]
      } else {
        "MINOR"
      }

      # Extract allowed values from rows 3+
      raw_vals <- na.omit(as.character(value_rows[[i]]))
      raw_vals <- trimws(raw_vals)
      raw_vals <- raw_vals[nzchar(raw_vals)]

      # Build rule
      rule <- list(
        col_raw  = col_raw,
        col_norm = col_norm,
        type     = vtype,
        severity = severity,
        values   = character(0),
        min      = NA_real_,
        max      = NA_real_
      )

      if (vtype == "RANGE") {
        nums <- suppressWarnings(as.numeric(raw_vals))
        nums <- nums[!is.na(nums)]
        if (length(nums) >= 2) {
          rule$min <- min(nums)
          rule$max <- max(nums)
        } else if (length(nums) == 1) {
          rule$min <- nums[1]
        }

      } else if (vtype %in% c("LEVELS", "BINOMIAL")) {
        rule$values <- raw_vals

      } else if (vtype == "YEAR") {
        nums <- suppressWarnings(as.numeric(raw_vals))
        nums <- nums[!is.na(nums)]
        rule$min <- if (length(nums) > 0) min(nums) else 1950
        # The reference year can be pinned, so that results do not depend on the
        # date of the run. If flags.R is not loaded (e.g., in tests), the
        # current year is used.
        rule$max <- if (exists(".mdb_reference_year", mode = "function")) {
          .mdb_reference_year()
        } else as.integer(format(Sys.Date(), "%Y"))
      }
      # EMAIL, ORCID, DOI, NUMERIC: no extra params needed

      col_rules[[col_norm]] <- rule
    }

    rules[[sheet_norm]] <- col_rules
  }

  structure(
    list(rules = rules, severity_map = severity_map,
         key_cols = key_cols, all_cols = all_cols),
    class = "schema"
  )
}


# =============================================================================
# CODE-SIDE RULE OVERRIDES
# =============================================================================
# Rules that the code changes after the schema is read, for cases where the
# template does not yet say what we want. The template (columns_v3.xlsx) changes
# only in a deliberate schema cut. A test in test-app.R fingerprints the output
# of parse_schema() as EXPECTED_SCHEMA_MD5, so a change made inside
# parse_schema() would change that fingerprint. The overrides are therefore
# applied after parsing, by every caller that validates: phase_clean,
# mdb_explain and the app's schema cache. parse_schema() stays a faithful
# reading of the file, so the test keeps guarding the file and nothing else.
# Fold each override into the template at the next schema cut, then delete it
# here.
#
# Each entry names the rule by sheet and column, the type the rule must still
# have (so a later cut that changes the column's type does not get a stale range
# forced onto it), and the fields to set.
#
# TEMPORAL_RESOLUTION: the template allows 0 to 180 minutes. That contradicts
# our policy of accepting sparse series and the template's own suggestion of up
# to 4 hours, so honest values were given a Major. The range is now above 0 and
# up to 1440 (once a day, the largest value submitters declare). The lower bound
# is exclusive because 0 minutes between measurements is wrong information,
# whereas some sensors honestly declare intervals under a minute.
#
# LICENCE: MDB accepts CC-BY, CC0 and C, while the template lists eight
# licences, so the list of allowed values is narrowed here. `checked_by` also
# hands the column to validate_licence (validate_licence.R). It reports one
# Critical for each distinct value, including an empty licence, and asks the
# submitter to choose in the app. The LEVELS check would report only one finding
# for the whole column and nothing for a blank cell, so validate_schema leaves a
# handed-off column alone: no value check, no empty-column finding and no
# missing-column finding. At the next cut the narrowed list can go into the
# template, but the hand-off stays, because the app's question is built on the
# per-value finding.
#
# SENSOR_HEIGHT: a missing height is Critical for every measurement type that
# needs one (.HEIGHT_REQUIRED_MEASUREMENTS in validate_microclimate.R).
# validate_microclimate reports it as MC_HEIGHT_MISSING, one finding per group
# of sensors, and the app's height question is built on it. Without an override,
# the schema check would add a Major for the same cells: SCHEMA_EMPTY_COLUMN for
# a column that is missing or empty, and SCHEMA_NUMERIC_INVALID for a height
# that is not a number. `rows_checked_by` hands those rows to
# validate_microclimate. The schema then checks SENSOR_HEIGHT only on the other
# rows (e.g., a precipitation sensor's height is still checked by the schema),
# and reports a missing or empty column only when no row needs a height. Unlike
# `checked_by`, the column stays with the schema check.
#
# SENSOR_SHIELDING: an above-ground temperature or humidity sensor with no
# shield answer is a Critical SENSOR_SHIELDING_MISSING
# (validate_sensor_shielding.R). If every sensor in a file is of that kind, the
# column is empty on every row, and the schema would add a second Critical,
# SCHEMA_EMPTY_COLUMN, for the same cells. `rows_checked_by` hands those rows
# (.ss_missing_rows) to the shield check, as for SENSOR_HEIGHT, with one
# difference: `column_stands_aside = "every_row"`. With it, the empty-column or
# missing-column finding stands aside only when every row is handed over.
# CLEAN's default fills all other rows (an empty SENSOR_SHIELDING becomes "NO"
# where a shield does not apply), so when the default has run, an empty column
# means every row was handed over. The finding therefore shows only when the
# default did not run, which is worth seeing.
.SCHEMA_RULE_OVERRIDES <- list(
  list(sheet = "METADATA", column = "TEMPORAL_RESOLUTION", type = "RANGE",
       set = list(min = 0, max = 1440, min_exclusive = TRUE)),
  list(sheet = "METADATA", column = "LICENCE", type = "LEVELS",
       set = list(values = c("CC0", "CC-BY", "C"), checked_by = "validate_licence")),
  list(sheet = "METADATA", column = "SENSOR_HEIGHT", type = "NUMERIC",
       set = list(rows_checked_by = "validate_microclimate")),
  list(sheet = "METADATA", column = "SENSOR_SHIELDING", type = "LEVELS",
       set = list(rows_checked_by = "validate_sensor_shielding",
                  column_stands_aside = "every_row"))
)

#' Whether the schema's empty- or missing-column finding stands aside for a
#' column whose rows another check reports. `handed` is
#' .schema_rows_checked_elsewhere(); by default any handed row is enough
#' (SENSOR_HEIGHT), and with `column_stands_aside = "every_row"` every row must
#' be (SENSOR_SHIELDING).
#' @keywords internal
#' @noRd
.schema_column_stands_aside <- function(rule, handed) {
  if (!length(handed)) return(FALSE)
  if (identical(rule$column_stands_aside, "every_row")) all(handed) else any(handed)
}

#' The rows of `df` whose cells in a column are reported by another check
#' (`rows_checked_by` on the rule, set through .SCHEMA_RULE_OVERRIDES), so the
#' schema leaves them alone. All FALSE when the rule hands nothing over. For the
#' shield check, `sheet_name` (when given) must be a sheet that check reads
#' (.ss_reads_sheet). The schema also checks sheets named "Metadata " or
#' "Metadata_", which the shield check never sees, so no rows are handed over
#' there.
#' @keywords internal
#' @noRd
.schema_rows_checked_elsewhere <- function(rule, df, sheet_name = NULL) {
  n <- if (is.data.frame(df)) nrow(df) else 0L
  by <- if (is.null(rule)) NULL else rule$rows_checked_by
  if (is.null(by)) return(rep(FALSE, n))
  out <- switch(by,
    validate_microclimate = .mc_height_required_rows(df),
    validate_sensor_shielding =
      if (is.null(sheet_name) || .ss_reads_sheet(sheet_name)) .ss_missing_rows(df)
      else rep(FALSE, n),
    rep(FALSE, n))
  if (length(out) != n) rep(FALSE, n) else out
}

# Columns where the template itself asks for NA on some rows.
# SENSOR_SHIELDING_TYPE reads "Homemade: Yes / Company-provided: No / No shield:
# NA", and SENSOR_LENGTH is for "sensors measuring across a range of depths
# (e.g. TMS moisture sensor)", which the checks treat as soil-moisture sensors.
#
# A column that is empty (or NA, which CLEAN reads as empty) on every row
# follows the template, so it gets no empty-column or missing-column finding,
# but only when every row is accounted for. A row is accounted for when NA is
# the right answer there (a sensor without a shield, or with no shield answer; a
# sensor that is not soil moisture), or when another check reports that row by
# itself: SENSOR_SHIELDING_TYPE_MISSING for a sensor with a shield,
# SENSOR_LENGTH_MISSING for a soil-moisture sensor, and
# SENSOR_LENGTH_UNDETERMINED for a sensor whose measurement cannot be read. This
# prevents a file from getting the column-wide finding beside those for the same
# cells. If any row is none of these (e.g., a shield answer the check cannot
# read), the column keeps the finding. Rows that another check reports count
# only on a sheet that check reads (.ss_reads_sheet), as for `rows_checked_by`.
.SCHEMA_NA_EXPECTED <- list(
  METADATA = list(SENSOR_SHIELDING_TYPE = "shield_type", SENSOR_LENGTH = "length"))

#' The rows of `df` on which the template asks for NA in a column
#' (.SCHEMA_NA_EXPECTED), or whose empty cell another check reports row by row.
#' All FALSE for any other column, and FALSE for a row whose shield answer
#' cannot be read. `sheet_rules` gives the measurement names; `sheet_name`, when
#' given, is the sheet's own name, and the rows another check reports are
#' counted only if it reads that sheet (the schema also checks "Metadata " and
#' "Metadata_", which it never sees).
#' @keywords internal
#' @noRd
.schema_na_expected_rows <- function(sheet_norm, col_norm, df, sheet_rules,
                                     sheet_name = NULL) {
  n <- if (is.data.frame(df)) nrow(df) else 0L
  kind <- .SCHEMA_NA_EXPECTED[[sheet_norm]][[col_norm]]
  if (is.null(kind) || !n) return(rep(FALSE, n))
  reads <- is.null(sheet_name) || .ss_reads_sheet(sheet_name)
  word <- function(cn) {
    i <- find_col(df, cn)
    if (is.na(i)) return(rep(NA_character_, n))
    v <- toupper(trimws(as.character(df[[i]])))
    v[!nzchar(v)] <- NA_character_
    gsub("[[:space:]]+", "_", v)
  }
  out <- switch(kind,
    # No shield, or no answer about one (a missing answer is the shield check's
    # finding): there is no shield type to give either way. A sensor with a
    # shield is SENSOR_SHIELDING_TYPE_MISSING when its type is empty.
    shield_type = {
      s <- word(.SS_SHIELD_COL)
      is.na(s) | s %in% c("NO", "NO_SHIELD", "NA", "N/A") | (reads & s %in% c("YES", "Y"))
    },
    # A point sensor: NA is right. A soil-moisture sensor is
    # SENSOR_LENGTH_MISSING, a sensor whose measurement cannot be read is
    # SENSOR_LENGTH_UNDETERMINED (validate_sensor_length.R).
    length = {
      cls <- .sl_measurement_class(word(.SS_MEAS_COL), sheet_rules[[.SS_MEAS_COL]]$values)
      cls == "point" | (reads & cls %in% c("soil_moisture", "undetermined"))
    },
    rep(FALSE, n))
  if (length(out) != n) rep(FALSE, n) else out
}

#' Whether a column empty on every row is what the template asks for there, or
#' reported row by row by another check: TRUE only when the sheet has rows and
#' every one of them is accounted for (.schema_na_expected_rows).
#' @keywords internal
#' @noRd
.schema_empty_as_template_asks <- function(sheet_norm, col_norm, df, sheet_rules,
                                           sheet_name = NULL) {
  na_ok <- .schema_na_expected_rows(sheet_norm, col_norm, df, sheet_rules, sheet_name)
  length(na_ok) > 0L && all(na_ok)
}

#' Apply .SCHEMA_RULE_OVERRIDES to a parsed schema. Idempotent, and a no-op for
#' a rule that is absent or no longer of the expected type.
#' @param schema A schema object from parse_schema().
#' @return The schema with the overridden rules.
#' @keywords internal
#' @noRd
.apply_schema_overrides <- function(schema) {
  if (is.null(schema) || is.null(schema$rules)) return(schema)
  for (o in .SCHEMA_RULE_OVERRIDES) {
    rule <- schema$rules[[o$sheet]][[o$column]]
    if (is.null(rule) || !identical(rule$type, o$type)) next
    for (nm in names(o$set)) rule[[nm]] <- o$set[[nm]]
    schema$rules[[o$sheet]][[o$column]] <- rule
  }
  schema
}

#' Which numbers fall below a RANGE / YEAR rule's lower bound. The bound is
#' inclusive (the value itself is allowed) unless the rule carries
#' `min_exclusive = TRUE`, which only a code-side override sets.
#' @keywords internal
#' @noRd
.below_rule_min <- function(nums, rule) {
  if (is.null(rule$min) || is.na(rule$min)) return(rep(FALSE, length(nums)))
  if (isTRUE(rule$min_exclusive)) !is.na(nums) & nums <= rule$min
  else !is.na(nums) & nums < rule$min
}

#' A rule's bounds as an interval, "[1, 12]" or "(0, 1440]", with `unbounded`
#' standing in for a missing side.
#' @keywords internal
#' @noRd
.rule_interval <- function(rule, unbounded = c("-Inf", "Inf")) {
  lo <- rule$min; hi <- rule$max
  sprintf("%s%s, %s]",
          if (isTRUE(rule$min_exclusive)) "(" else "[",
          if (is.null(lo) || is.na(lo)) unbounded[1] else lo,
          if (is.null(hi) || is.na(hi)) unbounded[2] else hi)
}

#' A rule's bounds in words for the reader, "between 1 and 12" or "above 0 and
#' at most 1440", or "" when the rule has no bounds.
#' @keywords internal
#' @noRd
.rule_bounds_words <- function(rule) {
  lo <- rule$min; lo <- if (length(lo) >= 1L) lo[[1L]] else NA_real_
  hi <- rule$max; hi <- if (length(hi) >= 1L) hi[[1L]] else NA_real_
  excl <- isTRUE(rule$min_exclusive)
  if (is.na(lo) && is.na(hi)) ""
  else if (is.na(lo)) sprintf("%s or lower", hi)
  else if (is.na(hi)) if (excl) sprintf("above %s", lo) else sprintf("%s or higher", lo)
  else if (excl) sprintf("above %s and at most %s", lo, hi)
  else sprintf("between %s and %s", lo, hi)
}


#' Print method for schema objects.
#' @param x A schema object from parse_schema().
#' @param ... Ignored.
#' @noRd
print.schema <- function(x, ...) {
  cat("Schema:", length(x$rules), "sheets\n")
  for (sname in names(x$rules)) {
    r <- x$rules[[sname]]
    types <- vapply(r, function(rule) rule$type, character(1))
    type_tbl <- table(types)
    type_str <- paste(names(type_tbl), type_tbl, sep = ":", collapse = "  ")

    sevs <- vapply(r, function(rule) rule$severity, character(1))
    sev_tbl <- table(sevs)
    sev_str <- paste(names(sev_tbl), sev_tbl, sep = ":", collapse = "  ")

    cat(sprintf("  %-25s %2d rules  [%s]  severity [%s]\n",
                sname, length(r), type_str, sev_str))
  }
  invisible(x)
}


# =============================================================================
# VALUE CHECKERS (one per validation type)
# =============================================================================
# Each returns a character vector of problem descriptions (empty means the
# values pass). validate_schema passes only the non-NA values; missing values
# are a separate concern.

#' Normalise a value for comparing it with a list of allowed values: trim it,
#' upper-case it and replace each run of spaces with one underscore. Used by
#' check_levels, by the LEVELS/BINOMIAL bad_mask in validate_schema, and by the
#' alias lookup in CLEAN (.canonicalise_one_column). A space means every kind of
#' space here, including the no-break space (U+00A0) and the other Unicode
#' spaces, as in .trim_unicode_space. Otherwise, "RH" followed by a no-break
#' space, as pasted from a web page or a Word table, would not match the alias
#' "RH" and would be reported as a value that is not on the list. trimws()
#' removes ASCII spaces only, and "\\s" in R's default regular expressions does
#' not match a no-break space.
#' @keywords internal
#' @noRd
normalise_val <- function(x)
  gsub("[\\s\\p{Z}\\x{0085}]+", "_", toupper(.trim_unicode_space(x)), perl = TRUE)

#' @keywords internal
#' @noRd
check_range_schema <- function(vals, rule) {
  nums <- suppressWarnings(as.numeric(as.character(vals)))
  non_numeric <- !is.na(vals) & is.na(nums)
  below <- .below_rule_min(nums, rule)
  above <- !is.na(nums) & !is.na(rule$max) & nums > rule$max

  bad <- character(0)
  if (any(non_numeric))
    bad <- c(bad, paste0("non-numeric: ", paste(unique(vals[non_numeric]),
                                                 collapse = ", ")))
  oob <- nums[below | above]
  if (length(oob) > 0)
    bad <- c(bad, sprintf("out of range %s: %s", .rule_interval(rule),
                          paste(unique(oob), collapse = ", ")))
  bad
}

#' The rows of `df` where one of HABITAT_TYPE and HABITAT_SUB_TYPE is filled in and
#' the other is empty, as two logical vectors (`only_type`: the type without its
#' sub-type, `only_sub`: the sub-type without its type), or NULL when either column
#' is missing. Shared by .check_habitat_pair() and the Your file tab's rows
#' (.schema_to_per_row).
#' @keywords internal
#' @noRd
.habitat_pair_rows <- function(df) {
  if (!all(c("HABITAT_TYPE", "HABITAT_SUB_TYPE") %in% names(df))) return(NULL)
  ht <- as.character(df$HABITAT_TYPE)
  hs <- as.character(df$HABITAT_SUB_TYPE)
  type_empty <- is.na(ht) | !nzchar(trimws(ht))
  sub_empty  <- is.na(hs) | !nzchar(trimws(hs))
  list(only_type = !type_empty & sub_empty, only_sub = type_empty & !sub_empty)
}

#' Validate the HABITAT_TYPE + HABITAT_SUB_TYPE pair for per-row completeness.
#'
#' Returns a list of make_flag() entries (possibly empty) flagging rows where
#' one of the two columns is filled in and the other is NA or empty. A row with
#' both columns filled in, or both empty, is not flagged here. A column that is
#' missing, or empty on every row, is reported by validate_schema() as a missing
#' or empty column.
#'
#' Severity: MAJOR. The issue is shown to the submitter without blocking the
#' export.
#'
#' @keywords internal
#' @noRd
.check_habitat_pair <- function(df) {
  flags <- list()
  pr <- .habitat_pair_rows(df)
  if (is.null(pr)) return(flags)  # either one entirely missing: another path handles it
  only_type <- pr$only_type
  only_sub  <- pr$only_sub

  # Rows where TYPE is filled but SUB_TYPE is empty.
  if (any(only_type)) {
    rows <- which(only_type)
    flags[[length(flags) + 1]] <- make_flag(
      severity    = "MAJOR",
      flag        = "habitat_pair_incomplete",
      column      = "HABITAT_SUB_TYPE",
      description = sprintf(
        "%d row(s) have HABITAT_TYPE populated but HABITAT_SUB_TYPE empty (row indices: %s)",
        length(rows),
        .format_bad_sample(as.character(rows))
      ),
      suggestion  = "Populate HABITAT_SUB_TYPE (1-18) per the IUCN classification; both columns are required together."
    )
  }

  # Rows where SUB_TYPE is filled but TYPE is empty.
  if (any(only_sub)) {
    rows <- which(only_sub)
    flags[[length(flags) + 1]] <- make_flag(
      severity    = "MAJOR",
      flag        = "habitat_pair_incomplete",
      column      = "HABITAT_TYPE",
      description = sprintf(
        "%d row(s) have HABITAT_SUB_TYPE populated but HABITAT_TYPE empty (row indices: %s)",
        length(rows),
        .format_bad_sample(as.character(rows))
      ),
      suggestion  = "Populate HABITAT_TYPE (1-18) per the IUCN classification; both columns are required together."
    )
  }

  flags
}


#' @keywords internal
#' @noRd
check_levels <- function(vals, rule) {
  vals_chr    <- normalise_val(vals)
  allowed_chr <- normalise_val(rule$values)
  bad_vals <- setdiff(unique(vals_chr), allowed_chr)
  if (length(bad_vals) > 0) {
    return(sprintf("invalid level(s): %s", .format_bad_sample(bad_vals)))
  }
  character(0)
}

#' @keywords internal
#' @noRd
check_numeric <- function(vals) {
  vals_chr <- as.character(vals)
  nums <- suppressWarnings(as.numeric(vals_chr))
  non_numeric <- !is.na(vals) & is.na(nums)
  if (any(non_numeric)) {
    bad <- unique(vals_chr[non_numeric])
    return(sprintf("non-numeric values: %s", .format_bad_sample(bad)))
  }
  character(0)
}

#' @keywords internal
#' @noRd
check_year <- function(vals, rule) {
  nums <- suppressWarnings(as.numeric(as.character(vals)))
  non_numeric <- !is.na(vals) & is.na(nums)
  non_integer <- !is.na(nums) & nums != floor(nums)
  below <- !is.na(nums) & !is.na(rule$min) & nums < rule$min
  above <- !is.na(nums) & !is.na(rule$max) & nums > rule$max

  bad <- character(0)
  if (any(non_numeric))
    bad <- c(bad, paste0("non-numeric: ",
                         paste(unique(as.character(vals)[non_numeric]),
                               collapse = ", ")))
  if (any(non_integer))
    bad <- c(bad, paste0("non-integer: ",
                         paste(unique(nums[non_integer]), collapse = ", ")))
  oob <- nums[below | above]
  if (length(oob) > 0)
    bad <- c(bad, sprintf("out of range [%s, %s]: %s",
                          ifelse(is.na(rule$min), "?", rule$min),
                          ifelse(is.na(rule$max), "?", rule$max),
                          paste(unique(oob), collapse = ", ")))
  bad
}

#' @keywords internal
#' @noRd
check_email <- function(vals) {
  vals_chr <- trimws(as.character(vals))
  bad <- vals_chr[!grepl(.EMAIL_PATTERN, vals_chr)]
  if (length(bad) > 0) {
    return(sprintf("invalid email(s): %s",
                   .format_bad_sample(bad, n_show = 3L)))
  }
  character(0)
}

#' @keywords internal
#' @noRd
check_orcid <- function(vals) {
  vals_chr <- trimws(as.character(vals))
  bad <- vals_chr[!grepl(.ORCID_PATTERN, .strip_orcid_url(vals_chr))]
  if (length(bad) > 0) {
    return(sprintf("invalid ORCID(s): %s",
                   .format_bad_sample(bad, n_show = 3L)))
  }
  character(0)
}

#' @keywords internal
#' @noRd
check_doi <- function(vals) {
  # A no-break space or another Unicode space at either end is not part of the
  # DOI, so the sample of bad values shows the DOIs trimmed.
  vals_chr <- .trim_unicode_space(vals)
  bad <- vals_chr[!grepl(.DOI_PATTERN, .strip_doi_url(vals_chr))]
  if (length(bad) > 0) {
    return(sprintf("invalid DOI(s): %s",
                   .format_bad_sample(bad, n_show = 3L)))
  }
  character(0)
}


# =============================================================================
# SCHEMA VALIDATION (single sheet)
# =============================================================================

#' Validate one data.frame against its schema rules.
#'
#' Matches the data.frame to a schema sheet by normalised name. When the columns
#' fit that sheet poorly and clearly fit another schema sheet better, the other
#' sheet is used (.resolve_sheet_role). For each controlled column, runs the
#' appropriate type checker. The findings come back as make_flag() entries (the
#' `$flags` element of the result), which feed the existing reporting.
#'
#' @param df          A data.frame to validate.
#' @param sheet_name  Name of the sheet (e.g. "Metadata", "People").
#'                    Matched to schema after normalisation.
#' @param schema      A schema object from parse_schema().
#' @return A list with:
#'   $flags: data.frame of make_flag() entries (empty if all pass)
#'   $n_checked: number of columns checked
#'   $n_failed: number of columns with violations
#'   $unmatched_schema: schema columns not found in the data
#'   $unmatched_data: data columns not in the schema
#'   $details: for each failing column, a data.frame of its bad rows
#'   $all_na_cols: columns that are empty on every row
#'   $key_col: the column that identifies a row in $details
#'   $habitat_pair: METADATA only. The result of .habitat_pair_rows(), two logical vectors (only_type, only_sub); NULL on other sheets or when either habitat column is missing
#' @noRd
validate_schema <- function(df, sheet_name, schema) {

  sheet_norm <- normalise_colname(sheet_name)
  # The sheet name alone can point at the wrong schema role (e.g., a plot-level
  # Vegetation metadata sheet that the submitter named "Vegetation data"). When
  # the role from the name fits the actual columns poorly and a different schema
  # sheet clearly fits better, the sheet is validated against that other sheet.
  # This prevents the sheet from being checked against the wrong columns and
  # from being reported as headerless. A genuinely headerless sheet is never
  # re-assigned, because its columns match no schema sheet.
  sheet_norm <- .resolve_sheet_role(names(df), sheet_norm, schema)
  sheet_rules <- schema$rules[[sheet_norm]]

  empty_result <- list(
    flags             = data.frame(severity = character(), flag = character(),
                                   column = character(), description = character(),
                                   suggestion = character(),
                                   stringsAsFactors = FALSE),
    n_checked         = 0L,
    n_failed          = 0L,
    unmatched_schema  = character(0),
    unmatched_data    = character(0),
    details           = list(),
    all_na_cols       = character(0),
    key_col           = NA_character_
  )
  
  # -- Detect readxl-disambiguated column names (Name...N pattern) ------------
  disambig_pattern <- "\\.\\.\\.\\d+$"
  disambig_cols <- grep(disambig_pattern, names(df), value = TRUE)
  disambig_flags <- list()
  if (length(disambig_cols) > 0) {
    for (dc in disambig_cols) {
      original <- sub("\\.\\.\\.\\d+$", "", dc)
      if (nzchar(original)) {
        desc <- sprintf("Column '%s' was auto-renamed by readxl - original name '%s' appears multiple times in the header row",
                        dc, original)
        sugg <- "Check for duplicate column headers in the source Excel file"
      } else {
        desc <- sprintf("Column '%s' has no header but contains data - likely an unnamed extra column in the source file",
                        dc)
        sugg <- "Check if this column holds real data that needs a proper header"
      }
      disambig_flags[[length(disambig_flags) + 1]] <- make_flag(
        "MAJOR", "disambig_colname", dc, desc, sugg
      )
    }
  }

  # Stop early only when the schema knows nothing about this sheet. Having no
  # typed rules is not the same: SPECIES_DETAILS is entirely NO_CONTROL, so it
  # has an inventory of six columns and no rules. The checks below that read the
  # inventory rather than the rules (missing columns, all-NA columns, the
  # headerless-sheet test) still apply to it.
  sheet_cols <- schema$all_cols[[sheet_norm]]
  if ((is.null(sheet_rules) || length(sheet_rules) == 0) &&
      (is.null(sheet_cols)  || length(sheet_cols)  == 0)) {
    if (length(disambig_flags) > 0) {
      empty_result$flags <- do.call(rbind, disambig_flags)
    }
    return(empty_result)
  }

  # Build normalised -> original lookup for data columns
  data_cols_raw  <- names(df)
  data_cols_norm <- normalise_colname(data_cols_raw)
  names(data_cols_raw) <- data_cols_norm
  # First match wins for duplicates (dup colnames flagged elsewhere)
  data_lookup <- data_cols_raw[!duplicated(data_cols_norm)]

  # Coverage tracking. The denominator is the full schema column inventory,
  # typed and NO_CONTROL columns, so the empty-column and missing-column
  # findings use the severity of NO_CONTROL columns too. For example, META_ID,
  # FIRSTNAME, LASTNAME and RAW_DATA_IDENTIFIER are NO_CONTROL but declared
  # Critical in columns_v3.xlsx. Using only typed columns would let an empty
  # Critical NO_CONTROL column slip past the verdict, because the loop below
  # that looks for empty columns works from this inventory.
  schema_col_norms  <- if (length(sheet_cols)) sheet_cols else names(sheet_rules)
  matched_schema    <- intersect(schema_col_norms, names(data_lookup))
  unmatched_schema  <- setdiff(schema_col_norms, names(data_lookup))
  unmatched_data    <- setdiff(names(data_lookup), schema_col_norms)
  # A column another check reports in full (`checked_by`, set through
  # .SCHEMA_RULE_OVERRIDES) is left to it: it still counts as a known column for
  # the header test below, but gets no missing-column finding here, and no value
  # or empty-column finding in the loop further down. LICENCE is the one today.
  handed_off <- names(Filter(function(r) !is.null(r$checked_by),
                             if (is.null(sheet_rules)) list() else sheet_rules))
  unmatched_schema  <- setdiff(unmatched_schema, handed_off)
  # Some columns have rows that another check reports (`rows_checked_by`). Today
  # these are SENSOR_HEIGHT and SENSOR_SHIELDING. Those rows are already covered
  # by that check, so the column gets no missing-column finding here while any
  # row is handed over (SENSOR_HEIGHT), or while every row is (SENSOR_SHIELDING,
  # `column_stands_aside = "every_row"`). Its other rows are still checked
  # below.
  rows_handed <- function(cn) {
    r <- if (is.null(sheet_rules)) NULL else sheet_rules[[cn]]
    .schema_rows_checked_elsewhere(r, df, sheet_name)
  }
  unmatched_schema <- unmatched_schema[!vapply(unmatched_schema,
    function(cn) .schema_column_stands_aside(
      if (is.null(sheet_rules)) NULL else sheet_rules[[cn]], rows_handed(cn)),
    logical(1))]
  # A column the template asks to be NA on every row here, or whose rows another
  # check reports one by one, is not missing (.SCHEMA_NA_EXPECTED).
  unmatched_schema <- unmatched_schema[!vapply(unmatched_schema,
    function(cn) .schema_empty_as_template_asks(sheet_norm, cn, df, sheet_rules, sheet_name),
    logical(1))]

  # Headerless-sheet detection. When read_excel meets a sheet without a header
  # row, it uses the first data row as the column names. That gives "headers"
  # such as "37683", "0.1234", "2021-06-15 14:30:00" or "A10-CB10", which have
  # almost nothing in common with the schema's column names. No column-level
  # check can then run, which would leave the sheet's data unusable without a
  # clear signal. A Vegetation sheet that arrived without headers is the typical
  # case: no column matches the schema, so the sheet is reported as structurally
  # unusable rather than as a minor vegetation problem.
  #
  # The rule: if fewer than .SCHEMA_HEADER_MATCH_THRESHOLD of the data columns
  # match a schema column of the expected sheet role, the sheet most likely
  # arrived without headers. The finding is Critical and blocks the ingest,
  # because the data cannot be safely mapped to the schema until the submitter
  # exports the sheet again with proper headers. There is no safe automatic
  # recovery, because the column order cannot be reliably guessed.
  #
  # The match rate is counted against the full column inventory of the schema
  # sheet (schema$all_cols[[sheet_norm]], typed and NO_CONTROL columns), not
  # against `sheet_rules` alone, which leaves out the NO_CONTROL columns. Sheets
  # whose schema is mostly NO_CONTROL (VEGETATION_DATA: 1 typed of 12 columns,
  # SPECIES_DETAILS: 0 of 6, VEGETATION_METADATA: 11 of 33) would otherwise show
  # a match rate near 0% on correct submissions and trigger this finding
  # wrongly, because their correctly named columns (Site_id, Species_name,
  # Cover, ...) are NO_CONTROL.
  #
  # The finding is raised only when the sheet has rows (an empty optional sheet
  # is handled in assemble_bexis.R), has at least 3 data columns (with fewer, a
  # low match rate says little), and the schema has a column inventory for this
  # sheet (otherwise we cannot say the headers are wrong).
  #
  # schema_col_norms already uses the full inventory (see the Coverage tracking
  # block above), so matched_schema already counts against the full-inventory
  # denominator and no separate header_match_denom variable is needed.
  headerless_flag <- NULL
  if (nrow(df) > 0L && ncol(df) >= 3L && length(schema_col_norms) > 0L) {
    match_rate <- length(matched_schema) / length(data_cols_norm)
    if (match_rate < .SCHEMA_HEADER_MATCH_THRESHOLD) {
      sample_hdr <- utils::head(data_cols_raw, 3L)
      desc <- sprintf(paste0("Sheet '%s' has %d data column(s), of which ",
                              "only %d match any schema column for this ",
                              "sheet (%.0f%% match rate, threshold %.0f%%). ",
                              "Sample top-row values interpreted as ",
                              "headers: %s. Most likely the sheet arrived ",
                              "WITHOUT a header row, and readxl promoted ",
                              "the first data row to column names. There ",
                              "is no safe automatic recovery, since the ",
                              "intended column order cannot be guessed."),
                      sheet_name,
                      length(data_cols_norm),
                      length(matched_schema),
                      100 * match_rate,
                      100 * .SCHEMA_HEADER_MATCH_THRESHOLD,
                      paste(sprintf("'%s'", sample_hdr), collapse = ", "))
      sugg <- paste0("Re-export the '", sheet_name, "' sheet with the ",
                      "standard schema column names in row 1. Refer to ",
                      "the submission template for the expected header ",
                      "row. Without correct headers, the sheet's data ",
                      "cannot be checked and will not be loaded.")
      headerless_flag <- make_flag(
        severity    = "CRITICAL",
        flag        = "SCHEMA_HEADERLESS_SHEET",
        column      = as.character(sheet_name)[1],
        description = as.character(desc)[1],
        suggestion  = as.character(sugg)[1]
      )
    }
  }

  flags       <- list()
  details     <- list()   # col_raw -> tibble of bad rows (for report)
  all_na_cols <- character(0)
  n_failed    <- 0L

  # Key column: first column in the schema sheet (including NO_CONTROL), which
  # is what names a bad row to the reader. META_ID for METADATA, FIRSTNAME for
  # PEOPLE.
  # Resolve against actual data column names via normalised lookup.
  key_col_schema <- if (!is.null(schema$key_cols[[sheet_norm]])) {
    schema$key_cols[[sheet_norm]]
  } else {
    NA_character_
  }
  key_col_raw <- if (!is.na(key_col_schema)) {
    kcn <- normalise_colname(key_col_schema)
    if (kcn %in% names(data_lookup)) data_lookup[[kcn]] else key_col_schema
  } else {
    NA_character_
  }

  for (col_norm in matched_schema) {
    if (col_norm %in% handed_off) next
    rule    <- sheet_rules[[col_norm]]
    col_raw <- data_lookup[[col_norm]]
    vals    <- df[[col_raw]]
    # Rows another check reports for this column are not checked here, and an
    # empty column is that check's finding when any row is handed over (or,
    # with `column_stands_aside = "every_row"`, when every row is).
    handed  <- .schema_rows_checked_elsewhere(rule, df, sheet_name)
    if (any(handed)) {
      vals[handed] <- NA
      if (all(is.na(vals)) && .schema_column_stands_aside(rule, handed)) next
    }
    # Empty where the template asks for NA on every row, or another check reports
    # the rows one by one (.SCHEMA_NA_EXPECTED).
    if (all(is.na(vals)) &&
        .schema_empty_as_template_asks(sheet_norm, col_norm, df, sheet_rules, sheet_name)) next
    non_na  <- vals[!is.na(vals)]
    if (length(non_na) == 0) {
      all_na_cols <- c(all_na_cols, col_raw)
      next
    }

    # NO_CONTROL columns have no rule in sheet_rules, so no value check runs for
    # them; only the emptiness check above applies. An empty NO_CONTROL column
    # is still reported with its Critical, Major or Minor severity, which still
    # affects the verdict (via all_na_cols, which translate_errors turns into an
    # empty-column finding).
    if (is.null(rule)) next

    # Dispatch to checker
    problems <- switch(rule$type,
      RANGE    = check_range_schema(non_na, rule),
      LEVELS   = check_levels(non_na, rule),
      BINOMIAL = check_levels(non_na, rule),
      NUMERIC  = check_numeric(non_na),
      YEAR     = check_year(non_na, rule),
      EMAIL    = check_email(non_na),
      ORCID    = check_orcid(non_na),
      DOI      = check_doi(non_na),
      character(0)
    )

    if (length(problems) > 0) {
      n_failed <- n_failed + 1L

      # A logical mask over the non-NA values (non_na) that marks the bad ones.
      # It gives both the count in the flag text and the row-level detail table
      # that the Rmd report needs.
      bad_mask <- switch(rule$type,
        RANGE = {
          nums <- suppressWarnings(as.numeric(as.character(non_na)))
          is.na(nums) | .below_rule_min(nums, rule) |
            (!is.na(rule$max) & !is.na(nums) & nums > rule$max)
        },
        LEVELS = , BINOMIAL = {
          !normalise_val(non_na) %in% normalise_val(rule$values)
        },
        NUMERIC = {
          is.na(suppressWarnings(as.numeric(as.character(non_na))))
        },
        YEAR = {
          nums <- suppressWarnings(as.numeric(as.character(non_na)))
          is.na(nums) | nums != floor(nums) |
            (!is.na(rule$min) & !is.na(nums) & nums < rule$min) |
            (!is.na(rule$max) & !is.na(nums) & nums > rule$max)
        },
        EMAIL = {
          !grepl(.EMAIL_PATTERN, trimws(as.character(non_na)))
        },
        ORCID = {
          !grepl(.ORCID_PATTERN,
                 .strip_orcid_url(trimws(as.character(non_na))))
        },
        DOI = {
          !grepl(.DOI_PATTERN, .doi_for_check(non_na))
        },
        rep(FALSE, length(non_na))
      )

      n_bad <- sum(bad_mask)

      desc <- sprintf("%s check failed (%d/%d values): %s",
                       rule$type, n_bad, length(non_na),
                       paste(problems, collapse = "; "))

      suggestion <- switch(rule$type,
        RANGE    = sprintf("Values must be numeric in %s",
                           .rule_interval(rule)),
        LEVELS   = sprintf("Allowed: %s",
                           paste(head(rule$values, 10), collapse = ", ")),
        BINOMIAL = "Must be YES or NO",
        NUMERIC  = "All values must be coercible to numeric",
        YEAR     = sprintf("Must be integer year in [%s, %s]",
                           ifelse(is.na(rule$min), "?", rule$min),
                           ifelse(is.na(rule$max), "?", rule$max)),
        EMAIL    = "Format: local@domain.tld",
        ORCID    = "Format: 0000-0000-0000-000X",
        DOI      = "Format: 10.XXXX/...",
        NA_character_
      )

      # For some columns, "use a value from the list" is not enough advice,
      # because submitters answered a different question from the one asked.
      # .COLUMN_VALUE_ADVICE holds the extra advice. It is appended to the
      # suggestion rather than replacing it, so the allowed values are still
      # shown.
      extra <- .column_value_advice(col_raw)
      if (nzchar(extra) && !is.na(suggestion))
        suggestion <- paste(suggestion, extra)

      flags[[length(flags) + 1]] <- make_flag(
        severity    = rule$severity,
        flag        = paste0("schema_", tolower(rule$type)),
        column      = col_raw,
        description = desc,
        suggestion  = suggestion
      )

      # ---- Row-level detail tibble (for Rmd error tables) ----
      # Shaped [key_col, offending_col, error].
      non_na_idx <- which(!is.na(vals))
      bad_rows   <- non_na_idx[bad_mask]
      if (length(bad_rows) > 0) {
        # RANGE/YEAR: the message starts with "Values out of range", which is
        # the text .SCHEMA_ERR_MSG_TO_CODE matches to find the flag code. It
        # then adds the column's bounds, so the curator sees which range is
        # allowed and not just that a value broke it. The bounds are open-ended
        # when one side is unbounded, and worded for an exclusive lower bound
        # ("must be above 0 and at most 1440") when the rule has one.
        range_msg <- {
          words  <- .rule_bounds_words(rule)
          bounds <- if (nzchar(words)) sprintf(" (must be %s)", words) else ""
          paste0("Values out of range", bounds)
        }
        err_msg <- switch(rule$type,
          # The wording is "a number", not "numerical!", because that is the key
          # .SCHEMA_ERR_MSG_TO_CODE matches on.
          NUMERIC  = "Should be a number.",
          RANGE    = range_msg,
          YEAR     = range_msg,
          BINOMIAL = "Values should be \"YES\" or \"NO\"",
          LEVELS   = "Values should be in the list",
          EMAIL    = "The email isn't valid",
          ORCID    = "This ORCID structure should be XXXX-XXXX-XXXX-XXXX",
          DOI      = "Invalid DOI format",
          "Check failed"
        )
        # Build detail tibble.  Guard: if key_col == offending col,
        # drop the key to avoid duplicate column names.
        has_key <- !is.na(key_col_raw) && key_col_raw %in% names(df) &&
                   key_col_raw != col_raw
        det <- data.frame(
          ..key.. = if (has_key) {
            df[[key_col_raw]][bad_rows]
          } else {
            bad_rows
          },
          ..val.. = df[[col_raw]][bad_rows],
          error   = err_msg,
          stringsAsFactors = FALSE
        )
        nm <- c(if (has_key) key_col_raw else "row", col_raw, "error")
        names(det) <- nm
        details[[col_raw]] <- det
      }
    }
  }

  # Flag schema columns missing from data. Covers typed columns (via
  # sheet_rules) and NO_CONTROL columns (no rule, severity from the
  # severity_map; col_raw equals the normalised name since NO_CONTROL
  # columns aren't re-cased by parse_schema).
  for (cn in unmatched_schema) {
    rule <- sheet_rules[[cn]]
    if (!is.null(rule)) {
      sev     <- rule$severity
      col_raw <- rule$col_raw
    } else {
      sev_key <- paste0(sheet_norm, ".", cn)
      sev     <- if (!is.null(schema$severity_map) &&
                     sev_key %in% names(schema$severity_map))
        schema$severity_map[[sev_key]] else "MINOR"
      col_raw <- cn
    }
    flags[[length(flags) + 1]] <- make_flag(
      severity    = sev,
      flag        = "schema_missing_col",
      column      = col_raw,
      description = sprintf("Expected column '%s' not found in data",
                            col_raw),
      suggestion  = "Check for renamed/missing columns in the source file"
    )
  }

  # Habitat pair check (Major), METADATA only. HABITAT_TYPE and HABITAT_SUB_TYPE
  # must be filled in together on each row (both or neither), and both hold
  # integer levels from the IUCN classification. This catches a row where the
  # submitter filled in only one of them.
  if (sheet_norm == "METADATA") {
    flags <- c(flags, .check_habitat_pair(df))
  }

  # Assemble
  flags <- c(disambig_flags, flags)
  # The headerless-sheet CRITICAL flag is prepended so it sits atop the sheet's flag
  # list - it makes the downstream column-level noise secondary.
  if (!is.null(headerless_flag)) {
    flags <- c(list(headerless_flag), flags)
  }
  if (length(flags) == 0) {
    flag_df <- empty_result$flags
  } else {
    flag_df <- do.call(rbind, flags)
    rownames(flag_df) <- NULL
  }

  list(
    flags            = flag_df,
    n_checked        = length(matched_schema),
    n_failed         = n_failed,
    unmatched_schema = unmatched_schema,
    unmatched_data   = unmatched_data,
    details          = details,       # named list of tibbles (col_raw -> bad-row df)
    all_na_cols      = all_na_cols,    # character vector of all-NA column names
    key_col          = key_col_raw,    # identifier column for this sheet
    # The rows where only one of HABITAT_TYPE and HABITAT_SUB_TYPE is filled in
    # (METADATA only), for the Your file tab and the review workbook
    # (.schema_to_per_row).
    habitat_pair     = if (identical(sheet_norm, "METADATA")) .habitat_pair_rows(df) else NULL
  )
}


# =============================================================================
# BATCH VALIDATION
# =============================================================================

#' Validate all sheets in a normalised_data object against the schema.
#'
#' @param norm    A normalised_data object (with $data), or a raw nested list.
#' @param schema  A schema object from parse_schema().
#' @param verbose Logical; print progress (default TRUE).
#' @return A named list keyed by "identifier/sheet" with validate_schema()
#'   results. Has attribute "summary" - a data.frame overview.
#' @noRd
validate_schema_batch <- function(norm, schema, verbose = TRUE) {

  data_list <- extract_data_list(norm)

  results <- list()
  summary_rows <- list()

  for (id in names(data_list)) {
    sheets <- data_list[[id]]
    if (is.data.frame(sheets)) sheets <- list(Data = sheets)

    for (sname in names(sheets)) {
      df  <- sheets[[sname]]
      key <- paste0(id, "/", sname)

      if (verbose) message(sprintf("  [schema] %-40s", key), appendLF = FALSE)

      res <- tryCatch(
        validate_schema(df, sname, schema),
        error = function(e) {
          .note_check_error("validate_schema", id, e)
          warning(sprintf("validate_schema [%s]: %s", key, e$message))
          # If the check did not run, the result is a CHECK_NOT_RUN finding,
          # which phase_validate files with the Metadata-level findings
          # (.schema_not_run_results). This prevents a file from passing when
          # this check stopped (e.g., a file with text in a latitude column).
          # The flag built here before ("schema_error") was dropped by
          # translate_errors.
          list(
            flags = .check_not_run_flag("schema"),
            n_checked = 0L, n_failed = 0L,
            unmatched_schema = character(0), unmatched_data = character(0),
            details = list(), all_na_cols = character(0),
            key_col = NA_character_
          )
        }
      )
      results[[key]] <- res

      n_flags <- nrow(res$flags)
      if (verbose) {
        if (n_flags == 0) {
          if (res$n_checked == 0) {
            message(" SKIP (no schema rules)")
          } else {
            message(" OK (", res$n_checked, " cols checked)")
          }
        } else {
          sev_tbl <- table(res$flags$severity)
          sev_str <- paste(names(sev_tbl), sev_tbl, sep = ":", collapse = " ")
          message(" ", n_flags, " flag(s) [", sev_str, "]")
        }
      }

      summary_rows[[length(summary_rows) + 1]] <- data.frame(
        identifier       = id,
        sheet            = sname,
        n_checked        = res$n_checked,
        n_failed         = res$n_failed,
        n_flags          = n_flags,
        n_missing_cols   = length(res$unmatched_schema),
        n_extra_cols     = length(res$unmatched_data),
        stringsAsFactors = FALSE
      )
    }
  }

  summary_df <- if (length(summary_rows) > 0) {
    do.call(rbind, summary_rows)
  } else {
    data.frame(identifier = character(), sheet = character(),
               n_checked = integer(), n_failed = integer(),
               n_flags = integer(), n_missing_cols = integer(),
               n_extra_cols = integer(), stringsAsFactors = FALSE)
  }
  rownames(summary_df) <- NULL

  attr(results, "summary") <- summary_df
  results
}


# =============================================================================
# PER-ROW EXTRACTOR
# =============================================================================
# Converts validate_schema's per-sheet `$details` structure (nested tibbles
# keyed by column) into the per-row-record shape consumed by per_row_issues.R
# and the review workbook. Kept here so the schema validator owns the
# translation of its own output shape.
# =============================================================================

# Map validate_schema's internal flag strings (lowercase, e.g., `schema_levels`)
# to the glossary codes (upper case with underscores).
.SCHEMA_FLAG_TO_GLOSSARY <- c(
  schema_levels       = "SCHEMA_LEVELS_VIOLATION",
  schema_binomial     = "SCHEMA_LEVELS_VIOLATION",
  schema_range        = "SCHEMA_RANGE_VIOLATION",
  schema_year         = "SCHEMA_RANGE_VIOLATION",
  schema_numeric      = "SCHEMA_NUMERIC_INVALID",
  schema_email        = "SCHEMA_EMAIL_INVALID",
  schema_orcid        = "SCHEMA_ORCID_INVALID",
  schema_doi          = "SCHEMA_DOI_INVALID",
  schema_missing_col  = "SCHEMA_EMPTY_COLUMN",
  disambig_colname    = NA_character_
)

# Returns the values that a per-row schema finding quotes in its message
# (`detail`), written as the cells appear in the submitted file. The review
# workbook shows the message in the row's _FLAGS_ column.
#
# The schema check runs after the cleaning step (CLEAN), which repairs a
# double-encoded character (e.g., a degree sign that reached the submitter's
# file as two characters, a capital A with a circumflex before the sign).
# Otherwise, the finding would quote the repaired text, which does not match the
# cell next to it (e.g., a Sensor_accuracy of "0.2 %Â°C" quoted as "0.2 %°C").
#
# `checked` holds the values the check saw, `rows` their rows in `snapshot` (the
# sheet as submitted, `dataset_sheets` in .schema_to_per_row) and `col` their
# column. A value is replaced by the submitted cell only when that cell looks
# double-encoded and repairing it gives exactly the checked value. All of
# `checked` is returned unchanged if `rows` does not match it in length or `col`
# is not in `snapshot`.
#' @noRd
.quoted_as_submitted <- function(checked, rows, snapshot, col) {
  if (!length(checked) || !length(rows) || !is.data.frame(snapshot) ||
      length(rows) != length(checked)) return(checked)
  ci <- match(normalise_colname(col), normalise_colname(names(snapshot)))
  if (is.na(ci)) return(checked)
  ok <- !is.na(rows) & rows >= 1L & rows <= nrow(snapshot)
  if (!any(ok)) return(checked)
  sub <- rep(NA_character_, length(checked))
  # Only the rows asked for are turned to text: a time series sheet can be long.
  sub[ok] <- as.character(snapshot[[ci]][rows[ok]])
  cand <- ok & !is.na(sub) & !is.na(checked) & sub != checked &
    .looks_like_mojibake(sub)
  if (!any(cand)) return(checked)
  fixed <- .repair_mojibake_vec(sub[cand])$repaired
  same <- !is.na(fixed) & fixed == checked[cand]
  checked[which(cand)[same]] <- sub[cand][same]
  checked
}

#' Extract per-row issues from a single dataset's schema_results entries.
#'
#' validate_schema's per-sheet result carries a `$details` list keyed by
#' offending column name. Each element is a data.frame with three columns,
#' `(key_col, offending_col, error)`. The first column holds either a key value
#' (e.g., META_ID) or, when the offending column is itself the key or the key
#' column is not in the data, a row number. The name of the first column tells
#' which: "row" means a row number, anything else means a key value that is
#' translated back to a row number using the submission's sheet data.
#'
#' SCHEMA_EMPTY_COLUMN findings are intentionally not produced here, because
#' validate_schema does not own the decision that a column is empty. That
#' decision lives in the `$MISSING` list of translate_errors, and
#' `.per_row_from_report()` in per_row_issues.R extracts it later.
#'
#' @param identifier      Dataset identifier.
#' @param schema_results  Output of validate_schema_batch (full list keyed
#'                        by "identifier/sheet").
#' @param dataset_sheets  Per-sheet data for THIS dataset (post-strip-
#'                        instruction-rows, pre-canonicalisation snapshot)
#'                        so key-value -> row-index translation can run.
#' @param schema          Parsed schema (optional). When supplied, LEVELS /
#'                        BINOMIAL violations get an "Allowed: ..." suffix
#'                        on their detail message.
#' @param cleaned_sheets  Per-sheet data for THIS dataset as validated (after
#'                        CLEAN), optional. Used only to tell whether clean
#'                        renumbered the Metadata sheet's META_IDs
#'                        (`.meta_id_renumbered()`), whose keys then name
#'                        their row by position.
#' @return A per-row-record data.frame. Empty when the dataset has no
#'         schema violations.
#' @keywords internal
#' @noRd
.schema_to_per_row <- function(identifier, schema_results, dataset_sheets,
                                schema = NULL, cleaned_sheets = NULL) {
  ds_keys <- names(schema_results)[
    startsWith(names(schema_results), paste0(identifier, "/"))]
  if (length(ds_keys) == 0L) {
    return(.empty_per_row_df())
  }

  parts <- list()
  for (key in ds_keys) {
    sv <- schema_results[[key]]
    # Findings for rows where only one of HABITAT_TYPE and HABITAT_SUB_TYPE is
    # filled in (HABITAT_PAIR_INCOMPLETE), placed on the cell that is empty and
    # with a fixed detail line. The rows are those of the sheet the check read,
    # and are used only when the submitted sheet has as many rows.
    if (!is.null(sv) && !is.null(sv$habitat_pair)) {
      sh_name <- sub(paste0("^", identifier, "/"), "", key)
      sent <- dataset_sheets[[sh_name]]
      if (is.data.frame(sent) && length(sv$habitat_pair$only_type) == nrow(sent)) {
        col_of <- function(cn) {
          at <- match(normalise_colname(cn), normalise_colname(names(sent)))
          if (is.na(at)) cn else names(sent)[at]
        }
        one <- function(mask, column, line) {
          if (!any(mask)) return(NULL)
          data.frame(identifier = identifier, sheet = sh_name, row = which(mask),
                     column = col_of(column), flag_code = "HABITAT_PAIR_INCOMPLETE",
                     severity = "MAJOR", detail = line, stringsAsFactors = FALSE)
        }
        pair <- list(
          one(sv$habitat_pair$only_type, "HABITAT_SUB_TYPE",
              "HABITAT_TYPE is filled in, but HABITAT_SUB_TYPE is empty."),
          one(sv$habitat_pair$only_sub, "HABITAT_TYPE",
              "HABITAT_SUB_TYPE is filled in, but HABITAT_TYPE is empty."))
        pair <- Filter(Negate(is.null), pair)
        if (length(pair)) parts[[length(parts) + 1L]] <- do.call(rbind, pair)
      }
    }
    if (is.null(sv) || is.null(sv$details) || length(sv$details) == 0L) next
    sheet_raw <- sub(paste0("^", identifier, "/"), "", key)

    # Column -> flag-code / severity lookup built from the sheet's flags
    # data frame (one row per checked column).
    col_to_flag <- if (!is.null(sv$flags) && nrow(sv$flags) > 0L) {
      setNames(sv$flags$flag, sv$flags$column)
    } else character(0)
    col_to_sev  <- if (!is.null(sv$flags) && nrow(sv$flags) > 0L) {
      setNames(sv$flags$severity, sv$flags$column)
    } else character(0)

    # Per-sheet rules for LEVELS / BINOMIAL enrichment (when schema is passed).
    sheet_rules <- if (!is.null(schema) && !is.null(schema$rules)) {
      schema$rules[[normalise_colname(sheet_raw)]]
    } else NULL

    for (col_raw in names(sv$details)) {
      det <- sv$details[[col_raw]]
      if (!is.data.frame(det) || nrow(det) == 0L) next

      first_col <- names(det)[1]
      if (identical(first_col, "row")) {
        rows <- suppressWarnings(as.integer(det[[1]]))
      } else {
        sh_data <- dataset_sheets[[sheet_raw]]
        if (is.null(sh_data) || !(first_col %in% names(sh_data))) next
        if (.meta_id_renumbered(sh_data, cleaned_sheets[[sheet_raw]], first_col)) {
          # The key is the META_ID that the clean phase gave the row, 1..N in
          # row order, while the snapshot of the submitted sheet still holds the
          # repeated ids. Matching the key against those ids would therefore
          # drop the keys past the first block of repeated ids and put the rest
          # on the wrong rows.
          rows <- suppressWarnings(as.integer(as.character(det[[1]])))
          rows[!is.na(rows) & (rows < 1L | rows > nrow(sh_data))] <- NA_integer_
        } else {
          rows <- match(as.character(det[[1]]),
                        as.character(sh_data[[first_col]]))
        }
      }

      raw_flag <- col_to_flag[[col_raw]]
      glossary_code <- if (!is.null(raw_flag) &&
                           raw_flag %in% names(.SCHEMA_FLAG_TO_GLOSSARY)) {
        .SCHEMA_FLAG_TO_GLOSSARY[[raw_flag]]
      } else {
        "SCHEMA_TYPE_MISMATCH"
      }
      if (is.na(glossary_code)) next

      severity <- if (!is.null(col_to_sev[[col_raw]])) col_to_sev[[col_raw]]
                  else "MAJOR"

      err_msg <- if ("error" %in% names(det)) as.character(det$error)
                 else rep("Schema check failed", nrow(det))
      val_str <- if (col_raw %in% names(det)) {
        sprintf("'%s'", .quoted_as_submitted(as.character(det[[col_raw]]), rows,
                                              dataset_sheets[[sheet_raw]], col_raw))
      } else rep("", nrow(det))
      # The error text may end in a full stop (e.g., "Should be a number."). It
      # is removed so that the detail reads "Should be a number: 'abc'".
      detail <- ifelse(nzchar(val_str),
                       sprintf("%s: %s", sub("[.]$", "", err_msg), val_str),
                       err_msg)

      # Allowed-values suffix for LEVELS / BINOMIAL violations.
      if (glossary_code == "SCHEMA_LEVELS_VIOLATION" && !is.null(sheet_rules)) {
        rule <- sheet_rules[[normalise_colname(col_raw)]]
        if (!is.null(rule$values) && length(rule$values) > 0L) {
          allowed <- as.character(rule$values)
          n_all <- length(allowed)
          allowed_str <- if (n_all <= 6L) {
            paste(sprintf("'%s'", allowed), collapse = ", ")
          } else {
            # Point curators to the Allowed values tab, where the full
            # list lives, when it's too long to inline.
            sprintf("%s, ... (%d total; see Allowed values tab)",
                    paste(sprintf("'%s'", utils::head(allowed, 3L)),
                          collapse = ", "),
                    n_all)
          }
          detail <- sprintf("%s. Allowed: %s", detail, allowed_str)
        }
        # MICROCLIMATE_MEASUREMENT has a vocabulary that BEXIS extends over
        # time, and new variables that submitters genuinely measured (e.g.,
        # Reference_pressure, Light_intensity) keep arriving before the schema
        # lists them. A note is added to the detail, addressed to the submitter
        # who reads it, that tells them they can ask us to add the variable.
        # This prevents a variable that is genuinely new from being renamed to
        # the nearest listed one.
        if (grepl("MICROCLIMATE.*MEASUREMENT",
                  normalise_colname(col_raw))) {
          detail <- paste0(
            detail,
            " Note: if you measured something that is not on this list yet, ",
            "please do not replace it with the nearest name on the list. ",
            "Contact the MDB team instead, so it can be added."
          )
        }
      }

      keep <- !is.na(rows)
      if (!any(keep)) next
      parts[[length(parts) + 1L]] <- data.frame(
        identifier = identifier,
        sheet      = sheet_raw,
        row        = rows[keep],
        column     = col_raw,
        flag_code  = glossary_code,
        severity   = severity,
        detail     = detail[keep],
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(parts) == 0L) return(.empty_per_row_df())
  do.call(rbind, parts)
}

#' TRUE when the clean phase renumbered the META_IDs of a Metadata sheet
#' (canonicalise_meta_id). That is the case when the ids as submitted (`orig`,
#' the snapshot) contain repeats, and the sheet as validated (`clean`) has the
#' same number of rows and holds the ids 1..N in row order. The clean phase
#' neither drops nor reorders Metadata rows before the renumbering, so a row's
#' new id is its position in the snapshot.
#'
#' FALSE when the renumbering was refused as unsafe (the repeats stay, and the
#' Critical duplicate META_ID finding reports them), when the key column is not
#' META_ID, and when no validated sheet is given.
#' @keywords internal
#' @noRd
.meta_id_renumbered <- function(orig, clean, key_col) {
  if (!identical(normalise_colname(key_col), .MID_COLUMN) ||
      !is.data.frame(orig) || !is.data.frame(clean) ||
      nrow(orig) != nrow(clean) || !(key_col %in% names(clean))) return(FALSE)
  ids <- trimws(as.character(orig[[key_col]]))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  anyDuplicated(ids) > 0L &&
    identical(trimws(as.character(clean[[key_col]])),
              as.character(seq_len(nrow(clean))))
}
