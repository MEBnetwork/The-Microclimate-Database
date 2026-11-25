# =============================================================================
# clean_values.R
#
# Value clean-up steps that run before the validators, one section for each.
# Every section has its own batch function, and phase_clean() in phases.R calls
# them in turn. They change norm$data and write records to the transformations
# log.
#
# canonicalise_geo.R and canonicalise_time.R are separate files because their
# functions are shared by the validators and by the assembly of the submission
# package (assemble_bexis.R).
# =============================================================================


# =============================================================================
# SECTION 1 - CANONICALISE LEVELS (LEVELS / BINOMIAL / HABITAT / SPECIAL)
# =============================================================================

# Rewrites submitter values to the template's canonical forms before schema
# validation runs. This way validate_schema reports only genuine vocabulary
# violations, and not aliases, case variants or decorated forms that were
# already rewritten here. The principle is lenient input, strict canonical
# output. The rewriting is done in the pipeline, not in the tools that explore
# the data after it reaches BEXIS. Every rewrite is recorded in the
# transformations log with record_transformation(), so the submitter can see
# what was changed.
#
# canonicalise_levels_batch() applies three rewrites to each sheet, in this
# order:
#
#   1. HABITAT dot-split (Metadata sheet only). "4.4" becomes HABITAT_TYPE=4 and HABITAT_SUB_TYPE=4, but only when HABITAT_SUB_TYPE is empty. When it is already filled, the value is left for validate_schema to flag. See split_habitat_components().
#
#   2. Special-column rewrites, driven by the .PRE_VALIDATION_REWRITES table (a new rewrite is one new entry). They run before the generic LEVELS rewrite. The table holds these rewrites. The TIMEZONE rewrite turns "EST (UTC-5)" into "EST" only if the abbreviation and the offset agree in timezone_abbrev_offsets.csv. Otherwise the value stays and a per-row flag is recorded in .canonicalise_special_env. The EPSG rewrite turns "EPSG-4326 [WGS84]" and "WGS84" into "4326". The LICENCE rewrite reads a version or another spelling of an accepted licence as that licence. The species-availability rewrites read an answer that promises the data (e.g., "Not yet") as YES. See canonicalise_special_columns().
#
#   3. Schema-driven LEVELS / BINOMIAL rewrite, which matches a value in two ways:
#        a. Directly, after normalise_val(), which ignores capitals and turns spaces into underscores: "Yes", "yes" and "YES" all become "YES".
#        b. Through .LEVEL_ALIASES, which maps a different word to the canonical one, e.g., "Acknowledge" to "ACKNOWLEDGEMENT" or "CC-Zero" to "CC0". Adding an alias is a one-line edit, and the comments in that table give the reason for each entry.
#      See canonicalise_levels() and .canonicalise_one_column().
#
# .canonicalise_special_env stores the per-row flags for the cases where a
# special-column rewrite was considered but refused. per_row_issues.R reads them
# to mark those cells in the review workbook.
#
# The batch function runs in phase_clean() (phases.R), after the load phase has
# stripped the template's instruction rows and before the validation phase, so
# validate_schema sees values that are already canonical.
# =============================================================================


# =============================================================================
# ALIAS TABLE
# =============================================================================
# Each entry maps a canonical value of the schema to a character vector of its
# aliases, that is, other wordings that are rewritten to it. The aliases are
# stored in the form normalise_val() produces: upper case, each run of spaces
# turned into one underscore, and other characters such as "-", "/" and "." left
# as they are. They can then be compared with the normalised submitter values
# without normalising again for every lookup.
#
# To add an alias, append it to the vector of its canonical value. To add a
# canonical value, add a new entry. The canonical value itself stays out of its
# own vector: a direct match is handled separately from an alias match, so the
# transformations log can tell the two apart.
#
# Entries are based on wordings found in submitted data.
#   - ACKNOWLEDGE -> ACKNOWLEDGEMENT (STATUS_TIMESERIES, STATUS_SPECIES_DATA): "Acknowledge" is a different word from "ACKNOWLEDGEMENT", but is accepted as an alias.
#   - CC-Zero -> CC0 (LICENCE): both names are the same Creative Commons "Zero" licence. CC0 is the canonical form, as in the template's own instruction text ("Open Access: CC0") and in the LICENCE list of columns_v3.xlsx. CC-Zero stays as an alias.
#   - CC-YB -> CC-BY (LICENCE): a letter-transposition typo.
#   - SHIELD / NO SHIELD -> YES / NO (SENSOR_SHIELDING) and SOIL_WATER_CONTENT -> SOIL_MOISTURE (MICROCLIMATE_MEASUREMENT): see the comments at those entries.
#
# Deliberately not included:
#   - "ACK". It is a plausible short form, but no submitter has used it, and aliases are not invented. A value that matches neither a canonical value nor an alias goes on to validate_schema, which reports it as a violation, so the submitter decides. New aliases are added only after they have been seen in submitted data and agreed with the BEXIS team.
#   - Broad additions of aliases for Logger_brand, Unit, Timezone and further MICROCLIMATE_MEASUREMENT wordings. They wait for the expansion of the vocabulary in columns_v3.xlsx, which may turn some of them into missing canonical values rather than aliases, and are to be reviewed again after it.
.LEVEL_ALIASES <- list(
  ACKNOWLEDGEMENT   = c("ACKNOWLEDGE"),
  # LICENCE: the canonical forms are Creative Commons identifiers. CC0 is the
  # canonical form because the template's own instruction text ("Open Access:
  # CC0 ... credit CC-BY") and the Creative Commons standard use it, and so does
  # the LICENCE list in columns_v3.xlsx. "CC-Zero" is the same licence and is
  # kept as an alias, so that earlier submissions still match. "CC-YB" is a
  # letter-transposition typo for CC-BY.
  CC0               = c("CC-ZERO"),
  `CC-BY`           = c("CC-YB"),
  # SENSOR_SHIELDING is a YES/NO column. "SHIELD" (a shield was used) is read as
  # YES and "NO SHIELD" as NO; capitals do not matter, because normalise_val()
  # ignores them. This is safe because a dataset that has both "shield" and "no
  # shield" shows that they are the yes and no markers. The descriptive values
  # (WRAPPED_IN_PARAFILM, UNDER_SHRUB, PLACED_IN_A_SOIL) belong in the separate
  # SENSOR_SHIELDING_TYPE column and are deliberately not mapped here. The table
  # is keyed by the canonical value, not by column, so these two aliases apply
  # to every column whose allowed values are YES/NO, not only to
  # SENSOR_SHIELDING.
  YES               = c("SHIELD"),
  NO                = c("NO_SHIELD"),
  # "RH" is read as RELATIVE_HUMIDITY, and so are the longer spellings "Rel.
  # Humidity" and "Rel. Hum.". Submitters write "RH"; the two longer spellings
  # have not been seen yet but are obvious extensions. Aliases are stored as
  # normalise_val() writes them (upper case, spaces turned into underscores).
  # Dots stay, so "Rel. Humidity" matches "REL._HUMIDITY" and "Rel. Hum."
  # matches "REL._HUM.".
  RELATIVE_HUMIDITY = c("RH", "REL._HUMIDITY", "REL._HUM."),
  # Wordings that submitters use for the MICROCLIMATE_MEASUREMENT levels in
  # columns_v3.xlsx, in the form normalise_val() produces. A wording that
  # differs from a level only in capitals or spaces, e.g., "Wind speed" for
  # WIND_SPEED, is matched directly and needs no alias.
  DEW_POINT         = c("DEW_POINT_TEMPERATURE"),
  PRECIPITATION     = c("RAINFALL"),
  # "Incident radiation" is incoming solar radiation, the same quantity for a
  # microclimate measurement, so it is read as SOLAR_RADIATION, like the typo
  # "Soil radiation". columns_v3.xlsx is not changed for this, and the unit is
  # still checked against W/m2.
  SOLAR_RADIATION   = c("SOIL_RADIATION", "INCIDENT_RADIATION"),
  # "Soil water content" is synonymous with soil moisture; its unit should be
  # m3/m3 or % (validated separately, not here).
  SOIL_MOISTURE     = c("SOIL_WATER_CONTENT"),
  # Units written without a slash or with a superscript digit. These are the
  # same physical unit, only written differently: "m3m3" and "m³/m³" map to
  # m3/m3, "Wm2" and "W/m²" map to W/m2, and "ms" maps to m/s. "ms" is read as
  # metres per second because it has only been used for wind and gust speed,
  # never for milliseconds.
  # The aliases are written in their normalised form (upper case, as
  # normalise_val makes them). In the code, the superscripts are written as the
  # escapes ³ and ², and tests/testthat/test-alias-adjusted.R checks that all
  # five spellings are in the table.
  `m3/m3`           = c("M3M3", "M\u00b3/M\u00b3"),
  `W/m2`            = c("WM2", "W/M\u00b2"),
  `m/s`             = c("MS"),
  # The raw-count unit, written in three other ways ("Count_Count",
  # "CountTDTunits" and "raw"). All three appear on SOIL_MOISTURE rows that
  # carry the uncalibrated TDT/TDR count that a TMS-4 and similar loggers
  # report, which the schema already knows as "Count", so only the label
  # differs. Without these aliases, each spelling would be a CRITICAL
  # SCHEMA_LEVELS_VIOLATION (a value that is not in the column's list of allowed
  # values), which would block every sensor that uses one over a unit spelling.
  # Like every alias in this table, these apply to any UNIT cell: "raw" on a
  # temperature row also becomes Count, and is then caught by
  # MC_UNIT_MEASUREMENT_MISMATCH. test-unit-measurement.R checks each spelling
  # with mdb_explain (single-value rules only).
  #
  # "-" is deliberately not included, although many sensors use it. A dash says
  # there is no unit rather than naming one, so mapping it to Count would invent
  # a claim about the data. It stays a levels violation, which is the right
  # outcome: the submitter has to say what unit the measurements are in.
  `Count`           = c("COUNT_COUNT", "COUNTTDTUNITS", "RAW")
)


# =============================================================================
# SEPARATOR NORMALISATION (for multi-role LEVELS values)
# =============================================================================
# STATUS_TIMESERIES and STATUS_SPECIES_DATA in columns_v3.xlsx list the
# combinations of the roles CO-AUTHOR, CONTACT and OWNER, in every order, as
# separate allowed values with "/" between the roles (e.g.,
# "CO-AUTHOR/CONTACT/OWNER" and "OWNER/CONTACT/CO-AUTHOR").
#
# Submitters sometimes write a comma instead ("Owner, Contact") or put spaces
# around the slash ("Owner / Contact"). Plain normalise_val() would not match
# these to the allowed value, because it keeps commas as they are and turns
# spaces into underscores.
#
# This helper turns a comma or a slash, with any spaces around it, into a plain
# "/". It is applied to both the submitter's value and the allowed values before
# normalise_val() runs, so comma-separated and slash-separated entries compare
# as equal. A value with a slash and no spaces around it, such as the unit
# "m/s", comes out unchanged.
.normalise_separators <- function(x) {
  # Treat "," and "/" (possibly wrapped in whitespace) as equivalent
  # role-separator characters. Collapse them to a single "/".
  gsub("\\s*[,/]\\s*", "/", as.character(x))
}


# =============================================================================
# ALIAS REWRITES: STANDARDISED OR ADJUSTED
# =============================================================================
# A value read through .LEVEL_ALIASES is written in the template's form, and its
# transformation record says "via alias match". Two kinds of rewrite share that
# note:
#   - Standardised: only how the value is written changes (capitals, spaces,
#     underscores, slashes, superscripts): "m3/m3" for "m\u00b3/m\u00b3", "m/s" for "MS".
#     It stays on the Transformations tab alone.
#   - Adjusted: another word is read as the template's word ("Incident radiation"
#     as SOLAR_RADIATION). It is also the Adjusted finding SCHEMA_ALIAS_ADJUSTED,
#     routed from the records by .route_alias_adjustments (translate_errors.R).
# Lower-case both, map the superscripts 2 and 3 to the digits, drop everything
# that is not a letter or a digit; equal means standardised. The case-only
# ("direct") path never gets the finding: its note says "case match".
# The same rule applies to the three column rewrites that run BEFORE the alias
# table, in .PRE_VALIDATION_REWRITES: LICENCE_ACCEPTED_FORMS ("CC-BY 4.0" and
# "CC-Zero" are another word, "CC BY" and "cc-by" only another way of writing
# it) and the "promised" species answers ("Not yet" as YES). Each is flagged
# `alias_finding = TRUE` in the table; their transformation records (stage
# "canonicalise_special") are routed into the same finding by
# .route_alias_adjustments, and what the rewrites do is unchanged.

# The part of an alias record's note that marks the alias path.
.ALIAS_NOTE_MARK <- "via alias match"

#' Reduces a value to its letters and digits in lower case, with the
#' superscripts 2 and 3 as plain digits. This is what is left when only the way
#' the value is written is ignored.
#' @param x Character vector.
#' @return Character vector; NA stays NA.
#' @keywords internal
#' @noRd
.alias_word_key <- function(x) {
  x <- tolower(enc2utf8(as.character(x)))
  x <- chartr("\u00b2\u00b3", "23", x)
  gsub("[^\\p{L}\\p{N}]", "", x, perl = TRUE)
}

#' TRUE where an alias rewrite reads another word (the Adjusted finding), FALSE
#' where it only changes how the value is written (standardised).
#' @param original  The value as sent.
#' @param canonical The template's value it was written as.
#' @keywords internal
#' @noRd
.alias_is_adjusted <- function(original, canonical) {
  a <- .alias_word_key(original)
  b <- .alias_word_key(canonical)
  !is.na(a) & !is.na(b) & a != b
}

#' The entries of .PRE_VALIDATION_REWRITES that are marked `alias_finding`
#' (LICENCE_ACCEPTED_FORMS, SPECIES_COMPOSITION_PROMISED,
#' SPECIES_TRAIT_PROMISED). When such a rewrite reads a value as another word,
#' it also gives the Adjusted finding SCHEMA_ALIAS_ADJUSTED.
#' @return A data.frame with one row for each, in table order: `sheet` and
#'   `column` (upper-case), and `card_note`, the sentence the card adds after the
#'   rewrites of that column (`adjusted_note`; NA for none).
#' @keywords internal
#' @noRd
.alias_special_rules <- function() {
  flagged <- Filter(function(r) isTRUE(r$alias_finding), .PRE_VALIDATION_REWRITES)
  data.frame(
    sheet     = vapply(flagged, function(r) toupper(r$sheet_match), ""),
    column    = vapply(flagged, function(r) toupper(r$column_match), ""),
    card_note = vapply(flagged, function(r) r$adjusted_note %||% NA_character_, ""),
    stringsAsFactors = FALSE, row.names = NULL)
}

#' For each transformation record, the row of .alias_special_rules() whose
#' rewrite wrote it (stage "canonicalise_special", on that rule's sheet and
#' column), or NA for any other record: the licence and species rewrites are
#' found, the TIMEZONE and EPSG ones are not.
#' @param tx Transformation records (get_transformations()).
#' @return Integer vector, one element for each record.
#' @keywords internal
#' @noRd
.alias_special_rule_of <- function(tx) {
  if (!is.data.frame(tx) || !nrow(tx)) return(integer(0))
  rules <- .alias_special_rules()
  i <- match(paste(toupper(as.character(tx$sheet)), toupper(as.character(tx$column)), sep = "\r"),
             paste(rules$sheet, rules$column, sep = "\r"))
  i[is.na(tx$stage) | tx$stage != "canonicalise_special"] <- NA_integer_
  i
}


# =============================================================================
# CORE: per-sheet canonicalisation
# =============================================================================

#' Canonicalise the LEVELS / BINOMIAL columns of a single data.frame.
#'
#' Every LEVELS or BINOMIAL column that is in `df` and has a rule in the schema
#' for `sheet_name` has its values rewritten to the canonical form. A value is
#' matched in two ways:
#'   1. Directly, after normalise_val(), which ignores capitals and turns spaces into underscores: "Yes", "yes" and "YES" all become "YES".
#'   2. Through .LEVEL_ALIASES, which maps a different word to the canonical one, e.g., "Acknowledge" to "ACKNOWLEDGEMENT".
#' A value that matches neither way is left untouched, and validate_schema's
#' check_levels() reports it as a SCHEMA_LEVELS_VIOLATION (its severity is set
#' per column in the schema).
#'
#' @param df          A data.frame (one structural sheet - Metadata, People,
#'                    Vegetation metadata/data, Species details).
#' @param sheet_name  Sheet name as it appears in columns_v3.xlsx (e.g.
#'   "Metadata"). Normalised internally before lookup.
#' @param schema      A schema object from parse_schema() (validate_schema.R).
#' @param identifier  Dataset identifier (for transformation log records).
#' @return            The data.frame with canonicalised LEVELS values.
#' @noRd
canonicalise_levels <- function(df, sheet_name, schema,
                                identifier = "unknown") {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(df)
  if (is.null(schema) || is.null(schema$rules))            return(df)

  sheet_norm <- normalise_colname(sheet_name)
  rules      <- schema$rules[[sheet_norm]]
  if (is.null(rules) || length(rules) == 0L)               return(df)

  # Walk every column-rule for this sheet; only LEVELS / BINOMIAL apply.
  # Other types (RANGE, NUMERIC, EMAIL, ORCID, DOI, YEAR, NO_CONTROL) are
  # left to validate_schema; they're not "vocabulary" rewrites.
  for (col_norm in names(rules)) {
    rule <- rules[[col_norm]]
    if (!(rule$type %in% c("LEVELS", "BINOMIAL"))) next

    # Find the data column for this rule. First try the schema's own spelling of
    # the name (rule$col_raw). Then try the one column whose normalised name
    # matches, so a column that the submitter spelled differently (e.g., with
    # spaces instead of underscores) is still found.
    target_col <- if (rule$col_raw %in% names(df)) {
      rule$col_raw
    } else {
      hit <- which(normalise_colname(names(df)) == col_norm)
      if (length(hit) == 1L) names(df)[hit] else NULL
    }
    if (is.null(target_col)) next  # column absent from this submission

    canonical_values <- rule$values
    if (length(canonical_values) == 0L) next

    df[[target_col]] <- .canonicalise_one_column(
      values        = df[[target_col]],
      canonical     = canonical_values,
      sheet         = sheet_name,
      column        = target_col,
      identifier    = identifier,
      alias_table   = .LEVEL_ALIASES
    )
  }
  df
}


# -----------------------------------------------------------------------------
# Internal: rewrite a single column's values + emit transformation records.
# -----------------------------------------------------------------------------

#' @keywords internal
#' @noRd
.canonicalise_one_column <- function(values, canonical, sheet, column,
                                     identifier, alias_table) {
  if (length(values) == 0L) return(values)

  # The allowed values are normalised once for comparing, and their original
  # spellings are kept to write back. .normalise_separators() runs first, so
  # that a role combination such as "OWNER/CONTACT" matches whether the
  # submitter wrote it with "/" or ",".
  canonical <- as.character(canonical)
  canon_norm <- normalise_val(.normalise_separators(canonical))

  vals_chr <- as.character(values)
  vals_norm <- normalise_val(.normalise_separators(vals_chr))

  # NA values are skipped and passed through unchanged. This is different from a
  # value the code tried to rewrite to an allowed value and could not: such a
  # value is left as it is (no rewrite, no record), so that validate_schema can
  # report it.
  na_mask <- is.na(vals_chr)

  # Each non-NA value is compared with the allowed values and then with the
  # aliases. new_vals starts as a copy of the original values and changes only
  # where a match is found. match_kind records which kind of match it was, or
  # "no_match".
  new_vals <- vals_chr  # default: keep original
  match_kind <- character(length(vals_chr))
  match_kind[na_mask] <- "na_input"

  for (i in which(!na_mask)) {
    v_norm <- vals_norm[i]
    # Direct case/space match against the canonical set.
    direct_idx <- match(v_norm, canon_norm)
    if (!is.na(direct_idx)) {
      new_vals[i]    <- canonical[direct_idx]
      match_kind[i]  <- "direct"
      next
    }
    # Alias match. Iterate over canonicals and see which one claims this
    # value as an alias. Aliases are pre-normalised in .LEVEL_ALIASES.
    matched_via_alias <- FALSE
    for (canon_value in canonical) {
      aliases <- alias_table[[canon_value]]
      if (is.null(aliases)) next
      if (v_norm %in% aliases) {
        new_vals[i]    <- canon_value
        match_kind[i]  <- "alias"
        matched_via_alias <- TRUE
        break
      }
    }
    if (!matched_via_alias) match_kind[i] <- "no_match"
  }

  # Aggregate into transformation records: one record per
  # (original -> canonical) pair, with n_affected and a sample of indices.
  # Records emitted only when the rewrite actually changed the value;
  # "v == canonical already" cases (e.g. submitter wrote "YES") produce
  # no record, since nothing was changed.
  if (exists("record_transformation", mode = "function")) {
    rewrote_mask <- !na_mask &
                    match_kind %in% c("direct", "alias") &
                    vals_chr != new_vals
    if (any(rewrote_mask)) {
      # Group by the (original, canonical) pair so curators see one row
      # per rewrite kind rather than one row per submitter row.
      pair_key <- paste(vals_chr, "->", new_vals)
      unique_pairs <- unique(pair_key[rewrote_mask])
      for (pk in unique_pairs) {
        mask <- rewrote_mask & pair_key == pk
        idx <- which(mask)
        sample_str <- .format_row_index_sample(idx)
        # Note string distinguishes the two match paths.
        kind_label <- if (any(match_kind[mask] == "alias")) "alias" else "case"
        record_transformation(
          identifier = identifier,
          stage      = "canonicalise_levels",
          kind       = "canonicalise",
          sheet      = sheet,
          column     = column,
          original   = vals_chr[idx[1]],
          canonical  = new_vals[idx[1]],
          n_affected = length(idx),
          sample     = sample_str,
          note       = sprintf(
            "rewrote %d row(s) via %s match to canonical schema form",
            length(idx), kind_label
          )
        )
      }
    }
  }

  new_vals
}


# =============================================================================
# HABITAT dot-split (pre-canonicalisation)
# =============================================================================
# The schema has HABITAT_TYPE (LEVELS 1-18) and HABITAT_SUB_TYPE (LEVELS 1-18)
# as two separate columns coded as whole numbers. A submitter sometimes writes
# both in HABITAT_TYPE as "habitat.subhabitat", e.g., "4.4" for HABITAT_TYPE 4
# and HABITAT_SUB_TYPE 4. The dot is a separator, not a decimal point.
#
# A row is split only when HABITAT_SUB_TYPE is empty. If it is already filled
# (whether or not it agrees with the dot-encoded value), the value stays in
# HABITAT_TYPE and validate_schema reports it as an invalid LEVELS value,
# because an automatic split could overwrite what the submitter meant.
#
# The same pattern also matches a float artefact such as "4.4000000000000004",
# which appears when readxl reads a number cell as a double and the value is
# written out in full. With an empty HABITAT_SUB_TYPE it is split too, and
# HABITAT_SUB_TYPE becomes 4000000000000004, which is not an allowed value, so
# validate_schema reports it.

#' Split dot-encoded HABITAT_TYPE values into HABITAT_TYPE + HABITAT_SUB_TYPE.
#'
#' Only acts on rows where (a) HABITAT_TYPE value matches
#' \code{"^\\d+\\.\\d+$"} (both sides integer) AND (b) HABITAT_SUB_TYPE
#' is currently NA or empty-string in the same row. Conflicts and
#' non-dot-encoded values flow through untouched for validate_schema
#' to surface.
#'
#' @param df         METADATA data.frame.
#' @param identifier Dataset identifier (for transformation records).
#' @return           df with split applied where safe.
#' @noRd
split_habitat_components <- function(df, identifier = "unknown") {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(df)
  if (!all(c("HABITAT_TYPE", "HABITAT_SUB_TYPE") %in% names(df))) return(df)

  dot_re <- "^\\s*[0-9]+\\.[0-9]+\\s*$"
  ht <- as.character(df$HABITAT_TYPE)
  hs <- as.character(df$HABITAT_SUB_TYPE)

  # Rows eligible for split: TYPE is dot-encoded AND SUB_TYPE is empty/NA.
  sub_empty  <- is.na(hs) | !nzchar(trimws(hs))
  dot_typed  <- !is.na(ht) & grepl(dot_re, ht)
  split_mask <- dot_typed & sub_empty

  if (any(split_mask)) {
    # Parse the dot-encoded values. `strsplit` keeps the two sides as
    # character; we then stash each half in its column. Values stay as
    # strings to match the schema's LEVELS-as-strings convention.
    parts <- strsplit(trimws(ht[split_mask]), ".", fixed = TRUE)
    type_vals <- vapply(parts, `[`, character(1), 1L)
    sub_vals  <- vapply(parts, `[`, character(1), 2L)

    df$HABITAT_TYPE[split_mask]     <- type_vals
    df$HABITAT_SUB_TYPE[split_mask] <- sub_vals

    if (exists("record_transformation", mode = "function")) {
      # Aggregate by (original -> canonical) pair for compact records.
      pair_key <- paste0(ht[split_mask], " -> ", type_vals, " + ", sub_vals)
      for (pk in unique(pair_key)) {
        mask_in_split <- pair_key == pk
        global_idx <- which(split_mask)[mask_in_split]
        sample_str <- .format_row_index_sample(global_idx)
        # Use the first instance of the pair as the record template.
        first_idx <- global_idx[1]
        original_val <- ht[first_idx]
        record_transformation(
          identifier = identifier,
          stage      = "split_habitat",
          kind       = "split",
          sheet      = "METADATA",
          column     = "HABITAT_TYPE",
          original   = original_val,
          canonical  = sprintf("TYPE=%s; SUB_TYPE=%s",
                               df$HABITAT_TYPE[first_idx],
                               df$HABITAT_SUB_TYPE[first_idx]),
          n_affected = length(global_idx),
          sample     = sample_str,
          note       = paste0(
            "split dot-encoded HABITAT_TYPE into TYPE + SUB_TYPE (",
            "HABITAT_SUB_TYPE was empty in these rows, so the split is safe)"
          )
        )
      }
    }
  }

  # Rows where TYPE has a dot and SUB_TYPE is already filled are left as they
  # are, so validate_schema reports "4.4" as an invalid LEVELS value. The
  # transformations log also records that these rows were not split, so the
  # curator sees this explicitly and does not have to wonder why the split did
  # not happen.
  conflict_mask <- dot_typed & !sub_empty
  if (any(conflict_mask) &&
      exists("record_transformation", mode = "function")) {
    conflict_idx <- which(conflict_mask)
    sample_str <- .format_row_index_sample(conflict_idx)
    # Emit a single summary record (no actual data change). Intentionally
    # one record for all conflicting rows combined - validate_schema will
    # flag each row individually, so no per-row transformation record
    # duplicates that information.
    record_transformation(
      identifier = identifier,
      stage      = "split_habitat",
      kind       = "split",   # reused; the note makes intent clear
      sheet      = "METADATA",
      column     = "HABITAT_TYPE",
      original   = NA_character_,
      canonical  = NA_character_,
      n_affected = length(conflict_idx),
      sample     = sample_str,
      # Read by the submitter (PDF section 5, the workbook's Transformations
      # tab), so in their words, with no module name or severity in capitals.
      note       = paste0(
        length(conflict_idx), " row(s) have a combined HABITAT_TYPE ",
        "(such as 4.4) and a HABITAT_SUB_TYPE as well, so they were not ",
        "split. The HABITAT_TYPE value is listed as a finding."
      )
    )
  }

  df
}


# =============================================================================
# CROSS-REFERENCE STATE - for canonicalise_special findings
# =============================================================================
# A session-wide environment, like .transform_env in transformation_log.R and
# .geo_env in validate_geo.R. It holds one per-row flag record for each value
# that canonicalise_special_columns() refused to rewrite, e.g., a TIMEZONE whose
# abbreviation and offset disagree. .per_row_from_canonicalise_special() in
# per_row_issues.R reads the records when the review workbook is built.
# phase_clean() empties the flags at the start of each run, and
# flush_canonicalise_special() removes the flags of one dataset.
.canonicalise_special_env <- new.env(parent = emptyenv())
.canonicalise_special_env$flags <- list()  # named list keyed by identifier

#' Append a per-row cross-reference flag to .canonicalise_special_env.
#' The flags are stored as a list of single-row records, not as a growing
#' data.frame that would be rebuilt with rbind() for every flag. This is the
#' same pattern as `.transform_env$records[[id]]`.
#' get_canonicalise_special_flags() turns the list into one data.frame when it
#' is needed.
#' @keywords internal
#' @noRd
.record_special_flag <- function(identifier, sheet, row, column,
                                  flag_code, severity, detail) {
  if (!exists("flags", envir = .canonicalise_special_env)) {
    .canonicalise_special_env$flags <- list()
  }
  rec <- list(
    sheet     = as.character(sheet),
    row       = as.integer(row),
    column    = as.character(column),
    flag_code = as.character(flag_code),
    severity  = as.character(severity),
    detail    = as.character(detail)
  )
  prior <- .canonicalise_special_env$flags[[identifier]]
  .canonicalise_special_env$flags[[identifier]] <- c(prior, list(rec))
  invisible(NULL)
}

#' Get the per-row flag table for one dataset, or an empty data.frame if it has
#' none.
#' Builds the table from the stored list of records, one column at a time.
#' Used by per_row_issues.R.
#' @noRd
get_canonicalise_special_flags <- function(identifier) {
  recs <- .canonicalise_special_env$flags[[identifier]]
  if (is.null(recs) || length(recs) == 0L) {
    return(data.frame(sheet = character(0), row = integer(0),
                      column = character(0), flag_code = character(0),
                      severity = character(0), detail = character(0),
                      stringsAsFactors = FALSE))
  }
  # Column-major reconstruction avoids per-row data.frame creation.
  data.frame(
    sheet     = vapply(recs, `[[`, character(1), "sheet"),
    row       = vapply(recs, `[[`, integer(1),   "row"),
    column    = vapply(recs, `[[`, character(1), "column"),
    flag_code = vapply(recs, `[[`, character(1), "flag_code"),
    severity  = vapply(recs, `[[`, character(1), "severity"),
    detail    = vapply(recs, `[[`, character(1), "detail"),
    stringsAsFactors = FALSE
  )
}

#' Reset per-dataset accumulator. Mirrors flush_transformations().
#' @noRd
flush_canonicalise_special <- function(identifier) {
  if (identifier %in% names(.canonicalise_special_env$flags)) {
    .canonicalise_special_env$flags[[identifier]] <- NULL
  }
  invisible(NULL)
}


# =============================================================================
# TIMEZONE abbrev -> UTC offset map (loaded from CSV)
# =============================================================================
# The abbreviations and their offsets come from
# inst/report/assets/timezone_abbrev_offsets.csv. The columns abbrev and
# offset_hours are used; the optional notes column gives the full name of each
# abbreviation and notes an ambiguity where there is one (e.g., CST). The table
# is loaded once per session and cached in `.canonicalise_special_env$tz_map`.
# This is a named numeric vector with the abbreviations as names and the offsets
# in hours as doubles, so half-hour and quarter-hour offsets work (e.g., ACDT is
# +10.5 and CHAST is +12.75).
#
# The data is in a CSV rather than in an R table so that it can be reviewed and
# extended without touching the R code.
.load_timezone_abbrev_map <- function(path = NULL) {
  if (!is.null(.canonicalise_special_env$tz_map)) {
    return(.canonicalise_special_env$tz_map)
  }
  if (is.null(path)) {
    # Look for the file in the installed package first, then in an assets folder
    # under the working directory. See .mebr_find_asset().
    candidates <- c(
      file.path("assets", "timezone_abbrev_offsets.csv")
    )
    path <- .mebr_find_asset("timezone_abbrev_offsets.csv", candidates)
    if (is.na(path)) {
      warning("[canonicalise_special] timezone_abbrev_offsets.csv not found; ",
              "TIMEZONE cross-reference will treat all abbreviations as ",
              "unverifiable (conservative fallback).")
      .canonicalise_special_env$tz_map <- setNames(numeric(0), character(0))
      return(.canonicalise_special_env$tz_map)
    }
  }
  csv <- utils::read.csv(path, stringsAsFactors = FALSE)
  if (!all(c("abbrev", "offset_hours") %in% names(csv))) {
    stop("[canonicalise_special] CSV missing required columns abbrev / offset_hours")
  }
  m <- setNames(as.numeric(csv$offset_hours), toupper(trimws(csv$abbrev)))
  .canonicalise_special_env$tz_map <- m
  m
}

#' Parse a "UTC+N" / "UTC-N" / "UTC+N:MM" string into hours as numeric.
#' Returns NA_real_ if not parseable. Whitespace tolerant.
#' @keywords internal
#' @noRd
.parse_utc_offset <- function(x) {
  if (is.na(x)) return(NA_real_)
  s <- trimws(as.character(x))
  re <- "^UTC\\s*([+-])\\s*([0-9]+)(?:\\s*[:\\.]\\s*([0-9]+))?$"
  m <- regmatches(s, regexec(re, s, perl = TRUE, ignore.case = TRUE))[[1]]
  if (length(m) < 3L) {
    # Bare "UTC" without offset == 0
    if (toupper(s) == "UTC") return(0)
    return(NA_real_)
  }
  sign  <- if (m[2] == "-") -1 else 1
  hours <- suppressWarnings(as.numeric(m[3]))
  mins  <- if (length(m) >= 4L && nzchar(m[4])) {
    suppressWarnings(as.numeric(m[4]))
  } else 0
  if (is.na(hours) || is.na(mins)) return(NA_real_)
  sign * (hours + mins / 60)
}


# =============================================================================
# SPECIAL-COLUMN PRE-VALIDATION REWRITES (non-LEVELS / non-schema-driven)
# =============================================================================
# Some submitter values do not break a LEVELS rule in the schema sense; they are
# decorated forms of a value that is otherwise valid. Examples:
#
#   TIMEZONE  "EST (UTC-5)"          -> "EST"
#   EPSG      "EPSG-4326 [WGS84]"    -> "4326"
#   EPSG      "WGS84" (or "WGS 84")  -> "4326"
#   EPSG      "EPSG-4326"            -> "4326"
#
# These do not fit .LEVEL_ALIASES because:
#   1. EPSG is RANGE-typed, not LEVELS, so the alias path skips it.
#   2. The decoration follows a pattern ("strip the parentheses", "strip the EPSG prefix") and cannot be listed value by value.
#
# A new rewrite is added to the table below as one entry, with a `transform`
# function that takes a character vector and returns the rewritten character
# vector. As for .LEVEL_ALIASES, every entry cites a case seen in submitted
# data, plus a reason for any variant that was inferred but not seen.
#
# A `transform` must:
#   - return a vector of the same length as its input
#   - keep NA where the input is NA
#   - be idempotent (transform(transform(x)) equals transform(x)), so that running the pipeline again does not rewrite values twice
#
# Deliberately not included:
#   - A general mapping from CRS names (NAD83, ETRS89, OSGB36, ...) to EPSG codes. Each of these names stands for several EPSG codes, depending on zone or realisation, so a mapping risks a wrong code that nobody notices. Only WGS84 to 4326 is unambiguous enough to map without a curator decision.
#   - Full TIMEZONE names ("Eastern Standard Time" to "EST"). Which full names are common enough to treat as aliases is a judgement that has not been made yet.

# The sentence that the Adjusted finding adds to its line about a species
# promise such as "Not yet" being read as YES, e.g., "We read 'Not yet' as YES
# (3 rows): YES records that the data exists; it does not claim the data has
# been sent." It is defined before the table because the table uses it.
#' @noRd
.SPECIES_PROMISED_CARD_NOTE <-
  "YES records that the data exists; it does not claim the data has been sent."

#' Checks one TIMEZONE cell of the form "<abbreviation> (UTC+N)" or
#' "<abbreviation> [UTC+N]" against the table of verified abbreviations. This is
#' the decision of TIMEZONE_PARENS_STRIP, kept as a separate function so that
#' the Your file tab words its findings from the same result.
#' @param val    One cell.
#' @param tz_map The abbreviation -> offset table (.load_timezone_abbrev_map).
#' @return list(status, abbrev, parens, expected, observed). `status` is "none" (not
#'   the bracket form), "consistent" (both halves verified and the offsets agree),
#'   "inconsistent" (both verified, the offsets differ), "unknown_abbrev" (the
#'   abbreviation is not in the table) or "unreadable_parens" (the brackets do not
#'   read as a UTC offset). `expected` is the table's offset, `observed` the brackets'.
#' @keywords internal
#' @noRd
.tz_parens_check <- function(val, tz_map = .load_timezone_abbrev_map()) {
  none <- list(status = "none", abbrev = NA_character_, parens = NA_character_,
               expected = NA_real_, observed = NA_real_)
  if (length(val) != 1L || is.na(val)) return(none)
  re <- "^\\s*([^()\\[\\]]+?)\\s*[\\(\\[]([^)\\]]*)[\\)\\]]\\s*$"
  mm <- regmatches(val, regexec(re, val, perl = TRUE))[[1]]
  if (length(mm) < 3L) return(none)
  abbrev_half <- trimws(mm[2])
  parens_half <- trimws(mm[3])
  if (!nzchar(abbrev_half)) return(none)
  abbrev_key <- toupper(abbrev_half)
  observed_offset <- .parse_utc_offset(parens_half)
  out <- list(status = NA_character_, abbrev = abbrev_half, parens = parens_half,
              expected = NA_real_, observed = observed_offset)
  if (abbrev_key %in% names(tz_map) && !is.na(observed_offset)) {
    out$expected <- tz_map[[abbrev_key]]
    out$status <- if (isTRUE(abs(out$expected - observed_offset) < 0.01)) "consistent"
                  else "inconsistent"
  } else if (!(abbrev_key %in% names(tz_map))) {
    out$status <- "unknown_abbrev"
  } else {
    out$status <- "unreadable_parens"
  }
  out
}

.PRE_VALIDATION_REWRITES <- list(

  TIMEZONE_PARENS_STRIP = list(
    sheet_match  = "METADATA",
    column_match = "TIMEZONE",
    # For each cell of the form "<abbrev> (UTC±N)" or "<abbrev> [UTC±N]",
    # .tz_parens_check() reads both halves against the table from
    # .load_timezone_abbrev_map(), and the cell is handled by the result:
    #   - Both halves verified and the offsets agree: the brackets are stripped silently.
    #   - Both halves verified but the offsets differ: the cell is left unchanged and TIMEZONE_CROSS_REFERENCE_INCONSISTENT is recorded. validate_schema's LEVELS check reports the cell too, because the unstripped value is not among the 335 allowed TIMEZONE values.
    #   - The abbreviation is not in the table, or the brackets do not hold a UTC offset: the cell is left unchanged (the safe choice) and TIMEZONE_CROSS_REFERENCE_UNVERIFIABLE is recorded.
    # Leaving a cell unchanged keeps the `transform` contract (same length, NA
    # kept, idempotent), and so does stripping a consistent cell, which is
    # itself idempotent.
    transform = function(vals, identifier = NULL, sheet_name = NULL,
                         column_name = NULL) {
      if (length(vals) == 0L) return(vals)
      tz_map <- .load_timezone_abbrev_map()
      out <- vals
      for (i in seq_along(vals)) {
        if (is.na(vals[i])) next
        # .tz_parens_check() reads the cell. The Your file tab calls it too, to
        # word its finding from the same reading.
        z <- .tz_parens_check(vals[i], tz_map)
        if (identical(z$status, "none")) next  # no parens form; nothing to do
        abbrev_half <- z$abbrev
        parens_half <- z$parens
        abbrev_key <- toupper(abbrev_half)
        observed_offset <- z$observed

        # Decision matrix
        if (z$status %in% c("consistent", "inconsistent")) {
          expected <- z$expected
          if (identical(z$status, "consistent")) {
            # Verified consistent -> strip
            out[i] <- abbrev_half
          } else {
            # Verified inconsistent -> refuse + flag (if context provided)
            if (!is.null(identifier)) {
              .record_special_flag(
                identifier = identifier,
                sheet      = sheet_name %||% NA_character_,
                row        = i,
                column     = column_name %||% NA_character_,
                flag_code  = "TIMEZONE_CROSS_REFERENCE_INCONSISTENT",
                severity   = "MAJOR",
                detail     = sprintf(
                  "TIMEZONE '%s': abbreviation '%s' is UTC%+g but parens claim UTC%+g. Auto-canonicalisation refused.",
                  vals[i], abbrev_half, expected, observed_offset)
              )
            }
            # leave out[i] = vals[i]
          }
        } else {
          # Unverifiable (abbrev unknown OR parens not UTC offset) -> refuse + flag
          if (!is.null(identifier)) {
            reason <- if (!(abbrev_key %in% names(tz_map))) {
              sprintf("abbreviation '%s' not in verified abbrev->offset map",
                      abbrev_half)
            } else {
              sprintf("parens content '%s' not parseable as UTC offset",
                      parens_half)
            }
            .record_special_flag(
              identifier = identifier,
              sheet      = sheet_name %||% NA_character_,
              row        = i,
              column     = column_name %||% NA_character_,
              flag_code  = "TIMEZONE_CROSS_REFERENCE_UNVERIFIABLE",
              severity   = "MAJOR",
              detail     = sprintf(
                "TIMEZONE '%s': %s. Auto-canonicalisation refused (conservative cross-reference policy).",
                vals[i], reason)
            )
          }
          # leave out[i] = vals[i]
        }
      }
      out
    },
    # This is the note recorded with each rewrite, which the submitter reads
    # (PDF section 5, the workbook's Transformations tab). The rule itself: the
    # abbreviation must be in assets/timezone_abbrev_offsets.csv and its offset
    # must agree with the one in the brackets. Any other cell is left for
    # validate_schema to flag, with a per-row TIMEZONE_CROSS_REFERENCE_* flag
    # from canonicalise_special_env.
    note = paste(
      "Removed the '(UTC\u00b1N)' or '[UTC\u00b1N]' after a time zone",
      "abbreviation, where the offset written there agrees with the",
      "abbreviation's own offset. Values whose offset could not be confirmed",
      "were left unchanged and are listed as findings."
    )
  ),

  EPSG_DECORATION_STRIP = list(
    sheet_match  = "METADATA",
    column_match = "EPSG",
    # This rewrite records no flags, so it does not use the identifier, sheet
    # and column. It accepts them through `...` because
    # canonicalise_special_columns() passes them to every transform.
    transform = function(vals, ...) {
      out <- as.character(vals)
      # Step 1: strip "EPSG" prefix decoration. Handles
      #   "EPSG-4326", "EPSG:4326", "EPSG 4326", "EPSG_4326", "epsg4326".
      out <- sub("^\\s*EPSG[\\s:_\\-]*([0-9]+)", "\\1",
                 out, ignore.case = TRUE, perl = TRUE)
      # Step 2: strip trailing "[...]" or "(...)" decoration. Handles
      #   "4326 [WGS84]", "4326 (WGS84)".
      out <- sub("\\s*[\\(\\[][^)\\]]*[\\)\\]]\\s*$", "",
                 out, perl = TRUE)
      # Step 3: resolve the well-known WGS84 alias. Handles standalone
      #   "WGS84", "WGS 84", "wgs84". Other CRS names (NAD83, ETRS89,
      #   OSGB36, ...) are not resolved. See "Deliberately not included" above.
      out <- sub("^\\s*WGS\\s*84\\s*$", "4326",
                 out, ignore.case = TRUE, perl = TRUE)
      trimws(out)
    },
    note = paste(
      "Stripped EPSG decoration and resolved the WGS84 alias",
      "(for example 'EPSG-4326 [WGS84]' becomes the canonical code 4326).",
      "Other CRS names are left unchanged."
    )
  ),

  # SPECIES_COMPOSITION and SPECIES_TRAIT ask whether the submitter has this
  # data, and some submitters answer with a promise such as "not yet" rather
  # than yes or no. This is read as a 'Yes', i.e., that the species data exists,
  # whether or not it has been submitted. Without these rewrites, each such
  # answer would be a CRITICAL SCHEMA_LEVELS_VIOLATION (a value that is not
  # among the column's allowed values), which would block the entire submission.
  #
  # Whether the data has arrived is a separate matter. validate_crossref.R
  # raises the Major CROSSREF_SPECIES_DATA_DECLARED_MISSING when a YES has no
  # records on its species sheet, but after the submission nothing tracks it.
  # For data use requests, YES rows with empty species sheets are selected, so a
  # promise read as YES puts the dataset in that selection.
  #
  # These rewrites live here rather than in .LEVEL_ALIASES. That table is keyed
  # by the allowed value an alias is rewritten to (here YES), not by column, so
  # a YES alias would apply to every column that allows YES. There are nine,
  # including SENSOR_SHIELDING and EXPERIMENTAL_MANIPULATION, where reading "not
  # yet" as YES would claim that a shield was fitted or that the site was
  # manipulated. Each rewrite here is limited to one sheet and one column.
  #
  # The accepted answers are listed one by one (.SPECIES_PROMISED_YES), never
  # matched by a pattern, because a pattern broad enough to catch a new promise
  # would also catch answers that are not promises. Before comparing,
  # .promised_species_yes upper-cases the answer, turns every run of characters
  # other than A to Z and 0 to 9 into one space and trims the ends.
  #
  # Any other answer that is not YES or NO, and that .LEVEL_ALIASES does not
  # rewrite later, still blocks the submission. That is the safe way to fail, as
  # reading an absence of data as YES would put a false entry in the selection
  # above and reading a promise as NO would leave the dataset out of it. An
  # answer made of species names (e.g., Eucalyptus radiata) is one such case: it
  # is not a promise of data, so it is left to block.
  #
  # A promise is a different word from YES, not another spelling of it, so the
  # rewrite also gives the Adjusted finding SCHEMA_ALIAS_ADJUSTED, which tells
  # the submitter that a value was read as a different word.
  # .route_alias_adjustments builds it from the transformation records and adds
  # the reason. For one rewritten value, the reason ends its line, e.g., "We
  # read 'Not yet' as YES (124 rows): YES records that the data exists; it does
  # not claim the data has been sent." For several, the reason follows the list.
  SPECIES_COMPOSITION_PROMISED = list(
    sheet_match  = "METADATA",
    column_match = "SPECIES_COMPOSITION",
    transform    = function(vals, ...) .promised_species_yes(vals),
    alias_finding = TRUE,
    adjusted_note = .SPECIES_PROMISED_CARD_NOTE,
    note = paste(
      "Read an answer that promises species composition data as 'Yes'.",
      "Yes records that the data exists; it does not claim the data has",
      "been sent. Anything else is left unchanged."
    )
  ),

  SPECIES_TRAIT_PROMISED = list(
    sheet_match  = "METADATA",
    column_match = "SPECIES_TRAIT",
    transform    = function(vals, ...) .promised_species_yes(vals),
    alias_finding = TRUE,
    adjusted_note = .SPECIES_PROMISED_CARD_NOTE,
    note = paste(
      "Read an answer that promises species trait data as 'Yes'.",
      "Yes records that the data exists; it does not claim the data has",
      "been sent. Anything else is left unchanged."
    )
  ),

  # MDB accepts three licences, CC-BY, CC0 and C (see validate_licence.R), and
  # records them without a version. A version or another spelling of one of them
  # (e.g., "CC-BY 4.0", "CC BY", "cc0-1.0", "CC0 1.0 Universal") is read here as
  # that licence, instead of being put to the submitter as a question. A licence
  # with a condition added (SA, ND, NC) is left unchanged and becomes a question
  # for the submitter. The rewrite is limited to the LICENCE column, like the
  # entries above, because .LEVEL_ALIASES is keyed by value and would apply to
  # every column.
  #
  # A rewrite that changes the words, not only the spelling, also gives the
  # Adjusted finding SCHEMA_ALIAS_ADJUSTED. Examples are "CC-BY 4.0", "CC0 1.0"
  # and "CC-Zero"; the finding line reads, e.g., "We read 'CC-BY 4.0' as CC-BY
  # (3 rows)." A change of capitals, spaces or dashes only (e.g., "CC BY",
  # "cc-by") is standardised and appears on the Transformations tab alone.
  LICENCE_ACCEPTED_FORMS = list(
    sheet_match  = "METADATA",
    column_match = "LICENCE",
    transform    = function(vals, ...) .licence_canonical(vals),
    alias_finding = TRUE,
    note = paste(
      "Read a version or another spelling of an accepted licence as the licence",
      "itself, for example 'CC-BY 4.0' as 'CC-BY' or 'CC0 1.0' as 'CC0'. The",
      "licence is recorded without its version."
    )
  )
)

# The spellings that mean "we have this data but have not sent it", in the form
# .promised_species_yes() compares (upper case, punctuation as a space). "YES
# but not PROVIED YET" is a typo that a submitter made; the corrected spelling
# is listed beside it so that the same answer without the typo is accepted too.
#' @noRd
.SPECIES_PROMISED_YES <- c(
  "NOT YET",                  # seen in a SPECIES_TRAIT answer
  "PARTIALLY ON REQUEST",     # seen in SPECIES_COMPOSITION and SPECIES_TRAIT
  "WILL BE PROVIDED LATER",   # seen in a SPECIES_COMPOSITION answer
  "DATA WILL BE COMPLETED",   # seen in SPECIES_COMPOSITION and SPECIES_TRAIT
  "YES BUT NOT PROVIED YET",  # typo as seen in a SPECIES_COMPOSITION answer
  "YES BUT NOT PROVIDED YET")

# Idempotent (a Yes stays Yes), NA-preserving, same length out as in - the three
# things .PRE_VALIDATION_REWRITES requires of a transform.
#' @noRd
.promised_species_yes <- function(vals) {
  out <- as.character(vals)
  key <- trimws(gsub("[^A-Z0-9]+", " ", toupper(trimws(out))))
  hit <- !is.na(key) & key %in% .SPECIES_PROMISED_YES
  out[hit] <- "Yes"
  out
}


#' Apply non-LEVELS pre-validation rewrites to a single sheet.
#'
#' Walks `.PRE_VALIDATION_REWRITES` and applies each entry whose sheet matches
#' `sheet_name` and whose column is in `df` exactly once (both compared ignoring
#' case). A transform takes the column as a character vector and must keep its
#' length and its NAs and be idempotent. The TIMEZONE transform also records a
#' flag for each value it refuses to rewrite.
#'
#' Writes one transformation record for each original value and its canonical
#' value, with record_transformation(), grouped the same way
#' canonicalise_levels() does. Because the transforms are idempotent, running
#' this on a sheet that was already rewritten creates no duplicate records.
#'
#' @param df         A data.frame (one structural sheet).
#' @param sheet_name Sheet name (case-insensitive match against
#'                   each rule's `sheet_match`).
#' @param identifier Dataset identifier (for transformation log records).
#' @return           df with rewrites applied; unchanged columns untouched.
#' @noRd
canonicalise_special_columns <- function(df, sheet_name,
                                         identifier = "unknown") {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(df)

  for (rule_name in names(.PRE_VALIDATION_REWRITES)) {
    rule <- .PRE_VALIDATION_REWRITES[[rule_name]]
    if (toupper(sheet_name) != toupper(rule$sheet_match)) next

    # Find the column ignoring case. Skip the rule unless exactly one column
    # matches.
    hit <- which(toupper(names(df)) == toupper(rule$column_match))
    if (length(hit) != 1L) next
    target_col <- names(df)[hit]

    old_vals <- as.character(df[[target_col]])
    # Pass context args so transforms with cross-reference flag emission
    # (e.g. TIMEZONE_PARENS_STRIP) can attribute flags to the right
    # (identifier, sheet, column). Transforms that don't need them
    # accept via `...`.
    new_vals <- rule$transform(old_vals,
                                identifier  = identifier,
                                sheet_name  = sheet_name,
                                column_name = target_col)

    if (length(new_vals) != length(old_vals)) {
      warning(sprintf("[%s] transform changed vector length; skipping",
                      rule_name))
      next
    }

    changed <- !is.na(old_vals) & !is.na(new_vals) & old_vals != new_vals
    if (!any(changed)) next

    df[[target_col]] <- new_vals

    if (exists("record_transformation", mode = "function")) {
      pair_key <- paste(old_vals[changed], "->", new_vals[changed])
      change_idx <- which(changed)
      for (pk in unique(pair_key)) {
        pk_mask <- pair_key == pk
        idx <- change_idx[pk_mask]
        sample_str <- .format_row_index_sample(idx)
        record_transformation(
          identifier = identifier,
          stage      = "canonicalise_special",
          kind       = "canonicalise",
          sheet      = sheet_name,
          column     = target_col,
          original   = old_vals[idx[1]],
          canonical  = new_vals[idx[1]],
          n_affected = length(idx),
          sample     = sample_str,
          note       = rule$note
        )
      }
    }
  }

  df
}


# =============================================================================
# BATCH WRAPPER
# =============================================================================

#' Apply the value rewrites of this section to every dataset's sheets.
#'
#' For each dataset and each sheet in `norm$data`, this runs three rewrites in
#' order: the HABITAT dot-split (Metadata sheet only),
#' canonicalise_special_columns() and canonicalise_levels(). A sheet is changed
#' only if the schema has rules for it, which holds for the Metadata, People,
#' Vegetation metadata, Vegetation data and Species details sheets. The
#' timeseries sheets are not changed, because they have no LEVELS columns in the
#' schema. Their MICROCLIMATE_MEASUREMENT lookup happens later in
#' add_ts_derived_cols(), and the canonicalised
#' METADATA$MICROCLIMATE_MEASUREMENT reaches them through that join.
#'
#' The input is not modified in place: the caller must use the returned object.
#'
#' @param norm    A normalised_data object (or raw nested list).
#' @param schema  Output of parse_schema().
#' @return A list with two elements:
#'   * `$norm` - the input object with canonicalised LEVELS values
#'     (same class as the input - `normalised_data` in, `normalised_data`
#'     out; raw list in, raw list out).
#'   * `$special_flags` - a snapshot of the TIMEZONE cross-reference flags in .canonicalise_special_env after this batch (the EPSG rewrite records none). phase_clean() does not read it: it takes its own snapshot of the same environment later and threads that to `gather_per_row_issues()`, so the review workbook coverage survives a partial re-run after an R restart.
#' @noRd
canonicalise_levels_batch <- function(norm, schema) {
  data <- if (inherits(norm, "normalised_data")) norm$data else norm

  for (id in names(data)) {
    tryCatch({
    sheets <- data[[id]]
    for (sn in names(sheets)) {
      # The HABITAT dot-split runs before the generic LEVELS rewrite, so the
      # split value reaches canonicalise_levels() as a plain whole-number
      # string. It is applied only to the Metadata sheet, where the habitat
      # columns are.
      if (toupper(sn) == "METADATA" &&
          exists("split_habitat_components", mode = "function")) {
        sheets[[sn]] <- split_habitat_components(sheets[[sn]], identifier = id)
      }

      # The special-column rewrites (e.g., TIMEZONE and EPSG) run before
      # canonicalise_levels(), so a column that has both kinds of rewrite, such
      # as LICENCE, gets its cleaned value matched against the allowed values
      # and aliases.
      sheets[[sn]] <- canonicalise_special_columns(
        df         = sheets[[sn]],
        sheet_name = sn,
        identifier = id
      )

      # Only the structural sheets (Metadata, People and the vegetation and
      # species sheets) have schema rules. There is no filter here:
      # canonicalise_levels() returns any sheet without rules unchanged.
      sheets[[sn]] <- canonicalise_levels(
        df         = sheets[[sn]],
        sheet_name = sn,
        schema     = schema,
        identifier = id
      )
    }
    data[[id]] <- sheets
    }, error = function(e) {
      .note_check_error("canonicalise_levels", id, e)
      warning(sprintf(
      "canonicalise_levels [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }

  out_norm <- if (inherits(norm, "normalised_data")) {
    norm$data <- data
    norm
  } else data

  list(
    norm          = out_norm,
    special_flags = as.list(.canonicalise_special_env$flags)
  )
}


# =============================================================================
# SECTION 1B - DROP SYNTHETIC NA_* GHOST TIMESERIES ROWS
# =============================================================================
# Wide-to-long preprocessing upstream of this step built each identifier as
# paste0(base_rdi, "_", sensor). When base_rdi was missing, R turned the NA into
# the string "NA", so empty rows appear with identifiers such as "NA_T1",
# "NA_T2" and "NA_Soil_moisture". These rows are junk, and without this step
# they trigger CROSSREF_RDI_NOT_IN_METADATA.
#
# The rule is deliberately conservative, so that a real plot whose name starts
# with "NA", the ISO country code of Namibia (e.g., "NA_PLOT01"), is never
# touched. A row is dropped only if it meets all three conditions:
#   (1) RAW_DATA_IDENTIFIER starts with "NA_", the sign of a synthetic identifier.
#   (2) YEAR, MONTH and DAY are all NA: there is no real timestamp, so the row is a ghost, not a measurement or a real gap row.
#   (3) The identifier is not in the METADATA RDI set.
# A real row fails at least one condition and is kept; validate_crossref flags
# it if it is a genuine orphan.

#' Drop synthetic NA_* ghost rows from one timeseries sheet.
#'
#' @param ts_df          A candidate timeseries data.frame.
#' @param metadata_rdis  Character vector of the dataset's METADATA RDIs.
#' @param identifier     Dataset id for the transformation log.
#' @return list(df, n_dropped). No-op (0) unless the sheet has an RDI column,
#'   YEAR/MONTH/DAY columns, and at least one row passing all three gates.
#' @keywords internal
#' @noRd
drop_na_ghost_rows <- function(ts_df, metadata_rdis, identifier = "unknown") {
  res <- list(df = ts_df, n_dropped = 0L)
  if (is.null(ts_df) || !is.data.frame(ts_df) || nrow(ts_df) == 0L) return(res)
  nms <- names(ts_df)

  rdi_col <- nms[grepl("^raw_data_ident", nms, ignore.case = TRUE)][1]
  if (is.na(rdi_col)) return(res)
  ycol <- nms[grepl("^year$",  nms, ignore.case = TRUE)][1]
  mcol <- nms[grepl("^month$", nms, ignore.case = TRUE)][1]
  dcol <- nms[grepl("^day$",   nms, ignore.case = TRUE)][1]
  if (any(is.na(c(ycol, mcol, dcol)))) return(res)   # not timeseries-shaped

  rdi <- as.character(ts_df[[rdi_col]])
  na_prefixed <- grepl("^NA_", rdi)
  if (!any(na_prefixed, na.rm = TRUE)) return(res)

  meta_set    <- toupper(trimws(metadata_rdis))
  not_in_meta <- !(toupper(trimws(rdi)) %in% meta_set)
  empty_date  <- is.na(ts_df[[ycol]]) & is.na(ts_df[[mcol]]) & is.na(ts_df[[dcol]])

  drop_mask <- na_prefixed & not_in_meta & empty_date
  drop_mask[is.na(drop_mask)] <- FALSE
  n <- sum(drop_mask)
  if (n == 0L) return(res)

  dropped_ids   <- unique(rdi[drop_mask])
  res$df        <- ts_df[!drop_mask, , drop = FALSE]
  res$n_dropped <- n

  if (exists("record_transformation", mode = "function")) {
    record_transformation(
      identifier, stage = "drop_na_ghost_rows", kind = "drop_row",
      sheet = NA_character_, column = rdi_col,
      original = paste(utils::head(dropped_ids, 6), collapse = ", "),
      canonical = NA_character_, n_affected = n,
      sample = paste(utils::head(which(drop_mask), 5), collapse = ";"),
      note = sprintf(paste0("Dropped %d synthetic NA_* ghost row(s) (empty, ",
                            "not in metadata) from the upstream wide->long ",
                            "conversion."), n)
    )
  }
  res
}

#' Drop NA_* ghost rows across every dataset's timeseries sheet(s).
#'
#' Per dataset: gather the METADATA RDI set, then run drop_na_ghost_rows() on
#' each sheet. METADATA / PEOPLE sheets self-exclude (no YEAR/MONTH/DAY
#' columns), so only timeseries-shaped sheets are affected.
#' @noRd
drop_na_ghost_rows_batch <- function(norm_data) {
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (!is.list(sheets)) next
    meta_rdis <- unique(unlist(lapply(
      sheets[grepl("meta", names(sheets), ignore.case = TRUE)],
      function(s) if (is.data.frame(s)) .metadata_rdi_values(s) else character(0)
    ), use.names = FALSE))

    for (sn in names(sheets)) {
      rr <- drop_na_ghost_rows(sheets[[sn]], meta_rdis, identifier = id)
      if (rr$n_dropped > 0L) {
        norm_data[[id]][[sn]] <- rr$df
        message(sprintf("  [%s] dropped %d NA_* ghost timeseries row(s) from '%s'",
                        id, rr$n_dropped, sn))
      }
    }
    }, error = function(e) {
      .note_check_error("drop_na_ghost_rows", id, e)
      warning(sprintf(
      "drop_na_ghost_rows [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}


# =============================================================================
# SECTION 1B2 - LEAVE OUT TIMESERIES ROWS THAT HOLD ONLY A SENSOR NAME
# =============================================================================
# These rows appear when the Raw_data_identifier column of a logger file is
# filled down to the bottom of the sheet (Excel stops at about a million rows),
# far past the last measurement. With many sensors, they can outnumber the
# measurements many times over: e.g., with 80 sensors each filled down to about
# a million rows, the timeseries table held 79 million such rows against 4.7
# million measurements. Leaving them out prevents them from raising
# TS_TIME_NOT_DISTINCT as a Critical (measurements of one sensor that cannot be
# put in time order, which includes rows without a usable date) and from making
# the file run out of memory on a server with limited memory.
#
# A row is left out when it has a sensor name (Raw_data_identifier) and is empty
# in every other column except the time columns: no Year, Month or Day, and no
# value in any other column. The time is not part of the test, because a time of
# day without a date or a value says nothing, and the submission template fills
# it with 00:00:00. Time columns are TIME and names that start with TIME
# followed by a non-letter (e.g., "TIME_UTC"), but not TIME_DIFFERENCE or
# TIME_DIFF, so a filled TIMEZONE or TIME_DIFFERENCE cell counts as a value. A
# row with any date part, any value, or no sensor name is kept.
#
# This step runs after normalise_na_sentinels_batch, which turns text such as
# "NA" into empty cells but skips timeseries sheets of 10,000 rows or more, so
# such text counts as empty here only on smaller sheets. It also runs after
# drop_na_ghost_rows, which removes rows with a made-up identifier that starts
# with "NA_", so those are not counted here. A sheet that would be left with no
# rows at all is not touched: nothing on it is data, and the checks that follow
# report it better than an empty sheet would.

#' Is each cell empty? NA, or the empty string in a text column.
#' @noRd
.cell_is_empty <- function(x) {
  if (is.character(x)) is.na(x) | !nzchar(x) else is.na(x)
}

#' Returns a logical vector that is TRUE for each row of one timeseries sheet to
#' leave out: a row that holds a sensor name and nothing else but a time.
#' @return NULL when the sheet is not timeseries-shaped.
#' @noRd
.empty_ts_row_mask <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(NULL)
  if (!isTRUE(is_timeseries_sheet(df))) return(NULL)
  rc <- find_rdi_col(df)
  if (is.na(rc)) return(NULL)
  nm <- toupper(trimws(names(df)))
  is_time <- .tsc_is_time_col(nm)
  other <- setdiff(seq_along(df), c(match(rc, names(df)), which(is_time)))
  if (!length(other)) return(NULL)
  # Year, Month and Day are checked first. Most rows have a value in these
  # columns, so a sheet with no row to leave out is settled after one pass over
  # each of them.
  key <- match(c("YEAR", "MONTH", "DAY"), sub("[*]+$", "", nm[other]))
  other <- c(other[stats::na.omit(key)], setdiff(other, other[stats::na.omit(key)]))
  rdi <- df[[rc]]
  mask <- !.cell_is_empty(rdi)
  for (j in other) {
    mask <- mask & .cell_is_empty(df[[j]])
    if (!any(mask)) break
  }
  if (!any(mask)) return(mask)
  # A sensor name made only of spaces is not a name, so such rows are kept. This
  # is tested once per distinct name, not once per row.
  sensors <- unique(rdi[mask])
  blank <- is.na(sensors) | !nzchar(trimws(as.character(sensors)))
  if (any(blank)) {
    mask <- mask & !(rdi %in% sensors[blank])
    sensors <- sensors[!blank]
  }
  attr(mask, "sensors") <- sensors   # the distinct sensor names of the rows to leave out
  mask
}

#' Leave out, in each timeseries sheet of one dataset, the rows that hold a
#' sensor name and nothing else but a time.
#'
#' @param sheets     Named list of data.frames (one dataset).
#' @param identifier Dataset id for the transformation log.
#' @return list(sheets, n_dropped, per_sheet (named integer), flags).
#'   `flags` is the ADJUSTED ts_empty_rows_removed finding (0 rows when none).
#' @noRd
drop_empty_timeseries_rows <- function(sheets, identifier = NULL) {
  empty_flags <- data.frame(severity = character(0), flag = character(0),
                            column = character(0), description = character(0),
                            suggestion = character(0), stringsAsFactors = FALSE)
  res <- list(sheets = sheets, n_dropped = 0L, per_sheet = integer(0), flags = empty_flags)
  if (!is.list(sheets) || !length(sheets)) return(res)
  ts_names <- intersect(find_ts_sheets(sheets), names(sheets))
  samples <- list()
  for (sn in ts_names) {
    df <- sheets[[sn]]
    mask <- .empty_ts_row_mask(df)
    if (is.null(mask)) next
    n <- sum(mask)
    # Skip the sheet when there is no row to leave out, and also when every row
    # would be left out: such a sheet is kept as it is.
    if (n == 0L || n == nrow(df)) next
    samples[[sn]] <- attr(mask, "sensors")
    mask <- as.vector(mask)
    df <- df[!mask, , drop = FALSE]
    rownames(df) <- NULL
    sheets[[sn]] <- df
    res$per_sheet[sn] <- n
    res$n_dropped <- res$n_dropped + n
    rm(df, mask)
  }
  res$sheets <- sheets
  if (res$n_dropped == 0L) return(res)

  note <- .empty_ts_rows_note(res$per_sheet)
  # The text of the finding is the note built above, which holds the row count.
  # The advice comes from the flag glossary entry TS_EMPTY_ROWS_REMOVED in
  # flags.R, as for the template rows.
  res$flags <- make_flag("ADJUSTED", "ts_empty_rows_removed", NA_character_, note,
                         .flag_glossary_lookup("TS_EMPTY_ROWS_REMOVED")$suggestion %||% NA_character_)
  if (!is.null(identifier) && exists("record_transformation", mode = "function")) {
    for (sn in names(res$per_sheet)) {
      ids <- samples[[sn]]
      record_transformation(
        identifier = identifier, stage = "drop_empty_ts_rows", kind = "drop_row",
        sheet = sn, column = NA_character_,
        original = sprintf("%s row%s with a Raw_data_identifier but no date and no measurement",
                           format(res$per_sheet[[sn]], big.mark = ","),
                           if (res$per_sheet[[sn]] == 1L) "" else "s"),
        canonical = "0 rows", n_affected = res$per_sheet[[sn]],
        sample = sprintf("%d sensor%s: %s", length(ids), if (length(ids) == 1L) "" else "s",
                         paste(utils::head(ids, 5), collapse = ", ")),
        note = .empty_ts_rows_note(res$per_sheet[sn]))
    }
  }
  message(sprintf("  [%s] left out %s time series row(s) with a Raw_data_identifier but no date and no measurement.",
                  identifier %||% "unknown", format(res$n_dropped, big.mark = ",")))
  res
}

#' The sentence that says how many rows were left out. It reads, e.g., "1,200
#' rows on the 'Raw time series data' sheet hold a Raw_data_identifier but no
#' date and no measurement; they were left out." It is the text of the finding
#' and of the transformations log entry.
#' @noRd
.empty_ts_rows_note <- function(per_sheet) {
  where <- sprintf("%s row%s on the '%s' sheet", format(as.numeric(per_sheet), big.mark = ","),
                   ifelse(per_sheet == 1L, "", "s"), names(per_sheet))
  one <- sum(per_sheet) == 1L
  sprintf("%s %s a Raw_data_identifier but no date and no measurement; %s left out.",
          paste(where, collapse = " and "), if (one) "holds" else "hold",
          if (one) "it was" else "they were")
}

#' Runs drop_empty_timeseries_rows() on every dataset. Returns list(norm_data,
#' results). In phase_validate, `results` is merged into sl_results, the results
#' collected from the checks, so that the Adjusted finding reaches the report,
#' _FLAGS.csv and BATCH_SUMMARY.
#' @noRd
drop_empty_timeseries_rows_batch <- function(norm_data) {
  results <- list()
  if (is.null(norm_data) || length(norm_data) == 0L)
    return(list(norm_data = norm_data, results = results))
  empty_pr <- data.frame(row = integer(0), detail = character(0), stringsAsFactors = FALSE)
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (!is.list(sheets) || length(sheets) == 0L) next
    out <- drop_empty_timeseries_rows(sheets, identifier = id)
    if (out$n_dropped > 0L) {
      norm_data[[id]] <- out$sheets
      results[[id]] <- list(flags = out$flags, per_row = empty_pr)
    }
    }, error = function(e) {
      .note_check_error("drop_empty_timeseries_rows", id, e)
      warning(sprintf(
      "drop_empty_timeseries_rows [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  list(norm_data = norm_data, results = results)
}


# =============================================================================
# SECTION 1C - OWNER-LINKAGE AUTO-FILL (PEOPLE META_ID / SURVEY_ID)
# =============================================================================
# Every timeseries needs an owner. The People sheet records it in two linkage
# columns: META_ID (which Metadata rows an author owns) and SURVEY_ID (which
# vegetation surveys an author owns). When a linkage column is completely empty
# or missing, a Critical would only block the dataset, and the safe assumption
# is that all data belongs to all authors. So the whole column is filled with
# the range "1-<highest id>", a PEOPLE_LINKAGE_AUTOFILLED finding (Adjusted)
# replaces the Critical, and the assumption is written to the transformations
# log. Because the column is filled here, the later SCHEMA_EMPTY_COLUMN check
# never sees it empty.
#
# A partly empty column is left alone, because the app cannot guess a partial
# mapping: the existing Critical stands and the submitter must complete it.
# SURVEY_ID is filled only when the dataset has a vegetation metadata sheet with
# a SURVEY_ID to take the highest id from.

#' Emptiness of a linkage column: "empty" (all blank), "partial", or "filled".
#' @keywords internal
#' @noRd
.linkage_emptiness <- function(vals) {
  v <- trimws(as.character(vals)); v[v %in% c("NA", "")] <- NA
  n <- length(v); ne <- sum(!is.na(v))
  if (n == 0L) "filled" else if (ne == 0L) "empty" else if (ne < n) "partial" else "filled"
}

#' Largest integer value in a column (metadata META_ID / SURVEY_ID).
#' NA when the column is absent or has no parseable integers.
#' @keywords internal
#' @noRd
.linkage_max_id <- function(df, col) {
  if (is.null(df) || !is.data.frame(df)) return(NA_integer_)
  idx <- which(toupper(trimws(names(df))) == col)
  if (!length(idx)) return(NA_integer_)
  vals <- suppressWarnings(as.integer(trimws(as.character(df[[idx[1]]]))))
  vals <- vals[!is.na(vals)]
  if (!length(vals)) NA_integer_ else max(vals)
}

#' Fills one PEOPLE linkage column with `default_value` when it is completely
#' empty, and logs the change in the transformations log. A partly filled or
#' filled column is left as it is. The caller builds the Adjusted finding from
#' the returned text.
#' @return list(df, filled), plus column and detail (the text for the finding)
#'   when the column was filled.
#' @keywords internal
#' @noRd
.fill_linkage_column <- function(people_df, col_idx, default_value,
                                 identifier, col_label) {
  res <- list(df = people_df, filled = FALSE)
  if (.linkage_emptiness(people_df[[col_idx]]) != "empty") return(res)
  if (is.na(default_value) || !nzchar(default_value))     return(res)

  n <- nrow(people_df)
  people_df[[col_idx]] <- rep(default_value, n)
  res$df <- people_df; res$filled <- TRUE
  col_name <- names(people_df)[col_idx]

  if (exists("record_transformation", mode = "function")) {
    record_transformation(
      identifier, stage = "owner_linkage", kind = "coerce_value",
      sheet = "PEOPLE", column = col_name,
      original = "(empty column)", canonical = default_value, n_affected = n,
      sample = NA_character_,
      note = sprintf(paste0("Empty %s linkage auto-filled to '%s' (all data ",
                            "to all authors). This is an assumption; you can verify it."),
                     col_label, default_value))
  }
  # The Adjusted finding is built by the batch caller and reaches the report,
  # _FLAGS.csv and BATCH_SUMMARY through the validator results (sl_results). It
  # does not go through .record_special_flag, which would also add it as a
  # row-level finding, so the review workbook and for_review, which both combine
  # the two, would count it twice. This function returns the pieces the caller
  # needs to build one flag.
  res$column <- col_name
  res$detail <- sprintf(paste0("%s was empty, so it was auto-filled to '%s' (all ",
                               "data linked to all authors). You can confirm this ",
                               "default, or fill in a specific mapping if one was intended."),
                        col_label, default_value)
  res
}

#' Ensure a PEOPLE linkage column exists; add it (all-NA) if absent.
#'
#' The loader's clean_ghosts() drops completely empty columns when the file is
#' read, so a blank META_ID or SURVEY_ID column is already gone by this step.
#' Adding it back lets the auto-fill treat a missing column like an empty one:
#' in both cases the submitter gave no linkage, so the assumption is that all
#' data belongs to all authors.
#' @return list(df, idx) - df with the column present, idx = its column index.
#' @keywords internal
#' @noRd
.ensure_linkage_column <- function(df, colname) {
  idx <- which(toupper(trimws(names(df))) == colname)
  if (length(idx)) return(list(df = df, idx = idx[1]))
  df[[colname]] <- NA_character_
  list(df = df, idx = ncol(df))
}

#' Owner-linkage auto-fill across all datasets.
#'
#' Returns list(norm_data, results): norm_data with the empty linkage columns
#' filled (the caller assigns it), and for each changed dataset one Adjusted
#' finding per filled column with its row-level findings, which phase_validate
#' merges into sl_results.
#' @noRd
owner_linkage_autofill_batch <- function(norm_data) {
  results  <- list()
  empty_pr <- data.frame(row = integer(0), detail = character(0),
                         stringsAsFactors = FALSE)
  sugg <- paste("If every author owns all of the submitted data, this default",
                "matches. Otherwise the linkage column (META_ID / SURVEY_ID) can be",
                "filled in with the intended author-to-data mapping.")
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (!is.list(sheets)) next
    ppl_nm <- grep("^people$", names(sheets), ignore.case = TRUE, value = TRUE)[1]
    if (is.na(ppl_nm)) next
    people <- sheets[[ppl_nm]]
    if (is.null(people) || !is.data.frame(people) || nrow(people) == 0L) next

    mi <- grep("^metadata$", names(sheets), ignore.case = TRUE)[1]
    meta  <- if (is.na(mi)) NULL else sheets[[mi]]
    vi <- grep("veg.*meta", names(sheets), ignore.case = TRUE)[1]
    vmeta <- if (is.na(vi)) NULL else sheets[[vi]]

    changed  <- FALSE
    flags_id <- list()
    rows_id  <- list()
    # Every row of the sheet had this column empty, so one record is built for
    # each row, with the standard text. For SURVEY_ID the text says "surveys"
    # instead of "data", because that column links the vegetation surveys.
    rows_of <- function(rr, range, what = "data")
      data.frame(sheet = ppl_nm, row = seq_len(nrow(rr$df)), column = rr$column,
                 flag_code = "PEOPLE_LINKAGE_AUTOFILLED", severity = "ADJUSTED",
                 detail = sprintf(paste("This was empty, so we wrote %s, which links all the %s",
                                        "to all the authors."), range, what),
                 rdi = NA_character_, stringsAsFactors = FALSE)

    # META_ID: filled when the Metadata sheet has a META_ID to take the highest
    # id from. First make sure the column exists, as clean_ghosts() may have
    # dropped a blank one.
    if (!is.null(meta)) {
      mmax <- .linkage_max_id(meta, "META_ID")
      if (!is.na(mmax)) {
        ec <- .ensure_linkage_column(people, "META_ID"); people <- ec$df
        rr <- .fill_linkage_column(people, ec$idx, sprintf("1-%d", mmax), id, "META_ID")
        if (rr$filled) { people <- rr$df; changed <- TRUE
          rows_id[[length(rows_id) + 1L]] <- rows_of(rr, sprintf("1-%d", mmax))
          flags_id[[length(flags_id) + 1L]] <- make_flag(
            "ADJUSTED", "people_linkage_autofilled", rr$column, rr$detail, sugg)
          message(sprintf("  [%s] owner-linkage: empty/absent PEOPLE.META_ID -> '1-%d'", id, mmax)) }
      }
    }

    # SURVEY_ID is handled only when the dataset has vegetation metadata with a
    # SURVEY_ID, because the column only has a meaning when a vegetation survey
    # exists. The column is added first if it is missing, and it is filled only
    # when every cell is empty.
    if (!is.null(vmeta) && nrow(vmeta) > 0L) {
      smax <- .linkage_max_id(vmeta, "SURVEY_ID")
      if (!is.na(smax)) {
        ec <- .ensure_linkage_column(people, "SURVEY_ID"); people <- ec$df
        rr <- .fill_linkage_column(people, ec$idx, sprintf("1-%d", smax), id, "SURVEY_ID")
        if (rr$filled) { people <- rr$df; changed <- TRUE
          rows_id[[length(rows_id) + 1L]] <- rows_of(rr, sprintf("1-%d", smax), "surveys")
          flags_id[[length(flags_id) + 1L]] <- make_flag(
            "ADJUSTED", "people_linkage_autofilled", rr$column, rr$detail, sugg)
          message(sprintf("  [%s] owner-linkage: empty/absent PEOPLE.SURVEY_ID -> '1-%d'", id, smax)) }
      }
    }

    if (changed) norm_data[[id]][[ppl_nm]] <- people
    if (length(flags_id))
      results[[id]] <- list(flags = do.call(rbind, flags_id),
                            per_row = if (length(rows_id)) do.call(rbind, rows_id) else empty_pr)
    }, error = function(e) {
      .note_check_error("owner_linkage_autofill", id, e)
      warning(sprintf(
      "owner_linkage_autofill [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  list(norm_data = norm_data, results = results)
}


# =============================================================================
# SECTION 1C-bis - OWNER-LINKAGE COVERAGE & RECOVERY (PEOPLE META_ID)
# =============================================================================
# SECTION 1C fills a completely empty linkage column. This step handles a People
# META_ID column that is not empty. META_ID should list the Metadata rows a
# person owns, as row numbers from the Metadata sheet's META_ID column (e.g.,
# "1-12"). Three kinds of entry can be repaired without guessing. Each repair is
# written to the transformations log, and the dataset gets one Adjusted finding,
# PEOPLE_LINKAGE_RECOVERED, asking the submitter to check the assumption:
#
#   (1) Shared ownership. Every author who filled in META_ID wrote the same
#       value, and it does not cover all Metadata rows (e.g., "1-6" when there
#       are 24 rows) or cannot be read as row numbers. The authors are then
#       taken to co-own everything, and each of their cells becomes the full
#       range. If the authors' values differ, the gap is left as it is,
#       because that may be a real split between authors.
#   (2) Excel-mangled range. A submitter typed "1-N", meaning all rows, and
#       Excel turned it into a date or time and stored it as a serial number,
#       e.g., 44930 for 4 Jan or 0.0541666 for 01:18, or as a date text, e.g.,
#       "01-dic" for 1 Dec. The two numbers it encodes are read, and when they
#       give exactly the set of Metadata META_IDs, "1-N" is restored.
#   (3) Alternate-key references. Logger serial numbers, logger codes or raw
#       data identifiers were pasted instead of META_ID numbers. When every
#       one matches a Metadata row, they are replaced by those rows' META_IDs.
#
# A keyword cell such as "All" is also written as the full range. This step runs
# after canonicalise_meta_id (so the META_IDs are final) and after the
# empty-column auto-fill. If the Metadata META_IDs still have duplicates, the
# dataset is skipped. A value that cannot be resolved is left as it is, and the
# cross-reference check raises the Critical.

# "All" keywords that mean "this person covers every row".
.PMI_KEYWORDS_ALL <- c("ALL", "ALLTIMESERIES", "ALL TIMESERIES", "EVERYTHING",
                       "EVERY", "WHOLE", "ALLE", "TODOS", "TOUS")

# Month abbreviations in several languages (e.g., "dic" for December), mapped to
# the month number. They let .pmi_excel_decode() read a date text such as
# "01-dic".
.PMI_MONTHS <- c(jan=1,gen=1,feb=2,mar=3,mrz=3,apr=4,may=5,mag=5,mai=5,jun=6,
                 giu=6,jul=7,lug=7,jly=7,aug=8,ago=8,sep=9,set=9,sept=9,oct=10,
                 ott=10,okt=10,nov=11,dec=12,dic=12,dez=12)

#' Compress an integer vector into "1-6" / "1-3,7" range notation.
#' @keywords internal
#' @noRd
.pmi_compress_ranges <- function(ids) {
  ids <- sort(unique(as.integer(ids))); ids <- ids[!is.na(ids)]
  if (!length(ids)) return("")
  brk <- c(0L, which(diff(ids) != 1L), length(ids))
  parts <- character(0)
  for (i in seq_len(length(brk) - 1L)) {
    run <- ids[(brk[i] + 1L):brk[i + 1L]]
    parts <- c(parts, if (length(run) == 1L) as.character(run[1])
                      else sprintf("%d-%d", run[1], run[length(run)]))
  }
  paste(parts, collapse = ",")
}

#' The normalised values of one Metadata column as text, or NA for every row
#' when the column is absent.
#' @keywords internal
#' @noRd
.pmi_col <- function(meta, want) {
  idx <- which(toupper(gsub("[^A-Za-z0-9]+", "_", trimws(names(meta)))) == want)
  if (length(idx)) trimws(as.character(meta[[idx[1]]])) else rep(NA_character_, nrow(meta))
}

#' Distinct integer meta_id values present in a Metadata sheet.
#' @keywords internal
#' @noRd
.pmi_meta_ids <- function(meta) {
  v <- suppressWarnings(as.integer(.pmi_col(meta, "META_ID")))
  sort(unique(v[!is.na(v)]))
}

#' Number of distinct loggers (by code, else serial). NA when unknown.
#' @keywords internal
#' @noRd
.pmi_logger_count <- function(meta) {
  lc <- .pmi_col(meta, "LOGGER_CODE"); lc <- lc[!is.na(lc) & nzchar(lc)]
  if (length(lc)) return(length(unique(lc)))
  ls <- .pmi_col(meta, "LOGGER_SERIAL_NUMBER"); ls <- ls[!is.na(ls) & nzchar(ls)]
  if (length(ls)) length(unique(ls)) else NA_integer_
}

#' The alternate-key lookup vectors, each with one value per Metadata row, in
#' the order of the Metadata rows.
#' @keywords internal
#' @noRd
.pmi_build_altkey <- function(meta) {
  list(id     = suppressWarnings(as.integer(.pmi_col(meta, "META_ID"))),
       rdi    = .pmi_col(meta, "RAW_DATA_IDENTIFIER"),
       serial = .pmi_col(meta, "LOGGER_SERIAL_NUMBER"),
       code   = .pmi_col(meta, "LOGGER_CODE"))
}

#' Parse a cell of plain integer / range / list tokens. NULL if any token is
#' not an integer or a-b range (i.e. the cell is not a clean meta_id reference).
#' @keywords internal
#' @noRd
.pmi_parse_clean_refs <- function(s) {
  s <- trimws(as.character(s)); if (!nzchar(s)) return(NULL)
  toks <- trimws(unlist(strsplit(s, "\\s*[,;]\\s*"))); toks <- toks[nzchar(toks)]
  if (!length(toks)) return(NULL)
  out <- integer(0)
  for (tk in toks) {
    if (grepl("^\\d+$", tk)) { out <- c(out, as.integer(tk)); next }
    m <- regmatches(tk, regexec("^(\\d+)\\s*[-\u2013]\\s*(\\d+)$", tk))[[1]]
    if (length(m) == 3L) {
      lo <- as.integer(m[2]); hi <- as.integer(m[3])
      if (!is.na(lo) && !is.na(hi) && hi >= lo) { out <- c(out, lo:hi); next }
    }
    return(NULL)
  }
  sort(unique(out))
}

#' Decode an Excel-mangled range. Reads the two numbers a serial/date encodes
#' (day+month, or hour+minute) and returns the expanded min..max range, or NULL
#' if the cell is not a decodable serial/date.
#' @keywords internal
#' @noRd
.pmi_excel_decode <- function(s) {
  s <- trimws(as.character(s)); if (!nzchar(s)) return(NULL)
  n <- suppressWarnings(as.numeric(s)); comps <- NULL
  if (!is.na(n)) {
    if (n >= 1) {
      d <- tryCatch(as.Date(n, origin = "1899-12-30"), error = function(e) NA)
      if (!is.na(d)) comps <- c(as.integer(format(d, "%d")), as.integer(format(d, "%m")))
    } else if (n > 0) {
      tot <- round(n * 24 * 60); comps <- c(tot %/% 60L, tot %% 60L)
    }
  } else {
    parts <- unlist(strsplit(tolower(s), "[^a-z0-9]+")); parts <- parts[nzchar(parts)]
    dn <- suppressWarnings(as.integer(parts[grepl("^[0-9]+$", parts)]))
    mk <- parts[parts %in% names(.PMI_MONTHS)]
    if (length(dn) && length(mk)) comps <- c(dn[1], unname(.PMI_MONTHS[mk[1]]))
  }
  if (is.null(comps) || any(is.na(comps))) return(NULL)
  lo <- min(comps); hi <- max(comps)
  if (lo < 1L || hi < lo) return(NULL)
  lo:hi
}

#' Resolve one alternate-key token to meta_ids (exact match on serial/code/RDI,
#' else RDI prefix "token_..."). integer(0) if it doesn't match a metadata row.
#' @keywords internal
#' @noRd
.pmi_match_token <- function(tk, akm) {
  tk <- trimws(tk); if (!nzchar(tk)) return(integer(0))
  sel <- (!is.na(akm$serial) & akm$serial == tk) |
         (!is.na(akm$code)   & akm$code   == tk) |
         (!is.na(akm$rdi)    & akm$rdi    == tk)
  hit <- akm$id[sel]; hit <- hit[!is.na(hit)]
  if (!length(hit)) {
    sel2 <- !is.na(akm$rdi) & startsWith(akm$rdi, paste0(tk, "_"))
    hit <- akm$id[sel2]; hit <- hit[!is.na(hit)]
  }
  unique(hit)
}

#' Resolve a whole cell of alternate-key tokens. All-or-nothing: NULL unless
#' every token maps to at least one metadata row.
#' @keywords internal
#' @noRd
.pmi_resolve_altkey <- function(cell, akm) {
  toks <- trimws(unlist(strsplit(as.character(cell), "\\s*[;,]\\s*")))
  toks <- toks[nzchar(toks)]; if (!length(toks)) return(NULL)
  ids <- integer(0)
  for (tk in toks) {
    h <- .pmi_match_token(tk, akm)
    if (!length(h)) return(NULL)
    ids <- c(ids, h)
  }
  sort(unique(ids))
}

#' Classify one PEOPLE.META_ID cell.
#' @return list(status, ids, new_value, method, detail)
#'   status: empty | keyword | clean | excel | altkey | unresolved
#' @keywords internal
#' @noRd
.pmi_resolve_cell <- function(cell, meta_ids, meta_max, akm) {
  s <- trimws(as.character(cell))
  if (is.na(s) || !nzchar(s) || toupper(s) == "NA")
    return(list(status = "empty", ids = integer(0), new_value = "", method = "", detail = ""))
  if (toupper(s) %in% .PMI_KEYWORDS_ALL)
    return(list(status = "keyword", ids = meta_ids,
                new_value = .pmi_compress_ranges(meta_ids), method = "keyword",
                detail = sprintf("The meta_id '%s' means every row, so it was written as the full range %s.",
                                 s, .pmi_compress_ranges(meta_ids))))
  cr <- .pmi_parse_clean_refs(s)
  if (!is.null(cr) && length(cr) && all(cr %in% meta_ids))
    return(list(status = "clean", ids = cr, new_value = s, method = "clean", detail = ""))
  dec <- .pmi_excel_decode(s)
  if (!is.null(dec) && setequal(dec, meta_ids))
    return(list(status = "excel", ids = meta_ids,
                new_value = .pmi_compress_ranges(meta_ids), method = "excel",
                detail = sprintf(paste0("The meta_id '%s' looks like a date or time. That usually means a ",
                  "range like '1-%d' was typed and Excel changed it. It matches all %d metadata rows, so it ",
                  "was read as all rows."), s, meta_max, length(meta_ids))))
  ak <- .pmi_resolve_altkey(s, akm)
  if (!is.null(ak))
    return(list(status = "altkey", ids = ak, new_value = .pmi_compress_ranges(ak), method = "altkey",
                detail = sprintf(paste0("The meta_id listed logger or timeseries identifiers instead of the ",
                  "meta_id numbers. They were matched to metadata rows %s."), .pmi_compress_ranges(ak))))
  list(status = "unresolved", ids = integer(0), new_value = "", method = "", detail = "")
}

#' Advisory text for a shared-ownership expansion (all authors identical).
#' @keywords internal
#' @noRd
.pmi_shared_detail <- function(value, covered, meta_ids, n_loggers) {
  full <- .pmi_compress_ranges(meta_ids); N <- length(meta_ids)
  if (length(covered) && !is.na(n_loggers) && n_loggers > 0L && max(covered) == n_loggers)
    sprintf(paste0("The meta_id '%s' matches the number of loggers (%d); each logger has several ",
      "sensor rows, so all %d rows were assigned to all listed authors (they all gave the same value)."),
      value, n_loggers, N)
  else if (length(covered))
    sprintf(paste0("The meta_id covered only part of the %d metadata rows and every author listed the ",
      "same value ('%s'), so all rows were assigned to all listed authors (%s)."), N, value, full)
  else
    sprintf(paste0("The meta_id '%s' could not be read as row numbers and every author listed the same ",
      "value, so all %d rows were assigned to all listed authors (%s)."), value, N, full)
}

#' Owner-linkage recovery across all datasets. Returns list(norm_data, results):
#' norm_data with the People META_ID cells rewritten (the caller assigns it),
#' and for each changed dataset the Adjusted finding and its row-level findings,
#' which phase_validate merges into sl_results.
#' @noRd
owner_linkage_recover_batch <- function(norm_data) {
  results  <- list()
  empty_pr <- data.frame(row = integer(0), detail = character(0),
                         stringsAsFactors = FALSE)
  sugg <- paste("You can check the reconstructed link is correct for this dataset.",
                "If a different author-to-data mapping was intended, the META_ID",
                "column can be set to the correct metadata row numbers.")
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]; if (!is.list(sheets)) next
    ppl_nm <- grep("^people$", names(sheets), ignore.case = TRUE, value = TRUE)[1]
    if (is.na(ppl_nm)) next
    people <- sheets[[ppl_nm]]
    if (is.null(people) || !is.data.frame(people) || nrow(people) == 0L) next
    mcol <- which(toupper(trimws(names(people))) == "META_ID")
    if (!length(mcol)) next
    mcol <- mcol[1]

    mi <- grep("^metadata$", names(sheets), ignore.case = TRUE)[1]
    meta <- if (is.na(mi)) NULL else sheets[[mi]]
    if (is.null(meta) || !is.data.frame(meta)) next
    meta_ids <- .pmi_meta_ids(meta); if (!length(meta_ids)) next
    # The recovery and the coverage calculation need META_ID to be a clean,
    # unique key in the Metadata sheet. If it has duplicates, the
    # duplicate_meta_id Critical is the real blocker, so the recovery is skipped
    # here until that is fixed, rather than building a linkage on a broken key.
    mid_all <- suppressWarnings(as.integer(.pmi_col(meta, "META_ID")))
    if (anyDuplicated(mid_all[!is.na(mid_all)])) next
    meta_max  <- max(meta_ids)
    akm       <- .pmi_build_altkey(meta)
    n_loggers <- .pmi_logger_count(meta)

    cells <- as.character(people[[mcol]])
    # The cells as the submitter wrote them, trimmed, as the "In your file"
    # column of the Your file tab shows them. They are read now because the
    # column is rewritten below, and the finding for each rewritten row quotes
    # the original cell.
    sent_txt <- trimws(.yf_chr(people[mcol])[[1]])
    res   <- lapply(cells, .pmi_resolve_cell, meta_ids = meta_ids, meta_max = meta_max, akm = akm)
    status <- vapply(res, `[[`, character(1), "status")

    new_cells <- cells; adv <- list()

    # Steps (2) and (3), plus the keyword case: rewrite the Excel-mangled cells,
    # the alternate-key cells and the cells with the keyword "all" into numeric
    # meta_id references, for the downstream join.
    for (i in seq_along(res)) {
      r <- res[[i]]
      if (r$status %in% c("excel", "altkey", "keyword") && nzchar(r$new_value) &&
          !identical(trimws(cells[i]), r$new_value)) {
        new_cells[i] <- r$new_value
        adv[[length(adv) + 1L]] <- list(row = i, orig = cells[i], new = r$new_value,
                                        method = r$method, detail = r$detail)
      }
    }

    # Shared ownership. When all authors with a META_ID wrote the same value,
    # they are taken to co-own everything, so a coverage gap or an unreadable
    # value is resolved by giving each of them all rows. When their values
    # differ and there is a gap, the cross-reference check raises the Critical
    # instead, because a real split between authors must not be overridden.
    nonempty <- trimws(cells[status != "empty"])
    covered  <- sort(unique(unlist(lapply(res, function(r)
      if (r$status %in% c("clean", "keyword", "excel", "altkey")) r$ids else integer(0)))))
    if (length(nonempty) && length(unique(nonempty)) == 1L &&
        !setequal(covered, meta_ids)) {
      full <- .pmi_compress_ranges(meta_ids)
      det  <- .pmi_shared_detail(nonempty[1], covered, meta_ids, n_loggers)
      for (i in seq_along(res)) {
        if (res[[i]]$status == "empty") next
        if (!identical(trimws(new_cells[i]), full)) {
          new_cells[i] <- full
          adv[[length(adv) + 1L]] <- list(row = i, orig = cells[i], new = full,
                                          method = "shared_all", detail = det)
        }
      }
    }

    if (length(adv)) {
      people[[mcol]] <- new_cells
      norm_data[[id]][[ppl_nm]] <- people
      col_name <- names(people)[mcol]
      if (exists("record_transformation", mode = "function")) {
        for (a in adv)
          record_transformation(id, stage = "owner_linkage", kind = "coerce_value",
            sheet = "PEOPLE", column = col_name, original = a$orig, canonical = a$new,
            n_affected = 1L, sample = NA_character_, note = a$detail)
      }
      # The Adjusted finding goes through the validator results (sl_results), so
      # it reaches the report, _FLAGS.csv and BATCH_SUMMARY. It does not go
      # through .record_special_flag, which would also add it as a row-level
      # finding and count it twice (see owner_linkage_autofill_batch).
      methods <- paste(unique(vapply(adv, `[[`, character(1), "method")), collapse = ", ")
      # The rewritten rows, each with a line saying how the cell was read. If a
      # row was rewritten more than once, only the last rewrite counts. Each
      # line reads "We changed X to Y.", with X the cell as the submitter wrote
      # it (sent_txt) and Y the value written, so that a cell such as 44930 can
      # be tied to its line.
      line_of <- function(a) {
        x <- sent_txt[a$row]
        if (is.na(x)) return(NA_character_)
        switch(a$method,
          excel = if (!is.na(suppressWarnings(as.numeric(x))))
              sprintf(paste("We changed %s to %s. Excel stores a date or time as a number like this,",
                            "which usually means Excel changed a range you typed."), x, a$new)
            else sprintf(paste("We changed %s to %s. It looked like a date or time, which usually",
                               "means Excel changed a range you typed."), x, a$new),
          keyword = sprintf("We changed '%s' to %s, because it means every row.", x, a$new),
          altkey = sprintf(paste("We changed %s to %s. It listed logger or time series identifiers",
                                 "instead of row numbers."), x, a$new),
          shared_all = sprintf(paste("We changed %s to %s. Every author listed the same value, so",
                                     "all rows go to all of them."), x, a$new),
          NA_character_)
      }
      adv_rows <- vapply(adv, function(a) as.integer(a$row), integer(1))
      last <- !duplicated(adv_rows, fromLast = TRUE)
      lines <- vapply(adv[last], line_of, character(1))
      per_row <- data.frame(sheet = ppl_nm, row = adv_rows[last], column = col_name,
                            flag_code = "PEOPLE_LINKAGE_RECOVERED", severity = "ADJUSTED",
                            detail = lines, rdi = NA_character_, stringsAsFactors = FALSE)
      per_row <- per_row[!is.na(per_row$detail), , drop = FALSE]
      results[[id]] <- list(
        flags = make_flag("ADJUSTED", "people_linkage_recovered", col_name,
          paste0("PEOPLE meta_id reconstructed (", methods, "). ",
                 adv[[1]]$detail, " You can verify this."), sugg),
        per_row = if (nrow(per_row)) per_row[order(per_row$row), , drop = FALSE] else empty_pr)
      message(sprintf("  [%s] owner-linkage recover: %d cell(s) rewritten (%s)", id, length(adv),
                      paste(unique(vapply(adv, `[[`, character(1), "method")), collapse = ",")))
    }
    }, error = function(e) {
      .note_check_error("owner_linkage_recover", id, e)
      warning(sprintf(
      "owner_linkage_recover [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  list(norm_data = norm_data, results = results)
}


# =============================================================================
# SECTION 1D - VEGETATION / TRAIT AVAILABILITY DEFAULT-TO-NO
# =============================================================================
# SPECIES_COMPOSITION and SPECIES_TRAIT in the Metadata sheet are Yes/No flags
# that say whether such data exist. They are Critical columns, so leaving them
# empty fails the dataset (SCHEMA_EMPTY_COLUMN, or a missing value in a required
# column). But an empty flag just means "no such data", so every empty cell is
# set to "NO". This is done cell by cell, so both a completely empty and a
# partly empty column are fixed. Because it happens in phase_clean, the later
# schema check never sees a gap.
#
# MULTILAYER_VEGETATION is left out on purpose. It is only Minor, and it
# describes the vegetation instead of saying whether data exist, so filling in
# "NO" would assert something unknown. An empty value there stays a harmless
# Minor. The default for the two flags above gives no finding to the submitter;
# it is only written to the transformations log.

.VEG_TRAIT_YESNO_COLS <- c("SPECIES_COMPOSITION", "SPECIES_TRAIT")

#' Sets empty SPECIES_COMPOSITION and SPECIES_TRAIT cells in the Metadata sheet
#' to "NO".
#' Returns norm_data, which the caller assigns.
#' @noRd
default_veg_trait_no_batch <- function(norm_data) {
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (!is.list(sheets)) next
    meta_nm <- grep("^metadata$", names(sheets), ignore.case = TRUE, value = TRUE)[1]
    if (is.na(meta_nm)) next
    meta <- sheets[[meta_nm]]
    if (is.null(meta) || !is.data.frame(meta) || nrow(meta) == 0L) next

    nm_up   <- toupper(trimws(names(meta)))
    changed <- FALSE
    for (target in .VEG_TRAIT_YESNO_COLS) {
      ci <- which(nm_up == target)
      if (!length(ci)) {
        # The column is missing, e.g., because clean_ghosts() dropped a blank
        # one when the file was read. Add it so the default still applies: a
        # missing flag means "no such data", just as an empty one does.
        meta[[target]] <- NA_character_
        nm_up <- toupper(trimws(names(meta)))
        ci <- which(nm_up == target)
      }
      ci    <- ci[1]
      col   <- meta[[ci]]
      empty <- is.na(col) | !nzchar(trimws(as.character(col)))
      n     <- sum(empty)
      if (n == 0L) next
      meta[[ci]][empty] <- "NO"
      changed <- TRUE
      cname <- names(meta)[ci]
      if (exists("record_transformation", mode = "function")) {
        record_transformation(
          id, stage = "default_veg_trait", kind = "coerce_value",
          sheet = "METADATA", column = cname,
          original = "(empty)", canonical = "NO", n_affected = n,
          sample = .format_row_index_sample(which(empty)),
          note = sprintf(paste0("Empty %s set to 'NO': a blank in this yes/no ",
                                "column means there is no such data."), cname))
      }
      message(sprintf("  [%s] %s: %d empty cell(s) defaulted to 'NO'", id, cname, n))
    }
    if (changed) norm_data[[id]][[meta_nm]] <- meta
    }, error = function(e) {
      .note_check_error("default_veg_trait_no", id, e)
      warning(sprintf(
      "default_veg_trait_no [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}


# =============================================================================
# SECTION 2 - CANONICALISE LOGGER_TYPE
# =============================================================================

# LOGGER_TYPE canonicaliser.
#
# Some submitters enter LOGGER_TYPE codes that do not exist (e.g., "TMS5",
# "TMS6", ..., "TMS32") instead of the model name ("TMS4"). The usual cause is
# Excel's fill-down: it takes a cell such as "TMS4" for the start of a numeric
# series and counts up the number. The other cause is a per-device identifier
# typed into LOGGER_TYPE, where it does not belong (it goes in LOGGER_CODE).
# Left as they are, such codes cause three problems:
#   * plot_timeseries() splits by MEASUREMENT, LOGGER_TYPE and SENSOR_CODE,
#     so it makes one plot per LOGGER_TYPE, e.g., 29 or more spurious plots for
#     a study with one logger model.
#   * validate_sensor_length() does not recognise the device, so the
#     SENSOR_LENGTH checks skip rows that should be checked under the TMS4
#     spanning-sensor rule.
#   * Device-type totals in BEXIS are split over several codes.
#
# TMS1, TMS2 and TMS3 are real older TOMST generations, so they are not errors.
# They measure the same variables, but their older bodies are more prone to
# mechanical damage and some thermometers sat on the surface. Only TMS5 and
# higher are folded into TMS4. TMS1 to TMS4 are left untouched, which keeps the
# genuine differences between generations.
#
# Design: the rules are in a curated CSV
# (inst/report/assets/logger_type_canon.csv). Each row is a regular expression
# and a canonical name, and the first match wins. Only documented patterns are
# applied, with no fuzzy matching, so adding a rule is a one-line edit of the
# CSV. The one rule so far folds TMS5 and higher into TMS4:
#   ^TMS([5-9]|\d\d+)$ -> TMS4
#
# The result has the same shape as that of validate_sensor_length: list(flags,
# per_row, sheets), where `sheets` holds the corrected Metadata sheet.
# phase_validate merges flags and per_row into sl_results with
# merge_sh_into_sl(), so nothing else needs to change.
#
# Severity: the finding is Adjusted, like every automatic correction. The
# pattern is unambiguous, but the correction still changes data the submitter
# wrote, so it is always listed for the submitter to check.
#
# This runs in phase_clean (phases.R), after canonicalise_levels_batch and
# before derive_date_components_batch. It therefore runs before
# validate_sensor_length in phase_validate, which sees the corrected LOGGER_TYPE
# and so classifies the spanning soil-moisture sensor correctly.
# =============================================================================


# =============================================================================
# CONSTANTS
# =============================================================================

.LT_COLUMN <- "LOGGER_TYPE"

.LT_CSV_CANDIDATES <- c(
  file.path("assets",        "logger_type_canon.csv")
)


# =============================================================================
# LOOKUP LOAD - cached per session
# =============================================================================

.canonicalise_logger_type_env <- new.env(parent = emptyenv())

.load_logger_type_canon <- function(path = NULL) {
  if (!is.null(.canonicalise_logger_type_env$rules)) {
    return(.canonicalise_logger_type_env$rules)
  }
  if (is.null(path)) {
    path <- .mebr_find_asset("logger_type_canon.csv", .LT_CSV_CANDIDATES)
    if (is.na(path)) {
      warning("[canonicalise_logger_type] logger_type_canon.csv not found; ",
              "canonicalisation will be a no-op.")
      .canonicalise_logger_type_env$rules <- data.frame()
      return(.canonicalise_logger_type_env$rules)
    }
  }
  csv <- utils::read.csv(path, stringsAsFactors = FALSE,
                           fileEncoding = "UTF-8")
  required <- c("pattern", "canonical")
  if (!all(required %in% names(csv))) {
    stop("[canonicalise_logger_type] CSV missing required columns: ",
         paste(setdiff(required, names(csv)), collapse = ", "))
  }
  .canonicalise_logger_type_env$rules <- csv
  csv
}

.reset_logger_type_cache <- function() {
  if (exists("rules", envir = .canonicalise_logger_type_env)) {
    rm("rules", envir = .canonicalise_logger_type_env)
  }
  invisible(NULL)
}


# =============================================================================
# HELPERS
# =============================================================================

# Columns are looked up with find_col() in flags.R, which ignores case,
# surrounding spaces and a trailing `*`.

#' For one LOGGER_TYPE value, find the first matching rule (or NULL).
#' Match is case-insensitive (the `ignore.case = TRUE` below) and anchored
#' by whatever the pattern author wrote. Rules typically include ^ and $
#' to be strict.
#' @keywords internal
#' @noRd
.lt_match_rule <- function(value, rules) {
  if (is.null(rules) || nrow(rules) == 0L) return(NULL)
  if (is.na(value) || !nzchar(trimws(value))) return(NULL)
  v <- trimws(value)
  for (i in seq_len(nrow(rules))) {
    if (grepl(rules$pattern[i], v, ignore.case = TRUE, perl = TRUE)) {
      return(list(row = i,
                   pattern = rules$pattern[i],
                   canonical = rules$canonical[i],
                   description = if ("description" %in% names(rules))
                     rules$description[i] else NA_character_))
    }
  }
  NULL
}

.lt_empty_flags <- function() {
  data.frame(severity = character(0), flag = character(0),
             column = character(0), description = character(0),
             suggestion = character(0), stringsAsFactors = FALSE)
}

.lt_empty_per_row <- function() {
  data.frame(sheet = character(0), row = integer(0), column = character(0),
             flag_code = character(0), severity = character(0),
             detail = character(0), rdi = character(0),
             stringsAsFactors = FALSE)
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Canonicalise LOGGER_TYPE values on one dataset.
#'
#' @param sheets      Named list of sheets for one dataset (per-dataset
#'                    entry of norm$data).
#' @param identifier  Dataset id - used for log messages + transformation
#'                    record keying.
#' @return list(sheets, flags, per_row) where sheets is the mutated
#'   input (METADATA's LOGGER_TYPE column rewritten in place for
#'   matched rows).
#' @noRd
canonicalise_logger_type <- function(sheets, identifier = NULL) {
  empty_result <- list(sheets = sheets,
                        flags   = .lt_empty_flags(),
                        per_row = .lt_empty_per_row())
  if (is.null(sheets) || length(sheets) == 0L) return(empty_result)

  meta_nm <- grep("^metadata$", names(sheets),
                   ignore.case = TRUE, value = TRUE)[1]
  if (is.na(meta_nm)) return(empty_result)
  meta <- sheets[[meta_nm]]
  if (is.null(meta) || !is.data.frame(meta) || nrow(meta) == 0L) {
    return(empty_result)
  }

  lt_idx <- find_col(meta, .LT_COLUMN)
  if (is.na(lt_idx)) return(empty_result)

  rdi_idx <- find_col(meta, "RAW_DATA_IDENTIFIER")
  rdis <- if (is.na(rdi_idx)) rep(NA_character_, nrow(meta))
          else as.character(meta[[rdi_idx]])

  rules <- .load_logger_type_canon()
  if (nrow(rules) == 0L) return(empty_result)

  lt_raw <- as.character(meta[[lt_idx]])
  lt_new <- lt_raw
  matched <- rep(NA_integer_, length(lt_raw))

  for (i in seq_along(lt_raw)) {
    hit <- .lt_match_rule(lt_raw[i], rules)
    if (is.null(hit)) next
    # Skip no-op rewrites (value already matches canonical).
    if (identical(trimws(lt_raw[i]), trimws(hit$canonical))) next
    lt_new[i] <- hit$canonical
    matched[i] <- hit$row
  }

  changed_mask <- !is.na(matched)
  if (!any(changed_mask)) return(empty_result)

  meta[[lt_idx]] <- lt_new
  sheets[[meta_nm]] <- meta

  # One row-level record per coerced row, for the tab in the for-review
  # workbook.
  per_row <- data.frame(
    sheet     = meta_nm,
    row       = as.integer(which(changed_mask)),
    column    = .LT_COLUMN,
    flag_code = "LOGGER_TYPE_CANONICALISED",
    severity  = "ADJUSTED",
    detail    = sprintf("LOGGER_TYPE '%s' -> '%s' (pattern: %s)",
                          lt_raw[changed_mask],
                          lt_new[changed_mask],
                          rules$pattern[matched[changed_mask]]),
    rdi       = rdis[changed_mask],
    stringsAsFactors = FALSE
  )

  # One aggregate ADJUSTED flag describing the coercion across this dataset.
  orig_unique <- unique(lt_raw[changed_mask])
  new_unique  <- unique(lt_new[changed_mask])
  orig_sample <- paste(utils::head(orig_unique, 10), collapse = ", ")
  orig_tail   <- if (length(orig_unique) > 10)
    sprintf(" (+%d more)", length(orig_unique) - 10) else ""
  rule_desc <- if ("description" %in% names(rules))
    unique(na.omit(rules$description[matched[changed_mask]])) else character(0)
  rule_note <- if (length(rule_desc) > 0L) paste(rule_desc, collapse = " ")
               else ""

  desc <- sprintf(
    paste0("%d METADATA row(s) had LOGGER_TYPE coerced to canonical form via ",
           "curated patterns. Coerced values: %s%s -> %s. %s"),
    sum(changed_mask), orig_sample, orig_tail,
    paste(new_unique, collapse = ", "),
    rule_note
  )
  sugg <- paste(
    "Verify the coercion. If different product variants were genuinely",
    "deployed, give them distinct LOGGER_TYPE values in your file (e.g.",
    "'TMS4' vs 'TMS4-Extreme'), with per-device identity in LOGGER_CODE",
    "rather than LOGGER_TYPE, and upload it again."
  )

  flag_row <- make_flag(
    severity    = "ADJUSTED",
    flag        = "LOGGER_TYPE_CANONICALISED",
    column      = .LT_COLUMN,
    description = desc,
    suggestion  = sugg
  )

  # Transformation log - one record per dataset summarising the coercion.
  if (!is.null(identifier) &&
      exists("record_transformation", mode = "function")) {
    record_transformation(
      identifier = identifier,
      stage      = "canonicalise_logger_type",
      kind       = "canonicalise",
      sheet      = meta_nm,
      column     = .LT_COLUMN,
      original   = orig_sample,
      canonical  = paste(new_unique, collapse = ", "),
      n_affected = sum(changed_mask),
      sample     = paste(utils::head(which(changed_mask), 5),
                          collapse = ", "),
      note       = sprintf(paste0("%d row(s) had LOGGER_TYPE rewritten to ",
                                    "canonical form. %s"),
                             sum(changed_mask),
                             if (nzchar(rule_note)) rule_note else
                               "Match rule from logger_type_canon.csv.")
    )
  }

  message(sprintf(
    "  [%s] LOGGER_TYPE canonicalised: %d row(s), '%s' -> '%s'.",
    identifier %||% "unknown", sum(changed_mask),
    orig_sample, paste(new_unique, collapse = ", ")))

  list(sheets = sheets,
       flags   = flag_row,
       per_row = per_row)
}


#' Batch wrapper. Returns list(results, norm_data). The caller takes the changed
#' norm_data and, for each identifier, the $flags and $per_row structures, and
#' merges them into sl_results.
#' @noRd
canonicalise_logger_type_batch <- function(norm_data) {
  if (is.null(norm_data) || length(norm_data) == 0L) {
    return(list(norm_data = norm_data, results = list()))
  }
  results <- setNames(vector("list", length(norm_data)), names(norm_data))
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) {
      results[[id]] <- list(flags = .lt_empty_flags(),
                             per_row = .lt_empty_per_row())
      next
    }
    res <- canonicalise_logger_type(sheets, identifier = id)
    norm_data[[id]] <- res$sheets
    results[[id]] <- list(flags = res$flags, per_row = res$per_row)
    }, error = function(e) {
      .note_check_error("canonicalise_logger_type", id, e)
      warning(sprintf(
      "canonicalise_logger_type [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  list(norm_data = norm_data, results = results)
}


# =============================================================================
# SECTION 3 - CANONICALISE META_ID
# =============================================================================

# Strict automatic renumbering of duplicated META_ID values.
#
# The cross-reference check (validate_crossref.R) raises the Critical
# duplicate_meta_id when the Metadata sheet has repeated META_ID values. Asking
# the submitter to renumber and upload again is a lot of work for what is often
# a mechanical fix. So this step renumbers the duplicates itself, but only when
# the link from the People sheet to the Metadata rows keeps its meaning. The
# People META_ID column lists the Metadata rows an author owns. The renumbering
# is applied only in these cases:
#
#   Case 1   The People sheet is empty or has no META_ID column. There is no
#            link to keep, so renumbering the Metadata sheet costs nothing.
#   Case 2   No People META_ID cell is filled, or every filled cell is
#            unreadable text (e.g., the template's instruction text or a
#            logger serial number). The link was already broken, and the text
#            is not interpreted.
#   Case 3   No filled People cell holds single row numbers, e.g., "5" or
#            "1,3". All filled cells hold only ranges (e.g., "1-24"), keywords
#            (e.g., "All") or unreadable text. A range or keyword cell is taken
#            to mean "this person covers all rows", so after the renumbering it
#            is rewritten to "1-M", where M is the new number of Metadata rows.
#            The ranges are not checked against the Metadata rows.
#   Case 4   The People sheet lists exactly one author (first plus last name,
#            ignoring case). That author owns every Metadata row, so their
#            references are replaced by the full range "1-M".
#   Case 4b  Several authors all wrote the identical META_ID cell. They
#            co-own the same rows, so there is no split to preserve, and their
#            references are replaced by "1-M" as well.
#
# Every other case is unsafe: several authors with different META_ID cells, at
# least one of which lists single row numbers. An example is two authors who
# both refer to META_ID 1 when two rows have that META_ID. The app does not know
# which author meant which renumbered row, and a guess could give a row to the
# wrong author in the BEXIS publication. The Critical duplicate_meta_id then
# stays, and the submitter resolves it.
#
# This step runs in phase_clean (phases.R), before the checks in phase_validate,
# like the other canonicalising steps.
#
# Output: the changed Metadata and People sheets, and a record in the
# transformations log. When the safety check rejects a dataset, nothing is
# changed and the duplicate_meta_id Critical is raised as it would be without
# this step.
# =============================================================================


# =============================================================================
# CONSTANTS
# =============================================================================

.MID_COLUMN <- "META_ID"

# "All" / "all" keyword treated as covering every META_ID.
.MID_KEYWORD_ALL <- c("ALL", "EVERYTHING", "WHOLE")

# Patterns for PEOPLE.META_ID parsing. Each row's raw string is assigned
# to exactly one category.
.MID_PATTERN_RANGE      <- "^\\s*\\d+\\s*[-\u2013]\\s*\\d+\\s*$"
.MID_PATTERN_INTEGER    <- "^\\s*\\d+\\s*$"
.MID_PATTERN_INT_LIST   <- "^\\s*\\d+(\\s*[,;]\\s*\\d+)+\\s*$"


# =============================================================================
# INTERNAL HELPERS
# =============================================================================

# Columns are looked up with find_col() in flags.R, which ignores case,
# surrounding spaces and a trailing `*`.

#' Classify one PEOPLE.META_ID cell. Returns a list with:
#'   $category  one of "empty", "garbage", "range", "keyword", "specific"
#'   $values    integer vector of specifically-referenced META_IDs (for
#'              "specific" and "range" categories); empty for others
#' @keywords internal
#' @noRd
.mid_classify_cell <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(trimws(as.character(x)))) {
    return(list(category = "empty", values = integer(0)))
  }
  s <- trimws(as.character(x))
  if (toupper(s) %in% .MID_KEYWORD_ALL) {
    return(list(category = "keyword", values = integer(0)))
  }
  if (grepl(.MID_PATTERN_RANGE, s)) {
    # Parse both endpoints - the explicit split on `-` or en-dash.
    parts <- suppressWarnings(as.integer(
      strsplit(s, "\\s*[-\u2013]\\s*")[[1]]
    ))
    if (length(parts) == 2L && all(!is.na(parts)) && parts[1] <= parts[2]) {
      return(list(category = "range",
                  values   = seq.int(parts[1], parts[2])))
    }
  }
  if (grepl(.MID_PATTERN_INTEGER, s)) {
    return(list(category = "specific",
                values   = suppressWarnings(as.integer(s))))
  }
  if (grepl(.MID_PATTERN_INT_LIST, s)) {
    ints <- suppressWarnings(as.integer(
      strsplit(s, "\\s*[,;]\\s*")[[1]]
    ))
    ints <- ints[!is.na(ints)]
    if (length(ints) > 0L) {
      return(list(category = "specific", values = ints))
    }
  }
  list(category = "garbage", values = integer(0))
}

#' Count unique authors in PEOPLE (case-insensitive, whitespace-tolerant).
#' Returns 0 when no identifiable author rows exist.
#' @keywords internal
#' @noRd
.mid_count_unique_authors <- function(people_df) {
  if (is.null(people_df) || nrow(people_df) == 0L) return(0L)
  fn_idx <- find_col(people_df, "FIRSTNAME")
  ln_idx <- find_col(people_df, "LASTNAME")
  if (is.na(fn_idx) && is.na(ln_idx)) return(0L)
  fn <- if (is.na(fn_idx)) "" else trimws(as.character(people_df[[fn_idx]]))
  ln <- if (is.na(ln_idx)) "" else trimws(as.character(people_df[[ln_idx]]))
  fn[is.na(fn)] <- ""; ln[is.na(ln)] <- ""
  full <- tolower(trimws(paste(fn, ln)))
  full <- full[nzchar(full)]
  length(unique(full))
}

#' Decide whether auto-fix is safe for this METADATA/PEOPLE pair.
#' Returns a classification tag + a short reason for the transformation log.
#' @keywords internal
#' @noRd
.mid_classify_safety <- function(metadata_df, people_df, dup_values) {
  # Case 1: PEOPLE absent or no META_ID column.
  if (is.null(people_df) || nrow(people_df) == 0L) {
    return(list(case = "case_1_no_people",
                 reason = "PEOPLE sheet is empty."))
  }
  pid_idx <- find_col(people_df, .MID_COLUMN)
  if (is.na(pid_idx)) {
    return(list(case = "case_1_no_people",
                 reason = "PEOPLE sheet has no META_ID column."))
  }

  # Classify every PEOPLE.META_ID cell.
  raw <- as.character(people_df[[pid_idx]])
  cells <- lapply(raw, .mid_classify_cell)
  categories <- vapply(cells, `[[`, character(1), "category")

  # Case 2: no cell is filled, or every filled cell is unreadable text.
  non_empty <- categories != "empty"
  if (!any(non_empty) || all(categories[non_empty] == "garbage")) {
    return(list(case = "case_2_garbage",
                 reason = paste("All PEOPLE.META_ID values are either",
                                "empty or unparseable text (submission",
                                "template instruction, logger serial, etc.);",
                                "no primary-key link to preserve.")))
  }

  # Collect specific-value references (if any).
  specific_vals <- integer(0)
  for (c in cells) {
    if (identical(c$category, "specific")) {
      specific_vals <- c(specific_vals, c$values)
    }
  }
  specific_vals <- unique(specific_vals)
  overlap <- intersect(specific_vals, suppressWarnings(as.integer(dup_values)))

  # Case 3: PEOPLE uses only range + keyword + empty + garbage (no
  # specific-value references). The ranges inherently describe "spans
  # of rows", which we can rewrite to cover the new sequence.
  if (length(specific_vals) == 0L) {
    return(list(case = "case_3_range_only",
                 reason = paste("All PEOPLE.META_ID entries are range",
                                "expressions or keywords (no specific-value",
                                "references); ranges will be rewritten to",
                                "cover the new sequence.")))
  }

  # Case 4: single unique author. Specific-value references collapse to
  # "this one author covers all rows" because there is only one author.
  if (.mid_count_unique_authors(people_df) == 1L) {
    return(list(case = "case_4_single_author",
                 reason = paste("PEOPLE lists a single unique author;",
                                "their META_ID references will be",
                                "generalised to cover every row after",
                                "renumbering.")))
  }

  # Case 4b: several authors who all wrote the same META_ID reference. They
  # co-own the same rows, so there is no split between authors to preserve. As
  # in the single-author case, their references become "all rows", and the
  # renumbering cannot give a row to the wrong author. Row identity, and with it
  # the link between the timeseries and the Metadata rows, is carried by
  # Raw_data_identifier, which the renumbering leaves untouched.
  if (length(unique(trimws(raw[non_empty]))) == 1L) {
    return(list(case = "case_4b_identical_authors",
                 reason = paste("PEOPLE lists multiple authors who all give the",
                                "identical META_ID reference; they co-own the",
                                "same rows, so references generalise to cover",
                                "every row after renumbering.")))
  }

  # Case 5 and beyond: several authors give different META_ID cells and at least
  # one lists specific row numbers. The renumbering changes every META_ID, so
  # the app cannot tell which author meant which renumbered row, whether or not
  # those numbers are among the duplicated ones.
  list(case = "unsafe",
        reason = sprintf(paste("PEOPLE has %d unique authors referencing",
                                "specific META_ID value(s) that are",
                                "duplicated in METADATA (%s). Cannot",
                                "disambiguate which author intended which",
                                "renumbered row; auto-fix skipped."),
                          .mid_count_unique_authors(people_df),
                          paste(utils::head(overlap, 5), collapse = ", ")))
}

#' Rewrite PEOPLE.META_ID values in line with auto-renumbering. Non-empty
#' non-garbage cells become a canonical "1-M" range covering the new
#' METADATA row count. Garbage and empty cells are left untouched - we
#' don't invent data, and leaving garbage in place preserves the evidence
#' that the submitter never maintained this column.
#' @keywords internal
#' @noRd
.mid_rewrite_people_refs <- function(people_df, new_meta_count) {
  if (is.null(people_df) || nrow(people_df) == 0L) return(people_df)
  pid_idx <- find_col(people_df, .MID_COLUMN)
  if (is.na(pid_idx)) return(people_df)
  new_range <- if (new_meta_count == 1L) "1" else
                sprintf("1-%d", as.integer(new_meta_count))
  raw <- as.character(people_df[[pid_idx]])
  for (i in seq_along(raw)) {
    cl <- .mid_classify_cell(raw[i])
    if (cl$category %in% c("empty", "garbage")) next
    people_df[[pid_idx]][i] <- new_range
  }
  people_df
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Auto-renumber duplicated META_ID values on one dataset's sheets, if
#' the PEOPLE cross-reference structure permits it without ambiguity.
#'
#' @param sheets      Named list of sheets for one dataset. Modified
#'                    in-place conceptually - the returned sheets replace
#'                    the input.
#' @param identifier  Dataset id, used to key the transformation-log
#'                    record. NULL silences logging.
#' @return list with elements:
#'   $sheets  the (possibly) modified sheets
#'   $status  one of "no_duplicates", "renumbered_<case>", "unsafe"
#'   $case    the safety classification tag, or "no_duplicates"
#'   $n_before, $n_after  row-count snapshots, identical by construction
#'   $reason  the short reason of the safety classification (NA when there are no duplicates)
#' @noRd
canonicalise_meta_id <- function(sheets, identifier = NULL) {
  default_result <- list(sheets = sheets, status = "no_duplicates",
                          case = "no_duplicates",
                          n_before = 0L, n_after = 0L,
                          reason = NA_character_)
  if (is.null(sheets) || length(sheets) == 0L) return(default_result)

  meta_nm <- grep("^metadata$", names(sheets),
                   ignore.case = TRUE, value = TRUE)[1]
  if (is.na(meta_nm)) return(default_result)
  meta <- sheets[[meta_nm]]
  if (is.null(meta) || !is.data.frame(meta) || nrow(meta) == 0L) {
    return(default_result)
  }

  mid_idx <- find_col(meta, .MID_COLUMN)
  if (is.na(mid_idx)) return(default_result)

  mid_vec <- trimws(as.character(meta[[mid_idx]]))
  # Empty META_ID cells are skipped, as they are not duplicates. The schema
  # check reports a META_ID column that is empty on every row, but not a single
  # empty cell.
  populated <- !is.na(mid_vec) & nzchar(mid_vec)
  dup_mask  <- populated & duplicated(mid_vec) |
               populated & duplicated(mid_vec, fromLast = TRUE)
  if (!any(dup_mask)) return(default_result)

  dup_values <- unique(mid_vec[dup_mask])

  # Classify safety against PEOPLE.
  people_nm <- grep("^people$", names(sheets),
                     ignore.case = TRUE, value = TRUE)[1]
  people <- if (!is.na(people_nm)) sheets[[people_nm]] else NULL
  safety <- .mid_classify_safety(meta, people, dup_values)

  if (identical(safety$case, "unsafe")) {
    # No mutation; CRITICAL duplicate_meta_id flag will fire downstream.
    return(list(sheets = sheets, status = "unsafe", case = safety$case,
                n_before = nrow(meta), n_after = nrow(meta),
                reason = safety$reason))
  }

  # Apply renumber: sequential 1..N in row order preserves original
  # ordering while guaranteeing uniqueness. Cast back to character because
  # submitter data often arrives as text and we don't want to force an
  # int/character column-type flip mid-pipeline.
  new_ids <- as.character(seq_len(nrow(meta)))
  orig_meta_vals <- mid_vec
  meta[[mid_idx]] <- new_ids
  sheets[[meta_nm]] <- meta

  # Rewrite PEOPLE.META_ID references when a people sheet exists and
  # carries a META_ID column. Garbage/empty cells stay; everything else
  # becomes the new "1-M" range.
  if (!is.na(people_nm) && !is.null(people) && nrow(people) > 0L) {
    sheets[[people_nm]] <- .mid_rewrite_people_refs(people, nrow(meta))
  }

  # One transformations-log record for the dataset, covering the renumbering and
  # the rewriting of the People references. `n_affected` counts all the Metadata
  # rows touched, not only the duplicated ones, because the whole column is
  # renumbered.
  if (!is.null(identifier) &&
      exists("record_transformation", mode = "function")) {
    sample_orig <- paste(utils::head(dup_values, 5), collapse = ", ")
    tail_hint   <- if (length(dup_values) > 5L)
      sprintf(" (+%d more)", length(dup_values) - 5L) else ""
    note <- sprintf(paste0("Duplicate META_ID values detected (%s%s). ",
                             "Safety case '%s': %s Renumbered METADATA ",
                             "rows sequentially 1..%d in submission row ",
                             "order; rewrote %s PEOPLE.META_ID references ",
                             "to '1-%d'. You can verify the new mapping ",
                             "matches the intended ownership."),
                     sample_orig, tail_hint, safety$case, safety$reason,
                     nrow(meta),
                     if (!is.na(people_nm) && !is.null(people))
                       "the" else "no",
                     nrow(meta))
    record_transformation(
      identifier = identifier,
      stage      = "canonicalise_meta_id",
      kind       = "derive",
      sheet      = meta_nm,
      column     = .MID_COLUMN,
      original   = sample_orig,
      canonical  = sprintf("1..%d", nrow(meta)),
      n_affected = sum(orig_meta_vals != new_ids),
      sample     = paste(utils::head(seq_len(nrow(meta)), 5),
                           collapse = ", "),
      note       = note
    )
  }

  message(sprintf(
    "  [%s] META_ID auto-renumbered (%s): %d duplicate value(s) -> %d distinct sequential IDs.",
    identifier %||% "unknown", safety$case,
    length(dup_values), nrow(meta)))

  list(sheets = sheets,
       status = sprintf("renumbered_%s", safety$case),
       case   = safety$case,
       n_before = nrow(meta),
       n_after  = nrow(meta),
       reason   = safety$reason)
}


#' Batch wrapper - iterate every dataset, apply auto-renumber where safe.
#' Mirrors derive_date_components_batch / canonicalise_levels_batch.
#' @noRd
canonicalise_meta_id_batch <- function(norm_data) {
  if (is.null(norm_data) || length(norm_data) == 0L) return(norm_data)
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) next
    res <- canonicalise_meta_id(sheets, identifier = id)
    norm_data[[id]] <- res$sheets
    }, error = function(e) {
      .note_check_error("canonicalise_meta_id", id, e)
      warning(sprintf(
      "canonicalise_meta_id [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}


# =============================================================================
# DUPLICATE METADATA ROWS: NOT COLLAPSED
# =============================================================================
# Repeated Metadata rows are never removed, not even rows that are identical in
# every column (a whole-row copy-paste, e.g., of a TMS-4 soil-moisture sensor).
# Collapsing them into one row, when the identifier had measurements without a
# value conflict, would let such datasets pass. A copy may stand for a sensor
# whose measurements were meant to be in the file but are missing, and only the
# submitter can say which. The rows therefore reach CROSSREF_DUPLICATE_KEY,
# which asks which sensor each row is for.


#' Remove repeated timeseries rows that are identical in every column.
#'
#' Some submissions record the same measurement more than once at the same date
#' and time (an export artefact). A row is removed only when it is identical
#' byte for byte to another row in every column. As the date and time columns
#' are part of the row, the repeat has the same Raw_data_identifier, date, time
#' and value, so it is the same data point recorded twice and removing it loses
#' nothing. Rows are never compared by value alone: the same value at different
#' times (a flatlining sensor) stays, and so do two different values at one date
#' and time, which the TS_VALUE_CONFLICT check reports. The comparison runs
#' after canonicalise_time, so times are compared in their canonical HH:MM:SS
#' form.
#'
#' @return list(sheets, status, rows_removed, flags, per_row). `flags` is the
#'   Adjusted ts_duplicate_row_collapsed finding, sent through the validator
#'   results.
#' @noRd
collapse_duplicate_timeseries_rows <- function(sheets, identifier = NULL) {
  empty_flags <- data.frame(severity = character(0), flag = character(0),
                            column = character(0), description = character(0),
                            suggestion = character(0), stringsAsFactors = FALSE)
  empty_pr <- data.frame(row = integer(0), detail = character(0),
                         stringsAsFactors = FALSE)
  result <- function(sheets, status = "no_duplicates", removed = 0L,
                     flags = empty_flags) {
    list(sheets = sheets, status = status, rows_removed = removed,
         flags = flags, per_row = empty_pr)
  }
  if (is.null(sheets) || length(sheets) == 0L) return(result(sheets))

  ts_names <- if (exists("find_ts_sheets", mode = "function"))
    find_ts_sheets(sheets) else character(0)
  ts_names <- intersect(ts_names, names(sheets))
  # Keep only sheets that have both a Raw_data_identifier column and a time
  # column. find_ts_sheets() looks at the Raw_data_identifier column alone.
  # Otherwise, a sheet of counts that merely carries that column would be
  # included, e.g., "Species details", where identical rows can be repeated
  # observations. An identical row is only safe to drop on a real timeseries
  # sheet. The test is is_timeseries_sheet(), which canonicalise_time_sheet()
  # also uses. If it is not available, the sheets found by find_ts_sheets() are
  # used as they are.
  if (exists("is_timeseries_sheet", mode = "function")) {
    ts_names <- Filter(function(nm) isTRUE(is_timeseries_sheet(sheets[[nm]])),
                       ts_names)
  }
  if (!length(ts_names)) return(result(sheets))

  use_dt <- requireNamespace("data.table", quietly = TRUE)
  total_removed <- 0L; sheet_counts <- integer(0)
  for (tsn in ts_names) {
    ts <- sheets[[tsn]]
    if (!is.data.frame(ts) || nrow(ts) < 2L) next
    # anyDuplicated() stops at the first repeat, so a very large sheet without
    # duplicates costs one pass instead of building the full mask of duplicated
    # rows.
    if (use_dt) {
      dt <- data.table::as.data.table(ts)
      if (anyDuplicated(dt) == 0L) next
      dup <- duplicated(dt)
    } else {
      if (anyDuplicated(ts) == 0L) next
      dup <- duplicated(ts)
    }
    nd <- sum(dup)
    if (nd == 0L) next
    ts <- ts[!dup, , drop = FALSE]; rownames(ts) <- NULL
    sheets[[tsn]] <- ts
    total_removed <- total_removed + nd
    sheet_counts[tsn] <- nd
  }
  if (total_removed == 0L) return(result(sheets))

  sheet_desc <- paste(sprintf("%s (%d)", names(sheet_counts), sheet_counts),
                      collapse = ", ")
  desc <- sprintf(paste0(
    "%d TIMESERIES row(s) were exact duplicates (every column identical, ",
    "including the date and time) of another row, so one copy was kept ",
    "and the rest were removed. Because the removed rows were identical to the one kept, ",
    "no distinct values were lost. Rows that repeat a value at DIFFERENT times, and ",
    "any timestamp carrying two different values, were left untouched. Sheet(s): %s."),
    total_removed, sheet_desc)
  sugg <- paste0(
    "You can confirm the removed rows were genuine duplicates by checking the ",
    "Transformations sheet of the review workbook. If a single date and time should instead carry more than ",
    "one different measurement, that is a separate problem, flagged as TS_VALUE_CONFLICT.")
  # The column stays empty because the finding is about whole timeseries rows,
  # not one column, and it is filed under the TIMESERIES section. The breakdown
  # per logger sheet is in the description (sheet_desc), so nothing is lost by
  # leaving a sheet name out of the column.
  flags <- make_flag("ADJUSTED", "ts_duplicate_row_collapsed",
                     NA_character_, desc, sugg)

  if (!is.null(identifier) && exists("record_transformation", mode = "function")) {
    record_transformation(
      identifier = identifier, stage = "collapse_duplicate_timeseries_rows",
      kind = "drop_row", sheet = names(sheet_counts)[1], column = NA_character_,
      original = sprintf("%d duplicate row(s)", total_removed),
      canonical = "0 duplicate row(s)", n_affected = total_removed,
      sample = sheet_desc, note = desc)
  }
  message(sprintf("  [%s] collapsed %d byte-identical duplicate TIMESERIES row(s).",
                  identifier %||% "unknown", total_removed))
  result(sheets, status = sprintf("collapsed_%d", total_removed),
         removed = total_removed, flags = flags)
}

#' Batch wrapper. Returns list(norm_data, results). In phase_validate, `results`
#' is merged into sl_results, so that the Adjusted finding reaches the report,
#' _FLAGS.csv and BATCH_SUMMARY.
#' @noRd
collapse_duplicate_timeseries_rows_batch <- function(norm_data) {
  results <- list()
  if (is.null(norm_data) || length(norm_data) == 0L)
    return(list(norm_data = norm_data, results = results))
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) next
    res <- collapse_duplicate_timeseries_rows(sheets, identifier = id)
    norm_data[[id]] <- res$sheets
    if (nrow(res$flags) > 0L)
      results[[id]] <- list(flags = res$flags, per_row = res$per_row)
    }, error = function(e) {
      .note_check_error("collapse_duplicate_timeseries_rows", id, e)
      warning(sprintf(
      "collapse_duplicate_timeseries_rows [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  list(norm_data = norm_data, results = results)
}


# =============================================================================
# DECIMAL-COMMA VALUE RECOVERY (pre-validate)
# =============================================================================
#
# Some submitters with a European locale store measurements as text with a
# decimal comma, e.g., "22,6486" instead of "22.6486". Calling as.numeric() on
# such text gives NA, so every check that converts the value column to numbers
# has nothing to check for the affected sensor. These checks include the range,
# spike and flatline scans in validate_temperature and the TS_VALUE_CONFLICT
# check. A dataset can then pass with no findings although none of its
# measurements was checked. In the extreme case, every value of a file uses a
# decimal comma, and the file passes with no check on its measurements at all.
#
# pivot_timeseries() in assemble_bexis.R already replaces the comma with a dot
# (the chartr(",", ".") call), but only in phase_assemble, which runs after
# phase_validate. So the exported BEXIS values are correct, but the checks never
# saw real numbers. This step makes the same replacement earlier, in
# phase_clean, so the checks read the true values. The replacement in
# pivot_timeseries() then finds nothing left to change and stays as a safeguard.

#' Rewrite a single column's European decimal-comma values (e.g., "22,6") to dot
#' decimals ("22.6").
#'
#' The column is changed only when it is clearly a decimal-comma numeric column:
#' every non-blank value must read as a number once its comma is replaced by a
#' dot. A text column (sensor codes, free-text notes) and a column with
#' thousands commas ("1,234,567") therefore stay as they are. So does a column
#' in which every comma value looks like a thousands group, such as "3,145" (see
#' the comment inside the function). Blanks, NA and "NA" are kept, and a value
#' that already has a dot is not changed.
#'
#' @param x A column vector (any type).
#' @return list(recovered, values, n, sample, detail). `values` is the
#'   rewritten CHARACTER vector when recovered, else `x` unchanged.
#' @keywords internal
#' @noRd
recover_decimal_comma_values <- function(x) {
  no <- list(recovered = FALSE, values = x, n = 0L,
             sample = NA_character_, detail = NA_character_)
  # Columns that already have a numeric, date or time type cannot hold a decimal
  # comma, which only survives in text. They are skipped, so a POSIXct or hms
  # column is never turned into text.
  if (inherits(x, c("numeric", "integer", "POSIXct", "POSIXt", "Date",
                    "difftime", "hms"))) {
    return(no)
  }
  s  <- as.character(x)
  nb <- !is.na(s) & trimws(s) != "" & toupper(trimws(s)) != "NA"
  if (!any(nb)) return(no)
  vals      <- s[nb]
  has_comma <- grepl(",", vals, fixed = TRUE)
  if (!any(has_comma)) return(no)              # nothing comma-shaped to fix
  converted <- chartr(",", ".", vals)
  parses    <- !is.na(suppressWarnings(as.numeric(converted)))
  if (!all(parses)) return(no)                 # not a clean decimal-comma column
  # Thousands ambiguity: once the comma becomes a dot, "3,145" reads as 3.145,
  # but it may be the whole number 3145 (e.g., a raw soil-moisture or
  # conductivity count), and rewriting it would silently divide the value by
  # 1000. A decimal comma is only certain when some comma value does not have
  # exactly three digits after the comma: a thousands group always has three,
  # while real decimals vary (1, 2, 4 or more places). If every comma value
  # looks like a thousands group (d{1,3},d{3}), the column is left as it is.
  # Several thousands groups ("1,234,567") and dot thousands ("1.234,56")
  # already fail the number check above.
  comma_vals <- vals[has_comma]
  if (all(grepl("^-?[0-9]{1,3},[0-9]{3}$", comma_vals))) return(no)
  out       <- s
  out[nb]   <- converted
  egs       <- utils::head(unique(comma_vals), 3L)
  list(
    recovered = TRUE,
    values    = out,
    n         = sum(has_comma),
    # The examples are joined with " | " and not ", " because the
    # transformations log makes its canonical value by replacing every comma in
    # the sample with a dot, which must not change the separator.
    sample    = paste(egs, collapse = " | "),
    detail    = sprintf(paste0(
      "Rewrote %d measurement value(s) that used a decimal comma to a dot ",
      "decimal (for example '%s' became '%s') so the quality checks and the ",
      "export read them as numbers."),
      sum(has_comma), egs[1L], chartr(",", ".", egs[1L]))
  )
}

#' Apply decimal-comma recovery to every value column of one sheet.
#'
#' Only timeseries sheets are changed, and within them only the measurement
#' columns (`.temp_value_cols`, which leaves out the Raw_data_identifier, Year,
#' Month, Day and time columns), so Metadata text and date or time columns are
#' never rewritten.
#'
#' The test for a timeseries sheet is stricter than is_timeseries_sheet(). The
#' standard Metadata sheet has a "Time_difference" (UTC offset) column, so
#' together with its Raw_data_identifier column it passes that looser test. This
#' function requires a real time column for the measurements, one that survives
#' the same exclusions that the time canonicaliser applies. That way it never
#' rewrites Metadata numbers such as Sensor_accuracy or coordinates, and it
#' stays out of the way of the separate coordinate repair.
#' canonicalise_time_sheet() is safe on Metadata for the same reason: its
#' time-column test excludes TIME_DIFFERENCE.
#'
#' @return list(df, status).
#' @keywords internal
#' @noRd
recover_decimal_comma_values_sheet <- function(df, sheet = NA_character_,
                                               identifier = NA_character_) {
  result <- function(df, status) list(df = df, status = status)
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) {
    return(result(df, "skipped_empty"))
  }
  nmU           <- toupper(gsub("\\*$", "", trimws(names(df))))
  time_excludes <- c("TIMEZONE", "TIME_DIFFERENCE", "TIME_DIFF",
                     "TIMEDIFFERENCE", "TIMESTAMP")
  has_rdi       <- any(grepl("^RAW_DATA_IDENTIFIER", nmU))
  has_real_time <- any(grepl("^TIME($|[^A-Z])", nmU) & !nmU %in% time_excludes)
  if (!(has_rdi && has_real_time)) return(result(df, "skipped_not_ts"))

  value_cols <- if (exists(".temp_value_cols", mode = "function")) {
    .temp_value_cols(df)
  } else {
    nmU  <- toupper(names(df))
    keys <- nmU %in% c("RAW_DATA_IDENTIFIER", "YEAR", "MONTH", "DAY") |
            grepl("^TIME", nmU)
    names(df)[!keys]
  }
  if (length(value_cols) == 0L) return(result(df, "skipped_no_values"))

  any_fixed <- FALSE
  for (vc in value_cols) {
    rec <- recover_decimal_comma_values(df[[vc]])
    if (!isTRUE(rec$recovered)) next
    df[[vc]]  <- rec$values
    any_fixed <- TRUE
    if (!is.na(identifier) && exists("record_transformation", mode = "function")) {
      record_transformation(
        identifier = identifier, stage = "recover_decimal_comma",
        kind = "coerce_value", sheet = sheet, column = vc,
        original = rec$sample, canonical = chartr(",", ".", rec$sample),
        n_affected = rec$n, sample = rec$sample, note = rec$detail)
    }
  }
  result(df, if (any_fixed) "ok" else "no_change")
}

#' Batch driver: runs the decimal-comma recovery on every sheet of every dataset
#' and returns norm_data.
#' Works like canonicalise_time_batch.
#' @noRd
recover_decimal_comma_values_batch <- function(norm_data) {
  if (is.null(norm_data) || length(norm_data) == 0L) return(norm_data)
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) next
    for (sname in names(sheets)) {
      res <- recover_decimal_comma_values_sheet(sheets[[sname]],
                                                sheet = sname, identifier = id)
      norm_data[[id]][[sname]] <- res$df
    }
    }, error = function(e) {
      .note_check_error("recover_decimal_comma_values", id, e)
      warning(sprintf(
      "recover_decimal_comma_values [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}
