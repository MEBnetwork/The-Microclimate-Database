# =============================================================================
# validate_habitat.R
#
# IUCN habitat type and sub-type cross-check.
#
# The schema checks HABITAT_TYPE and HABITAT_SUB_TYPE separately, each against
# the values 1 to 18. That is not enough: in IUCN v3.1, type 2 (Savanna) only
# has sub-types 1 and 2, so type 2 with sub-type 15 passes both checks yet makes
# no sense. This validator compares each declared pair with the IUCN taxonomy,
# taken from the "APP Habitat types" sheet of the SoilTemp submission template
# and stored in inst/report/assets/iucn_habitat_subtypes.csv.
#
# It gives three flag codes, all Major (the level the schema workbook gives both
# columns):
#
#   HABITAT_SUB_TYPE_MISSING     the type has sub-types (types 1-5 and 7-15)
#                                but none is given. NA and 0 both count as
#                                none: 0 is not a valid IUCN sub-type, and
#                                submitters commonly write it as a placeholder.
#   HABITAT_SUB_TYPE_UNEXPECTED  the type has no sub-types (6, 16, 17, 18),
#                                but a sub-type other than NA or 0 is given.
#   HABITAT_SUB_TYPE_MISMATCH    the sub-type is not one of the valid ones for
#                                the declared type.
#
# Rows with a HABITAT_TYPE outside 1-18 are skipped, because the schema's LEVELS
# check already reports them.
#
# This check runs in phase_validate (phases.R), before the schema check. It only
# emits flags and does not change any Metadata cell.
# =============================================================================


# =============================================================================
# CONSTANTS
# =============================================================================

.HB_TYPE_COL <- "HABITAT_TYPE"
.HB_SUB_COL  <- "HABITAT_SUB_TYPE"
.HB_RDI_COL  <- "RAW_DATA_IDENTIFIER"

# Flag codes that are "about" the HABITAT_SUB_TYPE column (as opposed to
# HABITAT_TYPE). Used to point the curator at the right cell.
.HB_SUB_CODES <- c("HABITAT_SUB_TYPE_UNEXPECTED",
                   "HABITAT_SUB_TYPE_MISSING",
                   "HABITAT_SUB_TYPE_MISMATCH")

.HB_CSV_CANDIDATES <- c(
  file.path("assets",        "iucn_habitat_subtypes.csv")
)


# =============================================================================
# LOOKUP - lazy-loaded, cached per session
# =============================================================================

.validate_habitat_env <- new.env(parent = emptyenv())

#' Load (and cache) the IUCN habitat type -> valid-sub-types lookup.
#' Returns a named list keyed by habitat_type (character, since that's
#' how schema-validated cells arrive); each element is a list:
#'    $valid_subs    integer vector of valid sub-type codes (possibly
#'                    empty for "no sub-types" types)
#'    $type_label    human-readable type name (e.g. "Forest")
#' @keywords internal
#' @noRd
.load_habitat_lookup <- function(path = NULL) {
  if (!is.null(.validate_habitat_env$lookup)) {
    return(.validate_habitat_env$lookup)
  }
  if (is.null(path)) {
    path <- .mebr_find_asset("iucn_habitat_subtypes.csv", .HB_CSV_CANDIDATES)
    if (is.na(path)) {
      warning("[validate_habitat] iucn_habitat_subtypes.csv not found; ",
              "type x sub-type cross-reference disabled for this run.")
      .validate_habitat_env$lookup <- list()
      return(.validate_habitat_env$lookup)
    }
  }
  csv <- utils::read.csv(path, stringsAsFactors = FALSE,
                          fileEncoding = "UTF-8")
  required <- c("habitat_type", "habitat_sub_type", "type_label")
  if (!all(required %in% names(csv))) {
    stop("[validate_habitat] CSV missing required columns: ",
         paste(setdiff(required, names(csv)), collapse = ", "))
  }

  types <- unique(csv$habitat_type)
  lookup <- setNames(vector("list", length(types)), as.character(types))
  for (t in types) {
    rows <- csv[csv$habitat_type == t, , drop = FALSE]
    subs <- as.integer(rows$habitat_sub_type)
    lookup[[as.character(t)]] <- list(
      valid_subs = subs[!is.na(subs)],
      type_label = rows$type_label[1]
    )
  }
  .validate_habitat_env$lookup <- lookup
  lookup
}

#' Clears the cached lookup, so the next call reads the CSV again.
#' @keywords internal
#' @noRd
.reset_habitat_cache <- function() {
  if (exists("lookup", envir = .validate_habitat_env)) {
    rm("lookup", envir = .validate_habitat_env)
  }
  invisible(NULL)
}


# =============================================================================
# HELPERS
# =============================================================================

# Exact-name column lookup uses the shared tolerant find_col() (flags.R).

#' Converts a HABITAT_TYPE or HABITAT_SUB_TYPE cell to an integer. A whole
#' number written with a decimal (e.g., "4.0") counts as 4. Anything else that
#' is not an integer (e.g., "4.5" or text) gives NA_integer_. validate_habitat()
#' skips a row whose type is NA and treats an NA sub-type as not given. A
#' dot-encoded type such as "4.4" (type 4, sub-type 4) is split into the two
#' columns earlier, by split_habitat_components() in clean_values.R, when
#' HABITAT_SUB_TYPE is empty; if it is still there, the schema's LEVELS check
#' reports it.
#' @keywords internal
#' @noRd
.hb_parse_int <- function(x) {
  if (is.na(x) || !nzchar(trimws(as.character(x)))) return(NA_integer_)
  s <- trimws(as.character(x))
  n <- suppressWarnings(as.numeric(s))
  if (is.na(n)) return(NA_integer_)
  if (n != floor(n)) return(NA_integer_)
  as.integer(n)
}

#' Normalises a sub-type to "effectively NA": both NA and 0 mean that no
#' sub-type was declared. Submitters commonly write 0 as a placeholder for the
#' types that have no sub-types (6, 16, 17, 18), and 0 is not a valid IUCN
#' sub-type code for any type.
#' @keywords internal
#' @noRd
.hb_sub_is_blank <- function(sub_int) {
  is.na(sub_int) || isTRUE(sub_int == 0L)
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Cross-check HABITAT_TYPE x HABITAT_SUB_TYPE on one METADATA sheet.
#'
#' @param metadata_df A METADATA data.frame.
#' @param identifier  Dataset id (accepted for symmetry; not used here).
#' @return list(flags, per_row) - same shape as validate_microclimate /
#'   validate_sensor_length, consumed by
#'   translate_errors via the same merge-append pattern.
#' @noRd
validate_habitat <- function(metadata_df, identifier = NULL) {
  empty_flags <- data.frame(
    severity    = character(0),
    flag        = character(0),
    column      = character(0),
    description = character(0),
    suggestion  = character(0),
    stringsAsFactors = FALSE
  )
  empty_per_row <- data.frame(
    sheet     = character(0),
    row       = integer(0),
    column    = character(0),
    flag_code = character(0),
    severity  = character(0),
    detail    = character(0),
    rdi       = character(0),
    stringsAsFactors = FALSE
  )
  empty_result <- list(flags = empty_flags, per_row = empty_per_row)

  if (is.null(metadata_df) || !is.data.frame(metadata_df) ||
      nrow(metadata_df) == 0L) {
    return(empty_result)
  }

  type_idx <- find_col(metadata_df, .HB_TYPE_COL)
  sub_idx  <- find_col(metadata_df, .HB_SUB_COL)
  rdi_idx  <- find_col(metadata_df, .HB_RDI_COL)

  # If HABITAT_TYPE is absent we have nothing to cross-check. (Schema
  # validation will flag a missing required column separately.)
  if (is.na(type_idx)) return(empty_result)

  types_raw <- as.character(metadata_df[[type_idx]])
  types_int <- vapply(types_raw, .hb_parse_int, integer(1))
  subs_int  <- if (is.na(sub_idx)) {
    rep(NA_integer_, length(types_raw))
  } else {
    vapply(as.character(metadata_df[[sub_idx]]), .hb_parse_int, integer(1))
  }
  rdis <- if (is.na(rdi_idx)) rep(NA_character_, length(types_raw))
          else as.character(metadata_df[[rdi_idx]])

  lookup <- .load_habitat_lookup()
  if (length(lookup) == 0L) return(empty_result)

  issues <- list()
  add_issue <- function(flag_code, i, detail) {
    issues[[length(issues) + 1L]] <<- list(
      flag_code    = flag_code,
      severity     = "MAJOR",   # all habitat cross-check flags are MAJOR - matches
                                 # Columns_definition for both columns.
      row          = as.integer(i),
      habitat_type = types_int[i],
      habitat_sub  = subs_int[i],
      type_label   = {
        l <- lookup[[as.character(types_int[i])]]
        if (is.null(l)) NA_character_ else l$type_label
      },
      rdi          = if (!is.na(rdis[i])) rdis[i] else NA_character_,
      detail       = detail
    )
  }

  for (i in seq_along(types_raw)) {
    t <- types_int[i]
    if (is.na(t)) next                       # no declared type -> skip
    entry <- lookup[[as.character(t)]]
    if (is.null(entry)) next                 # type outside taxonomy -> skip
                                             # (schema LEVELS flag handles it)

    n_valid <- length(entry$valid_subs)
    s_blank <- .hb_sub_is_blank(subs_int[i])

    if (n_valid == 0L) {
      # Type has no sub-types (6 Rocky Areas, 16 Introduced Vegetation,
      # 17 Other, 18 Unknown). NA/0 is correct; any other value is wrong.
      if (!s_blank) {
        add_issue("HABITAT_SUB_TYPE_UNEXPECTED", i,
                  sprintf("HABITAT_TYPE %d (%s) does not define sub-types; HABITAT_SUB_TYPE %d is not valid here.",
                          t, entry$type_label, subs_int[i]))
      }
      next
    }

    # This type has sub-types, so a sub-type is required.
    if (s_blank) {
      add_issue("HABITAT_SUB_TYPE_MISSING", i,
                sprintf("HABITAT_TYPE %d (%s) requires a HABITAT_SUB_TYPE in 1-%d.",
                        t, entry$type_label, max(entry$valid_subs)))
      next
    }

    # A sub-type was given (not NA, not 0), so it must be in the valid set.
    if (!(subs_int[i] %in% entry$valid_subs)) {
      add_issue("HABITAT_SUB_TYPE_MISMATCH", i,
                sprintf("HABITAT_TYPE %d (%s) only accepts HABITAT_SUB_TYPE in 1-%d; got %d.",
                        t, entry$type_label, max(entry$valid_subs), subs_int[i]))
    }
  }

  if (length(issues) == 0L) return(empty_result)

  list(flags   = .hb_aggregate_issues(issues),
       per_row = .hb_per_row_dataframe(issues))
}


#' Batch wrapper - iterate norm$data and run validate_habitat() on each
#' dataset's METADATA sheet. Same result shape as the peer validators.
#' @noRd
validate_habitat_batch <- function(norm_data) {
  empty_pr <- data.frame(
    sheet = character(0), row = integer(0), column = character(0),
    flag_code = character(0), severity = character(0),
    detail = character(0), rdi = character(0),
    stringsAsFactors = FALSE
  )
  if (is.null(norm_data) || length(norm_data) == 0L) {
    return(list(results = list()))
  }

  results <- setNames(vector("list", length(norm_data)), names(norm_data))
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) {
      results[[id]] <- list(flags = data.frame(), per_row = empty_pr)
      next
    }
    nms <- names(sheets)
    meta_idx <- which(grepl("^metadata$", nms, ignore.case = TRUE))
    if (length(meta_idx) == 0L) {
      results[[id]] <- list(flags = data.frame(), per_row = empty_pr)
      next
    }
    sname <- nms[meta_idx[1]]
    res <- validate_habitat(sheets[[sname]], identifier = id)
    if (nrow(res$per_row) > 0L) res$per_row$sheet <- sname
    results[[id]] <- res
    }, error = function(e) {
      .note_check_error("validate_habitat", id, e)
      warning(sprintf(
      "validate_habitat [%s]: %s (dataset skipped)",
      id, conditionMessage(e)))
    })
  }

  list(results = results)
}


# =============================================================================
# AGGREGATION
# =============================================================================

#' The per-row data frame that the review workbook export uses.
#' @keywords internal
#' @noRd
.hb_per_row_dataframe <- function(issues) {
  if (length(issues) == 0L) {
    return(data.frame(
      sheet = character(0), row = integer(0), column = character(0),
      flag_code = character(0), severity = character(0),
      detail = character(0), rdi = character(0),
      stringsAsFactors = FALSE
    ))
  }
  # Each flag names one column: issues about the sub-type point at
  # HABITAT_SUB_TYPE and all others at HABITAT_TYPE, so the curator can colour
  # the right cell.
  col_for <- function(code) {
    if (code %in% .HB_SUB_CODES) {
      .HB_SUB_COL
    } else .HB_TYPE_COL
  }
  data.frame(
    sheet     = "METADATA",
    row       = vapply(issues, function(x) x$row, integer(1)),
    column    = vapply(issues, function(x) col_for(x$flag_code), character(1)),
    flag_code = vapply(issues, function(x) x$flag_code, character(1)),
    severity  = vapply(issues, function(x) x$severity,  character(1)),
    detail    = vapply(issues, function(x) x$detail,    character(1)),
    rdi       = vapply(issues,
                        function(x) if (is.na(x$rdi)) NA_character_ else x$rdi,
                        character(1)),
    stringsAsFactors = FALSE
  )
}

#' Combines the per-row issues into one flag for each flag code and habitat
#' type, so a dataset with several habitats gets one flag per offending type
#' instead of one mixed flag.
#' @keywords internal
#' @noRd
.hb_aggregate_issues <- function(issues) {
  if (length(issues) == 0L) return(data.frame())

  keys <- vapply(issues, function(x) {
    paste(x$flag_code, x$habitat_type, sep = "\u001f")
  }, character(1))

  out <- list()
  for (key in unique(keys)) {
    grp <- issues[keys == key]
    out[[length(out) + 1L]] <- .hb_build_summary_flag(grp[[1]], grp)
  }
  do.call(rbind, out)
}

#' Build description + suggestion for one aggregated habitat flag.
#' @keywords internal
#' @noRd
.hb_build_summary_flag <- function(first, grp) {
  n <- length(grp)

  rdis <- vapply(grp, function(x) if (is.na(x$rdi)) NA_character_ else x$rdi,
                  character(1))
  sample_str <- .format_rdi_sample(rdis, n_rows = n)

  type_tag <- if (!is.na(first$type_label))
                sprintf("%d (%s)", first$habitat_type, first$type_label)
              else
                sprintf("%d", first$habitat_type)

  column <- if (first$flag_code %in% .HB_SUB_CODES)
            .HB_SUB_COL else .HB_TYPE_COL

  desc <- switch(first$flag_code,
    HABITAT_SUB_TYPE_MISSING = sprintf(
      paste0("%d row%s where HABITAT_TYPE is %s but HABITAT_SUB_TYPE is ",
             "missing (NA or 0). This type requires a sub-type to be ",
             "specified per the IUCN taxonomy. %s"),
      n, if (n == 1L) "" else "s", type_tag, sample_str),

    HABITAT_SUB_TYPE_UNEXPECTED = sprintf(
      paste0("%d row%s where HABITAT_TYPE is %s (which does not define ",
             "sub-types per the IUCN taxonomy) but HABITAT_SUB_TYPE was ",
             "populated anyway. %s"),
      n, if (n == 1L) "" else "s", type_tag, sample_str),

    HABITAT_SUB_TYPE_MISMATCH = sprintf(
      paste0("%d row%s where HABITAT_SUB_TYPE is not a valid sub-type ",
             "for HABITAT_TYPE %s. %s"),
      n, if (n == 1L) "" else "s", type_tag, sample_str),

    sprintf("%d row(s) flagged: %s.", n, first$flag_code)
  )

  sugg <- switch(first$flag_code,
    HABITAT_SUB_TYPE_MISSING = paste(
      "Look up the correct sub-type for this habitat in the 'APP Habitat",
      "types' sheet of the submission template and fill it in.",
      "HABITAT_SUB_TYPE is a required field when the type has sub-types."),

    HABITAT_SUB_TYPE_UNEXPECTED = paste(
      "Clear HABITAT_SUB_TYPE (leave blank or set to 0) - HABITAT_TYPE",
      "values 6 (Rocky Areas), 16 (Introduced Vegetation), 17 (Other)",
      "and 18 (Unknown) have no defined sub-types in the IUCN taxonomy."),

    HABITAT_SUB_TYPE_MISMATCH = paste(
      "Verify the declared HABITAT_TYPE and HABITAT_SUB_TYPE in the",
      "'APP Habitat types' sheet of the submission template. Either",
      "correct the sub-type to one of the valid codes for this type, or",
      "correct the type if the sub-type was the intended value."),

    NA_character_
  )

  make_flag(
    severity    = "MAJOR",
    flag        = first$flag_code,
    column      = column,
    description = desc,
    suggestion  = sugg
  )
}

