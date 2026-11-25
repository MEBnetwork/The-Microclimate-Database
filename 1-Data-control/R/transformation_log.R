# =============================================================================
# transformation_log.R
#
# Session-scoped store of "we rewrote this" records, kept per dataset. Producers
# across the pipeline call record_transformation() every time they rename a
# column, pad a schema column, coerce a value, split a structured value, drop a
# ghost column, etc.
#
# Every rewrite of what the submitter sent earns a record, except what the
# loader leaves out unrecorded: the empty rows and columns clean_ghosts() drops,
# the template's instruction row and free-text note rows. The PDF report lists
# the changes in its "Transformations applied" section, and CSV files mirror
# them in machine-readable form. render_report_batch() writes one CSV per
# dataset whose PDF rendered, into the data folder next to the PDF. It also
# writes a batch-wide manifest, _TRANSFORMATIONS.csv, next to _REJECTIONS.csv.
#
# Life cycle: phase_clean() empties the store at the start of each run, and
# producers then add records with record_transformation(). render_report_batch()
# reads the records with get_transformations() and writes the CSV files with
# write_transformations_tsv() and write_transformations_manifest(). It then
# clears each dataset with flush_transformations().
#
# Each record has these fields, which are also the columns of the CSV files:
#   identifier   character   dataset id
#   stage        character   pipeline stage, closed vocabulary (.STAGE_VOCABULARY)
#   sheet        character   sheet name, NA for batch-level operations
#   column       character   affected column name, NA for row-only operations
#   kind         character   rewrite kind, closed vocabulary (.KIND_VOCABULARY)
#   original     character   old value or name, NA when there is none (e.g., "pad")
#   canonical    character   new value or name, NA when there is none (e.g., a dropped column)
#   n_affected   integer     number of rows affected (1 for a column-level rewrite)
#   sample       character   a few examples of what was affected (row numbers or values), as one string
#   note         character   one-sentence human explanation
#   recorded_at  POSIXct     wall-clock timestamp
# =============================================================================


# =============================================================================
# CLOSED VOCABULARIES
# =============================================================================
# Every kind / stage a producer emits gets checked against these lists at
# record_transformation() time. Typos become hard errors rather than silent
# orphan records in the log. Extend here when a new producer lands.

#' What kind of rewrite happened.
#' @noRd
.KIND_VOCABULARY <- c(
  "rename",         # column name rewritten (e.g. "SURVEY ID" -> "SURVEY_ID")
  "pad",            # column added with NA values (schema padding)
  "drop_column",    # column dropped (e.g. a headerless column holding only notes)
  "drop_row",       # row dropped (e.g. an NA_* ghost timeseries row in clean_values.R)
  "coerce_value",   # values in a column coerced (e.g. "22,648" -> 22.648)
  "split",          # single value split into two columns (e.g. HABITAT_TYPE.SUB_TYPE)
  "canonicalise",   # values rewritten to canonical schema form
  "pivot",          # wide->long pivot of a sheet (no producer records it now)
  "pivot_year",     # a two-digit YEAR turned into a four-digit year (no producer records it now; the two-digit-year fix in clean_dates.R records coerce_value)
  "reproject",      # coordinates reprojected from declared EPSG to WGS84
  "swap_columns",   # two columns swapped (submitter-confirmed Latitude <-> Longitude)
  "derive",         # column(s) computed from another column (e.g. Y/M/D from Date)
  "drop_sheet",     # a whole sheet left out (e.g., an empty optional sheet)
  "convert_unit",   # a value converted between units (submitter-confirmed mm/m -> cm)
  "flip_sign"       # a value negated, magnitude kept (submitter-confirmed SENSOR_HEIGHT side)
)

#' Where in the pipeline the rewrite happened. Keyed on the function or
#' module that owns the transformation, not on the pipeline step number,
#' so reordering steps in run_pipeline.R doesn't break the vocabulary.
#' @noRd
.STAGE_VOCABULARY <- c(
  "load",                     # loaders in ingest.R (no producer records it now)
  "clean_ghosts",             # ingest.R::clean_ghosts (no producer records it now: clean_ghosts drops rows and columns unrecorded)
  "normalise_structure",      # ingest.R::normalise_structure (no producer records it now)
  "normalise_na_sentinels",   # clean_text.R::normalise_na_sentinels_batch (text such as "NA" or "null" -> real NA)
  "normalise_struct_cols",    # assemble_bexis.R::normalise_struct_colnames (no producer records it now)
  "normalise_ts_cols",        # assemble_bexis.R::normalise_ts_colnames (no producer records it now)
  "classify_sheets",          # assemble_bexis.R::try_accept_timeseries_synonyms (a sheet classify_sheets skipped, accepted as timeseries by an identifier column of another name)
  "pivot_timeseries",         # assemble_bexis.R::pivot_timeseries
  "check_date_components",    # assemble_bexis.R::check_date_components (an out-of-range YEAR, MONTH or DAY set to NA; no two-digit-year pivot)
  "add_ts_derived_cols",      # assemble_bexis.R::add_ts_derived_cols (no producer records it now)
  "backfill_rdi",             # assemble_bexis.R: empty Raw_data_identifier (RDI) cells on a timeseries sheet filled with the first RDI on that sheet, or with the sheet name when it has none
  "reconcile_multisensor_rdi",# assemble_bexis.R: an RDI reused on the Metadata sheet for several sensors gets the sensor's ID as a suffix, as the RDI on the timeseries sheet does after pivoting. This gives each sensor its own unique key
  "split_habitat",            # clean_values.R::split_habitat_components
  "pad_schema_columns",       # assemble_bexis.R::pad_schema_columns
  "canonicalise_time",        # TIME values written as HH:MM:SS (canonicalise_time.R, called from assemble_bexis.R and clean_dates.R)
  "canonicalise_levels",      # clean_values.R::canonicalise_levels
  "canonicalise_special",     # clean_values.R::canonicalise_special_columns
                              # (e.g., the bracketed part of TIMEZONE removed, the decoration around an EPSG value removed)
  "canonicalise_geo",         # canonicalise_geo.R EPSG -> WGS84 reproject
  "repair_coordinates",       # canonicalise_geo.R country-confirmed decimal-separator repair
  "restore_projected_decimals", # canonicalise_geo.R: per-site decimal restore in projected coordinates, only after the submitter confirmed it in the app. It is a separate stage from "repair_coordinates", which is automatic, so the report's provenance section can tell the two apart
  "normalise_longitude",      # canonicalise_geo.R wrap an out-of-range longitude to [-180,180]
  "apply_geo_swap",           # canonicalise_geo.R submitter-confirmed Latitude<->Longitude swap
  "apply_crs_wgs84",          # canonicalise_geo.R submitter-confirmed "already WGS84" EPSG -> 4326
  "drop_na_ghost_rows",       # clean_values.R drop synthetic NA_* ghost timeseries rows
  "owner_linkage",            # clean_values.R: fills the META_ID / SURVEY_ID linkage on the People sheet, which says which data each person is an author of. An empty column is filled with a default. A META_ID cell written another way is rewritten as META_ID numbers, e.g., a word meaning all rows, or a range Excel turned into a date
  "default_veg_trait",        # clean_values.R: an empty SPECIES_COMPOSITION / SPECIES_TRAIT answer (Yes/No) set to NO
  "default_sensor_shielding", # validate_sensor_shielding.R: a SENSOR_SHIELDING that is empty, or does not say whether a shield was used, set to NO. This is done for sensors a shield does not apply to, which is anything but a temperature or humidity sensor above ground
  "sensor_shield_type_standardised", # validate_sensor_shielding.R::normalise_sensor_shielding_type_batch: SENSOR_SHIELDING_TYPE answers Yes / No / Y / N written as YES / NO. Only the spelling changes, so it appears in the Transformations tab alone
  "sensor_shield_type_adjusted",     # validate_sensor_shielding.R::normalise_sensor_shielding_type_batch: SENSOR_SHIELDING_TYPE written in the template's form where that changes what is written (No on a sensor without a shield becomes NA; Homemade / Company-provided become YES / NO). Reported as the Adjusted finding SENSOR_SHIELDING_TYPE_ADJUSTED
  "derive_date_components",   # clean_dates.R::derive_date_components Date -> YEAR/MONTH/DAY
  "recover_ymd_from_excel_date", # clean_dates.R::recover_ymd_from_excel_date POSIXct-of-integer -> integer Y/M/D
  "recover_metadata_dates",   # clean_dates.R: a Metadata start or end date written as separate integer year, month and day components. They are split from a full date found in the Year/Month/Day columns or, when the date was empty, filled from the first or last timeseries measurement. A split that falls outside the timeseries dates is declined and recorded as such
  "recover_ts_date_components", # clean_dates.R: repair of the Year, Month and Day columns of a timeseries sheet. It covers a year and a day in each other's column, a two-digit year when the Metadata years settle the century, or columns stored with Excel date formatting. The repair is checked against the study's measurement period, taken from the Metadata dates or else from the timeseries' own dates
  "normalise_mojibake",       # clean_text.R::normalise_mojibake_batch: repair of text whose UTF-8 encoding was applied twice
  "omit_empty_optional",      # ingest.R and assemble_bexis.R: an empty optional sheet left out
  "remove_duplicate_sheet",   # run_pipeline.R: a duplicate sheet the submitter removed in the app. It is dropped before validation, so detection, the validators and assembly never see it
  "choose_sheet_copy",        # ingest.R::normalise_structure + sheet_copies.R: a sheet submitted twice: in a workbook and as a separate file, in two files, or as two timeseries sheets. One copy is kept: the one the submitter chose in the app, or the one read first when a batch run made no choice. The other copy is left out
  "drop_headerless_text_cols", # headerless_text_columns.R::drop_headerless_text_columns a column without a header on a time series sheet that holds only text (notes), left out in clean (phase_clean 1d)
  "drop_empty_ts_rows",       # clean_values.R::drop_empty_timeseries_rows timeseries rows with a Raw_data_identifier but no date, no measurement (the identifier column filled down past the data), left out in clean
  "drop_template_rows",       # ingest.R::strip_instruction_rows + template_rows.R: rows that are exactly the submission template's own example rows, left out in LOAD (recorded by phase_clean)
  "reclassify_sheet",         # assemble_bexis.R: a sheet whose columns match a different schema role than its name (e.g. Vegetation-metadata content in a "Vegetation data" sheet) is packaged as the role its columns fit
  "canonicalise_meta_id",     # clean_values.R::canonicalise_meta_id strict auto-renumber of duplicate META_IDs
  "collapse_duplicate_timeseries_rows", # clean_values.R collapse byte-identical duplicate TIMESERIES rows
  "recover_decimal_comma",    # clean_values.R: timeseries measurements with a decimal comma (e.g., "22,6" rewritten to "22.6"), before the checks run
  "canonicalise_logger_type", # clean_values.R::canonicalise_logger_type TMS<n> -> TMS4 and similar per-model canonicalisation
  "validate_microclimate",    # validate_microclimate.R: a descriptor such as "Soil temperature" or "Air temperature" in MICROCLIMATE_MEASUREMENT rewritten to TEMPERATURE, when SENSOR_HEIGHT agrees with it
  "validate_geo_cc",          # canonicalise_geo.R::normalise_country_code_batch country-code alpha-3 -> alpha-2 (phase_clean 9b)
  "orcid_adjusted",           # orcid_adjusted.R::normalise_orcid_batch an ORCID written with spaces, dots or missing hyphens, written XXXX-XXXX-XXXX-XXXX when its check character is right (phase_clean 9c)
  "ts_conflict_step",         # ts_conflict_step.R: a temperature failure code (e.g., -9999) that clashed with a real measurement is blanked, as is a pair of conflicting values that cannot be decided
  "sensor_height_convert",    # run_pipeline.R::.apply_sensor_height_convert submitter-confirmed SENSOR_HEIGHT mm/m -> cm
  "sensor_height_sign_flip",  # run_pipeline.R::.apply_sensor_height_convert submitter-confirmed SENSOR_HEIGHT sign flip
  "unit_answer",              # run_pipeline.R::.apply_unit_answers submitter-confirmed UNIT, where the cell was blank or named a unit that cannot measure the declared quantity
  "licence_answer",           # run_pipeline.R::.apply_licence_answers submitter-chosen LICENCE (CC-BY, CC0 or C), where the cell was blank or gave a licence MDB does not accept
  "height_answer",            # run_pipeline.R::.apply_height_answer submitter-entered SENSOR_HEIGHT (cm) for the sensors whose measurement needs a height and that had none
  "campaign_split",           # campaign_split.R::.apply_campaign_split submitter-confirmed: each campaign of a logger used in several campaigns gets its own Raw_data_identifier (<id>_1, <id>_2, ...)
  "campaign_shared_day"       # campaign_split.R::.apply_campaign_split, chosen by the submitter: the measurements of a day on which one campaign ends and the next starts are left out, and the two campaigns' end and start dates are moved to the day before and the day after
)

#' Columns the transformation CSV files carry, in write order.
#' @noRd
.TRANSFORMATION_COLS <- c("identifier", "stage", "sheet", "column", "kind",
                          "original", "canonical", "n_affected", "sample",
                          "note", "recorded_at")


# =============================================================================
# ACCUMULATOR
# =============================================================================
# The records are kept in an environment that is created once when the package
# loads and emptied at the start of each run by phase_clean(). It is keyed by
# dataset identifier. A dataset's records are collected as a list of single-row
# records, and get_transformations() assembles them into one data.frame. This
# avoids the quadratic cost of calling rbind() repeatedly on a growing
# data.frame.
.transform_env <- new.env(parent = emptyenv())
.transform_env$records  <- list()  # id -> list of named lists
.transform_env$active_id <- NULL


#' An empty data.frame with the columns of the transformation log. It is
#' returned when a dataset has no records, and used for the manifest when there
#' are no records at all.
#' @keywords internal
#' @noRd
.empty_transformation_df <- function() {
  data.frame(
    identifier   = character(0),
    stage        = character(0),
    sheet        = character(0),
    column       = character(0),
    kind         = character(0),
    original     = character(0),
    canonical    = character(0),
    n_affected   = integer(0),
    sample       = character(0),
    note         = character(0),
    recorded_at  = as.POSIXct(character(0)),
    stringsAsFactors = FALSE
  )
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Open a fresh record slot for a dataset.
#'
#' Calling it again for the same identifier clears the slot. Calling it is
#' optional, because record_transformation() creates the slot when it is
#' missing. The pipeline itself does not call it: phase_clean() empties the
#' whole store at the start of each run.
#'
#' @param identifier  Dataset identifier (filename stem).
#' @return            Invisibly NULL.
#' @noRd
start_transformations <- function(identifier) {
  .transform_env$records[[identifier]] <- list()
  .transform_env$active_id <- identifier
  invisible(NULL)
}


#' Record a single transformation.
#'
#' Every producer calls this whenever it rewrites something. It checks kind and
#' stage against the closed vocabularies, so a typo is an error. For a
#' value-level rewrite that affects many rows (e.g., a decimal-comma fix in a
#' CTS_VALUES column of 8 million rows), write one record, not one record per
#' row. Set n_affected to the row count and give a short sample of the affected
#' row indices. This keeps the log at a sane size at 8 million rows.
#'
#' @param identifier  Dataset identifier.
#' @param stage       One of \code{.STAGE_VOCABULARY}.
#' @param kind        One of \code{.KIND_VOCABULARY}.
#' @param sheet       Sheet name (NA for batch-level operations).
#' @param column      Column name (NA for row-only operations).
#' @param original    Old value / name. NA for "pad" and "drop".
#' @param canonical   New value / name. NA for "drop".
#' @param n_affected  1 for column-level; row count for value-level.
#' @param sample      Semicolon-joined first-N row indices; typically
#'                    produced via \code{.summarise_sample()} below.
#' @param note        One-sentence human explanation.
#' @return            Invisibly NULL.
#' @noRd
record_transformation <- function(identifier, stage, kind,
                                  sheet      = NA_character_,
                                  column     = NA_character_,
                                  original   = NA_character_,
                                  canonical  = NA_character_,
                                  n_affected = 1L,
                                  sample     = NA_character_,
                                  note       = "") {
  if (!is.character(identifier) || length(identifier) != 1L || is.na(identifier)) {
    stop("record_transformation: identifier must be a single non-NA string")
  }
  if (!(kind %in% .KIND_VOCABULARY)) {
    stop(sprintf("record_transformation: unknown kind '%s'. Known: %s",
                 kind, paste(.KIND_VOCABULARY, collapse = ", ")))
  }
  if (!(stage %in% .STAGE_VOCABULARY)) {
    stop(sprintf("record_transformation: unknown stage '%s'. Known: %s",
                 stage, paste(.STAGE_VOCABULARY, collapse = ", ")))
  }

  # Lazy slot init so producers don't need start_transformations() first.
  if (is.null(.transform_env$records[[identifier]])) {
    .transform_env$records[[identifier]] <- list()
  }

  rec <- list(
    identifier   = identifier,
    stage        = stage,
    sheet        = as.character(sheet),
    column       = as.character(column),
    kind         = kind,
    original     = as.character(original),
    canonical    = as.character(canonical),
    n_affected   = as.integer(n_affected),
    sample       = as.character(sample),
    note         = as.character(note),
    recorded_at  = Sys.time()
  )
  .transform_env$records[[identifier]][[length(.transform_env$records[[identifier]]) + 1L]] <- rec
  invisible(NULL)
}


#' Collapse the per-dataset record list into a tidy data.frame.
#'
#' Called by the renderer at PDF-build time and by write_transformations_tsv().
#' Returns the canonical empty-schema frame when no records exist, so downstream
#' consumers can rely on the column set.
#'
#' @param identifier  Dataset identifier.
#' @return            data.frame with \code{.TRANSFORMATION_COLS}.
#' @noRd
get_transformations <- function(identifier) {
  recs <- .transform_env$records[[identifier]]
  if (is.null(recs) || length(recs) == 0L) return(.empty_transformation_df())

  # Build the frame column-by-column from the list (faster + type-safer
  # than do.call(rbind, ...) on heterogeneous lists).
  df <- data.frame(
    identifier   = vapply(recs, `[[`, character(1), "identifier"),
    stage        = vapply(recs, `[[`, character(1), "stage"),
    sheet        = vapply(recs, `[[`, character(1), "sheet"),
    column       = vapply(recs, `[[`, character(1), "column"),
    kind         = vapply(recs, `[[`, character(1), "kind"),
    original     = vapply(recs, `[[`, character(1), "original"),
    canonical    = vapply(recs, `[[`, character(1), "canonical"),
    n_affected   = vapply(recs, `[[`, integer(1),   "n_affected"),
    sample       = vapply(recs, `[[`, character(1), "sample"),
    note         = vapply(recs, `[[`, character(1), "note"),
    recorded_at  = as.POSIXct(vapply(recs, function(r) as.numeric(r$recorded_at),
                                     numeric(1)),
                              origin = "1970-01-01"),
    stringsAsFactors = FALSE
  )
  df
}


#' Clear the record slot for a dataset.
#'
#' render_report_batch() calls this for every dataset after it has written the
#' batch manifest, so that records do not carry over when the same R session
#' processes several batches.
#'
#' @param identifier  Dataset identifier.
#' @return            Invisibly NULL.
#' @noRd
flush_transformations <- function(identifier) {
  .transform_env$records[[identifier]] <- NULL
  if (!is.null(.transform_env$active_id) &&
      .transform_env$active_id == identifier) {
    .transform_env$active_id <- NULL
  }
  invisible(NULL)
}


# =============================================================================
# PERSISTENCE
# =============================================================================

#' Write the per-dataset transformation log to a CSV.
#'
#' Always writes the file: when there are no records it holds only the header,
#' so consumers can rely on it existing, as with \code{_REJECTIONS.csv}. The
#' file is comma-separated, despite the function name.
#'
#' Uses \code{readr::write_excel_csv} (UTF-8 BOM, RFC 4180 quoting) when
#' available so embedded commas / quotes / newlines in submitter text
#' round-trip cleanly; falls back to \code{utils::write.csv} otherwise.
#'
#' @param identifier  Dataset identifier.
#' @param path        Output CSV path.
#' @return            Invisibly the path.
#' @noRd
write_transformations_tsv <- function(identifier, path) {
  df <- get_transformations(identifier)
  # Format POSIXct explicitly so the CSV round-trip survives.
  if (nrow(df) > 0) {
    df$recorded_at <- format(df$recorded_at, "%Y-%m-%d %H:%M:%S %Z")
  } else {
    df$recorded_at <- character(0)
  }
  # This export is for the curator, so cells that could trigger a formula in a
  # spreadsheet are defused with a leading quote. The batch manifest
  # (_TRANSFORMATIONS.csv) is not defused. It is read back to restore the
  # records of the session, and a leading quote would corrupt re-renders.
  df <- .csv_defuse_df(df)
  .write_csv_safe(df, path)
  invisible(path)
}


# Shared writer: readr when present (UTF-8 BOM + RFC 4180 quoting), else
# base write.csv. NA -> empty string for readability in Excel.
.write_csv_safe <- function(df, path) {
  if (requireNamespace("readr", quietly = TRUE)) {
    readr::write_excel_csv(df, path, na = "")
  } else {
    utils::write.csv(df, path, row.names = FALSE, na = "")
  }
  invisible(path)
}

# Shared reader: readr when present, else base read.csv. Matches
# `.write_csv_safe` - same empty-string-as-NA convention.
.read_csv_safe <- function(path) {
  if (requireNamespace("readr", quietly = TRUE)) {
    suppressMessages(
      as.data.frame(readr::read_csv(path, show_col_types = FALSE,
                                     na = c("", "NA")))
    )
  } else {
    utils::read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA"))
  }
}

# -- CSV formula-injection defuse -------------------------------------------
# Excel and Google Sheets read a cell that starts with = + - @ (or a tab or
# carriage return) as a formula. A submitter could therefore put something like
# =HYPERLINK(...) in a free-text field that ends up in a CSV the curator opens.
# Prefixing a single quote makes these programs show the cell as text. This is
# applied to character columns only, and only where a file is written for the
# curator: numeric columns (e.g., negative temperatures or coordinates) are
# written as numbers, which are never read as formulas, so they stay unchanged.
# It is not part of `.write_csv_safe`, because that function also writes the
# batch manifest, which `.read_csv_safe` reads back, and a leading quote would
# corrupt it.
.csv_defuse_cell <- function(x) {
  if (!is.character(x)) return(x)
  hit <- !is.na(x) & grepl("^[-=+@\t\r]", x)
  x[hit] <- paste0("'", x[hit])
  x
}

.csv_defuse_df <- function(df) {
  if (!is.data.frame(df) || nrow(df) == 0L) return(df)
  chr <- which(vapply(df, is.character, logical(1)))
  for (j in chr) df[[j]] <- .csv_defuse_cell(df[[j]])
  df
}


#' Write the batch-wide manifest aggregating every dataset's records.
#'
#' Called by \code{render_report_batch()} at end of batch. Reads whatever
#' records are currently held in \code{.transform_env$records}. Mirrors
#' the shape of \code{_REJECTIONS.csv}.
#'
#' @param reports_dir  Output directory; manifest is written to
#'                     \code{file.path(reports_dir, "_TRANSFORMATIONS.csv")}.
#' @param identifiers  Identifiers to aggregate. If NULL, uses every
#'                     identifier currently held in \code{.transform_env}.
#' @return             Invisibly the manifest path.
#' @noRd
write_transformations_manifest <- function(reports_dir, identifiers = NULL) {
  if (is.null(identifiers)) identifiers <- names(.transform_env$records)

  if (length(identifiers) == 0L) {
    df <- .empty_transformation_df()
  } else {
    parts <- lapply(identifiers, get_transformations)
    df <- do.call(rbind, parts)
    if (is.null(df)) df <- .empty_transformation_df()
  }

  if (!dir.exists(reports_dir)) {
    dir.create(reports_dir, recursive = TRUE)
  }
  path <- file.path(reports_dir, "_TRANSFORMATIONS.csv")

  # POSIXct -> string for write-back stability
  if (nrow(df) > 0) {
    df$recorded_at <- format(df$recorded_at, "%Y-%m-%d %H:%M:%S %Z")
  } else {
    df$recorded_at <- character(0)
  }
  .write_csv_safe(df, path)
  invisible(path)
}


# =============================================================================
# REHYDRATING THE RECORDS FROM THE MANIFEST
# =============================================================================

#' Rehydrate the session accumulator from a previously-written manifest.
#'
#' After \code{render_report_batch()} completes, the records of every dataset
#' have been flushed from \code{.transform_env}, so that records do not carry
#' over between batch runs in the same R session. Re-rendering a PDF in the same
#' session would then show an empty "Transformations applied" section, because
#' \code{get_transformations()} returns nothing. This function reads the
#' manifest from disk and puts the records back into \code{.transform_env},
#' keyed by identifier, so that the next render (or the review workbook) sees
#' them.
#'
#' It is useful when re-rendering PDFs after editing the report template (the
#' Rmd) without running the earlier steps again.
#'
#' @param reports_dir  Directory containing \code{_TRANSFORMATIONS.csv}.
#'                     Defaults to \code{"output/reports"}.
#' @return             Invisibly, the character vector of identifiers
#'                     whose records were loaded.
#' @noRd
load_transformations_from_manifest <- function(reports_dir = "output/reports") {
  manifest_path <- file.path(reports_dir, "_TRANSFORMATIONS.csv")
  if (!file.exists(manifest_path)) {
    warning(sprintf("Manifest not found: %s", manifest_path))
    return(invisible(character(0)))
  }

  df <- .read_csv_safe(manifest_path)
  if (nrow(df) == 0L) {
    return(invisible(character(0)))
  }

  # Convert recorded_at back to POSIXct if it is present, because
  # get_transformations() expects a POSIXct column.
  if ("recorded_at" %in% names(df)) {
    df$recorded_at <- as.POSIXct(df$recorded_at,
                                 format = "%Y-%m-%d %H:%M:%S",
                                 tz = Sys.timezone())
  } else {
    df$recorded_at <- Sys.time()
  }
  if (!"n_affected" %in% names(df)) df$n_affected <- 1L
  df$n_affected <- as.integer(df$n_affected)

  # The CSV reader reads a column in which every value is NA as logical, e.g.,
  # sample, or original for "pad" records. get_transformations() fails on such a
  # column, because it builds the frame with vapply(..., character(1)). So every
  # column that is not numeric or a time is converted to character. This matters
  # most when the manifest holds only pad or canonicalise records, which have no
  # per-row samples.
  for (col in c("identifier", "stage", "sheet", "column", "kind",
                 "original", "canonical", "sample", "note")) {
    if (col %in% names(df)) {
      df[[col]] <- as.character(df[[col]])
    }
  }

  # Put the records back into .transform_env, grouped by identifier. It holds a
  # list of records per dataset, each record a named list as
  # record_transformation() makes it, not a data.frame. get_transformations()
  # rebuilds the frame on demand, so every row is converted to a list.
  ids <- unique(df$identifier)
  for (id in ids) {
    sub <- df[df$identifier == id, .TRANSFORMATION_COLS, drop = FALSE]
    rec_list <- lapply(seq_len(nrow(sub)), function(i) {
      as.list(sub[i, , drop = FALSE])
    })
    .transform_env$records[[id]] <- rec_list
  }
  invisible(ids)
}


# =============================================================================
# PRODUCER HELPERS
# =============================================================================

#' Summarise the first N row indices as a semicolon-joined string.
#'
#' Used by value-level producers (e.g., the NA sentinel pass in clean_text.R) to
#' fill the \code{sample} field without listing millions of rows. When more rows
#' are affected than n_show, the string ends with "(+k more)". If the mask is
#' all FALSE or the vector is empty, it returns NA_character_.
#'
#' @param mask    Logical vector; TRUE marks affected rows.
#' @param n_show  Max number of indices to include. Default 5.
#' @return        Semicolon-joined string of 1-indexed row numbers, or NA.
#' @noRd
.summarise_sample <- function(mask, n_show = 5L) {
  if (is.null(mask) || length(mask) == 0L) return(NA_character_)
  idx <- which(mask)
  if (length(idx) == 0L) return(NA_character_)
  head_idx <- head(idx, n_show)
  if (length(idx) > n_show) {
    paste0(paste(head_idx, collapse = ";"),
           sprintf(" (+%d more)", length(idx) - n_show))
  } else {
    paste(head_idx, collapse = ";")
  }
}
