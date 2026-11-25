# =============================================================================
# column_descriptions.R
#
# What each column of the submission template means, in one place.
#
# columns_v3.xlsx defines a column's type, allowed values and severity, but not
# what the column is for: its Columns_definition sheet holds only Sheet, Column
# and Level. The only place the meaning has been written down is the instruction
# row of the submission template, and the pipeline deletes that row on upload
# (strip_instruction_rows in ingest.R). So the one definition a submitter is
# given is removed as soon as the file is uploaded, and nothing later can quote
# it.
#
# That gap matters. SENSOR_LENGTH is reported in two ways, both reasonable
# interpretations of an undefined term. Most datasets give the sensing span of a
# TMS-4 moisture probe (about 15 cm), and a smaller group gives the visible
# green section of the probe (about 11.5 cm). Neither group did anything wrong,
# because nobody told them which one we wanted.
#
# This module holds the definitions as data
# (inst/report/assets/column_descriptions.csv), so any text can quote the same
# sentence. They are in a separate CSV rather than a new column in
# columns_v3.xlsx. A test guards the workbook's parsed schema against changes,
# the workbook does not diff in git, and the other lookup assets (such as
# sensor_length_lookup and logger_type_canon) are already CSV files.
#
# The CSV keeps the template's own wording in a template_text column, and a test
# (test-column-descriptions.R) checks that it still matches the strings ingest.R
# strips. This stops the schema definition and the template from drifting apart.
#
# This module only supplies text: it emits no flag and gates nothing.
# =============================================================================


.CD_CSV_CANDIDATES <- c(
  file.path("assets",        "column_descriptions.csv")
)

.column_descriptions_env <- new.env(parent = emptyenv())


#' Load the column-description table.
#'
#' If the bundled CSV cannot be found, the table is empty rather than an error,
#' because descriptions only explain columns and should not fail a submission.
#' An explicit `path` is always read from disk, skipping the session cache, and
#' a missing file there is an error.
#' @keywords internal
#' @noRd
.load_column_descriptions <- function(path = NULL) {
  use_cache <- is.null(path)
  if (use_cache && !is.null(.column_descriptions_env$table)) {
    return(.column_descriptions_env$table)
  }
  if (is.null(path)) {
    path <- .mebr_find_asset("column_descriptions.csv", .CD_CSV_CANDIDATES)
    if (is.na(path)) {
      empty <- data.frame(sheet = character(0), column = character(0),
                          description = character(0), template_text = character(0),
                          stringsAsFactors = FALSE)
      .column_descriptions_env$table <- empty
      return(empty)
    }
  }
  csv <- utils::read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  required <- c("sheet", "column", "description")
  if (!all(required %in% names(csv))) {
    stop("[column_descriptions] CSV missing required columns: ",
         paste(setdiff(required, names(csv)), collapse = ", "))
  }
  csv$sheet  <- toupper(trimws(csv$sheet))
  csv$column <- toupper(trimws(csv$column))
  if (!"template_text" %in% names(csv)) csv$template_text <- NA_character_
  if (anyDuplicated(paste(csv$sheet, csv$column))) {
    stop("[column_descriptions] duplicate sheet/column entries: ",
         paste(unique(paste(csv$sheet, csv$column)[
           duplicated(paste(csv$sheet, csv$column))]), collapse = "; "))
  }
  # A blank description must be caught whether it is "" or NA. nzchar(NA) is
  # TRUE, so NA needs its own test or it would pass as a valid description.
  empty <- is.na(csv$description) | !nzchar(trimws(csv$description))
  if (any(empty)) {
    stop("[column_descriptions] every row needs a description; blank for: ",
         paste(csv$column[empty], collapse = ", "))
  }
  if (use_cache) .column_descriptions_env$table <- csv
  csv
}


#' What a submission column means.
#'
#' Returns the project's definition of a METADATA (or other sheet) column, as
#' one sentence or two of plain prose suitable for showing to a submitter.
#'
#' @param column Column name, e.g. "SENSOR_LENGTH". Case-insensitive.
#' @param sheet  Sheet the column belongs to. Defaults to "METADATA".
#' @return A single string, or NA_character_ when the column has no description
#'   recorded yet. Callers should treat NA as "say nothing" rather than as an
#'   error: most columns have no entry, and that is expected while the table
#'   grows.
#' @export
mdb_column_description <- function(column, sheet = "METADATA") {
  if (length(column) != 1L || is.na(column)) return(NA_character_)
  tbl <- .load_column_descriptions()
  if (!nrow(tbl)) return(NA_character_)
  hit <- tbl$sheet == toupper(trimws(sheet)) &
         tbl$column == toupper(trimws(column))
  if (!any(hit)) return(NA_character_)
  tbl$description[which(hit)[1]]
}
