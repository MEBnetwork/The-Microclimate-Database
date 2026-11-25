# =============================================================================
# style.R
#
# Shared visual styling for the SoilTemp 2.0 pipeline. It holds the severity
# colours and the header bar of the openxlsx files, so severity looks the same
# in each of them. It also holds .severity_bucket(), which sorts a severity into
# one of the colours; the app uses it too.
#
# The openxlsx files that use it are:
#   * review workbook (`review_workbook.R`)  fills + header bar
#   * glossary tabs (`flags.R`)              fills + header bar
#
# The PDF report and the rejection report do not use this file. Their colours
# are set in the Rmd files themselves (\definecolor{} and \textcolor{}).
# =============================================================================


# -----------------------------------------------------------------------------
# Severity palette: openxlsx fills (hex strings)
# -----------------------------------------------------------------------------
# Pale-pastel choices (not full saturation) so:
#   (a) text on top stays readable,
#   (b) printing on monochrome still keeps severity distinguishable.
.SEVERITY_FILL <- c(
  CRITICAL = "#FFC7CE",   # pale red (Excel "Bad" preset)
  MAJOR    = "#FFE4B5",   # pale orange / moccasin
  MINOR    = "#DCE6F1",   # pale blue-grey (cool, so it does not read as a warmer Major)
  ADJUSTED = "#E6DDF2"    # pale violet (resolved, not a problem tier)
)

# Faint variant for full-row tinting in the for-review data sheets. Same hue
# as .SEVERITY_FILL but near-white so the row reads "flagged" without
# obscuring the underlying data cells.
.SEVERITY_FILL_FAINT <- c(
  CRITICAL = "#FFEEF0",   # near-white red
  MAJOR    = "#FFF6E8",   # near-white orange
  MINOR    = "#F1F5FA",   # near-white blue-grey
  ADJUSTED = "#EFF5FB"    # near-white violet/blue
)

.SEVERITY_BORDER <- c(
  CRITICAL = "#C00000",   # darker red
  MAJOR    = "#BF7C20",   # darker orange
  MINOR    = "#5B6B7D",   # slate (matches the app's cool Minor)
  ADJUSTED = "#3E6AA0"    # darker blue
)

# -----------------------------------------------------------------------------
# Severity bucketing
# -----------------------------------------------------------------------------

#' Resolve a severity string to its colour bucket. Multi-tier inputs like
#' `"CRITICAL/MAJOR"` collapse to the worst case. Returns `NA_character_`
#' for empty, NA, or unrecognised severities so callers can choose a
#' no-fill fallback.
#'
#' @param sev Character scalar.
#' @return One of `"CRITICAL"`, `"MAJOR"`, `"MINOR"`, `"ADJUSTED"`, or `NA_character_`.
#' @keywords internal
#' @noRd
.severity_bucket <- function(sev) {
  if (is.null(sev) || length(sev) == 0L || is.na(sev) || !nzchar(sev)) {
    return(NA_character_)
  }
  s <- toupper(trimws(sev))
  if (grepl("CRITICAL", s)) return("CRITICAL")
  if (grepl("MAJOR",    s)) return("MAJOR")
  if (grepl("MINOR",    s)) return("MINOR")
  if (grepl("ADJUSTED", s)) return("ADJUSTED")
  NA_character_
}


# -----------------------------------------------------------------------------
# openxlsx style factories
# -----------------------------------------------------------------------------

#' The bold / grey / bordered header bar used on every tab of the for-review
#' workbook (Summary, Flag glossary, Transformations, Geolocation review,
#' data sheets). Single source of truth.
#'
#' @return An openxlsx `Style` object. Requires the openxlsx package.
#' @keywords internal
#' @noRd
.make_review_header_style <- function() {
  openxlsx::createStyle(
    textDecoration = "bold",
    fgFill         = "#F2F2F2",
    border         = "TopBottom",
    borderStyle    = "medium"
  )
}
