# The Species details sheet, which the schema parser keeps although it is one
# row tall.
#
# Every one of its six columns is NO_CONTROL, so the sheet has nothing to list
# under its validation-types row and is one row tall. parse_schema
# (validate_schema.R) keeps a sheet of one row. If it dropped the sheet, it
# would lose the sheet's column inventory too, and a submitted "Species details"
# sheet would be matched to VEGETATION_DATA on the three names they share
# (SITE_ID, SPECIES_NAME, COMMENTS) and get nine missing-column flags for
# columns that sheet is not supposed to have.

sch <- function() {
  skip_if_not_installed("readxl")
  p <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(p) || !file.exists(p), "schema not installed")
  parse_schema(p)
}

# The template's own six columns, filled in the way a submitter would.
valid_sd <- function() data.frame(
  SITE_ID             = c("S1", "S2"),
  SPECIES_NAME        = c("Fagus sylvatica", "Picea abies"),
  SPECIES_TRAIT       = "leaf area",
  SPECIES_TRAIT_UNIT  = "cm2",
  SPECIES_TRAIT_VALUE = c(12.4, 3.1),
  COMMENTS            = NA_character_,
  stringsAsFactors    = FALSE)

codes <- function(res) paste(res$flags$severity, res$flags$flag, res$flags$column)


test_that("the parser keeps a sheet whose columns are all NO_CONTROL", {
  s <- sch()
  for (part in c("rules", "all_cols", "key_cols"))
    expect_true("SPECIES_DETAILS" %in% names(s[[part]]), info = part)
  expect_identical(s$all_cols[["SPECIES_DETAILS"]],
                   c("SITE_ID", "SPECIES_NAME", "SPECIES_TRAIT",
                     "SPECIES_TRAIT_UNIT", "SPECIES_TRAIT_VALUE", "COMMENTS"))
  expect_identical(s$key_cols[["SPECIES_DETAILS"]], "SITE_ID")
  # No typed rules, and that is the point: the sheet is known by its inventory
  # alone. A typed column added here moves the schema fingerprint in test-app.
  expect_length(s$rules[["SPECIES_DETAILS"]], 0L)
})

test_that("a valid Species details sheet is not re-matched to Vegetation data", {
  s <- sch()
  expect_identical(
    mebr:::.resolve_sheet_role(names(valid_sd()), "SPECIES_DETAILS", s),
    "SPECIES_DETAILS")
})

test_that("a valid Species details sheet emits nothing", {
  # This prevents nine missing-column flags on a sheet with no fault in it.
  res <- mebr:::validate_schema(valid_sd(), "Species details", sch())
  expect_identical(nrow(res$flags), 0L)
})

test_that("a column the sheet really is missing is still reported", {
  # The sheet is still checked, not skipped: SPECIES_TRAIT is MAJOR in
  # Columns_definition, so a submitted sheet without that column still gets a
  # Major missing-column finding.
  s  <- sch()
  sd <- valid_sd()
  res <- mebr:::validate_schema(sd[, setdiff(names(sd), "SPECIES_TRAIT")],
                                "Species details", s)
  expect_identical(codes(res), "MAJOR schema_missing_col SPECIES_TRAIT")
})

test_that("a headerless Species details sheet is caught", {
  # readxl promotes the first data row to column names, so the header reads as
  # data. Nothing matches the inventory, and without an inventory this sheet
  # would pass in silence.
  s <- sch()
  hdrless <- setNames(
    data.frame("S1", "Fagus sylvatica", "leaf area", "cm2", 12.4, NA,
               stringsAsFactors = FALSE),
    c("S2", "Picea abies", "leaf area", "cm2", "3.1", "x"))
  res <- mebr:::validate_schema(hdrless, "Species details", s)
  expect_true("CRITICAL SCHEMA_HEADERLESS_SHEET Species details" %in% codes(res))
})

test_that("the headerless finding is one that actually reaches the submitter", {
  # This test checks why the headerless finding (SCHEMA_HEADERLESS_SHEET, a
  # Critical) reaches the submitter. Keeping the Species details sheet in the
  # schema makes this finding possible, and it is the only result of keeping the
  # sheet that the submitter can see.
  #
  # Column-level findings on this sheet are computed and then dropped, because
  # translate_errors builds the column-level part of the report for the METADATA
  # and PEOPLE sheets only. Whole-sheet findings (the codes in
  # .SYNTHETIC_SCHEMA_FLAGS) are copied into the report for any sheet, so the
  # headerless Critical reaches _FLAGS.csv, the PDF report and the verdict.
  expect_true("SCHEMA_HEADERLESS_SHEET" %in% mebr:::.SYNTHETIC_SCHEMA_FLAGS)
  # ... whereas the missing-column flag is not on that list, so a missing-column
  # finding on this sheet does not reach the submitter.
  expect_false("schema_missing_col" %in% mebr:::.SYNTHETIC_SCHEMA_FLAGS)
})

test_that("a sheet the schema knows nothing about still short-circuits", {
  # validate_schema stops early only when the schema has neither typed rules nor
  # a column inventory for the sheet; such a sheet must still return the empty
  # result untouched.
  s <- sch()
  df <- data.frame(a = 1, b = 2, c = 3)
  res <- mebr:::validate_schema(df, "Some other sheet", s)
  expect_identical(nrow(res$flags), 0L)
  expect_identical(res$n_checked, 0L)
  expect_identical(res$unmatched_schema, character(0))
})
