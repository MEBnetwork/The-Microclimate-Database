# The submitter said the species data is there, and it is not.
#
# A blank optional species sheet says nothing on its own: many datasets leave at
# least one of the three blank, and a sheet with no rows under its header is
# dropped when the workbook is read. What is worth raising is the contradiction
# with the submitter's own answer in Metadata, e.g., SPECIES_COMPOSITION is YES
# and there is no Vegetation data sheet.

mk <- function(comp = NULL, trait = NULL, veg = NULL, spec = NULL, meta = TRUE) {
  s <- list()
  if (meta) {
    n  <- max(2L, length(comp), length(trait))
    md <- data.frame(META_ID = paste0("M", seq_len(n)), stringsAsFactors = FALSE)
    if (!is.null(comp))  md$SPECIES_COMPOSITION <- rep_len(comp, n)
    if (!is.null(trait)) md$SPECIES_TRAIT       <- rep_len(trait, n)
    s[["Metadata"]] <- md
  }
  s[["People"]] <- data.frame(FIRSTNAME = "A", stringsAsFactors = FALSE)
  if (!is.null(veg))  s[["Vegetation data"]]  <- veg
  if (!is.null(spec)) s[["Species details"]]  <- spec
  s
}
codes <- function(s) {
  f <- mebr:::validate_crossref(s, "DS")$flags
  f$column[f$flag == "CROSSREF_SPECIES_DATA_DECLARED_MISSING"]
}
sev <- function(s) {
  f <- mebr:::validate_crossref(s, "DS")$flags
  unique(f$severity[f$flag == "CROSSREF_SPECIES_DATA_DECLARED_MISSING"])
}

rows <- function(n = 2) data.frame(SITE_ID = rep("S1", n),
                                   SPECIES_NAME = rep("Fagus", n),
                                   stringsAsFactors = FALSE)


test_that("YES with no sheet behind it is reported", {
  expect_identical(codes(mk(comp = "YES")),  "SPECIES_COMPOSITION")
  expect_identical(codes(mk(trait = "YES")), "SPECIES_TRAIT")
  expect_setequal(codes(mk(comp = "YES", trait = "YES")),
                  c("SPECIES_COMPOSITION", "SPECIES_TRAIT"))
})

test_that("it does not block the submission", {
  # The verdict gate reads critical findings only. A dataset may legitimately be
  # sent ahead of its vegetation survey, so this must not be one.
  expect_identical(sev(mk(comp = "YES")), "MAJOR")
})

test_that("YES with the data present says nothing", {
  expect_length(codes(mk(comp = "YES", veg = rows())), 0L)
  expect_length(codes(mk(trait = "YES", spec = rows())), 0L)
})

test_that("NO with a blank sheet says nothing", {
  # The common case by far, and the reason this is keyed on the declaration
  # rather than on the blank sheet.
  expect_length(codes(mk(comp = "NO")), 0L)
  expect_length(codes(mk(comp = "NO", trait = "NO")), 0L)
  # Not answered at all is not a contradiction either.
  expect_length(codes(mk()), 0L)
})

test_that("an intent that is not YES or NO is left to the levels check", {
  # Both columns are CRITICAL LEVELS(YES|NO), so "will be provided later" is
  # already blocked upstream. Repeating it here would double-report one problem.
  for (v in c("WILL BE PROVIDED LATER", "PARTIALLY, ON REQUEST",
              "DATA WILL BE COMPLETED", "TBP"))
    expect_length(codes(mk(comp = v)), 0L)
})

test_that("YES on any row counts, and case does not matter", {
  # The declaration is per row; one site with species data is enough to expect
  # the sheet.
  expect_identical(codes(mk(comp = c("NO", "YES"))), "SPECIES_COMPOSITION")
  expect_identical(codes(mk(comp = c("yes", "no"))), "SPECIES_COMPOSITION")
  expect_identical(codes(mk(comp = c(" YES ", NA))), "SPECIES_COMPOSITION")
})

test_that("a sheet that is present but empty counts as missing", {
  # Normally such a sheet is dropped on reading and never gets here; this is the
  # belt-and-braces case, and a 0-row sheet is not data either way.
  expect_identical(codes(mk(comp = "YES", veg = rows(0))),
                   "SPECIES_COMPOSITION")
})

test_that("a dataset without a usable Metadata sheet does not error", {
  expect_length(codes(mk(comp = "YES", meta = FALSE)), 0L)
  s <- mk(comp = "YES"); s[["Metadata"]] <- data.frame()
  expect_length(codes(s), 0L)
})

test_that("the flag is registered in all three glossary maps", {
  code <- "CROSSREF_SPECIES_DATA_DECLARED_MISSING"
  expect_true(code %in% names(mebr:::.FLAG_GLOSSARY))
  expect_true(code %in% names(mebr:::.FLAG_EXAMPLES))
  expect_true(code %in% names(mebr:::.FLAG_LOCATIONS))
  expect_identical(mebr:::.FLAG_GLOSSARY[[code]]$severity, "MAJOR")
  # It names a Metadata column, so it is not sheet-scoped: the review workbook
  # must not swap its sheet and column fields.
  expect_false(code %in% mebr:::.CROSSREF_SHEET_SCOPED)
})
