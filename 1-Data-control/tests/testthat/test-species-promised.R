# "We have this data, we just haven't sent it yet" (clean_values.R).
# SPECIES_COMPOSITION / SPECIES_TRAIT answer "do you have this data". An answer
# that promises the data (one of the spellings in .SPECIES_PROMISED_YES, e.g.,
# "not yet") is read as Yes: YES means that species data exists, whether or not
# it has been submitted. Any other answer that is not yes or no is left
# unchanged. Whether the data has reached us is a separate matter:
# validate_crossref.R raises a Major CROSSREF_SPECIES_DATA_DECLARED_MISSING when
# a YES has no records, but nothing tracks it after the submission. For a data
# use request, the YES rows with empty species sheets are selected, so reading a
# promise as Yes puts the dataset in that selection.
#
# The risk this file guards is the one that made .LEVEL_ALIASES the wrong home:
# that table is keyed by canonical value, so a YES alias fires on EVERY column
# whose vocabulary is YES/NO. Nine of them, including SENSOR_SHIELDING and
# EXPERIMENTAL_MANIPULATION, where "not yet" would assert a shield was fitted or
# an experiment manipulated.

schema_or_skip <- function() {
  skip_if_not_installed("readxl")
  p <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(p) || !file.exists(p), "schema not installed")
  parse_schema(p)
}
# Through the real clean + validate steps, not against the table.
explains <- function(col, v) mdb_explain("Metadata", col, v, schema_or_skip())


test_that("every promised-data spelling in the collection is read as Yes", {
  # Each spelling was found in a submitted file; none is inferred.
  for (v in c("NOT YET", "PARTIALLY, ON REQUEST", "WILL BE PROVIDED LATER",
              "DATA WILL BE COMPLETED", "YES, BUT NOT PROVIED YET",
              "YES, BUT NOT PROVIDED YET")) {
    for (col in c("SPECIES_COMPOSITION", "SPECIES_TRAIT")) {
      x <- explains(col, v)
      expect_false(x$blocks, info = paste(col, v))
      expect_match(x$steps$what[x$steps$stage == "validate"], "accepted",
                   info = paste(col, v))
    }
  }
})

test_that("the same words in another YES/NO column are not swept up", {
  # The whole reason this is a column-scoped rewrite and not an alias. What is
  # asserted is that the value is not REWRITTEN - it still reaches the vocabulary
  # check and is refused there. Whether that refusal blocks is a separate
  # question the column's own severity decides, and the two differ here:
  # SENSOR_SHIELDING is CRITICAL, EXPERIMENTAL_MANIPULATION is MINOR.
  for (col in c("SENSOR_SHIELDING", "EXPERIMENTAL_MANIPULATION")) {
    x <- explains(col, "NOT YET")
    expect_identical(x$code, "SCHEMA_LEVELS_VIOLATION", info = col)
  }
  expect_true(explains("SENSOR_SHIELDING", "NOT YET")$blocks)
})

test_that("a species name is not a promise of data, and keeps blocking", {
  # A file may answer SPECIES_COMPOSITION or SPECIES_TRAIT with the dominant
  # canopy species (e.g., EUCALYPTUS RADIATA) and have no Vegetation data sheet
  # at all. Reading the species name as YES would claim a vegetation survey that
  # nobody reported, so the name stays a vocabulary violation
  # (SCHEMA_LEVELS_VIOLATION) that blocks the file. This is also why the
  # accepted spellings of a promise are listed one by one (.SPECIES_PROMISED_YES
  # in clean_values.R) and not matched by a pattern: a pattern broad enough to
  # catch a promise worded in a way not seen yet would catch these species names
  # too.
  x <- explains("SPECIES_COMPOSITION", "EUCALYPTUS RADIATA")
  expect_identical(x$code, "SCHEMA_LEVELS_VIOLATION")
  expect_true(x$blocks)
})

test_that("yes and no are untouched, and the rewrite repeats cleanly", {
  f <- mebr:::.promised_species_yes
  expect_identical(f(c("Yes", "No", "yes", "NO")), c("Yes", "No", "yes", "NO"))
  # .PRE_VALIDATION_REWRITES requires idempotence, NA preservation and a
  # same-length return; a transform that broke any of them would corrupt a sheet.
  once  <- f(c("Not yet", NA, "", "Partially, on request", "anything else"))
  twice <- f(once)
  expect_identical(once, twice)
  expect_identical(once, c("Yes", NA, "", "Yes", "anything else"))
  expect_length(f(character(0)), 0L)
})

test_that("punctuation and case in the answer do not matter", {
  f <- mebr:::.promised_species_yes
  expect_identical(f("not yet"), "Yes")
  expect_identical(f("  NOT   YET  "), "Yes")
  expect_identical(f("Partially - on request"), "Yes")
  expect_identical(f("Data will be completed."), "Yes")
})

test_that("the rewrite is scoped to the two species columns", {
  rules <- mebr:::.PRE_VALIDATION_REWRITES
  mine <- rules[c("SPECIES_COMPOSITION_PROMISED", "SPECIES_TRAIT_PROMISED")]
  expect_identical(vapply(mine, `[[`, "", "sheet_match"),
                   c(SPECIES_COMPOSITION_PROMISED = "METADATA",
                     SPECIES_TRAIT_PROMISED = "METADATA"))
  expect_identical(unname(vapply(mine, `[[`, "", "column_match")),
                   c("SPECIES_COMPOSITION", "SPECIES_TRAIT"))
  # And it is NOT in the alias table, where it would leak across columns.
  expect_false(any(mebr:::.SPECIES_PROMISED_YES %in%
                     unlist(mebr:::.LEVEL_ALIASES)))
})


# ---- what a submitter is told when the rewrite does NOT apply ---------------

test_that("these two columns say how to answer, not just what is allowed", {
  # The generic levels advice is "use a value from the standard list", which
  # helps someone who mistyped and not someone who answered a different question
  # from the one the column asks. Both cases this advice is for are the second
  # kind: a promise of data in a wording .SPECIES_PROMISED_YES does not list,
  # and species names written in the column because the submitter had nowhere
  # else to put them.
  sc <- mebr:::.column_value_advice("SPECIES_COMPOSITION")
  expect_match(sc, "Yes means the data exists, even if you have not sent it yet")
  expect_match(sc, "Vegetation data sheet")
  st <- mebr:::.column_value_advice("SPECIES_TRAIT")
  expect_match(st, "Species details sheet")
  # Case and padding in the column name do not matter.
  expect_identical(mebr:::.column_value_advice(" species_trait "), st)
})

test_that("a column with no advice is left exactly as it was", {
  # Indexing a named vector by a name it lacks returns NA, not NULL, and
  # nzchar(NA) is TRUE. Without the guard in .column_value_advice, the lookup
  # would append the word "NA" to the advice for every other column in the
  # schema.
  expect_identical(mebr:::.column_value_advice("LICENCE"), "")
  expect_identical(mebr:::.column_value_advice(NA), "")
  expect_identical(mebr:::.column_value_advice(NULL), "")
  expect_identical(mebr:::.column_value_advice(character(0)), "")
  skip_if_not_installed("shiny")
  plain <- mebr:::.flag_glossary_entry("SCHEMA_LEVELS_VIOLATION", "LICENCE")
  expect_false(grepl("NA$", plain$suggestion))
  expect_identical(plain$suggestion,
                   mebr:::.flag_glossary_entry("SCHEMA_LEVELS_VIOLATION")$suggestion)
})

test_that("the advice reaches the report and the app from one table", {
  # Two surfaces read it: the flag's own suggestion, which travels to the PDF and
  # the annotated workbook, and the glossary entry, which is what the Findings
  # tab renders. One table, so they cannot drift apart.
  skip_if_not_installed("shiny")
  advice <- mebr:::.column_value_advice("SPECIES_COMPOSITION")
  app <- mebr:::.flag_glossary_entry("SCHEMA_LEVELS_VIOLATION",
                                     "SPECIES_COMPOSITION")$suggestion
  expect_true(grepl(advice, app, fixed = TRUE))
  # The closing sentence (.LEVELS_GET_IN_TOUCH in flags.R) is still the last
  # one: the column's advice goes before it. The sentence "Please check spaces,
  # capitals and dashes too." comes before the column's advice.
  closing <- paste("If your value is something the list does not have yet, please get in",
                   "touch with the MDB team so it can be added.")
  expect_true(endsWith(app, closing))
  expect_true(grepl(paste0("'Y'). Please check spaces, capitals and dashes too. ", advice, " ", closing),
                    app, fixed = TRUE))
  expect_true(endsWith(mebr:::.flag_glossary_entry("SCHEMA_LEVELS_VIOLATION",
                                                   "SPECIES_TRAIT")$suggestion, closing))
  # A suggestion that does not end with it just gets the advice at its end.
  expect_identical(mebr:::.with_column_advice("Fix it.", "Extra."), "Fix it. Extra.")
  expect_identical(mebr:::.with_column_advice("Fix it.", ""), "Fix it.")

  md <- data.frame(META_ID = "1", SPECIES_COMPOSITION = "EUCALYPTUS RADIATA",
                   stringsAsFactors = FALSE)
  res <- validate_schema(md, "METADATA", schema_or_skip())
  # The emitted name is the validator's own ("schema_levels"); the glossary code
  # SCHEMA_LEVELS_VIOLATION is mapped on later, in translate_errors.
  row <- res$flags[res$flags$flag == "schema_levels" &
                     res$flags$column == "SPECIES_COMPOSITION", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_true(grepl(advice, row$suggestion[1], fixed = TRUE))
  expect_match(row$suggestion[1], "Allowed:")   # and the list still travels
})
