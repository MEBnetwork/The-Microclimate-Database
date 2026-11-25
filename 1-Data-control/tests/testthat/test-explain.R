# mdb_explain: what does the pipeline do with this value, and is anyone told?
#
# The point of these functions is that they run the real steps rather than
# describe them, so they cannot drift from the code the way a document can. The
# first four tests cover answers that are easy to get wrong by reasoning instead
# of tracing: an alias, an NA sentinel, a finding no one sees and a real
# blocker.

sch <- function() {
  skip_if_not_installed("readxl")
  p <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(p) || !file.exists(p), "schema not installed")
  parse_schema(p)
}
stage <- function(x, s) x$steps$what[x$steps$stage == s]


test_that("an aliased value is reported as accepted, not as a violation", {
  # This prevents a value that already has an alias from being reported as a
  # violation, which would lead to offering to add the alias again.
  x <- mdb_explain("Metadata", "SENSOR_SHIELDING", "SHIELD", sch())
  expect_match(stage(x, "alias"), "YES")
  expect_identical(stage(x, "validate"), "accepted")
  expect_null(x$code)
  expect_false(x$blocks)
})

test_that("an NA sentinel is reported as missing, not as a violation", {
  # This prevents reporting a SENSOR_SHIELDING of "NA" as blocking, when the
  # sentinel step (normalise_na_sentinels_one) turns it into a real missing
  # value first.
  x <- mdb_explain("Metadata", "SENSOR_SHIELDING", "NA", sch())
  expect_match(stage(x, "sentinel"), "missing")
  expect_match(stage(x, "validate"), "not checked")
  expect_null(x$code)
  # ... and the trace says the blank will be filled, which is the other reason
  # such a row does not become a finding.
  expect_match(stage(x, "default"), "fill step")
})

test_that("a finding nobody sees says so", {
  # This prevents reporting column findings on a species sheet as shown to
  # submitters, when the report shows column findings for METADATA and PEOPLE
  # only.
  x <- mdb_explain("Vegetation data", "PRESENCE", "maybe", sch())
  expect_identical(x$code, "SCHEMA_LEVELS_VIOLATION")
  expect_false(x$surfaces)
  expect_false(x$blocks)
  expect_match(stage(x, "surfaces"), "NO")
  expect_output(print(x), "no one is told")
})

test_that("a real blocker is reported as blocking", {
  # Not "will be provided later", which this column reads as a Yes (see
  # test-species-promised.R). A species name in the availability column still
  # blocks.
  x <- mdb_explain("Metadata", "SPECIES_COMPOSITION", "EUCALYPTUS RADIATA",
                   sch())
  expect_identical(x$code, "SCHEMA_LEVELS_VIOLATION")
  expect_identical(x$severity, "CRITICAL")
  expect_true(x$surfaces)
  expect_true(x$blocks)
  expect_output(print(x), "BLOCKS")
})

test_that("severity decides blocking, not the mere existence of a finding", {
  # ELEVATION is MAJOR on METADATA: reported, never blocks.
  x <- mdb_explain("Metadata", "ELEVATION", "99999", sch())
  expect_identical(x$code, "SCHEMA_RANGE_VIOLATION")
  expect_true(x$surfaces)
  expect_false(x$blocks)
})

test_that("a free-text column has nothing to violate", {
  x <- mdb_explain("Species details", "SPECIES_TRAIT", "leaf area", sch())
  expect_match(stage(x, "schema"), "free text")
  expect_null(x$code)
})

test_that("an unknown sheet or column is named as such rather than guessed at", {
  s <- sch()
  expect_match(stage(mdb_explain("Peatland metadata", "WATER_TABLE", "3", s),
                     "schema"), "sheet not in the template")
  expect_match(stage(mdb_explain("Metadata", "MY_EXTRA_COLUMN", "3", s),
                     "schema"), "column not in the template")
})

test_that("a pre-validation rewrite shows up as a rewrite", {
  x <- mdb_explain("Metadata", "EPSG", "EPSG-4326 [WGS84]", sch())
  expect_match(stage(x, "rewrite"), "4326")
})

test_that("it refuses a vector rather than silently taking the first element", {
  s <- sch()
  expect_error(mdb_explain("Metadata", "ELEVATION", c("1", "2"), s), "single")
  expect_error(mdb_explain(c("Metadata", "People"), "ELEVATION", "1", s), "single")
})

test_that("the surfacing rule matches the report's own shape", {
  # METADATA and PEOPLE for column findings; any sheet for a whole-sheet one.
  expect_true(mebr:::.explain_surfaces("METADATA", "SCHEMA_LEVELS_VIOLATION")$yes)
  expect_true(mebr:::.explain_surfaces("PEOPLE", "SCHEMA_LEVELS_VIOLATION")$yes)
  expect_false(mebr:::.explain_surfaces("SPECIES_DETAILS", "SCHEMA_LEVELS_VIOLATION")$yes)
  expect_false(mebr:::.explain_surfaces("VEGETATION_METADATA", "SCHEMA_RANGE_VIOLATION")$yes)
  expect_true(mebr:::.explain_surfaces("SPECIES_DETAILS", "SCHEMA_HEADERLESS_SHEET")$yes)
})

test_that("every type in the code map resolves to a real glossary entry", {
  for (code in unique(mebr:::.EXPLAIN_TYPE_CODE))
    expect_true(code %in% names(mebr:::.FLAG_GLOSSARY), info = code)
})


# ---- mdb_explain_flag ------------------------------------------------------

test_that("a flag lookup carries the two things the glossary does not say", {
  f <- mdb_explain_flag("SENSOR_SHIELDING_MISSING")
  expect_identical(f$severity, "CRITICAL")
  expect_true(f$blocks)            # whether it blocks
  expect_false(f$whole_sheet)      # whether it attaches to a sheet
  expect_match(f$description, "humidity")
})

test_that("a whole-sheet flag is marked as one", {
  f <- mdb_explain_flag("SCHEMA_HEADERLESS_SHEET")
  expect_true(f$whole_sheet)
  expect_output(print(f), "whichever sheet")
})

test_that("a timeseries flag says where it is reported, not 'Metadata and People'", {
  # This prevents TS_DUPLICATE_SERIES from printing "a column: reported only on
  # the Metadata and People sheets", which is wrong for a finding on the
  # timeseries; it is reported in the timeseries' own report section.
  out <- function(code) paste(utils::capture.output(print(mdb_explain_flag(code))), collapse = "\n")
  for (code in c("TS_DUPLICATE_SERIES", "TS_VALUE_CONFLICT", "TEMP_RANGE_UNUSUAL")) {
    expect_true(mdb_explain_flag(code)$timeseries, info = code)
    expect_match(out(code), "attached to the timeseries: reported in its own report section",
                 fixed = TRUE, info = code)
    expect_false(grepl("Metadata and People", out(code), fixed = TRUE), info = code)
  }
  # The other two kinds keep their words.
  expect_match(out("SENSOR_SHIELDING_MISSING"),
               "attached to a column: reported only on the Metadata and People sheets", fixed = TRUE)
  expect_match(out("SCHEMA_HEADERLESS_SHEET"),
               "attached to the sheet: reported whichever sheet raises it", fixed = TRUE)
  expect_false(mdb_explain_flag("SENSOR_SHIELDING_MISSING")$timeseries)
})

test_that("a MAJOR flag is not described as blocking", {
  f <- mdb_explain_flag("CROSSREF_SPECIES_DATA_DECLARED_MISSING")
  expect_identical(f$severity, "MAJOR")
  expect_false(f$blocks)
  expect_output(print(f), "does not block")
})

test_that("a flag that can be Critical or less blocks when it is Critical", {
  # This prevents "(does not block)" from telling a curator that a flag which
  # blocks at Critical never blocks.
  out <- function(code) paste(utils::capture.output(print(mdb_explain_flag(code))), collapse = "\n")
  f <- mdb_explain_flag("TS_DUPLICATE_SERIES")
  expect_identical(f$severity, "CRITICAL/MAJOR")
  expect_false(f$blocks)
  expect_true(f$blocks_when_critical)
  expect_match(out("TS_DUPLICATE_SERIES"),
               "severity    CRITICAL/MAJOR  (blocks the submission when Critical)", fixed = TRUE)
  expect_match(out("SCHEMA_EMPTY_COLUMN"),
               "severity    CRITICAL/MAJOR/MINOR  (blocks the submission when Critical)", fixed = TRUE)
  # Critical alone keeps its label, Major and Minor theirs.
  expect_match(out("SENSOR_SHIELDING_MISSING"),
               "severity    CRITICAL  (blocks the submission)\n", fixed = TRUE)
  expect_false(mdb_explain_flag("SENSOR_SHIELDING_MISSING")$blocks_when_critical)
  expect_match(out("CROSSREF_SPECIES_DATA_DECLARED_MISSING"),
               "severity    MAJOR  (does not block)", fixed = TRUE)
  expect_match(out("TEMP_SPIKE_SUSPECTED"), "severity    MINOR  (does not block)", fixed = TRUE)
  # Every flag in the glossary gets one of the three, by its tiers.
  for (code in names(mebr:::.FLAG_GLOSSARY)) {
    x <- mdb_explain_flag(code)
    tiers <- strsplit(x$severity, "/", fixed = TRUE)[[1]]
    expect_identical(x$blocks, identical(tiers, "CRITICAL"), info = code)
    expect_identical(x$blocks_when_critical, length(tiers) > 1L && "CRITICAL" %in% tiers, info = code)
  }
})

test_that("an example for one tier only is printed under that tier, and one for each under each", {
  # TS_DUPLICATE_SERIES: the copy example is the Critical's; the Major (a pair
  # confirmed not to be a copy) has one of its own, as mdb_flag_glossary() gives
  # it. This prevents the print from showing the copy example for both tiers.
  ex <- mebr:::.FLAG_EXAMPLES[["TS_DUPLICATE_SERIES"]]
  ex_major <- mebr:::.FLAG_EXAMPLE_BY_SEVERITY[["TS_DUPLICATE_SERIES"]][["MAJOR"]]
  f <- mdb_explain_flag("TS_DUPLICATE_SERIES")
  expect_identical(f$example, c(CRITICAL = ex, MAJOR = ex_major))
  out <- utils::capture.output(print(f))
  i <- which(out == "  example")
  expect_length(i, 1L)
  expect_true(startsWith(out[i + 1L], paste0("  CRITICAL    ", substr(ex, 1L, 30L))))
  expect_true(any(startsWith(out, paste0("  MAJOR       ", substr(ex_major, 1L, 30L)))))
  expect_false(any(grepl("^  example     ", out)))
  # The glossary agrees: an example on the Critical row and on the Major.
  g <- mdb_flag_glossary()
  g <- g[g[["Flag code"]] == "TS_DUPLICATE_SERIES", , drop = FALSE]
  expect_identical(g$Example, c(ex, ex_major))
  # A flag whose example is for every tier keeps the one line.
  code <- setdiff(names(mebr:::.FLAG_EXAMPLES), names(mebr:::.FLAG_EXAMPLE_BY_SEVERITY))[1]
  x <- mdb_explain_flag(code)
  expect_null(names(x$example))
  expect_true(any(grepl("^  example     ", utils::capture.output(print(x)))))
})

test_that("an unknown code fails with a usable message", {
  expect_error(mdb_explain_flag("NOT_A_REAL_FLAG"), "Unknown flag code")
  # a near miss should point at the real one rather than just refusing
  expect_error(mdb_explain_flag("SENSOR_SHIELDING_MISSIN"), "Did you mean")
  expect_error(mdb_explain_flag(c("A", "B")), "single")
})

test_that("case and padding do not matter", {
  expect_identical(mdb_explain_flag("  sensor_shielding_missing  ")$code,
                   "SENSOR_SHIELDING_MISSING")
})


# ---- edge cases of mdb_explain ----------------------------------------------

test_that("asking a question changes nothing", {
  # write_transformations_manifest() writes out every identifier it holds when
  # it is given none, so a stray "explain" entry would land in a real run's
  # manifest. The two rewrite steps mdb_explain runs
  # (canonicalise_special_columns and canonicalise_levels) both call
  # record_transformation, so the log has to be restored.
  mebr:::start_transformations("REALRUN")
  before <- mebr:::get_transformations("REALRUN")
  invisible(capture.output({
    mdb_explain("Metadata", "SENSOR_SHIELDING", "SHIELD", sch())
    mdb_explain("Metadata", "EPSG", "EPSG-4326 [WGS84]", sch())
  }))
  expect_identical(nrow(mebr:::get_transformations("REALRUN")), nrow(before))
  expect_identical(nrow(mebr:::get_transformations("explain")), 0L)
})

test_that("a blank value is missing, not a violation", {
  # This prevents reporting "" as a blocking RANGE violation, which the pipeline
  # never raises: the reader gives an empty cell as NA and the checkers skip NA.
  s <- sch()
  for (v in list("", "   ", NA_character_)) {
    x <- mdb_explain("Metadata", "EPSG", v, s)
    expect_null(x$code, info = sprintf("[%s]", v))
    expect_false(x$blocks)
  }
  expect_match(stage(mdb_explain("Metadata", "EPSG", "", s), "load"), "blank")
})

test_that("the timeseries is recognised by its real sheet name", {
  # The report keys it TIMESERIES but the workbook tab is "Raw time series
  # data", so matching the key alone would miss the timeseries sheet of every
  # submission.
  expect_true(mebr:::.explain_is_timeseries("RAW_TIME_SERIES_DATA"))
  expect_true(mebr:::.explain_is_timeseries("TIMESERIES"))
  expect_true(mebr:::.explain_surfaces("RAW_TIME_SERIES_DATA", "X")$yes)
  x <- mdb_explain("Raw time series data", "clim_ts_values", "12.5", sch())
  expect_true(x$out_of_scope)
  expect_match(stage(x, "schema"), "timeseries")
  # ... and it must not claim a clean bill of health it did not check.
  expect_output(print(x), "not answerable")
})

test_that("a free-text column still shows the severity of an empty one", {
  # RAW_DATA_IDENTIFIER is NO_CONTROL but CRITICAL: nothing to violate, yet an
  # empty column blocks, so the trace shows the severity too.
  x <- mdb_explain("Metadata", "RAW_DATA_IDENTIFIER", "R1", sch())
  expect_match(stage(x, "schema"), "CRITICAL")
  expect_match(stage(x, "schema"), "NO_CONTROL")
})

test_that("an unmapped column does not error on the severity lookup", {
  # severity_map is a named character vector, so `[[` throws on an absent name.
  expect_error(mdb_explain("Raw time series data", "clim_ts_values", "1", sch()),
               NA)
  expect_error(mdb_explain("Metadata", "SOME_UNMAPPED_COLUMN", "x", sch()), NA)
})
