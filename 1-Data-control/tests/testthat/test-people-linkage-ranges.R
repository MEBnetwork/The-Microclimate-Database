# The Metadata rows that no People row owns (no People meta_id lists their row
# number) are listed in the finding as ranges, e.g., "1-80", not as "1, 2, 3, 4,
# 5, ... (75 more)". A range is written only for a run in which every number is
# an unowned row, so the submitter can copy it into People as it stands. The
# second test uses the meta_id "sty.80" (a spreadsheet in Polish turned "1-80"
# into a date). .id_ranges() in validate_crossref.R lists at most 10 ranges and
# counts the rest.

test_that("row numbers collapse into ranges only where the run is complete", {
  expect_identical(mebr:::.id_ranges(1:80), "1-80")
  expect_identical(mebr:::.id_ranges(c(1:5, 7, 9:80)), "1-5, 7, 9-80")
  expect_identical(mebr:::.id_ranges(c(3, 1, 2, 2)), "1-3")
  expect_identical(mebr:::.id_ranges(42), "42")
  expect_identical(mebr:::.id_ranges(integer(0)), "")
  # Many gaps: the first ten runs, then how many rows are left.
  expect_identical(mebr:::.id_ranges(seq(1, 30, by = 2)),
                   "1, 3, 5, 7, 9, 11, 13, 15, 17, 19, ... (5 more rows)")
})

test_that("the unowned rows of a People sheet that misses 1-80 read as 1-80", {
  meta <- data.frame(META_ID = as.character(1:184),
                     RAW_DATA_IDENTIFIER = paste0("R", 1:184), stringsAsFactors = FALSE)
  ts <- data.frame(RAW_DATA_IDENTIFIER = paste0("R", 1:184), VALUE = 1,
                   stringsAsFactors = FALSE)
  people <- data.frame(META_ID = c("sty.80", "81-184"), FIRSTNAME = c("A", "B"),
                       stringsAsFactors = FALSE)
  res <- validate_crossref(list(Metadata = meta, `Raw time series data` = ts,
                                People = people), id = "X")
  fl <- if (is.data.frame(res)) res else res$flags
  d <- paste(fl$description, collapse = " ")
  expect_match(d, "80 Metadata row(s) are owned by no one", fixed = TRUE)
  expect_match(d, "by any People row): 1-80.", fixed = TRUE)
  expect_match(d, "sty.80", fixed = TRUE)
})
