# SCHEMA_DOI_INVALID must not call a correct DOI invalid when the cell starts
# (or ends) with a no-break space (U+00A0) or another Unicode space, which
# trimws() does not remove, e.g., "https://doi.org/10.1000/note2.10001" with a
# U+00A0 in front. The DOI rule removes all Unicode white space from both ends
# first (.trim_unicode_space). The finding is a Minor, so no verdict depends on
# it. Most of these characters are typed as they are in this file (nb is a
# U+00A0), so an editor that replaces them would weaken the tests.

nb <- " "

doi_sch <- function() {
  mebr:::.apply_schema_overrides(mebr:::parse_schema(
    system.file("extdata", "columns_v3.xlsx", package = "mebr")))
}
doi_check <- function(doi) {
  df <- data.frame(meta_id = seq_along(doi), Experiment_doi = doi, stringsAsFactors = FALSE)
  res <- mebr:::validate_schema(df, "Metadata", doi_sch())
  f <- res$flags
  f[tolower(f$flag) %in% c("schema_doi", "schema_doi_invalid"), , drop = FALSE]
}

test_that("the trim removes the no-break space and the other Unicode spaces at both ends, and nothing inside", {
  tr <- mebr:::.trim_unicode_space
  expect_identical(tr(paste0(nb, "10.1002/x", nb)), "10.1002/x")
  expect_identical(tr(c("  a  ", "\ta\n", paste0(" a "), paste0("　a "), "\u0085a ")),
                   rep("a", 5))
  expect_identical(tr(paste0(nb, nb, "10.1002/a", nb, "b", nb)), paste0("10.1002/a", nb, "b"))   # inside stays
  expect_identical(tr(c(NA, "")), c(NA_character_, ""))
  expect_identical(tr(5L), "5")
  # What trimws() leaves, which is the fault.
  expect_identical(trimws(paste0(nb, "a")), paste0(nb, "a"))
})

test_that("a DOI and a doi.org link with a no-break space in front pass", {
  ok <- c(paste0(nb, "10.1000/note2.10001"),
          paste0(nb, "https://doi.org/10.1000/note2.10001"),
          paste0(nb, nb, "http://doi.org/10.5281/zenodo.123"))
  expect_identical(mebr:::check_doi(ok), character(0))
  expect_identical(nrow(doi_check(ok)), 0L)
  # At the end, and both ends, and with other Unicode spaces.
  more <- c(paste0("10.1000/note2.10001", nb), paste0(nb, "10.1000/note2.10001", nb),
            paste0(" https://doi.org/10.1000/note2.10001 "), paste0("　", "10.1000/note2.10001"))
  expect_identical(mebr:::check_doi(more), character(0))
  expect_identical(nrow(doi_check(more)), 0L)
  # As before: plain DOIs and padded ones pass.
  expect_identical(nrow(doi_check(c("10.1000/note2.10001", "  10.1000/note2.10001\t",
                                    "https://doi.org/10.1000/note2.10001"))), 0L)
})

test_that("a value that is not a DOI still fails, however it is padded", {
  expect_identical(mebr:::check_doi("Not published yet"), "invalid DOI(s): Not published yet")
  expect_match(mebr:::check_doi(paste0(nb, "Not published yet", nb)), "invalid DOI(s): Not published yet",
               fixed = TRUE)
  # Only the ends are trimmed: a space inside the number part still fails.
  expect_length(mebr:::check_doi(paste0(nb, "10. 1002/x")), 1L)
  expect_length(mebr:::check_doi("doi:10.1002/x"), 1L)
  # In the sheet check, mixed with correct DOIs: one finding, only the bad value counted.
  f <- doi_check(c(paste0(nb, "10.1000/note2.10001"), paste0(nb, "https://doi.org/10.1000/note2.10001"),
                   "Not published yet", "10.1000/note2.10001"))
  expect_identical(nrow(f), 1L)
  expect_match(f$description, "DOI check failed (1/4 values): invalid DOI(s): Not published yet", fixed = TRUE)
  # A Minor, so no verdict depends on it.
  expect_identical(toupper(f$severity), "MINOR")
})
