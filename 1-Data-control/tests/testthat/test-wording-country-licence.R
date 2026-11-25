# Wording: a country check that compared nothing says so, the licence advice
# suggests the nearest licence only where the file gives one, and the PDF's line
# about the dataset number says the MDB team fills it in. The wording for
# repeated identifiers is tested in test-repeated-identifiers.R.

test_that("a country check that compared nothing is 'Not checked', with the reason, never 'Clear'", {
  skip_if_not_installed("sf")
  no_col <- check_country_match(data.frame(Latitude = 50.8, Longitude = 4.4))
  expect_identical(no_col$status, "skip")
  expect_identical(no_col$reason, "no_column")
  no_rows <- check_country_match(data.frame(Latitude = NA_real_, Longitude = 4.4, Country_code = "BE"))
  expect_identical(no_rows$reason, "no_rows")
  uk <- check_country_match(data.frame(Latitude = 51.5, Longitude = -0.1, Country_code = "UK"))
  expect_identical(uk$status, "skip")
  expect_identical(uk$reason, "no_outline")
  # A code with an outline is still compared.
  be <- check_country_match(data.frame(Latitude = 50.8, Longitude = 4.4, Country_code = "BE"))
  expect_false(identical(be$status, "skip"))

  expect_identical(.geo_country_not_checked(list(country_match = no_col)),
                   "your Metadata has no Country_code column.")
  expect_identical(.geo_country_not_checked(list(country_match = no_rows)),
                   "no site has both coordinates and a two-letter country code.")
  expect_identical(.geo_country_not_checked(list(country_match = uk)),
                   "we have no outline for the code UK.")
  expect_null(.geo_country_not_checked(list(country_match = be)))

  # The Locations tab: "Not checked" and why, the other checks still "Clear".
  h <- paste(as.character(.app_geo_checks_summary(data.frame(), list(status = "ok", not_run = character(0),
    country_not_checked = "we have no outline for the code UK."))), collapse = " ")
  expect_match(h, "Not checked", fixed = TRUE)
  expect_match(h, "No site could be compared with its country: we have no outline for the code UK.", fixed = TRUE)
  expect_identical(lengths(regmatches(h, gregexpr(">Clear<", h, fixed = TRUE))), 4L)

  # The PDF and the workbook's notes say it too.
  notes <- geo_to_notes(list(country_match = no_col))
  expect_true(any(grepl("== COUNTRY MATCH ==", notes, fixed = TRUE)))
  expect_true(any(grepl("Not checked. No site could be compared with its country: your Metadata has no Country_code column.",
                        notes, fixed = TRUE)))
})

test_that("the licence advice suggests the nearest licence only where the file gives one", {
  s <- .FLAG_GLOSSARY$LICENCE_NOT_ACCEPTED$suggestion
  expect_identical(s, paste("Change the LICENCE to CC-BY, CC0 or C. In the app you can choose one on the",
                            "Review tab instead, and we record it for you. Where your file gives a licence,",
                            "we suggest the nearest of the three; you choose."))
})

test_that("the PDF says the MDB team fills in the dataset number, without the old team name or BEXIS", {
  rmd <- readLines(system.file("report", "pipeline_report.Rmd", package = "mebr"), warn = FALSE)
  line <- grep("placeholder in the abstract", rmd, fixed = TRUE, value = TRUE)
  expect_length(line, 1L)
  expect_match(line, "is filled in by the MDB team. You do not need to do anything about it.", fixed = TRUE)
  expect_false(grepl("curator", line, fixed = TRUE))
  expect_false(grepl("BEXIS", line, fixed = TRUE))
})
