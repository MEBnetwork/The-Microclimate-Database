# Elevation against the declared country.
#
# The schema's global range catches an elevation impossible anywhere on Earth.
# This catches one that is impossible in the declared country: 6644 m is
# unremarkable in general and cannot happen in Germany. A file whose elevations
# are all 100 times too large partly falls into that gap.

mk <- function(cc, el, rdi = NULL) {
  n <- max(length(cc), length(el))
  data.frame(
    RAW_DATA_IDENTIFIER = if (is.null(rdi)) paste0("R", seq_len(n)) else rdi,
    COUNTRY_CODE        = rep_len(cc, n),
    ELEVATION           = rep_len(el, n),
    stringsAsFactors    = FALSE)
}
codes <- function(df) validate_elevation(df)$per_row$flag_code


test_that("an elevation impossible for the declared country is flagged", {
  # The case this exists for: every elevation in the file 100 times too large
  # (6644 for 66.44 m).
  pr <- validate_elevation(mk("DE", c(6644, 7268, 8049)))$per_row
  expect_identical(nrow(pr), 3L)
  expect_true(all(pr$flag_code == "ELEVATION_IMPLAUSIBLE_FOR_COUNTRY"))
  expect_true(all(pr$severity == "MAJOR"))
  expect_true(grepl("2962", pr$detail[1], fixed = TRUE))   # Germany's summit
})

test_that("ordinary elevations for the same country pass", {
  expect_identical(codes(mk("DE", c(0, 150, 800, 2400, 2962))), character(0))
  expect_identical(codes(mk("NP", 5400)), character(0))     # Nepal, high but fine
  expect_identical(codes(mk("NL", -5)),   character(0))     # polder
  expect_identical(codes(mk("IL", -400)), character(0))     # Dead Sea shore
})

test_that("the margin is generous enough for a site near a summit", {
  # Germany's highest point is 2962; the margin allows 200 m of slack for
  # rounding, a site close to the top, and error in our own table.
  expect_identical(codes(mk("DE", 3100)), character(0))
  expect_identical(codes(mk("DE", 3400)), "ELEVATION_IMPLAUSIBLE_FOR_COUNTRY")
})

test_that("a country we have no entry for is skipped, not guessed at", {
  # Conservative on ignorance, same as an unrecognised device in
  # validate_sensor_length. A wrong maximum would produce false positives on
  # real data, so absence means silence.
  expect_identical(codes(mk("ZZ", 9000)), character(0))
  expect_identical(codes(mk(NA_character_, 9000)), character(0))
  expect_identical(codes(mk("", 9000)), character(0))
})

test_that("Namibia's country code survives the CSV read", {
  # Namibia's country code is "NA". With read.csv's defaults, that code in
  # country_elevation.csv would become a missing value, and the check would
  # silently skip every row declared in Namibia, so the loader reads the column
  # as character with no na.strings.
  tbl <- mebr:::.load_country_elevation()
  expect_true("NA" %in% tbl$country_code)
  expect_false(any(is.na(tbl$country_code)))
  # ... and it works end to end.
  expect_identical(codes(mk("NA", 1400)), character(0))            # normal
  expect_identical(codes(mk("NA", 8000)), "ELEVATION_IMPLAUSIBLE_FOR_COUNTRY")
})

test_that("a missing or non-numeric elevation is left to the schema", {
  expect_identical(codes(mk("DE", NA_real_)), character(0))
  df <- mk("DE", 100); df$ELEVATION <- "about 100 m"
  expect_identical(codes(df), character(0))
})

test_that("the check needs both columns and is silent without them", {
  expect_identical(nrow(validate_elevation(
    data.frame(ELEVATION = 9000))$per_row), 0L)
  expect_identical(nrow(validate_elevation(
    data.frame(COUNTRY_CODE = "DE"))$per_row), 0L)
  expect_identical(nrow(validate_elevation(NULL)$per_row), 0L)
  expect_identical(nrow(validate_elevation(data.frame())$per_row), 0L)
})

test_that("it never consults the coordinates", {
  # Elevation and coordinates are judged independently: either can be wrong
  # while the other is fine. Adding coordinates, right or wrong, must not change
  # the verdict.
  a <- mk("DE", 6644); a$LATITUDE <- 48.1; a$LONGITUDE <- 11.6   # really in DE
  b <- mk("DE", 6644); b$LATITUDE <- 27.9; b$LONGITUDE <- 86.9   # Everest
  expect_identical(codes(a), "ELEVATION_IMPLAUSIBLE_FOR_COUNTRY")
  expect_identical(codes(b), codes(a))
})

test_that("both directions fire, and the detail says which", {
  hi <- validate_elevation(mk("NL", 5000))$per_row
  lo <- validate_elevation(mk("CH", -800))$per_row
  expect_identical(nrow(hi), 1L)
  expect_true(grepl("above", hi$detail, fixed = TRUE))
  expect_identical(nrow(lo), 1L)
  expect_true(grepl("below", lo$detail, fixed = TRUE))
})

test_that("the summary flag groups by country and names the allowed window", {
  f <- validate_elevation(mk(c("DE", "DE", "NL"), c(6644, 7268, 5000)))$flags
  expect_identical(nrow(f), 1L)
  expect_identical(f$flag, "ELEVATION_IMPLAUSIBLE_FOR_COUNTRY")
  expect_true(grepl("2 rows in DE", f$description, fixed = TRUE))
  expect_true(grepl("1 row in NL",  f$description, fixed = TRUE))
  # It must not guess which of the two is wrong.
  expect_match(f$suggestion, "either could be the one that is wrong", fixed = TRUE)
})

test_that("the batch wrapper finds the metadata sheet and tolerates the rest", {
  norm <- list(
    A = list(Metadata = mk("DE", 6644)),
    B = list(Metadata = mk("DE", 500)),
    C = list(Timeseries = data.frame(x = 1)),   # no metadata sheet
    D = NULL)
  r <- validate_elevation_batch(norm)$results
  expect_identical(nrow(r$A$per_row), 1L)
  expect_identical(r$A$per_row$sheet, "Metadata")
  expect_identical(nrow(r$B$per_row), 0L)
  expect_identical(nrow(r$C$per_row), 0L)
  expect_identical(nrow(r$D$per_row), 0L)
})

test_that("the bundled table is well formed", {
  tbl <- mebr:::.load_country_elevation()
  expect_gt(nrow(tbl), 50L)
  expect_true(all(nchar(tbl$country_code) == 2L))
  expect_true(all(tbl$min_m <= tbl$max_m))
  expect_false(anyDuplicated(tbl$country_code) > 0L)
  # No country's floor may sit below the schema's global floor of -435 m, or the
  # two layers would disagree about the same value. The Dead Sea (Israel and
  # Palestine, -440 m in 2025 and still dropping) is the known exception until
  # the schema's floor is lowered.
  expect_true(all(tbl$min_m >= -435 | tbl$country_code %in% c("IL", "PS")))
  # Every code must be one the schema actually allows.
  sc <- mebr:::parse_schema(system.file("extdata", "columns_v3.xlsx",
                                        package = "mebr"))
  expect_true(all(tbl$country_code %in% sc$rules$METADATA$COUNTRY_CODE$values))
})

test_that("the loader rejects a malformed table", {
  wr <- function(lines) { p <- tempfile(fileext = ".csv"); writeLines(lines, p); p }
  bad <- wr(c("country_code,min_m", "DE,0"))
  expect_error(mebr:::.load_country_elevation(bad), "missing required columns")
  dup <- wr(c("country_code,min_m,max_m", "DE,0,2962", "DE,0,3000"))
  expect_error(mebr:::.load_country_elevation(dup), "duplicate country code")
  inv <- wr(c("country_code,min_m,max_m", "DE,3000,100"))
  expect_error(mebr:::.load_country_elevation(inv), "min <= max")
  on.exit(unlink(c(bad, dup, inv)), add = TRUE)
})

test_that("both flags are in all three glossary maps", {
  g <- mdb_flag_glossary()
  for (code in c("ELEVATION_IMPLAUSIBLE_FOR_COUNTRY", "ELEVATION_SCALE_SUSPECTED")) {
    row <- g[g[["Flag code"]] == code, ]
    expect_identical(nrow(row), 1L, info = code)
    expect_identical(row[["Severity"]][1], "MAJOR", info = code)
    expect_true(nzchar(row[["Where it appears"]][1]), info = code)
    expect_true(nzchar(row[["Example"]][1]), info = code)
    expect_true(nzchar(row[["What it means"]][1]), info = code)
  }
})

test_that("the global fallback window still matches the schema", {
  # .EL_GLOBAL_WINDOW is a copy of ELEVATION's RANGE rule, used when a country
  # is not in the table. Copies drift, so pin it.
  sc <- mebr:::parse_schema(system.file("extdata", "columns_v3.xlsx",
                                        package = "mebr"))
  r <- sc$rules$METADATA$ELEVATION
  expect_equal(mebr:::.EL_GLOBAL_WINDOW, c(r$min, r$max))
})


# ---- Pass 2: whole-column scaling -------------------------------------------

test_that("a uniformly scaled column is caught, including its plausible rows", {
  # A column of German elevations that are all 100 times too large, most of them
  # impossible, and dividing all of them by 100 makes the column sensible. 722
  # and 1392 are ordinary German elevations on their own and are only implicated
  # by the pattern.
  el <- c(rep(c(45000, 60000, 172466, 98000), 10), 722, 1392)
  pr <- validate_elevation(mk("DE", el))$per_row
  scale_rows <- pr[pr$flag_code == "ELEVATION_SCALE_SUSPECTED", ]
  expect_identical(nrow(scale_rows), 2L)           # only the two plausible ones
  expect_true(all(scale_rows$severity == "MAJOR"))
  expect_true(grepl("dividing", scale_rows$detail[1], fixed = TRUE))
  expect_true(grepl("7.22", scale_rows$detail[1], fixed = TRUE))
})

test_that("pass 2 adds to pass 1 and never replaces it", {
  el <- c(rep(c(45000, 60000, 172466, 98000), 10), 722, 1392)
  r <- validate_elevation(mk("DE", el))
  # Every impossible row still carries the per-country flag.
  expect_identical(sum(r$per_row$flag_code == "ELEVATION_IMPLAUSIBLE_FOR_COUNTRY"),
                   40L)
  expect_identical(sum(r$per_row$flag_code == "ELEVATION_SCALE_SUSPECTED"), 2L)
  expect_setequal(r$flags$flag,
                  c("ELEVATION_IMPLAUSIBLE_FOR_COUNTRY", "ELEVATION_SCALE_SUSPECTED"))
})

test_that("a few bad rows are NOT read as a scaled column", {
  # The false positive that matters. Three typos among 96 good German
  # elevations: dividing everything by 100 would also make them all "plausible",
  # so without the mostly-impossible requirement this would wrongly implicate 96
  # correct rows.
  el <- c(rep(c(200, 400, 650, 800), 24), 50000, 60000, 70000)
  r <- validate_elevation(mk("DE", el))
  expect_false("ELEVATION_SCALE_SUSPECTED" %in% r$flags$flag)
  expect_identical(sum(r$per_row$flag_code == "ELEVATION_IMPLAUSIBLE_FOR_COUNTRY"),
                   3L)
})

test_that("a short column is not enough to call a pattern", {
  expect_false("ELEVATION_SCALE_SUSPECTED" %in%
                 validate_elevation(mk("DE", c(50000, 60000)))$flags$flag)
})

test_that("a healthy column triggers neither pass", {
  r <- validate_elevation(mk("DE", c(12, 180, 340, 700, 1200, 2400)))
  expect_identical(nrow(r$per_row), 0L)
  expect_identical(nrow(r$flags), 0L)
})

test_that("scale detection works where the country is unlisted, via the global window", {
  # ZZ is not in the table, so pass 1 stays silent, but the column is still
  # obviously scaled against the global range.
  el <- rep(c(45000, 60000, 172466, 98000), 10)
  r <- validate_elevation(mk("ZZ", el))
  expect_false("ELEVATION_IMPLAUSIBLE_FOR_COUNTRY" %in% r$flags$flag)
  expect_true("ELEVATION_SCALE_SUSPECTED" %in% r$flags$flag)
})

test_that("the smallest divisor that fits is the one reported", {
  # Both 100 and 1000 would make this column plausible; the least aggressive
  # correction is the one to suggest.
  el <- rep(c(45000, 60000, 98000), 10)
  f <- validate_elevation(mk("DE", el))$flags
  d <- f$description[f$flag == "ELEVATION_SCALE_SUSPECTED"]
  expect_true(grepl("by 100", d, fixed = TRUE))
  expect_false(grepl("by 1000", d, fixed = TRUE))
})

test_that("the scaled-column advice ends with the approved sentence, in the finding and the glossary", {
  # The sentence does not ask the submitter to say so when they submit, because
  # there is no place to do that; a Major does not block.
  last <- paste("If the values really are as intended, nothing needs to change, and this",
                "finding does not block your submission.")
  el <- rep(c(45000, 60000, 98000), 10)
  f <- validate_elevation(mk("DE", el))$flags
  s <- f$suggestion[f$flag == "ELEVATION_SCALE_SUSPECTED"]
  expect_length(s, 1L)
  expect_true(endsWith(gsub("[[:space:]]+", " ", s), last))
  gl <- mebr:::.FLAG_GLOSSARY$ELEVATION_SCALE_SUSPECTED$suggestion
  expect_true(endsWith(gl, last))
  for (txt in c(s, gl)) expect_false(grepl("say so|record them", txt))
})
