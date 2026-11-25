# A check that was skipped is "Not checked", never "Clear".
#
# 1. The spatial outlier check is skipped below 5 distinct places
#   (.GEO_OUTLIER_MIN_PLACES), because with four places its rule can never flag
#   anything. The Locations tab, the PDF's location section and the review
#   workbook's check table say "Not checked" with one sentence, in the same form
#   as the country check's "Not checked".
# 2. A FAIL blocked only by checks that could not run gets no "How to fix your
#   submission" strip: its three steps do not apply, and the banner says what to
#   do.

.nc_sentence <- paste("Your sites are at fewer than 5 distinct places, too few to tell whether",
                      "one of them lies far from the rest.")

.nc_km <- function(x) x / 111.195

# Places x km north of (50, 14), `rows` rows each.
.nc_places <- function(km, rows = 1L) {
  rows <- rep_len(rows, length(km))
  data.frame(Site_id = rep(paste0("S", seq_along(km)), times = rows),
             Latitude = 50 + .nc_km(rep(km, times = rows)),
             Longitude = 14, stringsAsFactors = FALSE)
}

# validate_geo() on a Metadata sheet, with no outline needed.
.nc_geo <- function(d) {
  testthat::local_mocked_bindings(
    get_country_sf = function(...) stop("no outline needed here"),
    get_country_sf_buffered = function(...) stop("no outline needed here"),
    .package = "mebr", .env = parent.frame())
  d$EPSG <- 4326L
  suppressMessages(mebr:::validate_geo(list(Metadata = d), identifier = "DS"))
}

.nc_text <- function(x) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", paste(as.character(x), collapse = " ")))

# ---- the sentence ---------------------------------------------------------------------------------

test_that("the sentence is for a skip below 5 places, and for no other result", {
  expect_identical(mebr:::.GEO_OUTLIER_FEW_PLACES_NOTE, .nc_sentence)

  # Four places: skipped, with the sentence.
  g4 <- .nc_geo(.nc_places(c(0, 1, 2, 30), rows = 10L))
  expect_identical(g4$spatial_outliers$status, "skip")
  expect_identical(mebr:::.geo_outlier_not_checked(g4), .nc_sentence)
  expect_identical(mebr:::.geo_outlier_few_places(g4$spatial_outliers), .nc_sentence)

  # Five places: the check ran (clear), and one far place is flagged; neither has it.
  g5 <- .nc_geo(.nc_places(c(0, 1, 2, 3, 4)))
  expect_identical(g5$spatial_outliers$status, "pass")
  expect_null(mebr:::.geo_outlier_not_checked(g5))
  gf <- .nc_geo(rbind(.nc_places(c(0, 0.4, 0.8, -0.4, -0.8, 1.2)),
                      data.frame(Site_id = "FAR", Latitude = 77, Longitude = 14)))
  expect_identical(gf$spatial_outliers$status, "flag")
  expect_null(mebr:::.geo_outlier_not_checked(gf))

  # No place at all (no row has both coordinates) is skipped too, but gets no
  # sentence about "fewer than 5 distinct places".
  none <- list(spatial_outliers = mebr:::check_spatial_outliers(
    data.frame(Latitude = c(NA_real_, 51), Longitude = c(4, NA_real_)), "Latitude", "Longitude"))
  expect_identical(none$spatial_outliers$status, "skip")
  expect_identical(none$spatial_outliers$n_places, 0L)
  expect_null(mebr:::.geo_outlier_not_checked(none))

  # Nothing to read: no sentence.
  expect_null(mebr:::.geo_outlier_not_checked(NULL))
  expect_null(mebr:::.geo_outlier_not_checked(list()))
  expect_null(mebr:::.geo_outlier_not_checked(list(error = "x", spatial_outliers = g4$spatial_outliers)))
})

# ---- the Locations tab ------------------------------------------------------------------------------

test_that("the Locations tab: a skipped outlier check is 'Not checked' with the sentence, in the country check's form", {
  skip_if_not_installed("shiny")
  g4 <- .nc_geo(.nc_places(c(0, 1, 2, 30), rows = 10L))
  gc <- list(status = "ran", not_run = character(0),
             country_not_checked = NULL, outlier_not_checked = mebr:::.geo_outlier_not_checked(g4))
  s <- .app_geo_checks_summary(data.frame(), gc)
  html <- paste(as.character(s), collapse = " ")
  txt <- .nc_text(s)
  # The outlier row, with its name, "Not checked" and the sentence.
  expect_match(txt, paste("Spatial consistency Not checked", .nc_sentence), fixed = TRUE)
  # In the class, icon and parts the country check uses.
  expect_match(html, "geo-check notrun", fixed = TRUE)
  expect_match(html, "geo-check-status\">Not checked<", fixed = TRUE)
  expect_match(html, paste0("geo-check-note\">", .nc_sentence, "<"), fixed = TRUE)
  expect_match(html, "fa-circle-info", fixed = TRUE)
  # The other four are still Clear, and the outlier row is not one of them.
  expect_identical(lengths(regmatches(txt, gregexpr("Clear", txt, fixed = TRUE))), 4L)
  expect_false(grepl("Spatial consistency Clear", txt, fixed = TRUE))
  expect_identical(lengths(regmatches(html, gregexpr("geo-check notrun", html, fixed = TRUE))), 1L)

  # Beside the country check's own "Not checked": two rows, each with its reason.
  gc2 <- c(gc[c("status", "not_run")], list(
    country_not_checked = "we have no outline for the code UK.",
    outlier_not_checked = .nc_sentence))
  html2 <- paste(as.character(.app_geo_checks_summary(NULL, gc2)), collapse = " ")
  txt2 <- .nc_text(.app_geo_checks_summary(NULL, gc2))
  expect_match(txt2, "Country match Not checked No site could be compared with its country: we have no outline for the code UK.",
               fixed = TRUE)
  expect_match(txt2, paste("Spatial consistency Not checked", .nc_sentence), fixed = TRUE)
  expect_identical(lengths(regmatches(html2, gregexpr("geo-check notrun", html2, fixed = TRUE))), 2L)
  expect_identical(lengths(regmatches(txt2, gregexpr("Clear", txt2, fixed = TRUE))), 3L)
})

test_that("the Locations tab: a flagged outlier check and a clear one read as before", {
  skip_if_not_installed("shiny")
  # Flagged: the finding's own row, not "Not checked".
  fl <- data.frame(flag_code = "GEO_SPATIAL_OUTLIER", severity = "Minor",
                   detail = NA_character_, stringsAsFactors = FALSE)
  hf <- paste(as.character(.app_geo_checks_summary(fl, list(status = "ran", not_run = character(0)))), collapse = " ")
  expect_match(hf, "geo-check flagged", fixed = TRUE)
  expect_false(grepl("Not checked", hf, fixed = TRUE))
  expect_false(grepl("geo-check notrun", hf, fixed = TRUE))
  # Clear: with no skip, five checks, all Clear, no note.
  for (gc in list(NULL, list(status = "ran", not_run = character(0)),
                  list(status = "ran", not_run = character(0), country_not_checked = NULL,
                       outlier_not_checked = NULL))) {
    txt <- .nc_text(.app_geo_checks_summary(NULL, gc))
    expect_identical(lengths(regmatches(txt, gregexpr("Clear", txt, fixed = TRUE))), 5L)
    expect_false(grepl("Not checked", txt, fixed = TRUE))
  }
  # A flagged outlier wins over a stale sentence on the same list.
  hf2 <- paste(as.character(.app_geo_checks_summary(fl, list(status = "ran", not_run = character(0),
                                                           outlier_not_checked = .nc_sentence))), collapse = " ")
  expect_match(hf2, "geo-check flagged", fixed = TRUE)
  expect_false(grepl("Not checked", hf2, fixed = TRUE))
  # The country check's own "Not checked" is as it was, with the outlier clear.
  txt3 <- .nc_text(.app_geo_checks_summary(NULL, list(status = "ran", not_run = character(0),
    country_not_checked = "we have no outline for the code UK.")))
  expect_match(txt3, "Country match Not checked No site could be compared with its country: we have no outline for the code UK.",
               fixed = TRUE)
  expect_match(txt3, "Spatial consistency Clear", fixed = TRUE)
  expect_identical(lengths(regmatches(txt3, gregexpr("Not checked", txt3, fixed = TRUE))), 1L)
})

# ---- the PDF's location section ----------------------------------------------------------------------

test_that("the PDF's location section says 'Not checked' for a skipped outlier check, never that it passed", {
  g4 <- .nc_geo(.nc_places(c(0, 1, 2, 30), rows = 10L))
  notes <- mebr:::geo_to_notes(g4)
  expect_true(any(grepl("== SPATIAL OUTLIERS ==", notes, fixed = TRUE)))
  expect_true(paste0("  Not checked. ", .nc_sentence) %in% notes)
  # Nothing else about the check: no distances, no "Why", no "Action".
  so_at <- grep("== SPATIAL OUTLIERS ==", notes, fixed = TRUE)
  expect_identical(notes[(so_at + 1L):length(notes)], paste0("  Not checked. ", .nc_sentence))

  # The Rmd takes the "== TITLE ==" and the sentence under "Spatial consistency".
  rmd <- readLines(system.file("report", "pipeline_report.Rmd", package = "mebr"), warn = FALSE)
  expect_true(any(grepl("\"SPATIAL OUTLIERS\"          = \"Spatial consistency\"", rmd, fixed = TRUE)))

  # A check that ran and found nothing adds no note (the section's "passed" line stands),
  # and a flagged one is as before.
  g5 <- .nc_geo(.nc_places(c(0, 1, 2, 3, 4)))
  expect_false(any(grepl("SPATIAL OUTLIERS", mebr:::geo_to_notes(g5), fixed = TRUE)))
  gf <- .nc_geo(rbind(.nc_places(c(0, 0.4, 0.8, -0.4, -0.8, 1.2)),
                      data.frame(Site_id = "FAR", Latitude = 77, Longitude = 14)))
  nfl <- mebr:::geo_to_notes(gf)
  expect_true(any(grepl("== SPATIAL OUTLIERS ==", nfl, fixed = TRUE)))
  expect_true(any(grepl("km from spatial median", nfl, fixed = TRUE)))
  expect_false(any(grepl("fewer than 5 distinct places", nfl, fixed = TRUE)))

  # With no place at all: nothing is said (as before).
  none <- list(spatial_outliers = mebr:::check_spatial_outliers(
    data.frame(Latitude = NA_real_, Longitude = NA_real_), "Latitude", "Longitude"))
  expect_false(any(grepl("SPATIAL OUTLIERS", mebr:::geo_to_notes(none), fixed = TRUE)))

  # Beside the country check's "Not checked" both sections stand.
  gu <- .nc_geo(transform(.nc_places(c(0, 1, 2, 30), rows = 10L), Country_code = "UK"))
  nu <- mebr:::geo_to_notes(gu)
  expect_true(paste0("  Not checked. ", .nc_sentence) %in% nu)
})

# ---- the review workbook ---------------------------------------------------------------------------------

test_that("the review workbook's check table says 'Not checked' with the sentence for a skip below 5 places", {
  g4 <- .nc_geo(.nc_places(c(0, 1, 2, 30), rows = 10L))
  tab <- mebr:::.build_geo_checks_df(g4)
  row <- tab[tab$Check == "Spatial consistency", ]
  expect_identical(row$Status, "Not checked")
  expect_identical(row$Note, .nc_sentence)
  expect_false(grepl("No sites are unusually distant", row$Note, fixed = TRUE))

  # A check that ran keeps its words.
  g5 <- .nc_geo(.nc_places(c(0, 1, 2, 3, 4)))
  r5 <- mebr:::.build_geo_checks_df(g5)
  r5 <- r5[r5$Check == "Spatial consistency", ]
  expect_identical(r5$Status, "No findings")
  expect_identical(r5$Note, "No sites are unusually distant from the spatial median.")
  gf <- .nc_geo(rbind(.nc_places(c(0, 0.4, 0.8, -0.4, -0.8, 1.2)),
                      data.frame(Site_id = "FAR", Latitude = 77, Longitude = 14)))
  rf <- mebr:::.build_geo_checks_df(gf)
  rf <- rf[rf$Check == "Spatial consistency", ]
  expect_identical(rf$Status, "Flagged")
  expect_match(rf$Note, "are unusually far from the spatial median of the submission.", fixed = TRUE)

  # With no place at all the status is "Not checked" as before, and the note is what it was.
  none <- list(spatial_outliers = mebr:::check_spatial_outliers(
    data.frame(Latitude = NA_real_, Longitude = NA_real_), "Latitude", "Longitude"))
  rn <- mebr:::.build_geo_checks_df(none)
  rn <- rn[rn$Check == "Spatial consistency", ]
  expect_identical(rn$Status, "Not checked")
  expect_identical(rn$Note, "No sites are unusually distant from the spatial median.")
})

# ---- the Findings tab's "How to fix your submission" strip ------------------------------------------------

.nc_flags <- function(...) {
  codes <- c(...)
  data.frame(severity = rep("Critical", length(codes)), flag_code = codes,
             sheet = "METADATA", column = NA_character_, stringsAsFactors = FALSE)
}
.nc_howto <- function(fl, verdict = "FAIL", ...) {
  skip_if_not_installed("shiny")
  .app_findings_howto(fl, c(X = verdict), ...)
}

test_that("a FAIL blocked only by checks that could not run has no 'How to fix' strip", {
  for (codes in list("CHECK_NOT_RUN", "TS_DUPLICATE_TIMEFRAME_NOT_RUN",
                     c("CHECK_NOT_RUN", "CHECK_NOT_RUN"),
                     c("CHECK_NOT_RUN", "TS_DUPLICATE_TIMEFRAME_NOT_RUN"))) {
    fl <- do.call(.nc_flags, as.list(codes))
    expect_null(.nc_howto(fl), info = paste(codes, collapse = ", "))
    # The banner's rule is the one that decides.
    expect_true(.app_criticals_all_not_run(fl), info = paste(codes, collapse = ", "))
  }
  # A Major or Minor beside them blocks nothing, so the strip is still left out.
  fl <- rbind(.nc_flags("CHECK_NOT_RUN"),
              data.frame(severity = c("Major", "Minor"), flag_code = c("TS_VALUE_CONFLICT", "GEO_SPATIAL_OUTLIER"),
                         sheet = c("TIMESERIES", "METADATA"), column = NA_character_, stringsAsFactors = FALSE))
  expect_null(.nc_howto(fl))
})

test_that("with any other Critical beside a check that could not run, the strip stays", {
  for (nr in c("CHECK_NOT_RUN", "TS_DUPLICATE_TIMEFRAME_NOT_RUN")) {
    for (other in c("TS_VALUE_CONFLICT", "SCHEMA_MISSING_REQUIRED")) {
      h <- .nc_text(.nc_howto(.nc_flags(nr, other)))
      expect_match(h, "How to fix your submission", fixed = TRUE, info = paste(nr, other))
      expect_match(h, "Build and download the report and workbook", fixed = TRUE, info = paste(nr, other))
      expect_match(h, "Correct your file and upload it again.", fixed = TRUE, info = paste(nr, other))
    }
  }
})

test_that("an ordinary FAIL keeps the strip, and a PASS keeps the soft note", {
  h <- .nc_text(.nc_howto(.nc_flags("TS_VALUE_CONFLICT")))
  expect_match(h, "How to fix your submission", fixed = TRUE)
  expect_match(h, "Correct your file and upload it again.", fixed = TRUE)
  h2 <- .nc_text(.nc_howto(.nc_flags("TS_VALUE_CONFLICT", "TS_VALUE_CONFLICT")))
  expect_match(h2, "How to fix your submission", fixed = TRUE)

  # A PASS with advisory findings only: the soft note.
  adv <- data.frame(severity = c("Major", "Minor"), flag_code = c("TS_VALUE_CONFLICT", "GEO_SPATIAL_OUTLIER"),
                    sheet = c("TIMESERIES", "METADATA"), column = NA_character_, stringsAsFactors = FALSE)
  hp <- .nc_text(.nc_howto(adv, verdict = "PASS"))
  expect_match(hp, "Worth a look, but nothing here blocks your submission.", fixed = TRUE)
  expect_false(grepl("How to fix your submission", hp, fixed = TRUE))
  # A PASS with a check that did not run recorded as a Major is not the strip's concern.
  expect_match(.nc_text(.nc_howto(data.frame(severity = "Major", flag_code = "CHECK_NOT_RUN",
                                             sheet = "METADATA", column = NA_character_), verdict = "PASS")),
               "Worth a look", fixed = TRUE)

  # A rejected file keeps its own strip, even when the only Critical is a check not run.
  hr <- .nc_text(.nc_howto(.nc_flags("CHECK_NOT_RUN"), verdict = "REJECTED"))
  expect_match(hr, "Your file could not be processed", fixed = TRUE)

  # No findings: nothing, as before.
  expect_null(.app_findings_howto(NULL))
  expect_null(.app_findings_howto(.nc_flags("CHECK_NOT_RUN")[0, ]))
})

test_that("the Findings tab draws no strip for a FAIL blocked only by checks that could not run", {
  for (p in c("shiny", "bslib")) skip_if_not_installed(p)
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    rv$verdicts <- c(X = "FAIL")
    rv$flags <- .nc_flags("CHECK_NOT_RUN")
    session$flushReact()
    got$only <- paste(unlist(output$flags), collapse = " ")
    rv$flags <- .nc_flags("CHECK_NOT_RUN", "TS_VALUE_CONFLICT")
    session$flushReact()
    got$both <- paste(unlist(output$flags), collapse = " ")
    session$close()
  })
  expect_false(grepl("How to fix your submission", got$only, fixed = TRUE))
  expect_false(grepl("findings-howto", got$only, fixed = TRUE))
  expect_match(got$both, "How to fix your submission", fixed = TRUE)
})
