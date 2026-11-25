# Three small text changes
#   1. "Incident radiation" is another spelling of SOLAR_RADIATION.
#   2. The copied-series opening says the check's own threshold, not "nearly
#      every one".
#   3. GEO_SPATIAL_OUTLIER words itself by the number of distinct sites flagged.

schema_or_skip <- function() {
  skip_if_not_installed("readxl")
  p <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(p) || !file.exists(p), "schema not installed")
  mebr:::.apply_schema_overrides(mebr:::parse_schema(p))
}

# ---- 1. Incident radiation ---------------------------------------------------

test_that("Incident radiation is read as SOLAR_RADIATION, in any case and spacing", {
  s <- schema_or_skip()
  md <- data.frame(
    META_ID = 1:6,
    Microclimate_measurement = c("Incident radiation", "incident radiation",
                                 "INCIDENT_RADIATION", "  Incident   radiation ",
                                 "Soil radiation", "Solar radiation"),
    Unit = "W/m2", stringsAsFactors = FALSE)
  out <- mebr:::canonicalise_levels(md, "Metadata", s, identifier = "DS")
  expect_identical(out$Microclimate_measurement, rep("SOLAR_RADIATION", 6L))
  # No levels finding on the column, and the unit W/m2 fits the measurement.
  v <- validate_schema(out, "Metadata", s)
  expect_false(any(v$flags$column %in% "MICROCLIMATE_MEASUREMENT"))
  mc <- validate_microclimate(data.frame(
    RAW_DATA_IDENTIFIER = paste0("R", 1:6), MICROCLIMATE_MEASUREMENT = out$Microclimate_measurement,
    UNIT = md$Unit, SENSOR_HEIGHT = 200, stringsAsFactors = FALSE), "DS")$flags
  expect_false(any(mc$flag %in% "MC_UNIT_MEASUREMENT_MISMATCH"))
})

test_that("Incident radiation is traced as an accepted alias, and a near miss is still a finding", {
  s <- schema_or_skip()
  for (v in c("Incident radiation", "incident radiation")) {
    x <- mdb_explain("Metadata", "MICROCLIMATE_MEASUREMENT", v, s)
    expect_match(x$steps$what[x$steps$stage == "alias"], "SOLAR_RADIATION", info = v)
    expect_identical(x$steps$what[x$steps$stage == "validate"], "accepted", info = v)
    expect_false(x$blocks, info = v)
  }
  # Only that wording: another one still has to be settled by the submitter.
  y <- mdb_explain("Metadata", "MICROCLIMATE_MEASUREMENT", "Incident rays", s)
  expect_identical(y$code, "SCHEMA_LEVELS_VIOLATION")
  expect_true(y$blocks)
  # The alias sits with the other spelling of SOLAR_RADIATION, for SOLAR_RADIATION only.
  expect_identical(mebr:::.LEVEL_ALIASES$SOLAR_RADIATION, c("SOIL_RADIATION", "INCIDENT_RADIATION"))
  expect_false("INCIDENT_RADIATION" %in% unlist(mebr:::.LEVEL_ALIASES[names(mebr:::.LEVEL_ALIASES) != "SOLAR_RADIATION"]))
})

# ---- 2. The copied-series opening --------------------------------------------

test_that("the copied-series opening says the check's threshold, for one pair and for several", {
  one  <- paste("Two sensors have the same measurements: exactly the same value at 99% or more",
                "of the times they both have a measurement.")
  many <- function(n) paste(n, "pairs of sensors have the same measurements: in each pair,",
                            "exactly the same value at 99% or more of the times the two both have a measurement.")
  expect_true(startsWith(mebr:::.dup_series_text(1L, "copy"), paste(one, "")))
  expect_true(startsWith(mebr:::.dup_series_text(3L, "twice"), paste(many(3L), "")))
  expect_true(startsWith(mebr:::.dup_series_text(1500L, "cols"), paste(many("1,500"), "")))
  # The Major forms open alike.
  expect_true(startsWith(mebr:::.dup_series_text(1L, "copy", "MAJOR"),
                         paste(one, "Such a match usually means")))
  expect_true(startsWith(mebr:::.dup_series_text(2L, c("copy", "twice"), "MAJOR"),
                         paste(many(2L), "Such a match usually means")))
  # Nothing of the old opening is left.
  for (txt in c(mebr:::.dup_series_text(1L, "copy"), mebr:::.dup_series_text(4L, c("copy", "cols")),
                mebr:::.dup_series_text(1L, "copy", "MAJOR")))
    expect_false(grepl("wherever they overlap|nearly every|every time", txt))
})

test_that("the opening's number is the check's own threshold", {
  expect_identical(mebr:::.DUP_MIN_EQUAL, 0.99)
  # Built from the constant: with another threshold in the function's scope the
  # text follows it.
  f <- mebr:::.dup_series_text
  environment(f) <- list2env(list(.DUP_MIN_EQUAL = 0.95), parent = environment(f))
  expect_match(f(1L, "copy"), "the same value at 95% or more of the times they both", fixed = TRUE)
  expect_match(f(2L, "copy", "MAJOR"), "in each pair, exactly the same value at 95% or more of the times the two both",
               fixed = TRUE)
})

# ---- 3. The spatial outlier text by the number of sites -----------------------

.so_singular_desc <- paste("One site sits much farther away from the rest of the dataset's sites than",
                           "the others do, so it stands out as a possible location error.")
.so_singular_fix  <- paste("You can check the outlier site's coordinates; if the location is",
                           "intentional, it can be left as is.")
.so_plural_desc   <- paste("Some sites sit much farther away from the rest of the dataset's sites than",
                           "the others do, so they stand out as possible location errors.")
.so_plural_fix    <- paste("You can check the coordinates of the sites that stand out; if the locations",
                           "are intentional, they can be left as they are.")

# A dataset of 30 sites in Namibia and some far away (Antarctica), `site` and
# `lat`/`lon` giving the far rows.
.so_dataset <- function(site, lat, lon, with_site_id = TRUE) {
  set.seed(1)
  near <- data.frame(Site_id = paste0("N", 1:30), Latitude = -22 + runif(30, 0, 0.3),
                     Longitude = 15.7 + runif(30, 0, 0.3), stringsAsFactors = FALSE)
  far <- data.frame(Site_id = site, Latitude = lat, Longitude = lon, stringsAsFactors = FALSE)
  d <- rbind(near, far)
  d$Country_code <- "NA"
  d$EPSG <- 4326L
  if (!with_site_id) d$Site_id <- NULL
  d
}
.so_geo <- function(d) {
  testthat::local_mocked_bindings(
    get_country_sf = function(...) stop("no outline needed here"),
    get_country_sf_buffered = function(...) stop("no outline needed here"),
    .package = "mebr", .env = parent.frame())
  suppressMessages(mebr:::validate_geo(list(Metadata = d)))
}

test_that("sites are counted by SITE_ID, and by coordinates where a row has none", {
  d <- data.frame(Site_id = c("A", "A", "B", NA, "", NA, "C"),
                  Latitude = c(1, 1, 2, 3, 3, 4, 5), Longitude = c(1, 1, 2, 3, 3, 4, 5))
  n <- mebr:::.geo_n_sites
  expect_identical(n(d, 1:2), 1L)                   # two sensors of site A
  expect_identical(n(d, 1:3), 2L)                   # A and B
  expect_identical(n(d, 4:5), 1L)                   # no SITE_ID, the same coordinates
  expect_identical(n(d, 4:6), 2L)                   # no SITE_ID, two coordinates
  expect_identical(n(d, 1:7), 5L)                   # A, B, C, and (3, 3) and (4, 4)
  expect_identical(n(d, integer(0)), 0L)
  # Without the column: distinct coordinates only, whatever the column is called.
  expect_identical(n(d[, c("Latitude", "Longitude")], c(1, 2, 3)), 2L)
  d$SITE_ID <- d$Site_id; d$Site_id <- NULL
  expect_identical(n(d, 1:3), 2L)
})

test_that("the text is the glossary's for one site and the approved one for several", {
  expect_identical(mebr:::.geo_outlier_text(1L), list(description = .so_singular_desc,
                                                      suggestion = .so_singular_fix))
  expect_identical(mebr:::.geo_outlier_text(2L), list(description = .so_plural_desc,
                                                      suggestion = .so_plural_fix))
  expect_identical(mebr:::.geo_outlier_text(6L)$description, .so_plural_desc)
  # No count, or an unreadable one: the singular, the glossary's own.
  expect_identical(mebr:::.geo_outlier_text(NULL)$description, .so_singular_desc)
  expect_identical(mebr:::.geo_outlier_text(NA)$suggestion, .so_singular_fix)
  # The glossary itself keeps the singular.
  g <- mebr:::.FLAG_GLOSSARY$GEO_SPATIAL_OUTLIER
  expect_identical(g$description, .so_singular_desc)
  expect_identical(g$suggestion, .so_singular_fix)
  gl <- mebr::mdb_flag_glossary()
  row <- gl[gl[["Flag code"]] == "GEO_SPATIAL_OUTLIER", ]
  expect_identical(row[["What it means"]], .so_singular_desc)
  expect_identical(row[["How to fix"]], .so_singular_fix)
  dashes <- paste0("[", intToUtf8(c(0x2013, 0x2014)), "]")
  for (txt in c(.so_plural_desc, .so_plural_fix)) expect_false(grepl(dashes, txt))
})

test_that("the check counts the distinct sites that stand out, not the rows", {
  # Three sensors of one site are far away: three rows, one site.
  one <- .so_geo(.so_dataset(c("FAR", "FAR", "FAR"), c(-77.50, -77.50, -77.50),
                             c(162.50, 162.50, 162.50)))
  oi <- one$spatial_outliers$issues$outliers
  expect_identical(oi$n_flagged, 3L)
  expect_identical(oi$n_sites, 1L)
  # Two far sites, three rows.
  two <- .so_geo(.so_dataset(c("FAR1", "FAR1", "FAR2"), c(-77.50, -77.50, -77.91),
                             c(162.50, 162.50, 162.90)))
  oi2 <- two$spatial_outliers$issues$outliers
  expect_identical(oi2$n_flagged, 3L)
  expect_identical(oi2$n_sites, 2L)
  # No SITE_ID column: the distinct coordinates, as the check always read them.
  nosite <- .so_geo(.so_dataset(c("a", "b", "c"), c(-77.50, -77.50, -77.50),
                                c(162.50, 162.51, 162.51), with_site_id = FALSE))
  expect_identical(nosite$spatial_outliers$issues$outliers$n_flagged, 3L)
  expect_identical(nosite$spatial_outliers$issues$outliers$n_sites, 2L)
})

test_that("one site that stands out keeps today's sentence and advice in every place", {
  g <- .so_geo(.so_dataset(c("FAR", "FAR", "FAR"), c(-77.50, -77.50, -77.50),
                           c(162.50, 162.50, 162.50)))
  rep <- mebr:::.route_geo_flags(list(), g)
  e <- rep$METADATA$Minor$ERRORS$GEO_SPATIAL_OUTLIER$errors
  expect_identical(unique(e$description), .so_singular_desc)
  expect_identical(unique(e$suggestion), .so_singular_fix)
  # _FLAGS.csv and the PDF's table: the error table's Issue.
  et <- build_error_table(list(METADATA = rep$METADATA))
  iss <- et$Issue[et$Flag == "GEO_SPATIAL_OUTLIER"]
  expect_identical(iss, paste0(.so_singular_desc, " Fix: ", .so_singular_fix))
  # The review workbook's Summary.
  pr <- mebr:::.geo_to_per_row("DS", g)
  sm <- mebr:::.build_summary_df(pr)
  sm <- sm[sm[["Flag code"]] == "GEO_SPATIAL_OUTLIER", ]
  expect_identical(nrow(sm), 1L)
  expect_identical(sm$Description, .so_singular_desc)
  expect_identical(sm[["Suggested action"]], .so_singular_fix)
  expect_identical(sm[["Rows affected"]], "3")
})

test_that("several sites that stand out get the plural in every place the finding reaches", {
  g <- .so_geo(.so_dataset(c("FAR1", "FAR1", "FAR2"), c(-77.50, -77.50, -77.91),
                           c(162.50, 162.50, 162.90)))
  rep <- mebr:::.route_geo_flags(list(), g)
  e <- rep$METADATA$Minor$ERRORS$GEO_SPATIAL_OUTLIER$errors
  expect_identical(unique(e$description), .so_plural_desc)
  expect_identical(unique(e$suggestion), .so_plural_fix)
  # _FLAGS.csv and the PDF's table: the Issue, the sentence then the advice.
  et <- build_error_table(list(METADATA = rep$METADATA))
  iss <- et$Issue[et$Flag == "GEO_SPATIAL_OUTLIER"]
  expect_identical(iss, paste0(.so_plural_desc, " Fix: ", .so_plural_fix))
  # The app's Findings tab reads the advice from that Issue, and its card or the
  # Locations tab can read the sentence from it (.own_sentence).
  expect_identical(mebr:::.app_finding_fix("GEO_SPATIAL_OUTLIER", iss), .so_plural_fix)
  expect_identical(mebr:::.own_sentence("GEO_SPATIAL_OUTLIER", iss), .so_plural_desc)
  expect_null(mebr:::.own_sentence("TS_DUPLICATE_SERIES", iss))
  expect_null(mebr:::.own_sentence("GEO_SPATIAL_OUTLIER", NA_character_))
  # The review workbook's Summary: one row, with its own text and advice.
  pr <- mebr:::.geo_to_per_row("DS", g)
  sm <- mebr:::.build_summary_df(pr)
  sm <- sm[sm[["Flag code"]] == "GEO_SPATIAL_OUTLIER", ]
  expect_identical(nrow(sm), 1L)
  expect_identical(sm$Description, .so_plural_desc)
  expect_identical(sm[["Suggested action"]], .so_plural_fix)
  expect_identical(sm[["Rows affected"]], "3")
  # And each flagged row's cell on the Metadata tab keeps what is wrong with it,
  # without the advice tail.
  sheet <- data.frame(Site_id = rep("x", 40L), stringsAsFactors = FALSE)
  aug <- mebr:::.augment_sheet_with_flags(sheet, "Metadata", pr)
  hit <- aug[["_FLAGS_"]][nzchar(aug[["_FLAGS_"]])]
  expect_length(hit, 3L)
  expect_false(any(grepl("Fix:", hit, fixed = TRUE)))
})
