test_that("validate-only run on ExamplePass yields PASS and writes manifests", {
  f   <- test_path("fixtures", "ExamplePass.xlsx")
  out <- tempfile("mebr_val_"); dir.create(out)
  cfg <- mdb_config(f, out, validate_only = TRUE, reference_year = 2026L)
  st  <- suppressWarnings(suppressMessages(run_pipeline(cfg)))
  expect_equal(unname(st$verdicts), "PASS")
  expect_gte(length(list.files(out, "_QA_DIGEST", recursive = TRUE)), 1L)
  expect_gte(length(list.files(out, "_FLAGS",     recursive = TRUE)), 1L)
})

test_that("the email check accepts international addresses and rejects garbage", {
  # Accented local parts and IDN domains are valid addresses and must pass; the
  # check is structural (catch typos/garbage), not RFC enforcement.
  ok <- c("marie.dupont@example.org", "élise.perez@example.org",
          "o'brien@x.co", "user+tag@sub.domain.co.uk", "naïve@doäin.fr")
  for (e in ok) expect_length(check_email(e), 0L)          # 0 messages = valid
  bad <- c("no-at-sign.com", "foo@bar", "a b@c.d", "@no-local.com", "two@@at.com")
  for (e in bad) expect_gt(length(check_email(e)), 0L)     # flagged
})

test_that(".apply_sheet_drop removes a named sheet from the normalised data", {
  sheets <- list(Metadata = data.frame(a = 1),
                 `Vegetation metadata` = data.frame(b = 2),
                 People = data.frame(c = 3))
  state <- list(norm = list(DS = sheets))
  # Case- and whitespace-insensitive match, and the sheet is gone afterwards.
  out  <- mebr:::.apply_sheet_drop(state, "vegetation metadata")
  kept <- names(mebr:::extract_data_list(out$norm)$DS)
  expect_false("Vegetation metadata" %in% kept)
  expect_true(all(c("Metadata", "People") %in% kept))
  # A no-op when nothing matches (and when the drop list is empty).
  expect_identical(names(mebr:::extract_data_list(
    mebr:::.apply_sheet_drop(state, "Nope")$norm)$DS), names(sheets))
  expect_identical(mebr:::.apply_sheet_drop(state, character(0)), state)
})

test_that("an empty data_dir errors clearly instead of an empty run", {
  empt <- tempfile("mebr_empty_"); dir.create(empt)
  expect_error(
    suppressMessages(run_pipeline(
      mdb_config(empt, tempfile("o_"), validate_only = TRUE))),
    "No files"
  )
})

test_that(".temp_value_cols excludes a starred identifier header (multi-sensor template)", {
  # The multi-sensor logger template has the header "Raw_data_identifier*". An
  # exact-name match misses the star and would scan the identifier numbers as
  # temperatures.
  df <- data.frame(check.names = FALSE,
                   `Raw_data_identifier*` = c("A", "A"),
                   Year = c(2020L, 2020L), Month = c(1L, 1L), Day = c(1L, 2L),
                   `Time (UTC+1)` = c("00:00", "00:10"),
                   T = c(1, 2), RH = c(50, 51))
  expect_setequal(mebr:::.temp_value_cols(df), c("T", "RH"))
  # A clean (unstarred) header is handled the same way.
  df2 <- df; names(df2)[1] <- "Raw_data_identifier"
  expect_setequal(mebr:::.temp_value_cols(df2), c("T", "RH"))
})

test_that(".build_ts_datetime never errors on unparseable date columns", {
  # Valid Y/M/D + time -> real POSIXct.
  dt <- mebr:::.build_ts_datetime(c(2020L, 2020L), c(1L, 1L), c(1L, 2L),
                                  c("00:00:00", "01:00:00"))
  expect_s3_class(dt, "POSIXct")
  expect_false(anyNA(dt))
  # Raw Excel/epoch serials that reach the pre-canon snapshot must degrade to NA,
  # not raise "character string is not in a standard unambiguous format".
  expect_silent(dt2 <- mebr:::.build_ts_datetime(
    c(45390, 45390), c(1707475800, 1707475800), c(1707475800, 1707475800), NULL))
  expect_true(all(is.na(dt2)))
})

# ---- geo swap deferral policy (Case A vs Case B) ----------------------------

test_that(".geo_defer_to_post_swap defers only for an impossible (Case A) swap", {
  # Case A - impossible as submitted (heuristic path). The only buildable outcome
  # is the swapped coordinates, so the post-swap checks are the meaningful ones.
  gr_a <- list(latlon_swap = list(status = "flag",
                                  issues = list(heuristic = list(message = "x"))))
  expect_true(mebr:::.geo_defer_to_post_swap(gr_a))

  # Case B - in range, detected only by the country-polygon test. A still-flagged
  # Case B swap has NOT been physically applied (a successful apply removes it),
  # so its flags describe the submitted coordinates: never defer. The decision is
  # a pure function of the geo_result, independent of mebr.geo_apply_swap.
  gr_b <- list(latlon_swap = list(status = "flag",
                                  issues = list(polygon_test = list(message = "x"))))
  old <- options(mebr.geo_apply_swap = TRUE); on.exit(options(old), add = TRUE)
  expect_false(mebr:::.geo_defer_to_post_swap(gr_b))
  options(mebr.geo_apply_swap = NULL)
  expect_false(mebr:::.geo_defer_to_post_swap(gr_b))

  # No swap flagged -> never defer.
  expect_false(mebr:::.geo_defer_to_post_swap(
    list(latlon_swap = list(status = "pass"))))
})

test_that(".route_geo_flags surfaces a Case B mismatch instead of hiding it", {
  # Case B: submitted coordinates fall outside the declared country (pre-swap
  # country_match flags rows 1-2); the swap-corrected re-check passes.
  # country_match must not defer to the passing post-swap result, because the
  # un-swapped originals are what gets exported. Otherwise, the mismatch would
  # be hidden.
  geo_b <- list(
    latlon_swap = list(status = "flag",
                       issues = list(polygon_test = list(message = "swap fits"))),
    range = list(status = "pass"),
    country_match = list(status = "flag", outside_rows = c(1L, 2L)),
    spatial_outliers = list(status = "pass"),
    crs_plausibility = list(status = "pass"),
    post_swap = list(range = list(status = "pass"),
                     country_match = list(status = "pass"),
                     spatial_outliers = list(status = "pass"),
                     crs_plausibility = list(status = "pass")))

  # A still-flagged Case B swap reports the mismatch on the submitted coordinates
  # (which get exported) as GEO_COUNTRY_MISMATCH, alongside the swap suggestion -
  # regardless of the apply option, since a successfully-applied swap would no
  # longer be flagged here at all.
  rep0 <- mebr:::.route_geo_flags(list(), geo_b)
  codes <- names(rep0$METADATA$Major$ERRORS)
  expect_true("GEO_COUNTRY_MISMATCH" %in% codes)
  expect_true("GEO_LATLON_SWAP" %in% codes)

  # An impossible (Case A) swap DOES defer: the post-swap country check wins.
  geo_a <- geo_b
  geo_a$latlon_swap$issues <- list(heuristic = list(message = "lat out of range"))
  rep1 <- mebr:::.route_geo_flags(list(), geo_a)
  expect_false("GEO_COUNTRY_MISMATCH" %in%
                 names(rep1$METADATA$Major$ERRORS))
})

test_that("apply_geo_swap_batch applies an in-range (Case B) swap", {
  skip_if_not_installed("sf")
  skip_if_not_installed("rnaturalearth")
  skip_if_not_installed("rnaturalearthdata")
  # Belgium (~50.8 N, 4.35 E) entered with the columns reversed: Latitude holds
  # the longitude (4.35) and Longitude the latitude (50.8). Both values are in
  # range, so only the country-polygon test catches it. As submitted the point
  # sits at (lon 50.8, lat 4.35) - off Somalia, outside BE; swapped it lands in
  # Belgium.
  md <- data.frame(META_ID = 1L, Latitude = 4.35, Longitude = 50.8,
                   Country_code = "BE", stringsAsFactors = FALSE)
  nd <- list(DS = list(Metadata = md))
  out <- suppressWarnings(suppressMessages(mebr:::apply_geo_swap_batch(nd)))
  swapped <- out$DS$Metadata
  expect_equal(swapped$Latitude, 50.8)
  expect_equal(swapped$Longitude, 4.35)

  # Correctly-ordered Belgian coordinates are left untouched (the detector does
  # not flag them, so nothing is swapped).
  ok <- data.frame(META_ID = 1L, Latitude = 50.8, Longitude = 4.35,
                   Country_code = "BE", stringsAsFactors = FALSE)
  out2 <- suppressWarnings(suppressMessages(
    mebr:::apply_geo_swap_batch(list(DS = list(Metadata = ok)))))
  expect_equal(out2$DS$Metadata$Latitude, 50.8)
  expect_equal(out2$DS$Metadata$Longitude, 4.35)
})

test_that(".route_geo_adjustments surfaces coordinate corrections as ADJUSTED, never blocking", {
  id <- "ADJ_TEST/ds"
  on.exit(mebr:::flush_transformations(id), add = TRUE)
  mebr:::record_transformation(id, stage = "repair_coordinates", kind = "coerce_value",
    column = "LATITUDE/LONGITUDE", original = "(4234.5, 1121.9)",
    canonical = "(42.345, 11.219)", n_affected = 1L)
  mebr:::record_transformation(id, stage = "normalise_longitude", kind = "coerce_value",
    column = "LONGITUDE", original = "-212.7", canonical = "147.3", n_affected = 3L)

  empty  <- list(MISSING = character(0), ERRORS = list())
  report <- list(METADATA = list(Critical = empty, Major = empty, Minor = empty))
  report <- mebr:::.route_geo_adjustments(report, id)

  adj <- report[["METADATA"]][["Adjusted"]]$ERRORS
  expect_true(all(c("GEO_DECIMAL_ADJUSTED", "GEO_LONGITUDE_ADJUSTED") %in% names(adj)))

  # Reaches the error table as advisory, tagged Adjusted, and never forces a FAIL.
  et <- build_error_table(report)
  adj_rows <- et[et$Severity == "Adjusted", , drop = FALSE]
  expect_equal(nrow(adj_rows), 2L)
  expect_true(all(adj_rows$Kind == "advisory"))
  expect_false(bexis_eval(report))
  expect_false(any_critical_error(report))
})

test_that("geo coordinate corrections are skipped when reviewing as submitted", {
  old <- getOption("mebr.geo_review_as_submitted")
  on.exit(options(mebr.geo_review_as_submitted = old), add = TRUE)
  # A missing-decimal coordinate that normally repairs to inside Italy.
  dat <- list(DS = list(Metadata = data.frame(
    Latitude = 4234.5, Longitude = 1121.9, Country_code = "IT",
    stringsAsFactors = FALSE)))

  options(mebr.geo_review_as_submitted = TRUE)
  kept <- suppressWarnings(suppressMessages(
    mebr:::repair_coordinate_decimals_batch(dat)))
  expect_equal(kept$DS$Metadata$Latitude, 4234.5)     # left exactly as submitted

  options(mebr.geo_review_as_submitted = FALSE)
  fixed <- suppressWarnings(suppressMessages(
    mebr:::repair_coordinate_decimals_batch(dat)))
  expect_lte(abs(fixed$DS$Metadata$Latitude), 90)     # repaired on a normal run
})

test_that(".render_date_issue_cell shows raw values, and (blank) for empty cells", {
  expect_equal(
    mebr:::.render_date_issue_cell(c("2020", NA, "", "  ", "abc", "13")),
    c("2020", "(blank)", "(blank)", "(blank)", "abc", "13"))
})

test_that("build_date_from_components maps distinct dates and flags invalid combos", {
  # Repeated dates (the giant-file shape: many readings per day) plus a Feb-30
  # and a month-0 that must fall to NA with one warning covering both.
  df <- tibble::tibble(
    YEAR  = c(2020L, 2020L, 2020L, 2021L, 2020L, 2020L),
    MONTH = c(3L,    3L,    3L,    2L,    2L,    0L),
    DAY   = c(1L,    1L,    2L,    30L,   29L,   5L))
  w <- character(0)
  out <- withCallingHandlers(
    mebr:::build_date_from_components(df, "YEAR", "MONTH", "DAY", identifier = "T"),
    warning = function(cnd) { w <<- c(w, conditionMessage(cnd)); invokeRestart("muffleWarning") })
  expect_equal(out$DATE,
               as.Date(c("2020-03-01","2020-03-01","2020-03-02", NA, "2020-02-29", NA)))
  expect_length(w, 1L)
  expect_match(w, "2 row\\(s\\) have invalid")   # Feb 30 and month 0

  # The distinct-then-map path must equal a naive per-row parse exactly, incl.
  # NA components and out-of-range values, on a larger mixed vector.
  set.seed(5)
  n <- 5000L
  big <- tibble::tibble(
    YEAR  = sample(2018:2023, n, TRUE),
    MONTH = sample(c(1:12, 0L, 13L), n, TRUE),
    DAY   = sample(c(1:31, 32L), n, TRUE))
  big$DAY[sample(n, 50)] <- NA_integer_
  ref <- {
    g <- !is.na(big$YEAR) & !is.na(big$MONTH) & !is.na(big$DAY)
    v <- rep(as.Date(NA), n)
    v[g] <- suppressWarnings(as.Date(sprintf("%04d-%02d-%02d",
             as.integer(big$YEAR[g]), as.integer(big$MONTH[g]), as.integer(big$DAY[g])),
             format = "%Y-%m-%d"))
    v
  }
  got <- suppressWarnings(
    mebr:::build_date_from_components(big, "YEAR", "MONTH", "DAY"))$DATE
  expect_identical(got, ref)
})

test_that("check_crs_plausibility flags projected coords too large to reproject", {
  skip_if_not_installed("sf")
  # Valid UTM 32N (Germany) reprojects cleanly -> pass.
  ok_df <- data.frame(Latitude = c(5282521, 5300000), Longitude = c(788427, 500000))
  expect_identical(mebr:::check_crs_plausibility(ok_df, 25832L)$status, "pass")

  # The same coordinates with a dropped decimal comma, so two decimal digits
  # became integer digits and every value is 100 times too large (e.g.,
  # 5282521,49 read as 528252149). Such values are outside the projection's
  # valid domain, so they reproject to NaN or to a point off the planet.
  # check_crs_plausibility reprojects them and flags the coordinates as CRITICAL
  # when more than half do not land on a valid location. Otherwise, they would
  # pass, and their reprojection would give a blank or nonsense map.
  bad_df <- data.frame(Latitude = c(528252100, 530000000),
                       Longitude = c(78842700, 50000000))
  res <- mebr:::check_crs_plausibility(bad_df, 25832L)
  expect_identical(res$status, "flag")
  expect_identical(res$issues$mismatch$severity, "CRITICAL")
  expect_match(res$issues$mismatch$message, "reproject to a valid location")

  # A projected CRS with genuine degree-range values is still the "may already be
  # WGS84" case (MAJOR), not this one.
  deg_df <- data.frame(Latitude = c(52.8, 53.0), Longitude = c(7.9, 8.1))
  expect_identical(mebr:::check_crs_plausibility(deg_df, 25832L)$issues$mismatch$severity,
                   "MAJOR")
})

test_that("repair_projected_coordinate_decimals restores dropped decimals per row", {
  skip_if_not_installed("sf")
  skip_if_not_installed("rnaturalearth")
  # Three magnitude groups from an inconsistently dropped decimal comma (0/1/2
  # decimals -> 10^0/10^1/10^2 too big). A single global divisor cannot fix all
  # three; per-row restoration must - keeping the coordinates in the declared
  # projected CRS (SoilTemp accepts native systems; validate_geo reprojects only
  # for the checks).
  meta <- data.frame(
    Latitude  = c(5277180, 52743577, 528252149),   # northing (Y), x1 / x10 / x100
    Longitude = c(795832,  7886348,  78842731),     # easting  (X)
    EPSG = 25832L, Country_code = "DE", stringsAsFactors = FALSE)
  rr <- mebr:::repair_projected_coordinate_decimals(meta, 25832L, identifier = "T")
  la <- as.numeric(rr$df$Latitude); lo <- as.numeric(rr$df$Longitude)
  expect_identical(as.integer(rr$df$EPSG[1]), 25832L)         # EPSG UNCHANGED (native)
  expect_equal(rr$n_restored, 3L)
  expect_true(all(is.finite(la)) && all(is.finite(lo)))
  # Recovered values are metres in the German UTM band (northing ~5.2-5.3M).
  expect_true(all(la > 5.0e6 & la < 6.2e6))
  expect_true(all(lo > 2.8e5 & lo < 9.2e5))
  # Reprojected from the declared EPSG (what the checks do), they land in Germany.
  de <- mebr:::get_country_sf_buffered("DE", 5000)
  g <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(
    data.frame(X = lo, Y = la), coords = c("X", "Y"), crs = 25832L), 4326))
  pts <- sf::st_as_sf(data.frame(lon = g[, 1], lat = g[, 2]),
                      coords = c("lon", "lat"), crs = 4326)
  inside <- suppressMessages(sf::st_within(pts, de, sparse = FALSE))
  expect_true(all(rowSums(inside) > 0))                        # all land in Germany

  # A geographic CRS is out of scope here (handled by repair_coordinate_decimals).
  geo <- data.frame(Latitude = 52.8, Longitude = 7.9, EPSG = 4326L,
                    Country_code = "DE", stringsAsFactors = FALSE)
  expect_identical(mebr:::repair_projected_coordinate_decimals(geo, 4326L)$n_restored, 0L)
})

test_that("content-aware sheet role rescues a mislabelled Vegetation sheet", {
  skip_if_not_installed("readxl")
  sp <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(sp), "schema not installed")
  sch <- parse_schema(sp)
  # Plot-level Vegetation METADATA columns in a sheet a submitter named "Vegetation
  # data" - it matches VEGETATION_METADATA, not the per-species VEGETATION_DATA.
  veg_cols <- c("Site_id", "survey_id", "Observation_date_year", "Plot_size",
                "Survey_method_short", "Survey_method_long", "LAI",
                "Height_E3_tree_layer", "basal_area_m2", "volume_m3",
                "stand_density_N", "dbh_cm", "SD_dbh_cm", "SD_height_m",
                "Broadleaves_perc", "Shannon_Index", "Shannon_exp",
                "development_stage")
  expect_identical(
    mebr:::.resolve_sheet_role(veg_cols, "VEGETATION_DATA", sch),
    "VEGETATION_METADATA")
  df <- as.data.frame(setNames(lapply(veg_cols, function(x) c("2021", "2021")),
                               veg_cols), stringsAsFactors = FALSE)
  fl <- mebr:::validate_schema(df, "Vegetation data", sch)$flags
  codes <- if (is.null(fl)) character(0) else fl$flag
  expect_false("SCHEMA_HEADERLESS_SHEET" %in% codes)   # no longer a false positive

  # A genuinely headerless sheet (data-shaped column names) still flags.
  gib <- as.data.frame(setNames(lapply(1:5, function(i) c("1", "2")),
                                c("37683", "0.12", "2021-06-15", "A10", "xx")))
  fl2 <- mebr:::validate_schema(gib, "Vegetation data", sch)$flags
  expect_true("SCHEMA_HEADERLESS_SHEET" %in% (if (is.null(fl2)) character(0) else fl2$flag))

  # A well-named sheet with a decent match is left on its declared role.
  expect_identical(
    mebr:::.resolve_sheet_role(c("SITE_ID", "SPECIES_NAME", "COVER", "PRESENCE"),
                              "VEGETATION_DATA", sch),
    "VEGETATION_DATA")
})

test_that("SENSOR_HEIGHT carries no range bound, but must still be a number", {
  skip_if_not_installed("readxl")
  sp <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(sp), "schema not installed")
  sch <- parse_schema(sp)
  # No limits on height or depth. A 40 m flux tower and a -27 m borehole are
  # both legitimate, so columns_v3 carries no bound at all (NUMERIC, matching
  # GPS_ACCURACY). Plausibility is asked as a question on the app's height card
  # instead of enforced here. This test makes sure the schema itself has no
  # range bound for SENSOR_HEIGHT (e.g., RANGE[-500,500] at CRITICAL), so no
  # runtime downgrade is needed to keep such heights from being Critical.
  expect_identical(sch$rules$METADATA$SENSOR_HEIGHT$type, "NUMERIC")
  expect_equal(toupper(sch$rules$METADATA$SENSOR_HEIGHT$severity), "MAJOR")

  df <- data.frame(
    Raw_data_identifier = c("L1", "L2", "L3"),
    Sensor_height       = c("30", "4000", "-2700"),   # tower and borehole
    stringsAsFactors = FALSE)
  fl <- mebr:::validate_schema(df, "Metadata", sch)$flags
  expect_identical(
    nrow(fl[fl$flag == "schema_range" & fl$column == "Sensor_height", , drop = FALSE]),
    0L)
  expect_false(any(toupper(fl$severity) == "CRITICAL" &
                   fl$column == "Sensor_height"))

  # ... but a value that is not a number at all is still caught.
  bad <- data.frame(Raw_data_identifier = "L1", Sensor_height = "about 30 cm",
                    stringsAsFactors = FALSE)
  bf <- mebr:::validate_schema(bad, "Metadata", sch)$flags
  bf <- bf[bf$column == "Sensor_height", , drop = FALSE]
  expect_identical(nrow(bf), 1L)
  expect_identical(bf$flag, "schema_numeric")
  expect_equal(toupper(bf$severity), "MAJOR")
})

test_that("ELEVATION's floor reaches the Dead Sea and its severity is Major", {
  skip_if_not_installed("readxl")
  sp <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(sp), "schema not installed")
  sch <- parse_schema(sp)
  # The floor of -435 includes the Dead Sea shore (-430), Death Valley (-86) and
  # Dutch polders (-7), which a floor such as -25 would exclude. The severity is
  # Major so a corrupted elevation is prominent in the report; neither Major nor
  # Minor blocks the verdict, only CRITICAL does.
  expect_equal(sch$rules$METADATA$ELEVATION$min, -435)
  expect_equal(sch$rules$METADATA$ELEVATION$max, 8000)
  expect_equal(toupper(sch$rules$METADATA$ELEVATION$severity), "MAJOR")

  df <- data.frame(Raw_data_identifier = c("L1", "L2", "L3"),
                   Elevation = c("-430", "8000", "125481"),  # Dead Sea, cap, junk
                   stringsAsFactors = FALSE)
  fl <- mebr:::validate_schema(df, "Metadata", sch)$flags
  el <- fl[fl$flag == "schema_range" & fl$column == "Elevation", , drop = FALSE]
  expect_identical(nrow(el), 1L)
  expect_equal(toupper(el$severity), "MAJOR")
  expect_true(grepl("125481", el$description, fixed = TRUE))
  expect_false(grepl("-430", el$description, fixed = TRUE))
})

test_that("a tall tower carries no Critical through the verdict path", {
  # The report / verdict / _FLAGS path takes a column's severity from the schema
  # Level, not from the flag. The schema gives SENSOR_HEIGHT the level Major, so
  # this guards that the two agree without a special case in translate_errors.
  skip_if_not_installed("readxl")
  cp <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(cp), "schema not installed")
  sch <- parse_schema(cp)
  md  <- data.frame(Raw_data_identifier = c("L1", "L2"),
                    Sensor_height = c("30", "4000"), stringsAsFactors = FALSE)
  norm <- list(DS = list(Metadata = md))
  sr <- mebr:::validate_schema_batch(norm, sch, verbose = FALSE)
  bt <- suppressMessages(mebr:::translate_errors_batch(
    norm = norm, schema_results = sr, schema = sch, columns_path = cp))
  et <- mebr:::build_error_table(bt$report[[1]])
  shr <- et[grepl("SENSOR_HEIGHT", toupper(paste(et$Column, et$Flag))), , drop = FALSE]
  expect_false(any(shr$Severity == "Critical"))
})

test_that("the assembler applies a submitter-confirmed sheet-role map (mislabel + swap)", {
  veg  <- data.frame(Plot_size = 1, Survey_method_short = 1, LAI = 1)
  vd   <- data.frame(Species_name = 1, Presence = 1, Cover = 1)
  sheets <- setNames(list(data.frame(a = 1), veg),
                     c("Metadata", "Vegetation data"))
  # No map: stays classified by name.
  r0 <- mebr:::classify_sheets(sheets)
  expect_identical(r0$veg_data, "Vegetation data")
  expect_null(r0$veg_meta)
  expect_null(r0$reclassified)
  # Confirmed mislabel: "Vegetation data" -> Vegetation metadata.
  r1 <- mebr:::classify_sheets(sheets,
    reclassify = c("Vegetation data" = "VEGETATION_METADATA"))
  expect_identical(r1$veg_meta, "Vegetation data")
  expect_null(r1$veg_data)
  expect_identical(r1$reclassified$to, "VEGETATION_METADATA")
  # Confirmed swap: both sheets present, each moved to the other's slot.
  sw <- setNames(list(data.frame(a = 1), veg, vd),
                 c("Metadata", "Vegetation data", "Vegetation metadata"))
  r2 <- mebr:::classify_sheets(sw, reclassify = c(
    "Vegetation data" = "VEGETATION_METADATA",
    "Vegetation metadata" = "VEGETATION_DATA"))
  expect_identical(r2$veg_meta, "Vegetation data")
  expect_identical(r2$veg_data, "Vegetation metadata")
  expect_equal(nrow(r2$reclassified), 2L)
})

test_that("detect_sheet_role_mismatches classifies mislabel / swap / duplicate / uncertain", {
  skip_if_not_installed("readxl")
  sp <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(sp), "schema not installed")
  cdef <- readxl::read_excel(sp, sheet = "Columns_definition", col_types = "text")
  cdef <- cdef[!is.na(cdef$Sheet) & !is.na(cdef$Column), ]
  mk <- function(cols)
    as.data.frame(setNames(lapply(cols, function(x) "1"), cols), check.names = FALSE)
  meta  <- c("Country_code", "Elevation", "Habitat_type", "Experiment_name")   # METADATA sigs
  vmeta <- c("Plot_size", "Survey_method_short", "Cover_E3_tree_layer",
             "Height_E3_tree_layer", "Observation_date_year")                  # VEG-META sigs
  vdata <- c("Presence", "Biomass", "Cover", "Cover_scale", "Density")         # VEG-DATA sigs

  # Mislabel: veg-metadata content in a "Vegetation data" sheet, no veg-metadata sheet.
  d1 <- mebr:::detect_sheet_role_mismatches(
    list(Metadata = mk(meta), "Vegetation data" = mk(vmeta)), cdef)
  expect_length(d1, 1L)
  expect_identical(d1[[1]]$case, "mislabel")
  expect_identical(d1[[1]]$detected, "VEGETATION_METADATA")

  # Swap: each veg sheet holds the other's columns.
  d2 <- mebr:::detect_sheet_role_mismatches(
    list(Metadata = mk(meta), "Vegetation data" = mk(vmeta),
         "Vegetation metadata" = mk(vdata)), cdef)
  expect_length(d2, 2L)
  expect_true(all(vapply(d2, function(d) d$case, character(1)) == "swap"))

  # Duplicate of an OPTIONAL role: Metadata content in a "Vegetation metadata"
  # sheet, real Metadata present -> Major (non-blocking).
  d3 <- mebr:::detect_sheet_role_mismatches(
    list(Metadata = mk(meta), "Vegetation metadata" = mk(meta)), cdef)
  expect_identical(d3[[1]]$case, "duplicate")
  expect_identical(d3[[1]]$severity, "MAJOR")

  # Duplicate that loses a REQUIRED role: a People sheet holding Metadata, real
  # Metadata present, no real People -> Critical.
  d4 <- mebr:::detect_sheet_role_mismatches(
    list(Metadata = mk(meta), People = mk(meta)), cdef)
  expect_identical(d4[[1]]$case, "duplicate")
  expect_identical(d4[[1]]$severity, "CRITICAL")

  # A correctly-named set: nothing flagged.
  d5 <- mebr:::detect_sheet_role_mismatches(
    list(Metadata = mk(meta), "Vegetation metadata" = mk(vmeta),
         "Vegetation data" = mk(vdata)), cdef)
  expect_length(d5, 0L)
})

test_that("projected decimal restore is off unless confirmed, and gated by declared EPSG", {
  skip_if_not_installed("sf")
  skip_if_not_installed("rnaturalearth")
  meta <- data.frame(Latitude = 528252149, Longitude = 78842731,
                     EPSG = 25832L, Country_code = "DE", stringsAsFactors = FALSE)
  nd <- list(D = list(Metadata = meta))
  # The batch driver honours the declared EPSG and lands the site in Germany.
  out <- suppressMessages(mebr:::repair_projected_coordinate_decimals_batch(nd))$D$Metadata
  expect_identical(as.integer(out$EPSG[1]), 25832L)          # native EPSG kept
  # Recovered to metres in the declared CRS (northing in the German UTM band).
  expect_true(as.numeric(out$Latitude[1]) > 5.0e6 &&
              as.numeric(out$Latitude[1]) < 6.2e6)
  # "Review as submitted" leaves the coordinates untouched (a flag, not a fix).
  old <- options(mebr.geo_review_as_submitted = TRUE)
  on.exit(options(old), add = TRUE)
  same <- suppressMessages(mebr:::repair_projected_coordinate_decimals_batch(nd))$D$Metadata
  expect_equal(as.numeric(same$Latitude[1]), 528252149)
  options(old)
})

test_that("ts_conflict_step records its blanked cells to the transformations sheet", {
  # TS_CONFLICT_SENTINEL_DROPPED tells the submitter to confirm the blanked
  # values in the transformations sheet, so a record must actually be written.
  id <- "TCS_TEST"
  mebr:::flush_transformations(id)
  on.exit(mebr:::flush_transformations(id), add = TRUE)

  res <- list(
    n_sentinel_resolved = 2L,
    sentinel_manifest = data.table::data.table(
      rdi = c("R1", "R1"),
      stamp = c("2020|1|1|00:00:00", "2020|1|2|00:00:00"),
      value_col = c("T1", "T1"), old_value = c(-9999, -9999)),
    n_na_collapsed = 1L,
    na_manifest = data.table::data.table(
      rdi = "R2", stamp = "2020|1|3|00:00:00", value_col = "T1"))
  mebr:::.tcs_record_transformations(id, res)

  tr <- mebr:::get_transformations(id)
  tcs <- tr[tr$stage == "ts_conflict_step", , drop = FALSE]
  expect_identical(nrow(tcs), 2L)                       # sentinel + na-collapse
  expect_true(all(tcs$kind == "coerce_value"))
  expect_true(all(tcs$sheet == "TIMESERIES"))

  sent <- tcs[grepl("failure marker", tcs$canonical), , drop = FALSE]
  expect_identical(nrow(sent), 1L)
  expect_identical(as.integer(sent$n_affected), 2L)     # matches n_sentinel_resolved
  expect_match(sent$original, "-9999", fixed = TRUE)
  expect_match(sent$sample, "R1 @ 2020|1|1", fixed = TRUE)

  # No resolutions -> no records (fail-closed error path carries empty manifests).
  mebr:::flush_transformations(id)
  mebr:::.tcs_record_transformations(id, list(
    n_sentinel_resolved = 0L, sentinel_manifest = data.table::data.table(),
    n_na_collapsed = 0L, na_manifest = data.table::data.table()))
  expect_identical(nrow(mebr:::get_transformations(id)), 0L)
})

test_that("factor-encoded key ordering reproduces order() (pivot_timeseries sort)", {
  # pivot_timeseries sorts the long timeseries by (RAW_DATA_IDENTIFIER, YEAR,
  # MONTH, DAY, TIME). order() on the character keys uses the session's locale
  # collation (slow); the fast path orders factor CODES instead, whose levels
  # are locale-sorted, so the permutation must be identical to the plain
  # order() in whatever locale the tests run under. A regression to C-locale
  # radix (setorderv / method = "radix") would reorder mixed-case identifiers
  # and break byte-identical output, so guard the equivalence directly.
  rdi  <- c("Zeta", "alpha", "Zeta", "alpha", "XY_2", "xy_1", "01-234_TEMP")
  year <- c(2020L, 2019L, 2019L, 2020L, 2021L, 2021L, 2018L)
  ref  <- order(rdi, year)
  fast <- order(factor(rdi), year)
  expect_identical(fast, ref)

  # Same principle across the full key tuple used by pivot_timeseries.
  d <- data.frame(
    RAW_DATA_IDENTIFIER = c("B", "a", "B", "a"),
    YEAR = 2020L, MONTH = 1L, DAY = c(2L, 1L, 1L, 2L),
    TIME = c("00:00:00", "23:00:00", "00:00:00", "00:00:00"),
    stringsAsFactors = FALSE)
  sc <- c("RAW_DATA_IDENTIFIER", "YEAR", "MONTH", "DAY", "TIME")
  keys <- lapply(d[sc], function(col) if (is.character(col)) factor(col) else col)
  expect_identical(do.call(order, keys), do.call(order, d[sc]))
})

test_that("apply_crs_wgs84_batch sets EPSG=4326 (coords unchanged) and routes GEO_CRS_ADJUSTED", {
  old <- getOption("mebr.geo_apply_crs4326")
  on.exit(options(mebr.geo_apply_crs4326 = old), add = TRUE)
  mebr:::flush_transformations("CRS_TEST")
  dat <- list(CRS_TEST = list(Metadata = data.frame(
    Latitude = 45.1, Longitude = 7.1, EPSG = 3857L, Country_code = "IT",
    stringsAsFactors = FALSE)))
  options(mebr.geo_apply_crs4326 = TRUE)
  out <- suppressWarnings(suppressMessages(mebr:::apply_crs_wgs84_batch(dat)))
  expect_equal(as.integer(out$CRS_TEST$Metadata$EPSG[1]), 4326L)   # label corrected
  expect_equal(out$CRS_TEST$Metadata$Latitude[1], 45.1)            # coords untouched

  empty <- list(MISSING = character(0), ERRORS = list())
  report <- mebr:::.route_geo_adjustments(
    list(METADATA = list(Critical = empty, Major = empty, Minor = empty)), "CRS_TEST")
  expect_true("GEO_CRS_ADJUSTED" %in% names(report$METADATA$Adjusted$ERRORS))
  expect_false(bexis_eval(report))   # never blocks
})

test_that("export_bexis_batch skips encryption for a non-PASS dataset (FAIL fast-track)", {
  d <- tempfile("exp_"); dir.create(d)
  assembled <- list(FailDS = list(dummy = data.frame(a = 1)))   # non-NULL assembly
  res <- suppressWarnings(suppressMessages(
    mebr:::export_bexis_batch(assembled, output_dir = d,
                              verdicts = c(FailDS = "FAIL"))))
  expect_false(isTRUE(res$FailDS$success))          # not exported
  expect_match(res$FailDS$error, "FAIL")            # skipped for the right reason
  expect_true(is.na(res$FailDS$zip_path))           # no encrypted archive written
  expect_equal(length(list.files(d, "[.]zip$", recursive = TRUE)), 0L)
})

test_that("export_bexis_batch skips encryption for a review-only run (even a PASS)", {
  old <- getOption("mebr.geo_review_as_submitted")
  on.exit(options(mebr.geo_review_as_submitted = old), add = TRUE)
  d <- tempfile("exprev_"); dir.create(d)
  assembled <- list(P = list(dummy = data.frame(a = 1)))
  options(mebr.geo_review_as_submitted = TRUE)
  res <- suppressWarnings(suppressMessages(
    mebr:::export_bexis_batch(assembled, output_dir = d, verdicts = c(P = "PASS"))))
  expect_false(isTRUE(res$P$success))               # PASS but review-only -> no archive
  expect_match(res$P$error, "review-only")
  expect_equal(length(list.files(d, "[.]zip$", recursive = TRUE)), 0L)
})
