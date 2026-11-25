# The location outlier check works on distinct places, with a floor on its limit
# and a skip below 5 places.
# A place is one coordinate pair (rounded to 6 decimals). The centre and the
# spread come from the places, the limit is max(Q3 + 3 x IQR of the places'
# distances, 10 km), and the distance of every row is still reported. The 10 km
# floor keeps a tight cluster from making a few kilometres look like a location
# error. Below 5 places there is no spread to speak of: with four, the rule can
# never flag anything.

# One degree of latitude is 111.195 km on the sphere sf uses, so a place `x` km
# north of (50, 14) is at latitude 50 + x / 111.195, longitude 14.
.op_km <- function(x) x / 111.195

# Places x km north of the origin, `rows` rows each (recycled), one Site_id each.
.op_places <- function(km, rows = 1L, site = TRUE) {
  rows <- rep_len(rows, length(km))
  d <- data.frame(Site_id = rep(paste0("S", seq_along(km)), times = rows),
                  Latitude = 50 + .op_km(rep(km, times = rows)),
                  Longitude = 14, stringsAsFactors = FALSE)
  if (!site) d$Site_id <- NULL
  d
}

.op_check <- function(d, ...) mebr:::check_spatial_outliers(d, "Latitude", "Longitude", ...)

# validate_geo() on a Metadata sheet, with no outline needed (the same mock as the
# other tests of the location checks).
.op_geo <- function(d) {
  testthat::local_mocked_bindings(
    get_country_sf = function(...) stop("no outline needed here"),
    get_country_sf_buffered = function(...) stop("no outline needed here"),
    .package = "mebr", .env = parent.frame())
  d$EPSG <- 4326L
  suppressMessages(mebr:::validate_geo(list(Metadata = d), identifier = "DS"))
}

# Six places within 2 km of each other and one 3,000 km north (latitude 77).
.op_cluster_km <- c(0, 0.4, 0.8, -0.4, -0.8, 1.2)
.op_far_lat    <- 77

test_that("12 rows at site A and 4 rows at site B, 2 km away, flag nothing", {
  # Two places: nothing to compare against, the check is skipped.
  ab <- .op_places(c(0, 2), c(12L, 4L))
  r <- .op_check(ab)
  expect_identical(r$status, "skip")
  expect_identical(r$n_places, 2L)
  expect_length(r$issues, 0L)
  # With three more places in the same neighbourhood the check runs, and B is
  # not an outlier: the limit is the 10 km floor.
  d <- .op_places(c(0, 2, 0.5, -1, 3), c(12L, 4L, 1L, 1L, 1L))
  r <- .op_check(d)
  expect_identical(r$status, "pass")
  expect_identical(r$n_places, 5L)
  expect_identical(r$threshold_km, 10)
  expect_true(r$floor_applied)
  expect_length(r$issues, 0L)
})

test_that("most rows at one place no longer make the limit 0 km (the textbook case)", {
  # 72 rows at one place and 8 other places 0.4 to 3.5 km away. Counted by rows,
  # the centre would be the busy place and the limit 0 km, so every other place
  # would be flagged.
  km <- c(0, 0.4, 0.8, 1.2, 1.6, 2.1, 2.5, 3.1, 3.5)
  rows <- c(72L, rep(1L, 8L))
  row_dist <- abs(rep(km, times = rows) - median(rep(km, times = rows)))
  q <- quantile(row_dist, c(0.25, 0.75), names = FALSE)
  expect_equal(q[2] + 3 * (q[2] - q[1]), 0)          # what the rule on rows came to
  expect_true(any(row_dist > 0))                      # ... and it flagged the other 8
  r <- .op_check(.op_places(km, rows))
  expect_identical(r$status, "pass")
  expect_identical(r$n_places, 9L)
  expect_identical(r$threshold_km, 10)
})

test_that("a site 3,000 km away from 6 clustered places is flagged, row by row", {
  d <- rbind(.op_places(.op_cluster_km),
             data.frame(Site_id = "FAR", Latitude = .op_far_lat, Longitude = 14))
  r <- .op_check(d)
  expect_identical(r$status, "flag")
  oi <- r$issues$outliers
  expect_identical(oi$rows, 7L)
  expect_identical(oi$n_flagged, 1L)
  expect_equal(oi$distances_km, 3002, tolerance = 0.001)
  expect_identical(oi$n_sites, 1L)
  expect_identical(oi$n_places_flagged, 1L)
  expect_identical(r$n_places, 7L)
  # The cluster is tight, so the 10 km floor set the limit.
  expect_identical(r$threshold_km, 10)
  expect_true(r$floor_applied)
  # Three sensors at the far site: every row there is flagged, each with the
  # distance of the place.
  d3 <- rbind(.op_places(.op_cluster_km),
              data.frame(Site_id = "FAR", Latitude = rep(.op_far_lat, 3), Longitude = 14))
  oi3 <- .op_check(d3)$issues$outliers
  expect_identical(oi3$rows, 7:9)
  expect_identical(oi3$n_flagged, 3L)
  expect_identical(oi3$n_places_flagged, 1L)
  expect_identical(oi3$n_sites, 1L)
  expect_identical(length(unique(oi3$distances_km)), 1L)
  expect_match(oi3$message, "^3 point[(]s[)] farther than 10[.]0 km from the spatial median[.]$")
})

test_that("the number of rows at a place changes neither the centre nor the limit", {
  few  <- rbind(.op_places(.op_cluster_km),
                data.frame(Site_id = "FAR", Latitude = .op_far_lat, Longitude = 14))
  # The same places, seven sensors at each of the near ones and two at the far one.
  many <- rbind(.op_places(.op_cluster_km, rows = 7L),
                data.frame(Site_id = "FAR", Latitude = rep(.op_far_lat, 2), Longitude = 14))
  a <- .op_check(few); b <- .op_check(many)
  expect_identical(b$n_places, a$n_places)
  expect_identical(b$threshold_km, a$threshold_km)
  expect_identical(b$floor_applied, a$floor_applied)
  expect_identical(b$issues$outliers$rows, 43:44)
  expect_identical(b$issues$outliers$distances_km, rep(a$issues$outliers$distances_km, 2L))
  # With a spread large enough for the rule (not the floor) to set the limit, too.
  sp <- (seq_len(20) - 10.5) * 5
  s1 <- .op_check(.op_places(sp))
  s2 <- .op_check(.op_places(sp, rows = c(1L, 9L, 3L)))
  expect_identical(s1$threshold_km, s2$threshold_km)
  expect_identical(s1$status, s2$status)
})

test_that("fewer than 5 distinct places is skipped, exactly 4 as well", {
  for (n in 1:4) {
    d <- .op_places(seq_len(n) * 3, rows = 25L)          # many rows, n places
    r <- .op_check(d)
    expect_identical(r$status, "skip", info = n)
    expect_identical(r$n_places, n, info = n)
    expect_identical(r$message, "Too few points for outlier detection.", info = n)
    expect_length(r$issues, 0L)
    expect_null(r$threshold_km)
  }
  # Four places, one of them 3,000 km away: with four distances the rule could not
  # flag it anyway, so the check does not run and says nothing.
  four <- rbind(.op_places(c(0, 0.4, 0.8)),
                data.frame(Site_id = "FAR", Latitude = .op_far_lat, Longitude = 14))
  expect_identical(.op_check(four)$status, "skip")
  # Five places: it runs, and flags the far one.
  five <- rbind(.op_places(c(0, 0.4, 0.8, -0.4)),
                data.frame(Site_id = "FAR", Latitude = .op_far_lat, Longitude = 14))
  r5 <- .op_check(five)
  expect_identical(r5$status, "flag")
  expect_identical(r5$issues$outliers$rows, 5L)
})

test_that("a place is one coordinate pair, and rows without coordinates are not places", {
  # Five rows, but two of them differ only in the eighth decimal: four places.
  d <- .op_places(c(0, 1, 2, 3, 4))
  d$Latitude[5] <- d$Latitude[4] + 1e-8
  expect_identical(.op_check(d)$n_places, 4L)
  expect_identical(.op_check(d)$status, "skip")
  # A place at latitude 0 written -0 or a hair below 0 is one place.
  z <- data.frame(Latitude = c(0, -0, -1e-9, 0.5, 1, 1.5, 2), Longitude = 14)
  expect_identical(.op_check(z)$n_places, 5L)
  # A row with no latitude or no longitude is not counted: 5 rows, 4 with coordinates.
  na <- .op_places(c(0, 1, 2, 3, 4))
  na$Latitude[2] <- NA
  expect_identical(.op_check(na)$n_places, 4L)
  expect_identical(.op_check(na)$status, "skip")
  # Fewer than 5 rows cannot be 5 places.
  expect_identical(.op_check(.op_places(c(0, 1, 2, 3)))$status, "skip")
})

test_that("floor_applied says whether the 10 km floor set the limit", {
  # TRUE: a tight cluster, the rule's own limit is a few km. On a pass ...
  tight <- .op_check(.op_places(c(0, 0.4, 0.8, -0.4, -0.8, 1.2)))
  expect_identical(tight$status, "pass")
  expect_identical(tight$threshold_km, 10)
  expect_true(tight$floor_applied)
  # ... and on a flag, where the field is on the result and on the finding.
  flagged <- .op_check(rbind(.op_places(.op_cluster_km),
                             data.frame(Site_id = "FAR", Latitude = .op_far_lat, Longitude = 14)))
  expect_identical(flagged$status, "flag")
  expect_true(flagged$floor_applied)
  expect_true(flagged$issues$outliers$floor_applied)
  expect_identical(flagged$issues$outliers$threshold_km, flagged$threshold_km)

  # FALSE: 20 places 5 km apart, the rule's limit (about 112 km) is above the floor.
  sp <- (seq_len(20) - 10.5) * 5
  wide <- .op_check(.op_places(sp))
  expect_identical(wide$status, "pass")
  expect_false(wide$floor_applied)
  expect_gt(wide$threshold_km, 10)
  # The limit is the rule's: Q3 + 3 x IQR of the places' distances from the median centre.
  p <- .op_places(sp)
  pts <- sf::st_as_sf(data.frame(lon = p$Longitude, lat = p$Latitude), coords = c("lon", "lat"), crs = 4326)
  ctr <- sf::st_sfc(sf::st_point(c(median(p$Longitude), median(p$Latitude))), crs = 4326)
  dk <- as.numeric(sf::st_distance(pts, ctr)) / 1000
  q <- quantile(dk, c(0.25, 0.75), names = FALSE)
  expect_equal(wide$threshold_km, round(q[2] + 3 * (q[2] - q[1]), 1))
  # ... on a flag too.
  wide_far <- .op_check(rbind(p, data.frame(Site_id = "FAR", Latitude = .op_far_lat, Longitude = 14)))
  expect_identical(wide_far$status, "flag")
  expect_false(wide_far$floor_applied)
  expect_false(wide_far$issues$outliers$floor_applied)
  expect_gt(wide_far$threshold_km, 10)

  # The floor is a parameter: with none, the rule's own limit stands and nothing sets it.
  nofloor <- .op_check(rbind(.op_places(.op_cluster_km),
                             data.frame(Site_id = "FAR", Latitude = .op_far_lat, Longitude = 14)),
                       min_km = 0)
  expect_false(nofloor$floor_applied)
  expect_lt(nofloor$threshold_km, 10)
  expect_identical(nofloor$status, "flag")
})

test_that("a dataset with many sensors at few places is judged by its places", {
  # Six places 0 to 2 km apart with 20 sensors each, and one place 3,000 km away
  # with 20 sensors: 140 rows, 7 places. Every one of the far place's rows is
  # flagged, one site.
  d <- rbind(.op_places(.op_cluster_km, rows = 20L),
             data.frame(Site_id = "FAR", Latitude = rep(.op_far_lat, 20), Longitude = 14))
  r <- .op_check(d)
  expect_identical(nrow(d), 140L)
  expect_identical(r$n_places, 7L)
  expect_identical(r$status, "flag")
  oi <- r$issues$outliers
  expect_identical(oi$rows, 121:140)
  expect_identical(oi$n_flagged, 20L)
  expect_identical(oi$n_places_flagged, 1L)
  expect_identical(oi$n_sites, 1L)
  expect_true(all(abs(oi$distances_km - 3002) < 1))
  expect_true(r$floor_applied)
  # Five places with 30 sensors each, all within 4 km: nothing stands out.
  e <- .op_check(.op_places(c(0, 1, 2, 3, 4), rows = 30L))
  expect_identical(e$status, "pass")
  expect_identical(e$n_places, 5L)
  # Three places with 40 sensors each: not enough places to judge.
  expect_identical(.op_check(.op_places(c(0, 1, 2), rows = 40L))$status, "skip")
})

test_that("the readers of the result keep working: per-row records, notes, routing", {
  d <- rbind(.op_places(.op_cluster_km, rows = 20L),
             data.frame(Site_id = "FAR", Latitude = rep(.op_far_lat, 20), Longitude = 14))
  g <- .op_geo(d)
  so <- g$spatial_outliers
  expect_identical(so$status, "flag")
  expect_true(so$floor_applied)
  expect_identical(so$issues$outliers$n_flagged, 20L)

  # Per-row records: one MINOR record on each of the 20 rows, and the finding's own
  # sentence on a record of its own (one site).
  pr <- mebr:::.geo_to_per_row("DS", g)
  pr <- pr[pr$flag_code == "GEO_SPATIAL_OUTLIER", ]
  expect_identical(sort(pr$row[!is.na(pr$row)]), 121:140)
  expect_true(all(pr$severity == "MINOR"))
  expect_identical(sum(is.na(pr$row)), 1L)
  expect_match(pr$detail[is.na(pr$row)], mebr:::.geo_outlier_text(1L)$description, fixed = TRUE)

  # The finding in the report tree: Minor, on the 20 rows, the singular text.
  rep <- mebr:::.route_geo_flags(list(), g)
  e <- rep$METADATA$Minor$ERRORS$GEO_SPATIAL_OUTLIER$errors
  expect_identical(unique(e$description), mebr:::.geo_outlier_text(1L)$description)
  expect_identical(sort(unique(e$row)), 121:140)

  # The location section of the PDF: ten rows shown, the total, and the limit's
  # reason. The 10 km floor set it, so the sentence about the floor stands in for the rule's.
  notes <- paste(mebr:::geo_to_notes(g), collapse = "\n")
  expect_match(notes, "SPATIAL OUTLIERS", fixed = TRUE)
  expect_identical(lengths(regmatches(notes, gregexpr("  - Row ", notes, fixed = TRUE))), 10L)
  expect_match(notes, "... (20 outliers total)", fixed = TRUE)
  expect_match(notes, "Points beyond 10.0 km (the shortest distance we treat", fixed = TRUE)
  expect_false(grepl("based on Q3", notes, fixed = TRUE))

  # A limit the spread set keeps the rule's own sentence.
  sp <- .op_places((seq_len(20) - 10.5) * 5)
  gw <- .op_geo(rbind(sp, data.frame(Site_id = "FAR", Latitude = .op_far_lat, Longitude = 14)))
  expect_false(gw$spatial_outliers$floor_applied)
  nw <- paste(mebr:::geo_to_notes(gw), collapse = "\n")
  expect_match(nw, "(based on Q3 + 3*IQR of all", fixed = TRUE)
  expect_false(grepl("shortest distance we treat", nw, fixed = TRUE))
})

test_that("a skipped check is not a finding and not 'could not be run'", {
  d <- .op_places(c(0, 1, 2, 30), rows = 10L)                 # four places
  g <- .op_geo(d)
  expect_identical(g$spatial_outliers$status, "skip")
  expect_identical(mebr:::.geo_checks_not_run(g), character(0))
  pr <- mebr:::.geo_to_per_row("DS", g)
  expect_false("GEO_SPATIAL_OUTLIER" %in% pr$flag_code)
  rep <- mebr:::.route_geo_flags(list(), g)
  expect_false("GEO_SPATIAL_OUTLIER" %in% unlist(lapply(rep$METADATA, function(s) names(s$ERRORS))))
  # The PDF's location section says "Not checked" with its own sentence, not a
  # finding (test-not-checked.R).
  notes <- mebr:::geo_to_notes(g)
  expect_true(any(grepl("== SPATIAL OUTLIERS ==", notes, fixed = TRUE)))
  expect_false(any(grepl("km from spatial median", notes, fixed = TRUE)))
  expect_true(any(grepl("  Not checked. Your sites are at fewer than 5 distinct places", notes, fixed = TRUE)))
  # The review workbook's check table says "Not checked", as it does for any skip.
  tab <- mebr:::.build_geo_checks_df(g)
  expect_identical(tab$Status[tab$Check == "Spatial consistency"], "Not checked")
})

test_that("the swapped copy of the check reads the same way, and is the effective one when deferred", {
  # Latitude and Longitude are swapped in the file (a latitude of 105): the
  # swap is impossible as submitted (Case A), so the post-swap re-check stands in.
  # Real places: six within 2 km of (10 N, 105 E) and one 4,400 km north.
  real_lat <- c(10 + .op_km(.op_cluster_km), 50)
  real_lon <- rep(105, 7)
  d <- data.frame(Site_id = paste0("S", 1:7), Latitude = real_lon, Longitude = real_lat,
                  stringsAsFactors = FALSE)
  g <- .op_geo(d)
  expect_identical(g$latlon_swap$status, "flag")
  expect_true(mebr:::.geo_defer_to_post_swap(g))
  ps <- g$post_swap$spatial_outliers
  expect_identical(ps$status, "flag")
  expect_true(ps$floor_applied)
  expect_identical(ps$n_places, 7L)
  expect_identical(ps$issues$outliers$rows, 7L)
  expect_identical(mebr:::.geo_effective(g, "spatial_outliers"), ps)
  pr <- mebr:::.geo_to_per_row("DS", g)
  pr <- pr[pr$flag_code == "GEO_SPATIAL_OUTLIER" & !is.na(pr$row), ]
  expect_identical(pr$row, 7L)
})
