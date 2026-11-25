# Country outlines that break on the sphere. Natural Earth's Russia, Antarctica
# and Fiji are valid, but their 5 km and 25 km margins are drawn in EPSG:6933
# and grow past that projection's edge, so turned back into degrees they would
# cross themselves; Egypt's own outline is invalid. The margin is cut at the
# projection's edge (.geo_clip_to_6933) and Egypt's outline is repaired
# (.geo_outline_on_sphere). Otherwise, the containment test would stop with an
# error and the checks that need the outline could not be run
# (test-geo-partial.R).

skip_if_not_installed("sf")
skip_if_not_installed("rnaturalearth")

# One site, checked the way validate_geo checks a Metadata sheet.
.geo_one <- function(lat, lon, cc) {
  fd <- list(Metadata = data.frame(Latitude = lat, Longitude = lon,
                                   Country_code = cc, EPSG = 4326L,
                                   stringsAsFactors = FALSE))
  suppressMessages(mebr:::validate_geo(fd))
}

.valid_on_sphere <- function(g) {
  prev <- sf::sf_use_s2()
  suppressMessages(sf::sf_use_s2(TRUE))
  on.exit(suppressMessages(sf::sf_use_s2(prev)))
  isTRUE(all(sf::st_is_valid(g)))
}

test_that("sites in Russia, Antarctica, Fiji and Egypt are checked against their country", {
  clear_geo_cache()
  withr::defer(clear_geo_cache())
  places <- list(
    list("Moscow",           55.75,   37.62,   "RU"),
    list("McMurdo",         -77.85,  166.67,   "AQ"),
    list("Suva",            -18.14,  178.44,   "FJ"),
    # Taveuni lies across the antimeridian; this site is on land just east of it.
    list("Taveuni",         -16.86, -179.967,  "FJ"),
    list("Cairo",            30.04,   31.24,   "EG"))
  for (p in places) {
    g <- .geo_one(p[[2]], p[[3]], p[[4]])
    expect_null(g$error, info = p[[1]])
    expect_identical(g$country_match$status, "pass", info = p[[1]])
    expect_identical(g$latlon_swap$status, "pass", info = p[[1]])
  }
})

test_that("a site written at longitude 180 is inside the country it sits in", {
  clear_geo_cache()
  withr::defer(clear_geo_cache())
  # The margin is cut at the projection's edge, which turned back into degrees
  # comes out at 179.99999999999997, not 180. .geo_snap_antimeridian() puts it
  # back on the line, which prevents land written at exactly 180 (or -180) from
  # falling outside the margin.
  places <- list(
    list("Chukotka at 180",    67.5,   180,  "RU"),
    list("Chukotka at -180",   67.5,  -180,  "RU"),
    list("Chukotka at 180, 2", 65.2,   180,  "RU"),
    list("Taveuni at 180",    -16.86,  180,  "FJ"))
  for (p in places)
    expect_identical(.geo_one(p[[2]], p[[3]], p[[4]])$country_match$status,
                     "pass", info = p[[1]])
  # The cut edge sits on the line exactly, on both sides.
  xy <- sf::st_coordinates(mebr:::get_country_sf_buffered("RU", 5000))
  near <- abs(abs(xy[, "X"]) - 180) < 1e-6
  expect_true(any(near))
  expect_true(all(abs(xy[near, "X"]) == 180))
})

test_that("a site outside a repaired country is still found", {
  clear_geo_cache()
  withr::defer(clear_geo_cache())
  # Nome, Alaska, declared Russia: across the Bering Strait, outside the margin.
  g <- .geo_one(64.50, -165.40, "RU")
  expect_identical(g$country_match$status, "flag")
  expect_identical(g$country_match$outside_rows, 1L)
  # Hobart, declared Antarctica.
  expect_identical(.geo_one(-42.88, 147.33, "AQ")$country_match$status, "flag")
})

test_that("the buffered outlines of Russia, Antarctica and Fiji are valid on the sphere", {
  clear_geo_cache()
  withr::defer(clear_geo_cache())
  # The United States and Tuvalu are cut at 25 km too.
  for (cc in c("RU", "AQ", "FJ", "US", "TV")) for (d in c(5000, 25000))
    expect_true(.valid_on_sphere(mebr:::get_country_sf_buffered(cc, d)),
                info = sprintf("%s %d m", cc, d))
  expect_true(.valid_on_sphere(mebr:::get_country_sf("EG")))
})

test_that("an outline inside the projection's edge is built exactly as before", {
  clear_geo_cache()
  withr::defer(clear_geo_cache())
  for (d in c(5000, 25000)) {
    old <- sf::st_transform(sf::st_buffer(
      sf::st_transform(mebr:::get_country_sf("BE"), 6933), dist = d), 4326)
    new <- mebr:::get_country_sf_buffered("BE", d)
    expect_identical(sf::st_geometry(new), sf::st_geometry(old), info = d)
  }
  # And a Belgian site gives the answers it always did.
  expect_identical(.geo_one(51.22, 4.40, "BE")$country_match$status, "pass")
  expect_identical(.geo_one(52.37, 4.90, "BE")$country_match$status, "flag")
})

test_that("a Russian longitude written one turn off is wrapped back", {
  clear_geo_cache()
  withr::defer(clear_geo_cache())
  # Provideniya, Chukotka (64.42, -173.23) written as 186.77. The wrap checks
  # the result against the 25 km outline; if that check stopped with an error,
  # the longitude would be left as written.
  nd <- list(Outlines_wrap = list(Metadata = data.frame(
    Latitude = 64.42, Longitude = 186.77, Country_code = "RU",
    stringsAsFactors = FALSE)))
  out <- suppressMessages(mebr:::normalise_longitude_batch(nd))
  expect_equal(out$Outlines_wrap$Metadata$Longitude, -173.23, tolerance = 1e-9)
})
