# A country outline that cannot be used stops only the checks that need it.
# Otherwise, validate_geo would stop as a whole, validate_geo_batch would keep
# only the error, and a (0, 0) placeholder in a file declaring Russia would pass
# with no finding at all.

skip_if_not_installed("sf")
skip_if_not_installed("rnaturalearth")

.outline_error <- "Loop 0 edge 43 crosses loop 127 edge 290"

# The mocked get_country_sf() and get_country_sf_buffered() stop with an error,
# as the containment test does against an outline that the sphere engine rejects
# (e.g., a buffered outline that crosses itself). With unbuffered = FALSE, only
# get_country_sf_buffered() stops.
.local_broken_outlines <- function(env = parent.frame(), unbuffered = TRUE) {
  if (unbuffered)
    testthat::local_mocked_bindings(get_country_sf = function(...) stop(.outline_error),
                                    .package = "mebr", .env = env)
  testthat::local_mocked_bindings(get_country_sf_buffered = function(...) stop(.outline_error),
                                  .package = "mebr", .env = env)
}

.geo_site <- function(lat, lon, cc) {
  fd <- list(Metadata = data.frame(Latitude = lat, Longitude = lon,
                                   Country_code = cc, EPSG = 4326L,
                                   stringsAsFactors = FALSE))
  suppressMessages(mebr:::validate_geo(fd))
}

test_that("a broken outline stops the outline checks alone; a (0, 0) placeholder still blocks", {
  .local_broken_outlines()
  g <- .geo_site(0, 0, "RU")
  expect_null(g$error)
  expect_identical(g$latlon_swap$status, "error")
  expect_identical(g$country_match$status, "error")
  expect_identical(g$country_match$message, .outline_error)
  expect_identical(g$range$status, "flag")
  expect_identical(g$crs_plausibility$status, "pass")
  # The status says what could not be run.
  expect_identical(mebr:::.geo_check_status(list(X = g), "X"), "partial")
  expect_identical(mebr:::.geo_checks_not_run(g), c("latlon_swap", "country_match"))
  # And the placeholder is a Critical, as it is with working outlines.
  rep <- mebr:::.route_geo_flags(list(), g)
  expect_true("GEO_RANGE_VIOLATION" %in% names(rep$METADATA$Critical$ERRORS))
  expect_false("GEO_COUNTRY_MISMATCH" %in% names(rep$METADATA$Major$ERRORS))
})

test_that("only the check whose outline broke is reported as not run", {
  # Only the buffered outline breaks: the country's own outline works, the 5 km
  # one does not.
  .local_broken_outlines(unbuffered = FALSE)
  g <- .geo_site(55.75, 37.62, "RU")
  expect_identical(g$latlon_swap$status, "pass")
  expect_identical(g$country_match$status, "error")
  expect_identical(mebr:::.geo_checks_not_run(g), "country_match")
  # A whole result that stopped, as validate_geo_batch keeps it, ran nothing.
  expect_identical(mebr:::.geo_checks_not_run(list(error = "x")),
                   c("range", "crs_plausibility", "latlon_swap", "country_match",
                     "spatial_outliers"))
  expect_identical(mebr:::.geo_checks_not_run(list()), character(0))
  # Every check ran: nothing to report.
  ok <- list(range = list(status = "pass"), latlon_swap = list(status = "pass"),
             country_match = list(status = "flag"))
  expect_identical(mebr:::.geo_checks_not_run(ok), character(0))
  expect_identical(mebr:::.geo_check_status(list(X = ok), "X"), "ran")
})

test_that("the review workbook says which location checks could not be run", {
  .local_broken_outlines()
  df <- mebr:::.build_geo_checks_df(.geo_site(0, 0, "RU"))
  st <- setNames(df$Status, df$Check)
  expect_identical(unname(st[c("Latitude / longitude orientation", "Country match")]),
                   c("Could not be run", "Could not be run"))
  # The Locations tab's names and order.
  expect_identical(df$Check, c("Coordinate range", "Declared coordinate system (EPSG)",
                               "Latitude / longitude orientation", "Country match",
                               "Spatial consistency"))
  expect_identical(unname(st["Coordinate range"]), "Flagged")
  expect_false(any(grepl("No swap pattern|All sites fall inside", df$Note)))
  # A whole result that stopped: none of the five reads as passed.
  df0 <- mebr:::.build_geo_checks_df(list(error = .outline_error))
  expect_true(all(df0$Status == "Could not be run"))
  expect_false(any(grepl("within valid|consistent|No swap|All sites|No sites", df0$Note)))
})

# ExamplePass (one Belgian site) with its site moved and its country changed.
.example_site <- function(lat, lon, cc, env = parent.frame()) {
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  dir <- withr::local_tempdir(.local_envir = env)
  wb <- openxlsx::loadWorkbook(fx)
  hdr <- names(openxlsx::read.xlsx(wb, "Metadata", rows = 1:2))
  for (col in c("Latitude", "Longitude", "Country_code"))
    openxlsx::writeData(wb, "Metadata", list(Latitude = lat, Longitude = lon,
                                             Country_code = cc)[[col]],
                        startCol = which(hdr == col), startRow = 2L, colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  dir
}

test_that("a Russian (0, 0) placeholder fails the check while the outlines are broken (end to end)", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  .local_broken_outlines()
  dir <- .example_site(0, 0, "RU")
  out <- withr::local_tempdir()
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  id <- names(st$verdicts)[1]
  expect_identical(unname(st$verdicts[id]), "FAIL")
  f <- list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  fl <- utils::read.csv(f[[1]], stringsAsFactors = FALSE)
  hit <- fl[fl$flag_code == "GEO_RANGE_VIOLATION", , drop = FALSE]
  expect_true(nrow(hit) >= 1L)
  expect_true(all(toupper(hit$severity) == "CRITICAL"))
  expect_identical(mebr:::.geo_check_status(st$geo_results, id), "partial")
  expect_identical(mebr:::.geo_checks_not_run(st$geo_results[[id]]),
                   c("latlon_swap", "country_match"))
})

test_that("the PDF names the location checks that could not be run (end to end)", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  # Only the 5 km outline breaks, so only the country match cannot be run.
  .local_broken_outlines(unbuffered = FALSE)
  dir <- withr::local_tempdir()
  file.copy(test_path("fixtures", "ExamplePass.xlsx"), file.path(dir, "ExamplePass.xlsx"))
  out <- withr::local_tempdir()
  utils::capture.output(suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, reference_year = 2026L, review_only = TRUE)))))
  tex_path <- list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE)
  expect_length(tex_path, 1L)
  tex <- gsub("\\s+", " ", paste(readLines(tex_path[[1]], warn = FALSE), collapse = " "))
  expect_match(tex, paste("Some of the location checks (country match) could not be",
                          "run on this dataset, so its coordinates have not been fully",
                          "checked."), fixed = TRUE)
  # The file has one site, so the outlier check is skipped and the section says
  # "Not checked" with the sentence below. That is a note, so the section is not
  # the empty one that adds "The other location checks found nothing."
  expect_match(tex, paste("Not checked. Your sites are at fewer than 5 distinct places, too few",
                          "to tell whether one of them lies far from the rest."), fixed = TRUE)
  expect_false(grepl("passed all location checks", tex, fixed = TRUE))
})
