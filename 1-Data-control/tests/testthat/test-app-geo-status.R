# The Locations tab tells the truth about location checks that did not run. The
# worker passes the status the PDF uses, and the tab puts one note, in the PDF's
# words, where the checks that did not run would be. This prevents the tab from
# listing all five checks as "Clear" while the PDF says they did not run. The
# map and the coordinate table stay; the note is not a finding and blocks
# nothing.

.full_note <- paste("The location checks could not be run on your file, so your site",
                    "locations have not been checked. Please look over them on the map below.")

.shown_text <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", paste(as.character(x), collapse = " ")))

test_that("no location check that did not run is listed as clear", {
  skip_if_not_installed("shiny")
  # None ran: the note is all there is.
  s <- .app_geo_checks_summary(NULL, list(status = "error",
    not_run = c("range", "crs_plausibility", "latlon_swap", "country_match",
                "spatial_outliers")))
  txt <- .shown_text(s)
  expect_match(txt, .full_note, fixed = TRUE)
  expect_false(grepl("Clear", txt, fixed = TRUE))
  for (nm in c("Coordinate range", "Country match", "Spatial consistency"))
    expect_false(grepl(nm, txt, fixed = TRUE), info = nm)
  expect_match(paste(as.character(s), collapse = " "), "geo-check notrun")

  # Some ran: those are listed, one note stands in for the rest.
  s2 <- .app_geo_checks_summary(NULL, list(status = "partial",
    not_run = c("latlon_swap", "country_match")))
  txt2 <- .shown_text(s2)
  expect_match(txt2, paste("Some of the location checks (latitude / longitude orientation,",
                           "country match) could not be run on your file, so your site",
                           "locations have not been fully checked. Please look over them",
                           "on the map below."), fixed = TRUE)
  expect_identical(lengths(regmatches(txt2, gregexpr("Clear", txt2, fixed = TRUE))), 3L)
  expect_match(txt2, "Coordinate range Clear", fixed = TRUE)
  expect_false(grepl("Country match Clear", txt2, fixed = TRUE))
  expect_identical(lengths(regmatches(as.character(s2), gregexpr("notrun", as.character(s2)))), 1L)

  # In the note, only the first letter of each check's name is lowercased, so
  # the rest of the name keeps its capitals (e.g., "EPSG").
  txt_epsg <- .shown_text(.app_geo_checks_summary(NULL, list(status = "partial",
    not_run = c("range", "crs_plausibility"))))
  expect_match(txt_epsg, "(coordinate range, declared coordinate system (EPSG))",
               fixed = TRUE)

  # Every check ran: all five are listed as "Clear", and there is no note.
  for (gc in list(NULL, list(status = "ran", not_run = character(0)))) {
    txt3 <- .shown_text(.app_geo_checks_summary(NULL, gc))
    expect_identical(lengths(regmatches(txt3, gregexpr("Clear", txt3, fixed = TRUE))), 5L)
    expect_false(grepl("could not be run", txt3, fixed = TRUE))
  }
})

test_that("the Locations tab shows the note, the map and the coordinates when no check ran", {
  for (p in c("shiny", "bslib", "DT", "leaflet")) skip_if_not_installed(p)
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    rv$verdicts <- c(X = "PASS")
    rv$flags <- data.frame(flag_code = character(0), severity = character(0))
    rv$meta_preview <- data.frame(META_ID = 1L, SITE_ID = "A", LATITUDE = 55.75,
                                  LONGITUDE = 37.62, EPSG = 4326, COUNTRY_CODE = "RU",
                                  stringsAsFactors = FALSE)
    session$flushReact()
    got$ran <- paste(unlist(output$geo_panel), collapse = " ")
    rv$geo_check <- list(status = "error", not_run = c("range", "crs_plausibility",
      "latlon_swap", "country_match", "spatial_outliers"))
    session$flushReact()
    got$error <- paste(unlist(output$geo_panel), collapse = " ")
    session$close()
  })
  ran <- .shown_text(got$ran)
  expect_match(ran, "Country match Clear", fixed = TRUE)
  expect_false(grepl("could not be run", ran, fixed = TRUE))
  err <- .shown_text(got$error)
  expect_match(err, .full_note, fixed = TRUE)
  expect_false(grepl("Clear", err, fixed = TRUE))
  # Nothing is introduced as "the checks we ran".
  expect_false(grepl("checks we ran", err, fixed = TRUE))
  # The map and the coordinate table stay.
  expect_match(got$error, "id=\"map\"", fixed = TRUE)
  expect_match(got$error, "id=\"tbl_sites\"", fixed = TRUE)
})

test_that("stepping back restores whether the location checks ran", {
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    rv$verdicts <- c(X = "PASS")
    rv$geo_check <- list(status = "partial", not_run = "country_match")
    rv$history <- list(.app_snapshot_state(rv, "a test step"))
    rv$geo_check <- list(status = "ran", not_run = character(0))
    session$setInputs(confirm_step_back = 1)
    got$after <- rv$geo_check
    session$close()
  })
  expect_identical(got$after$status, "partial")
  expect_identical(got$after$not_run, "country_match")
})

test_that("the worker passes whether the location checks ran, on a check and a resumed build (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  local_app_worker()
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(fx),
                                        type = "", datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    testthat::expect_true(pump_until(session, function() run_finished(rv)),
                          info = "the check did not finish")
    got$checked <- rv$geo_check
    # A value no run produces, so the build has to replace it to pass.
    rv$geo_check <- list(status = "not set by the build", not_run = character(0))
    session$setInputs(heights_unit = "cm")   # the mandatory height-unit answer
    session$setInputs(major_choice = "as_is")   # and its one Major finding
    session$setInputs(generate = 1)
    testthat::expect_true(pump_until(session, function()
      run_finished(rv) && identical(rv$dl_kind, "package")),
      info = "the build did not finish")
    got$built <- rv$geo_check
    got$log <- paste(readLines(rv$log_file, warn = FALSE), collapse = "\n")
    session$close()
  })
  expect_identical(got$checked$status, "ran")
  expect_identical(got$checked$not_run, character(0))
  expect_identical(got$built$status, "ran")
  # The file has one site, so the outlier check was skipped and the worker passes
  # the sentence the Locations tab shows in place of "Clear".
  expect_identical(got$checked$outlier_not_checked, mebr:::.GEO_OUTLIER_FEW_PLACES_NOTE)
  expect_identical(got$built$outlier_not_checked, mebr:::.GEO_OUTLIER_FEW_PLACES_NOTE)
  # The build resumed from the check's state rather than running in full.
  expect_false(grepl("Build runs in full", got$log, fixed = TRUE))
})
