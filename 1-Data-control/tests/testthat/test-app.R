# Tests of the Shiny app. Most call the app's helpers directly (the banner, the
# tabs, the upload checks, the flag glossary and the schema) and check what they
# return. A few drive the app with shiny::testServer, and some of those run the
# check or the build end to end in a callr worker on fixtures/ExamplePass.xlsx.
# The tests that use testServer, and the one that renders the rejection report
# as a PDF, are skipped on CRAN.

test_that("mdb_run_app is exported and guards its Suggests", {
  expect_true(is.function(mdb_run_app))
  expect_true(is.function(.need_app_pkgs))
})

test_that("app_ui() assembles without error", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  ui <- app_ui()
  expect_false(is.null(ui))
})

test_that(".verdict_spec and .worst_verdict map verdicts to banner tone", {
  expect_identical(.verdict_spec("PASS")$kind, "pass")
  expect_identical(.verdict_spec("FAIL")$kind, "fail")
  expect_identical(.verdict_spec("REJECTED")$kind, "rejected")
  expect_identical(.verdict_spec("anything else")$kind, "rejected")   # unknown falls back
  expect_match(.verdict_spec("PASS")$status, "Pass")

  expect_identical(.worst_verdict(c(a = "PASS", b = "PASS")), "PASS")
  expect_identical(.worst_verdict(c(a = "PASS", b = "FAIL")), "FAIL")
  expect_identical(.worst_verdict(c(a = "FAIL", b = "REJECTED")), "REJECTED")
})

test_that("app validates the bundled example end to end", {
  # Real end-to-end drive: the test uploads the example, runs the check in a
  # callr subprocess and reads the verdict. The worker loads the installed mebr
  # (MEBR_DEV_PKG is not set here, unlike the build tests below), so the test is
  # skipped when mebr is not installed, and on CRAN. Under R CMD check the
  # installed mebr is the package being checked; under devtools::load_all it is
  # whatever build is installed, which can be older than this checkout.
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  skip_if_not("mebr" %in% rownames(installed.packages()))
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))

  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE
    ))
    session$setInputs(check = 1)
    # Wait on rv, not on worker_rs - see pump_until() in helper-app.R for why
    # the old worker_rs$poll_process() call could never observe the worker.
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "validate run did not finish before the timeout")
    expect_equal(unname(rv$verdicts), "PASS")
    expect_true(nrow(rv$flags) > 0)
  })
})

test_that("app assembles a split submission and merges it (end to end)", {
  # A metadata workbook + a separate timeseries file, tagged by role, must be
  # written under the TYPE_Identifier names the engine merges -> one PASS dataset.
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  skip_if_not("mebr" %in% rownames(installed.packages()))
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  ts <- "Raw time series data"
  sheets <- readxl::excel_sheets(fx)
  d <- tempfile(); dir.create(d)
  wbp <- file.path(d, "meta.xlsx"); tsp <- file.path(d, "logger.csv")
  w <- openxlsx::createWorkbook()
  for (s in setdiff(sheets, ts)) {
    openxlsx::addWorksheet(w, s)
    openxlsx::writeData(w, s, readxl::read_excel(fx, sheet = s))
  }
  openxlsx::saveWorkbook(w, wbp, overwrite = TRUE)
  utils::write.csv(readxl::read_excel(fx, sheet = ts), tsp, row.names = FALSE, na = "")

  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = c("meta.xlsx", "logger.csv"),
      size = c(file.size(wbp), file.size(tsp)), type = c("", ""),
      datapath = c(wbp, tsp), stringsAsFactors = FALSE
    ))
    session$setInputs(role_1 = "workbook", role_2 = "timeseries", submission_id = "Demo")
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "split submission run did not finish before the timeout")
    expect_length(rv$verdicts, 1)
    expect_equal(unname(rv$verdicts), "PASS")
  })
})

test_that("build resumes from the validated state (end to end)", {
  # Check keeps the state in the worker's memory; Build resumes via run_build()
  # in the same session and still yields the package.
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  # The worker loads this checkout, like the tests below. The app under test is
  # this checkout, and it hands the worker's mdb_config() what this checkout
  # defines. Otherwise an older installed build in the worker could refuse the
  # build with an unused argument (e.g., review_only), and this test would fail
  # for no fault of the app.
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  if (file.exists(file.path(root, "DESCRIPTION")))
    withr::local_envvar(MEBR_DEV_PKG = root)
  else skip_if_not("mebr" %in% rownames(installed.packages()))
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "validate run did not finish before the timeout")
    expect_equal(unname(rv$verdicts), "PASS")

    # Answer the sensor-height unit question first. It is mandatory and
    # ExamplePass carries heights, so .app_build_gate_open() holds back the
    # build until it is answered: observeEvent(input$generate) returns silently
    # and nothing happens at all. Without this answer, the build assertions
    # below would fail although the app is right.
    #
    # "cm" specifically, because metres or millimetres set up a conversion of
    # all heights, and a conversion is a decision that forces a full rebuild.
    # That would quietly stop this from being a test of the resume path it is
    # named after.
    session$setInputs(heights_unit = "cm")
    # And then the Major findings question, the last gate: ExamplePass has one
    # Major finding, so the build waits for an answer to it as well.
    expect_true(.app_build_gate_open(rv, function(id) input[[id]]))
    session$setInputs(major_choice = "as_is")
    session$setInputs(generate = 1)                 # build -> resumes from saved state
    # The build's completion condition is dl_kind, NOT rv$verdicts: the verdict
    # is already set by the check above, so waiting on it would return
    # immediately and assert against the previous run's state.
    expect_true(pump_until(session, function() identical(rv$dl_kind, "package")),
                info = "build produced no submission package before the timeout")
    expect_equal(unname(rv$verdicts), "PASS")
    expect_identical(rv$dl_kind, "package")         # the submission package was produced
    expect_true(length(rv$dl_names) > 0)
    # The answer is in the record the build was given, for the PDF.
    maj <- Filter(.app_is_major_entry, rv$confirmations)
    expect_identical(vapply(maj, `[[`, "", "asked"),
                     "You built the package with 1 Major finding as it is.")
    # The build zipped the download, csv/ folder included, and the banner gives
    # that zip's size. The button hands over that very file.
    expect_true(length(rv$dl_zip) == 1L && file.exists(rv$dl_zip))
    expect_identical(rv$dl_bytes, file.size(rv$dl_zip))
    inside <- utils::unzip(rv$dl_zip, list = TRUE)$Name
    expect_true(any(grepl("^csv/.+[.]csv$", inside)))
    expect_true(any(grepl("-source[.]xlsx$", inside)))
    banner <- paste(as.character(.render_verdict_banner(rv)), collapse = " ")
    expect_match(banner, paste0("· ", .app_fmt_size(rv$dl_bytes)), fixed = TRUE)
    expect_match(banner, "your data as CSV files", fixed = TRUE)
    served <- output$download
    expect_identical(unname(tools::md5sum(served)), unname(tools::md5sum(rv$dl_zip)))
  })
})

test_that("the question route builds the report and workbook, not a package (end to end)", {
  # "Build the report and workbook first" sits under every question, so on a
  # passing submission it is offered next to the sensor-height question that
  # nearly every one carries. A review-only run there writes its report and
  # workbook under submission/ but builds no archive. This test prevents the app
  # from taking that folder for a package, e.g., showing "Your submission
  # package is ready" with the source file zipped in.
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  if (file.exists(file.path(root, "DESCRIPTION")))
    withr::local_envvar(MEBR_DEV_PKG = root)
  else skip_if_not("mebr" %in% rownames(installed.packages()))
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "validate run did not finish before the timeout")
    got$verdict <- unname(rv$verdicts)
    got$question <- paste(unlist(output$verify_cards), collapse = " ")
    # The route's link fires this input (see the delegated handler in app_ui).
    session$setInputs(route_review_build = 1)
    expect_true(pump_until(session, function() is.null(rv$proc) && !is.null(rv$dl_kind)),
                info = "review build did not finish before the timeout")
    got$kind <- rv$dl_kind
    got$names <- rv$dl_names
    got$banner <- paste(as.character(.render_verdict_banner(rv)), collapse = " ")
  })
  expect_identical(got$verdict, "PASS")
  expect_match(got$question, "mebr-review-build", fixed = TRUE)
  expect_identical(got$kind, "revision")
  expect_true(any(grepl("-report[.]pdf$", got$names)))
  expect_true(any(grepl("_for_review[.]xlsx$", got$names)))
  expect_false(any(grepl("source", got$names, fixed = TRUE)))
  # Each once: the run keeps a second copy under submission/.
  expect_false(anyDuplicated(got$names) > 0L)
  expect_false(grepl("submission package is ready", got$banner, fixed = TRUE))
})

test_that("severity helpers order and count into banner chips", {
  fl <- data.frame(severity = c("Minor", "Critical", "Major", "Minor"),
                   flag_code = letters[1:4], stringsAsFactors = FALSE)
  expect_identical(.sort_by_severity(fl)$severity,
                   c("Critical", "Major", "Minor", "Minor"))
  skip_if_not_installed("shiny")
  html <- as.character(.banner_chips(fl))
  expect_match(html, "1 Critical")
  expect_match(html, "1 Major")
  expect_match(html, "2 Minor")
})

test_that(".app_stage_index reads the latest PHASE marker", {
  expect_identical(.app_stage_index(character(0)), 0L)
  expect_identical(.app_stage_index(c("hi", "PHASE: LOAD", "x")), 1L)
  expect_identical(.app_stage_index(c("PHASE: LOAD", "PHASE: VALIDATE")), 3L)
  expect_identical(.app_stage_index(c("PHASE: EXPORT", "PHASE: REPORT")), 6L)
  expect_identical(.app_stage_index(c("no markers here")), 0L)
})

test_that("image + table helpers behave", {
  expect_true(is.na(.app_img_datauri(NULL)))
  expect_true(is.na(.app_img_datauri(tempfile(fileext = ".png"))))  # missing file
  png_path <- tempfile(fileext = ".png")
  writeBin(as.raw(c(1, 2, 3, 4)), png_path)
  expect_match(.app_img_datauri(png_path), "^data:image/png;base64,")

  d <- tempfile(); dir.create(d)
  utils::write.csv(data.frame(a = 1:3, b = 4:6),
                   file.path(d, "X-metadata.csv"), row.names = FALSE)
  expect_equal(nrow(.read_app_table(d, "metadata")), 3)
  expect_equal(nrow(.read_app_table(d, "metadata", n = 2)), 2)  # capped
  expect_null(.read_app_table(d, "people"))                     # absent
  expect_null(.read_app_table(NA, "metadata"))
})

test_that(".app_kv_dt transposes one row and a few rows, declines wide frames", {
  one <- data.frame(META_ID = 1, COUNTRY_CODE = "SE",
                    EXPERIMENT_NAME = "Demo_experiment", stringsAsFactors = FALSE)
  expect_true(inherits(.app_kv_dt(one), "datatables"))          # 1 row -> field/value
  kv1 <- .app_kv_dt(one)$x$data
  expect_equal(nrow(kv1), 3L)                                   # 3 fields down the side
  expect_equal(ncol(kv1), 2L)                                   # Field + one value column

  few <- rbind(one, transform(one, META_ID = 2), transform(one, META_ID = 3))
  kv3 <- .app_kv_dt(few)
  expect_true(inherits(kv3, "datatables"))                     # a few rows still transpose
  expect_equal(ncol(kv3$x$data), 4L)                           # Field + one column per row
  expect_true(any(grepl("META_ID 2", names(kv3$x$data))))      # columns labelled by id

  many <- do.call(rbind, replicate(.APP_KV_MAX_COLS + 1L, one, simplify = FALSE))
  many$META_ID <- seq_len(nrow(many))                          # distinct ids
  expect_null(.app_kv_dt(many))                                 # default cap -> caller uses table
  expect_true(inherits(.app_kv_dt(many, max_cols = Inf), "datatables"))  # override transposes
  expect_null(.app_kv_dt(one[0, ]))                            # zero rows

  expect_identical(.app_metadata_id_col(one), "META_ID")       # id column found
  expect_true(is.na(.app_metadata_id_col(data.frame(a = 1))))  # none present
})

test_that(".app_site_coords gives one row per site with coords + country", {
  md <- data.frame(META_ID = 1:2, SITE_ID = c("A", "B"),
                   LATITUDE = c(50.1, 50.2), LONGITUDE = c(4.1, 4.2),
                   EPSG = 4326, COUNTRY_CODE = c("BE", "BE"),
                   stringsAsFactors = FALSE)
  sc <- .app_site_coords(md)
  expect_equal(nrow(sc), 2L)
  expect_true(all(c("SITE_ID", "Latitude", "Longitude", "Country") %in% names(sc)))
  expect_false("Latitude (WGS84)" %in% names(sc))             # already WGS84, no extra cols
  expect_null(.app_site_coords(data.frame(META_ID = 1)))      # no coords -> NULL
})

test_that(".app_wgs84_coords reprojects a projected CRS to WGS84", {
  skip_if_not_installed("sf")
  # Swiss CH1903/LV03 (EPSG:21781): LATITUDE = northing, LONGITUDE = easting.
  md <- data.frame(LATITUDE = 171202, LONGITUDE = 806025, EPSG = 21781L)
  wc <- .app_wgs84_coords(md)
  expect_true(wc$reprojected)
  expect_true(wc$lat > 45 && wc$lat < 48)                     # lands in Switzerland
  expect_true(wc$lon > 5 && wc$lon < 11)
  # Already-WGS84 coordinates pass through untouched.
  wc2 <- .app_wgs84_coords(data.frame(LATITUDE = 50.1, LONGITUDE = 4.1, EPSG = 4326L))
  expect_false(wc2$reprojected)
  expect_equal(wc2$lat, 50.1)
  # A projected EPSG declared on values that are ALREADY degrees (a wrong EPSG,
  # the GEO_CRS_MISMATCH case) must NOT reproject - the coordinates are valid
  # WGS84 and reprojecting them would move them to nonsense.
  wc3 <- .app_wgs84_coords(data.frame(LATITUDE = 43.5, LONGITUDE = -114.5, EPSG = 3857L))
  expect_false(wc3$reprojected)
  expect_equal(wc3$lat, 43.5)
})

test_that("geolocation advisory + build gate detect GEO_ flags", {
  fl <- data.frame(flag_code = c("GEO_COUNTRY_MISMATCH", "TS_REGIME_CHANGE_AMPLITUDE"),
                   severity = c("Major", "Minor"), stringsAsFactors = FALSE)
  expect_true(.app_has_geo_flags(fl))
  adv <- paste(as.character(.app_geo_advisory(fl)), collapse = " ")
  expect_match(adv, "double-check your site locations", ignore.case = TRUE)
  expect_match(adv, "1 location check")                        # one geo flag, singular
  expect_match(adv, "before building")                         # buildable (a PASS)
  # On a non-PASS there is nothing to build yet, so the "before building" drops.
  adv_nb <- paste(as.character(.app_geo_advisory(fl, buildable = FALSE)),
                  collapse = " ")
  expect_false(grepl("before building", adv_nb))
  expect_match(adv_nb, "Locations tab")

  fl2 <- data.frame(flag_code = "TEMP_SPIKE_SUSPECTED", severity = "Minor",
                    stringsAsFactors = FALSE)
  expect_false(.app_has_geo_flags(fl2))
  expect_null(.app_geo_advisory(fl2))
  expect_false(.app_has_geo_flags(NULL))

  # A MAJOR geo flag gates the build; a MINOR one (spatial outlier) does not.
  expect_true(.app_has_major_geo_flags(fl))                    # fl is GEO..._MISMATCH Major
  minor <- data.frame(flag_code = "GEO_SPATIAL_OUTLIER", severity = "Minor",
                      stringsAsFactors = FALSE)
  expect_true(.app_has_geo_flags(minor))                       # still advised
  expect_false(.app_has_major_geo_flags(minor))               # but not gated

  # PASS + a MAJOR geo flag -> the build button is gated behind the checkbox.
  rv  <- list(dl_kind = NULL, mode = NULL, proc = NULL,
              verdicts = c(X = "PASS"), build_note = NULL, flags = fl)
  a   <- .banner_action(rv, geo_open = TRUE)
  act <- paste(as.character(a), as.character(attr(a, "side_action")), collapse = " ")
  # The control is on the Locations tab (internal value "Geolocation"), beside
  # the maps it asks about; the banner names the decision and routes to it.
  expect_false(grepl("geo_confirm", act, fixed = TRUE))
  expect_match(act, "Go to the Locations tab")
  expect_match(paste(as.character(.app_geo_decision_ui(rv)), collapse = " "),
               "geo_confirm")
  # PASS with only a MINOR geo flag -> advisory only, plain build button.
  rvm  <- list(dl_kind = NULL, mode = NULL, proc = NULL,
               verdicts = c(X = "PASS"), build_note = NULL, flags = minor)
  actm <- paste(as.character(.banner_action(rvm)), collapse = " ")
  expect_false(grepl("geo_confirm", actm))
  expect_match(actm, "Build submission package")
  # PASS without geo flags -> a plain, immediately-usable build button.
  rv2  <- list(dl_kind = NULL, mode = NULL, proc = NULL,
               verdicts = c(X = "PASS"), build_note = NULL, flags = fl2)
  act2 <- paste(as.character(.banner_action(rv2)), collapse = " ")
  expect_false(grepl("geo_confirm", act2))
  expect_match(act2, "Build submission package")
})

test_that("a pending sheet-type mismatch gates the build behind the Verify tab", {
  det <- list(list(case = "mislabel", sheet = "Vegetation data",
                   named = "VEGETATION_DATA", detected = "VEGETATION_METADATA",
                   pretty_named = "Vegetation data",
                   pretty_detected = "Vegetation metadata",
                   evidence = list(chips = c("Plot_size", "Survey_method_long"),
                                   counts = NULL)))
  # A PASS whose only issue is a mislabeled sheet: MAJOR, so it does not fail,
  # but building would package it wrong. The action becomes a stacked footer
  # that holds back the build and points at the Review tab (internal value
  # "Verify"), not a client-side geo tick.
  rv <- list(dl_kind = NULL, mode = NULL, proc = NULL, verdicts = c(X = "PASS"),
             build_note = NULL, flags = NULL, sheet_detections = det)
  act <- .banner_action(rv)
  expect_identical(attr(act, "banner_layout"), "footer")
  expect_identical(attr(act, "gate"), "sheet")
  h <- paste(as.character(act), as.character(attr(act, "side_action")), collapse = " ")
  expect_match(h, "Review tab")                 # steers to the Review tab
  # No disabled button any more. This gate owns no control here, so it points at
  # the tab that does instead of drawing a picture of one that cannot be pressed.
  expect_false(grepl("btn-locked", h, fixed = TRUE))
  expect_match(h, "ab-verify-cta")              # a pointer, not a dead button
  expect_false(grepl("input.geo_confirm", h))   # not a geo gate
  # Once confirmed (detections cleared on the re-check), the plain build returns.
  rv$sheet_detections <- list()
  act2 <- .banner_action(rv)
  expect_null(attr(act2, "banner_layout"))
  expect_match(paste(as.character(act2), collapse = " "), "Build submission package")
})

test_that("the Verify footer gates a coordinate fix and offers a single apply", {
  # Pending (not yet reviewed): the footer Apply button is disabled, cannot re-check.
  f0 <- paste(as.character(.app_verify_footer(list(), geo_case = "decimal_restore",
                geo_confirmed = FALSE, geo_staged = FALSE)), collapse = " ")
  expect_match(f0, "Review your coordinates")   # the disabled-state hint
  expect_false(grepl("verify_apply", f0))       # no live Apply input while pending
  # Staged: the footer offers the single live Apply button.
  f1 <- paste(as.character(.app_verify_footer(list(), geo_case = "decimal_restore",
                geo_confirmed = FALSE, geo_staged = TRUE)), collapse = " ")
  expect_match(f1, "verify_apply")
  # The checklist geo row reflects staged vs confirmed vs pending.
  cs <- paste(as.character(.app_verify_checklist(list(), geo_case = "decimal_restore",
                geo_confirmed = FALSE, geo_staged = TRUE)), collapse = " ")
  expect_match(cs, "Coordinate fix confirmed")
  cc <- paste(as.character(.app_verify_checklist(list(), geo_case = "decimal_restore",
                geo_confirmed = TRUE, geo_staged = FALSE)), collapse = " ")
  expect_match(cc, "Coordinates confirmed")
  # Confirmed with nothing else pending: no Apply footer.
  f2 <- .app_verify_footer(list(), geo_case = "decimal_restore",
                           geo_confirmed = TRUE, geo_staged = FALSE)
  expect_null(f2)
})

test_that("the Verify footer disables Apply until a sheet box is ticked", {
  det <- list(list(case = "mislabel", sheet = "Vegetation data",
                   named = "VEGETATION_DATA", detected = "VEGETATION_METADATA",
                   pretty_named = "Vegetation data", pretty_detected = "Vegetation metadata",
                   evidence = list(chips = "Plot_size", counts = NULL, n_total = 12L)))
  # A sheet unit exists but nothing is ticked and no coordinate fix is staged: the
  # button shows disabled (no live verify_apply input) with a nudge, not live-but-inert.
  off <- paste(as.character(.app_verify_footer(det, sheet_on = c(FALSE))), collapse = " ")
  expect_match(off, "Tick the box above")          # singular: one unit
  expect_false(grepl("verify_apply", off))
  # Ticked: the live Apply button appears.
  on <- paste(as.character(.app_verify_footer(det, sheet_on = c(TRUE))), collapse = " ")
  expect_match(on, "verify_apply")
})

test_that("the sheet-types checklist row reflects the live tick state", {
  det <- list(list(case = "mislabel", sheet = "Vegetation data",
                   named = "VEGETATION_DATA", detected = "VEGETATION_METADATA",
                   pretty_named = "Vegetation data", pretty_detected = "Vegetation metadata",
                   evidence = list(chips = "Plot_size", counts = NULL, n_total = 12L)))
  units <- mebr:::.app_verify_units(det)
  # Ticked: the row reads as confirmed/ready.
  on  <- paste(as.character(.app_verify_checklist(det, sheet_on = c(TRUE))), collapse = " ")
  expect_match(on, "Sheet types confirmed")
  # Unticked: the row reverts to the "confirm" prompt with a live count.
  off <- paste(as.character(.app_verify_checklist(det, sheet_on = c(FALSE))), collapse = " ")
  expect_match(off, "Confirm your sheet types")
  expect_match(off, "0 of 1 confirmed")
  # Boxes are unticked by default (a conscious decision), so a not-yet-synced input
  # reads as FALSE - the checklist never looks confirmed before an actual tick.
  flags <- mebr:::.app_sheet_staged_flags(units, function(id) NULL)
  expect_false(any(flags))
})

test_that("the Verify pointer guides for review-only detections and splits the classes", {
  dup <- list(list(case = "duplicate", sheet = "Vegetation metadata", named = "METADATA",
                   detected = "METADATA", pretty_detected = "Metadata",
                   evidence = list(chips = "Elevation", counts = NULL, n_total = 10L)))
  # A duplicate is a "review" item: no units, but the pointer must still fire.
  # Otherwise a file whose only detection is a duplicate sheet would get no
  # pointer to the Review tab.
  expect_identical(mebr:::.app_verify_review_count(dup), 1L)
  expect_identical(mebr:::.app_verify_pending_count(dup, "none", FALSE), 0L)
  p <- paste(as.character(mebr:::.app_verify_pointer(dup, "none", FALSE)), collapse = " ")
  expect_match(p, "to resolve")                 # confirm + review folded into one count
  expect_match(p, "Go to the Review tab")
  # A mislabel is also counted, and the single "to resolve" wording covers it.
  mis <- list(list(case = "mislabel", sheet = "Vegetation data", named = "VEGETATION_DATA",
                   detected = "VEGETATION_METADATA", pretty_detected = "Vegetation metadata",
                   evidence = list(chips = "Plot_size", counts = NULL, n_total = 12L)))
  pc <- paste(as.character(mebr:::.app_verify_pointer(mis, "none", FALSE)), collapse = " ")
  expect_match(pc, "to resolve")
  expect_null(mebr:::.app_verify_pointer(list(), "none", FALSE))   # nothing pending
})

test_that("only the decimal-restore geo case is a Verify item; swap/CRS live on Geolocation", {
  dec <- paste(as.character(.app_verify_checklist(list(), geo_case = "decimal_restore")),
               collapse = " ")
  expect_match(dec, "Confirm your coordinates")
  # swap / CRS are Geolocation-tab decisions, so they add no Verify checklist row...
  swp <- paste(as.character(.app_verify_checklist(list(), geo_case = "swap_optional")),
               collapse = " ")
  expect_false(grepl("Confirm your coordinates", swp))
  # ...and do not count toward the Verify "to confirm" total.
  expect_identical(mebr:::.app_verify_pending_count(list(), "swap_optional", FALSE), 0L)
  expect_identical(mebr:::.app_verify_pending_count(list(), "decimal_restore", FALSE), 1L)
  expect_true("swap_optional" %in% mebr:::.APP_GEO_DECISION_CASES)
  expect_false(mebr:::.app_geo_is_verify_case("swap_optional"))
  expect_true(mebr:::.app_geo_is_verify_case("decimal_restore"))
})

test_that("the uncertain card groups a sheet's columns by the type they point to", {
  d <- list(case = "uncertain", sheet = "Species details", named = "SPECIES_DETAILS",
            detected = NA_character_, excerpt = NULL,
            evidence = list(chips = character(0), n_total = 6L,
              by_role = list(METADATA = c("Latitude", "Longitude"),
                             VEGETATION_METADATA = "Observation_date_year",
                             SPECIES_DETAILS = character(0), PEOPLE = character(0),
                             VEGETATION_DATA = character(0))))
  h <- paste(as.character(.app_verify_card_unc(d)), collapse = " ")
  expect_match(h, "Metadata")                 # grouped by the type the columns point to
  expect_match(h, "Latitude")                 # the actual columns are shown
  expect_match(h, "Vegetation metadata")
  expect_match(h, "Observation_date_year")
})

test_that("an uncertain sheet gates the PASS build behind a Verify acknowledgement", {
  unc_det <- list(case = "uncertain", sheet = "Species details",
                  named = "SPECIES_DETAILS", detected = NA_character_, excerpt = NULL,
                  evidence = list(chips = character(0), n_total = 6L, by_role = list()))
  # The card carries the acknowledgement checkbox (indexed), unticked by default.
  card <- paste(as.character(mebr:::.app_verify_card_unc(unc_det, 2L)), collapse = " ")
  expect_match(card, "verify_ack_2")
  expect_match(card, "build the package as it is")
  # The checklist reflects the acknowledgement state.
  det <- list(unc_det)
  off <- paste(as.character(.app_verify_checklist(det, unc_on = c(FALSE))), collapse = " ")
  expect_match(off, "Confirm the")
  on  <- paste(as.character(.app_verify_checklist(det, unc_on = c(TRUE))), collapse = " ")
  expect_match(on, "You've confirmed")
  # A PASS with an unacknowledged uncertain sheet locks the build behind a review gate;
  # acknowledging unlocks the live build button.
  rv <- list(dl_kind = NULL, proc = NULL, mode = NULL, build_note = NULL,
    verdicts = c(SamplePersonD = "PASS"),
    flags = data.frame(severity = character(0), flag_code = character(0),
                       sheet = character(0), column = character(0),
                       stringsAsFactors = FALSE),
    sheet_detections = det, geo_transforms = NULL, meta_preview = NULL,
    decimal_restore = FALSE)
  gated <- mebr:::.banner_action(rv, uncertain_acked = FALSE)
  expect_identical(attr(gated, "gate"), "uncertain")
  expect_match(paste(as.character(gated), as.character(attr(gated, "side_action")),
                     collapse = " "), "Review the sheet and confirm")
  ok <- mebr:::.banner_action(rv, uncertain_acked = TRUE)
  expect_null(attr(ok, "gate"))
  expect_match(paste(as.character(ok), collapse = " "), "generate")   # live build button
})

test_that("a duplicate sheet offers in-app removal and gates the build", {
  dup_det <- list(case = "duplicate", sheet = "Vegetation metadata",
                  named = "VEGETATION_METADATA", detected = "METADATA",
                  pretty_detected = "Metadata", excerpt = NULL,
                  evidence = list(chips = c("Elevation", "Habitat_type"), n_total = 10L))
  det <- list(dup_det)
  # The card carries a "remove this sheet" checkbox and the "file untouched" reassurance.
  card <- paste(as.character(mebr:::.app_verify_card_dup(dup_det, 3L)), collapse = " ")
  expect_match(card, "verify_drop_3")
  expect_match(card, "Remove the")
  expect_match(card, "your uploaded file is untouched")
  # The footer offers Apply for a duplicate, disabled until the remove box is ticked.
  off <- paste(as.character(mebr:::.app_verify_footer(det, dup_on = c(FALSE))), collapse = " ")
  expect_match(off, "Tick the box above")
  expect_false(grepl("verify_apply", off))
  on <- paste(as.character(mebr:::.app_verify_footer(det, dup_on = c(TRUE))), collapse = " ")
  expect_match(on, "verify_apply")
  # A PASS with a duplicate locks the build behind the duplicate gate; removing it
  # (no duplicate left) yields the live build button.
  rv <- list(dl_kind = NULL, proc = NULL, mode = NULL, build_note = NULL,
    verdicts = c(X = "PASS"),
    flags = data.frame(severity = character(0), flag_code = character(0),
                       sheet = character(0), column = character(0),
                       stringsAsFactors = FALSE),
    sheet_detections = det, geo_transforms = NULL, meta_preview = NULL,
    decimal_restore = FALSE)
  gated <- mebr:::.banner_action(rv, uncertain_acked = TRUE)
  expect_identical(attr(gated, "gate"), "duplicate")
  hg <- paste(as.character(gated), collapse = " ")
  expect_match(hg, "Remove the duplicate")       # remove-and-recheck is the primary path
  expect_match(hg, "review_as_submitted")        # explicit review-only button
  expect_match(hg, "Build report and workbook only")
  # One click, as on the duplicate card: no confirm tick, and no greyed-out
  # stand-in waiting for one.
  expect_false(grepl("dup_review_confirm", hg, fixed = TRUE))
  expect_false(grepl("disabled", hg, fixed = TRUE))
  expect_false(grepl("conditionalPanel|data-display-if", hg))
  # A FAIL with a duplicate gets the SAME explicit gate, NOT the plain live
  # "Build report and workbook" button (which would give review-only by default).
  rvf <- rv; rvf$verdicts <- c(X = "FAIL")
  gf <- mebr:::.banner_action(rvf, uncertain_acked = TRUE)
  expect_identical(attr(gf, "gate"), "duplicate")
  expect_match(paste(as.character(gf), collapse = " "), "review_as_submitted")
  # No duplicate -> the normal live build button, no gate.
  rv2 <- rv; rv2$sheet_detections <- list()
  ok <- mebr:::.banner_action(rv2, uncertain_acked = TRUE)
  expect_null(attr(ok, "gate"))
  expect_match(paste(as.character(ok), collapse = " "), "generate")
})

test_that(".sheet_role_excerpt previews a few rows of the flagged sheet", {
  df <- data.frame(SURVEY_ID = 1:6, Plot_size = c(400, 400, 100, 100, 50, 50),
                   Method = paste("very long survey method description number", 1:6),
                   stringsAsFactors = FALSE)
  ex <- mebr:::.sheet_role_excerpt(df, chips = c("Plot_size", "Method"))
  expect_true(is.data.frame(ex))
  expect_lte(nrow(ex), 5L)                       # capped rows
  expect_lte(ncol(ex), 8L)                       # capped cols
  expect_identical(names(ex)[1:2], c("Plot_size", "Method"))  # chip cols first
  expect_true(any(grepl("…", ex$Method)))   # long cell truncated
  # role_cols surfaces an identity column that is not a chip (e.g. SPECIES_NAME on a
  # Vegetation data sheet) so the example reads as obviously species-level.
  df2 <- data.frame(Site_id = "s1", Species_name = c("Poa", "Carex"),
                    Presence = 1, Cover = c(3, 5), stringsAsFactors = FALSE)
  ex2 <- mebr:::.sheet_role_excerpt(df2, chips = c("Presence", "Cover"),
                                    role_cols = c("species_name", "site_id"))
  expect_true("Species_name" %in% names(ex2))    # surfaced despite not being a chip
  # Rendered into the mislabel card, the values show up for the submitter to read.
  d <- list(sheet = "Vegetation data", named = "VEGETATION_DATA",
            detected = "VEGETATION_METADATA", pretty_named = "Vegetation data",
            pretty_detected = "Vegetation metadata",
            evidence = list(chips = c("Plot_size", "Method"), counts = NULL,
                            n_total = 12L), excerpt = ex)
  h <- paste(as.character(.app_verify_card_mislabel(1L, d)), collapse = " ")
  expect_match(h, "A few rows from your ‘Vegetation data’ sheet, as you submitted them")
  expect_match(h, "400")                         # a real value from the sheet
  expect_match(h, "difference between these two types")   # the explainer
})

test_that(".app_geo_pending_note flags a coordinate decision waiting on a PASS", {
  # A major geo flag with a resolvable build case -> a choice is waiting.
  rv_choice <- list(
    flags = data.frame(flag_code = c("GEO_LATLON_SWAP", "GEO_COUNTRY_MISMATCH"),
                       severity = c("Major", "Major"), stringsAsFactors = FALSE),
    meta_preview = data.frame(LATITUDE = 4.35, LONGITUDE = 50.8, EPSG = 4326L),
    geo_transforms = NULL)
  note <- paste(as.character(.app_geo_pending_note(rv_choice)), collapse = " ")
  expect_match(note, "Once the Critical findings are resolved and this submission passes",
               fixed = TRUE)
  expect_match(note, "choose how your coordinates are built")

  # A coordinate adjustment (longitude wrap) -> a confirm is waiting.
  rv_confirm <- list(
    flags = data.frame(flag_code = "TS_REGIME_CHANGE_AMPLITUDE", severity = "Minor",
                       stringsAsFactors = FALSE),
    meta_preview = NULL,
    geo_transforms = data.frame(stage = "normalise_longitude", n_affected = 1L))
  note2 <- paste(as.character(.app_geo_pending_note(rv_confirm)), collapse = " ")
  expect_match(note2, "confirm the adjusted coordinates")

  # Nothing pending -> no note.
  expect_null(.app_geo_pending_note(list(flags = NULL, meta_preview = NULL,
                                         geo_transforms = NULL)))
})

test_that("the submission id follows the current file, not a stale name field", {
  skip_on_cran()
  for (p in c("shiny", "bslib")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  filedf <- function(nm) data.frame(name = nm, size = file.size(fx), type = "",
                                    datapath = fx, stringsAsFactors = FALSE)
  shiny::testServer(app_server, {
    session$setInputs(file = filedf("SamplePersonM.xlsx"))
    session$setInputs(submission_id = "SamplePersonM")   # pre-fill == guess
    expect_identical(current_id(), "SamplePersonM")
    # A new file whose name field has not re-synced (it still holds the first
    # file's name): the id must follow the new file, not the stale field.
    session$setInputs(file = filedf("SamplePersonE.xlsx"))
    expect_identical(current_id(), "SamplePersonE")
    # An explicit rename for the current file is respected.
    session$setInputs(submission_id = "MyCustomName")
    expect_identical(current_id(), "MyCustomName")
  })
})

test_that("role choices follow the current upload, not stale role inputs", {
  skip_on_cran()
  for (p in c("shiny", "bslib")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  filedf <- function(nm) data.frame(name = nm, size = file.size(fx), type = "",
                                    datapath = fx, stringsAsFactors = FALSE)
  setrole <- function(session, g, i, val) {
    a <- list(); a[[paste0("role_", g, "_", i)]] <- val
    do.call(session$setInputs, a)
  }
  shiny::testServer(app_server, {
    session$setInputs(file = filedf("Sub.xlsx"))
    g1 <- shiny::isolate(upload_gen())
    expect_identical(current_roles(), "workbook")        # detected role
    setrole(session, g1, 1, "timeseries")                # a real override for THIS upload
    expect_identical(current_roles(), "timeseries")      # respected
    # A new upload bumps the generation, so the previous role input is dead and
    # current_roles falls back to the new file's detected role - never the stale one.
    session$setInputs(file = filedf("Sub2.xlsx"))
    expect_gt(shiny::isolate(upload_gen()), g1)
    expect_identical(current_roles(), "workbook")
  })
})

test_that(".app_geo_build_case picks the right which-coordinates control", {
  swap <- data.frame(flag_code = "GEO_LATLON_SWAP", severity = "Major",
                     stringsAsFactors = FALSE)
  swap_cm <- data.frame(flag_code = c("GEO_LATLON_SWAP", "GEO_COUNTRY_MISMATCH"),
                        severity = c("Major", "Major"), stringsAsFactors = FALSE)
  cm   <- data.frame(flag_code = "GEO_COUNTRY_MISMATCH", severity = "Major",
                     stringsAsFactors = FALSE)

  # No MAJOR geo flag -> plain build (no choice control).
  expect_equal(.app_geo_build_case(NULL, NULL), "none")

  # Case A - a latitude impossible as submitted that swapping fixes: only the
  # swapped coordinates are buildable.
  md_a <- data.frame(LATITUDE = 95.3, LONGITUDE = 4.0, EPSG = 4326L)
  expect_equal(.app_geo_build_case(swap, md_a), "swap_impossible")

  # Case B - in-range coordinates flagged as swapped: both outcomes buildable.
  md_b <- data.frame(LATITUDE = 4.35, LONGITUDE = 50.8, EPSG = 4326L)
  expect_equal(.app_geo_build_case(swap_cm, md_b), "swap_optional")

  # Country/CRS mismatch with no swap on offer -> build as submitted only.
  expect_equal(.app_geo_build_case(cm, md_b), "mismatch_only")
})

test_that(".banner_action offers an either/or for a Case B swap", {
  # Case B: swap + country mismatch on in-range coordinates. The banner must
  # present the explicit either/or naming BOTH outcomes, gated until a choice.
  fl <- data.frame(flag_code = c("GEO_LATLON_SWAP", "GEO_COUNTRY_MISMATCH"),
                   severity = c("Major", "Major"), stringsAsFactors = FALSE)
  rv <- list(dl_kind = NULL, mode = NULL, proc = NULL, verdicts = c(X = "PASS"),
             build_note = NULL, flags = fl,
             meta_preview = data.frame(LATITUDE = 4.35, LONGITUDE = 50.8,
                                       EPSG = 4326L))
  # The either/or is on the Locations tab, under the maps that show what each
  # choice means; the banner says which decision is waiting.
  act  <- paste(as.character(.app_geo_decision_ui(rv)), collapse = " ")
  expect_match(act, "geo_choice")                       # radio either/or
  expect_match(act, "swapped")
  expect_match(act, "as submitted")
  expect_false(grepl("geo_confirm", act))               # not the single-confirm
  ban <- .banner_action(rv, geo_open = TRUE)
  expect_match(paste(as.character(ban), as.character(attr(ban, "side_action")),
                     collapse = " "), "latitude and longitude are swapped")

  # Case A: impossible as submitted -> single swap-confirm, no as-submitted arm.
  fa <- data.frame(flag_code = "GEO_LATLON_SWAP", severity = "Major",
                   stringsAsFactors = FALSE)
  rva <- list(dl_kind = NULL, mode = NULL, proc = NULL, verdicts = c(X = "PASS"),
              build_note = NULL, flags = fa,
              meta_preview = data.frame(LATITUDE = 95.3, LONGITUDE = 4.0,
                                        EPSG = 4326L))
  acta <- paste(as.character(.app_geo_decision_ui(rva)), collapse = " ")
  expect_match(acta, "geo_confirm")
  expect_match(acta, "corrected")
  expect_false(grepl("geo_choice", acta))
})

test_that("every coordinate question carries the same two routes out", {
  # A submitter who accepts neither reading still has to be able to get a report
  # on what they sent, or reach a person. Every coordinate case carries both
  # routes in the same words, so no case offers fewer or says it differently.
  #
  # The build route is a class, not an input id: on a FAIL the banner renders its
  # own review_as_submitted button while this tab is showing, and two controls
  # with one id is one control that stops working.
  # Compared with the whitespace folded: htmltools indents a tag by its depth.
  norm <- function(x) gsub(">\\s+<", "><", gsub("\\s+", " ",
                                                paste(as.character(x), collapse = " ")))
  # The Locations tab's cards carry the same two routes with their own sentences,
  # the Review tab's cards the shared ones.
  routes <- norm(.app_question_routes("locations"))
  geo <- function(fl, md, ...) {
    rv <- list(dl_kind = NULL, mode = NULL, proc = NULL, verdicts = c(X = "PASS"),
               build_note = NULL, flags = fl, meta_preview = md, ...)
    norm(.app_geo_decision_ui(rv))
  }
  flag <- function(code) data.frame(flag_code = code, severity = "Major",
                                    stringsAsFactors = FALSE)
  in_range <- data.frame(LATITUDE = 4.35, LONGITUDE = 50.8, EPSG = 4326L)
  cases <- list(
    swap_impossible = geo(flag("GEO_LATLON_SWAP"),
      data.frame(LATITUDE = 95.3, LONGITUDE = 4.0, EPSG = 4326L)),
    crs_wgs84 = geo(flag("GEO_CRS_MISMATCH"),
      data.frame(LATITUDE = 4.35, LONGITUDE = 50.8, EPSG = 31370L)),
    swap_optional = geo(flag(c("GEO_LATLON_SWAP", "GEO_COUNTRY_MISMATCH")), in_range),
    mismatch_only = geo(flag("GEO_COUNTRY_MISMATCH"), in_range),
    coords_changed = geo(data.frame(flag_code = character(0), severity = character(0)),
      NULL, geo_transforms = data.frame(stage = "normalise_longitude", n_affected = 1L,
        original = "-341", canonical = "19", note = "", stringsAsFactors = FALSE)))
  # The dropped decimal asks in its own panel. Its preview needs the country
  # polygons, so it is mocked; what is pinned is the panel around it.
  testthat::local_mocked_bindings(
    .app_decimal_restore_preview = function(md) list(
      epsg = 25832L, country = "DE", country_name = "Germany", n_in = 3L,
      n_total = 3L, ex_from = 5123456, ex_to = 51.23),
    .package = "mebr")
  cases$decimal_restore <- norm(.app_geo_decimal_restore_ui(NULL, staged = FALSE))
  for (k in names(cases)) {
    expect_true(grepl(routes, cases[[k]], fixed = TRUE), info = k)
    expect_false(grepl("review_as_submitted", cases[[k]], fixed = TRUE), info = k)
    expect_false(grepl("logger's manual", cases[[k]], fixed = TRUE), info = k)
  }
  expect_match(routes, "mebr-review-build")
  expect_match(routes, "Build the report and workbook first")
  expect_match(routes, "mailto:meb-network@outlook.com")
  # Once the restore is chosen it waits on the Review tab's Apply: answered, so
  # no routes there.
  expect_false(grepl("mebr-review-build",
                     norm(.app_geo_decimal_restore_ui(NULL, staged = TRUE)), fixed = TRUE))

  # Once decided it is a record: no question, no routes, and a way back.
  rvb <- list(dl_kind = NULL, mode = NULL, proc = NULL, verdicts = c(X = "PASS"),
              build_note = NULL, flags = flag(c("GEO_LATLON_SWAP", "GEO_COUNTRY_MISMATCH")),
              meta_preview = in_range, geo_decision = "swapped")
  hd <- paste(as.character(.app_geo_decision_ui(rvb)), collapse = " ")
  expect_match(hd, "You chose")
  expect_match(hd, "geo_decision_undo")
  expect_false(grepl("geo_choice", hd, fixed = TRUE))
  expect_false(grepl("mebr-review-build", hd, fixed = TRUE))
})

test_that("every Review card carries the same two routes out", {
  # Every Review card carries both routes: building the report and workbook
  # first, and contacting the MDB team. Otherwise, if our detection is wrong, a
  # submitter on a card without them would have no move left but to accept it.
  h <- function(x) gsub(">\\s+<", "><", gsub("\\s+", " ",
                                             paste(as.character(x), collapse = " ")))
  routes <- h(.app_question_routes())
  d_mis <- list(case = "mislabel", sheet = "Vegetation data", named = "VEGETATION_DATA",
                detected = "VEGETATION_METADATA", pretty_named = "Vegetation data",
                pretty_detected = "Vegetation metadata",
                evidence = list(chips = "Plot_size", counts = NULL))
  d_a <- list(case = "swap", sheet = "A", named = "VEGETATION_DATA",
              detected = "VEGETATION_METADATA", pretty_detected = "Vegetation metadata",
              evidence = list(chips = "Plot_size"))
  d_b <- list(case = "swap", sheet = "B", named = "VEGETATION_METADATA",
              detected = "VEGETATION_DATA", pretty_detected = "Vegetation data",
              evidence = list(chips = "Cover"))
  d_dup <- list(case = "duplicate", sheet = "Vegetation metadata", named = "METADATA",
                detected = "METADATA", pretty_detected = "Metadata",
                evidence = list(chips = "Elevation", n_total = 10L))
  d_unc <- list(case = "uncertain", sheet = "Species details", named = "SPECIES_DETAILS",
                detected = NA_character_,
                evidence = list(chips = character(0), n_total = 6L, by_role = list()))
  hd <- mebr:::detect_height_confirmations(data.frame(
    RAW_DATA_IDENTIFIER = c("R1", "R2"),
    MICROCLIMATE_MEASUREMENT = c("TEMPERATURE", "SOIL_MOISTURE"),
    SENSOR_HEIGHT = c(2980, 50), LOGGER_TYPE = c("TMS4", "5TM"),
    LOGGER_BRAND = NA_character_, stringsAsFactors = FALSE))
  rng <- hd[[1]]; rng$case <- "range"
  ud <- detect_unit_confirmations(list(
    Metadata = data.frame(RAW_DATA_IDENTIFIER = "R1",
                          MICROCLIMATE_MEASUREMENT = "SOIL_MOISTURE",
                          UNIT = NA_character_, stringsAsFactors = FALSE),
    `Raw time series data` = data.frame(RAW_DATA_IDENTIFIER = "R1",
                                        VALUE = c(30, 40), stringsAsFactors = FALSE)))
  expect_length(ud, 1L)
  cards <- list(
    mislabel  = .app_verify_card_mislabel(1L, d_mis),
    swap      = .app_verify_card_swap(1L, d_a, d_b),
    duplicate = .app_verify_card_dup(d_dup, 1L),
    uncertain = .app_verify_card_unc(d_unc, 1L),
    height_sign = .app_verify_card_height(hd[[1]], 1L),
    height_unit = .app_verify_card_height(hd[[2]], 2L),
    height_range = .app_verify_card_height(rng, 3L),
    height_unit_question = .app_verify_cm_confirm_card(NULL),
    unit = .app_verify_card_unit(ud[[1]], 1L))
  for (k in names(cards))
    expect_true(grepl(routes, h(cards[[k]]), fixed = TRUE), info = k)
  # No card uses its own wording for the contact route (e.g., "Get in touch with
  # the MDB team"), so there is one way of saying it.
  all_cards <- paste(vapply(cards, h, character(1)), collapse = " ")
  expect_false(grepl("Get in touch with the MDB team", all_cards, fixed = TRUE))
  # A summary of a conversion already applied is not a question.
  expect_false(grepl("mebr-review-build",
                     h(.app_verify_cm_confirm_card(NULL, converted = "metres")),
                     fixed = TRUE))
})

test_that("the route's link reaches the review-only build", {
  # Class-based links fire one input from a delegated handler, so check both
  # ends: the handler in the page, and the observer that runs the build.
  ui <- paste(as.character(app_ui(NULL)), collapse = " ")
  expect_match(ui, "closest('.mebr-review-build')", fixed = TRUE)
  expect_match(ui, "setInputValue('route_review_build'", fixed = TRUE)
  src <- readLines(testthat::test_path("..", "..", "R", "app_server.R"), warn = FALSE)
  i <- grep("observeEvent(input$route_review_build", src, fixed = TRUE)
  expect_length(i, 1L)
  expect_true(any(grepl("do_review_build()", src[i:(i + 3L)], fixed = TRUE)))
})

test_that("the route's build is withdrawn once an answer is applied", {
  # The route's build uses the data exactly as sent, so it is withdrawn once an
  # answer is applied. Otherwise it would hand back a report without the answers
  # just given, and its result would replace the screen those answers had
  # produced: e.g., a submitter who had reached a pass would see "Needs changes"
  # and the Critical finding they had resolved.
  expect_false(.app_answers_applied(list()))
  applied <- list(unit_answers = c("TEMPERATURE|blank" = "CELSIUS"),
                  sheet_reclassify = c(Sheet1 = "PEOPLE"),
                  sheet_drop = "Metadata (2)", sensor_height_convert = "all_m",
                  decimal_restore = TRUE)
  for (nm in names(applied))
    expect_true(.app_answers_applied(applied[nm]), info = nm)
  # The build row carries the condition the page evaluates; the contact row,
  # which stays, does not.
  routes <- paste(as.character(.app_question_routes()), collapse = " ")
  expect_match(routes, 'data-display-if="!output.answers_applied"', fixed = TRUE)
  expect_identical(lengths(regmatches(routes, gregexpr("data-display-if", routes,
                                                       fixed = TRUE))), 1L)

  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    rv$verdicts <- c(ExamplePass = "PASS")
    rv$unit_answers <- c("TEMPERATURE|blank" = "CELSIUS")
    session$flushReact()
    session$setInputs(route_review_build = 1)   # a click already on its way
    got$launched <- !is.null(rv$proc) || length(rv$history) > 0L
    session$close()
  })
  expect_false(got$launched)
  # The page reads the condition from this output, kept live while hidden.
  src <- readLines(testthat::test_path("..", "..", "R", "app_server.R"), warn = FALSE)
  expect_true(any(grepl("output$answers_applied <- shiny::reactive(.app_answers_applied(rv))",
                        src, fixed = TRUE)))
  expect_true(any(grepl('outputOptions(output, "answers_applied", suspendWhenHidden = FALSE)',
                        src, fixed = TRUE)))
})

test_that("a gated decision renders as a stacked footer card, not the side column", {
  # Case B swap on in-range EPSG 4326 coordinates (no reproject) exercises the
  # decision-card path without touching the sf CRS transform.
  fl <- data.frame(flag_code = c("GEO_LATLON_SWAP", "GEO_COUNTRY_MISMATCH"),
                   severity = c("Major", "Major"), stringsAsFactors = FALSE)
  rv <- list(dl_kind = NULL, mode = NULL, proc = NULL, verdicts = c(X = "PASS"),
             build_note = NULL, flags = fl,
             meta_preview = data.frame(LATITUDE = 4.35, LONGITUDE = 50.8,
                                       EPSG = 4326L))
  act <- .banner_action(rv, geo_open = TRUE)
  expect_identical(attr(act, "banner_layout"), "footer")   # still a stacked footer
  html <- paste(as.character(act), as.character(attr(act, "side_action")), collapse = " ")
  # No decision card and no unlock hint any more: the banner routes, it does not
  # ask. What it keeps is the pointer to the tab that does ask.
  expect_false(grepl("ab-decision", html, fixed = TRUE))
  expect_match(html, "show_geo_maps")                      # the "see the maps" pointer
  expect_match(html, "ab-verify-cta")                      # rendered as a pointer

  # A plain PASS with no gate stays a side-column button (no footer layout tag).
  rv2 <- list(dl_kind = NULL, mode = NULL, proc = NULL, verdicts = c(X = "PASS"),
              build_note = NULL,
              flags = data.frame(flag_code = "TEMP_SPIKE_SUSPECTED",
                                 severity = "Minor", stringsAsFactors = FALSE))
  expect_null(attr(.banner_action(rv2), "banner_layout"))
})

test_that(".app_banner stacks a footer, and pins a side button when given one", {
  foot <- .banner_footer(shiny::div(class = "ab-decision", "q"),
                         shiny::span("build"), action_side = FALSE)
  html <- as.character(.app_banner("pass", "circle-check", "Pass", "Ready", "sub",
    footer = foot))
  expect_match(html, "app-banner b-pass has-footer")       # column layout
  expect_match(html, "ab-top")                             # verdict row wrapper
  expect_false(grepl("ab-side", html))                     # no side column without one
  # Footer WITH a side action: the button rides in the top-right side column and
  # the decision card still stacks full-width below - so the button holds its spot
  # when a gate unlocks instead of jumping.
  html_s <- as.character(.app_banner("pass", "circle-check", "Pass", "Ready", "sub",
    footer = foot, side = shiny::span("BUILD-BTN")))
  expect_match(html_s, "has-footer")
  expect_match(html_s, "ab-side")
  expect_match(html_s, "BUILD-BTN")
  # Without a footer, the compact verdict-left / action-right row is used.
  html2 <- as.character(.app_banner("pass", "circle-check", "Pass", "Ready", "sub",
    side = shiny::span("build")))
  expect_match(html2, "ab-side")
  expect_false(grepl("has-footer", html2))
})

test_that(".banner_footer pins the build button to the side by default, dup opts out", {
  decision <- shiny::div("DECISION-CARD")
  action   <- shiny::tags$button("BUILD-BUTTON")
  # Default (a build-button gate): the action is lifted out of the footer body
  # into the side_action attribute, so the renderer can place it top-right.
  ftr <- mebr:::.banner_footer(decision, action, gate = "review")
  expect_true(grepl("DECISION-CARD", as.character(ftr)))
  expect_false(grepl("BUILD-BUTTON", as.character(ftr)))            # not in the footer body
  expect_true(grepl("BUILD-BUTTON", as.character(attr(ftr, "side_action"))))
  # Duplicate opts out: its richer action stays full-width in the footer body.
  dup <- mebr:::.banner_footer(decision, action, gate = "duplicate", action_side = FALSE)
  expect_true(grepl("BUILD-BUTTON", as.character(dup)))
  expect_null(attr(dup, "side_action"))
})

test_that(".banner_offramps groups escape hatches under a divider, or renders nothing", {
  expect_null(.banner_offramps())                       # no rows -> nothing at all
  og <- paste(as.character(.banner_offramps(
    .banner_offramp_row("magnifying-glass",
      shiny::actionLink("review_as_submitted", "Review my data first")))),
    collapse = " ")
  expect_match(og, "ab-offramps-sep")                   # the divider sets them apart
  expect_match(og, "Not ready to build")                # the secondary-group label
  expect_match(og, "review_as_submitted")               # the review link
})

test_that(".render_stepper collapses behind its summary once a run is finished", {
  running <- paste(as.character(.render_stepper(
    list(proc = TRUE, stage_max = 2L, log = character()))), collapse = " ")
  expect_false(grepl("stp-done", running))              # live run shows the full stepper
  done <- paste(as.character(.render_stepper(
    list(proc = NULL, stage_max = 3L, verdicts = c(X = "PASS"),
         cumulative_secs = 7, log = character()))), collapse = " ")
  expect_match(done, "stp-done")                        # finished -> collapsed disclosure
  expect_match(done, "Check finished")                  # summary keeps the status line
  expect_false(grepl("[Vv]alidat", done))               # "check" is the app's word
})

test_that(".render_stepper marks Export skipped on a review run", {
  normal <- paste(as.character(.render_stepper(
    list(proc = NULL, stage_max = 6L, verdicts = c(X = "PASS"),
         cumulative_secs = 9, review = FALSE, log = character()))), collapse = " ")
  expect_false(grepl("stp skipped", normal))            # a full build exports nothing skipped
  expect_match(normal, "All steps finished")
  rev <- paste(as.character(.render_stepper(
    list(proc = NULL, stage_max = 6L, verdicts = c(X = "FAIL"),
         cumulative_secs = 9, review = TRUE, log = character()))), collapse = " ")
  expect_match(rev, "stp skipped")                      # Export node marked skipped
  expect_match(rev, "No submission package")            # honest finished message
  expect_false(grepl("All steps finished", rev))
  expect_false(grepl("review run|archive", rev))        # words the submitter never saw
  # A non-PASS build (report + workbook, not a review) also builds no archive.
  fail <- paste(as.character(.render_stepper(
    list(proc = NULL, stage_max = 6L, verdicts = c(X = "REJECTED"),
         cumulative_secs = 9, review = FALSE, log = character()))), collapse = " ")
  expect_match(fail, "stp skipped")
  expect_match(fail, "No submission package")
  expect_false(grepl("All steps finished", fail))
})

test_that("the rejection report renders with no specific reasons (empty-itemize guard)", {
  # A rejection with an empty reasons_submitter (e.g. a timeseries with the
  # required columns but no value columns fails assembly without a named reason)
  # must not emit an empty LaTeX itemize, which crashes xelatex ("missing \\item").
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  have_latex <- nzchar(Sys.which("xelatex")) ||
    (requireNamespace("tinytex", quietly = TRUE) && tinytex::is_tinytex())
  skip_if_not(have_latex, "no LaTeX engine available")
  rmd <- system.file("report", "rejection_report.Rmd", package = "mebr")
  skip_if_not(nzchar(rmd) && file.exists(rmd))
  diag <- list(
    identifier        = "EmptyReasonDataset",
    detected_at       = Sys.time(),
    first_name_guess  = "",
    reason_codes      = character(0),
    reasons_curator   = character(0),
    reasons_submitter = character(0),      # the crash trigger
    sheets_present    = list())
  out <- tempfile("rejtest_"); dir.create(out)
  res <- render_rejection_report(diag, output_dir = out, rmd_path = rmd, quiet = TRUE)
  expect_true(isTRUE(res$success))          # renders instead of the missing-\item crash
  expect_true(file.exists(res$pdf_path))
})

test_that("TIMESERIES_NO_VALUES fires exactly when the assembler finds no value columns", {
  # A recognised timeseries (>= 3 cols, RDI + Time) that carries only key
  # columns and no measurement column.
  ts_novalue <- data.frame(Raw_data_identifier = "L1", Year = 2020L, Month = 1L,
                           Day = 1L, Time = "12:00", check.names = FALSE)
  ts_value   <- cbind(ts_novalue, Temperature = 21.5)

  # 1. The helper mirrors the assembler's pivot: no value column both makes the
  #    helper report none AND makes pivot_timeseries return NULL (nothing to pivot).
  expect_false(.ts_has_value_columns(list(ts_novalue)))
  expect_true(.ts_has_value_columns(list(ts_value)))
  expect_null(suppressWarnings(   # pivot warns "No value columns" as it bails
    pivot_timeseries(normalise_ts_colnames(ts_novalue), "T")))
  expect_false(is.null(pivot_timeseries(normalise_ts_colnames(ts_value), "T")))

  # 2. End to end: with metadata + people present, the ONLY failure is the missing
  #    value column, so the assembler returns NULL for the no-value submission.
  meta   <- data.frame(Raw_data_identifier = "L1", Latitude = 50, Longitude = 4,
                       check.names = FALSE)
  people <- data.frame(Name = "A", Email = "a@b.com", check.names = FALSE)
  sheets_nv <- list(Metadata = meta, People = people, Logger1 = ts_novalue)
  expect_null(suppressWarnings(assemble_bexis(sheets_nv, identifier = "T")))

  # 3. So the diagnostic names that exact reason - and does not on a submission
  #    whose timeseries has a value column.
  diag_nv <- build_rejection_diagnostic(sheets_nv, "T")
  expect_true(REJECTION_REASONS$TIMESERIES_NO_VALUES %in% diag_nv$reason_codes)
  sheets_v <- list(Metadata = meta, People = people, Logger1 = ts_value)
  diag_v <- build_rejection_diagnostic(sheets_v, "T")
  expect_false(REJECTION_REASONS$TIMESERIES_NO_VALUES %in% diag_v$reason_codes)
})

test_that(".reject_unassemblable_verdicts rejects a doomed submission at check time", {
  meta   <- data.frame(Raw_data_identifier = "L1", Latitude = 50, Longitude = 4,
                       check.names = FALSE)
  people <- data.frame(Name = "A", Email = "a@b.com", check.names = FALSE)
  ts_nv  <- data.frame(Raw_data_identifier = "L1", Year = 2020L, Month = 1L,
                       Day = 1L, Time = "12:00", check.names = FALSE)
  ts_v   <- cbind(ts_nv, Temperature = 21.5)
  norm_data <- list(
    Doomed = list(Metadata = meta, People = people, Logger1 = ts_nv),  # no values
    Good   = list(Metadata = meta, People = people, Logger1 = ts_v))
  v <- c(Doomed = "PASS", Good = "PASS")
  out <- .reject_unassemblable_verdicts(v, norm_data)
  expect_identical(unname(out["Doomed"]), "REJECTED")  # would fail assemble
  expect_identical(unname(out["Good"]), "PASS")        # assemblable -> untouched
})

test_that(".app_geo_checks_summary marks each check clear or flagged", {
  fl <- data.frame(flag_code = "GEO_COUNTRY_MISMATCH", severity = "Major",
                   stringsAsFactors = FALSE)
  s <- paste(as.character(.app_geo_checks_summary(fl)), collapse = " ")
  expect_match(s, "Country match")
  expect_match(s, "geo-check flagged")
  expect_match(s, "geo-check-status\">Clear<")     # the other four checks are clear
  expect_false(grepl("issue", gsub("<[^>]+>", " ", s)))
  s0 <- paste(as.character(.app_geo_checks_summary(NULL)), collapse = " ")
  expect_false(grepl("flagged", s0))               # nothing flagged
  expect_match(s0, "geo-check-status\">Clear<")
})

test_that(".app_identifier_map cross-references meta_id / logger / RDI", {
  d <- tempfile(); dir.create(d)
  utils::write.csv(
    data.frame(META_ID = 1:2, LOGGER_CODE = c("L1", "L2"),
               RAW_DATA_IDENTIFIER = c("R1", "R2"), SENSOR_CODE = c("T1", "T1"),
               stringsAsFactors = FALSE),
    file.path(d, "X-metadata.csv"), row.names = FALSE)
  im <- .app_identifier_map(d)
  expect_equal(nrow(im), 2L)
  expect_true(all(c("META_ID", "LOGGER_CODE", "RAW_DATA_IDENTIFIER") %in% names(im)))

  d2 <- tempfile(); dir.create(d2)   # no RDI column -> NULL
  utils::write.csv(data.frame(META_ID = 1, LOGGER_CODE = "L1"),
                   file.path(d2, "Y-metadata.csv"), row.names = FALSE)
  expect_null(.app_identifier_map(d2))
})

test_that(".app_ts_overview_caption humanises the engine's ts_NN_ filename", {
  expect_equal(.app_ts_overview_caption("ts_01_soil-temperature_tms-4_t1.png"),
               "Soil temperature - Tms 4 - T1")
  expect_equal(.app_ts_overview_caption("ts_03_unknown_unknown_unknown.png"),
               "Unknown - Unknown - Unknown")
})

test_that(".app_figure_gallery includes overview timeseries; flagged caption drops a generic value column", {
  d <- tempfile(); dir.create(d)
  for (f in c("biomes.png", "ts_01_soil-temperature_tms-4_t1.png"))
    writeBin(as.raw(c(137, 80, 78, 71)), file.path(d, f))
  g <- paste(as.character(.app_figure_gallery(d)), collapse = " ")
  expect_true(grepl("Biome distribution", g))
  expect_true(grepl("Soil temperature - Tms 4 - T1", g))       # overview TS now shown here

  # Flagged gallery: a generic value column (clim_ts_values) is omitted from the
  # caption, but a real sensor column (T3) is kept.
  fd <- tempfile(); dir.create(fd)
  writeBin(as.raw(c(137, 80, 78, 71)), file.path(fd, "a.png"))
  writeBin(as.raw(c(137, 80, 78, 71)), file.path(fd, "b.png"))
  writeBin(as.raw(c(137, 80, 78, 71)), file.path(fd, "c.png"))
  utils::write.csv(data.frame(
    file = c("a.png", "b.png", "c.png"),
    rdi = c("1_Soil_moisture_raw", "1", "42"),
    sensor = c("clim_ts_values", "T3", "T"),   # all-"T" col must NOT read as logical
    height = c(-6, 15, 30), stringsAsFactors = FALSE),
    file.path(fd, "_manifest.csv"), row.names = FALSE)
  fg <- paste(as.character(.app_flagged_ts_gallery(fd)), collapse = " ")
  expect_true(grepl("RDI 1_Soil_moisture_raw \\(-6 cm, buried\\)", fg))  # no " - clim_ts_values"
  expect_false(grepl("clim_ts_values", fg))
  expect_true(grepl("RDI 1 - T3 \\(\\+15 cm, air\\)", fg))              # real sensor kept
  expect_true(grepl("RDI 42 - T \\(\\+30 cm, air\\)", fg))             # "T", not "TRUE"
  expect_false(grepl("TRUE", fg))
})

test_that(".decimate_flagged_line keeps endpoints, extremes, and the cap", {
  # Below the cap: every finite row is kept, in order.
  finite <- 1:500
  v <- as.numeric(1:500)
  expect_identical(.decimate_flagged_line(finite, v, cap = 2000L), finite)

  # At/above the cap: even stride incl. both endpoints, plus argmin/argmax,
  # count within cap + the (up to) two extreme rows, sorted and unique.
  n <- 50000L
  v <- sin(seq_len(n) / 500)
  v[123L]  <- -99   # planted global min at an interior row
  v[45678L] <- 99   # planted global max at an interior row
  keep <- .decimate_flagged_line(seq_len(n), v, cap = 2000L)
  expect_true(1L %in% keep)          # first endpoint
  expect_true(n %in% keep)           # last endpoint
  expect_true(123L %in% keep)        # min row survives
  expect_true(45678L %in% keep)      # max row survives
  expect_lte(length(keep), 2000L + 2L)
  expect_false(is.unsorted(keep))
  expect_identical(anyDuplicated(keep), 0L)

  # `finite` may be a sparse subset (sensor NAs punched out): only those rows
  # are ever returned.
  finite <- seq(2L, 40000L, by = 2L)  # even rows only
  v <- rep(NA_real_, 40000L); v[finite] <- rnorm(length(finite))
  keep <- .decimate_flagged_line(finite, v, cap = 500L)
  expect_true(all(keep %in% finite))
  expect_lte(length(keep), 500L + 2L)
})

test_that("line decimation never drops a flagged point and keeps the y-range", {
  skip_if_not_installed("ggplot2")
  set.seed(7)
  n <- 20000L                                  # well over .TS_PLOT_SAMPLE_CAP
  start <- as.POSIXct("2021-01-01", tz = "UTC")
  dtv <- start + (seq_len(n) - 1L) * 900
  v <- round(12 + 8 * sin(seq_len(n) / 400), 3)
  v[6000L] <- -50.5   # planted extremes
  v[15000L] <- 60.25
  raw_ts <- data.frame(
    RAW_DATA_IDENTIFIER = "LOG_1_T1",
    YEAR = as.integer(format(dtv, "%Y")), MONTH = as.integer(format(dtv, "%m")),
    DAY = as.integer(format(dtv, "%d")), `TIME (24H)` = format(dtv, "%H:%M:%S"),
    T1 = v, check.names = FALSE, stringsAsFactors = FALSE)
  cols <- .resolve_ts_columns(raw_ts)
  frows <- c(50L, 6000L, 15000L)
  per_row <- data.frame(
    rdi = "LOG_1_T1", sensor_col = "T1", row = frows, value = v[frows],
    flag_code = c("TEMP_SPIKE_SUSPECTED", "TEMP_RANGE_UNUSUAL", "TEMP_RANGE_UNUSUAL"),
    note = "", stringsAsFactors = FALSE)
  td <- tempfile(); dir.create(td)
  info <- .render_flagged_ts_plot("LOG_1_T1", "T1", raw_ts, cols, per_row, td)
  expect_false(is.null(info))

  # The background line is decimated...
  line <- info$ggplot$data
  expect_lte(nrow(line), .TS_PLOT_SAMPLE_CAP + 2L)
  # ...but still spans the true value range and both time endpoints.
  expect_equal(min(line$.v), -50.5)
  expect_equal(max(line$.v), 60.25)
  expect_equal(range(line$.dt), range(dtv))

  # Every flagged row is still drawn as a point (decimation cannot drop a flag).
  pts <- NULL
  for (ly in info$ggplot$layers)
    if (inherits(ly$geom, "GeomPoint")) pts <- ly$data
  expect_false(is.null(pts))
  expect_identical(nrow(pts), length(frows))
})

test_that("log/size helpers behave", {
  expect_identical(.app_tail_log(NULL), character(0))
  expect_identical(.app_tail_log(tempfile()), character(0))  # missing file
  f <- tempfile(); writeLines(c("a", "[validate] rows", "b", "[validate] geo"), f)
  expect_identical(.app_tail_log(f, 2), c("b", "[validate] geo"))
  expect_match(.app_current_step(readLines(f)), "\\[validate\\] geo")
  expect_null(.app_current_step(character(0)))
  expect_null(.app_current_step(c("PHASE: EXPORT", "no validate marker")))
  expect_match(.app_fmt_mb(1.5 * 1024^2), "1.5 MB")
})

test_that(".app_build_error_report carries context, log, and no data", {
  info <- data.frame(name = c("Study.xlsx", "People_Study.csv"),
                     size = c(13001318, 681), stringsAsFactors = FALSE)
  rep <- .app_build_error_report(
    reference = "ERR-20260810-101112", mebr_version = "0.9.45",
    generated = "2026-08-10 10:11:12",
    env_info = "R version 4.4.1 (2024-06-14)\nplatform x86_64-w64-mingw32",
    input_info = info, sub_id = "Study",
    roles = c(Study.xlsx = "workbook"), mode = "validate",
    error = "the worker stopped before returning a result",
    log = c("[load] reading files", "[validate] geolocation"))
  txt <- paste(rep, collapse = "\n")
  expect_match(txt, "MDB submission check - error report", fixed = TRUE)
  expect_match(txt, "ERR-20260810-101112")          # quotable reference
  expect_match(txt, "mebr: 0.9.45")
  expect_match(txt, "R version 4.4.1")              # environment captured
  expect_match(txt, "Study.xlsx \\(12.4 MB\\)")      # input shape (name + size)
  expect_match(txt, "\\[validate\\] geolocation")    # run log included
  expect_match(txt, "worker stopped")               # failure condition
  # Empty inputs degrade gracefully.
  bare <- .app_build_error_report("ERR-x", "0.9.45", "now")
  expect_match(paste(bare, collapse = "\n"), "no files recorded")
})

test_that(".app_stage_timings_lines computes per-stage durations across check+build", {
  # validate ran stages 1-3 (ended at t=100), build ran 4-6 (ended at t=250).
  starts <- list("1" = 0, "2" = 10, "3" = 40, "4" = 200, "5" = 210, "6" = 240)
  ends   <- list(validate = 100, generate = 250)
  ls <- .app_stage_timings_lines(starts, ends)
  expect_true(any(grepl("Load:\\s+10s", ls)))           # 10 - 0
  expect_true(any(grepl("Check:\\s+1m 00s", ls)))       # 100 (invocation end) - 40
  expect_true(any(grepl("Report:\\s+10s", ls)))         # 250 (invocation end) - 240
  expect_identical(.app_stage_timings_lines(NULL, NULL), character(0))
})

test_that("memory telemetry formats and reports peak usage", {
  expect_identical(.app_fmt_gb(15.3 * 1024^3), "15.3 GB")
  expect_true(is.na(.app_fmt_gb(NA)))
  expect_true(is.na(.app_fmt_gb(NULL)))

  expect_null(.app_memory_line(NA_real_))                       # nothing measured
  expect_identical(.app_memory_line(8 * 1024^3), "Peak worker memory: 8.0 GB")
  expect_identical(.app_memory_line(14.2 * 1024^3, 16 * 1024^3),
                   "Peak worker memory: 14.2 GB of 16.0 GB system RAM")

  # The peak lands in the error report's Memory section.
  rep <- .app_build_error_report(
    "ERR-x", "0.9.45", "now",
    memory = .app_memory_line(14.2 * 1024^3, 16 * 1024^3))
  txt <- paste(rep, collapse = "\n")
  expect_match(txt, "== Memory ==")
  expect_match(txt, "14.2 GB of 16.0 GB")
})

test_that(".app_watchdog_message trips only past the ceiling", {
  expect_null(.app_watchdog_message(5 * 60, 30))          # well within
  expect_null(.app_watchdog_message(30 * 60, 30))         # exactly at limit
  expect_null(.app_watchdog_message(NA_real_, 30))        # unmeasured
  expect_null(.app_watchdog_message(99 * 60, Inf))        # disabled
  msg <- .app_watchdog_message(31 * 60, 30)               # over the limit
  expect_false(is.null(msg))
  expect_match(msg, "stopped after 30 minutes")
  expect_match(msg, "error report")
})

test_that(".render_verdict_banner shows a watchdog stop verbatim with the report", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  wd <- "The run was stopped after 30 minutes without finishing."
  h <- paste(as.character(.render_verdict_banner(list(
    mode = NULL, proc = NULL, verdicts = NULL, notice = NULL,
    error = wd, error_lead = wd, error_id = "ERR-x"))), collapse = " ")
  expect_match(h, "stopped after 30 minutes")            # shown as-is
  expect_false(grepl("valid submission", h))              # not the generic wording
  expect_match(h, "error_report")                        # report still offered
})

test_that(".app_upload_problem accepts the scheme's formats and explains rejections", {
  for (ext in c("xlsx", "ods", "csv", "txt", "parquet")) {
    expect_null(.app_upload_problem(list(name = paste0("sub.", ext), size = 10)))
  }
  expect_match(.app_upload_problem(NULL), "choose a file")
  expect_match(.app_upload_problem(list(name = "a.xlsx", size = 0)), "empty")
  expect_match(.app_upload_problem(list(name = "notes.pdf", size = 10)), "Unsupported")
  expect_match(.app_upload_problem(list(name = "big.xlsx", size = 2e6),
                                   max_bytes = 1e6), "larger than")
})

test_that(".app_upload_problem handles a multi-file upload (data.frame form)", {
  ok <- data.frame(name = c("SamplePersonF.xlsx", "TIMESERIES_SamplePersonF.parquet"),
                   size = c(1e5, 4e7), stringsAsFactors = FALSE)
  expect_null(.app_upload_problem(ok, max_bytes = 1e9))
  expect_match(.app_upload_problem(ok, max_bytes = 1e6), "larger than")   # total over limit
  bad <- data.frame(name = c("meta.xlsx", "notes.pdf"), size = c(10, 10),
                    stringsAsFactors = FALSE)
  expect_match(.app_upload_problem(bad), "Unsupported")                   # one bad member
  empt <- data.frame(name = c("a.xlsx", "b.parquet"), size = c(10, 0),
                     stringsAsFactors = FALSE)
  expect_match(.app_upload_problem(empt), "empty")                        # one empty member
})

test_that(".app_is_timeseries_cols needs RDI + a time column and no meta_id", {
  expect_true(.app_is_timeseries_cols(c("Raw_data_identifier", "Year", "clim_ts_values")))
  expect_true(.app_is_timeseries_cols(c("Raw_data_identifier", "Time (24H)")))
  # The SoilTemp template marks required columns with a trailing "*" - strip it.
  expect_true(.app_is_timeseries_cols(c("Raw_data_identifier*", "Year", "Month", "Day")))
  expect_false(.app_is_timeseries_cols(c("meta_id", "Raw_data_identifier", "Timezone")))
  expect_false(.app_is_timeseries_cols(c("Firstname", "Email")))
})

test_that(".app_detect_role classifies by multi-sheet and signature columns", {
  expect_identical(.app_detect_role(list(multi = TRUE, cols = c("Metadata", "x"))),
                   "workbook")
  expect_identical(.app_detect_role(list(multi = FALSE,
    cols = c("Raw_data_identifier", "Year", "Month", "Day", "Time (24H)", "clim_ts_values"))),
    "timeseries")
  # metadata also carries Raw_data_identifier + Timezone/Time_difference, but has
  # meta_id -> must resolve to metadata, not timeseries
  expect_identical(.app_detect_role(list(multi = FALSE,
    cols = c("meta_id", "Country_code", "Site_id", "Raw_data_identifier",
             "Timezone", "Time_difference"))), "metadata")
  expect_identical(.app_detect_role(list(multi = FALSE,
    cols = c("meta_id", "Firstname", "Lastname", "Email"))), "people")
  expect_identical(.app_detect_role(list(multi = FALSE, cols = c("foo", "bar"))),
                   "unknown")
})

test_that(".app_container_overlap_notes is left only for a sheet that looks like the role", {
  # Since v0.9.97 a sheet named for a role and given again as a file is a
  # question (which copy to use, test-sheet-copies.R), not this note.
  wb  <- list(name = "Study.xlsx", multi = TRUE,
              sheet_cols = list(Metadata = c("meta_id", "Raw_data_identifier"),
                                People = c("meta_id", "Firstname", "Lastname", "Email")))
  ppl <- list(name = "People_Study.csv", multi = FALSE)
  ts  <- list(name = "TIMESERIES_Study.parquet", multi = FALSE)
  expect_length(.app_container_overlap_notes(list(wb, ppl), c("workbook", "people")), 0L)

  # The People columns on a sheet not named People: the file is the People sheet.
  wb$sheet_cols <- stats::setNames(wb$sheet_cols, c("Metadata", "Authors"))
  notes <- .app_container_overlap_notes(list(wb, ppl), c("workbook", "people"))
  expect_identical(notes, paste("Study.xlsx has a sheet that looks like a People sheet",
    "('Authors'), and you also uploaded People_Study.csv as People. We use",
    "People_Study.csv as your People sheet."))

  # A timeseries is never this note (it is a question, or another logger).
  expect_length(
    .app_container_overlap_notes(list(wb, ts), c("workbook", "timeseries")), 0L)

  # Two standalone files (no container) -> no note.
  expect_length(.app_container_overlap_notes(list(ppl, ts), c("people", "timeseries")), 0L)
})

test_that(".app_guess_submission_id finds a clear id or returns empty to ask", {
  expect_identical(
    .app_guess_submission_id(c("SamplePersonF.xlsx", "TIMESERIES_SamplePersonF.parquet")),
    "SamplePersonF")
  expect_identical(
    .app_guess_submission_id(c("METADATA_Demo.csv", "PEOPLE_Demo.csv", "TIMESERIES_Demo.csv")),
    "Demo")
  expect_identical(.app_guess_submission_id(c("my_metadata.xlsx", "logger_data.csv")), "")
})

test_that(".app_role_filename and .app_assemble_inputs produce merge-ready names", {
  expect_identical(.app_role_filename("workbook", "Demo", "xlsx"), "Demo.xlsx")
  expect_identical(.app_role_filename("timeseries", "Demo", "csv"), "TIMESERIES_Demo.csv")
  expect_identical(.app_role_filename("people", "Demo", "csv"), "PEOPLE_Demo.csv")
  s1 <- tempfile(fileext = ".xlsx"); writeLines("x", s1)
  s2 <- tempfile(fileext = ".csv");  writeLines("y", s2)
  d <- tempfile(); dir.create(d)
  out <- .app_assemble_inputs(c("meta.xlsx", "ts.csv"), c(s1, s2),
                              c("workbook", "timeseries"), "Demo", d)
  expect_setequal(basename(out), c("Demo.xlsx", "TIMESERIES_Demo.csv"))
  expect_true(all(file.exists(out)))
})

test_that(".app_sanitize_id / .app_valid_id / .app_split_problem guard a split", {
  expect_identical(.app_sanitize_id("  Sample Person! "), "Sample_Person")
  expect_identical(.app_sanitize_id("__weird--"), "weird")
  expect_true(.app_valid_id("Site1"))
  expect_true(.app_valid_id("Sample_Person-2"))
  expect_false(.app_valid_id(""))
  expect_false(.app_valid_id("_leading"))
  expect_null(.app_split_problem(c("m.xlsx", "t.csv"), c("workbook", "timeseries"), "Demo"))
  expect_match(.app_split_problem(c("m.xlsx", "t.csv"), c("workbook", "timeseries"), ""),
               "enter a submission name")
  expect_match(.app_split_problem(c("m.xlsx", "t.csv"), c("workbook", "timeseries"), "",
                                  raw_name = "!!!"), "letters, numbers")
  expect_match(.app_split_problem(c("m.xlsx", "t.csv"), c("workbook", "unknown"), "Demo"),
               "role for every file")
  expect_match(.app_split_problem(c("a.csv", "b.csv"), c("timeseries", "timeseries"), "Demo"),
               "single file")
})

test_that(".app_name_problem (every upload) and .app_roles_problem (split) split cleanly", {
  expect_null(.app_name_problem("Demo"))
  expect_match(.app_name_problem(""), "enter a submission name")
  expect_match(.app_name_problem("", raw_name = "!!!"), "letters, numbers")
  expect_null(.app_roles_problem(c("workbook", "timeseries")))
  expect_match(.app_roles_problem(c("metadata", "unknown")), "role for every file")
  expect_match(.app_roles_problem(c("timeseries", "timeseries")), "single file")
})

test_that(".app_role_mismatch_note warns only on a real mislabel", {
  expect_match(.app_role_mismatch_note("f.csv", "metadata", "timeseries"),
               "looks like a Metadata")
  expect_match(.app_role_mismatch_note("f.csv", "timeseries", "metadata"),
               "looks like a Time-series")
  expect_null(.app_role_mismatch_note("f", "metadata", "metadata"))  # agree
  expect_null(.app_role_mismatch_note("f", "unknown", "timeseries")) # can't tell
  expect_null(.app_role_mismatch_note("f", "metadata", ""))          # no role yet
})

test_that(".render_flags_accordion groups by sheet, collapsed, joins the glossary", {
  skip_if_not_installed("shiny")
  fl <- data.frame(sheet = c("Metadata", "People"),
                   severity = c("Critical", "Minor"),
                   flag_code = c("TS_TIME_MISSING", "NOT_A_REAL_CODE"),
                   column = c("Time", "Email"), stringsAsFactors = FALSE)
  h <- paste(as.character(.render_flags_accordion(fl)), collapse = " ")
  expect_match(h, "fgroup")                        # grouped by sheet
  expect_false(grepl("<details[^>]*open", h))      # every section starts collapsed
  expect_match(h, "How to fix")                   # glossary suggestion surfaced
  expect_match(h, "Example")                      # worked example (TS_TIME_MISSING)
  expect_match(h, "There is a finding in this column")  # fallback for unknown code
  shown <- gsub("<[^>]+>", " ", h)                 # the text, not the class names
  expect_false(grepl("validat|annotated|\\bissue", shown, ignore.case = TRUE))
  expect_match(paste(as.character(.render_flags_accordion(NULL)), collapse = " "),
               "No findings")
})

test_that(".app_findings_empty_message adapts to the run state", {
  expect_match(.app_findings_empty_message(proc = TRUE, verdicts = NULL), "Checking")
  expect_match(.app_findings_empty_message(NULL, NULL), "Check your submission")
  expect_match(.app_findings_empty_message(NULL, c(x = "REJECTED")),
               "could not be processed")
  expect_match(.app_findings_empty_message(NULL, c(x = "PASS")),
               "No findings for this submission")
  # A rejected verdict wins even mixed with others (worst-verdict).
  expect_match(.app_findings_empty_message(NULL, c(a = "PASS", b = "REJECTED")),
               "could not be processed")
})

test_that("a geolocation flag points at the Geolocation tab in the overview", {
  skip_if_not_installed("shiny")
  fl <- data.frame(sheet = "METADATA", severity = "Major",
                   flag_code = "GEO_LATLON_SWAP", column = "Latitude/Longitude",
                   stringsAsFactors = FALSE)
  h <- paste(as.character(.render_flags_accordion(fl)), collapse = " ")
  # The pointer is a clickable link that switches to the Locations tab.
  expect_match(h, "see the")
  expect_match(h, "mebr-geo-link")
  expect_match(h, "Locations tab</a>")
  # a non-geo flag gets no such pointer
  fl2 <- data.frame(sheet = "PEOPLE", severity = "Minor",
                    flag_code = "NO_CONTACTABLE_EMAIL", column = "Email",
                    stringsAsFactors = FALSE)
  expect_false(grepl("Locations tab",
    paste(as.character(.render_flags_accordion(fl2)), collapse = " ")))
})

test_that("the geo advisory links to the Geolocation tab", {
  skip_if_not_installed("shiny")
  fl <- data.frame(sheet = "METADATA", severity = "Major",
                   flag_code = "GEO_LATLON_SWAP", column = "Latitude/Longitude",
                   stringsAsFactors = FALSE)
  h <- paste(as.character(.app_geo_advisory(fl)), collapse = " ")
  expect_match(h, "mebr-geo-link")
  expect_match(h, "Locations tab</a>")
})

test_that(".app_site_coords drops the WGS84 columns when reproject = FALSE", {
  # Coordinates declared in a projected CRS whose values are far too large
  # because a decimal separator was dropped (e.g., 528252149 under EPSG 25832,
  # where it is an easting in metres). Reprojected to WGS84 they would give
  # blanks or nonsense, so with reproject = FALSE .app_site_coords returns them
  # as submitted, without the WGS84 columns. The panel on the Locations tab that
  # offers to restore the decimal shows this table as "Coordinates as
  # submitted".
  skip_if_not_installed("sf")
  md <- data.frame(SITE_ID = "s1", LATITUDE = 5282521.49, LONGITUDE = 528252149,
                   EPSG = 25832L, COUNTRY_CODE = "DE", stringsAsFactors = FALSE)
  asis <- .app_site_coords(md, reproject = FALSE)
  expect_false(any(grepl("WGS84", names(asis))))
  expect_true(all(c("Latitude", "Longitude") %in% names(asis)))
})

test_that("the decimal-restore UI carries the confirm control and preview map", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("sf")
  skip_if_not_installed("rnaturalearth")
  skip_if_not_installed("leaflet")
  skip_if_not_installed("DT")
  # Three sites in EPSG 25832: one correct, one with an extra digit (52743577
  # for 5274357.7), one with two (528252149 for 5282521.49). The test checks the
  # restore panel (.app_geo_decimal_restore_ui): confirm button, map, Review tab
  # link, table as submitted, and a note instead of the button once confirmed.
  md <- data.frame(
    SITE_ID = paste0("s", 1:3),
    LATITUDE  = c(5277180, 52743577, 528252149),
    LONGITUDE = c(795832,  7886348,  78842731),
    EPSG = 25832L, COUNTRY_CODE = "DE", stringsAsFactors = FALSE)
  ui <- .app_geo_decimal_restore_ui(md)
  skip_if(is.null(ui), "no country polygon available offline")
  h <- paste(as.character(ui), collapse = " ")
  # A single confirm control (no picker) is on the Locations tab. It sets up the
  # choice and routes to the Review tab, where it is applied together with any
  # other pending confirmations in one re-check (so the Critical case is
  # resolved from a FAIL).
  expect_match(h, "apply_decimal_restore")
  expect_match(h, "restored coordinates")   # the stage-and-route button label
  expect_match(h, "the Review tab")         # routes there to apply, by its name
  expect_false(grepl("Verify checklist", h, fixed = TRUE))
  expect_match(h, "map_restore")            # one confirmation map, not a picker
  # Once staged, the panel reflects the choice instead of re-offering the button.
  staged_h <- paste(as.character(.app_geo_decimal_restore_ui(md, staged = TRUE)),
                    collapse = " ")
  expect_match(staged_h, "You've chosen to restore")
  expect_match(staged_h, "Review tab</a>", fixed = TRUE)
  expect_false(grepl("Verify checklist", staged_h, fixed = TRUE))
  expect_false(grepl("apply_decimal_restore", staged_h))
  expect_match(h, "tbl_sites_asis")         # coordinates as submitted
  expect_false(grepl("geo_interp_choice", h))
})

test_that("a levels violation shows the submitted and allowed values in Findings", {
  # Allowed values from the packaged schema; offending values from the worker's
  # levels_info, looked up by (sheet, canonical column).
  expect_identical(mebr:::.app_allowed_values("METADATA", "EXPERIMENTAL_MANIPULATION"),
                   c("YES", "NO"))
  expect_null(mebr:::.app_allowed_values("METADATA", "NOT_A_COLUMN"))
  li <- data.frame(sheet = "METADATA", column = "EXPERIMENTAL_MANIPULATION",
                   submitted = "Maybe, Perhaps", stringsAsFactors = FALSE)
  expect_identical(mebr:::.app_levels_offenders(li, "METADATA", "Experimental_manipulation"),
                   c("Maybe", "Perhaps"))
  expect_null(mebr:::.app_levels_offenders(li, "METADATA", "OTHER_COL"))
  off <- mebr:::.app_levels_offenders(li, "METADATA", "EXPERIMENTAL_MANIPULATION")
  row <- .flag_row("METADATA", "EXPERIMENTAL_MANIPULATION", "Critical",
                   "SCHEMA_LEVELS_VIOLATION", offenders = off)
  h <- paste(as.character(row), collapse = " ")
  expect_match(h, "Allowed values")     # the disclosure summary
  expect_match(h, "You submitted")      # the offending values line
  expect_match(h, "Maybe")
  expect_match(h, "YES")                # a permitted value
  # A long vocabulary is capped, not dumped in full.
  hc <- paste(as.character(.flag_row("METADATA", "COUNTRY_CODE", "Critical",
    "SCHEMA_LEVELS_VIOLATION")), collapse = " ")
  expect_match(hc, "in total")          # "… (249 allowed in total)"
  # A non-levels flag gets no such disclosure.
  h2 <- paste(as.character(.flag_row("METADATA", "LATITUDE", "Major",
    "GEO_COUNTRY_MISMATCH")), collapse = " ")
  expect_false(grepl("Allowed values", h2))
})

test_that("a supported finding shows a 'What we found' context, matched by canonical sheet", {
  fc <- data.frame(
    sheet    = c("Metadata", "People"),
    code     = c("SOIL_MOISTURE_UNIT_SUSPICIOUS", "SCHEMA_EMAIL_INVALID"),
    n        = c(3L, 1L),
    examples = c(paste(c("UNIT='%' looks like m3/m3", "second example"),
                       collapse = mebr:::.CTX_SEP),
                 "bad@"),
    stringsAsFactors = FALSE)
  # Matched on the CANONICAL sheet: the finding's sheet is METADATA, context's is Metadata.
  m <- mebr:::.app_flag_context(fc, "METADATA", "SOIL_MOISTURE_UNIT_SUSPICIOUS")
  expect_false(is.null(m))
  expect_identical(m$n, 3L)
  expect_identical(length(m$examples), 2L)     # 2 shown, n=3 -> "and 1 more"
  html <- paste(as.character(mebr:::.app_context_expander(m)), collapse = " ")
  expect_match(html, "What we found")
  expect_match(html, "and 1 more")
  # The email offenders row matches on the People sheet.
  e <- mebr:::.app_flag_context(fc, "PEOPLE", "SCHEMA_EMAIL_INVALID")
  expect_identical(e$examples, "bad@")
  # A flag with no context row -> NULL (no expander).
  expect_null(mebr:::.app_flag_context(fc, "METADATA", "SCHEMA_TYPE_MISMATCH"))
  # And the whole row renders the context for a supported code.
  row <- paste(as.character(.flag_row("PEOPLE", "EMAIL", "Critical",
    "SCHEMA_EMAIL_INVALID", context = e)), collapse = " ")
  expect_match(row, "What we found")
  expect_match(row, "bad@")
})

test_that("mdb_flag_glossary returns the table and writes files", {
  g <- mdb_flag_glossary()
  expect_true(is.data.frame(g) && nrow(g) > 0)
  expect_identical(names(g),
                   c("Flag code", "Severity", "Where it appears",
                     "What it means", "How to fix", "Example"))
  csv <- tempfile(fileext = ".csv")
  expect_message(mdb_flag_glossary(csv), "Wrote")
  expect_true(file.exists(csv))
  expect_error(mdb_flag_glossary(tempfile(fileext = ".txt")), "xlsx or .csv")
})

test_that("mdb_flag_glossary comments = TRUE adds an empty Comments column", {
  g <- mdb_flag_glossary(comments = TRUE)
  expect_identical(names(g),
                   c("Flag code", "Severity", "Where it appears",
                     "What it means", "How to fix", "Example", "Comments"))
  expect_true(all(g$Comments == ""))
  # Default stays a clean 6-column reference (no Comments column).
  expect_false("Comments" %in% names(mdb_flag_glossary()))
  # The styled .xlsx writer runs end to end with the note + Comments column.
  skip_if_not_installed("openxlsx")
  xlsx <- tempfile(fileext = ".xlsx")
  expect_message(mdb_flag_glossary(xlsx, comments = TRUE), "Wrote")
  expect_true(file.exists(xlsx))
})

test_that("every flag code has a location and a worked example", {
  # .FLAG_LOCATIONS and .FLAG_EXAMPLES are parallel lookup maps to the
  # authoritative .FLAG_GLOSSARY. A new flag added without an entry in both
  # would give readers an empty "Where it appears" / "Example" cell; this
  # guard keeps all three in sync (all three are in flags.R).
  codes <- names(.FLAG_GLOSSARY)
  expect_length(setdiff(codes, names(.FLAG_LOCATIONS)), 0L)
  # Every code has an example too.
  expect_length(setdiff(codes, names(.FLAG_EXAMPLES)), 0L)
  # No stray entries pointing at codes that no longer exist.
  expect_length(setdiff(names(.FLAG_LOCATIONS), codes), 0L)
  expect_length(setdiff(names(.FLAG_EXAMPLES),  codes), 0L)
  # Every value is a non-empty single string.
  expect_true(all(nzchar(unlist(.FLAG_LOCATIONS))))
  expect_true(all(nzchar(unlist(.FLAG_EXAMPLES))))
})

test_that("flag_glossary_df carries a populated location column", {
  # The submitter per-dataset 'Flag glossary' tab and the batch master are
  # both built from flag_glossary_df(); its `location` column is what renders
  # "Where it appears" for them (see .add_glossary_sheet in flags.R).
  d <- flag_glossary_df()
  expect_true("location" %in% names(d))
  expect_true(all(nzchar(d$location)))
})

test_that("glossary curator-facing text avoids em-dashes", {
  # House style: no em-dashes in submitter-facing or glossary text.
  txt <- c(unlist(.FLAG_LOCATIONS), unlist(.FLAG_EXAMPLES))
  expect_false(any(grepl("—", txt)))
})

test_that("schema flag severities in the glossary match columns_v3.xlsx", {
  # The SCHEMA_* value-check flags carry the Level of the column they fire on,
  # so their glossary `severity` should list exactly the tiers that column set
  # can take. These tiers are hand-written literals in .FLAG_GLOSSARY; this test
  # recomputes them from the schema (columns_v3.xlsx via parse_schema) so any
  # future Level edit that drifts from the glossary fails here instead of
  # silently giving the glossary a wrong severity.
  skip_if_not_installed("readxl")
  schema_path <- system.file("extdata/columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(schema_path) || !file.exists(schema_path),
          "columns_v3.xlsx not found")

  sch <- parse_schema(schema_path)
  recs <- do.call(rbind, lapply(sch$rules, function(rs) {
    if (!length(rs)) return(NULL)
    data.frame(
      type = vapply(rs, function(x) x$type,     character(1)),
      sev  = vapply(rs, function(x) x$severity, character(1)),
      stringsAsFactors = FALSE)
  }))

  # Worst-first canonical tier string ("CRITICAL/MAJOR/MINOR") from a severity set.
  order_levels <- c("CRITICAL", "MAJOR", "MINOR")
  as_tier_string <- function(sevs) {
    paste(intersect(order_levels, unique(sevs)), collapse = "/")
  }

  # Value-check families: severity = the emitting column's Level, grouped by the
  # glossary code that schema_<type> renames to (.SCHEMA_FLAG_TO_GLOSSARY).
  recs$glossary <- unname(
    .SCHEMA_FLAG_TO_GLOSSARY[paste0("schema_", tolower(recs$type))])
  per_type <- recs[!is.na(recs$glossary), , drop = FALSE]
  expected <- vapply(split(per_type$sev, per_type$glossary),
                     as_tier_string, character(1))

  # Structural flags: a whole column empty or missing inherits the Level of
  # whichever column it is, so their tier set is every Level the schema uses.
  all_tiers <- as_tier_string(recs$sev)
  expected["SCHEMA_EMPTY_COLUMN"]   <- all_tiers
  expected["SCHEMA_MISSING_COLUMN"] <- all_tiers

  for (code in names(expected)) {
    expect_identical(
      .FLAG_GLOSSARY[[code]]$severity, unname(expected[[code]]),
      info = sprintf("%s: glossary=%s vs schema=%s", code,
                     .FLAG_GLOSSARY[[code]]$severity, expected[[code]]))
  }
})

test_that("columns_v3.xlsx schema is unchanged (change-detection tripwire)", {
  # A fingerprint of the parsed schema: per rule, its sheet, column, validation
  # type, severity, numeric bounds and sorted allowed-value list. It moves
  # whenever columns_v3.xlsx changes in a way that affects validation (a column
  # added / removed / renamed, a type or Level flipped, a range or an
  # allowed-value list edited). Purpose: an accidental edit or overwrite of the
  # schema asset fails the suite loudly, instead of silently changing how every
  # submission is judged and drifting the flag glossary out of sync.
  #
  # If this fails and the change was INTENTIONAL: re-verify the flag glossary
  # (severities are cross-checked by the test above; also review the
  # descriptions and "Where it appears" text for any new / renamed / removed
  # column), then set EXPECTED_SCHEMA_MD5 to the value in the failure message.
  skip_if_not_installed("readxl")
  schema_path <- system.file("extdata/columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(schema_path) || !file.exists(schema_path),
          "columns_v3.xlsx not found")

  # Locale-independent (radix) fingerprint - see the sorting note below. Set
  # when columns_v3.xlsx was cut from v2.
  EXPECTED_SCHEMA_MD5 <- "79d0b49e6d49906dfcb53294b26feeb0"

  # Pin the reference year so the dynamic YEAR upper bound does not drift the
  # hash across calendar years (it is injected at parse time, not read from
  # the file).
  old <- options(mdb.reference_year = 2000L)
  on.exit(options(old), add = TRUE)

  # Every sort here uses method = "radix", which orders by byte value, as the C
  # locale does, whatever the session's collation. Plain sort() uses LC_COLLATE,
  # so the same unchanged schema fingerprints differently per platform: with
  # plain sort(), columns_v3.xlsx gave df36c048... in the C locale, c9c1b2c5...
  # under en_US.UTF-8 and a third hash on Windows. Without radix, the tripwire
  # would fire on every machine whose collation differs from the one that set
  # EXPECTED_SCHEMA_MD5 (above), which trains everyone to bump it and defeats
  # the point of having it.
  sch <- parse_schema(schema_path)
  lines <- character(0)
  for (sheet in sort(names(sch$rules), method = "radix")) {
    rs <- sch$rules[[sheet]]
    if (!length(rs)) next
    for (col in sort(names(rs), method = "radix")) {
      r <- rs[[col]]
      lines <- c(lines, paste(sheet, col, r$type, r$severity,
                              format(r$min), format(r$max),
                              paste(sort(r$values, method = "radix"),
                                    collapse = ","), sep = "|"))
    }
  }
  body <- paste(sort(lines, method = "radix"), collapse = "\n")
  tf <- tempfile(); on.exit(unlink(tf), add = TRUE)
  writeLines(body, tf, useBytes = TRUE)
  got <- unname(tools::md5sum(tf))

  expect_identical(
    got, EXPECTED_SCHEMA_MD5,
    info = paste0("columns_v3.xlsx changed (", length(lines),
                  " rules parsed). If intentional, re-verify the glossary and ",
                  "set EXPECTED_SCHEMA_MD5 to: ", got))
})

test_that(".simple_dt passes NULL through and wraps a data frame", {
  skip_if_not_installed("DT")
  expect_null(.simple_dt(NULL))
  expect_s3_class(.simple_dt(data.frame(a = 1:3)), "datatables")
})

test_that(".render_verdict_banner routes checking / notice / error / verdict", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  txt <- function(x) paste(as.character(x), collapse = " ")

  chk <- txt(.render_verdict_banner(list(mode = "validate", proc = TRUE,
                                         run_start = Sys.time() - 40)))
  expect_match(chk, "Checking your submission")
  expect_match(chk, 'id="cancel"')        # Cancel lives in the banner now
  expect_match(chk, "disabled")           # a disabled spinner button in the action slot
  expect_false(grepl("Elapsed", chk))     # elapsed lives in the Progress window, not here

  n <- txt(.render_verdict_banner(list(mode = NULL, proc = NULL, verdicts = NULL,
                                       notice = "Please upload an .xlsx file",
                                       error = NULL)))
  expect_match(n, "Please upload an .xlsx file")

  e <- txt(.render_verdict_banner(list(mode = NULL, proc = NULL, verdicts = NULL,
                                       notice = NULL,
                                       error = "Error: object 'z' not found")))
  expect_match(e, "Something went wrong")
  expect_match(e, "Show technical details")
  expect_match(e, "object 'z' not found")            # kept, but tucked away

  # A verdict renders the tinted banner with severity chips.
  fl <- data.frame(severity = c("Critical", "Minor"), flag_code = c("a", "b"),
                   stringsAsFactors = FALSE)
  rej <- txt(.render_verdict_banner(list(mode = NULL, proc = NULL,
                                         verdicts = c(x = "REJECTED"), flags = fl)))
  expect_match(rej, "b-rejected")
  expect_match(rej, "1 Critical")

  # No verdict yet -> the first-use welcome panel.
  idle <- txt(.render_verdict_banner(list(mode = NULL, proc = NULL, verdicts = NULL)))
  expect_match(idle, "Check your submission")

  # Once a build has produced files, the hero reads as "ready to download".
  pkg <- txt(.render_verdict_banner(list(mode = NULL, proc = NULL,
                                         verdicts = c(x = "PASS"), dl_kind = "package")))
  expect_match(pkg, "submission package is ready")
  expect_false(grepl("Ready to package and send", pkg))
  rev <- txt(.render_verdict_banner(list(mode = NULL, proc = NULL,
                                         verdicts = c(x = "FAIL"), dl_kind = "revision")))
  expect_match(rev, "report and workbook are ready")
  expect_match(rev, "review workbook highlights")
  expect_false(grepl("annotated|re-check", rev))
})

test_that(".banner_action shapes the side action by verdict, downloads, build state", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  txt <- function(x) paste(as.character(x), collapse = " ")

  pass <- txt(.banner_action(list(dl_kind = NULL, mode = NULL,
                                  verdicts = c(x = "PASS"), build_note = NULL)))
  expect_match(pass, "Build submission package")

  fail <- txt(.banner_action(list(dl_kind = NULL, mode = NULL,
                                  verdicts = c(x = "FAIL"), build_note = NULL)))
  expect_match(fail, "Build report and workbook")
  expect_match(fail, "a PDF report and a review workbook")
  expect_false(grepl("Generate|&amp;|annotated|spreadsheet", fail))

  pkg <- txt(.banner_action(list(dl_kind = "package", verdicts = c(x = "PASS"))))
  expect_match(pkg, "Download submission package")
  expect_match(pkg, "build_back")                     # a way back to the build choices
  expect_match(pkg, "Back to build options")          # PASS names the choices behind it

  rev <- txt(.banner_action(list(dl_kind = "revision", verdicts = c(x = "FAIL"))))
  expect_match(rev, "Download report and workbook")
  expect_match(rev, "build_back")                     # back offered on a revision too
  expect_match(rev, "Back to the result")             # FAIL has no build choice behind it

  retry <- txt(.banner_action(list(dl_kind = NULL, mode = NULL,
                                   verdicts = c(x = "PASS"),
                                   build_note = "could not produce the files")))
  expect_match(retry, "Try again")

  building <- txt(.banner_action(list(dl_kind = NULL, mode = "generate", proc = TRUE,
                                      verdicts = c(x = "PASS"), run_start = Sys.time() - 70)))
  expect_match(building, "Building")
  expect_match(building, 'id="cancel"')   # Cancel available during a build too

  expect_null(.banner_action(list(dl_kind = NULL, mode = NULL,
                                  verdicts = character(0))))  # nothing to show
})

test_that(".app_geo_adjustments_table summarises corrections; NULL when none", {
  gt <- data.frame(stage = "normalise_longitude", original = "-212.7",
                   canonical = "147.3", n_affected = 3L, note = "",
                   stringsAsFactors = FALSE)
  h <- paste(as.character(.app_geo_adjustments_table(gt)), collapse = " ")
  expect_match(h, "Adjustments we made")
  expect_match(h, "Wrapped a longitude")
  expect_match(h, "147.3")
  expect_null(.app_geo_adjustments_table(gt[0, ]))
})

test_that(".app_change_table tags only the column that changed as [adjusted]", {
  sub <- data.frame(SITE_ID = c("A", "B"), LATITUDE = c(42, 43),
                    LONGITUDE = c(-212.7, -211), stringsAsFactors = FALSE)
  cln <- data.frame(SITE_ID = c("A", "B"), LATITUDE = c(42, 43),
                    LONGITUDE = c(147.3, 149), stringsAsFactors = FALSE)
  nm <- names(.app_change_table(sub, cln))
  expect_true("Longitude [adjusted]" %in% nm)
  expect_true("Latitude (as processed)" %in% nm)
})

test_that(".app_geo_build_case offers crs_wgs84 for degree values under a projected EPSG", {
  fl <- data.frame(flag_code = "GEO_CRS_MISMATCH", severity = "Major",
                   stringsAsFactors = FALSE)
  expect_identical(.app_geo_build_case(fl,
    data.frame(LATITUDE = c(45.1, 46.2), LONGITUDE = c(7.1, 8.2), EPSG = 3857L)),
    "crs_wgs84")
  # non-degree values (genuinely projected) -> not the confident fix
  expect_false(identical(.app_geo_build_case(fl,
    data.frame(LATITUDE = c(5e6, 5.1e6), LONGITUDE = c(7e5, 8e5), EPSG = 3857L)),
    "crs_wgs84"))
  # already 4326 -> nothing to offer
  expect_false(identical(.app_geo_build_case(fl,
    data.frame(LATITUDE = 45.1, LONGITUDE = 7.1, EPSG = 4326L)), "crs_wgs84"))
})

test_that(".app_geo_crs_ui renders the two-map metres-vs-degrees comparison", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("leaflet")
  md <- data.frame(SITE_ID = c("A", "B"), LATITUDE = c(43.6, 43.7),
                   LONGITUDE = c(-114.5, -114.4), EPSG = 3857L,
                   stringsAsFactors = FALSE)
  h <- paste(as.character(.app_geo_crs_ui(md)), collapse = " ")
  expect_match(h, "map_crs_metres")
  expect_match(h, "map_crs_degrees")
  expect_match(h, "Read as metres")
  expect_match(h, "Read as degrees")
  expect_match(h, "EPSG:3857")
})

test_that(".app_built_with_note names the coordinate decision from ADJUSTED flags", {
  mk <- function(code) data.frame(flag_code = code, severity = "Adjusted",
                                  stringsAsFactors = FALSE)
  expect_match(.app_built_with_note(mk("GEO_CRS_ADJUSTED")), "WGS84")
  expect_match(.app_built_with_note(mk("GEO_SWAP_ADJUSTED")), "swapped")
  expect_match(.app_built_with_note(mk("GEO_DECIMAL_ADJUSTED")), "decimal")
  none <- data.frame(flag_code = "X", severity = "Major", stringsAsFactors = FALSE)
  expect_match(.app_built_with_note(none), "as submitted")
})

test_that(".app_findings_howto: fix loop on a FAIL, soft note on an advisory PASS", {
  skip_if_not_installed("shiny")
  fail <- data.frame(severity = c("Critical", "Major"), flag_code = c("A", "B"),
                     stringsAsFactors = FALSE)
  hf <- paste(as.character(.app_findings_howto(fail)), collapse = " ")
  expect_match(hf, "How to fix your submission")
  expect_match(hf, "Correct your file and upload it again")
  expect_match(hf, "does not carry the time-series")   # honest about the workbook
  expect_match(hf, "their plots are on the Timeseries findings tab")   # where the plots are
  expect_match(hf, "button at the top of this page")   # a place they can see
  expect_false(grepl("annotated|result banner|issues", hf))
  # a PASS (no Critical) with advisories -> a SOFT note, not the fix loop
  pass <- data.frame(severity = c("Major", "Minor"), flag_code = c("A", "B"),
                     stringsAsFactors = FALSE)
  hp <- paste(as.character(.app_findings_howto(pass)), collapse = " ")
  expect_match(hp, "advisory")
  expect_match(hp, "nothing here blocks")
  expect_match(hp, "The report and workbook cover them too")
  expect_false(grepl("How to fix your submission", hp))
  expect_null(.app_findings_howto(NULL))
})
