# These tests cover what the app tells a submitter about coordinates: the
# sentence on what was changed (a decimal repair on degrees, a longitude wrapped
# into -180 to 180), the Locations tab banner and the confirmed answers.
#
# Apart from the repair, they cover the offer to restore the decimal separator
# of projected coordinates (in metres).

# A coordinate-change log as the worker hands it to the app (rv$geo_transforms):
# the decimal repair writes one row per Metadata row it changes.
.repair_rows <- function(was, now, n = 1L)
  data.frame(stage = "repair_coordinates", n_affected = n, original = was,
             canonical = now,
             note = "Corrected the coordinate to a location inside the declared country (AR).",
             stringsAsFactors = FALSE)

test_that("the coordinate sentence is said once per change, naming what changed", {
  # Two sensors at one site, so the decimal repair (the repair_coordinates step,
  # whose log rows .repair_rows above builds in the shape the app receives)
  # logged two identical rows, one per Metadata row it changed. It put back the
  # decimal point and the minus signs. The sentence says this once, "on 2 rows",
  # and names both changes.
  tr <- .repair_rows(rep("(41234567, 70487222)", 2), rep("(-41.234567, -70.487222)", 2))
  s <- .app_geo_change_sentence(tr)
  expect_identical(s, paste(
    "We put the decimal point back into your latitude and longitude and added",
    "their missing minus signs, from (41234567, 70487222) to (-41.234567, -70.487222),",
    "on 2 rows."))
  expect_identical(lengths(regmatches(s, gregexpr("We ", s, fixed = TRUE))), 1L)

  # Only the decimal point: no minus sign is claimed.
  s <- .app_geo_change_sentence(.repair_rows("(45123456, 9654321)", "(45.123456, 9.654321)"))
  expect_identical(s, paste("We put the decimal point back into your latitude and",
                            "longitude, from (45123456, 9654321) to (45.123456, 9.654321)."))
  expect_false(grepl("minus", s, fixed = TRUE))

  # One coordinate only, and the log's rounding of the other (11.65432 against
  # 11.654321) is not a change. Two kinds of change give two sentences, and a
  # kind shared by several locations gives one example rather than a sentence
  # each.
  tr <- .repair_rows(c("(47234561, 11.65432)", "(23.471, 66339)", "(24.424, 66283)",
                       "(24.312, 66957)"),
                     c("(47.234561, 11.654321)", "(23.471000, 66.339000)",
                       "(24.424000, 66.283000)", "(24.312000, 66.957000)"))
  s <- .app_geo_change_sentence(tr)
  expect_identical(s, paste(
    "We put the decimal point back into your latitude, from (47234561, 11.65432) to",
    "(47.234561, 11.654321). We put the decimal point back into the longitude of 3",
    "locations, for example from (23.471, 66339) to (23.471000, 66.339000)."))

  # Here 14 sites have 4 Metadata rows each (e.g., four sensors per site), so
  # the repair logs 56 rows. The result is one sentence that counts the sites
  # ("... of 14 locations") and gives one example, not one sentence per row.
  was <- sprintf("(-4552%04d, -7200%04d)", 1:14, 1:14)
  now <- sprintf("(-45.52%04d, -72.00%04d)", 1:14, 1:14)
  s <- .app_geo_change_sentence(.repair_rows(rep(was, each = 4), rep(now, each = 4)))
  expect_match(s, "^We put the decimal point back into the latitude and longitude of 14 locations, for example from")
  expect_identical(lengths(regmatches(s, gregexpr("We ", s, fixed = TRUE))), 1L)

  # A minus sign on one of the two: said for that one.
  s <- .app_geo_change_sentence(.repair_rows("(41234567, 70487222)", "(-41.234567, 70.487222)"))
  expect_match(s, "decimal point back into your latitude and longitude and added the missing minus sign to your latitude,",
               fixed = TRUE)

  # The longitude wrap keeps its own sentence.
  wr <- data.frame(stage = "normalise_longitude", n_affected = 3L,
                   original = "-212.6543; -212.6543; -212.6543",
                   canonical = "147.3457; 147.3457; 147.3457", stringsAsFactors = FALSE)
  expect_identical(.app_geo_change_sentence(wr),
                   "We moved your longitude from -212.6543 to 147.3457, on 3 rows.")
  expect_null(.app_geo_change_sentence(NULL))
})

# The text a tag shows, tags dropped and white space folded.
.shown_txt <- function(x) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ",
                                                         paste(as.character(x), collapse = " ")))

# Builds a plain list that stands in for the app's session state (rv, the Shiny
# reactiveValues of one session): a passing file whose coordinates the check
# repaired by putting back decimal points and minus signs, at one site with two
# Metadata rows. The only finding is GEO_DECIMAL_ADJUSTED, of severity Adjusted.
#
# Nothing is Major, but the coordinates were changed, so the Locations tab asks
# the submitter to tick that the corrected coordinates are right. Named
# arguments replace or add fields (e.g., geo_decision = "confirmed").
.decimal_repair_rv <- function(...) {
  tr <- .repair_rows(rep("(41234567, 70487222)", 2), rep("(-41.234567, -70.487222)", 2))
  md <- data.frame(SITE_ID = c("s1", "s1"), LATITUDE = -41.234567, LONGITUDE = -70.487222,
                   EPSG = 4326L, COUNTRY_CODE = "AR", stringsAsFactors = FALSE)
  utils::modifyList(list(verdicts = c(SamplePersonA = "PASS"), flags = data.frame(
    flag_code = "GEO_DECIMAL_ADJUSTED", severity = "Adjusted", stringsAsFactors = FALSE),
    meta_preview = md, geo_transforms = tr, sheet_detections = list(),
    height_detections = list(), sensor_height_convert = NULL), list(...))
}

test_that("the banner and the Locations tab say the coordinate change once", {
  skip_if_not_installed("shiny")
  rv <- .decimal_repair_rv()
  shown <- .shown_txt
  tab <- shown(.app_geo_decision_ui(rv))
  banner <- shown(.banner_action(rv, uncertain_acked = TRUE, geo_open = TRUE))
  for (h in c(tab, banner)) {
    expect_identical(lengths(regmatches(h, gregexpr("We put the decimal point back",
                                                    h, fixed = TRUE))), 1L)
    expect_match(h, "added their missing minus signs", fixed = TRUE)
  }
})

# The coordinate entries of a record, as the build hands it to the PDF.
.coord_entries <- function(rec) Filter(function(e) identical(e$topic, "Coordinates"), rec)
# The live tick as the browser leaves it: still TRUE after the decision, since
# the control is gone and Shiny keeps its last value.
.ticked <- function(id) if (identical(id, "geo_confirm")) TRUE else NULL

test_that("the record says once, truly, what was packaged for the coordinates", {
  # The submitter's tick approved the check's repair of the coordinates. The
  # record of the submitter's answers then has one coordinate entry, whose asked
  # field (what was done) is "Your coordinates were packaged with this
  # correction." This prevents the record from listing the decision twice as
  # "packaged as you submitted them".
  rec <- .app_submitter_confirmations(.decimal_repair_rv(geo_decision = "confirmed"), .ticked,
                                      geo_case = "none")
  geo <- .coord_entries(rec)
  expect_length(geo, 1L)
  expect_identical(geo[[1]]$class, "confirmed_our_change")
  expect_match(geo[[1]]$question, "added their missing minus signs", fixed = TRUE)
  expect_identical(geo[[1]]$asked, "Your coordinates were packaged with this correction.")
  expect_false(any(grepl("as you submitted|No change", unlist(geo))))

  # Here the latitude cannot be right (e.g., 95.3, which is above 90), the
  # location check flagged a possible swap (GEO_LATLON_SWAP, Major), and
  # swapping the two values brings the coordinates into range. The app calls
  # this the "swap_impossible" case, and the tick builds the file with latitude
  # and longitude swapped. The record lists the swap once, which prevents it
  # from saying both "No change" and the swap.
  fa <- data.frame(flag_code = "GEO_LATLON_SWAP", severity = "Major", stringsAsFactors = FALSE)
  rv_a <- list(verdicts = c(X = "PASS"), flags = fa, geo_decision = "confirmed",
               meta_preview = data.frame(LATITUDE = 95.3, LONGITUDE = 4.0, EPSG = 4326L),
               sheet_detections = list(), height_detections = list())
  geo <- .coord_entries(.app_submitter_confirmations(rv_a, .ticked,
           geo_case = "swap_impossible", apply_swap = TRUE))
  expect_length(geo, 1L)
  expect_identical(geo[[1]]$class, "changed_on_request")
  expect_identical(geo[[1]]$answer, "Build with the swapped coordinates")
  expect_identical(geo[[1]]$stage, "apply_geo_swap")
  expect_match(geo[[1]]$question, "out of range as submitted", fixed = TRUE)
  expect_false(any(grepl("No change", unlist(geo), fixed = TRUE)))

  # Here the file declares a projected coordinate system but the coordinates are
  # in degree range (the "crs_wgs84" case), and the submitter chose to read them
  # as degrees (WGS84, EPSG:4326). The record lists that choice once, which
  # prevents it from being listed twice. The test checks the stage name
  # apply_crs_wgs84, which names this change in the transformation log.
  rv_c <- list(verdicts = c(X = "PASS"), geo_decision = "wgs84",
               flags = data.frame(flag_code = "GEO_CRS_MISMATCH", severity = "Major"),
               sheet_detections = list(), height_detections = list())
  geo <- .coord_entries(.app_submitter_confirmations(rv_c,
           function(id) if (identical(id, "geo_choice")) "wgs84" else NULL,
           geo_case = "crs_wgs84", apply_crs4326 = TRUE))
  expect_length(geo, 1L)
  expect_identical(geo[[1]]$stage, "apply_crs_wgs84")
  # Its other answer, the system as declared.
  rv_c$geo_decision <- "as_submitted"
  geo <- .coord_entries(.app_submitter_confirmations(rv_c,
           function(id) if (identical(id, "geo_choice")) "as_submitted" else NULL,
           geo_case = "crs_wgs84"))
  expect_length(geo, 1L)
  expect_identical(geo[[1]]$answer, "Keep the coordinate system as submitted")

  # Here the coordinates fall outside the declared country (the "mismatch_only"
  # case), the check's coordinate repair changed nothing (no geo_transforms),
  # and the submitter ticked to confirm them. The record has one entry for the
  # coordinates, and "packaged as you submitted them" is correct for it, because
  # this build makes a package.
  rv_m <- list(verdicts = c(X = "PASS"), geo_decision = "confirmed",
               flags = data.frame(flag_code = "GEO_COUNTRY_MISMATCH", severity = "Major"),
               sheet_detections = list(), height_detections = list())
  geo <- .coord_entries(.app_submitter_confirmations(rv_m, .ticked, geo_case = "mismatch_only"))
  expect_length(geo, 1L)
  expect_identical(geo[[1]]$class, "confirmed_as_is")
  expect_identical(geo[[1]]$asked, "No change. Your coordinates were packaged as you submitted them.")

  # The swap either/or, each answer once.
  rv_b <- list(verdicts = c(X = "PASS"), geo_decision = "as_submitted",
               sheet_detections = list(), height_detections = list())
  get_b <- function(id) if (identical(id, "geo_choice")) "as_submitted" else NULL
  geo <- .coord_entries(.app_submitter_confirmations(rv_b, get_b, geo_case = "swap_optional"))
  expect_length(geo, 1L)
  expect_identical(geo[[1]]$answer, "Build with my coordinates as submitted")
  rv_b$geo_decision <- "swapped"
  geo <- .coord_entries(.app_submitter_confirmations(rv_b, get_b, geo_case = "swap_optional",
                                                     apply_swap = TRUE))
  expect_length(geo, 1L)
  expect_identical(geo[[1]]$stage, "apply_geo_swap")

  # A report on the data as sent applies no coordinate decision, and the record
  # says so. Here the submitter chose the swap and then built a report on the
  # data as sent. The record then has one coordinate entry, of class "scope"
  # (listed with what was built, under "What you chose to build"), which says
  # that the swap was chosen and that the report shows the coordinates as sent.
  # It is shown as a line of its own, without the "You confirmed as correct"
  # lead above it (lead = FALSE).
  geo <- .coord_entries(.app_submitter_confirmations(rv_b, get_b, review = TRUE,
                                                     geo_case = "swap_optional"))
  expect_length(geo, 1L)
  expect_identical(geo[[1]]$asked, paste(
    "You chose to build with the swapped coordinates. The report and workbook describe your",
    "data as you sent it, so they show your coordinates as you sent them."))
  expect_identical(geo[[1]]$class, "scope")
  expect_identical(geo[[1]]$answer, "Build with the swapped coordinates")
  expect_false(geo[[1]]$lead)
  # An Apply does not apply the coordinate decision either, and records no
  # coordinate entry (record_geo = FALSE): the build applies the decision and
  # records it then.
  geo <- .coord_entries(.app_submitter_confirmations(.decimal_repair_rv(geo_decision = "confirmed"),
                                                     .ticked, record_geo = FALSE))
  expect_length(geo, 0L)
  # A report-only build that keeps the submitter's applied answers (keep_answers
  # = TRUE, as after an "Apply and re-check") makes no package. So the record
  # says that the report and workbook use the approved coordinate correction,
  # and no coordinate entry says "packaged". Otherwise it would say "packaged
  # with this correction" next to its own "No package was built." (e.g., after
  # an Apply, then "Not sure, or mixed" on the sensor height unit question, then
  # "Build report and workbook").
  rec <- .app_submitter_confirmations(.decimal_repair_rv(geo_decision = "confirmed"), .ticked,
                                      geo_case = "none", review = TRUE, keep_answers = TRUE)
  geo <- .coord_entries(rec)
  expect_length(geo, 1L)
  expect_identical(geo[[1]]$class, "confirmed_our_change")
  expect_identical(geo[[1]]$asked, "Your report and workbook use this correction.")
  expect_false(any(grepl("packaged", unlist(geo), fixed = TRUE)))
  # A package build after that report replaces the entry, in the same place,
  # with the package's words.
  record <- .app_merge_confirmations(NULL, rec, build = TRUE)
  record <- .app_merge_confirmations(record, .app_submitter_confirmations(
    .decimal_repair_rv(geo_decision = "confirmed"), .ticked, geo_case = "none"), build = TRUE)
  geo <- .coord_entries(record)
  expect_length(geo, 1L)
  expect_identical(geo[[1]]$asked, "Your coordinates were packaged with this correction.")
})

test_that("an Apply after the coordinate tick leaves one entry in the built record", {
  # The record is merged step by step. The tick, an Apply for another answer
  # (licence), then the build: the coordinates appear once, as approved.
  rv <- .decimal_repair_rv(geo_decision = "confirmed")
  at_apply <- .app_submitter_confirmations(rv, .ticked,
    licence_answers = stats::setNames("CC-BY", .LICENCE_BLANK_KEY), record_geo = FALSE)
  record <- .app_merge_confirmations(NULL, at_apply)
  at_build <- .app_submitter_confirmations(rv, .ticked, geo_case = "none")
  record <- .app_merge_confirmations(record, at_build, build = TRUE)
  geo <- .coord_entries(record)
  expect_length(geo, 1L)
  expect_identical(geo[[1]]$class, "confirmed_our_change")
})

# This test covers a coordinate decision followed by a report on the data as
# sent. For the swap, the coordinate system and a tick that approved the check's
# correction, the record says what was chosen and adds the sentence in then_sent
# below: the report shows the coordinates as sent. The sentence is the same for
# each of these decisions, whatever route led to the report. "As submitted", and
# a tick on coordinates the check did not change, keep their usual "No change"
# line.
then_sent <- paste("The report and workbook describe your data as you sent it, so they show",
                   "your coordinates as you sent them.")
test_that("a coordinate decision before a report on the data as sent is recorded with what it shows", {
  skip_if_not_installed("shiny")
  as_sent <- function(rv, case) .coord_entries(.app_submitter_confirmations(rv, function(id) NULL,
    review = TRUE, keep_answers = FALSE, geo_case = case))
  # The swap, either kind.
  rv_b <- list(verdicts = c(X = "PASS"), geo_decision = "swapped")
  g <- as_sent(rv_b, "swap_optional")
  expect_identical(g[[1]]$asked, paste("You chose to build with the swapped coordinates.", then_sent))
  rv_a <- list(verdicts = c(X = "PASS"), geo_decision = "confirmed",
               flags = data.frame(flag_code = "GEO_LATLON_SWAP", severity = "Major"))
  g <- as_sent(rv_a, "swap_impossible")
  expect_identical(g[[1]]$asked, paste("You chose to build with the swapped coordinates.", then_sent))
  expect_match(g[[1]]$question, "out of range as submitted", fixed = TRUE)
  # The coordinate system.
  rv_c <- list(verdicts = c(X = "PASS"), geo_decision = "wgs84",
               flags = data.frame(flag_code = "GEO_CRS_MISMATCH", severity = "Major"))
  g <- as_sent(rv_c, "crs_wgs84")
  expect_length(g, 1L)
  expect_identical(g[[1]]$asked, paste(
    "You chose to set the coordinate system to WGS84 (degrees). The report and workbook describe",
    "your data as you sent it, so they show your coordinates as you sent them."))
  expect_identical(g[[1]]$answer, "Build as EPSG:4326 (degrees)")
  expect_identical(g[[1]]$class, "scope")
  expect_false(g[[1]]$lead)
  expect_identical(trimws(.shown_txt(shiny::tagList(.app_confirmation_lines(g)))), paste(
    "Coordinates · You chose to set the coordinate system to WGS84 (degrees).", then_sent))
  # "As submitted" and the tick on a flagged file: the report lines.
  rv_c$geo_decision <- "as_submitted"
  expect_identical(as_sent(rv_c, "crs_wgs84")[[1]]$asked,
                   "No change. Your coordinate system is kept as you submitted it.")
  rv_b$geo_decision <- "as_submitted"
  expect_identical(as_sent(rv_b, "swap_optional")[[1]]$asked,
                   "No change. Your coordinates are kept as you submitted them.")
  rv_m <- list(verdicts = c(X = "PASS"), geo_decision = "confirmed",
               flags = data.frame(flag_code = "GEO_COUNTRY_MISMATCH", severity = "Major"))
  expect_identical(as_sent(rv_m, "mismatch_only")[[1]]$asked,
                   "No change. Your coordinates are kept as you submitted them.")
  # The check's own coordinate correction is not applied to the data as sent
  # either. A tick that approved it records "You approved the correction we made
  # to your coordinates." followed by the then_sent sentence, and "as submitted"
  # gets the usual "No change" line.
  g <- as_sent(.decimal_repair_rv(geo_decision = "confirmed"), "none")
  expect_identical(g[[1]]$asked, paste("You approved the correction we made to your coordinates.",
                                       then_sent))
  expect_match(g[[1]]$question, "added their missing minus signs", fixed = TRUE)
  g <- as_sent(.decimal_repair_rv(geo_decision = "as_submitted"), "swap_optional")
  expect_identical(g[[1]]$asked, "No change. Your coordinates are kept as you submitted them.")
  # A package build after that report replaces the report's notes on what was
  # built, the coordinate note included, with what the package build applied:
  # one coordinate entry, "Swap latitude and longitude before packaging."
  record <- .app_merge_confirmations(NULL, .app_submitter_confirmations(
    list(verdicts = c(X = "PASS"), geo_decision = "swapped"), function(id) NULL,
    review = TRUE, geo_case = "swap_optional"), build = TRUE)
  record <- .app_merge_confirmations(record, .app_submitter_confirmations(
    list(verdicts = c(X = "PASS"), geo_decision = "swapped"), function(id) NULL,
    geo_case = "swap_optional", apply_swap = TRUE), build = TRUE)
  geo <- .coord_entries(record)
  expect_length(geo, 1L)
  expect_identical(geo[[1]]$asked, "Swap latitude and longitude before packaging.")
})

test_that("a failing file's report does not say the coordinates were packaged", {
  # A failing file's "Build report and workbook" is a build without review =
  # TRUE, but it makes no package. This prevents the record from saying "Swap
  # latitude and longitude before packaging." when no package was made.
  rec <- function(v, d, ...) .coord_entries(.app_submitter_confirmations(
    list(verdicts = c(X = v), geo_decision = d), function(id) NULL, ...))
  expect_identical(rec("FAIL", "swapped", geo_case = "swap_optional", apply_swap = TRUE)[[1]]$asked,
                   "Swap latitude and longitude.")
  expect_identical(rec("FAIL", "wgs84", geo_case = "crs_wgs84", apply_crs4326 = TRUE)[[1]]$asked,
                   "Set the coordinate system to WGS84.")
  expect_identical(rec("FAIL", "as_submitted", geo_case = "swap_optional")[[1]]$asked,
                   "No change. Your coordinates are kept as you submitted them.")
  g <- .coord_entries(.app_submitter_confirmations(
    .decimal_repair_rv(geo_decision = "confirmed", verdicts = c(X = "FAIL")), .ticked, geo_case = "none"))
  expect_identical(g[[1]]$asked, "Your report and workbook use this correction.")
  # A passing file's package keeps its words.
  expect_identical(rec("PASS", "swapped", geo_case = "swap_optional", apply_swap = TRUE)[[1]]$asked,
                   "Swap latitude and longitude before packaging.")
})

test_that("the Locations tab says what the coordinate tick builds", {
  skip_if_not_installed("shiny")
  # After the tick on an impossible latitude (e.g., 95.3, the "swap_impossible"
  # case), the Locations tab says "You chose: Build with latitude and longitude
  # swapped." This prevents the tab from saying "Build with your coordinates as
  # they are" while the build swaps them.
  fa <- data.frame(flag_code = "GEO_LATLON_SWAP", severity = "Major", stringsAsFactors = FALSE)
  rv_a <- list(verdicts = c(X = "PASS"), flags = fa, geo_decision = "confirmed",
               meta_preview = data.frame(LATITUDE = 95.3, LONGITUDE = 4.0, EPSG = 4326L))
  said <- .shown_txt(.app_geo_decision_ui(rv_a))
  expect_match(said, "You chose: Build with latitude and longitude swapped.", fixed = TRUE)
  # When the check's coordinate repair changed the coordinates and no swap is
  # involved, the tab says after the tick: "You chose: Build with your
  # coordinates as we corrected them."
  said <- .shown_txt(.app_geo_decision_ui(.decimal_repair_rv(geo_decision = "confirmed")))
  expect_match(said, "You chose: Build with your coordinates as we corrected them.", fixed = TRUE)
  # A flagged file whose coordinates the check also changed is not asked to
  # build them "exactly as I entered them".
  rv_m <- .decimal_repair_rv(flags = data.frame(flag_code = "GEO_COUNTRY_MISMATCH", severity = "Major"),
                    meta_preview = data.frame(LATITUDE = 4.35, LONGITUDE = 50.8, EPSG = 4326L))
  ask <- .shown_txt(.app_geo_decision_ui(rv_m))
  expect_false(grepl("exactly as I entered them", ask, fixed = TRUE))
  expect_match(ask, "One location check flagged these coordinates. We put the decimal point back",
               fixed = TRUE)
  # Without a change by the check, the tab does ask the submitter to build the
  # coordinates "exactly as I entered them".
  rv_m$geo_transforms <- NULL
  expect_match(.shown_txt(.app_geo_decision_ui(rv_m)), "exactly as I entered them", fixed = TRUE)
})

test_that("the coordinate banner does not claim a change nobody made", {
  skip_if_not_installed("shiny")
  # Here the coordinates fall outside the declared country (the "mismatch_only"
  # case), and the check's coordinate repair changed nothing (no
  # geo_transforms). The banner then only asks the submitter to confirm the
  # coordinates on the map. This prevents it from saying "We changed them so
  # they pass the checks.", so the test checks that the word "changed" is not in
  # the banner.
  mm <- data.frame(flag_code = "GEO_COUNTRY_MISMATCH", severity = "Major",
                   stringsAsFactors = FALSE)
  md <- data.frame(LATITUDE = 4.35, LONGITUDE = 50.8, EPSG = 4326L)
  rv <- list(verdicts = c(X = "PASS"), flags = mm, meta_preview = md,
             sheet_detections = list())
  expect_identical(.app_geo_build_case(mm, md), "mismatch_only")
  b <- .shown_txt(.banner_action(rv, uncertain_acked = TRUE, geo_open = TRUE))
  expect_false(grepl("changed", b, fixed = TRUE))
  # The banner does not name the check here: the line above says a location
  # check needs an answer, and the Locations tab names it.
  expect_match(b, "Confirm your coordinates. Look at them on the map before you build.",
               fixed = TRUE)
  expect_false(grepl("flagged them", b, fixed = TRUE))
  # A change the check did make is still said, with its numbers.
  b2 <- .shown_txt(.banner_action(.decimal_repair_rv(flags = mm, meta_preview = md),
                                  uncertain_acked = TRUE, geo_open = TRUE))
  expect_match(b2, "Confirm your coordinates. We put the decimal point back",
               fixed = TRUE)
  b3 <- .shown_txt(.banner_action(.decimal_repair_rv(), uncertain_acked = TRUE, geo_open = TRUE))
  expect_match(b3, "Confirm your coordinates. We put the decimal point back", fixed = TRUE)
})

test_that("a FAIL the decimal restore clears asks for the answer, not a corrected file", {
  skip_if_not_installed("shiny")
  # Projected coordinates whose decimal separator was dropped (e.g., a northing
  # of 528252149 for 5282521.49) raise two Critical findings (GEO_CRS_MISMATCH
  # and GEO_RANGE_VIOLATION). If the restored coordinates place every site, "Use
  # the restored coordinates" (Locations tab) clears both once "Apply and
  # re-check" runs on the Review tab. So the banner asks for that answer instead
  # of telling the submitter to "Correct your file and upload it again".
  #
  # The restored-coordinates preview needs the country boundary data, so the
  # test mocks it and .app_wgs84_coords.
  preview <- list(epsg = 25832L, country = "DE", country_name = "Germany",
                  n_restored = 576L, n_unresolved = 0L, n_in = 576L, n_total = 576L,
                  ex_from = 528252149, ex_to = 5282521.49)
  testthat::local_mocked_bindings(
    .app_wgs84_coords = function(md) list(looks_like_degrees = FALSE, epsg = 25832L,
                                          n_out_of_range = 0L),
    .app_decimal_restore_preview = function(md, ...) preview,
    .package = "mebr")
  rv <- list(dl_kind = NULL, proc = NULL, mode = NULL, build_note = NULL,
             verdicts = c(SamplePersonB = "FAIL"), sheet_detections = list(),
             unit_detections = list(), licence_detections = list(),
             missing_height_detections = list(), decimal_restore = FALSE,
             meta_preview = data.frame(LATITUDE = 528252149, LONGITUDE = 78842731,
                                       EPSG = 25832L, COUNTRY_CODE = "DE"),
             flags = data.frame(
               severity = c("Critical", "Critical", "Major"),
               flag_code = c("GEO_CRS_MISMATCH", "GEO_RANGE_VIOLATION",
                             "SHEET_ROLE_MISLABELLED"),
               sheet = "METADATA", column = NA_character_, stringsAsFactors = FALSE))
  expect_identical(.app_geo_build_case(rv$flags, rv$meta_preview), "decimal_restore")
  expect_identical(.app_answerable_topics(rv), "coordinates")
  b <- .shown_txt(.render_verdict_banner(rv, uncertain_acked = TRUE))
  expect_match(b, "Your answer is needed", fixed = TRUE)
  expect_match(b, "You can resolve the Critical findings by answering a question on the Review tab.",
               fixed = TRUE)
  expect_match(b, "Answer on the Review tab", fixed = TRUE)
  expect_false(grepl("Correct your file", b, fixed = TRUE))
  howto <- .shown_txt(.app_findings_howto(rv$flags, rv$verdicts,
                                          answerable = .app_answerable_topics(rv)))
  expect_match(howto, "Confirm the restored coordinates on the Review tab", fixed = TRUE)
  expect_match(howto, "the decimal separator missing from your coordinates", fixed = TRUE)
  expect_false(grepl("Correct your file", howto, fixed = TRUE))

  # With a unit question as well: two answers.
  rv2 <- rv
  rv2$unit_detections <- list(list(measurement = "TEMPERATURE"))
  rv2$flags <- rbind(rv$flags, data.frame(severity = "Critical", flag_code = "MC_UNIT_MISSING",
                                          sheet = "METADATA", column = "UNIT"))
  expect_identical(.app_answerable_topics(rv2), c("unit", "coordinates"))
  expect_match(.shown_txt(.render_verdict_banner(rv2, uncertain_acked = TRUE)),
               "Your answers are needed", fixed = TRUE)

  # Not when the restore would leave a site unplaced: that site stays flagged.
  preview$n_unresolved <- 3L
  expect_length(.app_answerable_topics(rv), 0L)
  expect_match(.shown_txt(.render_verdict_banner(rv, uncertain_acked = TRUE)),
               "Correct your file and upload it again", fixed = TRUE)
  preview$n_unresolved <- 0L
  # Nor once it is applied, nor beside a Critical it does not touch, nor on a
  # rejected file.
  expect_length(.app_answerable_topics(utils::modifyList(rv, list(decimal_restore = TRUE))), 0L)
  rv3 <- rv
  rv3$flags <- rbind(rv$flags, data.frame(severity = "Critical", flag_code = "TS_VALUE_CONFLICT",
                                          sheet = "TIMESERIES", column = NA_character_))
  expect_length(.app_answerable_topics(rv3), 0L)
  expect_length(.app_answerable_topics(utils::modifyList(rv, list(
    verdicts = c(SamplePersonB = "REJECTED")))), 0L)
})

# ---- the Locations tab: what it was built with, and the cleaning note once --------

test_that("the Locations tab after a build says what it was built with and asks for nothing", {
  # This prevents the tab from asking "These are the coordinates in your
  # submission - please confirm they place your sites where they really are"
  # after a build, when there is nothing left to confirm.
  for (p in c("shiny", "bslib", "DT", "leaflet")) skip_if_not_installed(p)
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    rv$verdicts <- c(X = "PASS")
    rv$flags <- data.frame(flag_code = character(0), severity = character(0))
    rv$meta_preview <- data.frame(META_ID = 1L, SITE_ID = "A", LATITUDE = 55.75,
                                  LONGITUDE = 37.62, EPSG = 4326, COUNTRY_CODE = "RU",
                                  stringsAsFactors = FALSE)
    rv$dl_kind <- "package"
    session$flushReact()
    got$html <- paste(unlist(output$geo_panel), collapse = " ")
    rv$flags <- data.frame(flag_code = "GEO_SWAP_ADJUSTED", severity = "Adjusted")
    session$flushReact()
    got$swapped <- paste(unlist(output$geo_panel), collapse = " ")
    session$close()
  })
  txt <- .shown_txt(got$html)
  expect_match(txt, paste("Built with: your coordinates as submitted. The map and table below",
                          "show where they place your sites."), fixed = TRUE)
  expect_false(grepl("please confirm|These are the coordinates in your submission", txt))
  expect_false(grepl(" - ", txt, fixed = TRUE))
  # The note after "Built with:" comes from what the build did; the sentence
  # after it is the same for every build.
  expect_match(.shown_txt(got$swapped), paste("latitude and longitude swapped. The map and table",
                                              "below show where they place your sites."), fixed = TRUE)
})

test_that("the coordinate question does not repeat the cleaning step's general note beside our sentence", {
  # The Locations tab describes the coordinate repair once, in the app's own
  # sentence ("We put the decimal point back ..."). The repair also writes a
  # general note to the transformation log ("Corrected the coordinate to a
  # location inside the declared country (AR), ..."), and since v0.9.99 the tab
  # leaves that note out when the app's own sentence covers the repair. The note
  # is still shown when there is no such sentence, which the second half of the
  # test checks.
  skip_if_not_installed("shiny")
  note <- "Corrected the coordinate to a location inside the declared country (AR)."
  tab <- .shown_txt(.app_geo_decision_ui(.decimal_repair_rv()))
  expect_match(tab, "We put the decimal point back", fixed = TRUE)
  expect_false(grepl("Corrected the coordinate", tab, fixed = TRUE))
  # Nothing replaces the note: the tick's label asks the submitter to check the
  # map.
  expect_false(grepl("Please confirm the adjusted locations", tab, fixed = TRUE))
  expect_match(tab, "I've checked the map below and these coordinates are right.", fixed = TRUE)
  # When the app has no sentence of its own for the repair
  # (.app_geo_change_sentence() returns NULL), the tab keeps the cleaning step's
  # note, so the card still says how the coordinates were corrected.
  tr <- .repair_rows("(41234567, 70487222)", "(-41.234567, -70.487222)")
  tr$original <- ""
  expect_null(.app_geo_change_sentence(tr))
  rv <- .decimal_repair_rv(geo_transforms = tr)
  testthat::local_mocked_bindings(.app_transforms_changed_coords = function(tr) TRUE,
                                  .package = "mebr")
  expect_match(.shown_txt(.app_geo_decision_ui(rv)), note, fixed = TRUE)
})

test_that("after a report on the coordinates as sent, the Locations tab shows no 'Adjustments we made'", {
  # That report used none of the check's corrections, and the tab says it was
  # built with the coordinates as submitted.
  for (p in c("shiny", "bslib", "DT", "leaflet")) skip_if_not_installed(p)
  got <- new.env()
  shiny::testServer(app_server, {
    p <- .decimal_repair_rv()
    for (k in names(p)) rv[[k]] <- p[[k]]
    rv$flags <- p$flags[0, , drop = FALSE]   # the report's flags: nothing adjusted
    rv$dl_kind <- "review"
    rv$built_geo_as_sent <- TRUE
    session$flushReact()
    got$as_sent <- paste(output$geo_panel$html, collapse = "")
    # A build that used the corrections keeps the card.
    rv$flags <- p$flags
    rv$built_geo_as_sent <- FALSE
    session$flushReact()
    got$corrected <- paste(output$geo_panel$html, collapse = "")
  })
  expect_false(grepl("Adjustments we made", got$as_sent, fixed = TRUE))
  expect_match(got$as_sent, "your coordinates as submitted. The map and table below", fixed = TRUE)
  expect_match(got$corrected, "Adjustments we made", fixed = TRUE)
})
