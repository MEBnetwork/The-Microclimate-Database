# Some answers on the Review tab are not applied by "Apply and re-check":
# "Centimetres" or "Not sure, or mixed" for the sensor-height unit, the tick on
# a sheet the app could not confidently identify from its columns (an uncertain
# sheet), and "These heights are correct as recorded" on a height card. An Apply
# runs the check again, the re-check draws the cards again, and a widget that is
# drawn again comes back empty. The app therefore holds these answers on rv (the
# state the app keeps for one session, a shiny::reactiveValues set up in
# app_server) and draws the cards with them. Otherwise, an answer held only by
# its widget would be lost at every Apply.
#
# Each held answer is keyed by what it is about, not by its position, because
# after a re-check another sheet or card can sit at the same position. "Metres"
# and "Millimetres" are conversions that an Apply carries out, so they are not
# held.

skip_if_not_installed("shiny")

unc_sheet <- function(sheet, named = "SPECIES_DETAILS")
  list(case = "uncertain", sheet = sheet, named = named, severity = "MINOR",
       evidence = list(by_role = list()), excerpt = NULL)

test_that("a held answer is read against the sheet or card now at its position", {
  a <- unc_sheet("Species details"); b <- unc_sheet("Extra traits")
  rv <- list(verdicts = c(X = "PASS"), sheet_detections = list(a),
             sheet_acks = mebr:::.app_sheet_ack_key(a))
  expect_true(mebr:::.app_answer(rv, "verify_ack_1"))
  # The ticked sheet moves to the second position after a re-check, and another
  # one takes the first: the tick goes with its sheet, never with the position.
  rv$sheet_detections <- list(b, a)
  expect_false(mebr:::.app_answer(rv, "verify_ack_1"))
  expect_true(mebr:::.app_answer(rv, "verify_ack_2"))
  # A sheet renamed as another type is another question.
  rv$sheet_detections <- list(unc_sheet("Species details", named = "VEGETATION_DATA"))
  expect_false(mebr:::.app_answer(rv, "verify_ack_1"))

  # Height cards: held by case, sensors and values.
  rng <- list(case = "range", n = 2L, values = c(-700, -650), rdis = c("R1", "R2"))
  sgn <- list(case = "sign", n = 1L, values = 50, rdis = "R3")
  rv <- list(verdicts = c(X = "PASS"), height_detections = list(rng, sgn),
             height_picks = stats::setNames(c("keep", "fix"),
               c(mebr:::.app_height_pick_key(rng), mebr:::.app_height_pick_key(sgn))))
  expect_true(mebr:::.app_answer(rv, "verify_hconf_1"))
  expect_identical(mebr:::.app_answer(rv, "verify_hpick_2"), "fix")
  # The same sensors with other heights (converted, say) are a new question.
  rv$height_detections <- list(modifyList(rng, list(values = c(-7, -6.5))), sgn)
  expect_false(mebr:::.app_answer(rv, "verify_hconf_1"))
  # Not on a FAIL, where no height card is shown.
  rv$verdicts <- c(X = "FAIL")
  expect_null(mebr:::.app_answer(rv, "verify_hpick_2"))
  # The sensor-height unit is read from rv$heights_unit_answer, and an answer
  # that an Apply applies (e.g., verify_unit_1) is read live from its widget.
  rv$heights_unit_answer <- "cm"
  expect_identical(mebr:::.app_answer(rv, "heights_unit"), "cm")
  expect_identical(mebr:::.app_answer(rv, "verify_unit_1", function(id) "%"), "%")

  # An Apply applies the staged fixes and keeps the confirmations.
  expect_identical(mebr:::.app_pick_drop_fixes(c(a = "keep", b = "fix")), c(a = "keep"))
  expect_null(mebr:::.app_pick_drop_fixes(c(b = "fix")))
})

test_that("a tick follows its sheet when the cards are drawn again, not its position", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  a <- unc_sheet("Species details"); b <- unc_sheet("Extra traits")
  got <- new.env()
  shiny::testServer(app_server, {
    rv$verdicts <- c(X = "PASS")
    rv$sheet_detections <- list(a)
    session$flushReact()
    session$setInputs(verify_ack_1 = TRUE)
    got$checklist_1 <- paste(unlist(output$verify_checklist), collapse = " ")
    # A re-check returns another uncertain sheet first. The server still holds
    # TRUE at verify_ack_1 until the browser draws the new cards.
    rv$sheet_detections <- list(b, a)
    session$flushReact()
    got$checklist_stale <- paste(unlist(output$verify_checklist), collapse = " ")
    html <- paste(unlist(output$verify_cards), collapse = " ")
    got$bound <- bound_inputs(html)
    bind_like_browser(session, input, html)
    got$checklist <- paste(unlist(output$verify_checklist), collapse = " ")
    session$close()
  })
  expect_match(got$checklist_1, "You've confirmed the ‘Species details’ sheet", fixed = TRUE)
  # Before the browser draws the new cards, the tick left at the first position
  # does not confirm the sheet now there.
  expect_match(got$checklist_stale, "Confirm the ‘Extra traits’ sheet", fixed = TRUE)
  # The cards are drawn with the tick on the sheet it was given for.
  expect_identical(got$bound[["verify_ack_1"]], FALSE)
  expect_identical(got$bound[["verify_ack_2"]], TRUE)
  # And once they are drawn, that is what the tab says.
  expect_match(got$checklist, "Confirm the ‘Extra traits’ sheet", fixed = TRUE)
  expect_match(got$checklist, "You've confirmed the ‘Species details’ sheet", fixed = TRUE)
})

# ExamplePass with its one sensor turned into a relative humidity sensor at -15
# (below ground, which a humidity sensor is not: this raises the placement card,
# whose fix is the change an Apply has to re-check), and a "Species details"
# sheet whose columns are a mix of the Metadata and Vegetation metadata ones, so
# it does not clearly match a type.
held_fixture <- function() {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  wb <- openxlsx::loadWorkbook(fx)
  md <- openxlsx::read.xlsx(wb, sheet = "Metadata", check.names = FALSE, sep.names = " ")
  put <- function(col, value)
    openxlsx::writeData(wb, "Metadata", value, startCol = which(names(md) == col),
                        startRow = 2)
  put("Microclimate_measurement", "Relative_humidity")
  put("Unit", "%")
  put("Sensor_height", -15)
  openxlsx::removeWorksheet(wb, "Species details")
  openxlsx::addWorksheet(wb, "Species details")
  openxlsx::writeData(wb, "Species details", data.frame(
    Site_id = "DemoPlot1", Latitude = md$Latitude[1], Longitude = md$Longitude[1],
    Elevation = 100, Observation_date_year = 2020, Plot_size = 4,
    Species_name = "Festuca rubra", check.names = FALSE))
  p <- tempfile(fileext = ".xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}

test_that("an Apply keeps the unit, the sheet tick and the confirmed card (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "withr"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_app_worker()
  p <- held_fixture()
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "HeldAnswers.xlsx", size = file.size(p),
                                        type = "", datapath = p, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the check did not finish")
    got$verdict_1 <- unname(rv$verdicts)
    got$cases_1 <- vapply(rv$sheet_detections, `[[`, "", "case")
    got$hcases_1 <- vapply(rv$height_detections, `[[`, "", "case")
    bind_like_browser(session, input, paste(unlist(output$verify_cards), collapse = " "))
    # Centimetres, the sheet tick, and the placement card's own fix, given
    # together; the fix is the one that needs the re-check.
    session$setInputs(heights_unit = "cm", verify_ack_1 = TRUE, verify_hpick_1 = "fix")
    session$setInputs(verify_apply = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the re-check did not finish")
    got$hcases_2 <- vapply(rv$height_detections, `[[`, "", "case")
    # The browser draws the cards again, with whatever they are given.
    html <- paste(unlist(output$verify_cards), collapse = " ")
    got$bound_2 <- bound_inputs(html)
    bind_like_browser(session, input, html)
    got$checklist_2 <- paste(unlist(output$verify_checklist), collapse = " ")
    # Nothing else is left (the sensor is above ground now), so the build is open.
    got$banner_3 <- paste(unlist(output$verdict_banner), collapse = " ")
    got$others_3 <- .app_build_gate_open(rv, function(id) input[[id]], skip_major = TRUE)
    got$record_3 <- vapply(rv$confirmations %||% list(), function(e)
      paste(e$topic, e$answer, sep = ": "), "")
    # A step back undoes the move; the answers that changed nothing stay.
    session$setInputs(verify_step_back = 1)
    session$setInputs(confirm_step_back = 1)
    html <- paste(unlist(output$verify_cards), collapse = " ")
    got$bound_4 <- bound_inputs(html)
    bind_like_browser(session, input, html)
    got$hcases_4 <- vapply(rv$height_detections, `[[`, "", "case")
    got$checklist_4 <- paste(unlist(output$verify_checklist), collapse = " ")
    session$close()
  })
  expect_identical(got$verdict_1, "PASS")
  expect_true("uncertain" %in% got$cases_1)
  expect_identical(got$hcases_1, "sign")
  expect_identical(got$hcases_2, character(0))
  # Drawn again with the answers given before the Apply. The sheet tick was part
  # of the Apply: a decision made, so its card is not drawn as an open question
  # with the box still ticked and open to change, the checklist lists it among the
  # earlier answers instead.
  expect_identical(got$bound_2[["heights_unit"]], "cm")
  expect_false("verify_ack_1" %in% names(got$bound_2))
  expect_null(got$bound_2[["verify_hpick_1"]])          # the placement card is gone
  expect_match(got$checklist_2, "Sensor height unit confirmed", fixed = TRUE)
  expect_false(grepl("You've confirmed the ‘Species details’ sheet", got$checklist_2, fixed = TRUE))
  expect_match(got$checklist_2, "Confirmed in an earlier step", fixed = TRUE)
  expect_match(got$checklist_2, "I've checked the ‘Species details’ sheet and want to build the package as it is",
               fixed = TRUE)
  expect_false(grepl("Confirm the sensor height unit", got$checklist_2, fixed = TRUE))
  # The build is open, and the record says centimetres once, as the screen does.
  expect_match(got$banner_3, "Build submission package", fixed = TRUE)
  expect_false(got$others_3)
  # The Major finding about the placement went with the move, so there is no
  # Major findings question to answer first (it stood before, with the sensor
  # left below ground as recorded).
  expect_false(grepl("id=\"major_question\"", got$banner_3, fixed = TRUE))
  expect_identical(sum(got$record_3 == "Sensor heights: Centimetres"), 1L)
  # After the step back: the placement card again, its fix not chosen for the
  # submitter, and the centimetres and the tick still given.
  expect_identical(got$hcases_4, "sign")
  expect_identical(got$bound_4[["heights_unit"]], "cm")
  expect_identical(got$bound_4[["verify_ack_1"]], TRUE)
  expect_null(got$bound_4[["verify_hpick_1"]])
  expect_match(got$checklist_4, "Sensor height unit confirmed", fixed = TRUE)
})
