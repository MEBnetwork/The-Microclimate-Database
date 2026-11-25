# Sensor-height answers given over more than one "Apply and re-check".
#
# Every re-check applies the whole set of height conversions to the cleaned data
# again (rv$sensor_height_convert -> mdb_config(sensor_height_convert=)). So the
# set has to grow from step to step. Otherwise, replacing it with only the
# latest step's answer would silently undo every earlier conversion: the heights
# would go back to the unit they were submitted in, and the question the
# submitter had already answered would come back.

skip_if_not_installed("shiny")

# ExamplePass with its one sensor turned into a relative humidity sensor at -0.5.
# That is in metres, and below ground. The first check asks about the metres;
# once they are converted (-50 cm) the next check asks about the placement, since
# humidity is measured above ground. So the two questions come one after the
# other, the way a submitter meets them.
height_case_fixture <- function() {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  wb <- openxlsx::loadWorkbook(fx)
  md <- openxlsx::read.xlsx(wb, sheet = "Metadata", check.names = FALSE,
                            sep.names = " ")
  put <- function(col, value)
    openxlsx::writeData(wb, "Metadata", value, startCol = which(names(md) == col),
                        startRow = 2)
  put("Microclimate_measurement", "Relative_humidity")
  put("Unit", "%")
  put("Sensor_height", -0.5)
  p <- tempfile(fileext = ".xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}

upload_height_case <- function(session, p)
  session$setInputs(file = data.frame(
    name = "HeightCase.xlsx", size = file.size(p), type = "", datapath = p,
    stringsAsFactors = FALSE))

# The worker loads the package source when it is there, like the app in
# development, so these runs exercise this checkout rather than an older install.
local_dev_worker <- function(env = parent.frame()) {
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  if (file.exists(file.path(root, "DESCRIPTION")))
    withr::local_envvar(MEBR_DEV_PKG = root, .local_envir = env)
  else skip_if_not("mebr" %in% rownames(installed.packages()))
  withr::local_options(mebr.temp_root = withr::local_tempdir(.local_envir = env),
                       .local_envir = env)
}

height_cases <- function(hd) vapply(hd %||% list(), `[[`, "", "case")

test_that("each Apply adds its conversions to those already applied", {
  expect_identical(.app_merge_height_convert(NULL, "unit_m"), "unit_m")
  expect_identical(.app_merge_height_convert("unit_m", "sign_flip"),
                   c("unit_m", "sign_flip"))
  expect_identical(.app_merge_height_convert("all_m", "sign_flip"),
                   c("all_m", "sign_flip"))
  # A blanket answer covers every height, so a card's unit fix from either step
  # gives way to it rather than being applied as well.
  expect_identical(.app_merge_height_convert("unit_m", "all_m"), "all_m")
  expect_identical(.app_merge_height_convert(c("unit_mm", "sign_flip"), "all_mm"),
                   c("sign_flip", "all_mm"))
})

test_that("heights that look like metres have no card: Metres answers them, a placement fix follows (end to end)", {
  # The unit question is the only question about the unit. The check still finds
  # the heights under 1 cm ("unit_m"), and says so under the question, but there
  # is no card to fix them with.
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "withr"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_dev_worker()
  p <- height_case_fixture()
  got <- new.env()
  shiny::testServer(app_server, {
    upload_height_case(session, p)
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the check did not finish")
    got$first <- height_cases(rv$height_detections)
    got$cards_0 <- paste(unlist(output$verify_cards), collapse = " ")
    # A card answer where no card is drawn has nothing to answer and applies
    # nothing.
    session$setInputs(verify_hpick_1 = "fix")
    session$setInputs(verify_apply = 1)
    got$stray_run <- !is.null(rv$proc)
    got$stray_set <- rv$sensor_height_convert
    # Step 1: the unit question's Metres.
    session$setInputs(heights_unit = "metres")
    session$setInputs(verify_apply = 2)
    got$set_1 <- rv$sensor_height_convert
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the first re-check did not finish")
    got$second <- height_cases(rv$height_detections)
    got$h_1 <- rv$height_sample$Height
    # The browser draws the new cards: the placement card's radio comes back
    # empty, so the answer below is a new one, as a submitter's click is.
    bind_like_browser(session, input, paste(unlist(output$verify_cards), collapse = " "))
    # Step 2: the placement card that the conversion brought up, answered with
    # its fix.
    session$setInputs(verify_hpick_1 = "fix")
    session$setInputs(verify_apply = 3)
    got$set_2 <- rv$sensor_height_convert
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the second re-check did not finish")
    got$third <- height_cases(rv$height_detections)
    got$h_2 <- rv$height_sample$Height
    session$close()
  })
  expect_identical(got$first, "unit_m")
  expect_false(grepl("verify_hpick_1", got$cards_0, fixed = TRUE))
  expect_false(grepl("look like metres", got$cards_0, fixed = TRUE))   # no card title
  expect_true(grepl("It looks like the value is in metres", got$cards_0, fixed = TRUE))
  expect_false(got$stray_run)
  expect_null(got$stray_set)
  expect_identical(got$set_1, "all_m")
  expect_identical(got$second, "sign")
  expect_equal(got$h_1, -50)
  # What reaches the run after step 2: both answers, not only the latest.
  expect_setequal(got$set_2, c("all_m", "sign_flip"))
  # And what comes out of it: converted and moved above ground, with nothing
  # left to ask. Without the earlier conversion, the height would be 0.5 and the
  # metres question would come back.
  expect_equal(got$h_2, 50)
  expect_identical(got$third, character(0))
})

test_that("a placement fix after a metres answer keeps the conversion, and the undo link (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "withr"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_dev_worker()
  p <- height_case_fixture()
  got <- new.env()
  shiny::testServer(app_server, {
    upload_height_case(session, p)
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the check did not finish")
    # Step 1: the blanket answer, every height is in metres.
    session$setInputs(heights_unit = "metres")
    session$setInputs(verify_apply = 1)
    got$set_1 <- rv$sensor_height_convert
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the first re-check did not finish")
    got$second <- height_cases(rv$height_detections)
    got$cards_1 <- paste(unlist(output$verify_cards), collapse = " ")
    # Step 2: the placement card's fix. The unit radio still holds "metres" here,
    # as it does in a browser: the reset sent with the Apply never reaches it.
    session$setInputs(verify_hpick_1 = "fix")
    session$setInputs(verify_apply = 2)
    got$set_2 <- rv$sensor_height_convert
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the second re-check did not finish")
    got$h_2 <- rv$height_sample$Height
    got$third <- height_cases(rv$height_detections)
    got$cards_2 <- paste(unlist(output$verify_cards), collapse = " ")
    session$close()
  })
  expect_identical(got$set_1, "all_m")
  expect_identical(got$second, "sign")
  expect_match(got$cards_1, "Undo the conversion", fixed = TRUE)
  expect_setequal(got$set_2, c("all_m", "sign_flip"))
  expect_equal(got$h_2, 50)
  expect_identical(got$third, character(0))
  # The conversion is no longer the last step, so "Undo the conversion" would
  # undo the placement fix instead. The general step back stays.
  expect_false(grepl("Undo the conversion", got$cards_2, fixed = TRUE))
})

test_that("Apply reads the height answers of the cards on screen, and keeps an applied conversion", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  # After a metres conversion: a placement card on screen, and behind it a
  # card for the heights that now read as millimetres, which the conversion
  # has already answered and so is not shown.
  hd <- list(list(case = "sign", values = -50, rdis = "R1"),
             list(case = "unit_mm", values = 1500, rdis = "R2"))
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    rv$verdicts <- c(ExamplePass = "PASS")
    rv$has_heights <- TRUE
    rv$height_detections <- hd
    rv$sensor_height_convert <- "all_m"
    session$flushReact()
    # An answer left at the second position from an earlier set of cards, and
    # no other answer. There is nothing to apply.
    session$setInputs(verify_hpick_2 = "fix")
    session$setInputs(verify_apply = 1)
    got$noop_history <- length(rv$history)
    got$noop_run <- !is.null(rv$proc)
    got$noop_set <- rv$sensor_height_convert
    # The placement fix, with the unit question cleared, which is what the
    # Apply that converted the heights asked for.
    session$setInputs(verify_hpick_1 = "fix")
    session$setInputs(verify_apply = 2)
    got$set <- rv$sensor_height_convert
    session$close()
  })
  expect_identical(got$noop_history, 0L)
  expect_false(got$noop_run)
  expect_identical(got$noop_set, "all_m")
  expect_setequal(got$set, c("all_m", "sign_flip"))
})
