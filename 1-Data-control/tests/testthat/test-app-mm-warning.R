# The heights-unit question shows a warning on its answer "Millimetres: convert
# for me (divide by 10)" when the file's heights cannot be in millimetres. That
# is the case when the file has a height from 1 to under 10, ignoring the sign:
# divided by 10 it would be under 1 cm, which the app takes for a value in
# metres (.dh_mm_possible). Otherwise, a height that is clearly in centimetres
# (e.g., a sensor "Soil_temp_5_cm" at -5) could be divided by 10 with one click
# and without any warning. The app only warns, and the choice stays the
# submitter's.
#
# The card is not drawn again when an answer is picked, so the warning is part
# of the card from the start, in a conditionalPanel that the browser shows only
# while "Millimetres" is picked.

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")
txt_of <- function(x) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(x)))

# The text of every conditionalPanel in `tag` shown on `cond`, as the browser
# would show it once the condition holds.
shown_on <- function(tag, cond) {
  out <- character(0)
  walk <- function(x) {
    if (inherits(x, "shiny.tag")) {
      if (identical(x$attribs[["data-display-if"]], cond)) out <<- c(out, txt_of(x))
      lapply(x$children, walk)
    } else if (is.list(x)) lapply(x, walk)
    invisible(NULL)
  }
  walk(tag)
  trimws(out)
}

on_mm <- "input.heights_unit == 'mm'"
dar_warning <- "Your heights look like centimetres: -5 would become -0.5 cm."

# A height sample as the worker hands it to the card.
sample_with <- function(h, not_mm = mebr:::.dh_not_mm_height(h)) {
  s <- data.frame(Sensor = paste0("R", seq_along(h)), Location = NA_character_,
                  Measurement = "TEMPERATURE", Height = h, stringsAsFactors = FALSE)
  attr(s, "n_total") <- length(h)
  attr(s, "not_mm") <- not_mm
  s
}

test_that("the height sample names the height that rules out millimetres, from every row", {
  # The file lists 550 borehole sensors at -1830 cm first, then the other
  # heights, including one at -5 (the 560th height). Only -5 rules out
  # millimetres. The card's sample of heights (.app_metadata_height_sample)
  # holds at most 500, here the first 500, so -5 is not in it. The test checks
  # that -5 is still found, because the check looks at every height and not only
  # at the sample.
  h <- c(rep(-1830, 550), rep(-10, 9), -5, rep(-20, 40))
  md <- data.frame(RAW_DATA_IDENTIFIER = paste0("R", seq_along(h)),
                   MICROCLIMATE_MEASUREMENT = "TEMPERATURE", SENSOR_HEIGHT = h,
                   stringsAsFactors = FALSE)
  st <- list(norm = list(data = list(DS = list(Metadata = md))))
  s <- mebr:::.app_metadata_height_sample(st, "DS")
  expect_identical(nrow(s), 500L)
  expect_false(-5 %in% s$Height)
  expect_identical(attr(s, "not_mm"), -5)
  # Heights that could all be millimetres name none.
  md_mm <- md; md_mm$SENSOR_HEIGHT <- rep(c(-200, 0, 500, 2000), 150)
  expect_true(is.na(attr(mebr:::.app_metadata_height_sample(
    list(norm = list(data = list(DS = list(Metadata = md_mm)))), "DS"), "not_mm")))
  # A height entered in the app is centimetres already and is not the file's:
  # it is no evidence about the file's unit.
  st$height_answered <- list(DS = list(rows = 560L))
  expect_true(is.na(attr(mebr:::.app_metadata_height_sample(st, "DS"), "not_mm")))
})

test_that("the millimetres answer warns on the card when the heights cannot be millimetres", {
  card <- mebr:::.app_verify_cm_confirm_card(sample_with(c(-1830, -1000, 0, -5, -10)))
  # Shown by the browser while the radio is on "mm", and only then.
  expect_identical(shown_on(card, on_mm), dar_warning)
  expect_identical(lengths(regmatches(html_of(card),
                                      gregexpr("look like centimetres", html_of(card)))), 1L)
  # A decimal reads as a decimal.
  expect_identical(shown_on(mebr:::.app_verify_cm_confirm_card(sample_with(c(2.5, 3000))),
                            on_mm),
                   "Your heights look like centimetres: 2.5 would become 0.25 cm.")
  # Heights that could be millimetres: no warning.
  for (h in list(c(-200, 0, 500, 2000), c(0, 10, 150), c(0.15, 2980))) {
    card_mm <- mebr:::.app_verify_cm_confirm_card(sample_with(h))
    expect_length(shown_on(card_mm, on_mm), 0L)
    expect_false(grepl("look like centimetres", html_of(card_mm), fixed = TRUE))
  }
  # A sample from before this attribute existed, or none at all: no warning.
  expect_false(grepl("look like centimetres", html_of(
    mebr:::.app_verify_cm_confirm_card(sample_with(c(-5, 2000), not_mm = NULL))), fixed = TRUE))
  expect_false(grepl("look like centimetres", html_of(
    mebr:::.app_verify_cm_confirm_card(NULL)), fixed = TRUE))
  # Once a conversion is applied the card is a summary with no question to warn on.
  expect_false(grepl("look like centimetres", html_of(
    mebr:::.app_verify_cm_confirm_card(sample_with(c(-5, 2000)), converted = "mm")),
    fixed = TRUE))
})

test_that("picking millimetres does not redraw the card, and Apply stays the submitter's", {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(fx),
                                        type = "", datapath = fx,
                                        stringsAsFactors = FALSE))
    rv$verdicts <- c(ExamplePass = "PASS")
    rv$has_heights <- TRUE
    rv$height_sample <- sample_with(c(-1830, -1000, 0, -5, -10))
    session$flushReact()
    got$cards_before <- html_of(output$verify_cards)
    session$setInputs(heights_unit = "mm")
    got$cards_after <- html_of(output$verify_cards)
    got$checklist <- txt_of(output$verify_checklist)
    got$footer <- html_of(output$verify_footer)
    session$close()
  })
  expect_match(txt_of(got$cards_before), dar_warning, fixed = TRUE)
  # The cards were not drawn again: the radio still comes as it was first drawn,
  # with nothing picked, which a redraw would have replaced with "mm".
  expect_identical(got$cards_after, got$cards_before)
  expect_identical(bound_inputs(got$cards_after)[["heights_unit"]], NULL)
  # The checklist and the footer, which do redraw on the radio, do not carry it.
  expect_false(grepl("look like centimetres", got$checklist, fixed = TRUE))
  expect_false(grepl("look like centimetres", got$footer, fixed = TRUE))
  # The answer can still be applied.
  expect_match(got$footer, "id=\"verify_apply\"", fixed = TRUE)
})

# ExamplePass (one temperature sensor) with its height set to `h`.
example_with_height <- function(h, env = parent.frame()) {
  skip_if_not_installed("openxlsx")
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  meta <- readxl::read_excel(fx, sheet = "Metadata")
  wb <- openxlsx::loadWorkbook(fx)
  openxlsx::writeData(wb, "Metadata", h, startRow = 2L,
                      startCol = which(names(meta) == "Sensor_height"),
                      colNames = FALSE)
  p <- file.path(withr::local_tempdir(.local_envir = env), "ExamplePass.xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}

test_that("a file in centimetres is warned about millimetres and can still apply them (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "withr")) skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_app_worker()
  drive <- function(h, apply = FALSE) {
    fx <- example_with_height(h)
    got <- new.env()
    shiny::testServer(app_server, {
      session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(fx),
                                          type = "", datapath = fx,
                                          stringsAsFactors = FALSE))
      session$setInputs(check = 1)
      got$checked <- pump_until(session, function() run_finished(rv))
      got$v <- unname(rv$verdicts)
      got$not_mm <- attr(rv$height_sample, "not_mm")
      got$cards <- html_of(output$verify_cards)
      if (isTRUE(apply)) {
        session$setInputs(heights_unit = "mm")
        session$setInputs(verify_apply = 1)
        got$set <- rv$sensor_height_convert
        got$applied <- pump_until(session, function() run_finished(rv))
        got$h <- rv$height_sample$Height
      }
      session$close()
    })
    as.list(got)
  }
  cm <- drive(5, apply = TRUE)
  expect_true(cm$checked)
  expect_identical(cm$v, "PASS")
  expect_identical(cm$not_mm, 5)
  expect_match(txt_of(cm$cards), "Your heights look like centimetres: 5 would become 0.5 cm.",
               fixed = TRUE)
  expect_match(cm$cards, "data-display-if=\"input.heights_unit == &#39;mm&#39;\"", fixed = TRUE)
  # It only warns: the millimetres answer is applied as chosen.
  expect_identical(cm$set, "all_mm")
  expect_true(cm$applied)
  expect_equal(cm$h, 0.5)
  # Millimetres that could be millimetres: no warning.
  mm <- drive(1500)
  expect_true(mm$checked)
  expect_identical(mm$v, "PASS")
  expect_true(is.na(mm$not_mm))
  expect_match(mm$cards, "Millimetres: convert for me", fixed = TRUE)
  expect_false(grepl("look like centimetres", mm$cards, fixed = TRUE))
})
