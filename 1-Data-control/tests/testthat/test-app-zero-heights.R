# These tests cover a file whose sensor heights are all 0. The app then asks no
# sensor-height unit question, because 0 is 0 in any unit. Heights typed in the
# app do not count, and a file with no heights is not all 0.
#
# For a passing file, the record of the submitter's answers says the question
# was not needed. The tests check how that entry is shown.

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")
txt_of <- function(x) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(x)))
gets <- function(...) {
  v <- list(...)
  function(id) if (id %in% names(v)) v[[id]] else NULL
}

# ExamplePass (one temperature sensor) with its height set to `h`.
example_height <- function(h, env = parent.frame()) {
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

test_that("every height 0 is not asked its unit; any other height is", {
  skip_on_cran()
  check <- function(h) {
    dir <- withr::local_tempdir(); out <- withr::local_tempdir()
    file.copy(example_height(h), file.path(dir, "ExamplePass.xlsx"))
    st <- suppressWarnings(suppressMessages(
      run_pipeline(mdb_config(dir, out, validate_only = TRUE))))
    c(asked = isTRUE(st$has_sensor_heights[["ExamplePass"]]),
      zero = isTRUE(st$sensor_heights_all_zero[["ExamplePass"]]),
      pass = identical(unname(st$verdicts[["ExamplePass"]]), "PASS"))
  }
  expect_identical(check(0), c(asked = FALSE, zero = TRUE, pass = TRUE))
  expect_identical(check(5), c(asked = TRUE, zero = FALSE, pass = TRUE))
})

test_that("the record says the heights unit was not needed, and only then", {
  rv <- list(verdicts = c(X = "PASS"), height_detections = list(),
             sheet_detections = list(), flags = NULL)
  rec <- mebr:::.app_submitter_confirmations(rv, gets(), heights_not_asked = TRUE)
  expect_length(rec, 1L)
  e <- rec[[1]]
  expect_identical(e$class, "not_needed")
  expect_identical(e$topic, "Sensor heights")
  expect_identical(e$question, "What unit are your sensor heights in?")
  expect_identical(e$answer, "Not needed")
  # The record says "your file gives" because the rule that skips the unit
  # question reads only the heights the file gives, and a sensor with no height
  # can sit beside them (it gets the missing-height question instead).
  # Otherwise, the record could say "Every sensor height in your file is 0" next
  # to "Record 10 cm as the height of every sensor whose height was missing."
  expect_identical(e$asked, paste("Every sensor height your file gives is 0, which is the",
                                  "same in any unit, so we did not ask for their unit."))
  # A held "cm" cannot have been given to a question that was not shown.
  rec_cm <- mebr:::.app_submitter_confirmations(rv, gets(heights_unit = "cm"),
                                                heights_not_asked = TRUE)
  expect_identical(vapply(rec_cm, `[[`, "", "class"), "not_needed")
  # Asked and answered: the centimetres, as before.
  asked <- mebr:::.app_submitter_confirmations(rv, gets(heights_unit = "cm"))
  expect_identical(asked[[1]]$class, "confirmed_as_is")
  expect_length(mebr:::.app_submitter_confirmations(rv, gets()), 0L)
})

test_that("a record holding only a question not needed has no decision to change", {
  nn <- mebr:::.app_submitter_confirmations(list(verdicts = c(X = "PASS")), gets(),
                                            heights_not_asked = TRUE)
  h <- txt_of(mebr:::.app_verify_settled_panel(nn, n_back = 1L, built = "package",
                                               all_pass = TRUE))
  expect_match(h, "Your package has been built. No answers were recorded", fixed = TRUE)
  expect_false(grepl("These are the decisions", h, fixed = TRUE))
  expect_match(h, "Not needed: What unit are your sensor heights in?", fixed = TRUE)
  expect_match(h, "Sensor heights · Every sensor height your file gives is 0", fixed = TRUE)
  expect_match(h, "Back to build options", fixed = TRUE)
  expect_false(grepl("change a decision", h, fixed = TRUE))
  # Beside a real decision it is listed, and the decision can be changed.
  sheet <- list(class = "changed_on_request", topic = "Sheet types", subject = "Veg",
                question = "q", answer = "Yes", asked = "Treat it.",
                stage = "reclassify_sheet")
  both <- txt_of(mebr:::.app_verify_settled_panel(c(list(sheet), nn), n_back = 2L,
                                                  all_pass = TRUE))
  expect_match(both, "These are the decisions", fixed = TRUE)
  expect_match(both, "Not needed: What unit", fixed = TRUE)
  expect_match(both, "Go back and change a decision", fixed = TRUE)
  expect_false(grepl("No answers were recorded", both, fixed = TRUE))
  # The busy panel lists what was confirmed, which this is not.
  busy <- txt_of(mebr:::.app_verify_busy_panel("generate", nn))
  expect_false(grepl("Not needed", busy, fixed = TRUE))
  expect_match(busy, "This page will update when the build finishes.", fixed = TRUE)
})

test_that("the live form does not list a question not needed as confirmed", {
  # The build records the entry before its worker starts, so a build cancelled
  # (or failed) leaves it in the record. This prevents the live form from
  # listing it under "Confirmed in an earlier step", where nothing was answered.
  nn <- mebr:::.app_submitter_confirmations(list(verdicts = c(X = "PASS")), gets(),
                                            heights_not_asked = TRUE)
  live <- txt_of(mebr:::.app_verify_checklist(list(), confirmed = nn, n_back = 1L))
  expect_false(grepl("Not needed", live, fixed = TRUE))
  expect_false(grepl("Confirmed in an earlier step", live, fixed = TRUE))
  held <- txt_of(mebr:::.app_verify_withheld_panel(n_back = 1L, confirmed = nn))
  expect_false(grepl("Not needed", held, fixed = TRUE))
  expect_false(grepl("Confirmed in an earlier step", held, fixed = TRUE))
  # Beside a real decision, the decision alone.
  sheet <- list(class = "changed_on_request", topic = "Sheet types", subject = "Veg",
                question = "q", answer = "Yes", asked = "Treat it.",
                stage = "reclassify_sheet")
  for (h in list(mebr:::.app_verify_checklist(list(), confirmed = c(list(sheet), nn)),
                 mebr:::.app_verify_withheld_panel(confirmed = c(list(sheet), nn)))) {
    h <- txt_of(h)
    expect_match(h, "Confirmed in an earlier step", fixed = TRUE)
    expect_match(h, "You chose: Yes", fixed = TRUE)
    expect_false(grepl("Not needed", h, fixed = TRUE))
  }
})

test_that("the PDF's section 6 lists a question not needed apart from the answers", {
  rmd <- testthat::test_path("..", "..", "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  from <- grep("^```[{]r submitter-confirmations", src)
  to <- from + grep("^```$", src[(from + 1L):length(src)])[1]
  code <- src[(from + 1L):(to - 1L)]
  sec6 <- function(confs) {
    env <- new.env(parent = asNamespace("mebr"))
    env$params <- list(submitter_confirmations = confs, package_built = TRUE,
                       in_app = TRUE, transformations = data.frame())
    env$render_meta_table <- function(df, ...) cat(paste(unlist(df), collapse = " | "))
    paste(utils::capture.output(eval(parse(text = code), envir = env)), collapse = " ")
  }
  nn <- mebr:::.app_submitter_confirmations(list(verdicts = c(X = "PASS")), gets(),
                                            heights_not_asked = TRUE)
  only <- sec6(nn)
  expect_match(only, "No answers were recorded in the app before this package was built.",
               fixed = TRUE)
  expect_match(only, "## 6.1 Questions that were not needed", fixed = TRUE)
  expect_match(only, "What unit are your sensor heights in? | Not needed", fixed = TRUE)
  expect_false(grepl("These answers were given", only, fixed = TRUE))
  cm <- list(class = "confirmed_as_is", topic = "Sensor heights", subject = "",
             question = "What unit?", answer = "Centimetres", asked = "No change.",
             stage = NA_character_)
  mixed <- sec6(list(cm))
  expect_match(mixed, "These answers were given", fixed = TRUE)
  expect_false(grepl("No answers were recorded", mixed, fixed = TRUE))
  expect_false(grepl("not needed", mixed, fixed = TRUE))
})

test_that("every height 0: no unit question, and the package's record says so (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- example_height(0)
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(fx),
                                        type = "", datapath = fx,
                                        stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    got$v <- unname(rv$verdicts)
    got$has <- rv$has_heights
    got$zero <- rv$heights_all_zero
    got$cards <- txt_of(output$verify_cards)
    # No height question holds the build; only the Major findings question,
    # the last gate, which is not about heights and is answered here.
    got$blocked <- .app_build_gate_open(rv, function(id) input[[id]], skip_major = TRUE)
    session$setInputs(major_choice = "as_is")
    session$setInputs(generate = 1)
    got$built <- pump_until(session, function() run_finished(rv) && !is.null(rv$dl_kind))
    got$dl_kind <- rv$dl_kind
    got$record <- rv$confirmations
    got$review <- txt_of(output$verify_checklist)
    session$close()
  })
  expect_true(got$checked)
  expect_identical(got$v, "PASS")
  expect_false(isTRUE(got$has))
  expect_true(isTRUE(got$zero))
  expect_false(grepl("What unit are your sensor heights in?", got$cards, fixed = TRUE))
  expect_false(isTRUE(got$blocked))
  expect_true(got$built)
  expect_identical(got$dl_kind, "package")
  # The unit question not needed, then the answer to the Major findings question.
  expect_identical(vapply(got$record, `[[`, "", "class"), c("not_needed", "confirmed_as_is"))
  expect_match(got$review, "Not needed: What unit are your sensor heights in?", fixed = TRUE)
})

test_that("every height 0: a cancelled build leaves no 'Not needed' in the live form (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- example_height(0)
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(fx),
                                        type = "", datapath = fx,
                                        stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    session$setInputs(major_choice = "as_is")   # ExamplePass's Major finding
    session$setInputs(generate = 1)
    got$started <- !is.null(rv$proc)
    session$setInputs(cancel = 1)
    got$stopped <- pump_until(session, function() is.null(rv$proc))
    got$dl_kind <- rv$dl_kind
    got$record <- vapply(rv$confirmations %||% list(), `[[`, "", "class")
    got$review <- txt_of(output$verify_checklist)
    session$close()
  })
  expect_true(got$checked)
  expect_true(got$started)
  expect_true(got$stopped)
  expect_null(got$dl_kind)
  # Still in the record, for the build that follows; not shown as confirmed.
  # Nor is the answer to the Major findings question: no package was built.
  expect_identical(got$record, c("not_needed", "confirmed_as_is"))
  expect_false(grepl("Not needed", got$review, fixed = TRUE))
  expect_false(grepl("Confirmed in an earlier step", got$review, fixed = TRUE))
  expect_match(got$review, "Nothing here needs your confirmation", fixed = TRUE)
})
