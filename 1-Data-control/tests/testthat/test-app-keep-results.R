# "Keep current results" after picking a new file.
#
# Picking a file while results are on screen asks before throwing them away. On
# "Keep current results" the new file stays selected, ready to be checked, and
# the results on screen are still the old file's. Every run that continues from
# those results (the build, the report-only builds, an Apply and re-check) takes
# its files from the checked file, not from the selection. This prevents a run
# from packaging or reporting on the new file while the screen describes the old
# one.

skip_if_not_installed("shiny")

# The worker loads the package source when it is there, like the app in
# development, so these runs exercise this checkout rather than an older install.
local_keep_worker <- function(env = parent.frame()) {
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  if (file.exists(file.path(root, "DESCRIPTION")))
    withr::local_envvar(MEBR_DEV_PKG = root, .local_envir = env)
  else skip_if_not("mebr" %in% rownames(installed.packages()))
  withr::local_options(mebr.temp_root = withr::local_tempdir(.local_envir = env),
                       .local_envir = env)
}

test_that("every run after Keep current results uses the file on screen (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "withr"))
    skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  local_keep_worker()
  # Two files that differ in name and in content: the first is the fixture as it
  # is, the second the same workbook saved again, which writes different bytes.
  d <- withr::local_tempdir()
  a <- file.path(d, "a.xlsx"); b <- file.path(d, "b.xlsx")
  file.copy(fx, a)
  openxlsx::saveWorkbook(openxlsx::loadWorkbook(fx), b, overwrite = TRUE)
  md5 <- function(p) unname(tools::md5sum(p))
  expect_false(identical(md5(a), md5(b)))
  pick <- function(session, nm, p)
    session$setInputs(file = data.frame(name = nm, size = file.size(p), type = "",
                                        datapath = p, stringsAsFactors = FALSE))
  got <- new.env()
  shiny::testServer(app_server, {
    # What the run just started was handed: the files written into its input
    # folder, and the submission name. Then stop it, since only that matters here.
    handed <- function(label) {
      f <- list.files(file.path(rv$run_dir %||% tempfile(), "input"), full.names = TRUE)
      got[[label]] <- list(started = !is.null(rv$proc), files = basename(f),
                           md5 = md5(f), id = rv$input_sub)
      got$n_cancel <- (got$n_cancel %||% 0) + 1
      session$setInputs(cancel = got$n_cancel)
    }
    pick(session, "AlphaSite.xlsx", a)
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the check did not finish")
    got$verdict <- unname(rv$verdicts)
    session$setInputs(heights_unit = "cm")
    session$setInputs(major_choice = "as_is")   # ExamplePass's one Major finding
    pick(session, "BetaSite.xlsx", b)
    # A click already on its way while the question is still up.
    session$setInputs(generate = 1);            handed("build_while_asked")
    session$setInputs(cancel_new_file = 1)
    got$staged <- shiny::isolate(has_staged_file())

    session$setInputs(generate = 2);            handed("build")
    session$setInputs(review_as_submitted = 1); handed("review_as_submitted")
    session$setInputs(heights_review_only = 1); handed("heights_not_sure")
    session$setInputs(unit_review_only = 1);    handed("unit_dont_know")
    session$setInputs(route_review_build = 1);  handed("route")
    # An Apply and re-check continues from the results on screen as well.
    session$setInputs(heights_unit = "metres")
    session$setInputs(verify_apply = 1);        handed("apply")
    # And the new file is still there to be checked when the submitter asks.
    session$setInputs(check = 2);               handed("check_new")
    session$close()
  })
  expect_identical(got$verdict, "PASS")
  expect_true(got$staged)
  for (k in c("build_while_asked", "build", "review_as_submitted",
              "heights_not_sure", "unit_dont_know", "route", "apply")) {
    expect_true(got[[k]]$started, info = k)
    expect_identical(got[[k]]$files, "AlphaSite.xlsx", info = k)
    expect_identical(got[[k]]$md5, md5(a), info = k)
    expect_identical(got[[k]]$id, "AlphaSite", info = k)
  }
  expect_true(got$check_new$started)
  expect_identical(got$check_new$files, "BetaSite.xlsx")
  expect_identical(got$check_new$md5, md5(b))
  expect_identical(got$check_new$id, "BetaSite")
})

test_that("'Not now' on a large new file leaves it waiting behind the results (end to end)", {
  # Checking the new file can stop at the large-submission question. "Not now"
  # checks nothing and leaves the old results on screen, so the new file is
  # still waiting: the build must still take the checked file, and the Check
  # button for the new one must stay.
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "withr"))
    skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  local_keep_worker()
  d <- withr::local_tempdir()
  a <- file.path(d, "a.xlsx"); b <- file.path(d, "b.xlsx")
  file.copy(fx, a)
  openxlsx::saveWorkbook(openxlsx::loadWorkbook(fx), b, overwrite = TRUE)
  md5 <- function(p) unname(tools::md5sum(p))
  pick <- function(session, nm, p)
    session$setInputs(file = data.frame(name = nm, size = file.size(p), type = "",
                                        datapath = p, stringsAsFactors = FALSE))
  # Only the new file is large.
  big <- new.env()
  big$on <- FALSE
  testthat::local_mocked_bindings(
    .app_capacity_note = function(pf) if (isTRUE(big$on)) "A large submission." else NULL,
    .package = "mebr")
  got <- new.env()
  shiny::testServer(app_server, {
    pick(session, "AlphaSite.xlsx", a)
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the check did not finish")
    session$setInputs(heights_unit = "cm")
    session$setInputs(major_choice = "as_is")   # ExamplePass's one Major finding
    pick(session, "BetaSite.xlsx", b)
    session$setInputs(cancel_new_file = 1)
    big$on <- TRUE
    session$setInputs(check = 2)
    got$asked_started <- !is.null(rv$proc)
    session$setInputs(cancel_large_run = 1)
    got$staged <- shiny::isolate(has_staged_file())
    got$verdict <- unname(rv$verdicts)
    session$setInputs(generate = 1)
    f <- list.files(file.path(rv$run_dir %||% tempfile(), "input"), full.names = TRUE)
    got$build <- list(started = !is.null(rv$proc), files = basename(f), md5 = md5(f),
                      id = rv$input_sub)
    session$setInputs(cancel = 1)
    session$close()
  })
  expect_false(got$asked_started)
  expect_true(got$staged)
  expect_identical(got$verdict, "PASS")
  expect_true(got$build$started)
  expect_identical(got$build$files, "AlphaSite.xlsx")
  expect_identical(got$build$md5, md5(a))
  expect_identical(got$build$id, "AlphaSite")
})

test_that("the split's second check button says it checks the new files once they wait", {
  # After "Keep current results" on a split upload (a METADATA and a TIMESERIES
  # file), the sidebar's second button checks the new selection, as Check does,
  # so it says "Check the new files". Labelled "Re-check my submission", it
  # would read as checking again what is on screen.
  for (p in c("shiny", "bslib", "DT", "withr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  d <- withr::local_tempdir()
  p <- file.path(d, c("a.xlsx", "b.xlsx"))
  file.copy(fx, p)
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = c("METADATA_X.xlsx", "TIMESERIES_X.xlsx"),
                                        size = file.size(p), type = "", datapath = p,
                                        stringsAsFactors = FALSE))
    rv$verdicts <- c(X = "PASS")
    session$flushReact()
    got$results <- paste(unlist(output$recheck_ui), collapse = " ")
    session$setInputs(cancel_new_file = 1)
    got$waiting <- paste(unlist(output$recheck_ui), collapse = " ")
    session$close()
  })
  expect_match(got$results, "Re-check my submission")
  expect_match(got$waiting, "Check the new files")
  expect_false(grepl("Re-check", got$waiting, fixed = TRUE))
})
