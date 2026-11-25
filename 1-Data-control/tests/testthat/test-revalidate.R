# Resuming a check from the end-of-clean state (run_revalidate, run_pipeline.R).
#
# Reading and cleaning the files is the large majority of a check (e.g., 89% of
# 41 seconds for a 26 MB file), and most of what the submitter answers on the
# Review tab takes effect after clean has finished. So a re-check can resume
# from the end-of-clean state as long as the inputs clean itself reads are
# unchanged (.MDB_CLEAN_KEYS: the files, the column reference, the reference
# year, the geolocation answers and the copy chosen of a sheet given twice), and
# it must produce exactly what a full run would.
#
# The failure this guards against is silent: a verdict computed against a clean
# that a later answer would have changed looks entirely normal on screen.

# ---- the guard, without paying for a pipeline run --------------------------

test_that("the input signature ignores the folder but not the files", {
  a <- withr::local_tempdir(); b <- withr::local_tempdir()
  writeLines("x", file.path(a, "one.xlsx"))
  writeLines("x", file.path(b, "one.xlsx"))
  sig <- mebr:::.mdb_input_signature
  # The app copies the same upload into a fresh run folder for every run, so a
  # signature that included the path would refuse every single re-check.
  expect_identical(sig(file.path(a, "one.xlsx")), sig(file.path(b, "one.xlsx")))

  writeLines(c("x", "much longer content"), file.path(b, "one.xlsx"))
  expect_false(identical(sig(file.path(a, "one.xlsx")), sig(file.path(b, "one.xlsx"))))
  expect_identical(sig(character(0)), character(0))
})

fixture_dir <- function() {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  file.copy(test_path("fixtures", "ExamplePass.xlsx"),
            file.path(dir, "ExamplePass.xlsx"))
  dir
}

test_that("a changed geolocation answer is refused, and says which one", {
  dir <- fixture_dir(); out <- withr::local_tempdir()
  base   <- mdb_config(dir, out, validate_only = TRUE)
  before <- mebr:::.mdb_resume_inputs(base)

  expect_true(mebr:::.mdb_check_clean_inputs(before, base))

  changed <- mdb_config(dir, out, validate_only = TRUE, geo_apply_swap = TRUE)
  expect_error(mebr:::.mdb_check_clean_inputs(before, changed),
               "latitude/longitude swap", class = "mebr_cannot_resume")
  # The class matters: the app falls back to a full run on THIS condition only,
  # and must not swallow a genuine validation error the same way.
  expect_error(mebr:::.mdb_check_clean_inputs(before, changed), "shaped the state")
})

test_that("a different upload is refused, with the reason that fits it", {
  dir <- fixture_dir(); out <- withr::local_tempdir()
  cfg <- mdb_config(dir, out, validate_only = TRUE)
  before <- mebr:::.mdb_resume_inputs(cfg)
  before$inputs <- "somethingelse.xlsx:123"
  expect_error(mebr:::.mdb_check_clean_inputs(before, cfg),
               "submitted files", class = "mebr_cannot_resume")
  expect_error(mebr:::.mdb_check_clean_inputs(before, cfg), "built from something else")
})

test_that("a re-check tolerates the answers a build must not", {
  # The two guards differ by exactly this: everything applied after clean is
  # free to change between checks, and nothing is free to change under a build,
  # which re-runs none of it.
  dir <- fixture_dir(); out <- withr::local_tempdir()
  base   <- mdb_config(dir, out, validate_only = TRUE)
  before <- mebr:::.mdb_resume_inputs(base)
  after_clean <- list(list(sheet_drop = "Species details"),
                      list(sensor_height_convert = "all_m"),
                      list(sheet_reclassify = c("Vegetation data" = "VEGETATION_METADATA")))
  for (ans in after_clean) {
    cfg <- do.call(mdb_config, c(list(dir, out, validate_only = TRUE), ans))
    expect_true(mebr:::.mdb_check_clean_inputs(before, cfg))
    expect_error(mebr:::.mdb_check_run_inputs(before, cfg), class = "mebr_cannot_resume")
  }
})

test_that("a state that never went through clean is refused outright", {
  out <- withr::local_tempdir()
  cfg <- mdb_config(test_path("fixtures", "ExamplePass.xlsx"), out,
                    validate_only = TRUE)
  expect_error(run_revalidate(list(norm = list()), cfg), "state_after_clean")
  expect_error(run_revalidate(NULL, cfg), "state_after_clean")
})


# ---- the real thing --------------------------------------------------------

test_that("a resumed re-check gives the same answer as a full run", {
  skip_on_cran()
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))

  flags_of <- function(out) {
    f <- list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
    if (!length(f)) return(data.frame())
    x <- utils::read.csv(f[[1]], stringsAsFactors = FALSE, check.names = FALSE)
    x[do.call(order, x), , drop = FALSE]
  }
  run <- function(f, ...) suppressWarnings(suppressMessages(f(...)))

  o1  <- withr::local_tempdir()
  st1 <- run(run_pipeline, mdb_config(fx, o1, validate_only = TRUE))
  snap <- st1$state_after_clean
  expect_false(is.null(snap))

  # A plain re-check, nothing answered.
  o2  <- withr::local_tempdir()
  st2 <- run(run_revalidate, snap, mdb_config(fx, o2, validate_only = TRUE))
  expect_identical(unlist(st2$verdicts), unlist(st1$verdicts))
  expect_equal(flags_of(o2), flags_of(o1), check.attributes = FALSE)

  # And one with an answer applied, which is the case that actually matters:
  # a blanket metres-to-centimetres conversion rewrites every sensor height,
  # so a resume that quietly kept the old values would show different flags.
  o3  <- withr::local_tempdir()
  st3 <- run(run_pipeline, mdb_config(fx, o3, validate_only = TRUE,
                                      sensor_height_convert = "all_m"))
  o4  <- withr::local_tempdir()
  st4 <- run(run_revalidate, snap, mdb_config(fx, o4, validate_only = TRUE,
                                              sensor_height_convert = "all_m"))
  expect_identical(unlist(st4$verdicts), unlist(st3$verdicts))
  expect_equal(flags_of(o4), flags_of(o3), check.attributes = FALSE)
})

test_that("re-checking twice does not record the same conversion twice", {
  skip_on_cran()
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  run <- function(f, ...) suppressWarnings(suppressMessages(f(...)))

  o1   <- withr::local_tempdir()
  st1  <- run(run_pipeline, mdb_config(fx, o1, validate_only = TRUE))
  snap <- st1$state_after_clean

  n <- function() sum(vapply(mebr:::.transform_env$records, length, integer(1)))
  o2 <- withr::local_tempdir()
  run(run_revalidate, snap, mdb_config(fx, o2, validate_only = TRUE,
                                       sensor_height_convert = "all_m"))
  first <- n()
  o3 <- withr::local_tempdir()
  run(run_revalidate, snap, mdb_config(fx, o3, validate_only = TRUE,
                                       sensor_height_convert = "all_m"))
  # phase_clean resets the accumulator at its start and a resume skips that, so
  # without the rewind in run_revalidate the second re-check would append its
  # conversion on top of the first and the report would grow a duplicate row.
  expect_identical(n(), first)
})

test_that("the app's resume-or-run-in-full loop survives an answer it cannot resume", {
  skip_on_cran()
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))

  # The same six lines the worker in app_server.R runs, kept here because the
  # worker's own body is a closure handed to callr and cannot be reached by a
  # test. What is being checked is the shape: resume when allowed, fall back on
  # the refusal and only on the refusal, and re-arm from whatever ran.
  prev <- NULL; modes <- character(0)
  check <- function(...) {
    out <- withr::local_tempdir()
    cfg <- mdb_config(fx, out, validate_only = TRUE, ...)
    st <- suppressWarnings(suppressMessages(
      if (is.null(prev)) { modes <<- c(modes, "full"); run_pipeline(cfg) }
      else tryCatch({ modes <<- c(modes, "resume"); run_revalidate(prev, cfg) },
                    mebr_cannot_resume = function(e) {
                      modes[length(modes)] <<- "fallback"; run_pipeline(cfg) })))
    prev <<- st$state_after_clean
    st
  }

  check()                                          # first check
  check(sensor_height_convert = "all_m")           # an answer applied after clean
  check(geo_apply_decimal_restore = TRUE)          # an answer applied inside clean
  # The fall-back run re-arms the snapshot under its own answers, so holding that
  # answer steady resumes again. Dropping it would refuse, for the same reason
  # setting it did.
  st <- check(geo_apply_decimal_restore = TRUE)
  expect_identical(modes, c("full", "resume", "fallback", "resume"))
  expect_false(is.null(prev))
  expect_identical(unname(unlist(st$verdicts)), "PASS")
})

# ---- the build resume ------------------------------------------------------

test_that("a build refuses a state it was not validated for", {
  dir <- fixture_dir(); out <- withr::local_tempdir()
  cfg <- mdb_config(dir, out)
  expect_error(run_build(list(norm = list()), cfg), "run_pipeline")
  expect_error(run_build(NULL, cfg), "run_pipeline")

  before <- mebr:::.mdb_resume_inputs(mdb_config(dir, out, validate_only = TRUE))
  # A review-as-submitted build on a state checked normally would package
  # coordinates the check never saw.
  review <- mdb_config(dir, out, geo_review_as_submitted = TRUE)
  expect_error(run_build(list(run_inputs = before), review),
               "review-as-submitted", class = "mebr_cannot_resume")
})

test_that("a build may still differ in what only the report reads", {
  dir <- fixture_dir()
  before <- mebr:::.mdb_resume_inputs(
    mdb_config(dir, withr::local_tempdir(), validate_only = TRUE))
  # The output folder and the submitter's confirmations are not part of the
  # state, so requiring them to match would refuse every real build.
  cfg <- mdb_config(dir, withr::local_tempdir(),
                    submitter_confirmations = list(heights = "cm"))
  expect_true(mebr:::.mdb_check_run_inputs(before, cfg))
})

test_that("a resumed build passes the confirmed sheet roles to assembly", {
  # Assembly maps sheets to BEXIS slots through the option
  # mebr.sheet_reclassify, and the export names a review-only bundle from
  # mebr.geo_review_as_submitted; run_pipeline() restores both when it returns.
  # A resumed build that did not set them would package the sheets under their
  # submitted roles and say nothing.
  dir <- fixture_dir(); out <- withr::local_tempdir()
  roles <- c("Vegetation data" = "VEGETATION_METADATA")
  cfg <- mdb_config(dir, out, sheet_reclassify = roles,
                    geo_review_as_submitted = TRUE)
  before <- mebr:::.mdb_resume_inputs(
    mdb_config(dir, out, validate_only = TRUE, sheet_reclassify = roles,
               geo_review_as_submitted = TRUE))

  seen <- list()
  testthat::local_mocked_bindings(
    phase_assemble = function(state, columns) {
      seen$reclassify <<- getOption("mebr.sheet_reclassify")
      seen$review     <<- getOption("mebr.geo_review_as_submitted")
      state
    },
    phase_export = function(state, output_dir) state,
    phase_report = function(state, ...) state,
    print_run_summary = function(...) invisible(NULL),
    .package = "mebr")

  suppressMessages(run_build(list(run_inputs = before), cfg))
  expect_identical(seen$reclassify, roles)
  expect_true(seen$review)
  # And restored afterwards, so the next run in this process starts clean.
  expect_null(getOption("mebr.sheet_reclassify"))
})

test_that("only a validate-only run offers a state to resume from", {
  skip_on_cran()
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  out <- withr::local_tempdir()
  st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(fx, out, reference_year = 2026L))))
  # A full run is never resumed from, so it carries no snapshot and nothing is
  # retained for it.
  expect_null(st$state_after_clean)
})
