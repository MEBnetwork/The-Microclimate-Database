# What the app says about a file it rejected.
#
# - The Findings tab never tells a rejected file "nothing here blocks your
#   submission ... you're good to build and send". For a rejected file it goes
#   by the verdict, not by whether a finding is Critical, because what blocks a
#   rejected file is its structure, which need not be a Critical finding at all.
# - The rejected result names the cause when it is known, and gives the general
#   guess ("The file's structure didn't match ...") only when it is not.

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")

test_that("a rejected file is never told that nothing blocks it", {
  advisory <- data.frame(sheet = "METADATA", column = c("A", "B"),
                         severity = c("Major", "Minor"),
                         flag_code = "SCHEMA_EMPTY_COLUMN", stringsAsFactors = FALSE)
  critical <- advisory; critical$severity[1] <- "Critical"
  howto <- function(fl, v) html_of(mebr:::.app_findings_howto(fl, c(X = v)))
  # A pass and a fail read as before.
  expect_match(howto(advisory, "PASS"), "nothing here blocks your submission")
  expect_match(howto(critical, "FAIL"), "How to fix your submission")
  for (fl in list(advisory, critical)) {
    rej <- howto(fl, "REJECTED")
    expect_false(grepl("nothing here blocks", rej, fixed = TRUE))
    expect_false(grepl("good to build", rej, fixed = TRUE))
    expect_match(rej, "could not be processed")
    expect_match(rej, "Correct your file and upload it again.", fixed = TRUE)
  }
  # Without a verdict (the old call) nothing changes either.
  expect_match(html_of(mebr:::.app_findings_howto(advisory)), "nothing here blocks")
})

test_that("a rejected result says why when the reason is known", {
  rv <- list(dl_kind = NULL, proc = NULL, mode = NULL, build_note = NULL,
    verdicts = c(X = "REJECTED"), sheet_detections = list(), has_heights = FALSE,
    height_detections = list(), unit_detections = list(), geo_transforms = NULL,
    meta_preview = NULL, decimal_restore = FALSE,
    flags = data.frame(severity = "Minor", flag_code = "SCHEMA_EMPTY_COLUMN",
                       sheet = "METADATA", column = "A", stringsAsFactors = FALSE))
  generic <- "structure didn"
  # Unknown: the general wording, as before.
  expect_match(html_of(mebr:::.render_verdict_banner(rv)), generic)
  # Every reason the rejection diagnostic can give has its own wording.
  codes <- unlist(mebr:::REJECTION_REASONS, use.names = FALSE)
  expect_setequal(names(mebr:::.APP_REJECT_REASON_TEXT), codes)
  for (code in codes) {
    rv$reject_reasons <- code
    h <- html_of(mebr:::.render_verdict_banner(rv))
    expect_false(grepl(generic, h, fixed = TRUE), info = code)
    expect_match(h, mebr:::.app_reject_reason_text(code), fixed = TRUE, info = code)
    expect_match(h, "Correct your file and upload it again.", fixed = TRUE, info = code)
  }
  expect_match(mebr:::.app_reject_reason_text("missing_timeseries"), "Time column")
  expect_match(mebr:::.app_reject_reason_text("timeseries_no_values"),
               "cannot be accepted without measurement data")
  # Two reasons, both said.
  rv$reject_reasons <- c("missing_metadata", "missing_people")
  h <- html_of(mebr:::.render_verdict_banner(rv))
  expect_match(h, "no Metadata sheet")
  expect_match(h, "no People sheet")
  # A code the app has no wording for falls back to the general one.
  rv$reject_reasons <- "something_new"
  expect_match(html_of(mebr:::.render_verdict_banner(rv)), generic)
  # And the reason never leaks onto a file that was not rejected.
  rv$verdicts <- c(X = "FAIL"); rv$reject_reasons <- "missing_timeseries"
  expect_false(grepl("measurements we can read",
                     html_of(mebr:::.render_verdict_banner(rv)), fixed = TRUE))
})

test_that("a rejected file with no Critical finding says why, and nothing about building (end to end)", {
  # Readings with no value column: the file cannot be assembled, so it is
  # rejected, while every finding on it is advisory.
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "readxl", "withr"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_app_worker()
  keys_only <- function(ts) ts[, setdiff(names(ts), "clim_ts_values"), drop = FALSE]
  got <- check_in_app(example_pass_variant(edit_timeseries = keys_only), build = TRUE)
  expect_identical(got$verdict, "REJECTED")
  expect_identical(got$reasons, "timeseries_no_values")
  expect_false("Critical" %in% got$severities)
  expect_false(grepl("nothing here blocks", got$findings, fixed = TRUE))
  expect_false(grepl("good to build", got$findings, fixed = TRUE))
  expect_match(got$findings, "could not be processed")
  expect_match(got$banner, mebr:::.app_reject_reason_text("timeseries_no_values"),
               fixed = TRUE)
  expect_false(grepl("structure didn", got$banner, fixed = TRUE))
  # Before the build the button offers what a rejected file gets: the report.
  expect_false(grepl("workbook", got$banner, fixed = TRUE))

  # The build makes the rejection report and no review workbook, and the screen
  # says so. It keeps the reason the Findings tab points at, and does not tell a
  # file with no Critical finding to resolve them.
  expect_true(any(grepl("_REJECTED[.]pdf$", got$dl_names)))
  expect_false(any(grepl("_for_review[.]xlsx$", got$dl_names)))
  expect_match(got$download_name, "-report[.]zip$")
  expect_match(got$built_banner, "Your report is ready")
  expect_match(got$built_banner, "Download report (.zip)", fixed = TRUE)
  expect_false(grepl("workbook", got$built_banner, fixed = TRUE))
  expect_match(got$built_banner, mebr:::.app_reject_reason_text("timeseries_no_values"),
               fixed = TRUE)
  expect_match(got$built_findings, "problem named at the top of the page")
  expect_false(grepl("Critical findings are resolved", got$built_progress, fixed = TRUE))
  expect_match(got$built_progress, "for a file that could not be processed")
  # The Review tab says what was built: the report, not a package.
  expect_match(got$built_review, "Your report has been built.", fixed = TRUE)
  expect_false(grepl("package has been built", got$built_review, fixed = TRUE))
})

test_that("the screen after a rejected file's build names only the report", {
  # The same words without a run: what the banner and the stepper say once the
  # build has made a rejection report and nothing else.
  rv <- list(proc = NULL, mode = "generate", build_note = NULL,
    verdicts = c(X = "REJECTED"), reject_reasons = "missing_people",
    dl_kind = "revision", dl_dir = tempdir(), dl_names = "X_REJECTED.pdf", dl_id = "X",
    sheet_detections = list(), has_heights = FALSE, height_detections = list(),
    unit_detections = list(), geo_transforms = NULL, meta_preview = NULL,
    decimal_restore = FALSE, flags = data.frame(severity = "Minor",
      flag_code = "SCHEMA_EMPTY_COLUMN", sheet = "METADATA", column = "A",
      stringsAsFactors = FALSE))
  h <- html_of(mebr:::.render_verdict_banner(rv))
  expect_match(h, "Your report is ready")
  expect_match(h, "no People sheet")
  expect_false(grepl("workbook", h, fixed = TRUE))
  expect_identical(mebr:::.app_download_name(rv), "X-report.zip")
  done <- html_of(mebr:::.render_stepper(c(rv, list(stage_max = 6L, cumulative_secs = 7,
                                                    review = FALSE, log = character()))))
  expect_match(done, paste("Report ready. No submission package is built for a",
                           "file that could not be processed."), fixed = TRUE)
  expect_false(grepl("Critical findings", done, fixed = TRUE))
  running <- html_of(mebr:::.render_stepper_caption(list(proc = TRUE, stage_max = 5L,
    mode = "generate", review = FALSE, verdicts = c(X = "REJECTED")), NULL))
  expect_match(running, "for a file that could not be processed")
  # A failing file's build, with its workbook, reads as before.
  rv$verdicts <- c(X = "FAIL"); rv$dl_names <- c("X-report.pdf", "X_for_review.xlsx")
  h <- html_of(mebr:::.render_verdict_banner(rv))
  expect_match(h, "Your report and workbook are ready")
  expect_identical(mebr:::.app_download_name(rv), "X-report-and-workbook.zip")
  # The rejected empty Findings tab points at the same place.
  expect_match(mebr:::.app_findings_empty_message(NULL, c(X = "REJECTED")),
               "problem named at the top of the page")
})

test_that("a fail that only needs the unit answered is sent to the Review tab", {
  # The banner sends this submitter to the Review tab, and the Findings tab does
  # the same. Otherwise, the Findings tab would tell the submitter to build the
  # report and correct the file, although nothing in the file needs to change.
  fl <- data.frame(severity = c("Critical", "Minor"),
                   flag_code = c("MC_UNIT_MISSING", "SCHEMA_EMPTY_COLUMN"),
                   stringsAsFactors = FALSE)
  h <- html_of(mebr:::.app_findings_howto(fl, c(X = "FAIL"), answerable = TRUE))
  expect_match(h, "Tell us the unit on the")
  expect_match(h, "data-tab=\"Verify\"", fixed = TRUE)
  expect_match(h, "nothing in your file needs to change")
  expect_false(grepl("upload it again|Build and download", h))
  # Any other fail still says to correct the file and upload it again.
  h <- html_of(mebr:::.app_findings_howto(fl, c(X = "FAIL")))
  expect_match(h, "Correct your file and upload it again")
})
