# What the error banner says when a run ends without a result.
#
# Three rules, all about who the banner points at:
#   - the raw R error is for us, so it sits only inside "Show technical details";
#   - when the worker itself died (killed, out of memory, crashed) the lead must
#     not blame the submitter's file, which may be perfectly fine;
#   - no advice to run the pipeline locally, which a submitter cannot act on.

.txt <- function(x) paste(as.character(x), collapse = " ")

# The banner split at the disclosure: what a submitter reads before opening it,
# and what is inside it.
.banner_parts <- function(rv) {
  h <- .txt(.render_verdict_banner(c(list(mode = NULL, proc = NULL,
                                          verdicts = NULL, notice = NULL), rv)))
  at <- regexpr("<details", h, fixed = TRUE)
  expect_true(at > 0)
  list(lead = substr(h, 1L, at - 1L), details = substr(h, at, nchar(h)))
}

test_that("the raw R error appears only inside the technical details", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  p <- .banner_parts(list(error = "Error in f(): object 'zz_raw' not found",
                          error_id = "ERR-x"))
  expect_false(grepl("zz_raw", p$lead, fixed = TRUE))
  expect_match(p$details, "Show technical details", fixed = TRUE)
  expect_match(p$details, "zz_raw", fixed = TRUE)
  # An ordinary pipeline error still asks the submitter to look at the file.
  expect_match(p$lead, "valid submission", fixed = TRUE)
})

test_that("a dead worker is never blamed on the submitter's file", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  blame <- "valid submission|could not be checked|file was too large|smaller file"
  # Each message below is one that callr can report when the worker dies, or the
  # generic wording the app uses when the worker is gone before its result can
  # be read. This prevents the app from answering any of them with "please make
  # sure it is a valid submission".
  for (m in c("R session crashed with exit code -9",
              "The worker stopped before returning a result.",
              "R session closed the process connection, killed")) {
    p <- .banner_parts(list(error = m, error_died = TRUE, error_id = "ERR-x"))
    expect_false(grepl(blame, p$lead, ignore.case = TRUE), info = m)
    expect_match(p$lead, "not a problem with your file", fixed = TRUE)
    expect_match(p$details, m, fixed = TRUE)          # the cause is still recorded
  }
  # A memory error from a worker that survived it is the same limit.
  lead <- .app_error_lead("Error: cannot allocate vector of size 3.2 Gb", died = FALSE)
  expect_match(lead, "on our side", fixed = TRUE)
})

test_that("the size estimate made before the run is still given when it died", {
  lead <- .app_error_lead("R session crashed with exit code -9", died = TRUE,
                          preflight = list(decision = "warn", est_peak_gib = 30,
                                           budget_gib = 32))
  expect_match(lead, "estimated it would need up to about 30 GB, against the 32 GB",
               fixed = TRUE)
  lead2 <- .app_error_lead("x", died = TRUE,
                           preflight = list(decision = "beyond_measured",
                                            est_peak_gib = NA_real_))
  expect_match(lead2, "bigger than anything we have measured", fixed = TRUE)
  expect_false(grepl("NA", lead2, fixed = TRUE))
})

test_that("no error wording sends the submitter off to run the pipeline locally", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  wd <- .app_watchdog_message(31 * 60, 30)
  texts <- c(
    wd,
    .app_error_lead("R session crashed with exit code -9", died = TRUE),
    .app_error_lead("Error: cannot allocate vector of size 3.2 Gb"),
    .app_error_lead("Error in f(): bad input"),
    .txt(.render_verdict_banner(list(mode = NULL, proc = NULL, verdicts = NULL,
                                     notice = NULL, error = wd, error_lead = wd))))
  for (t in texts) expect_false(grepl("locally|pipeline", t, ignore.case = TRUE),
                                info = t)
})
