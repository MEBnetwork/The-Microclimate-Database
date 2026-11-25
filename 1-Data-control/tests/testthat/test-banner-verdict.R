# The banner names the verdict in the words of the report and the package (PASS,
# FAIL, REJECTED), but only once nothing open in the app can change it.
# Otherwise a submitter could not tell a FAIL from a REJECTED until they had
# downloaded the files.

banner_txt <- function(rv) paste(as.character(.render_verdict_banner(rv, uncertain_acked = TRUE)),
                                 collapse = " ")

test_that("a final result names the verdict", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  fl <- data.frame(severity = "Critical", flag_code = "SCHEMA_EMPTY_COLUMN", sheet = "METADATA",
                   column = "Site_id", stringsAsFactors = FALSE)
  h <- banner_txt(list(mode = NULL, proc = NULL, verdicts = c(SiteA = "FAIL"), flags = fl))
  expect_match(h, "Verdict: FAIL", fixed = TRUE)
  expect_false(grepl("Needs changes", h, fixed = TRUE))
  h <- banner_txt(list(mode = NULL, proc = NULL, verdicts = c(SiteA = "REJECTED"), flags = fl))
  expect_match(h, "Verdict: REJECTED", fixed = TRUE)
  h <- banner_txt(list(mode = NULL, proc = NULL, verdicts = c(SiteA = "PASS"), dl_kind = "package"))
  expect_match(h, "Verdict: PASS", fixed = TRUE)
  h <- banner_txt(list(mode = NULL, proc = NULL, verdicts = c(SiteA = "FAIL"), dl_kind = "revision"))
  expect_match(h, "Verdict: FAIL", fixed = TRUE)
})

test_that("while a question in the app can still change it, the verdict is not named", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  # Every Critical is the campaign question: answering it can give a PASS.
  cd <- structure(list(list(id = "L1", sensor_code = "T1", campaigns = data.frame(
          start = c("2012-11-08", "2013-06-01"), end = c("2013-05-18", "2014-04-29"),
          site = c("1N", "10N"), readings = c(10L, 12L), identifier = c("L1", "L1_2017"),
          stringsAsFactors = FALSE))), n_repeated = 1L)
  rv <- list(mode = NULL, proc = NULL, verdicts = c(X = "FAIL"), unit_detections = list(),
             licence_detections = list(), missing_height_detections = list(), geo_transforms = NULL,
             meta_preview = NULL, decimal_restore = FALSE, campaign_detections = cd,
             flags = data.frame(severity = "Critical", flag_code = "CROSSREF_DUPLICATE_KEY",
                                sheet = "METADATA", column = "Metadata", stringsAsFactors = FALSE))
  h <- banner_txt(rv)
  expect_match(h, "Verdict: waiting for your answers", fixed = TRUE)
  expect_false(grepl("Verdict: FAIL", h, fixed = TRUE))
})
