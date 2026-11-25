# The submission/ bundle (build_submission_bundles.R): the curator-facing copies
# a submitter downloads. Beyond the report / workbook / archive / source, it
# carries the canonical per-sheet CSVs under csv/, because BEXIS publishes those
# for direct download - the processed data must be readable without decrypting
# the BEXIS archive and without falling back to the unprocessed source file.

# A minimal .../PASS/<id> dataset folder shaped like a real export.
mk_dataset_dir <- function(id = "DS", with_csv = TRUE) {
  root <- file.path(tempfile("pass_"), id)
  dir.create(file.path(root, "data"), recursive = TRUE)
  writeLines("pdf",  file.path(root, paste0(id, "-report.pdf")))
  writeLines("xlsx", file.path(root, paste0(id, "_for_review.xlsx")))
  writeLines("zip",  file.path(root, "data", paste0(id, "-BEXIS.zip")))
  writeLines("readme", file.path(root, "data", "_README.txt"))
  if (with_csv) {
    dir.create(file.path(root, "data", "csv"), recursive = TRUE)
    writeLines("a,b", file.path(root, "data", "csv", paste0(id, "-metadata.csv")))
    writeLines("a,b", file.path(root, "data", "csv", paste0(id, "-timeseries.csv")))
  }
  root
}

test_that("the bundle carries the canonical CSVs under csv/", {
  d <- mk_dataset_dir("DS")
  res <- mebr:::build_submission_bundle(d)
  sub <- file.path(d, "submission")
  # The four curator-facing files stay at the TOP level of the bundle.
  expect_true(file.exists(file.path(sub, "DS-report.pdf")))
  expect_true(file.exists(file.path(sub, "DS_for_review.xlsx")))
  expect_true(file.exists(file.path(sub, "DS-BEXIS.zip")))
  # ... and the CSVs arrive in their own folder, not flattened among them.
  expect_true(dir.exists(file.path(sub, "csv")))
  expect_true(file.exists(file.path(sub, "csv", "DS-metadata.csv")))
  expect_true(file.exists(file.path(sub, "csv", "DS-timeseries.csv")))
  expect_true(all(c("csv/DS-metadata.csv", "csv/DS-timeseries.csv") %in% res$copied))
  # The data/ README is deliberately NOT copied: its paths describe the data/
  # layout and would misdirect a reader from inside the bundle.
  expect_false(file.exists(file.path(sub, "csv", "_README.txt")))
  expect_false(file.exists(file.path(sub, "_README.txt")))
})

test_that("a dataset with no canonical CSVs still bundles, and says what is missing", {
  d <- mk_dataset_dir("DS", with_csv = FALSE)
  res <- mebr:::build_submission_bundle(d)
  expect_true(file.exists(file.path(d, "submission", "DS-report.pdf")))
  expect_false(dir.exists(file.path(d, "submission", "csv")))
  expect_true(any(grepl("^csv", res$missing)))
})

test_that("re-running the bundle is idempotent (overwrites, never duplicates)", {
  d <- mk_dataset_dir("DS")
  mebr:::build_submission_bundle(d)
  res <- mebr:::build_submission_bundle(d)
  csvs <- list.files(file.path(d, "submission", "csv"))
  expect_identical(sort(csvs), c("DS-metadata.csv", "DS-timeseries.csv"))
  expect_length(res$copied[grepl("csv/", res$copied)], 2L)
})
