# What a submitter downloads and is told after a build (v0.9.95): the banner's
# size is the size of the zip the button gives, a small one reads in kilobytes,
# and the list next to the button names what the zip holds.

html_of <- function(x) paste(as.character(x), collapse = " ")
text_of <- function(x) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(x))))

test_that("a size reads in kilobytes below a megabyte, never 0.0 MB", {
  # Sizes of three typical downloads: a rejection report (43 KB), a package of
  # 0.98 MB and one of 15.65 MB.
  expect_identical(mebr:::.app_fmt_size(43049), "42 KB")
  expect_identical(mebr:::.app_fmt_size(981997), "959 KB")
  expect_identical(mebr:::.app_fmt_size(15645653), "14.9 MB")
  expect_identical(mebr:::.app_fmt_size(300), "1 KB")
  expect_identical(mebr:::.app_fmt_size(1023 * 1024), "1.0 MB")
  for (x in list(NA_real_, 0, -1, NULL, numeric(0), Inf))
    expect_true(is.na(mebr:::.app_fmt_size(x)))
})

test_that("the download zip holds the csv folder's files", {
  skip_if_not_installed("zip")
  dir <- withr::local_tempdir()
  writeLines("pdf", file.path(dir, "X-report.pdf"))
  writeLines("xlsx", file.path(dir, "X-source.xlsx"))
  dir.create(file.path(dir, "csv"))
  writeLines("a,b", file.path(dir, "csv", "X-timeseries.csv"))
  zf <- file.path(withr::local_tempdir(), "download.zip")
  wd <- getwd()
  got <- mebr:::.app_zip_download(dir, list.files(dir), zf)
  expect_identical(getwd(), wd)
  expect_true(file.exists(got))
  inside <- utils::unzip(got, list = TRUE)$Name
  expect_true("csv/X-timeseries.csv" %in% inside)
  expect_true(all(c("X-report.pdf", "X-source.xlsx") %in% inside))
})

pkg_names <- c("csv", "X_for_review.xlsx", "X-BEXIS.zip", "X-report.pdf", "X-source.xlsx")

test_that("the package's note lists what the zip holds and the zip's own size", {
  skip_if_not_installed("shiny")
  rv <- list(dl_kind = "package", verdicts = c(X = "PASS"), dl_names = pkg_names,
             dl_bytes = 15645653)
  note <- text_of(mebr:::.banner_action(rv))
  expect_match(note, paste("PDF report, review workbook, encrypted archive,",
                           "your data as CSV files, and your source file · 14.9 MB"),
               fixed = TRUE)
  expect_false(grepl("about", note, fixed = TRUE))
  # The list is read from the file names, so a package whose archive is missing
  # does not claim one.
  rv$dl_names <- setdiff(pkg_names, "X-BEXIS.zip")
  expect_false(grepl("encrypted archive", text_of(mebr:::.banner_action(rv)), fixed = TRUE))
  # With no zip to measure, no size is guessed.
  rv$dl_bytes <- NULL
  note <- text_of(mebr:::.banner_action(rv))
  expect_false(grepl("MB|KB", note))
  expect_false(grepl("·", note, fixed = TRUE))
})

test_that("a small report's note reads in kilobytes", {
  skip_if_not_installed("shiny")
  rv <- list(dl_kind = "revision", verdicts = c(X = "REJECTED"),
             dl_names = "X_REJECTED.pdf", dl_bytes = 43049)
  note <- text_of(mebr:::.banner_action(rv))
  expect_match(note, "use it to correct your file, then upload it again · 42 KB",
               fixed = TRUE)
  expect_false(grepl("0.0 MB", note, fixed = TRUE))
  rv <- list(dl_kind = "revision", verdicts = c(X = "FAIL"), dl_bytes = 2324882,
             dl_names = c("X-report.pdf", "X_for_review.xlsx"))
  expect_match(text_of(mebr:::.banner_action(rv)),
               "use them to correct your file, then upload it again · 2.2 MB", fixed = TRUE)
})

test_that("a passing file's report and workbook are not said to need fixing", {
  skip_if_not_installed("shiny")
  # A passing file's report and workbook, built through "Build the report and
  # workbook first", are mainly for looking over the data, unless the
  # submitter's answers leave the fix to the file (e.g., "I'll correct my file
  # first"). This test gives no such answer, so the banner says to download them
  # to look over the data. This prevents it from saying "Download them to see
  # what to fix, then correct your file and upload it again." over a passing
  # file. A failing file's banner still says what to fix (the end of the test).
  rv <- list(dl_kind = "revision", verdicts = c(SamplePersonC = "PASS"), dl_bytes = 721010,
             dl_names = c("SamplePersonC-report.pdf", "SamplePersonC_for_review.xlsx"),
             proc = NULL, mode = NULL, build_note = NULL, has_heights = FALSE,
             sheet_detections = list(), height_detections = list(), unit_detections = list(),
             licence_detections = list(), missing_height_detections = list(),
             geo_transforms = NULL, meta_preview = NULL, decimal_restore = FALSE,
             licence_values = "CC-BY",
             flags = data.frame(severity = character(0), flag_code = character(0),
                                sheet = character(0), column = character(0),
                                stringsAsFactors = FALSE))
  note <- text_of(mebr:::.banner_action(rv))
  expect_match(note, "look them over before you build your package · 704 KB", fixed = TRUE)
  expect_match(note, "Back to build options", fixed = TRUE)
  b <- text_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE))
  expect_match(b, "Your report and workbook are ready", fixed = TRUE)
  expect_match(b, paste("Download them to look over your data. The review workbook",
                        "highlights the flagged cells. When you are ready, go back to",
                        "the build options to build your submission package."), fixed = TRUE)
  expect_false(grepl("correct your file", b, fixed = TRUE))
  # A failing file's still says what to fix.
  rv$verdicts <- c(SamplePersonC = "FAIL")
  expect_match(text_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE)),
               "Download them to see what to fix, then correct your file", fixed = TRUE)
})

test_that("the Review tab says what was built, not a package for a report", {
  skip_if_not_installed("shiny")
  built <- function(...) mebr:::.app_build_output(list(...))
  expect_identical(built(dl_kind = "package", dl_names = pkg_names), "package")
  expect_identical(built(dl_kind = "revision",
                         dl_names = c("X-report.pdf", "X_for_review.xlsx")),
                   "report_and_workbook")
  expect_identical(built(dl_kind = "revision", dl_names = "X_REJECTED.pdf"), "report")
  expect_null(built(mode = "validate", verdicts = c(X = "PASS")))
  # While it runs: a package only from a package build of a passing file.
  expect_identical(built(mode = "generate", verdicts = c(X = "PASS")), "package")
  expect_identical(built(mode = "generate", review = TRUE, verdicts = c(X = "PASS")),
                   "report_and_workbook")
  expect_identical(built(mode = "generate", verdicts = c(X = "FAIL")), "report_and_workbook")
  expect_identical(built(mode = "generate", verdicts = c(X = "REJECTED")), "report")

  settled <- function(b, confs = list(), all_pass = NULL) {
    a <- list(confs, n_back = 1L, built = b)
    if (!is.null(all_pass)) a$all_pass <- all_pass
    text_of(do.call(mebr:::.app_verify_settled_panel, a))
  }
  conf <- list(list(class = "confirmed_as_is", topic = "Sensor heights", subject = "",
                    question = "q", answer = "Centimetres", asked = "No change."))
  expect_match(settled("package"), "Your package has been built.", fixed = TRUE)
  rw <- settled("report_and_workbook", conf)
  expect_match(rw, "Your report and workbook have been built.", fixed = TRUE)
  expect_match(rw, "recorded in your PDF report", fixed = TRUE)
  expect_match(settled("package", conf), "These are the decisions it was built from",
               fixed = TRUE)
  rep <- settled("report", conf)
  expect_match(rep, "Your report has been built.", fixed = TRUE)
  # The rejection report does not print the record, so it is not said to.
  expect_false(grepl("recorded in your PDF report", rep, fixed = TRUE))
  for (b in c("report_and_workbook", "report"))
    expect_false(grepl("package has been built", settled(b), fixed = TRUE), info = b)
  expect_match(rep, "These are the decisions you made before it was built.", fixed = TRUE)
  expect_match(rep, "Go back and change a decision", fixed = TRUE)
  # When the record holds no decisions (here an empty record, for each kind of
  # build: package, report and workbook, rejection report), the panel the Review
  # tab shows after the build has no list of decisions to point to and none to
  # change. Its opening line then only says what was built, and its button back
  # uses the same words as the banner's link: "Back to the result", or "Back to
  # build options" when every dataset in the upload passed.
  for (b in c("package", "report_and_workbook", "report")) {
    none <- settled(b)
    expect_false(grepl("These are the decisions", none, fixed = TRUE), info = b)
    expect_false(grepl("recorded in your PDF report", none, fixed = TRUE), info = b)
    expect_false(grepl("change a decision", none, fixed = TRUE), info = b)
    expect_match(none, "Back to the result", fixed = TRUE, info = b)
  }
  expect_match(settled("package", all_pass = TRUE), "Back to build options", fixed = TRUE)
  # An empty record says only that nothing was recorded: a failing file's report
  # is built with its questions still open, so "none were needed" is not known.
  for (b in c("package", "report_and_workbook", "report")) {
    expect_match(settled(b), "No answers were recorded for this submission.",
                 fixed = TRUE, info = b)
    expect_false(grepl("needed", settled(b), fixed = TRUE), info = b)
  }

  busy <- function(b, confs = list())
    text_of(mebr:::.app_verify_busy_panel("generate", confs, building = b))
  expect_match(busy("package"), "Building your submission package", fixed = TRUE)
  expect_match(busy("report_and_workbook"), "Building your report and workbook", fixed = TRUE)
  expect_match(busy("report"), "Building your report", fixed = TRUE)
  for (b in c("report_and_workbook", "report"))
    expect_false(grepl("package", busy(b), fixed = TRUE), info = b)
  # A build with nothing confirmed applied no confirmations.
  for (b in c("package", "report_and_workbook", "report")) {
    expect_false(grepl("confirmations have been applied", busy(b), fixed = TRUE), info = b)
    expect_match(busy(b), "This page will update when the build finishes.", fixed = TRUE,
                 info = b)
    expect_match(busy(b, conf), "Your confirmations have been applied.", fixed = TRUE,
                 info = b)
  }
  expect_match(text_of(mebr:::.app_verify_busy_panel("validate")), "re-checking", fixed = TRUE)
})

test_that("a split upload's package names both its source files", {
  skip_if_not_installed("shiny")
  # A split upload: a workbook plus a timeseries CSV, each copied into the
  # package.
  split <- c("csv", "SamplePersonN_for_review.xlsx", "SamplePersonN-BEXIS.zip",
             "SamplePersonN-report.pdf", "SamplePersonN-source-TIMESERIES.csv",
             "SamplePersonN-source.xlsx")
  rv <- list(dl_kind = "package", verdicts = c(SamplePersonN = "PASS"), dl_names = split,
             dl_bytes = 525333)
  note <- text_of(mebr:::.banner_action(rv))
  expect_match(note, "your data as CSV files, and your source files · 513 KB", fixed = TRUE)
  expect_false(grepl("your source file ", note, fixed = TRUE))
  # One file, one source file.
  rv$dl_names <- pkg_names
  expect_match(text_of(mebr:::.banner_action(rv)), "and your source file ·", fixed = TRUE)
  # Counted off the source copies only, whatever the dataset is called.
  open <- c("csv", "Open-source_for_review.xlsx", "Open-source-BEXIS.zip",
            "Open-source-report.pdf", "Open-source-source.xlsx")
  expect_identical(tail(mebr:::.app_dl_parts(open), 1L), "your source file")
  # Before the build, from the files uploaded.
  pre <- list(dl_kind = NULL, mode = NULL, proc = NULL, build_note = NULL,
              verdicts = c(SamplePersonN = "PASS"), sheet_detections = list(),
              input_info = data.frame(name = c("SamplePersonN.xlsx", "TIMESERIES_SamplePersonN.csv"),
                                      size = c(1, 1)))
  expect_match(text_of(mebr:::.banner_action(pre)), "· your source files", fixed = TRUE)
  # And the PDF's "What to do next" box, run from the template.
  rmd <- testthat::test_path("..", "..", "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  from <- grep("^\\.render_next_steps <- function", src)
  to <- grep("^\\.licence_values <- local", src)
  env <- new.env(parent = asNamespace("mebr"))
  env$contact <- "beta_desk@example.org"
  eval(parse(text = src[from:(to - 1L)]), envir = env)
  out <- function(...) paste(utils::capture.output(env$.render_next_steps(...)), collapse = " ")
  expect_match(out(FALSE, built = TRUE, n_sources = 2L),
               "your data as CSV files, and your source files) to the MDB team", fixed = TRUE)
  expect_match(out(FALSE, built = TRUE, n_sources = 1L),
               "your data as CSV files, and your source file) to the MDB team", fixed = TRUE)
})

test_that("the build button names what the package will hold, the CSV files included", {
  skip_if_not_installed("shiny")
  rv <- list(dl_kind = NULL, mode = NULL, proc = NULL, build_note = NULL,
             verdicts = c(X = "PASS"), sheet_detections = list())
  note <- text_of(mebr:::.banner_action(rv))
  expect_match(note, paste("PDF report · review workbook · encrypted archive",
                           "· your data as CSV files · your source file"),
               fixed = TRUE)
  # And the download names the same things, read off a built package.
  expect_identical(mebr:::.app_package_parts(),
                   mebr:::.app_dl_parts(pkg_names))
})
