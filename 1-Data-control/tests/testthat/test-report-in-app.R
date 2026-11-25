# The PDF the app builds describes the app's download and speaks to the
# submitter (v0.9.95). This prevents a failing file's report built in the app
# from saying it was "produced outside the submission app", from pointing to a
# data/ folder and a transformations CSV the download does not hold, and from
# printing a literal "<id>_for_review.xlsx". A batch run's report keeps its own
# wording, for its output folder.

# ExamplePass with a licence MDB does not accept, so it fails with one Critical.
.fail_fixture <- function(dir) {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  wb <- openxlsx::loadWorkbook(fx)
  hdr <- names(openxlsx::read.xlsx(wb, "Metadata", rows = 1:2))
  openxlsx::writeData(wb, "Metadata", "No", startCol = which(hdr == "Licence"),
                      startRow = 2L, colNames = FALSE)
  # An author's address with an underscore (test-report-authors.R), so the
  # full render shows its mail link compiles.
  ph <- names(openxlsx::read.xlsx(wb, "People", rows = 1:2))
  openxlsx::writeData(wb, "People", "firstnamea_lastnamea@example.org",
                      startCol = which(ph == "Email"), startRow = 2L, colNames = FALSE)
  p <- file.path(dir, "FailCase.xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}

# The .tex of the one report a run made, as one string. `confs` is the record
# of answers the app hands the build.
.run_tex <- function(dir, out, in_app, confs = NULL) {
  withr::local_options(mebr.submitter_app = in_app)
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, reference_year = 2026L,
                            submitter_confirmations = confs))))
  tex <- list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE)
  testthat::expect_length(tex, 1L)
  list(verdict = unname(st$verdicts),
       pdf = length(list.files(out, "-report[.]pdf$", recursive = TRUE)) == 1L,
       tex = paste(readLines(tex[[1]], warn = FALSE), collapse = " "))
}

test_that("a failing file's PDF built in the app describes the app's download", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  dir <- withr::local_tempdir()
  .fail_fixture(dir)

  app <- .run_tex(dir, withr::local_tempdir(), in_app = TRUE)
  expect_identical(app$verdict, "FAIL")
  tex <- app$tex
  # The author's address links to the whole address, and the PDF compiles.
  expect_true(app$pdf)
  expect_match(tex, "\\href{mailto:firstnamea_lastnamea@example.org}", fixed = TRUE)
  # The workbook by its own name, never the placeholder.
  expect_match(tex, "Open the review workbook, \\texttt{FailCase\\_for\\_review.xlsx},",
               fixed = TRUE)
  expect_false(grepl("<id>", tex, fixed = TRUE))
  # Where it is: in the download. No data/ folder, no transformations CSV.
  expect_match(tex, "FailCase\\_for\\_review.xlsx} file in your download", fixed = TRUE)
  expect_false(grepl("data/", tex, fixed = TRUE))
  expect_false(grepl("transformations.csv", tex, fixed = TRUE))
  expect_false(grepl("map.html", tex, fixed = TRUE))
  # Built in the app with an empty record. The licence question was open and
  # never answered (the FAIL route "Build the report and workbook anyway"), so
  # the record says no answer was recorded, never that none was needed.
  expect_false(grepl("outside the submission app", tex, fixed = TRUE))
  expect_match(tex, "No answers were recorded in the app before this report was built.",
               fixed = TRUE)
  expect_false(grepl("Nothing needed your confirmation", tex, fixed = TRUE))
  # Section 8 of the report cuts long tables for readability, with a footer row
  # that points to the full listing. When the app builds only the report and the
  # workbook (no submission package), that row names the review workbook alone,
  # because this download holds no metadata CSV. A package and a batch run hold
  # the metadata CSV too, so there it names both.
  expect_match(tex, "pointing to the full listing in the review workbook.", fixed = TRUE)
  expect_false(grepl("metadata CSV", tex, fixed = TRUE))

  # A batch run keeps its wording, and says where its own files are.
  batch <- .run_tex(dir, withr::local_tempdir(), in_app = FALSE)$tex
  expect_match(batch, "outside the submission app", fixed = TRUE)
  expect_match(batch, "the review workbook and the metadata CSV.", fixed = TRUE)
  expect_match(batch, "FailCase\\_for\\_review.xlsx} file next to this report", fixed = TRUE)
  expect_match(batch, "\\texttt{data/FailCase-transformations.csv}", fixed = TRUE)
  expect_match(batch, "Open the review workbook, \\texttt{FailCase\\_for\\_review.xlsx},",
               fixed = TRUE)
  expect_false(grepl("<id>", batch, fixed = TRUE))
})

test_that("the record's closing line names what was built with the report", {
  # Run from the template's own section 6, on a record the app hands over.
  rmd <- testthat::test_path("..", "..", "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  from <- grep("^```[{]r submitter-confirmations", src)
  to <- from + grep("^```$", src[(from + 1L):length(src)])[1]
  code <- src[(from + 1L):(to - 1L)]
  conf <- list(list(class = "confirmed_as_is", topic = "Sensor heights", subject = "",
                    question = "What unit?", answer = "Centimetres", asked = "No change.",
                    stage = NA_character_))
  sec6 <- function(built, confs = conf, in_app = TRUE) {
    env <- new.env(parent = asNamespace("mebr"))
    env$params <- list(submitter_confirmations = confs, package_built = built,
                       in_app = in_app, transformations = data.frame())
    env$render_meta_table <- function(...) invisible(NULL)
    paste(utils::capture.output(eval(parse(text = code), envir = env)), collapse = " ")
  }
  expect_match(sec6(TRUE), "before this package was built", fixed = TRUE)
  expect_match(sec6(TRUE), "These values were packaged unchanged.", fixed = TRUE)
  expect_match(sec6(FALSE), "before this report was built", fixed = TRUE)
  expect_match(sec6(FALSE), "These values were left unchanged.", fixed = TRUE)
  expect_false(grepl("package", sec6(FALSE), fixed = TRUE))
  expect_match(sec6(TRUE, list()), "No answers were recorded in the app before this package was built.",
               fixed = TRUE)
  # An empty record is not known to mean that nothing was asked: a failing
  # file's report is built with its questions still open.
  for (b in c(TRUE, FALSE))
    expect_false(grepl("needed", sec6(b, list()), fixed = TRUE), info = b)
  expect_match(sec6(NA, list(), in_app = FALSE), "outside the submission app", fixed = TRUE)

  # A record that holds only notes on what was built, the "anyway" note and the
  # answers left unapplied among them, holds no answer: it ends as an empty
  # record does, its rows still listed above.
  note <- function(asked, q = "Not ready to build?", a = "Build the report and workbook anyway")
    list(class = "scope", topic = "What you asked us to build", subject = "", question = q,
         answer = a, asked = asked, stage = NA_character_)
  only <- list(note("You built the report and workbook with 1 question on the Review tab still unanswered: 'Tell us the unit of your temperature values'."),
               note("You built the report and workbook with 1 answer on the Review tab not yet applied, so it is not in this report: 'Choose a licence for the rows that give no licence'."))
  out <- sec6(FALSE, only)
  expect_match(out, "6.1 What you chose to build", fixed = TRUE)
  expect_false(grepl("These answers were given", out, fixed = TRUE))
  expect_match(out, "No answers were recorded in the app before this report was built.",
               fixed = TRUE)
  expect_identical(lengths(regmatches(out, gregexpr("No answers were recorded", out, fixed = TRUE))), 1L)
  # Said after the rows, where the closing sentence stood.
  expect_gt(regexpr("No answers were recorded", out, fixed = TRUE)[[1]],
            regexpr("6.1 What you chose to build", out, fixed = TRUE)[[1]])
  # An answer beside them, a coordinate decision or the answer to the Major
  # findings question included, keeps the closing sentence.
  geo <- note("You chose to set the coordinate system to WGS84 (degrees). The report and workbook describe your data as you sent it, so they show your coordinates as you sent them.",
              "Which should we build?", "Build as EPSG:4326 (degrees)")
  geo$topic <- "Coordinates"
  major <- note("The report and workbook show where each finding is. Correct your file and upload it again.",
                "You have 4 Major findings. Look at them before you build?",
                "I'll correct my file first: build the report and workbook")
  major$topic <- "Major findings"
  for (answer in list(geo, major, conf[[1]])) {
    out2 <- sec6(FALSE, c(only, list(answer)))
    expect_match(out2, "These answers were given in the submission app before this report was built.",
                 fixed = TRUE)
    expect_false(grepl("No answers were recorded", out2, fixed = TRUE))
  }
})

test_that("the record of answers is never cut, however many rows and however long", {
  # Section 6 is not put through the Metadata table's cap of 45 rows or its cut
  # of a cell at 250 characters (render_meta_table). Otherwise the last answers
  # of a long record, e.g., a shared-day answer, would be hidden behind "... and
  # 23 more rows - see the METADATA tab of the review workbook and the metadata
  # CSV", which do not hold the record.
  skip_if_not_installed("kableExtra")
  rmd <- testthat::test_path("..", "..", "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  from <- grep("^```[{]r submitter-confirmations", src)
  to <- from + grep("^```$", src[(from + 1L):length(src)])[1]
  code <- src[(from + 1L):(to - 1L)]
  n <- 60L
  confs <- lapply(seq_len(n), function(i)
    list(class = "changed_on_request", topic = "Campaigns", subject = sprintf("logger%02d", i),
         question = "Give each campaign its own Raw_data_identifier?", answer = "Yes",
         asked = sprintf("Give each campaign of logger%02d its own Raw_data_identifier.", i),
         stage = "campaign_split"))
  long <- paste(c(rep("word", 120), "endmarker"), collapse = " ")
  confs[[n]]$question <- long
  env <- new.env(parent = asNamespace("mebr"))
  env$params <- list(submitter_confirmations = confs, package_built = TRUE, in_app = TRUE,
                     transformations = data.frame(stage = "campaign_split"))
  out <- paste(utils::capture.output(eval(parse(text = code), envir = env)), collapse = " ")
  for (i in seq_len(n)) expect_match(out, sprintf("logger%02d", i), fixed = TRUE, info = i)
  expect_true(nchar(long) > 250L)
  expect_match(out, long, fixed = TRUE)
  expect_false(grepl("more rows", out, fixed = TRUE))
  expect_false(grepl("truncated", out, fixed = TRUE))
  expect_false(grepl("METADATA tab", out, fixed = TRUE))
})

test_that("a capped metadata table names the metadata CSV only where there is one", {
  skip_if_not_installed("kableExtra")
  df <- data.frame(META_ID = as.character(1:50), LATITUDE = "50.1",
                   stringsAsFactors = FALSE)
  out <- function(...) paste(utils::capture.output(mebr:::render_meta_table(df, ...)),
                             collapse = " ")
  expect_match(out(), "see the METADATA tab of the review workbook and the metadata CSV.",
               fixed = TRUE)
  wb_only <- out(csv = FALSE)
  expect_match(wb_only, "5 more rows - see the METADATA tab of the review workbook.",
               fixed = TRUE)
  expect_false(grepl("metadata CSV", wb_only, fixed = TRUE))
})

# The answers that change nothing in the data are recorded as well: a pair of
# copied series answered "Yes, or not sure" and a No to the campaign question,
# beside a pair answered No, in the words checked in .rec_lines below. The
# record is built as the app builds it (.app_submitter_confirmations).
.record_of_answers <- function() {
  dd <- list(list(key = "S1|clim_ts_values|S2|clim_ts_values", a = "S1", b = "S2", pair = "p1"),
             list(key = "S3|clim_ts_values|S4|clim_ts_values", a = "S3", b = "S4", pair = "p2"))
  cd <- list(list(id = "L1", sensor_code = "T1", campaigns = data.frame()))
  get <- function(id) switch(id, verify_dupser_1 = "yes", verify_dupser_2 = "no",
                             verify_campaign = "no", NULL)
  mebr:::.app_submitter_confirmations(list(dup_series_detections = dd, campaign_detections = cd),
    get, dup_series_not_copies = c(`S3|clim_ts_values|S4|clim_ts_values` = "S3 and S4"),
    record_geo = FALSE)
}
.rec_lines <- c(
  no   = paste("You confirmed that S3 and S4 are not a copy: the sensors recorded these values.",
               "The finding stays as a Major finding."),
  yes  = paste("You indicated that S1 and S2 are a copy, or that you are not sure: please correct",
               "your file. The finding stays as a Critical finding."),
  camp = paste("You chose to leave L1 as it is: please give each campaign its own",
               "Raw_data_identifier in your file. The finding stays as a Critical finding."))
# LaTeX text as words: the escaped underscore (a backslash before it, and the
# line-break hint the tables add after it) back to a plain one, and any run of
# space or line breaks as one space.
.tex_words <- function(x) {
  bs <- intToUtf8(92L)
  x <- gsub(paste0(bs, "allowbreak{}"), "", x, fixed = TRUE)
  gsub("[[:space:]]+", " ", gsub(paste0(bs, "_"), "_", x, fixed = TRUE))
}

test_that("the record lists a No on a copied series as confirmed, a Yes and a campaign No as left to the file", {
  skip_if_not_installed("kableExtra")
  rmd <- testthat::test_path("..", "..", "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  from <- grep("^```[{]r submitter-confirmations", src)
  to <- from + grep("^```$", src[(from + 1L):length(src)])[1]
  code <- src[(from + 1L):(to - 1L)]
  confs <- .record_of_answers()
  expect_identical(vapply(confs, `[[`, "", "asked"), unname(.rec_lines))
  # The No confirms a finding; the Yes and the campaign No leave the fix to the
  # file, which "Findings you confirmed as correct" is not.
  expect_identical(vapply(confs, `[[`, "", "class"),
                   c("confirmed_as_is", "settle_in_file", "settle_in_file"))
  env <- new.env(parent = asNamespace("mebr"))
  env$params <- list(submitter_confirmations = confs, package_built = FALSE, in_app = TRUE,
                     transformations = data.frame())
  out <- paste(utils::capture.output(eval(parse(text = code), envir = env)), collapse = " ")
  # LaTeX escapes the underscore; the rest reads as below.
  txt <- .tex_words(out)
  expect_match(txt, paste("## 6.1 Findings you confirmed as correct Each of these was presented to",
                          "you as a choice, and you chose to leave the data as you sent it. These",
                          "values were left unchanged."), fixed = TRUE)
  expect_match(txt, paste("## 6.2 Questions you chose to settle in your file Each of these was",
                          "presented to you as a choice, and you chose to correct your file",
                          "yourself. Nothing was changed for them in this report."), fixed = TRUE)
  expect_false(grepl("## 6.3", txt, fixed = TRUE))
  expect_false(grepl("put to you", txt, fixed = TRUE))
  # Each line in its block.
  expect_true(regexpr(.rec_lines[["no"]], txt, fixed = TRUE) < regexpr("## 6.2", txt, fixed = TRUE))
  for (l in .rec_lines[c("yes", "camp")])
    expect_true(regexpr(l, txt, fixed = TRUE) > regexpr("## 6.2", txt, fixed = TRUE), info = l)
  for (l in .rec_lines) expect_match(txt, l, fixed = TRUE)
  # The copied pair's question carries its evidence, as the finding words it.
  expect_match(txt, "really record them? p1", fixed = TRUE)
  expect_match(txt, "Copied series", fixed = TRUE)
  expect_match(txt, "Campaigns", fixed = TRUE)
  expect_match(txt, "No, or I am not sure: I'll correct my file (the submission stays blocked)", fixed = TRUE)
  expect_match(txt, "No, leave them as they are (the submission stays blocked)", fixed = TRUE)
})

test_that("a failing file's PDF built in the app prints those answers in its record", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  dir <- withr::local_tempdir()
  .fail_fixture(dir)
  app <- .run_tex(dir, withr::local_tempdir(), in_app = TRUE, confs = .record_of_answers())
  expect_true(app$pdf)
  tex <- .tex_words(app$tex)
  expect_match(tex, "Findings you confirmed as correct", fixed = TRUE)
  expect_match(tex, "Questions you chose to settle in your file", fixed = TRUE)
  expect_false(grepl("No answers were recorded", tex, fixed = TRUE))
  for (l in .rec_lines) expect_match(tex, l, fixed = TRUE)
})
