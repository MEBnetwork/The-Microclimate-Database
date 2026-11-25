# "Email it to the MDB team": submitters email the submission package to us, and
# the places that say so are kept in one spot in the code, with the list of
# places written down, so the instruction can be changed in one go. The wording
# is .mdb_send_it() in R/config.R; its comment lists the places. These tests
# fail when one of them stops using it, or when the instruction is written out
# anywhere else in R/ or inst/.

.src_root <- function() normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
.ALT <- "beta_desk@example.org"

# A source file as one line of text, with whole-line comments left out (they
# describe the instruction, they do not give it) and pasted string pieces joined,
# in either quote ("... to the ", "MDB team" reads as "... to the MDB team").
.source_text <- function(path) {
  x <- readLines(path, warn = FALSE, encoding = "UTF-8")
  x <- x[!grepl("^[[:space:]]*#", x)]
  x <- paste(x, collapse = " ")
  gsub("[\"'][[:space:]]*,[[:space:]]*[\"']", " ", x)
}

# Telling someone to email, mail, send, submit or upload anything to the MDB
# team, to us, or to an address filled in later (%s), within one sentence. Not
# "Send this file to the MDB team" or "Please email this file to the MDB team"
# (the error report) or "Email the MDB team at" (feedback), which are not about
# the package. The only matches in R/ and inst/ outside config.R, when this was
# widened in v0.9.94, were those two error-report lines.
.SEND_RX <- paste0(
  "(?i)\\b(e-?mail|mail|send|submit|upload)\\s+(?!the\\s+MDB\\s+team|this\\s+file)",
  "[^.]{0,200}?\\bto\\s+(the\\s+MDB\\s+team|us|%s|the\\s+%s)\\b")

test_that("the instruction is written out only in R/config.R", {
  root <- .src_root()
  skip_if_not(dir.exists(file.path(root, "R")) && dir.exists(file.path(root, "inst")),
              "package sources not available")
  files <- c(list.files(file.path(root, "R"), "[.][Rr]$", full.names = TRUE),
             list.files(file.path(root, "inst"),
                        "[.](R|Rmd|md|txt|tex|html|js|css|csv|yml)$",
                        recursive = TRUE, full.names = TRUE))
  config <- normalizePath(file.path(root, "R", "config.R"))
  files <- files[normalizePath(files) != config]
  expect_gt(length(files), 50L)
  hits <- Filter(function(f) grepl(.SEND_RX, .source_text(f), perl = TRUE), files)
  expect_identical(basename(hits), character(0))
  # The pattern does find the instruction, in each form the places give it.
  expect_true(grepl(.SEND_RX, mebr:::.mdb_send_it(), perl = TRUE))
  expect_true(grepl(.SEND_RX, mebr:::.mdb_send_it("the submission package (this PDF)",
                                                  capital = TRUE), perl = TRUE))
  # Also split over pasted pieces on two lines, but not in a comment.
  tmp <- withr::local_tempfile(fileext = ".R")
  writeLines(c('x <- paste0("Download it and email it to the ",', '            "MDB team at ")'),
             tmp)
  expect_true(grepl(.SEND_RX, .source_text(tmp), perl = TRUE))
  writeLines("# Submitters email it to the MDB team.", tmp)
  expect_false(grepl(.SEND_RX, .source_text(tmp), perl = TRUE))
  expect_true(grepl(.SEND_RX, paste0("Do \\emph{not} ", mebr:::.mdb_send_it("the dataset")),
                    perl = TRUE))
  expect_false(grepl(.SEND_RX, "Send this file to the MDB team at x so we can look into it.",
                     perl = TRUE))
  expect_false(grepl(.SEND_RX, "Feedback? Email the MDB team at x.", perl = TRUE))
})

test_that("the drift check also finds the instruction in other words", {
  # Written out in a new place, the route could take any of these forms; each
  # has to be found, or the one place in config.R would quietly stop being the
  # only one.
  found <- function(code) {
    tmp <- withr::local_tempfile(fileext = ".R")
    writeLines(code, tmp)
    grepl(.SEND_RX, .source_text(tmp), perl = TRUE)
  }
  for (code in c(
    "x <- paste0('Download it and email it to the ', 'MDB team.')",
    "x <- sprintf(\"Download it and email it to us at %s.\", .mdb_contact())",
    "x <- sprintf(\"Then email it to %s.\", .mdb_contact())",
    "x <- \"Email the zip to the MDB team.\"",
    "x <- \"Then email the four files to the MDB team.\"",
    "x <- \"Email the report, the workbook and the archive to the MDB team.\"",
    "x <- \"Mail it to the MDB team.\"",
    "x <- \"Upload the package to the MDB team.\"",
    "x <- sprintf(\"email it to the %s\", \"MDB team\")"))
    expect_true(found(code), info = code)
  # Still not the error report or the feedback line, which are not about the
  # package.
  expect_false(found("x <- \"Please email this file to the MDB team (x) so we can look into it.\""))
  expect_false(found("x <- \"Send this file to the MDB team at x.\""))
  expect_false(found("x <- \"Feedback? Email the MDB team at x.\""))
  expect_false(found("x <- \"Correct your file and upload it again.\""))
})

test_that("the comment in config.R lists every place that gives the instruction", {
  root <- .src_root()
  cfg <- file.path(root, "R", "config.R")
  skip_if_not(file.exists(cfg), "package sources not available")
  src <- paste(readLines(cfg, warn = FALSE), collapse = "\n")
  for (place in c("R/app_server.R, .render_welcome()",
                  "R/app_server.R, .app_package_next_step()",
                  "inst/report/pipeline_report.Rmd, .render_next_steps()",
                  "R/export_canonical_data.R, export_canonical_data_one()"))
    expect_match(src, place, fixed = TRUE, info = place)
  # And each of them calls it.
  callers <- c("R/app_server.R", "inst/report/pipeline_report.Rmd",
               "R/export_canonical_data.R")
  for (f in callers)
    expect_match(.source_text(file.path(root, f)), ".mdb_send_it(", fixed = TRUE, info = f)
})

test_that("the instruction reads as decided", {
  expect_identical(mebr:::.mdb_send_it(), "email it to the MDB team")
  expect_identical(mebr:::.mdb_send_it(at = .ALT), paste("email it to the MDB team at", .ALT))
  expect_identical(mebr:::.mdb_send_it("the dataset"), "email the dataset to the MDB team")
  expect_identical(mebr:::.mdb_send_it("the package", at = .ALT, capital = TRUE),
                   paste("Email the package to the MDB team at", .ALT))
  expect_identical(mebr:::.mdb_send_it(at = NA_character_), "email it to the MDB team")
})

test_that("every place gives the instruction from the one helper", {
  skip_if_not_installed("shiny")
  # A different instruction in the one place reaches every place.
  testthat::local_mocked_bindings(.MDB_SEND_BY = "upload")
  withr::local_options(mebr.contact = .ALT)
  shown <- function(x) gsub("[[:space:]]+", " ", paste(as.character(x), collapse = " "))

  # The welcome's last step.
  w <- shown(mebr:::.render_welcome())
  expect_match(w, paste("See your verdict, then build the submission package if it",
                        "passes, and upload it to the MDB team."), fixed = TRUE)
  # The ready banner.
  b <- shown(mebr:::.app_package_next_step(.ALT, "SiteA"))
  expect_match(b, "Download it and upload it to the MDB team at <a href=", fixed = TRUE)
  expect_match(b, paste0(">", .ALT, "</a>."), fixed = TRUE)
  # The data README, in each of its cases.
  pass <- paste(mebr:::.canon_readme_next_step("PASS", TRUE, .ALT), collapse = " ")
  expect_match(pass, paste("Upload it to the MDB team at", .ALT), fixed = TRUE)
  expect_match(pass, "../submission/", fixed = TRUE)
  rev <- paste(mebr:::.canon_readme_next_step("PASS", FALSE, .ALT), collapse = " ")
  expect_match(rev, "There is nothing to send yet", fixed = TRUE)
  expect_match(rev, paste("and upload it to the MDB team at", .ALT), fixed = TRUE)
  fail <- paste(mebr:::.canon_readme_next_step("FAIL", FALSE, .ALT), collapse = " ")
  expect_match(fail, "Do not upload the dataset to the MDB team until the check reads PASS.",
               fixed = TRUE)
  expect_false(grepl(.ALT, fail, fixed = TRUE))
  for (txt in c(w, b, pass, rev, fail)) expect_false(grepl("email", txt, ignore.case = TRUE))
})

test_that("the data README says what to do with the package, by verdict and build", {
  withr::local_options(mebr.contact = .ALT)
  out <- withr::local_tempdir()
  md <- data.frame(META_ID = 1L, Raw_data_identifier = "R1")
  suppressMessages(mebr:::export_canonical_data_batch(
    list(Built = list(METADATA = md), Report = list(METADATA = md),
         Failed = list(METADATA = md)),
    out, verbose = FALSE,
    verdicts = list(Built = "PASS", Report = "PASS", Failed = "FAIL"),
    exports = list(
      Built = list(success = TRUE),
      Report = list(success = FALSE, skipped = TRUE,
                    error = "Skipped: review-only run (report + workbook, no submittable archive)"),
      Failed = list(success = FALSE, skipped = TRUE,
                    error = "Skipped: FAIL (no submittable archive is built for a non-PASS)"))))
  readme <- function(v, id) paste(readLines(file.path(out, v, id, "data", "_README.txt")),
                                  collapse = " ")
  built <- readme("PASS", "Built")
  expect_match(built, paste("What to do next --------------- The submission package is the",
                            "submission/ folder next to this one (../submission/). Email it",
                            "to the MDB team at", .ALT), fixed = TRUE)
  report <- readme("PASS", "Report")
  expect_match(report, "There is nothing to send yet", fixed = TRUE)
  expect_match(report, paste("and email it to the MDB team at", .ALT), fixed = TRUE)
  failed <- readme("FAIL", "Failed")
  expect_match(failed, paste("This dataset did not pass the check, so there is no",
                             "submission package yet. Correct your file and upload it",
                             "again. Do not email the dataset to the MDB team until the",
                             "check reads PASS."), fixed = TRUE)
  expect_false(grepl(.ALT, failed, fixed = TRUE))
  # The section's lines stay short enough to read in a plain text editor.
  for (v in list(NULL, "PASS", "FAIL"))
    for (b in list(TRUE, FALSE, NA))
      expect_true(all(nchar(mebr:::.canon_readme_next_step(v, b, .ALT)) <= 72L))
})

test_that("the data README does not say to email a package that could not be built", {
  # A passing dataset whose encrypted archive failed to build has no package to
  # send; its PDF opens with "The submission package could not be built" and
  # the contact address, and the README says the same.
  withr::local_options(mebr.contact = .ALT)
  out <- withr::local_tempdir()
  md <- data.frame(META_ID = 1L, Raw_data_identifier = "R1")
  suppressMessages(mebr:::export_canonical_data_batch(
    list(Broken = list(METADATA = md)),
    out, verbose = FALSE,
    verdicts = list(Broken = "PASS"),
    exports = list(Broken = list(success = FALSE,
                                 error = "Encryption failed: simulated disk full"))))
  suppressMessages(mebr:::export_canonical_data_batch(
    list(Unknown = list(METADATA = md)), out, verbose = FALSE,
    verdicts = list(Unknown = "PASS"), exports = NULL))
  readme <- function(id) paste(readLines(file.path(out, "PASS", id, "data", "_README.txt")),
                               collapse = " ")
  broken <- readme("Broken")
  expect_match(broken, paste("The submission package could not be built: the check",
                             "findings are complete, only the encrypted data archive is",
                             "missing. Please contact the MDB team at", .ALT,
                             "to resolve this."), fixed = TRUE)
  expect_false(grepl("email it", broken, ignore.case = TRUE))
  expect_false(grepl("../submission/", broken, fixed = TRUE))
  # With no export result at all (a run that was never asked to build one is
  # read the same as before), the package text stays.
  expect_match(readme("Unknown"), paste("Email it to the MDB team at", .ALT), fixed = TRUE)
  expect_true(all(nchar(mebr:::.canon_readme_next_step("PASS", NA, .ALT,
                                                       export_failed = TRUE)) <= 72L))
})

test_that("the PDF's next steps give the instruction from the one helper, in every branch", {
  # .render_next_steps lives in the report template; read it out of the chunk
  # and run it with a different instruction in the one place.
  rmd <- file.path(.src_root(), "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  from <- grep("^\\.render_next_steps <- function", src)
  to <- grep("^\\.licence_values <- local", src)
  expect_length(from, 1L); expect_length(to, 1L)
  env <- new.env(parent = asNamespace("mebr"))
  env$contact <- .ALT
  eval(parse(text = src[from:(to - 1L)]), envir = env)
  testthat::local_mocked_bindings(.MDB_SEND_BY = "upload")
  out <- function(...) paste(utils::capture.output(env$.render_next_steps(...)), collapse = " ")
  fail <- out(TRUE)
  expect_match(fail, "Do \\emph{not} upload the dataset to the MDB team until the check reads PASS.",
               fixed = TRUE)
  none <- out(FALSE, built = FALSE)
  expect_match(none, paste0("and upload it to the MDB team at \\href{mailto:", .ALT, "}"),
               fixed = TRUE)
  built <- out(FALSE, built = TRUE)
  expect_match(built, paste("\\item Upload the submission package (this PDF, the review",
                            "workbook, the encrypted archive, your data as CSV files, and",
                            "your source file) to the MDB team at \\href{mailto:"),
               fixed = TRUE)
  for (txt in c(fail, none, built)) expect_false(grepl("email", txt, ignore.case = TRUE))
})
