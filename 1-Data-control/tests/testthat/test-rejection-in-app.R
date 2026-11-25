# The rejection PDF the app builds speaks to the submitter (v0.9.95): it says
# what stopped the file, what to do, and how to reach the MDB team. A batch run
# keeps the curator's version, with "Curator notes", a "Forwardable summary" to
# paste into an email, a greeting by the submitter's first name, and "Best
# regards, [Your name]".

.diag <- function(codes = "missing_timeseries") list(
  identifier = "SamplePersonH", detected_at = Sys.time(),
  first_name_guess = "Firstname", reason_codes = codes,
  reasons_curator = "No timeseries sheet detected.",
  reasons_submitter = paste("The data sheets do not contain a recognisable timeseries",
                            "structure."),
  sheets_present = list(Metadata = list(cols = c("meta_id", "Licence"), n_rows = 3L)))

# The .tex of a rejection report rendered with `in_app`, as one string.
.rejection_tex <- function(in_app, diag = .diag(), contact = "beta_desk@example.org",
                           confs = NULL) {
  rmd <- system.file("report", "rejection_report.Rmd", package = "mebr")
  testthat::skip_if_not(nzchar(rmd) && file.exists(rmd))
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  out <- withr::local_tempdir()
  res <- render_rejection_report(diag, output_dir = out, rmd_path = rmd, quiet = TRUE,
                                 contact = contact, in_app = in_app,
                                 submitter_confirmations = confs)
  testthat::expect_true(isTRUE(res$success), info = res$error)
  tex <- list.files(out, "[.]tex$", recursive = TRUE, full.names = TRUE)
  testthat::expect_length(tex, 1L)
  paste(readLines(tex[[1]], warn = FALSE), collapse = " ")
}

test_that("the app's rejection PDF speaks to the submitter", {
  skip_on_cran()
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  tex <- .rejection_tex(in_app = TRUE)
  # Nothing written for a curator.
  for (s in c("Curator notes", "Forwardable", "Hi Firstname", "[Your name]", "Best regards",
              "replying to this email", "the submitter", "contact the curator"))
    expect_false(grepl(s, tex, fixed = TRUE), info = s)
  # What stopped the file, what to do, and whom to ask.
  expect_match(tex, "What stopped your file", fixed = TRUE)
  expect_match(tex, "We could not process your file", fixed = TRUE)
  expect_match(tex, "recognisable timeseries structure", fixed = TRUE)
  expect_match(tex, "What to do next", fixed = TRUE)
  # Section 2 ends at the template link: no sentence sending the submitter to the MDB
  # team. No full stop after the address (it would end up in the link); \url{} ends
  # the link at the slash.
  expect_match(tex, paste("Please correct your file and upload it again. The submission template,",
                          "with every required sheet, can be downloaded from",
                          "\\url{https://meb-network.com/how-to-submit-data/}"), fixed = TRUE)
  expect_false(grepl("how-to-submit-data/}.", tex, fixed = TRUE))
  expect_false(grepl("how-to-submit-data/.", tex, fixed = TRUE))
  expect_false(grepl("how to restructure your data", tex, fixed = TRUE))
  expect_false(grepl("If you need a copy of the submission template", tex, fixed = TRUE))
  sec2 <- sub("^.*What to do next", "", tex)
  sec2 <- sub("\\\\vspace\\{0[.]5em\\}.*$", "", sec2)
  expect_false(grepl("contact the MDB team", sec2, fixed = TRUE))
  expect_false(grepl("mailto:", sec2, fixed = TRUE))
  expect_match(tex, "If your timeseries is in a separate file, upload it together with this one.",
               fixed = TRUE)
  # The footer keeps its contact line, as it is.
  expect_match(tex, "contact the MDB team at \\href{mailto:beta_desk@example.org}",
               fixed = TRUE)
  expect_match(tex, "made automatically by the MDB submission app", fixed = TRUE)
  # The sheets it did find are still listed.
  expect_match(tex, "The sheets we found in your file", fixed = TRUE)
  expect_match(tex, "meta\\_id", fixed = TRUE)
  # The split hint only where the timeseries is what is missing.
  other <- .rejection_tex(in_app = TRUE, diag = .diag("missing_people"))
  expect_false(grepl("separate file", other, fixed = TRUE))
})

test_that("a batch run's rejection PDF stays the curator's", {
  skip_on_cran()
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  tex <- .rejection_tex(in_app = FALSE)
  for (s in c("Curator notes", "Forwardable summary", "Hi Firstname,", "[Your name]",
              "please contact the curator"))
    expect_match(tex, s, fixed = TRUE, info = s)
  expect_false(grepl("What stopped your file", tex, fixed = TRUE))
})

test_that("a rejection rendered in the app gets the app's version (end to end in the pipeline)", {
  # render_report_batch reads the app's option and hands it on, as it does the
  # contact address.
  skip_on_cran()
  calls <- list()
  testthat::local_mocked_bindings(
    render_rejection_report = function(diagnostic, output_dir, rmd_path, quiet, in_app = FALSE, ...) {
      calls[[length(calls) + 1L]] <<- in_app
      list(identifier = diagnostic$identifier, pdf_path = NA_character_, success = TRUE,
           error = NULL, rejected = TRUE, reason_codes = diagnostic$reason_codes)
    })
  norm <- list(X = list(People = data.frame(Firstname = "A")))
  run <- function(opt) {
    withr::local_options(mebr.submitter_app = opt)
    suppressMessages(suppressWarnings(tryCatch(
      render_report_batch(assembled = list(X = NULL), plot_dirs = list(),
                          batch_tr = list(), export_results = list(), norm = norm,
                          output_dir = withr::local_tempdir()),
      error = function(e) NULL)))
  }
  run(TRUE); run(FALSE)
  expect_identical(unlist(calls), c(TRUE, FALSE))
})

# One of the answers a rejected file can carry: which copy of a sheet given
# twice was used. The rejection PDF prints it as the normal report's record
# does, under the same heading as that report's section 6 ("What you
# confirmed").
.copy_entry <- mebr:::.app_copy_record_entries(list(list(
  role = "PEOPLE", question = "Which should we use?", kept = "people.csv",
  dropped = "the People sheet of Alps.xlsx")))[[1]]

test_that("a rejected file's PDF prints the copy chosen of a sheet given twice", {
  skip_on_cran()
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  expect_identical(.copy_entry$asked,
                   "Use people.csv as your People sheet. The People sheet of Alps.xlsx is not used.")
  other <- list(class = "scope", topic = "What you asked us to build", subject = "",
                question = "q", answer = "a", asked = "Not for a rejected file.")
  tex <- .rejection_tex(in_app = TRUE, confs = list(other, .copy_entry))
  txt <- gsub("[[:space:]]+", " ", tex)
  expect_match(txt, "3. What you confirmed", fixed = TRUE)
  expect_match(txt, paste("Sheets given twice · Use people.csv as your People sheet. The People",
                          "sheet of Alps.xlsx is not used."), fixed = TRUE)
  # Only what a rejected file can carry.
  expect_false(grepl("Not for a rejected file", txt, fixed = TRUE))
  # Nothing chosen: no such section.
  expect_false(grepl("What you confirmed", .rejection_tex(in_app = TRUE), fixed = TRUE))
  expect_identical(mebr:::.rejection_record_entries(list(other, .copy_entry)), list(.copy_entry))
})

# The roles of an upload of several files are answers given before the check
# too, and one of them can be what got the file rejected (e.g., people.csv
# chosen as the Species details sheet, then "Your file has no People sheet").
# This keeps every answer in both the app's record and this PDF.
.role_entries <- mebr:::.app_role_record_entries(
  list(list(name = "metadata.csv", role = "metadata"), list(name = "people.csv", role = "people"),
       list(name = "timeseries.csv", role = "timeseries")),
  c("metadata", "species", "timeseries"), c("metadata.csv", "people.csv", "timeseries.csv"))

test_that("a rejected file's PDF prints the files' roles, in the record's words", {
  expect_identical(mebr:::.rejection_record_entries(c(list(list(class = "scope", topic = "x")),
                                                      .role_entries, list(.copy_entry))),
                   c(.role_entries, list(.copy_entry)))
  skip_on_cran()
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  txt <- gsub("[[:space:]]+", " ", .rejection_tex(in_app = TRUE,
                                                  confs = c(.role_entries, list(.copy_entry))))
  expect_match(txt, "3. What you confirmed", fixed = TRUE)
  expect_match(txt, "Files · You confirmed that metadata.csv is your Metadata sheet.", fixed = TRUE)
  expect_match(txt, paste("Files · You chose people.csv as your Species details sheet (we had",
                          "guessed People)."), fixed = TRUE)
  expect_match(txt, "Files · You confirmed that timeseries.csv is your Timeseries sheet.",
               fixed = TRUE)
  expect_match(txt, "Sheets given twice · Use people.csv", fixed = TRUE)
})

test_that("a quote opened with a straight quote is set as an opening quote in the PDF", {
  # LaTeX sets a straight quote as a closing one, so without .pdf_open_quotes()
  # "Use the 'People' sheet" would come out with two closing quotes.
  oq <- mebr:::.pdf_open_quotes
  expect_identical(oq("Use the 'People' sheet in Demo.xlsx"),
                   "Use the ‘People' sheet in Demo.xlsx")
  expect_identical(oq("'NA_' and ('x') or ['y']"), "‘NA_' and (‘x') or [‘y']")
  # Apostrophes and closing quotes stay.
  for (s in c("the sensor's height", "the sensors' heights", "it's", "a ' alone", "end'"))
    expect_identical(oq(s), s)
  # A straight double quote opens the same way (a question title with quotes of
  # its own is in double quotes in the record's "still unanswered" line); its
  # closing quote, and the single quotes inside it, are treated as above.
  expect_identical(oq("unanswered: \"Choose a licence for 'CC-BY-NC'\" and 'Enter the height'."),
                   "unanswered: “Choose a licence for ‘CC-BY-NC'\" and ‘Enter the height'.")
  expect_identical(oq("\"A\" and (\"B\")"), "“A\" and (“B\")")
  for (s in c("a \" alone", "end\"")) expect_identical(oq(s), s)
  skip_on_cran()
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  e <- mebr:::.app_copy_record_entries(list(list(role = "PEOPLE", question = "Which?",
    kept = "the 'People' sheet in Demo.xlsx", dropped = "People_Demo.csv")))
  tex <- .rejection_tex(in_app = TRUE, confs = e)
  expect_match(tex, "Use the ‘People' sheet in Demo.xlsx", fixed = TRUE)
})

test_that("the pipeline hands a rejected file's PDF its copy choice, for one dataset only", {
  skip_on_cran()
  calls <- list()
  testthat::local_mocked_bindings(
    render_rejection_report = function(diagnostic, output_dir, rmd_path, quiet, in_app = FALSE,
                                       submitter_confirmations = NULL, ...) {
      calls[length(calls) + 1L] <<- list(submitter_confirmations)
      list(identifier = diagnostic$identifier, pdf_path = NA_character_, success = TRUE,
           error = NULL, rejected = TRUE, reason_codes = diagnostic$reason_codes)
    })
  other <- list(class = "scope", topic = "What you asked us to build", subject = "",
                question = "q", answer = "a", asked = "x")
  run <- function(ids) suppressMessages(suppressWarnings(tryCatch(
    render_report_batch(assembled = stats::setNames(vector("list", length(ids)), ids),
                        plot_dirs = list(), batch_tr = list(), export_results = list(),
                        norm = stats::setNames(lapply(ids, function(i)
                          list(People = data.frame(Firstname = "A"))), ids),
                        output_dir = withr::local_tempdir(),
                        submitter_confirmations = list(other, .copy_entry)),
    error = function(e) NULL)))
  run("X")
  expect_identical(calls[[1]], list(.copy_entry))
  calls <- list()
  run(c("X", "Y"))
  expect_length(calls, 2L)
  expect_true(all(vapply(calls, function(x) !length(x), logical(1))))
})

test_that("the rejection reasons never send the reader to a curator's note", {
  for (msg in unlist(mebr:::.REASON_SUBMITTER))
    expect_false(grepl("curator", msg, ignore.case = TRUE), info = msg)
})
