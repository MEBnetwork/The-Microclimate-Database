# The MDB team's contact address is one setting (.MDB_CONTACT_DEFAULT, read
# through .mdb_contact()). These tests pin that every text naming the address
# follows the setting, including the PDF reports, which render in a separate
# worker process. This prevents a text from typing out the address on its own,
# where changing the address for a deployment would not reach it.

# A deliberately unusual address: the underscore is the one character in a
# plain address that LaTeX treats specially, so it also proves the reports
# escape it.
.ALT_CONTACT <- "beta_desk@example.org"

# Every mailto: target in a PDF. xelatex compresses the link annotations into
# object streams, so the raw bytes never contain the address; inflate each
# stream and read the targets from there.
.pdf_mailtos <- function(path) {
  raw <- readBin(path, "raw", file.info(path)$size)
  ends   <- grepRaw("endstream", raw, all = TRUE, fixed = TRUE)
  starts <- setdiff(grepRaw("stream", raw, all = TRUE, fixed = TRUE), ends + 3L)
  out <- character(0)
  for (s in starts) {
    b <- s + 6L
    if (raw[b] == as.raw(0x0d)) b <- b + 1L
    if (raw[b] == as.raw(0x0a)) b <- b + 1L
    e <- ends[ends > b][1]
    if (is.na(e)) next
    dec <- tryCatch(memDecompress(raw[b:(e - 1L)], type = "gzip"),
                    error = function(err) NULL)
    if (is.null(dec)) next
    txt <- rawToChar(dec[dec != as.raw(0)])
    out <- c(out, regmatches(txt, gregexpr("mailto:[A-Za-z0-9@._+-]+", txt,
                                           useBytes = TRUE))[[1]])
  }
  unique(sub("^mailto:", "", out))
}

.have_latex <- function() {
  isTRUE(rmarkdown::pandoc_available()) &&
    (nzchar(Sys.which("xelatex")) || nzchar(Sys.which("tectonic")))
}

.src_root <- function() normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)


test_that("the contact address is written down once, in the one setting", {
  root <- .src_root()
  skip_if_not(dir.exists(file.path(root, "R")) &&
                dir.exists(file.path(root, "inst", "report")),
              "package sources not available")
  files <- c(list.files(file.path(root, "R"), "[.][Rr]$", full.names = TRUE),
             list.files(file.path(root, "inst", "report"), "[.]Rmd$",
                        full.names = TRUE))
  scan <- function(pattern, fixed) unlist(lapply(files, function(f) {
    ln <- readLines(f, warn = FALSE)
    i  <- grep(pattern, ln, fixed = fixed)
    if (length(i)) paste0(basename(f), ": ", trimws(ln[i])) else character(0)
  }))
  hits <- scan(.MDB_CONTACT_DEFAULT, fixed = TRUE)
  expect_length(hits, 1L)
  expect_match(hits, "^config[.]R: [.]MDB_CONTACT_DEFAULT <- ")
  # No mailto: with an address typed straight after it, whatever the address.
  expect_identical(scan("mailto:[A-Za-z0-9]", fixed = FALSE), character(0))
})

test_that(".mdb_contact() follows the option and refuses anything but one address", {
  withr::local_options(mebr.contact = NULL)
  expect_identical(.mdb_contact(), .MDB_CONTACT_DEFAULT)
  withr::local_options(mebr.contact = .ALT_CONTACT)
  expect_identical(.mdb_contact(), .ALT_CONTACT)
  # A malformed option falls back rather than leaking into a mailto: or LaTeX.
  for (bad in list("not an address", "a@b", "x'@example.org", "x@example.org\\",
                   c("a@example.org", "b@example.org"), NA_character_, 42)) {
    withr::local_options(mebr.contact = bad)
    expect_identical(.mdb_contact(), .MDB_CONTACT_DEFAULT, info = paste(bad, collapse = ","))
  }
})

test_that("mdb_run_app() takes one address for contact and stops on anything else", {
  withr::local_options(mebr.contact = NULL)
  expect_identical(.app_resolve_contact(NULL), .MDB_CONTACT_DEFAULT)
  expect_identical(.app_resolve_contact(.ALT_CONTACT), .ALT_CONTACT)
  withr::local_options(mebr.contact = .ALT_CONTACT)
  expect_identical(.app_resolve_contact(NULL), .ALT_CONTACT)   # a preset option holds
  expect_error(.app_resolve_contact("https://meb-network.com"), "one email address")
  expect_error(.app_resolve_contact(c("a@example.org", "b@example.org")),
               "one email address")
  # A typo in the option stops the launch too. A deployment's start command
  # usually sets its settings through options(), so this is the likely way to
  # change the address, and falling back to the default would send the
  # submitters' mail to an inbox nobody is reading for them.
  for (bad in list("beta-desk@example", "not an address", 42)) {
    withr::local_options(mebr.contact = bad)
    expect_error(.app_resolve_contact(NULL), "mebr.contact option must be one email",
                 info = paste(bad))
  }
  # An explicit argument still wins over a broken option.
  expect_identical(.app_resolve_contact(.ALT_CONTACT), .ALT_CONTACT)
})

test_that("a non-default contact reaches every app text that names the address", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  withr::local_options(mebr.contact = .ALT_CONTACT)
  txt <- function(x) paste(as.character(x), collapse = " ")

  crs <- list(dl_kind = NULL, mode = NULL, proc = NULL, verdicts = c(X = "PASS"),
              build_note = NULL,
              flags = data.frame(flag_code = "GEO_CRS_MISMATCH", severity = "Major",
                                 stringsAsFactors = FALSE),
              meta_preview = data.frame(LATITUDE = 4.35, LONGITUDE = 50.8,
                                        EPSG = 31370L))
  sheet <- list(sheet = "Sheet1", named = "VEGETATION_DATA",
                detected = "VEGETATION_METADATA", pretty_named = "Vegetation data",
                pretty_detected = "Vegetation metadata",
                evidence = list(chips = c("Plot_size", "Method"), counts = NULL,
                                n_total = 12L), excerpt = NULL)
  adj <- data.frame(stage = "normalise_longitude", original = "-212.7",
                    canonical = "147.3", n_affected = 3L, note = "",
                    stringsAsFactors = FALSE)
  texts <- list(
    upload_too_big = .app_upload_problem(list(name = "a.xlsx", size = 2e9),
                                         max_bytes = 1e6),
    upload_failed  = .app_upload_failed_message(),
    upload_refused = .app_refused_message(
      list(names = list("a.xlsx"), sizes = list(2e9), limit = 1e6), max_bytes = 1e6),
    capacity_note  = .app_capacity_note(list(decision = "warn", est_peak_gib = 30,
                                             budget_gib = 32)),
    error_report   = paste(.app_build_error_report("ERR-x", "0.9", "now"),
                           collapse = "\n"),
    geo_decision   = txt(.app_geo_decision_ui(crs)),
    mislabel_card  = txt(.app_verify_card_mislabel(1L, sheet)),
    swap_card      = txt(.app_verify_card_swap(1L, sheet, sheet)),
    page           = txt(app_ui()))
  for (nm in names(texts)) {
    expect_true(grepl(.ALT_CONTACT, texts[[nm]], fixed = TRUE), info = nm)
    expect_false(grepl(.MDB_CONTACT_DEFAULT, texts[[nm]], fixed = TRUE), info = nm)
  }
  # The coordinate adjustments panel has no contact line of its own. Otherwise,
  # it would give the address a second time, in other words and as plain text,
  # right above the coordinate question, which already ends with the routes to
  # the MDB team (.app_question_routes).
  adjustments <- txt(.app_geo_adjustments_table(adj))
  expect_match(adjustments, "Check them on the map and table below.", fixed = TRUE)
  expect_false(grepl("@", adjustments, fixed = TRUE))
  expect_false(grepl("contact the MDB team", adjustments, fixed = TRUE))
  # The page names it in the sidebar, the footer, and the "session ended" card.
  expect_gte(lengths(regmatches(texts$page, gregexpr(.ALT_CONTACT, texts$page,
                                                     fixed = TRUE))), 4L)
  expect_match(texts$page, "Email the MDB team at", fixed = TRUE)
  # An explicit contact for app_ui() wins over the option.
  expect_match(txt(app_ui(contact = "other@example.org")), "other@example.org",
               fixed = TRUE)
})

test_that("a non-default contact reaches the rejection PDF", {
  skip_on_cran()
  skip_if_not(.have_latex(), "no LaTeX engine available")
  rmd <- system.file("report", "rejection_report.Rmd", package = "mebr")
  skip_if_not(nzchar(rmd) && file.exists(rmd))
  diag <- list(identifier = "ContactCheck", detected_at = Sys.time(),
               first_name_guess = "", reason_codes = "missing_people",
               reasons_curator = "No People sheet.",
               reasons_submitter = "The submission has no People sheet.",
               sheets_present = list())
  out <- withr::local_tempdir()
  res <- render_rejection_report(diag, output_dir = out, rmd_path = rmd,
                                 quiet = TRUE, contact = .ALT_CONTACT)
  expect_true(isTRUE(res$success), info = res$error)
  m <- .pdf_mailtos(res$pdf_path)
  expect_true(.ALT_CONTACT %in% m)
  expect_false(.MDB_CONTACT_DEFAULT %in% m)
})

test_that("a non-default contact reaches the pipeline report of a full run", {
  # This renders in this process, where the option is visible anyway, so it does
  # not show that a parallel render gets the address too. The test after it pins
  # that hand-over.
  skip_on_cran()
  skip_if_not(.have_latex(), "no LaTeX engine available")
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.contact = .ALT_CONTACT)
  out <- withr::local_tempdir()
  # Keep the .tex next to the PDF so the "What to do next" text can be read back.
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  st  <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(fx, out, reference_year = 2026L))))
  expect_equal(unname(st$verdicts), "PASS")
  pdf <- list.files(out, "-report[.]pdf$", recursive = TRUE, full.names = TRUE)[1]
  expect_false(is.na(pdf))
  m <- .pdf_mailtos(pdf)
  expect_true(.ALT_CONTACT %in% m)                 # the "What to do next" box
  expect_false(.MDB_CONTACT_DEFAULT %in% m)
  # The package goes to the MDB team by email, as the app's ready line says.
  tex <- list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE)
  expect_length(tex, 1L)
  tex <- paste(readLines(tex[[1]], warn = FALSE), collapse = " ")
  expect_match(tex, "Email the submission package", fixed = TRUE)
  expect_match(tex, "to the MDB team at \\href{mailto:beta_desk@example.org}",
               fixed = TRUE)
  expect_false(grepl("Send the dataset folder", tex, fixed = TRUE))
  # It names what the package holds, and the package holds it: no data/ folder.
  expect_match(tex, paste("Email the submission package (this PDF, the review workbook,",
                          "the encrypted archive, your data as CSV files, and your",
                          "source file)"), fixed = TRUE)
  expect_false(grepl("data/} sub-folder", tex, fixed = TRUE))
  sub <- list.files(out, recursive = TRUE)
  sub <- sub[grepl("(^|/)submission/", sub)]
  expect_true(any(grepl("-report[.]pdf$", sub)))
  expect_true(any(grepl("submission/csv/[^/]+[.]csv$", sub)))
  expect_true(any(grepl("_for_review[.]xlsx$", sub)))
  expect_true(any(grepl("-BEXIS[.]zip$", sub)))
  expect_true(any(grepl("-source[.]xlsx$", sub)))
  expect_false(any(grepl("submission/data/", sub, fixed = TRUE)))
  # The data folder's README says what to do with the package, and where to.
  readme <- list.files(out, "^_README[.]txt$", recursive = TRUE, full.names = TRUE)
  expect_length(readme, 1L)
  readme <- paste(readLines(readme[[1]], warn = FALSE), collapse = " ")
  expect_match(readme, "What to do next", fixed = TRUE)
  expect_match(readme, "The submission package is the submission/ folder next to this one",
               fixed = TRUE)
  expect_match(readme, paste("Email it to the MDB team at", .ALT_CONTACT), fixed = TRUE)
  expect_false(grepl(.MDB_CONTACT_DEFAULT, readme, fixed = TRUE))
})

test_that("the batch hands the resolved contact to every render job", {
  # A parallel render runs in PSOCK workers that never saw this process's
  # options, so render_report() there would print the default address. The
  # batch resolves the address here and carries it in each job, and
  # .render_one_job passes it on.
  withr::local_options(mebr.contact = .ALT_CONTACT)
  pd  <- withr::local_tempdir()
  out <- withr::local_tempdir()
  got <- new.env()
  testthat::local_mocked_bindings(
    .dispatch_renders = function(jobs, ...) {
      got$jobs <- jobs
      lapply(jobs, function(j) list(identifier = j$identifier,
                                    pdf_path = NA_character_, success = FALSE,
                                    error = "not rendered in this test"))
    })
  suppressMessages(render_report_batch(
    assembled      = list(X = list(TIMESERIES = data.frame())),
    plot_dirs      = list(X = pd),
    batch_tr       = list(report = list(), errors = list(), notes = list()),
    export_results = list(X = list(success = TRUE, hash = "h")),
    output_dir     = out))
  expect_identical(got$jobs$X$contact, .ALT_CONTACT)

  # And the job's address is what the render gets, in a process where the
  # option was never set, as in a PSOCK worker.
  withr::local_options(mebr.contact = NULL)
  testthat::local_mocked_bindings(render_report = function(..., contact) contact)
  expect_identical(.render_one_job(got$jobs$X, rmd_path = "x.Rmd", quiet = TRUE),
                   .ALT_CONTACT)
})

test_that("the app hands its contact to the worker that renders the PDF", {
  # The worker is a separate R process that never saw mdb_run_app()'s options.
  # Without the address being passed across, its PDF prints the default even
  # when the app around it shows the deployment's own address.
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  skip_if_not(.have_latex(), "no LaTeX engine available")
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  # Run this source in the worker when it is here, not a stale installed copy.
  root <- .src_root()
  if (file.exists(file.path(root, "DESCRIPTION")))
    withr::local_envvar(MEBR_DEV_PKG = root)
  else skip_if_not("mebr" %in% rownames(utils::installed.packages()))
  withr::local_options(mebr.contact = .ALT_CONTACT)

  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "validate run did not finish before the timeout")
    session$setInputs(heights_unit = "cm")
    session$setInputs(major_choice = "as_is")   # ExamplePass's one Major finding
    session$setInputs(generate = 1)
    expect_true(pump_until(session, function() identical(rv$dl_kind, "package")),
                info = "build produced no submission package before the timeout")
    pdf <- file.path(rv$dl_dir, grep("-report[.]pdf$", rv$dl_names, value = TRUE)[1])
    expect_true(file.exists(pdf))
    m <- .pdf_mailtos(pdf)
    expect_true(.ALT_CONTACT %in% m)
    expect_false(.MDB_CONTACT_DEFAULT %in% m)
  })
})


# ---- the error banner's mail link ------------------------------------------
# A user who hits an error should reach us with what we need to find the run:
# the reference (also in the container log) and the app version.

test_that("mailto links percent-encode each field on its own", {
  m <- .app_mailto("a@example.org", subject = "Error ERR-1 & more?",
                   body = "Line one\nLine 2: 50%20 = half")
  expect_match(m, "^mailto:a@example[.]org[?]subject=")
  q <- sub("^[^?]*[?]", "", m)
  parts <- strsplit(q, "&", fixed = TRUE)[[1]]
  expect_length(parts, 2L)                  # the "&" in the subject did not split it
  expect_false(grepl("[ +\n]", q))          # no raw space, plus sign or line break
  expect_match(parts[2], "%0D%0A", fixed = TRUE)
  # Decodes back to exactly what was written, including a literal "%20".
  expect_identical(utils::URLdecode(sub("^subject=", "", parts[1])),
                   "Error ERR-1 & more?")
  expect_identical(utils::URLdecode(sub("^body=", "", parts[2])),
                   "Line one\r\nLine 2: 50%20 = half")
  expect_identical(.app_mailto("a@example.org"), "mailto:a@example.org")
})

test_that("the error banner's address opens a mail carrying the reference and version", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  withr::local_options(mebr.contact = .ALT_CONTACT)
  h <- paste(as.character(.render_verdict_banner(list(
    mode = NULL, proc = NULL, verdicts = NULL, notice = NULL,
    error = "Error: object 'z' not found", error_id = "ERR-20261006-101112"))),
    collapse = " ")
  href <- regmatches(h, regexpr('href="mailto:[^"]*"', h))
  expect_length(href, 1L)
  url <- gsub("&amp;", "&", sub('^href="(.*)"$', "\\1", href), fixed = TRUE)
  expect_match(url, paste0("^mailto:", .ALT_CONTACT, "[?]"))
  fields <- vapply(strsplit(sub("^[^?]*[?]", "", url), "&", fixed = TRUE)[[1]],
                   utils::URLdecode, character(1), USE.NAMES = FALSE)
  expect_match(fields[1], "^subject=.*ERR-20261006-101112$")
  expect_match(fields[2], "Reference: ERR-20261006-101112", fixed = TRUE)
  expect_match(fields[2], paste0("App version: ",
                                 as.character(utils::packageVersion("mebr"))),
               fixed = TRUE)
  # The address itself is written out, for anyone without a mail program set up.
  expect_match(h, paste0(">", .ALT_CONTACT, "</a>"), fixed = TRUE)
})


# ---- the package goes by email ----------------------------------------------
# Submitters email the built package to the MDB team. The texts below say so and
# name the address; "Download it and send it to the MDB team." said neither how
# nor where.

test_that("the ready banner says to email the package to the contact address", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  withr::local_options(mebr.contact = .ALT_CONTACT)
  h <- paste(as.character(.render_verdict_banner(list(
    mode = NULL, proc = NULL, verdicts = c(SiteA = "PASS"), dl_kind = "package"))),
    collapse = " ")
  expect_match(h, "Your submission package is ready", fixed = TRUE)
  expect_match(h, paste0("Download it and email it to the MDB team at <a href=\"mailto:",
                         .ALT_CONTACT), fixed = TRUE)
  # The address is written out and the period sits against the link.
  expect_match(h, paste0(">", .ALT_CONTACT, "</a>."), fixed = TRUE)
  expect_false(grepl(.MDB_CONTACT_DEFAULT, h, fixed = TRUE))
  expect_false(grepl("send it to the MDB team", h, fixed = TRUE))
  # The mail opens with a subject naming the submission.
  href <- regmatches(h, regexpr('href="mailto:[^"]*"', h))
  expect_length(href, 1L)
  url <- gsub("&amp;", "&", sub('^href="(.*)"$', "\\1", href), fixed = TRUE)
  expect_identical(utils::URLdecode(sub("^[^?]*[?]subject=", "", url)),
                   "MDB submission package: SiteA")
  # A report-and-workbook build has no package to send, so it does not say so.
  rev <- paste(as.character(.render_verdict_banner(list(
    mode = NULL, proc = NULL, verdicts = c(SiteA = "FAIL"), dl_kind = "revision"))),
    collapse = " ")
  expect_false(grepl("email it", rev, fixed = TRUE))
})

test_that("the PDF's next steps say to email the package to the MDB team", {
  # The three branches of the "What to do next" box, run from the template's
  # own .render_next_steps (the passing build's branch is also pinned on a
  # rendered PDF above, the report-only one in test-report-status.R). The words
  # come from .mdb_send_it() in config.R (test-send-instruction.R).
  rmd <- file.path(.src_root(), "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  from <- grep("^\\.render_next_steps <- function", src)
  to <- grep("^\\.licence_values <- local", src)
  env <- new.env(parent = asNamespace("mebr"))
  env$contact <- .ALT_CONTACT
  eval(parse(text = src[from:(to - 1L)]), envir = env)
  out <- function(...) paste(utils::capture.output(env$.render_next_steps(...)), collapse = " ")
  expect_match(out(TRUE),
               "Do \\emph{not} email the dataset to the MDB team until the check reads PASS.",
               fixed = TRUE)
  expect_match(out(FALSE, built = FALSE),
               paste0("and email it to the MDB team at \\href{mailto:", .ALT_CONTACT, "}"),
               fixed = TRUE)
  expect_match(out(FALSE, built = TRUE),
               paste("Email the submission package (this PDF, the review workbook, the",
                     "encrypted archive, your data as CSV files, and your source file)",
                     "to the MDB team at \\href{mailto:"), fixed = TRUE)
  for (b in list(TRUE, FALSE, NA))
    expect_false(grepl("not[}] send the dataset|Send the dataset folder|and send it to",
                       out(FALSE, built = b)))
})
