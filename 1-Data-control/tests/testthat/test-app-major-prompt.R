# The Major findings question.
#
# On a pass with at least one Major finding, the build of the submission package
# waits for one question in the banner: look at the findings first, or build as
# it is. Major findings never block and were rarely looked at on a pass. The
# answer goes into the record of answers, in the app and in the PDF, so the MDB
# team sees that Majors were left as they are; a submitter who wants to fix them
# builds the report and workbook, which show where each one is, and uploads the
# corrected file. It is the last of the gates: every other question comes first.

skip_if_not_installed("shiny")

sev_flags <- function(...) {
  sev <- c(...)
  data.frame(severity = sev, flag_code = paste0("FLAG_", seq_along(sev)),
             sheet = "METADATA", column = NA_character_, stringsAsFactors = FALSE)
}
# A passing submission with `n` Major findings and nothing else outstanding.
major_rv <- function(n = 5L) list(
  verdicts = c(X = "PASS"), flags = sev_flags(rep("Major", n), "Minor"),
  sheet_detections = list(), unit_detections = list(), height_detections = list(),
  has_heights = FALSE, geo_transforms = NULL, meta_preview = NULL,
  decimal_restore = FALSE, sensor_height_convert = NULL, geo_decision = NULL,
  major_choice = NULL, dl_kind = NULL, proc = NULL, mode = NULL)
gets <- function(...) {
  v <- list(...)
  function(id) if (id %in% names(v)) v[[id]] else NULL
}
html_of <- function(x) paste(as.character(shiny::tagList(x, attr(x, "side_action"))),
                             collapse = " ")
# Visible text, one space between words.
text_of <- function(x) trimws(gsub("[[:space:]]+", " ",
  gsub("<[^>]+>", " ", html_of(x))))
banner <- function(rv, ...) mebr:::.banner_action(rv, uncertain_acked = TRUE, ...)

# The conditional panels of a tag tree (what shiny::conditionalPanel writes), as
# their condition and the HTML they hold, in document order.
panels <- function(x) {
  out <- list()
  walk <- function(t) {
    if (inherits(t, "shiny.tag")) {
      cond <- t$attribs[["data-display-if"]]
      if (!is.null(cond))
        out[[length(out) + 1L]] <<- list(cond = cond,
          html = paste(as.character(htmltools::tagList(t$children)), collapse = " "))
      for (ch in t$children) walk(ch)
    } else if (is.list(t)) for (ch in t) walk(ch)
  }
  walk(x)
  out
}
panel_for <- function(x, cond) {
  hit <- Filter(function(p) identical(p$cond, cond), panels(x))
  if (length(hit)) hit[[1]]$html else NA_character_
}
NO_CHOICE <- "!(input.major_choice == 'as_is') && !(input.major_choice == 'correct')"
AS_IS     <- "input.major_choice == 'as_is'"
CORRECT   <- "input.major_choice == 'correct'"


test_that("the question reads as approved, for several findings and for one", {
  a5 <- banner(major_rv(5L))
  expect_identical(attr(a5, "gate"), "major")
  t5 <- text_of(a5)
  expect_match(t5, "You have 5 Major findings. Look at them before you build?", fixed = TRUE)
  expect_match(t5, paste("Major findings do not block your submission, but they often",
                         "point to something in your file that is worth fixing, such as",
                         "a value that looks wrong. Show me the Major findings"), fixed = TRUE)
  expect_match(t5, "Build as it is", fixed = TRUE)
  expect_match(t5, "I'll correct my file first: build the report and workbook", fixed = TRUE)
  expect_match(t5, "Build submission package", fixed = TRUE)
  # The control takes the submitter to the Findings tab. It is a filled button
  # on a line of its own (ab-decision-show), below the line that explains why
  # (ab-decision-why) and above the choice; the class and the tab are the ones
  # the click handler reads.
  h5 <- html_of(a5)
  why <- regmatches(h5, regexpr("(?s)<div class=\"ab-decision-why\">.*?</div>", h5, perl = TRUE))
  expect_length(why, 1L)
  expect_match(why, "worth fixing, such as a value that looks wrong.", fixed = TRUE)
  expect_false(grepl("<button", why, fixed = TRUE))
  show <- regmatches(h5, regexpr("(?s)<div class=\"ab-decision-show\">.*?</div>", h5, perl = TRUE))
  expect_length(show, 1L)
  expect_match(show, "class=\"btn btn-major btn-sm mebr-tab-link mebr-show-major\" data-tab=\"Findings\"", fixed = TRUE)
  expect_match(show, ">Show me the Major findings</button>", fixed = TRUE)
  expect_false(grepl("<a ", show, fixed = TRUE))
  # The two choices, and none of them picked.
  expect_identical(bound_inputs(h5)["major_choice"], list(major_choice = NULL))
  expect_match(h5, "value=\"as_is\"", fixed = TRUE)
  expect_match(h5, "value=\"correct\"", fixed = TRUE)

  t1 <- text_of(banner(major_rv(1L)))
  expect_match(t1, "You have 1 Major finding. Look at it before you build?", fixed = TRUE)
  expect_match(t1, "Show me the Major finding", fixed = TRUE)
  expect_false(grepl("Show me the Major findings", t1, fixed = TRUE))
  expect_false(grepl("1 Major findings", t1, fixed = TRUE))
})

test_that("the build stays locked until a choice is made", {
  a <- banner(major_rv())
  h <- html_of(a)
  locked <- panel_for(a, NO_CHOICE)
  expect_match(locked, "btn-locked", fixed = TRUE)
  expect_match(locked, "disabled", fixed = TRUE)
  expect_match(locked, "Build submission package", fixed = TRUE)
  expect_false(grepl("id=\"generate\"", locked, fixed = TRUE))
  # The live button is there only for "Build as it is", with what the package holds.
  as_is <- panel_for(a, AS_IS)
  expect_match(as_is, "id=\"generate\"", fixed = TRUE)
  expect_identical(lengths(regmatches(h, gregexpr("id=\"generate\"", h, fixed = TRUE))), 1L)
  expect_true(any(vapply(Filter(function(p) identical(p$cond, AS_IS), panels(a)),
                         function(p) grepl("PDF report", p$html, fixed = TRUE), logical(1))))
  # The explanation line above the choice (ab-decision-why) holds no part of the
  # choice.
  expect_false(grepl("major_choice", regmatches(h, regexpr(
    "(?s)<div class=\"ab-decision-why\">.*?</div>", h, perl = TRUE)), fixed = TRUE))

  # And the build itself is refused until "Build as it is", whatever the screen.
  rv <- major_rv()
  open <- function(rv) mebr:::.app_build_gate_open(rv, gets())
  expect_true(open(rv))
  rv$major_choice <- "correct"
  expect_true(open(rv))
  rv$major_choice <- "as_is"
  expect_false(open(rv))
})

test_that("correcting first offers the report and workbook the app already builds", {
  a <- banner(major_rv())
  correct <- panel_for(a, CORRECT)
  expect_match(correct, "id=\"review_as_submitted\"", fixed = TRUE)
  expect_match(correct, "Build report and workbook", fixed = TRUE)
  expect_match(correct, "The report and workbook only, no submission package.", fixed = TRUE)
  expect_false(grepl("generate", correct, fixed = TRUE))
  expect_false(grepl("only<", correct, fixed = TRUE))   # not the duplicate's "...only"
})

test_that("the report and workbook built to correct the file read as a failing file's", {
  skip_if_not_installed("bslib")
  # After "I'll correct my file first", built: the failing file's headline, body
  # and download note; "Back to build options" stays.
  built <- function(verdict, choice = NULL) {
    rv <- major_rv(); rv$verdicts <- c(X = verdict)
    rv$dl_kind <- "revision"; rv$dl_bytes <- 2324882
    rv$dl_names <- c("X-report.pdf", "X_for_review.xlsx")
    list(banner = text_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE,
                                                         major_choice = choice)),
         action = text_of(banner(rv, major_choice = choice)))
  }
  FIX_BODY <- paste("Download them to see what to fix, then correct your file and upload",
                    "it again. The review workbook highlights the flagged cells.")
  FIX_NOTE <- "use them to correct your file, then upload it again · 2.2 MB"
  b <- built("PASS", "correct")
  expect_match(b$banner, "Your report and workbook are ready", fixed = TRUE)
  expect_match(b$banner, FIX_BODY, fixed = TRUE)
  expect_match(b$action, FIX_NOTE, fixed = TRUE)
  expect_match(b$action, "Back to build options", fixed = TRUE)
  expect_false(grepl("look over|look them over|go back to the build options", b$banner))
  expect_false(grepl("look them over", b$action, fixed = TRUE))

  # A failing file's own texts are as they were.
  f <- built("FAIL")
  expect_match(f$banner, "Your report and workbook are ready", fixed = TRUE)
  expect_match(f$banner, FIX_BODY, fixed = TRUE)
  expect_match(f$action, FIX_NOTE, fixed = TRUE)
  expect_match(f$action, "Back to the result", fixed = TRUE)

  # Any other report on a pass is still for looking over the data.
  for (ch in list(NULL, "as_is")) {
    p <- built("PASS", ch)
    expect_match(p$banner, paste("Download them to look over your data. The review workbook",
                                 "highlights the flagged cells. When you are ready, go back",
                                 "to the build options to build your submission package."),
                 fixed = TRUE)
    expect_match(p$action, "look them over before you build your package · 2.2 MB", fixed = TRUE)
    expect_false(grepl("correct your file", p$banner, fixed = TRUE))
  }

  # The failing file's texts (FIX_BODY and FIX_NOTE above) are also used for a
  # passing file when the report and workbook are built after "Not sure, or
  # mixed" for the sensor-height unit, or "I don't know" for the unit of a
  # measurement's values. Both answers leave the fix to the file, and their line
  # in the record of answers ends "Until then, no submission package can be
  # built."
  #
  # The banner then reads as it does after "I'll correct my file first" on the
  # Major findings question: it does not tell the submitter to go back to the
  # build options, and the "Back to build options" link stays.
  settle <- function(...) {
    rv <- major_rv(); rv$dl_kind <- "revision"; rv$dl_bytes <- 2324882
    rv$dl_names <- c("X-report.pdf", "X_for_review.xlsx")
    list(banner = text_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE, ...)),
         action = text_of(banner(rv, ...)))
  }
  for (a in list(list(heights_unsure = TRUE), list(units_unknown = TRUE))) {
    s <- do.call(settle, a)
    expect_match(s$banner, "Your report and workbook are ready", fixed = TRUE)
    expect_match(s$banner, FIX_BODY, fixed = TRUE)
    expect_match(s$action, FIX_NOTE, fixed = TRUE)
    expect_match(s$action, "Back to build options", fixed = TRUE)
    expect_false(grepl("look over|look them over|go back to the build options", s$banner))
  }
})

test_that("every other question comes first", {
  rv <- major_rv()
  gate_of <- function(...) attr(banner(rv, ...), "gate")
  asks_major <- function(...) grepl("major_choice", html_of(banner(rv, ...)), fixed = TRUE)
  # An open sensor height or unit question, or a not-sure answer, shows first.
  expect_identical(gate_of(heights_confirmed = FALSE), "heights")
  expect_identical(gate_of(heights_confirmed = FALSE, heights_unsure = TRUE), "height_unsure")
  expect_identical(gate_of(units_confirmed = FALSE), "unit")
  expect_identical(gate_of(units_confirmed = FALSE, units_unknown = TRUE), "unit_unknown")
  expect_identical(gate_of(geo_open = TRUE), "geo")
  for (a in list(list(heights_confirmed = FALSE), list(units_confirmed = FALSE),
                 list(geo_open = TRUE)))
    expect_false(do.call(asks_major, a))
  rv_s <- rv
  rv_s$sheet_detections <- list(list(case = "uncertain", sheet = "Sheet9"))
  expect_identical(attr(mebr:::.banner_action(rv_s, uncertain_acked = FALSE), "gate"),
                   "uncertain")
  rv_s$sheet_detections <- list(list(case = "duplicate", sheet = "Metadata (2)"))
  expect_identical(attr(banner(rv_s), "gate"), "duplicate")
  # Once those are settled, the Major findings question is the one left.
  expect_identical(gate_of(), "major")

  # The server's own gate checks (.app_build_gate_open,
  # .app_major_question_open) agree: the height question holds the build first,
  # and the Major question is "on screen" only once the height question is
  # answered.
  rv$has_heights <- TRUE
  expect_true(mebr:::.app_build_gate_open(rv, gets(), skip_major = TRUE))
  expect_false(mebr:::.app_major_question_open(rv, gets()))
  expect_false(mebr:::.app_build_gate_open(rv, gets(heights_unit = "cm"), skip_major = TRUE))
  expect_true(mebr:::.app_major_question_open(rv, gets(heights_unit = "cm")))
  # The guard holds the build on the Major question after the heights too.
  expect_true(mebr:::.app_build_gate_open(rv, gets(heights_unit = "cm")))
})

test_that("it is not asked on a fail, a rejected file, a pass without Major, or after the build", {
  asks <- function(rv) grepl("major_choice", html_of(banner(rv)), fixed = TRUE)
  rv <- major_rv()
  expect_true(asks(rv))
  fail <- rv; fail$verdicts <- c(X = "FAIL")
  expect_false(asks(fail))
  expect_false(mebr:::.app_major_gate_open(fail))
  rej <- rv; rej$verdicts <- c(X = "REJECTED")
  expect_false(asks(rej))
  none <- rv; none$flags <- sev_flags("Minor", "Minor", "Adjusted")
  expect_false(asks(none))
  expect_match(html_of(banner(none)), "id=\"generate\"", fixed = TRUE)
  expect_null(attr(banner(none), "gate"))
  built <- rv; built$dl_kind <- "package"; built$dl_names <- "X-report.pdf"
  expect_false(asks(built))
  building <- rv; building$mode <- "generate"; building$proc <- TRUE
  expect_false(asks(building))
  # And the Findings tab's line goes with it.
  for (r in list(fail, rej, none, built, building))
    expect_false(mebr:::.app_major_question_open(r, gets()))
})

test_that("the banner keeps the pass while the question is open", {
  skip_if_not_installed("bslib")
  h <- paste(as.character(mebr:::.render_verdict_banner(major_rv(), uncertain_acked = TRUE)),
             collapse = " ")
  # No answer to it can change the verdict, so the verdict is named and the
  # passing headline stays.
  expect_match(h, "Verdict: PASS", fixed = TRUE)
  expect_match(h, "Ready to package and send", fixed = TRUE)
  expect_false(grepl("waiting for your answers", h, fixed = TRUE))
  expect_false(grepl("Almost ready", h, fixed = TRUE))
  expect_match(h, "id=\"major_question\"", fixed = TRUE)
})

test_that("the answer is given back to its radio when the banner is drawn again", {
  for (ch in names(mebr:::.APP_MAJOR_CHOICES)) {
    b <- bound_inputs(html_of(banner(major_rv(), major_choice = ch)))
    expect_identical(b$major_choice, ch)
  }
  # Anything else is no answer.
  expect_null(bound_inputs(html_of(banner(major_rv(), major_choice = "maybe")))$major_choice)
})

# The Findings tab's line while the question is open: the same line for one
# finding and for several.
MAJOR_NOTE <- paste("When you are ready, choose how to continue at the top of the page:",
                    "build as it is, or correct your file first.")

test_that("the Findings tab says how to get back to the question while it is open", {
  note <- mebr:::.app_major_findings_note()
  expect_identical(text_of(note), paste(MAJOR_NOTE, "Back to the question"))
  expect_match(html_of(note),
               "<a href=\"#\" class=\"mebr-major-back\">Back to the question</a>", fixed = TRUE)

  rv <- major_rv()
  expect_true(mebr:::.app_major_question_open(rv, gets()))
  for (ch in names(mebr:::.APP_MAJOR_CHOICES)) {
    rv$major_choice <- ch
    expect_false(mebr:::.app_major_question_open(rv, gets()), info = ch)
  }
})

test_that("the findings list marks the sections that hold a Major finding", {
  fl <- data.frame(sheet = c("METADATA", "METADATA", "PEOPLE", "TIMESERIES"),
                   column = c("A", "B", "C", NA), severity = c("Major", "Minor", "Minor", "Major"),
                   flag_code = c("X1", "X2", "X3", "X4"), stringsAsFactors = FALSE)
  h <- paste(as.character(mebr:::.render_flags_accordion(fl)), collapse = " ")
  heads <- regmatches(h, gregexpr("<details class=\"fgroup\"[^>]*>[[:space:]]*<summary[^>]*>[[:space:]]*<span class=\"fgroup-name\">[^<]*",
                                  h))[[1]]
  expect_length(heads, 3L)
  marked <- grepl("data-major=\"true\"", heads, fixed = TRUE)
  names(marked) <- sub(".*>", "", heads)
  expect_identical(marked[c("METADATA", "PEOPLE", "TIMESERIES")],
                   c(METADATA = TRUE, PEOPLE = FALSE, TIMESERIES = TRUE))
  # Every section still starts closed.
  expect_false(grepl("<details class=\"fgroup\"[^>]* open", h))
})

test_that("the record says what was chosen, in the words of the card", {
  rec <- function(...) mebr:::.app_submitter_confirmations(list(verdicts = c(X = "PASS")),
                                                          gets(), ...)
  major <- function(r) Filter(mebr:::.app_is_major_entry, r)
  e5 <- major(rec(major_choice = "as_is", n_major = 5L))
  expect_length(e5, 1L)
  expect_identical(e5[[1]][c("class", "topic", "subject", "question", "answer", "asked")],
    list(class = "confirmed_as_is", topic = "Major findings", subject = "",
         question = "You have 5 Major findings. Look at them before you build?",
         answer = "Build as it is",
         asked = "You built the package with 5 Major findings as they are."))
  e1 <- major(rec(major_choice = "as_is", n_major = 1L))
  expect_identical(e1[[1]]$question, "You have 1 Major finding. Look at it before you build?")
  expect_identical(e1[[1]]$asked, "You built the package with 1 Major finding as it is.")

  rr <- rec(major_choice = "correct", n_major = 5L, review = TRUE)
  ec <- major(rr)
  expect_length(ec, 1L)
  expect_identical(ec[[1]][c("class", "topic", "question", "answer", "asked")],
    list(class = "scope", topic = "Major findings",
         question = "You have 5 Major findings. Look at them before you build?",
         answer = "I'll correct my file first: build the report and workbook",
         asked = paste("The report and workbook show where each finding is. Correct your",
                       "file and upload it again.")))
  # The build's own scope note still opens the record; the answer comes last.
  expect_identical(rr[[1]]$topic, "What you asked us to build")
  expect_true(mebr:::.app_is_major_entry(rr[[length(rr)]]))

  # Only for the build each answer leads to, and only when there was a question.
  expect_length(major(rec(major_choice = "as_is", n_major = 5L, review = TRUE)), 0L)
  expect_length(major(rec(major_choice = "correct", n_major = 5L)), 0L)
  expect_length(major(rec(major_choice = "as_is", n_major = 0L)), 0L)
  expect_length(major(rec(major_choice = NULL, n_major = 5L)), 0L)

  # As the app shows it under "What you confirmed": the topic and its line, with
  # no "You confirmed as correct: ..." before it, as the copied-series record
  # shows its own.
  line <- function(e) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ",
    paste(as.character(htmltools::tagList(mebr:::.app_confirmation_lines(e))), collapse = " "))))
  expect_identical(line(e5), paste0("Major findings · ",
                                    "You built the package with 5 Major findings as they are."))
  expect_identical(line(ec), paste0("Major findings · The report and workbook show ",
                                    "where each finding is. Correct your file and upload it again."))
})

test_that("each build's answer replaces an earlier build's in the record", {
  merge <- mebr:::.app_merge_confirmations
  as_is <- mebr:::.app_submitter_confirmations(list(), gets(), major_choice = "as_is",
                                               n_major = 5L)
  report <- mebr:::.app_submitter_confirmations(list(), gets(), major_choice = "correct",
                                                n_major = 5L, review = TRUE)
  unit <- list(class = "changed_on_request", topic = "Measurement units", subject = "x",
               question = "q", answer = "Degrees Celsius", asked = "a", stage = "unit_answer")
  # A package build that never finished, then the report and workbook.
  rec <- merge(list(unit), as_is, build = TRUE)
  rec <- merge(rec, report, build = TRUE)
  majors <- Filter(mebr:::.app_is_major_entry, rec)
  expect_length(majors, 1L)
  expect_identical(majors[[1]]$answer, mebr:::.APP_MAJOR_CHOICES[["correct"]])
  # The report's own scope note is kept beside it, not taken for it.
  scope <- Filter(function(e) identical(e$class, "scope") && !mebr:::.app_is_major_entry(e), rec)
  expect_length(scope, 1L)
  expect_identical(scope[[1]]$topic, "What you asked us to build")
  # A build without the question (a re-check found no Major) drops the old answer.
  expect_length(Filter(mebr:::.app_is_major_entry, merge(rec, list(unit), build = TRUE)), 0L)
  # An Apply is no build: it leaves the answer where it is.
  expect_identical(merge(rec, list(unit)), rec)
  # Before a build, the lists of earlier steps leave it out: it is asked again.
  kept <- mebr:::.app_earlier_decisions(merge(list(unit), as_is, build = TRUE))
  expect_identical(kept, list(unit))
})

test_that("the PDF's record prints the answer in its block", {
  rmd <- testthat::test_path("..", "..", "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  from <- grep("^```[{]r submitter-confirmations", src)
  to <- from + grep("^```$", src[(from + 1L):length(src)])[1]
  code <- src[(from + 1L):(to - 1L)]
  sec6 <- function(confs, built) {
    env <- new.env(parent = asNamespace("mebr"))
    env$params <- list(submitter_confirmations = confs, package_built = built,
                       in_app = TRUE, transformations = data.frame())
    env$tables <- list()
    env$render_meta_table <- function(df, ...) {
      env$tables[[length(env$tables) + 1L]] <- df
      invisible(NULL)
    }
    out <- paste(utils::capture.output(eval(parse(text = code), envir = env)), collapse = "\n")
    list(text = out, tables = env$tables)
  }
  pkg <- sec6(mebr:::.app_submitter_confirmations(list(), gets(), major_choice = "as_is",
                                                  n_major = 5L), TRUE)
  expect_match(pkg$text, "Findings you confirmed as correct", fixed = TRUE)
  row <- pkg$tables[[1]]
  expect_identical(row$Topic, "Major findings")
  expect_identical(row$Question, "You have 5 Major findings. Look at them before you build?")
  expect_identical(row$Answer, "Build as it is")
  expect_identical(row$Outcome, "You built the package with 5 Major findings as they are.")

  rep <- sec6(mebr:::.app_submitter_confirmations(list(), gets(), major_choice = "correct",
                                                  n_major = 5L, review = TRUE), FALSE)
  expect_match(rep$text, "What you chose to build", fixed = TRUE)
  tb <- rep$tables[[1]]
  expect_identical(tb$Topic, c("What you asked us to build", "Major findings"))
  expect_identical(tb$Answer[2], "I'll correct my file first: build the report and workbook")
  expect_identical(tb$Outcome[2], paste("The report and workbook show where each finding is.",
                                        "Correct your file and upload it again."))
})


# ---- in the running app -------------------------------------------------------

# Stand in for the worker: keep what each run was handed, run nothing.
local_args_worker <- function(launch_run, got) {
  assign("ensure_worker", function() list(call = function(func, args) {
    got$runs <- c(got$runs, list(args))
    invisible(NULL)
  }), envir = environment(launch_run))
}

test_that("the answer is held, gates the build, reaches the record and goes with a check", {
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(fx),
                                        type = "", datapath = fx, stringsAsFactors = FALSE))
    local_args_worker(launch_run, got)
    rv$verdicts <- c(ExamplePass = "PASS")
    rv$flags <- sev_flags(rep("Major", 5), "Minor")
    session$flushReact()
    got$banner <- paste(unlist(output$verdict_banner), collapse = " ")
    got$note <- paste(unlist(output$major_note), collapse = " ")
    # A click on the build before any answer is refused.
    session$setInputs(generate = 1)
    got$refused <- length(got$runs) == 0L && !length(rv$history)
    # "Build as it is": held on rv, the line on the Findings tab goes, the build runs.
    session$setInputs(major_choice = "as_is")
    got$held <- rv$major_choice
    got$note_after <- paste(unlist(output$major_note), collapse = " ")
    # Drawn again for another reason, the banner gives the answer back.
    rv$build_note <- "x"
    session$flushReact()
    got$redrawn <- bound_inputs(paste(unlist(output$verdict_banner), collapse = " "))$major_choice
    rv$build_note <- NULL
    session$setInputs(generate = 2)
    session$flushReact()
    got$build <- if (length(got$runs)) got$runs[[length(got$runs)]]
    # A re-check asks again (the Apply path calls launch_run directly).
    launch_run("validate")
    got$after_check <- rv$major_choice
    session$close()
  })
  expect_match(got$banner, "You have 5 Major findings. Look at them before you build?",
               fixed = TRUE)
  # Several findings: the Findings tab's line, with the "Back to the question"
  # link.
  expect_match(got$note, MAJOR_NOTE, fixed = TRUE)
  expect_match(got$note, ">Back to the question</a>", fixed = TRUE)
  expect_true(got$refused)
  expect_identical(got$held, "as_is")
  expect_false(grepl(MAJOR_NOTE, got$note_after, fixed = TRUE))
  expect_identical(got$redrawn, "as_is")
  expect_false(is.null(got$build))
  expect_false(got$build$review_only)
  majors <- Filter(mebr:::.app_is_major_entry, got$build$submitter_confirmations)
  expect_length(majors, 1L)
  expect_identical(majors[[1]]$asked, "You built the package with 5 Major findings as they are.")
  expect_null(got$after_check)
})

test_that("correcting first builds the report and workbook, recorded as such", {
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(fx),
                                        type = "", datapath = fx, stringsAsFactors = FALSE))
    local_args_worker(launch_run, got)
    rv$verdicts <- c(ExamplePass = "PASS")
    rv$flags <- sev_flags("Major", "Minor")
    session$flushReact()
    # One finding: the Findings tab's line reads as for several.
    got$note <- paste(unlist(output$major_note), collapse = " ")
    session$setInputs(major_choice = "correct")
    # Still no package: the build is refused ...
    session$setInputs(generate = 1)
    got$refused <- length(got$runs) == 0L
    # ... and the report route builds the report and workbook.
    session$setInputs(review_as_submitted = 1)
    session$flushReact()
    got$build <- if (length(got$runs)) got$runs[[length(got$runs)]]
    got$history <- length(rv$history)
    # The build finishing, as the poller leaves it: the banner over the files.
    rv$proc <- NULL
    rv$dl_kind <- "revision"; rv$dl_bytes <- 721010
    rv$dl_names <- c("ExamplePass-report.pdf", "ExamplePass_for_review.xlsx")
    session$flushReact()
    got$built <- paste(unlist(output$verdict_banner), collapse = " ")
    # A new file clears the answer, as it clears every other.
    session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(fx),
                                        type = "", datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(confirm_new_file = 1)
    got$after_new <- rv$major_choice
    session$close()
  })
  expect_match(got$note, MAJOR_NOTE, fixed = TRUE)
  expect_true(got$refused)
  expect_false(is.null(got$build))
  expect_true(got$build$review_only)
  # Built to correct the file: the failing file's words, the way back to the
  # build options kept.
  built <- trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", got$built)))
  expect_match(built, "Your report and workbook are ready", fixed = TRUE)
  expect_match(built, paste("Download them to see what to fix, then correct your file and",
                            "upload it again. The review workbook highlights the flagged",
                            "cells."), fixed = TRUE)
  expect_match(built, "use them to correct your file, then upload it again · 704 KB",
               fixed = TRUE)
  expect_match(built, "Back to build options", fixed = TRUE)
  expect_false(grepl("look over|look them over", built))
  majors <- Filter(mebr:::.app_is_major_entry, got$build$submitter_confirmations)
  expect_length(majors, 1L)
  expect_identical(majors[[1]]$question, "You have 1 Major finding. Look at it before you build?")
  expect_identical(majors[[1]]$answer, "I'll correct my file first: build the report and workbook")
  expect_identical(got$history, 1L)
  expect_null(got$after_new)
})

test_that("stepping back from the build returns to the question as it was answered", {
  expect_true("major_choice" %in% mebr:::.APP_DECISION_FIELDS)
  rv <- major_rv(); rv$major_choice <- "as_is"
  expect_identical(mebr:::.app_snapshot_state(rv, "build options")$decisions$major_choice,
                   "as_is")
})
