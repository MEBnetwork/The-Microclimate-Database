# A check that stops with an error is a check that has not been done, and a file
# that has not been fully checked is blocked (R/check_not_run.R). When the
# schema check, the microclimate check, the licence check or the copied-series
# check stops, it gives one Critical CHECK_NOT_RUN finding and the file is a
# FAIL. This prevents a file with text in a latitude, a missing height, an
# unaccepted licence or two identical sensors from passing because the check
# that would have found the problem stopped. The copied-timeframe check also
# gives CHECK_NOT_RUN when it stops with an error. When it has more than 30,000
# candidate pairs, it gives TS_DUPLICATE_TIMEFRAME_NOT_RUN instead
# (test-duplicate-timeframe.R).

# ---- the texts ---------------------------------------------------------------

test_that("the finding names the check, says it stopped with an error, and blocks", {
  what <- c(schema = "the values in your sheets against the submission template",
            microclimate = "the sensor heights and what each sensor measures",
            licence = "the licence",
            copied_series = "two sensors with the same measurements",
            copied_timeframe = "two sensors with the same measurements for part of the time")
  expect_identical(.CHECK_NOT_RUN_WHAT, what)
  # The words: it stopped with an error, and nothing about whose fault.
  for (ck in names(what)) {
    expect_identical(.check_not_run_text(ck), paste0(
      "We could not run the check of ", what[[ck]], " on your file: the check stopped with an error. ",
      "Until it has run, your file has not been fully checked, so the submission is blocked."))
    expect_false(grepl("error in the app|not in your file", .check_not_run_text(ck)))
  }
  f <- .check_not_run_flag("licence")
  expect_identical(f$severity, "CRITICAL")
  expect_identical(f$flag, "CHECK_NOT_RUN")
  expect_true(is.na(f$column))
  expect_identical(.check_not_run_flag("copied_series", "RAW_DATA_IDENTIFIER")$column, "RAW_DATA_IDENTIFIER")
  expect_error(.check_not_run_flag("no_such_check"))
})

test_that("How to fix names the address, and the run's reference when there is one", {
  # No promise of what the MDB team will do, and no claim that the data is fine.
  expect_identical(.check_not_run_fix(),
                   "Please contact the MDB team (meb-network@outlook.com), so we can look into it.")
  withr::local_options(mebr.contact = "beta_desk@example.org",
                       mebr.run_reference = "MDB-20261025-101530-a3f1")
  expect_identical(.check_not_run_fix(), paste(
    "Please contact the MDB team (beta_desk@example.org) and mention reference MDB-20261025-101530-a3f1,",
    "so we can look into it."))
  expect_identical(.check_not_run_flag("schema")$suggestion, .check_not_run_fix())
  expect_false(grepl("Nothing in your file|we will", .check_not_run_fix()))
  # Outside the app there is no reference: the words are left out with it.
  withr::local_options(mebr.run_reference = NULL)
  expect_false(grepl("reference", .check_not_run_fix(), fixed = TRUE))
  expect_identical(.check_not_run_fix(),
                   "Please contact the MDB team (beta_desk@example.org), so we can look into it.")
})

test_that("every text keeps the app's voice", {
  withr::local_options(mebr.run_reference = "MDB-20261025-101530-a3f1")
  txt <- c(unlist(lapply(names(.CHECK_NOT_RUN_WHAT), .check_not_run_text)), .check_not_run_fix(),
           unlist(.FLAG_GLOSSARY[["CHECK_NOT_RUN"]]), .FLAG_EXAMPLES[["CHECK_NOT_RUN"]],
           .FLAG_LOCATIONS[["CHECK_NOT_RUN"]])
  for (t in txt) {
    expect_false(grepl(paste(intToUtf8(c(0x2014L, 0x2013L), multiple = TRUE), collapse = "|"), t), info = t)
    expect_false(grepl("reading|\\bfire[sd]?\\b", t, ignore.case = TRUE), info = t)
    expect_false(grepl("(?<!submission )\\btemplate", t, perl = TRUE), info = t)
  }
})

# ---- the registries ----------------------------------------------------------

test_that("CHECK_NOT_RUN is a registered Critical finding with its own advice and its own card", {
  g <- .FLAG_GLOSSARY[["CHECK_NOT_RUN"]]
  expect_identical(g$severity, "CRITICAL")
  # What it means and How to fix, and the example.
  expect_identical(g$description, paste(
    "One of the checks stopped with an error, so part of your file has not been checked. A file is",
    "only fully checked when every check has run, so this blocks the submission until the check",
    "has run."))
  expect_identical(g$suggestion, "Please contact the MDB team, so we can look into it.")
  expect_identical(.FLAG_EXAMPLES[["CHECK_NOT_RUN"]], paste0(
    "The licence check stops with an error, so the licence has not been checked, and the submission ",
    "is blocked until the check has run."))
  # Where it appears.
  expect_identical(.FLAG_LOCATIONS[["CHECK_NOT_RUN"]], "The finding says which check stopped.")
  x <- mdb_flag_glossary()
  expect_identical(x$Severity[x[["Flag code"]] == "CHECK_NOT_RUN"], "CRITICAL")
  expect_true(mdb_explain_flag("CHECK_NOT_RUN")$blocks)
  # Its advice is written for the file (the address, the reference), and its code has no column.
  expect_true(.is_own_fix("CHECK_NOT_RUN"))
  expect_true("CHECK_NOT_RUN" %in% .APP_DETAIL_CODES)
  expect_identical(unname(.FLAG_RENAME["CHECK_NOT_RUN"]), "CHECK_NOT_RUN")
  expect_identical(.BUILD_ERROR_TABLE_FLAG_RENAME, .FLAG_RENAME)
})

test_that("the card shows the finding's own text and its advice, with no general line above", {
  fl <- .check_not_run_flag("licence")
  tail <- paste(fl$description, "Fix:", fl$suggestion)
  expect_identical(.app_finding_detail("CHECK_NOT_RUN", tail), fl$description)
  expect_identical(.app_finding_fix("CHECK_NOT_RUN", tail), fl$suggestion)
  expect_identical(.flag_glossary_entry("CHECK_NOT_RUN", NA, "Critical")$description, "")
  card <- .flag_row("METADATA", NA_character_, "Critical", "CHECK_NOT_RUN",
                    detail = .app_finding_detail("CHECK_NOT_RUN", tail),
                    fix = .app_finding_fix("CHECK_NOT_RUN", tail))
  txt <- gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", paste(as.character(card), collapse = " ")))
  expect_match(txt, fl$description, fixed = TRUE)
  expect_match(txt, fl$suggestion, fixed = TRUE)
  expect_false(grepl(.FLAG_GLOSSARY[["CHECK_NOT_RUN"]]$description, txt, fixed = TRUE))
  # Through the error table the Column cell is empty, not the code.
  rep <- list(METADATA = list(Critical = list(MISSING = character(0), ERRORS = list(
    CHECK_NOT_RUN__1 = list(errors = data.frame(row = NA_integer_, column = NA_character_,
                                                 value = NA_character_, description = fl$description,
                                                 suggestion = fl$suggestion, stringsAsFactors = FALSE),
                            reference = "critical"))),
    Major = list(MISSING = character(0), ERRORS = list()),
    Minor = list(MISSING = character(0), ERRORS = list())))
  et <- build_error_table(rep)
  expect_identical(et$Flag, "CHECK_NOT_RUN")
  expect_identical(et$Column, "")
  expect_identical(et$Issue, paste0(fl$description, " Fix: ", fl$suggestion))
  expect_true(bexis_eval(rep))
})

# ---- the schema's flag reaches the findings ------------------------------------

test_that("the schema's CHECK_NOT_RUN is one finding for the dataset, however many sheets stopped", {
  nr <- function() list(flags = .check_not_run_flag("schema"), n_checked = 0L)
  ok <- list(flags = data.frame(), n_checked = 3L)
  r <- .schema_not_run_results(list("DS/Metadata" = nr(), "DS/People" = nr(), "DS/Species details" = ok,
                                    "Other/Metadata" = ok, "Third/Metadata" = nr()))
  expect_named(r, c("DS", "Third"))
  expect_identical(r$DS$flags$flag, "CHECK_NOT_RUN")
  expect_identical(r$DS$per_row$flag_code, "CHECK_NOT_RUN")
  expect_identical(names(r$DS$per_row), c("sheet", "row", "column", "flag_code", "severity", "detail", "rdi"))
  expect_length(.schema_not_run_results(list("DS/Metadata" = ok)), 0L)
  # Through the batch too, a sheet whose schema check stops gives CHECK_NOT_RUN.
  testthat::local_mocked_bindings(validate_schema = function(...) stop("boom"))
  sc <- suppressWarnings(suppressMessages(validate_schema_batch(
    list(DS = list(Metadata = data.frame(a = 1), People = data.frame(b = 2))), NULL)))
  expect_identical(sc[["DS/Metadata"]]$flags$flag, "CHECK_NOT_RUN")
})


# ---- the four checks and the timeframe's error case, through the pipeline --------

# A check made to stop with an error for the length of `code`.
cnr_with_stop <- function(fname, code) {
  ns <- asNamespace("mebr")
  old <- get(fname, envir = ns)
  unlockBinding(fname, ns)
  assign(fname, function(...) stop("boom"), envir = ns)
  on.exit({ assign(fname, old, envir = ns); lockBinding(fname, ns) }, add = TRUE)
  force(code)
}
# A column of a sheet by its name in any case (the fixture's spelling is not assumed).
cnr_set <- function(df, name, value) {
  j <- match(tolower(name), tolower(names(df)))
  stopifnot(!is.na(j))
  df[[j]] <- value
  df
}
# Hourly series of one value pattern for each identifier, as the pipeline tests make them.
cnr_long_ts <- function(ids, n = 400L) {
  t <- as.POSIXct("2023-06-01", tz = "UTC") + (seq_len(n) - 1L) * 3600
  v <- round(12 + 6 * sin(seq_len(n) / 9) + 0.4 * sin(seq_len(n) / 2.3), 2)
  do.call(rbind, lapply(ids, function(id) data.frame(
    Raw_data_identifier = id, Year = as.integer(format(t, "%Y")),
    Month = as.integer(format(t, "%m")), Day = as.integer(format(t, "%d")),
    `Time (24H)` = format(t, "%H:%M:%S"), clim_ts_values = v,
    check.names = FALSE, stringsAsFactors = FALSE)))
}

# The verdict and findings of a check of ExamplePass with some sheets replaced.
cnr_check <- function(set = list(), ...) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  .wb(dir, id = "Demo", set = set)
  out <- withr::local_tempdir(.local_envir = parent.frame())
  st <- suppressWarnings(suppressMessages(run_pipeline(mdb_config(dir, out, validate_only = TRUE, ...))))
  list(state = st, verdict = unname(st$verdicts[["Demo"]]),
       table = build_error_table(st$batch_tr$report[["Demo"]]))
}
cnr_md <- function(...) {
  md <- .ex_sheet("Metadata"); a <- list(...)
  for (nm in names(a)) md <- cnr_set(md, nm, a[[nm]])
  list(Metadata = md)
}

test_that("the file passes, and with a check stopped it is a FAIL with CHECK_NOT_RUN (the five sites)", {
  skip_if_not_installed("openxlsx")
  base <- cnr_check()
  expect_identical(base$verdict, "PASS")
  expect_false("CHECK_NOT_RUN" %in% base$table$Flag)
  stopped <- c(schema = "validate_schema", microclimate = "validate_microclimate",
               licence = "validate_licence", copied_series = ".dup_series_table",
               copied_timeframe = ".dup_timeframe_pairs")
  for (ck in names(stopped)) {
    r <- cnr_with_stop(stopped[[ck]], cnr_check())
    expect_identical(r$verdict, "FAIL", info = ck)
    i <- which(r$table$Flag == "CHECK_NOT_RUN")
    expect_length(i, 1L)
    expect_identical(r$table$Severity[i], "Critical", info = ck)
    expect_match(r$table$Issue[i], paste0("^We could not run the check of ", .CHECK_NOT_RUN_WHAT[[ck]], " on your file"),
                 info = ck)
    expect_match(r$table$Issue[i], "Fix: Please contact the MDB team (", fixed = TRUE, info = ck)
    # The error is still recorded: the [mebr-check] line is kept.
    expect_gte(length(r$state$check_errors), 1L)
  }
})

test_that("a finding the stopped check would have made is gone, and the file is still blocked", {
  skip_if_not_installed("openxlsx")
  # An unaccepted licence: Critical when the check runs.
  md <- cnr_md(Licence = "All rights reserved")
  ran <- cnr_check(md)
  expect_identical(ran$verdict, "FAIL")
  expect_true("LICENCE_NOT_ACCEPTED" %in% ran$table$Flag)
  expect_false("CHECK_NOT_RUN" %in% ran$table$Flag)
  stopped <- cnr_with_stop("validate_licence", cnr_check(md))
  expect_false("LICENCE_NOT_ACCEPTED" %in% stopped$table$Flag)
  expect_identical(stopped$verdict, "FAIL")
  expect_true("CHECK_NOT_RUN" %in% stopped$table$Flag)
  # The app asks no licence question for a check that did not run.
  expect_length(stopped$state$licence_detections, 0L)
})

test_that("text in a latitude: the schema check, stopped, no longer lets the file pass", {
  skip_if_not_installed("openxlsx")
  md <- cnr_md(Latitude = "north")
  expect_identical(cnr_check(md)$verdict, "FAIL")
  r <- cnr_with_stop("validate_schema", cnr_check(md))
  expect_identical(r$verdict, "FAIL")
  expect_true("CHECK_NOT_RUN" %in% r$table$Flag)
  # One finding for the dataset, though several sheets stopped.
  expect_identical(sum(r$table$Flag == "CHECK_NOT_RUN"), 1L)
  expect_false(any(grepl("north", r$table$Issue, fixed = TRUE)))
})

test_that("a missing height: the microclimate check, stopped, no longer lets the file pass", {
  skip_if_not_installed("openxlsx")
  md <- cnr_md(Sensor_height = NA_real_)
  expect_identical(cnr_check(md)$verdict, "FAIL")
  r <- cnr_with_stop("validate_microclimate", cnr_check(md))
  expect_identical(r$verdict, "FAIL")
  expect_true("CHECK_NOT_RUN" %in% r$table$Flag)
})

test_that("two identical sensors: the copied-series check, stopped, no longer lets the file pass", {
  skip_if_not_installed("openxlsx")
  md <- .ex_sheet("Metadata"); row2 <- md[1, , drop = FALSE]
  row2$meta_id <- 2; row2$Raw_data_identifier <- "DemoPlot1_TemperatureB"; row2$Sensor_code <- "TemperatureB"
  ppl <- cnr_set(.ex_sheet("People"), "meta_id", "1-2")
  set <- list(Metadata = rbind(md, row2), People = ppl,
              `Raw time series data` = cnr_long_ts(c("DemoPlot1_Temperature", "DemoPlot1_TemperatureB")))
  ran <- cnr_check(set)
  expect_identical(ran$verdict, "FAIL")
  expect_true("TS_DUPLICATE_SERIES" %in% ran$table$Flag)
  r <- cnr_with_stop(".dup_series_table", cnr_check(set))
  expect_false("TS_DUPLICATE_SERIES" %in% r$table$Flag)
  expect_identical(r$verdict, "FAIL")
  i <- which(r$table$Flag == "CHECK_NOT_RUN")
  expect_length(i, 1L)
  expect_identical(r$table$Sheet[i], "TIMESERIES")
  expect_match(r$table$Issue[i], "^We could not run the check of two sensors with the same measurements on your file")
})

test_that("the run's reference is in the advice when the worker has one", {
  skip_if_not_installed("openxlsx")
  withr::local_options(mebr.run_reference = "MDB-20261025-101530-a3f1")
  r <- cnr_with_stop("validate_licence", cnr_check())
  i <- which(r$table$Flag == "CHECK_NOT_RUN")
  expect_match(r$table$Issue[i], "and mention reference MDB-20261025-101530-a3f1, so we can look into it.",
               fixed = TRUE)
})

test_that("the finding is in the review workbook's Summary", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")), "no LaTeX engine available")
  dir <- withr::local_tempdir()
  .wb(dir, id = "Demo")
  out <- withr::local_tempdir()
  cnr_with_stop("validate_licence",
    suppressWarnings(suppressMessages(run_pipeline(mdb_config(dir, out, reference_year = 2026L, review_only = TRUE)))))
  wbk <- list.files(out, "_for_review[.]xlsx$", recursive = TRUE, full.names = TRUE)[1]
  expect_false(is.na(wbk))
  s <- as.data.frame(suppressMessages(readxl::read_excel(
    wbk, sheet = "Summary", col_names = FALSE, col_types = "text",
    range = readxl::cell_limits(c(1L, 1L), c(NA, NA)), .name_repair = "minimal")))
  h <- which(s[[1]] == "Code")[1]
  sm <- s[(h + 1L):nrow(s), , drop = FALSE]; names(sm) <- unlist(s[h, ], use.names = FALSE)
  row <- sm[!is.na(sm$Code) & sm$Code == "CHECK_NOT_RUN", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row$Severity, "CRITICAL")
  expect_match(row$Description, "^We could not run the check of the licence on your file")
})

# ---- the banner of a file whose only Critical findings are a check that stopped ---------------

# The findings of a run as the app holds them (rv$flags): one row each.
cnr_flags <- function(...) {
  codes <- c(...)
  data.frame(severity = rep("Critical", length(codes)), flag_code = codes,
             sheet = "METADATA", column = NA_character_, stringsAsFactors = FALSE)
}
cnr_banner <- function(flags, verdict = "FAIL", ref = "MDB-20261025-101530-a3f1", ...) {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  rv <- list(mode = NULL, proc = NULL, verdicts = c(SiteA = verdict), flags = flags, run_ref = ref, ...)
  gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", paste(as.character(.render_verdict_banner(rv)), collapse = " ")))
}

test_that("a FAIL whose Critical findings are all a check not run is told so, with the address and reference", {
  withr::local_options(mebr.contact = "beta_desk@example.org")
  h <- cnr_banner(cnr_flags("CHECK_NOT_RUN"))
  expect_match(h, "We could not finish checking this file", fixed = TRUE)
  expect_match(h, paste("A check could not be run on your whole file, so it has not been fully checked. Please contact",
                        "the MDB team (beta_desk@example.org) and mention reference MDB-20261025-101530-a3f1,",
                        "so we can look into it."), fixed = TRUE)
  # Not the usual FAIL words.
  expect_false(grepl("A few things to fix", h, fixed = TRUE))
  expect_false(grepl("Correct your file and upload it again", h, fixed = TRUE))
  # Several of them (two datasets, or two checks) are still all CHECK_NOT_RUN.
  expect_match(cnr_banner(cnr_flags("CHECK_NOT_RUN", "CHECK_NOT_RUN")),
               "We could not finish checking this file", fixed = TRUE)
  # A Major beside it does not block, so it does not change the banner.
  fl <- rbind(cnr_flags("CHECK_NOT_RUN"), data.frame(severity = "Major", flag_code = "TS_VALUE_CONFLICT",
                                                      sheet = "TIMESERIES", column = NA_character_))
  expect_match(cnr_banner(fl), "We could not finish checking this file", fixed = TRUE)
})

test_that("with no reference the words 'and mention reference' are left out", {
  withr::local_options(mebr.contact = "beta_desk@example.org")
  for (ref in list(NULL, NA_character_, "")) {
    h <- cnr_banner(cnr_flags("CHECK_NOT_RUN"), ref = ref)
    expect_match(h, paste("Please contact the MDB team (beta_desk@example.org), so we can look into it."),
                 fixed = TRUE)
    expect_false(grepl("mention reference", h, fixed = TRUE))
  }
  expect_identical(.app_not_run_subtitle("a@b.org", NULL), paste(
    "A check could not be run on your whole file, so it has not been fully checked. Please contact the MDB team",
    "(a@b.org), so we can look into it."))
})

test_that("the 30,000-pair limit gets the same banner, alone or beside a check that stopped", {
  # (the banner applies when the Critical findings are all CHECK_NOT_RUN or
  # TS_DUPLICATE_TIMEFRAME_NOT_RUN)
  withr::local_options(mebr.contact = "beta_desk@example.org")
  for (codes in list("TS_DUPLICATE_TIMEFRAME_NOT_RUN", c("CHECK_NOT_RUN", "TS_DUPLICATE_TIMEFRAME_NOT_RUN"))) {
    h <- cnr_banner(do.call(cnr_flags, as.list(codes)))
    expect_match(h, "We could not finish checking this file", fixed = TRUE, info = codes)
    expect_match(h, paste("A check could not be run on your whole file, so it has not been fully checked.",
                          "Please contact the MDB team (beta_desk@example.org) and mention reference",
                          "MDB-20261025-101530-a3f1, so we can look into it."), fixed = TRUE, info = codes)
    expect_false(grepl("A few things to fix", h, fixed = TRUE), info = codes)
  }
  expect_true(.app_criticals_all_not_run(cnr_flags("TS_DUPLICATE_TIMEFRAME_NOT_RUN")))
})

test_that("with any other Critical beside it, the usual FAIL banner stays", {
  for (other in c("TS_VALUE_CONFLICT", "LICENCE_NOT_ACCEPTED")) {
    for (nr in c("CHECK_NOT_RUN", "TS_DUPLICATE_TIMEFRAME_NOT_RUN")) {
      h <- cnr_banner(cnr_flags(nr, other))
      expect_match(h, "A few things to fix before this can be submitted", fixed = TRUE, info = paste(nr, other))
      expect_false(grepl("We could not finish checking this file", h, fixed = TRUE), info = paste(nr, other))
    }
  }
  # Another Critical alone is the usual banner too.
  expect_match(cnr_banner(cnr_flags("TS_VALUE_CONFLICT")), "A few things to fix before this can be submitted",
               fixed = TRUE)
  # A pass, or no findings, never gets it.
  expect_false(grepl("We could not finish", cnr_banner(cnr_flags("CHECK_NOT_RUN"), verdict = "PASS"), fixed = TRUE))
  expect_false(.app_criticals_all_not_run(NULL))
  expect_false(.app_criticals_all_not_run(cnr_flags("CHECK_NOT_RUN")[0, ]))
  expect_false(.app_criticals_all_not_run(data.frame(severity = "Major", flag_code = "CHECK_NOT_RUN")))
})
