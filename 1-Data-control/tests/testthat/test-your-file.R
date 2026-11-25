# The "Your file" tab (R/app_your_file.R): the submitter's sheets as sent, the
# rows with a finding marked, and a link under each card that has rows.
#
# What is pinned here: the per-row records and the sheets reach the view; the
# Row numbers are the rows of the submitter's own Excel file (not "row + 1");
# the tint is the review workbook's _MAX_SEVERITY_ rule; the cell a finding
# names is outlined; the table opens on the findings view (the rows and the
# columns with a finding, and the columns that identify each row) and a card's
# link narrows it to that finding; the Finding column, "+N more" and the tint
# follow the finding you came from; the panel under the table (order, five at a
# time, "this finding", the link to the card); the four texts for what could not
# be shown; the keyboard, no stripes and the selected row's dark text; the
# switch turns the whole thing off; the findings of the vegetation and species
# sheets are not shown; the severity pills reach a contrast of 4.5:1 in both
# themes; and the texts keep the app's voice.

skip_if_not_installed("shiny")
skip_if_not_installed("openxlsx")

# ---- a workbook with known findings, and the state a check keeps -----------------

# The fixture's Metadata row, repeated with changes, on the sheet of
# ExamplePass:
#   Excel row 2  the fixture's own row (a Major: SENSOR_LENGTH_UNEXPECTED)
#   Excel row 3  Experimental_manipulation MAYBE (Minor levels violation), and an
#                identifier with no measurements (Critical, on Raw_data_identifier)
#   Excel row 4  left empty on purpose
#   Excel row 5  an elevation out of range, a text Sensor_accuracy
#   Excel row 6  a logger type the pipeline rewrites (TMS5): an Adjusted finding on
#                its Logger_type cell
#   Excel row 7  a licence MDB does not accept (Critical)
# Excel rows 2, 5, 6 and 7 share the Raw_data_identifier DemoPlot1_Temperature,
# so each also has the Critical CROSSREF_DUPLICATE_KEY, and every data row is
# tinted Critical.
# `header_row` moves the column names down (rows above are empty), and
# `template_rows = TRUE` adds the template's note two rows under the data.
yf_workbook <- function(header_row = 1L, template_rows = FALSE) {
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  md <- as.data.frame(readxl::read_excel(fx, sheet = "Metadata", col_types = "text",
                                         .name_repair = "minimal"), check.names = FALSE)
  base <- md[1, , drop = FALSE]
  mk <- function(id, rdi, ...) {
    r <- base
    r$meta_id <- as.character(id); r$Raw_data_identifier <- rdi
    r$Logger_code <- sub("_.*$", "", rdi)
    ch <- list(...)
    for (n in names(ch)) r[[n]] <- ch[[n]]
    r
  }
  rows <- list(
    base,
    mk(2, "DemoPlot2_Temperature", Experimental_manipulation = "MAYBE", Site_id = "DemoPlot2"),
    base[0, ][NA_integer_, ],
    mk(3, "DemoPlot1_Temperature", Elevation = "-9999", Sensor_accuracy = "abc", Site_id = "DemoPlot3"),
    mk(4, "DemoPlot1_Temperature", Sensor_length = "NA", Logger_type = "TMS5", Site_id = "DemoPlot4"),
    mk(5, "DemoPlot1_Temperature", Licence = "MIT", Site_id = "DemoPlot5"))
  w <- do.call(rbind, rows); rownames(w) <- NULL
  texty <- c("Experimental_manipulation", "Licence", "Sensor_shielding_type", "Unit", "Logger_brand",
             "Logger_type", "Timezone", "Time_difference", "Country_code", "Raw_data_identifier",
             "Logger_code", "Site_id", "Experiment_name", "Logger_serial_number",
             "Microclimate_measurement", "Sensor_code", "Sensor_shielding", "Species_composition",
             "Species_trait", "Experiment_insitu", "Experiment_climate", "Experiment_citizens")
  for (n in setdiff(names(w), texty)) {
    v <- suppressWarnings(as.numeric(w[[n]]))
    if (all(is.na(v) == (is.na(w[[n]]) | w[[n]] == "NA"))) w[[n]] <- v
  }
  wb <- openxlsx::loadWorkbook(fx)
  openxlsx::deleteData(wb, "Metadata", cols = 1:60, rows = 1:30, gridExpand = TRUE)
  openxlsx::writeData(wb, "Metadata", w, startRow = header_row)
  if (isTRUE(template_rows)) {
    # The template's own note, two rows under the last data row.
    last <- header_row + nrow(w)
    openxlsx::writeData(wb, "Metadata", "IMPORTANT GENERAL INFORMATION [REMOVE WHEN SUBMITTING]:",
                        startRow = last + 2L, colNames = FALSE)
  }
  p <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "demo_k1.xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}

# Run a check on `p` as the app does (load, clean, validate), keep the state.
yf_check <- function(p) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  file.copy(p, file.path(d, basename(p)))
  out <- withr::local_tempdir(.local_envir = parent.frame())
  st <- suppressMessages(run_pipeline(mdb_config(d, out, validate_only = TRUE)))
  id <- names(st$verdicts)[1]
  f <- list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  list(state = st, id = id,
       flags = if (length(f)) utils::read.csv(f[1], stringsAsFactors = FALSE) else data.frame())
}

# One check of the plain workbook, shared by the tests that only read it.
.yf_cache <- new.env()
yf_demo <- function() {
  if (is.null(.yf_cache$demo)) {
    local({
      p <- yf_workbook()
      .yf_cache$demo <- yf_check(p)
      .yf_cache$demo$payload <- mebr:::.yf_payload(.yf_cache$demo$state, .yf_cache$demo$id)
    })
  }
  .yf_cache$demo
}

# A payload from records written by hand, on a sheet written by hand. `extra` adds
# more sheets (a named list), `paths` is what the run says its files were.
yf_synthetic <- function(pr, df = NULL, name = "Metadata", key_col = NULL, extra = NULL,
                         paths = character(0)) {
  if (is.null(df)) df <- data.frame(meta_id = as.character(1:4), Elevation = c("10", "20", "30", "40"),
                                    Licence = c("CC-BY", "CC-BY", "MIT", "CC-BY"), stringsAsFactors = FALSE)
  sheets <- c(stats::setNames(list(df), name), extra)
  st <- list(norm_orig = list(DS = sheets), paths = paths)
  if (!is.null(key_col))
    st$schema_results <- stats::setNames(list(list(key_col = key_col)), paste0("DS/", name))
  mebr:::.yf_payload(st, "DS", pr = pr)
}
pr_row <- function(row, column, code, severity, detail = "d", sheet = "Metadata") {
  data.frame(identifier = "DS", sheet = sheet, row = as.integer(row), column = column,
             flag_code = code, severity = severity, detail = detail, stringsAsFactors = FALSE)
}

# A sheet of six columns and four rows, for the view tests: the first column is the
# row's key, Raw_data_identifier is written in another case, Notes and Extra have no
# finding, and row 2's Elevation is empty.
vdf <- function() data.frame(
  Site = c("S1", "S2", "S3", "S4"), Notes = c("n1", "n2", "n3", "n4"),
  raw_DATA_identifier = c("r1", "r2", "r3", "r4"),
  Elevation = c("10", NA, "30", "40"), Licence = c("CC-BY", "CC-BY", "MIT", "CC-BY"),
  Extra = c("x1", "x2", "x3", "x4"), stringsAsFactors = FALSE)
# Row 1: one Major. Row 2: a Major on the empty cell, a Critical and a Minor on Licence.
# Row 3: an Adjusted finding alone. Row 4: nothing.
vrec <- function() rbind(
  pr_row(1, "Elevation", "RANGE", "MAJOR", "r1"),
  pr_row(2, "Elevation", "RANGE", "MAJOR", "r2"),
  pr_row(2, "Licence", "LIC", "CRITICAL", "l"),
  pr_row(2, "Licence", "LEVELS", "MINOR", "m"),
  pr_row(3, "Licence", "ADJ", "ADJUSTED", "a"))
# The cards that go with them, as the Findings tab lists them.
vflags <- function() data.frame(
  sheet = "METADATA", column = c("ELEVATION", "LICENCE", "LICENCE", "LICENCE"),
  flag_code = c("RANGE", "LIC", "LEVELS", "ADJ"),
  severity = c("Major", "Critical", "Minor", "Adjusted"), stringsAsFactors = FALSE)
vkey <- function(code) {
  f <- vflags(); i <- which(f$flag_code == code)
  mebr:::.yf_key(f$sheet[i], f$flag_code[i], f$column[i], f$severity[i])
}

html <- function(x) gsub(">[[:space:]]+<", "><", paste(as.character(x), collapse = " "))
# The text of some markup, tags gone and spaces squeezed.
plain <- function(x) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html(x))))

# The tab's styles on one line, so a rule can be matched across the line breaks between its parts.
yf_css_flat <- function() {
  x <- gsub("[[:space:]]+", " ", mebr:::.yf_css())
  gsub("([{;]) ", "\\1", x)
}
# What a render function of the server gave, as markup (testServer hands it back as list(html, deps)).
out_html <- function(x) {
  if (is.null(x)) return("")
  paste(as.character(if (is.list(x) && !is.null(x$html)) x$html else unlist(x)), collapse = " ")
}

# The view of a payload as the table gets it: the rows and columns, the frame, and
# the Finding cell of each row as text.
yf_frame <- function(yf, sheet = "Metadata", ctx = NULL, scope = "all") {
  v <- mebr:::.yf_view(yf, sheet, ctx, scope)
  f <- yf$findings[yf$findings$sheet == sheet, , drop = FALSE]
  fr <- mebr:::.yf_table_frame(yf$sheets[[sheet]], f, v, ctx)
  list(view = v, frame = fr, finding = vapply(fr$Finding, plain, character(1), USE.NAMES = FALSE))
}

# Run the tab's server on a payload, in a test session. `then` is called with the session,
# input, output and rv of the server, and may put what it reads into `got`.
yf_run <- function(yf, verdicts = c(DS = "FAIL"), flags = NULL, then = NULL) {
  got <- new.env()
  shiny::testServer(function(input, output, session) {
    rv <- shiny::reactiveValues(your_file = yf, verdicts = verdicts, flags = flags)
    mebr:::.yf_server(input, output, session, rv)
  }, {
    got$panel <- out_html(output$yf_panel)
    got$note <- out_html(output$yf_rownote)
    got$bar <- out_html(output$yf_bar)
    if (is.function(then)) then(session, input, output, rv, got)
  })
  as.list(got)
}
# The line over the table, without markup.
bar_line <- function(txt) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", txt)))


# ---- the switch ------------------------------------------------------------------

test_that("the tab is on unless the option or the environment variable turns it off", {
  withr::local_options(mebr.app_your_file = NULL)
  withr::local_envvar(MEBR_APP_YOUR_FILE = NA)
  expect_true(mebr:::.yf_enabled())
  for (v in c("0", "false", "FALSE", "no", "off", " 0 ")) {
    withr::local_envvar(MEBR_APP_YOUR_FILE = v)
    expect_false(mebr:::.yf_enabled(), info = v)
  }
  for (v in c("1", "true", "", "maybe")) {      # a typo does not hide the tab
    withr::local_envvar(MEBR_APP_YOUR_FILE = v)
    expect_true(mebr:::.yf_enabled(), info = v)
  }
  # The option is read first, either way round.
  withr::local_envvar(MEBR_APP_YOUR_FILE = "0")
  withr::local_options(mebr.app_your_file = TRUE)
  expect_true(mebr:::.yf_enabled())
  withr::local_envvar(MEBR_APP_YOUR_FILE = "1")
  withr::local_options(mebr.app_your_file = FALSE)
  expect_false(mebr:::.yf_enabled())
})

test_that("the tab sits directly after Findings, and is not there when the switch is off", {
  skip_if_not_installed("bslib")
  tabs <- function() {
    h <- paste(as.character(mebr:::app_ui()), collapse = " ")
    a <- regmatches(h, gregexpr("<a [^>]*data-bs-toggle=\"tab\"[^>]*>", h))[[1]]
    sub("^.*data-value=\"([^\"]+)\".*$", "\\1", a)
  }
  withr::local_options(mebr.app_your_file = TRUE)
  on <- tabs()
  expect_identical(on[1:3], c("Findings", "Your file", "Verify"))
  withr::local_options(mebr.app_your_file = FALSE)
  off <- tabs()
  expect_false("Your file" %in% off)
  expect_identical(off, setdiff(on, "Your file"))
  # And nothing of it travels in the page: no script, no styles.
  h <- paste(as.character(mebr:::app_ui()), collapse = " ")
  expect_false(grepl("yf-link|yf_panel|yf_show|yf-pill|yf-fix", h))
})

test_that("the tab names the time series tab as the app shows it", {
  # The intro points to the tab by its display name; this fails when that name
  # changes in app_ui.R, so the intro is changed with it.
  src <- test_path("..", "..", "R", "app_ui.R")
  skip_if_not(file.exists(src), "package sources not available")
  expect_true(any(grepl(sprintf("nav_panel\\(\"%s\"", mebr:::.YF_TS_TAB), readLines(src, warn = FALSE))))
  expect_true(grepl(mebr:::.YF_TS_TAB, mebr:::.YF_TEXT$intro, fixed = TRUE))
})

# ---- the payload from a real check --------------------------------------------------

test_that("the sheets reach the view as sent, and the time series sheet does not", {
  skip_on_cran()
  d <- yf_demo(); yf <- d$payload
  expect_false(is.null(yf))
  expect_true(all(c("Metadata", "People") %in% names(yf$sheets)))
  expect_false(any(grepl("series", names(yf$sheets), ignore.case = TRUE)))
  md <- yf$sheets$Metadata
  # The rows the workbook writes: the blank row is gone, the rest are as sent.
  expect_identical(md$n, 5L)
  expect_identical(md$data$Raw_data_identifier[1], "DemoPlot1_Temperature")
  expect_identical(md$data$Experimental_manipulation[2], "MAYBE")
  expect_identical(md$data$Licence[5], "MIT")
  # Every column is text, as a cell shows it.
  expect_true(all(vapply(md$data, is.character, logical(1))))
  expect_identical(md$data$Elevation[3], "-9999")
})

test_that("the per-row records are the review workbook's", {
  skip_on_cran()
  d <- yf_demo(); yf <- d$payload
  pr <- mebr:::.yf_per_row(d$state, d$id)
  wb <- pr[pr$sheet == "Metadata" & !is.na(pr$row), ]
  expect_equal(sum(yf$findings$sheet == "Metadata"), nrow(wb))
  # The same findings are on each row as in the workbook's _FLAGS_ cell, in its order. The
  # tab shows its own line for each finding, where the workbook keeps its own text, so
  # the heads "CODE [column]" are compared.
  aug <- mebr:::.augment_sheet_with_flags(
    d$state$norm_orig[[d$id]]$Metadata, "Metadata", pr)
  for (r in seq_len(yf$sheets$Metadata$n)) {
    f <- yf$findings[yf$findings$sheet == "Metadata" & yf$findings$row == r, ]
    heads <- sprintf("%s%s: ", f$code, ifelse(!is.na(f$column) & nzchar(f$column), sprintf(" [%s]", f$column), ""))
    at <- vapply(heads, function(h) regexpr(h, aug[["_FLAGS_"]][r], fixed = TRUE)[1], numeric(1))
    expect_true(all(at > 0), info = paste("row", r))
    expect_identical(order(at), seq_along(at), info = paste("row", r))
  }
  # And the tint is its _MAX_SEVERITY_.
  expect_identical(yf$sheets$Metadata$tint, aug[["_MAX_SEVERITY_"]])
})

test_that("Row is the row of the submitter's own Excel file", {
  skip_on_cran()
  md <- yf_demo()$payload$sheets$Metadata
  # The file has its blank row 4 between the data rows; the view skips it as the
  # loader does, and the numbers go on from Excel's.
  expect_identical(md$excel, c(2L, 3L, 5L, 6L, 7L))
  expect_identical(yf_demo()$payload$findings$excel_row[yf_demo()$payload$findings$code == "LICENCE_NOT_ACCEPTED"], 7L)
  expect_null(md$excel_why)
})

test_that("the adjustments of a real check mark their cells, and the repeated identifier marks its rows (real check)", {
  skip_on_cran()
  md <- yf_demo()$payload$sheets$Metadata
  f <- yf_demo()$payload$findings
  # Excel row 6 is the fourth row of the sheet: its logger type is rewritten (an adjustment names its cell).
  expect_identical(f$sev[f$code == "LOGGER_TYPE_CANONICALISED"], "ADJUSTED")
  expect_identical(f$row[f$code == "LOGGER_TYPE_CANONICALISED"], 4L)
  expect_identical(md$cells$sev[md$cells$row == 4L & md$cells$col == 20L], "ADJUSTED")
  # The shield type is written in the template\'s form on every row (an Adjusted finding with rows).
  adj <- f[f$code == "SENSOR_SHIELDING_TYPE_ADJUSTED", ]
  expect_identical(sort(adj$row), 1:5)
  expect_true(all(adj$sev == "ADJUSTED"))
  expect_true(all(adj$column == "Sensor_shielding_type"))
  # The rows that share Raw_data_identifier DemoPlot1_Temperature (1, 3, 4, 5) are marked Critical.
  dk <- f[f$code == "CROSSREF_DUPLICATE_KEY", ]
  expect_identical(sort(dk$row), c(1L, 3L, 4L, 5L))
  expect_true(all(dk$sev == "CRITICAL"))
  # So every row of this file is tinted Critical (row 2 has an identifier with no measurements).
  expect_identical(md$tint, rep("CRITICAL", 5L))
  expect_identical(md$n_flagged, 5L)
})

test_that("Row stays true when the column names are lower down and the template's note is under the data", {
  skip_on_cran()
  p <- yf_workbook(header_row = 4L, template_rows = TRUE)
  d <- yf_check(p)
  yf <- mebr:::.yf_payload(d$state, d$id)
  md <- yf$sheets$Metadata
  # Column names on row 4; the data rows 5 to 10 with the empty one on row 7;
  # the template's note on row 12 is left out by the loader and shows nowhere.
  expect_identical(md$n, 5L)
  expect_identical(md$excel, c(5L, 6L, 8L, 9L, 10L))
  # The whole of it is what the cells of that file say.
  raw <- suppressMessages(readxl::read_excel(p, sheet = "Metadata", col_names = FALSE,
                                             col_types = "text", .name_repair = "minimal",
                                             range = readxl::cell_limits(c(1, 1), c(NA, NA))))
  rdi <- which(unlist(raw[4, ]) == "Raw_data_identifier")
  expect_identical(raw[[rdi]][md$excel[2]], "DemoPlot2_Temperature")
  expect_identical(raw[[rdi]][md$excel[1]], "DemoPlot1_Temperature")
})

test_that("a sheet that cannot be matched to the Excel file says so instead of guessing", {
  skip_on_cran()
  d <- yf_demo()
  st <- d$state
  st$paths <- character(0)               # no workbook to read again
  yf <- mebr:::.yf_payload(st, d$id)
  expect_null(yf$sheets$Metadata$excel)
  expect_identical(yf$sheets$Metadata$excel_why, "untraced")
  expect_true(all(is.na(yf$findings$excel_row)))
  fr <- yf_frame(yf)$frame
  expect_identical(fr$Row, c(1L, 2L, 3L, 4L, 5L))   # counted under the column names, from 1
  dt <- mebr:::.yf_datatable(yf$sheets$Metadata, yf$findings[yf$findings$sheet == "Metadata", ],
                             mebr:::.yf_view(yf, "Metadata", NULL, "sheet"))
  cont <- paste(as.character(dt$x$container), collapse = "")
  expect_true(grepl("Data row", cont, fixed = TRUE))
  expect_false(grepl(">Row<", cont, fixed = TRUE))
  # A file changed since: a different cell, so the proof fails and no number is claimed.
  st2 <- d$state
  st2$norm_orig[[d$id]]$Metadata$Elevation[1] <- 99
  expect_null(mebr:::.yf_payload(st2, d$id)$sheets$Metadata$excel)
})

test_that("why a sheet has no Excel rows: the file is not an Excel file, or its rows could not be traced", {
  pr <- pr_row(2, "Elevation", "X", "MAJOR")
  why <- function(paths) yf_synthetic(pr, paths = paths)$sheets$Metadata$excel_why
  expect_identical(why("/data/submission.csv"), "not_excel")
  expect_identical(why(c("/data/a.parquet", "/data/b.ods")), "not_excel")
  # An Excel file that cannot be read again (or no file to say): not "not an Excel file".
  expect_identical(why("/nowhere/submission.xlsx"), "untraced")
  expect_identical(why("/nowhere/old.xls"), "untraced")
  expect_identical(why(character(0)), "untraced")
  expect_identical(why(c("/data/a.csv", "/data/b.xlsx")), "untraced")
})

# ---- the marks -------------------------------------------------------------------

test_that("a row is tinted by its worst Critical, Major or Minor finding, Adjusted alone tints nothing", {
  pr <- rbind(
    pr_row(1, "Elevation", "A_MINOR", "MINOR"),
    pr_row(1, "Elevation", "A_MAJOR", "MAJOR"),
    pr_row(1, "Licence", "A_CRIT", "CRITICAL"),
    pr_row(2, "Elevation", "A_MINOR", "MINOR"),
    pr_row(3, "Licence", "AN_ADJUSTMENT", "ADJUSTED"))
  yf <- yf_synthetic(pr)
  expect_identical(yf$sheets$Metadata$tint, c("CRITICAL", "MINOR", "", ""))
  # Same rule as the workbook's own column.
  aug <- mebr:::.augment_sheet_with_flags(data.frame(x = 1:4), "Metadata", pr)
  expect_identical(yf$sheets$Metadata$tint, aug[["_MAX_SEVERITY_"]])
  # The row with the adjustment alone still counts as a row with a finding.
  expect_identical(yf$sheets$Metadata$n_flagged, 3L)
  # The table gives each row the class of its tint (the whole sheet: every row).
  fr <- yf_frame(yf, scope = "sheet")$frame
  expect_identical(fr$.yf_tint, c("crit", "minor", "", ""))
})

test_that("the cell a finding names is outlined, Adjusted too, in the worst severity of the cell", {
  pr <- rbind(
    pr_row(1, "Elevation", "A_MINOR", "MINOR"),
    pr_row(1, "ELEVATION", "A_CRIT", "CRITICAL"),      # the same cell, another spelling
    pr_row(3, "Licence", "AN_ADJUSTMENT", "ADJUSTED"),
    pr_row(2, NA, "WHOLE_ROW", "MAJOR"),                # no column: no cell
    pr_row(4, "Not a column of this sheet", "ODD", "MINOR"))
  yf <- yf_synthetic(pr)
  ce <- yf$sheets$Metadata$cells
  ce <- ce[order(ce$row, ce$col), ]
  expect_identical(ce$row, c(1L, 3L))
  expect_identical(ce$col, c(2L, 3L))
  expect_identical(ce$sev, c("CRITICAL", "ADJUSTED"))
  # Every column shown (the sheet has three): Row is column 0, Finding column 1, so the
  # sheet's column j is column j + 1.
  fr <- yf_frame(yf, scope = "sheet")$frame
  expect_identical(fr$.yf_cells, c("{\"3\":\"crit\"}", "", "{\"4\":\"adjusted\"}", ""))
})

test_that("a finding of the whole row tints the row and outlines nothing", {
  yf <- yf_synthetic(pr_row(2, NA, "WHOLE_ROW", "MAJOR"))
  expect_identical(yf$sheets$Metadata$tint, c("", "MAJOR", "", ""))
  expect_equal(nrow(yf$sheets$Metadata$cells), 0L)
  expect_identical(yf$findings$column, NA_character_)
  # Its card still has a link: the finding has a row.
  l <- mebr:::.yf_card_link(yf, "METADATA", "WHOLE_ROW", NA, "Major")
  expect_false(is.null(l))
})

test_that("the rows of a card are those of its sheet, code, column and severity", {
  pr <- rbind(
    pr_row(1, "Elevation", "SCHEMA_RANGE_VIOLATION", "MAJOR"),
    pr_row(3, "Elevation", "SCHEMA_RANGE_VIOLATION", "MAJOR"),
    pr_row(2, "Elevation", "SCHEMA_RANGE_VIOLATION", "MINOR"),
    pr_row(2, "Licence", "SCHEMA_RANGE_VIOLATION", "MAJOR"))
  yf <- yf_synthetic(pr)
  rows <- function(...) sort(unique(mebr:::.yf_card_findings(yf, ...)$row))
  expect_identical(rows("METADATA", "SCHEMA_RANGE_VIOLATION", "ELEVATION", "Major"), c(1L, 3L))
  expect_identical(rows("METADATA", "SCHEMA_RANGE_VIOLATION", "ELEVATION", "Minor"), 2L)
  expect_identical(rows("METADATA", "SCHEMA_RANGE_VIOLATION", "LICENCE", "Major"), 2L)
  # A card with no column stands for the finding as a whole.
  expect_identical(rows("METADATA", "SCHEMA_RANGE_VIOLATION", "", "Major"), c(1L, 2L, 3L))
  expect_identical(rows("PEOPLE", "SCHEMA_RANGE_VIOLATION", "ELEVATION", "Major"), integer(0))
})

# ---- what the findings of some sheets are not shown ------------------------------------

test_that("findings on the vegetation and species sheets are not shown, the sheets are", {
  expect_identical(mebr:::.YF_HIDDEN_FINDING_SHEETS,
                   c("VEGETATION_METADATA", "VEGETATION_DATA", "SPECIES_DETAILS"))
  veg <- data.frame(Survey_id = c("S1", "S2"), Presence = c("maybe", "YES"), stringsAsFactors = FALSE)
  sp <- data.frame(Species = c("a", "b"), Trait = c("1", "2"), stringsAsFactors = FALSE)
  pr <- rbind(
    pr_row(1, "Elevation", "SCHEMA_RANGE_VIOLATION", "MAJOR"),
    pr_row(1, "Presence", "SCHEMA_LEVELS_VIOLATION", "MAJOR", sheet = "Vegetation data"),
    pr_row(2, "Presence", "SCHEMA_LEVELS_VIOLATION", "CRITICAL", sheet = "Vegetation data"),
    pr_row(1, "Presence", "SCHEMA_LEVELS_VIOLATION", "MINOR", sheet = "Vegetation metadata"),
    pr_row(2, "Trait", "SCHEMA_LEVELS_VIOLATION", "MINOR", sheet = "Species details"))
  yf <- yf_synthetic(pr, extra = list("Vegetation data" = veg, "Vegetation metadata" = veg,
                                      "Species details" = sp))
  # The sheets are there, as sent, like any other sheet.
  expect_identical(names(yf$sheets), c("Metadata", "Vegetation data", "Vegetation metadata", "Species details"))
  expect_identical(yf$sheets[["Vegetation data"]]$data$Presence, c("maybe", "YES"))
  # No tint, no outline, nothing counted, no finding in the list.
  for (nm in c("Vegetation data", "Vegetation metadata", "Species details")) {
    s <- yf$sheets[[nm]]
    expect_identical(s$tint, rep("", s$n), info = nm)
    expect_equal(nrow(s$cells), 0L, info = nm)
    expect_identical(s$n_flagged, 0L, info = nm)
    v <- yf_frame(yf, nm)
    expect_identical(v$view$rows, integer(0), info = nm)         # no row with a finding
    expect_identical(v$view$cols, 1L, info = nm)                  # the identifying column only
    # A hidden sheet's picker label is its name alone.
    expect_identical(mebr:::.yf_sheet_choice(nm, s$n_flagged,
                       hidden = s$canon %in% mebr:::.YF_HIDDEN_FINDING_SHEETS), nm)
  }
  expect_identical(unique(yf$findings$sheet), "Metadata")
  # The sheet that is shown keeps its finding.
  expect_identical(yf$sheets$Metadata$tint[1], "MAJOR")
  # And the canonical name decides, whatever the sheet is called in the file.
  expect_true(all(mebr:::.canonical_sheet_name(c("Vegetation data", "Vegetation metadata",
                                               "Species details")) %in% mebr:::.YF_HIDDEN_FINDING_SHEETS))
})

# ---- a schema finding names its row by a key, which must name one row ---------------------------

veg <- function() data.frame(
  Survey_id = c("S1", "S1", "S1", "S2", "S2"),
  Species = c("a", "b", "c", "d", "e"),
  Presence = c("YES", "maybe", "14", "14", "NO"), stringsAsFactors = FALSE)
# What .schema_to_per_row gives for it: the first row of each record's
# survey_id. The data looks like a vegetation sheet, but the sheet is called
# Other data, because the findings of the three vegetation and species sheets
# are not shown; the key rule applies to any sheet.
veg_records <- function() rbind(
  pr_row(1, "Presence", "SCHEMA_LEVELS_VIOLATION", "MAJOR", "Values should be YES or NO: 'maybe'", sheet = "Other data"),
  pr_row(1, "Presence", "SCHEMA_LEVELS_VIOLATION", "MAJOR", "Values should be YES or NO: '14'", sheet = "Other data"),
  pr_row(4, "Presence", "SCHEMA_LEVELS_VIOLATION", "MAJOR", "Values should be YES or NO: '14'", sheet = "Other data"))

test_that("where the key repeats, a schema finding goes on the rows that hold its value", {
  yf <- yf_synthetic(veg_records(), veg(), "Other data", key_col = "Survey_id")
  f <- yf$findings
  # 'maybe' is on row 2 (not row 1, the first of its survey_id), '14' on rows 3 and 4.
  expect_identical(sort(unique(f$row[grepl("maybe", f$text)])), 2L)
  expect_identical(sort(unique(f$row[grepl("'14'", f$text)])), c(3L, 4L))
  expect_false(1L %in% f$row)
  expect_identical(yf$sheets[["Other data"]]$tint, c("", "MAJOR", "MAJOR", "MAJOR", ""))
  # The outline is on the cell, in the column of the finding.
  expect_identical(sort(yf$sheets[["Other data"]]$cells$row), 2:4)
  # The same records, where the key is unique, stay on the rows they name.
  df <- veg(); df$Survey_id <- paste0("S", 1:5)
  pr <- pr_row(2, "Presence", "SCHEMA_LEVELS_VIOLATION", "MAJOR", "Values should be YES or NO: 'maybe'",
               sheet = "Other data")
  yf2 <- yf_synthetic(pr, df, "Other data", key_col = "Survey_id")
  expect_identical(yf2$findings$row, 2L)
  # A finding with no value to look for, on a key that repeats, is left out, not guessed.
  pr3 <- pr_row(1, "Presence", "SCHEMA_LEVELS_VIOLATION", "MAJOR", "Something is wrong", sheet = "Other data")
  yf3 <- yf_synthetic(pr3, veg(), "Other data", key_col = "Survey_id")
  expect_equal(nrow(yf3$findings), 0L)
  # And one that is not a schema finding keeps its row, whatever the key.
  pr4 <- pr_row(1, "Presence", "SOMETHING_ELSE", "MAJOR", "A row finding", sheet = "Other data")
  expect_identical(yf_synthetic(pr4, veg(), "Other data", key_col = "Survey_id")$findings$row, 1L)
})

test_that("a sheet with no schema result keeps its records where they are", {
  yf <- yf_synthetic(veg_records(), veg(), "Other data")
  expect_identical(sort(unique(yf$findings$row)), c(1L, 4L))
})

# ---- the findings view and the view of a card's finding ---------------------------------------

test_that("the table opens on the rows with a finding, with the columns that have one and the ones that identify a row", {
  yf <- yf_synthetic(vrec(), vdf())
  v <- yf_frame(yf)
  # Rows 1 to 3 have a finding; row 4 has none.
  expect_identical(v$view$rows, 1:3)
  # Site (the first column), Raw_data_identifier (in another case), Elevation and Licence,
  # in the file's order; Notes and Extra have no finding and are left out.
  expect_identical(v$view$cols, c(1L, 3L, 4L, 5L))
  expect_identical(names(v$frame),
                   c("Row", "Finding", "Site", "raw_DATA_identifier", "Elevation", "Licence",
                     ".yf_tint", ".yf_cells"))
  expect_false(v$view$narrow)
  # Without Excel rows Row counts the rows of the sheet.
  expect_identical(v$frame$Row, 1:3)
})

test_that("the identifying columns are the first one and Raw_data_identifier, whatever its case", {
  expect_identical(mebr:::.yf_ident_cols(c("meta_id", "A", "Raw_data_identifier")), c(1L, 3L))
  expect_identical(mebr:::.yf_ident_cols(c("meta_id", "RAW_DATA_IDENTIFIER", "A")), c(1L, 2L))
  expect_identical(mebr:::.yf_ident_cols(c("Site", "raw_data_identifier ")), c(1L, 2L))
  expect_identical(mebr:::.yf_ident_cols(c("Survey_id", "Species")), 1L)
  expect_identical(mebr:::.yf_ident_cols(c("Raw_data_identifier", "A")), 1L)
})

test_that("a sheet with no finding opens on no rows, and the whole sheet gives all of it", {
  yf <- yf_synthetic(vrec(), vdf(), extra = list(People = data.frame(Name = c("a", "b"), stringsAsFactors = FALSE)))
  v <- mebr:::.yf_view(yf, "People")
  expect_identical(v$rows, integer(0))
  expect_identical(v$cols, 1L)
  expect_identical(mebr:::.yf_view(yf, "People", scope = "sheet")$rows, 1:2)
})

test_that("the scopes: all findings, the whole sheet (every row and column, the marks on), and no card without a card", {
  yf <- yf_synthetic(vrec(), vdf())
  # All findings is the view the tab opens on.
  expect_identical(yf_frame(yf, scope = "all")$view$rows, 1:3)
  expect_identical(yf_frame(yf, scope = "all")$view$cols, c(1L, 3L, 4L, 5L))
  expect_identical(yf_frame(yf, scope = "all")$view$scope, "all")
  # The whole sheet: every row and every column.
  all <- yf_frame(yf, scope = "sheet")
  expect_identical(all$view$rows, 1:4)
  expect_identical(all$view$cols, c(1L, 3L, 2L, 4L, 5L, 6L))     # the identifying columns lead, the rest in the file's order
  expect_identical(all$view$scope, "sheet")
  # The marks are on: each row's worst, and a row with no finding is empty and untinted.
  expect_identical(all$finding, c("Major", "Critical +2 more", "Adjusted", ""))
  expect_identical(all$frame$.yf_tint, c("major", "crit", "", ""))
  # "This finding" without a card on the sheet is the findings view.
  expect_identical(yf_frame(yf, scope = "this")$view$scope, "all")
  expect_identical(yf_frame(yf, scope = "this")$view$rows, 1:3)
})

test_that("the identifying columns lead the table in every scope, so they can stay fixed on the left", {
  # Raw_data_identifier is the fourth column here, not next to the first one.
  df <- data.frame(Site = c("S1", "S2"), A = c("a1", "a2"), B = c("b1", "b2"),
                   Raw_data_identifier = c("r1", "r2"), Licence = c("CC-BY", "MIT"), stringsAsFactors = FALSE)
  yf <- yf_synthetic(pr_row(2, "Licence", "LIC", "CRITICAL"), df)
  for (sc in c("all", "sheet")) {
    v <- yf_frame(yf, scope = sc)$view
    expect_identical(v$cols[1:2], c(1L, 4L), info = sc)
    expect_identical(v$fixed, 2L, info = sc)
  }
  expect_identical(yf_frame(yf, scope = "sheet")$view$cols, c(1L, 4L, 2L, 3L, 5L))
  expect_identical(yf_frame(yf, scope = "all")$view$cols, c(1L, 4L, 5L))
  ctx <- mebr:::.yf_make_ctx(yf, mebr:::.yf_key("METADATA", "LIC", "LICENCE", "Critical"))
  expect_identical(yf_frame(yf, ctx = ctx, scope = "this")$view$cols, c(1L, 4L, 5L))
  # The table keeps Row, Finding and those columns on the left (FixedColumns), in every scope.
  for (sc in c("all", "sheet", "this")) {
    v <- mebr:::.yf_view(yf, "Metadata", ctx, sc)
    dt <- mebr:::.yf_datatable(yf$sheets$Metadata, yf$findings, v, ctx)
    expect_true("FixedColumns" %in% names(dt$x$extensions) || "FixedColumns" %in% unlist(dt$x$extensions), info = sc)
    expect_identical(as.integer(dt$x$options$fixedColumns$leftColumns), 4L, info = sc)
    expect_true(isTRUE(dt$x$options$scrollX), info = sc)
  }
  # And a sheet with the identifier next to the first column keeps two plus Row and Finding.
  yf1 <- yf_synthetic(vrec(), vdf())
  expect_identical(as.integer(mebr:::.yf_datatable(yf1$sheets$Metadata, yf1$findings,
                     mebr:::.yf_view(yf1, "Metadata"))$x$options$fixedColumns$leftColumns), 4L)
  # A sheet without Raw_data_identifier keeps Row, Finding and the first column.
  y2 <- yf_synthetic(pr_row(1, "Licence", "LIC", "MAJOR"), data.frame(K = "1", Licence = "MIT", stringsAsFactors = FALSE))
  expect_identical(as.integer(mebr:::.yf_datatable(y2$sheets$Metadata, y2$findings,
                     mebr:::.yf_view(y2, "Metadata"))$x$options$fixedColumns$leftColumns), 3L)
})

test_that("the Finding column gives the worst severity of the row and '+N more' for the others", {
  yf <- yf_synthetic(vrec(), vdf())
  v <- yf_frame(yf)
  # Row 1: one Major. Row 2: a Critical, a Major and a Minor. Row 3: an Adjusted alone.
  expect_identical(v$finding, c("Major", "Critical +2 more", "Adjusted"))
  expect_match(html(v$frame$Finding[2]), "class=\"yf-pill crit\"", fixed = TRUE)
  expect_match(html(v$frame$Finding[3]), "class=\"yf-pill adjusted\"", fixed = TRUE)
  # The row's tint, as the workbook's rule has it: Adjusted alone tints nothing.
  expect_identical(v$frame$.yf_tint, c("major", "crit", ""))
  # A thousand findings keep the separator.
  expect_identical(plain(mebr:::.yf_row_marks(
    data.frame(row = rep(1L, 1001L), sev = rep("MAJOR", 1001L), stringsAsFactors = FALSE),
    1L, "MAJOR")$html), "Major +1,000 more")
})

test_that("a flagged cell that is empty is outlined, and shows '(empty)' in the table's createdRow", {
  yf <- yf_synthetic(vrec(), vdf())
  v <- yf_frame(yf)
  # Row 2's Elevation is empty (NA) and flagged: its cell is outlined in the finding's severity.
  expect_true(is.na(yf$sheets$Metadata$data$Elevation[2]))
  expect_match(v$frame$.yf_cells[2], "\"4\":\"major\"", fixed = TRUE)
  dt <- mebr:::.yf_datatable(yf$sheets$Metadata, yf$findings, v$view)
  js <- paste(as.character(dt$x$options$createdRow), collapse = "")
  expect_match(js, "(empty)", fixed = TRUE)
  expect_match(js, "yf-empty", fixed = TRUE)
  expect_match(js, "td.textContent.trim()", fixed = TRUE)
})

test_that("a card's link narrows the view to that finding: its rows, the identifying columns and its own column", {
  yf <- yf_synthetic(vrec(), vdf())
  ctx <- mebr:::.yf_make_ctx(yf, vkey("RANGE"))
  expect_identical(ctx$rows, 1:2)
  expect_identical(ctx$cols, 4L)            # Elevation
  expect_identical(ctx$sev, "MAJOR")
  v <- yf_frame(yf, ctx = ctx, scope = "this")
  expect_true(v$view$narrow)
  expect_identical(v$view$scope, "this")
  expect_identical(v$view$rows, 1:2)
  expect_identical(v$view$cols, c(1L, 3L, 4L))
  expect_identical(names(v$frame), c("Row", "Finding", "Site", "raw_DATA_identifier", "Elevation",
                                     ".yf_tint", ".yf_cells"))
  # The finding's own column is the last visible one: the outline of its cell is column 4
  # (Row 0, Finding 1, Site 2, raw_DATA_identifier 3, Elevation 4).
  expect_match(v$frame$.yf_cells[2], "\"4\":\"major\"", fixed = TRUE)
  # Another sheet's view is not narrowed by it.
  yf2 <- yf_synthetic(vrec(), vdf(), extra = list(Other = vdf()))
  expect_false(yf_frame(yf2, "Other", ctx = ctx, scope = "this")$view$narrow)
  # The other two steps keep the card: all findings, and the whole sheet.
  expect_identical(yf_frame(yf, ctx = ctx, scope = "all")$view$rows, 1:3)
  expect_identical(yf_frame(yf, ctx = ctx, scope = "all")$view$cols, c(1L, 3L, 4L, 5L))
  expect_identical(yf_frame(yf, ctx = ctx, scope = "sheet")$view$rows, 1:4)
  expect_identical(yf_frame(yf, ctx = ctx, scope = "sheet")$view$cols, c(1L, 3L, 2L, 4L, 5L, 6L))
})

test_that("a finding with no column of its own shows its rows with every column", {
  pr <- rbind(vrec(), pr_row(4, NA, "GEO_SPATIAL_OUTLIER", "MINOR", "far away"),
              pr_row(3, NA, "GEO_SPATIAL_OUTLIER", "MINOR", "far away"))
  yf <- yf_synthetic(pr, vdf())
  ctx <- mebr:::.yf_make_ctx(yf, mebr:::.yf_key("METADATA", "GEO_SPATIAL_OUTLIER", "", "Minor"))
  expect_identical(ctx$rows, 3:4)
  expect_identical(ctx$cols, integer(0))
  v <- yf_frame(yf, ctx = ctx, scope = "this")
  expect_identical(v$view$cols, c(1L, 3L, 2L, 4L, 5L, 6L))   # every column, the identifying ones first
  expect_identical(v$view$rows, 3:4)
  # A card whose column is the pair of coordinates (no such column in the sheet) is the same.
  ctx2 <- mebr:::.yf_make_ctx(yf, mebr:::.yf_key("METADATA", "GEO_SPATIAL_OUTLIER", "Latitude/Longitude", "Minor"))
  expect_identical(yf_frame(yf, ctx = ctx2, scope = "this")$view$cols, c(1L, 3L, 2L, 4L, 5L, 6L))
})

test_that("in a card's view the Finding column and the tint follow the finding you came from", {
  yf <- yf_synthetic(vrec(), vdf())
  # The Major on Elevation: row 2 has a Critical too, but the row says Major, and is tinted Major.
  rng <- yf_frame(yf, ctx = mebr:::.yf_make_ctx(yf, vkey("RANGE")), scope = "this")
  expect_identical(rng$finding, c("Major", "Major +2 more"))
  expect_identical(rng$frame$.yf_tint, c("major", "major"))
  # In the findings view the same row is Critical, and tinted Critical.
  expect_identical(yf_frame(yf)$finding[2], "Critical +2 more")
  expect_identical(yf_frame(yf)$frame$.yf_tint[2], "crit")
  # The Minor finding of row 2: the pill says Minor, the other two findings are '+2 more', the tint is Minor.
  lev <- yf_frame(yf, ctx = mebr:::.yf_make_ctx(yf, vkey("LEVELS")), scope = "this")
  expect_identical(lev$finding, "Minor +2 more")
  expect_identical(lev$frame$.yf_tint, "minor")
  # The Critical: the row's other two findings.
  lic <- yf_frame(yf, ctx = mebr:::.yf_make_ctx(yf, vkey("LIC")), scope = "this")
  expect_identical(lic$finding, "Critical +2 more")
  expect_identical(lic$frame$.yf_tint, "crit")
  # An Adjusted finding tints nothing, but says Adjusted.
  adj <- yf_frame(yf, ctx = mebr:::.yf_make_ctx(yf, vkey("ADJ")), scope = "this")
  expect_identical(adj$finding, "Adjusted")
  expect_identical(adj$frame$.yf_tint, "")
  # On the other two steps each row gives its own worst, whatever card the view came from.
  lcx <- mebr:::.yf_make_ctx(yf, vkey("LEVELS"))
  all3 <- yf_frame(yf, ctx = lcx, scope = "all")
  expect_identical(all3$finding, c("Major", "Critical +2 more", "Adjusted"))
  expect_identical(all3$frame$.yf_tint, c("major", "crit", ""))
  whole <- yf_frame(yf, ctx = lcx, scope = "sheet")
  expect_identical(whole$finding, c("Major", "Critical +2 more", "Adjusted", ""))
  expect_identical(whole$frame$.yf_tint, c("major", "crit", "", ""))
})

test_that("the first row of a finding is selected on opening its view, on the page that holds it", {
  yf <- yf_synthetic(vrec(), vdf())
  ctx <- mebr:::.yf_make_ctx(yf, vkey("LIC"))                      # row 2 only
  f <- yf$findings
  v <- mebr:::.yf_view(yf, "Metadata", ctx, "this")
  dt <- mebr:::.yf_datatable(yf$sheets$Metadata, f, v, ctx, selected = match(ctx$rows[1], v$rows))
  expect_identical(as.integer(dt$x$selection$selected), 1L)
  expect_identical(dt$x$selection$mode, "single")
  # With every row shown the first row of the finding is the second row of the table.
  vw <- mebr:::.yf_view(yf, "Metadata", ctx, "sheet")
  dtw <- mebr:::.yf_datatable(yf$sheets$Metadata, f, vw, ctx, selected = match(ctx$rows[1], vw$rows))
  expect_identical(as.integer(dtw$x$selection$selected), 2L)
  # Nothing is selected unless a row is given.
  dt0 <- mebr:::.yf_datatable(yf$sheets$Metadata, f, mebr:::.yf_view(yf, "Metadata"))
  expect_length(dt0$x$selection$selected, 0L)
  # A sheet of 80 rows, the finding on row 60: the page that holds it is the third.
  big <- data.frame(Site = as.character(1:80), Licence = rep("CC-BY", 80), stringsAsFactors = FALSE)
  ybig <- yf_synthetic(pr_row(60, "Licence", "LIC", "CRITICAL"), big)
  cb <- mebr:::.yf_make_ctx(ybig, mebr:::.yf_key("METADATA", "LIC", "LICENCE", "Critical"))
  vb <- mebr:::.yf_view(ybig, "Metadata", cb, "sheet")
  dtb <- mebr:::.yf_datatable(ybig$sheets$Metadata, ybig$findings, vb, cb,
                              selected = match(cb$rows[1], vb$rows))
  expect_identical(as.integer(dtb$x$selection$selected), 60L)
  expect_identical(as.integer(dtb$x$options$displayStart), 50L)
})

# ---- the table: no stripes, the column names stay in view, the keyboard, the selected row ----------

test_that("the table has no stripes, and keeps its column names in view above a scrolling body", {
  yf <- yf_synthetic(vrec(), vdf())
  dt <- mebr:::.yf_datatable(yf$sheets$Metadata, yf$findings, mebr:::.yf_view(yf, "Metadata"))
  cls <- paste(as.character(dt$x$container), collapse = "")
  expect_false(grepl("stripe|display|hover", cls))
  # DataTables' own scrolling body (scrollY) keeps the head fixed and scrolls sideways with it.
  expect_true(isTRUE(dt$x$options$scrollX))
  expect_true(nzchar(dt$x$options$scrollY))
  # The Finding column and the hidden ones are not escaped (markup and JSON); the others are.
  k <- ncol(mebr:::.yf_table_frame(yf$sheets$Metadata, yf$findings, mebr:::.yf_view(yf, "Metadata")))
  esc <- as.integer(strsplit(gsub("\"", "", attr(dt$x$options, "escapeIdx"), fixed = TRUE), ",", fixed = TRUE)[[1]])
  expect_identical(esc, c(1L, seq.int(3L, k - 2L)))    # Row and the sheet's columns; not Finding, not the hidden two
  # CSS: no row stripe or hover wash is asked of Bootstrap or DataTables.
  css <- yf_css_flat()
  table_rules <- paste(regmatches(css, gregexpr("#yf_table[^{]*\\{[^}]*\\}", css))[[1]], collapse = " ")
  expect_false(grepl("table-striped|:hover|\\.odd|\\.even|nth-of-type", table_rules))
})

test_that("the selected row keeps its tint and its dark text, with a border in the primary blue", {
  css <- yf_css_flat()
  # DataTables' own selected style makes the text white; the tab's rule overrides it.
  sel <- regmatches(css, regexpr("tr\\.selected>td\\{[^}]*\\}", css))
  expect_match(sel, "color:var(--bs-body-color)!important", fixed = TRUE)
  expect_match(sel, "var(--yf-sel)", fixed = TRUE)
  expect_match(css, "--yf-sel:var(--bs-primary)", fixed = TRUE)
  # In the dark theme the primary blue is as dark as the page, so the border is the lighter blue.
  expect_match(css, "[data-bs-theme=dark] #yf_table{--yf-sel:var(--bs-primary-text-emphasis)", fixed = TRUE)
  # No background of its own: the row's tint stays.
  expect_false(grepl("tr\\.selected>td[^{]*\\{[^}]*background", css))
  # A 2px border all round (top and bottom on every cell, the sides on the first and last).
  expect_match(css, "inset 0 2px 0 0 var(--yf-sel),inset 0 -2px 0 0 var(--yf-sel)", fixed = TRUE)
  expect_match(css, "td:first-child{box-shadow:inset 2px 0 0 0 var(--yf-sel)", fixed = TRUE)
  expect_match(css, "td:last-child{box-shadow:inset -2px 0 0 0 var(--yf-sel)", fixed = TRUE)
  # The severity bar stays on the selected row, inside the border.
  expect_match(css, "inset 6px 0 0 0 var(--yf-bar,transparent)", fixed = TRUE)
  # The tint and the bar are the severity variables, so both themes follow.
  expect_match(css, "--yf-tint:var(--sev-crit-bg);--yf-bar:var(--sev-crit-fg)", fixed = TRUE)
  expect_match(css, "--yf-tint:var(--sev-minor-bg);--yf-bar:var(--sev-minor-fg)", fixed = TRUE)
  # The keyboard focus is a ring apart from the border.
  expect_match(css, "tr:focus-visible>td{background-image:repeating-linear-gradient(90deg,var(--bs-body-color) 0 6px", fixed = TRUE)
  # On every cell, the ones kept on the left included (a ring on the row would sit under them).
  expect_false(grepl("tr:focus-visible\\{outline", css))
})

test_that("the rows take focus and the keys select: Enter, Space, the arrow keys", {
  js <- mebr:::.yf_js()
  expect_match(js, "addEventListener('keydown'", fixed = TRUE)
  for (key in c("'Enter'", "' '", "'ArrowDown'", "'ArrowUp'"))
    expect_true(grepl(key, js, fixed = TRUE), info = key)
  expect_match(js, "setAttribute('tabindex'", fixed = TRUE)
  expect_match(js, "mousedown", fixed = TRUE)           # the DT package selects a row on mousedown
  expect_match(js, "preventDefault", fixed = TRUE)      # Space and the arrows do not scroll the page
  # The table gives its rows a tabindex after every draw: one row takes the Tab key.
  yf <- yf_synthetic(vrec(), vdf())
  dt <- mebr:::.yf_datatable(yf$sheets$Metadata, yf$findings, mebr:::.yf_view(yf, "Metadata"))
  draw <- paste(as.character(dt$x$options$drawCallback), collapse = "")
  expect_match(draw, "tabindex", fixed = TRUE)
  expect_match(draw, "selected", fixed = TRUE)
})

test_that("the page does not move when the view changes: the table and the panel are held at their height while they are drawn again", {
  js <- mebr:::.yf_js()
  # The control and the sheet picker hold the page; the hold is released once the server is idle.
  expect_match(js, "window.__yfHold=function", fixed = TRUE)
  expect_match(js, "b.style.minHeight=b.offsetHeight", fixed = TRUE)
  expect_match(js, "shiny:idle", fixed = TRUE)
  expect_match(js, "name!=='yf_scope_pick'", fixed = TRUE)
  expect_match(js, "'change','#yf_sheet'", fixed = TRUE)
  # The page scrolls inside the app's main area, so that is the scroller that is restored.
  expect_match(js, "window.__yfScroller=function", fixed = TRUE)
  expect_match(js, "sc.scrollTop=y", fixed = TRUE)
  # What is held is the one box around the table and the panel.
  yf <- yf_synthetic(vrec(), vdf())
  got <- yf_run(yf)
  expect_match(got$panel, "<div id=\"yf_body\">", fixed = TRUE)
  expect_true(regexpr("id=\"yf_body\"", got$panel, fixed = TRUE) < regexpr("id=\"yf_table\"", got$panel, fixed = TRUE))
  expect_true(regexpr("id=\"yf_table\"", got$panel, fixed = TRUE) < regexpr("id=\"yf_detail\"", got$panel, fixed = TRUE))
})

test_that("a card's link lands with the tab names at the top, once the tab is shown and the table drawn, and respects reduced motion", {
  js <- mebr:::.yf_js()
  expect_match(js, "window.__yfLand=function(n)", fixed = TRUE)
  # It waits for the Your file tab to be the active one and for the table of this click to be drawn ...
  expect_match(js, "a[data-value=\"Your file\"].active", fixed = TRUE)
  expect_match(js, "window.__yfDrawn===n", fixed = TRUE)
  # ... then puts #details_tabs (the tab names) at the top of the screen.
  expect_match(js, "document.getElementById('details_tabs')", fixed = TRUE)
  expect_match(js, "nav.scrollIntoView({block:'start',behavior:window.__yfReduced()?'auto':'smooth'})", fixed = TRUE)
  expect_match(js, "prefers-reduced-motion: reduce", fixed = TRUE)
  # The click does not scroll to the banner (details_anchor) before the tab is
  # switched.
  expect_false(grepl("details_anchor", js, fixed = TRUE))
  # The table says which click it answers, and moves the selected row and the column into view after each draw.
  yf <- yf_synthetic(vrec(), vdf())
  ctx <- mebr:::.yf_make_ctx(yf, vkey("RANGE")); ctx$n <- 7L
  dt <- mebr:::.yf_datatable(yf$sheets$Metadata, yf$findings, mebr:::.yf_view(yf, "Metadata", ctx, "sheet"), ctx,
                             selected = 1L, jump = ctx$n)
  cb <- as.character(dt$x$callback)
  # (DT puts the callback inside function(table){ ... } itself.)
  expect_match(cb, "window.__yfAfter(table,7,", fixed = TRUE)
  expect_false(grepl("^function", sub("^function\\(table\\) \\{\n?", "", cb)))
  expect_match(js, "window.__yfAfter=function(api,n,focusCol,fixed)", fixed = TRUE)
  expect_match(js, "sb.scrollLeft=", fixed = TRUE)
  expect_match(js, "sb.scrollTop+=", fixed = TRUE)
})

test_that("in the whole sheet the table moves sideways to the column of the card's finding, past the columns kept on the left", {
  df <- data.frame(Site = c("S1", "S2"), A = c("a", "b"), B = c("c", "d"), Raw_data_identifier = c("r1", "r2"),
                   Licence = c("CC-BY", "MIT"), stringsAsFactors = FALSE)
  yf <- yf_synthetic(pr_row(2, "Licence", "LIC", "CRITICAL"), df)
  ctx <- mebr:::.yf_make_ctx(yf, mebr:::.yf_key("METADATA", "LIC", "LICENCE", "Critical"))
  focus <- function(scope, ctx) {
    dt <- mebr:::.yf_datatable(yf$sheets$Metadata, yf$findings, mebr:::.yf_view(yf, "Metadata", ctx, scope), ctx)
    as.integer(strsplit(sub("^.*__yfAfter\\(table,[0-9]+,(-?[0-9]+),.*$", "\\1", as.character(dt$x$callback)), ",")[[1]])
  }
  # Row 0, Finding 1, then Site, Raw_data_identifier (kept), A, B, Licence: Licence is visible column 6, counted from 0.
  expect_identical(focus("sheet", ctx), 6L)
  # Only in the whole sheet; the other steps already show the column beside the kept ones.
  expect_identical(focus("this", ctx), -1L)
  expect_identical(focus("all", ctx), -1L)
  expect_identical(focus("sheet", NULL), -1L)
  # A finding of the whole row has no column to go to, and one on a kept column needs no move.
  ctx0 <- ctx; ctx0$cols <- integer(0)
  expect_identical(focus("sheet", ctx0), -1L)
  ctx1 <- ctx; ctx1$cols <- 4L
  expect_identical(focus("sheet", ctx1), -1L)
})

# ---- the links under the cards ----------------------------------------------------

# What a card's link looks like (the glossary's own advice also says "in your file").
link_re <- "yf-link|Show (this|these [0-9,]+) rows? in your file"

test_that("a link carries its finding and says how many rows, with a thousands separator", {
  pr <- rbind(pr_row(1, "Elevation", "SCHEMA_RANGE_VIOLATION", "MAJOR"),
              pr_row(3, "Elevation", "SCHEMA_RANGE_VIOLATION", "MAJOR"),
              pr_row(2, "Licence", "ONE_ROW", "MINOR"))
  yf <- yf_synthetic(pr)
  two <- html(mebr:::.yf_card_link(yf, "METADATA", "SCHEMA_RANGE_VIOLATION", "ELEVATION", "Major"))
  expect_match(two, "Show these 2 rows in your file", fixed = TRUE)
  expect_match(two, "class=\"yf-link\"", fixed = TRUE)
  one <- html(mebr:::.yf_card_link(yf, "METADATA", "ONE_ROW", "LICENCE", "Minor"))
  expect_match(one, "Show this row in your file", fixed = TRUE)
  k <- mebr:::.yf_unkey(sub("^.*data-yf=\"([^\"]+)\".*$", "\\1", two))
  expect_identical(k$code, "SCHEMA_RANGE_VIOLATION")
  expect_identical(k$sheet, "METADATA")
  expect_identical(mebr:::.yf_link_text(1234L), "Show these 1,234 rows in your file")
  expect_identical(mebr:::.yf_sheet_choice("Metadata", 3L), "Metadata · 3 rows with a finding")
  expect_identical(mebr:::.yf_sheet_choice("Metadata", 1L), "Metadata · 1 row with a finding")
  expect_identical(mebr:::.yf_sheet_choice("Metadata", 1500L), "Metadata · 1,500 rows with a finding")
})

test_that("a finding with no row, or on the time series, has no link", {
  pr <- rbind(pr_row(1, "Elevation", "SCHEMA_RANGE_VIOLATION", "MAJOR"),
              pr_row(NA, "Elevation", "SCHEMA_EMPTY_COLUMN", "MINOR"),        # a column, no row
              pr_row(NA, NA, "CROSSREF_DUPLICATE_KEY", "CRITICAL"),           # the whole sheet
              pr_row(5, "Year", "TS_YEAR_UNUSUAL", "MAJOR", sheet = "Raw time series data"))
  yf <- yf_synthetic(pr)
  expect_null(mebr:::.yf_card_link(yf, "METADATA", "SCHEMA_EMPTY_COLUMN", "ELEVATION", "Minor"))
  expect_null(mebr:::.yf_card_link(yf, "METADATA", "CROSSREF_DUPLICATE_KEY", "", "Critical"))
  expect_null(mebr:::.yf_card_link(yf, "TIMESERIES", "TS_YEAR_UNUSUAL", "YEAR", "Major"))
  expect_null(mebr:::.yf_card_link(yf, "METADATA", "NOT_A_FINDING", "ELEVATION", "Major"))
  expect_false(is.null(mebr:::.yf_card_link(yf, "METADATA", "SCHEMA_RANGE_VIOLATION", "ELEVATION", "Major")))
  expect_null(mebr:::.yf_card_link(NULL, "METADATA", "SCHEMA_RANGE_VIOLATION", "ELEVATION", "Major"))
  expect_null(mebr:::.yf_make_ctx(yf, mebr:::.yf_key("METADATA", "NOT_A_FINDING", "ELEVATION", "Major")))
})

test_that("the cards of the Findings tab carry the link only when the finding has rows", {
  skip_on_cran()
  d <- yf_demo()
  fl <- d$flags[d$flags$kind != "", ]
  fl$severity <- as.character(fl$severity)
  withr::local_options(mebr.app_your_file = TRUE)
  h <- html(mebr:::.render_flags_accordion(fl, your_file = d$payload))
  links <- regmatches(h, gregexpr("Show (this|these [0-9,]+) rows? in your file", h))[[1]]
  # Rows: SENSOR_LENGTH_UNEXPECTED (5), the licence (1), the elevation (twice: the
  # range and the country), the accuracy, the levels violation, the identifier.
  expect_gte(length(links), 6L)
  expect_true("Show these 4 rows in your file" %in% links)
  # Without the payload the same cards have none, and look as they did.
  h0 <- html(mebr:::.render_flags_accordion(fl))
  expect_false(grepl(link_re, h0))
  # A card with no row has no link: the empty columns, the duplicate key, the time series.
  card <- function(code) {
    r <- fl[fl$flag_code == code, ][1, ]
    html(mebr:::.flag_row(r$sheet, r$column, r$severity, r$flag_code,
                          rows_link = mebr:::.yf_card_link(d$payload, r$sheet, r$flag_code,
                                                           r$column, r$severity)))
  }
  expect_false(grepl(link_re, card("SCHEMA_EMPTY_COLUMN")))
  expect_false(grepl(link_re, card("TS_SERIES_TOO_SHORT")))
  expect_true(grepl(link_re, card("LICENCE_NOT_ACCEPTED")))
  # It sits after "How to fix", in the card.
  c1 <- card("LICENCE_NOT_ACCEPTED")
  expect_true(regexpr("How to fix", c1, fixed = TRUE) < regexpr(link_re, c1))
})

# ---- the panel under the table ------------------------------------------------------

test_that("a row's findings: heading with their number, severity, column, the value as sent, what we found", {
  yf <- yf_synthetic(vrec(), vdf())
  h <- html(mebr:::.yf_row_findings(yf, "Metadata", 2L, flags = vflags()))
  # The row is named by the columns that identify it (the first column and Raw_data_identifier).
  expect_match(h, "Findings for data row 2: Site S2, raw_DATA_identifier r2 (3 findings)", fixed = TRUE)
  expect_match(plain(h), "Severity Column In your file What we found", fixed = TRUE)
  # Worst first: the Critical, the Major, the Minor.
  pills <- regmatches(h, gregexpr("yf-pill (crit|major|minor|adjusted)", h))[[1]]
  expect_identical(sub("yf-pill ", "", pills), c("crit", "major", "minor"))
  # The value as sent, and "(empty)" for the empty cell the Major is about.
  expect_match(h, "<td class=\"yf-valcell\">CC-BY</td>", fixed = TRUE)
  expect_match(h, "<span class=\"yf-empty\">(empty)</span>", fixed = TRUE)
  # A finding of the whole row has no value to show; a row without a finding says so.
  y2 <- yf_synthetic(pr_row(2, NA, "WHOLE", "MAJOR"), vdf())
  expect_match(html(mebr:::.yf_row_findings(y2, "Metadata", 2L)), "<td class=\"yf-valcell\"></td>", fixed = TRUE)
  expect_match(html(mebr:::.yf_row_findings(yf, "Metadata", 4L)), "no finding", fixed = TRUE)
  # No ' Fix: ...' tail of the file's own advice in the text.
  expect_false(grepl("Fix:", h, fixed = TRUE))
})

test_that("with Excel rows the heading says row, without it says data row", {
  skip_on_cran()
  d <- yf_demo(); yf <- d$payload
  h <- html(mebr:::.yf_row_findings(yf, "Metadata", 2L))      # Excel row 3
  expect_match(h, "Findings for row 3: meta_id 2, Raw_data_identifier DemoPlot2_Temperature (4 findings)", fixed = TRUE)
  expect_match(h, "Critical", fixed = TRUE)
  expect_match(h, "Raw_data_identifier", fixed = TRUE)
  # The demo's People sheet has one finding, on its first row: an owner link read another way.
  hp <- html(mebr:::.yf_row_findings(yf, "People", 1L))
  expect_match(hp, "(1 finding)", fixed = TRUE)
  expect_match(hp, "We changed 'All' to 1-5, because it means every row.", fixed = TRUE)
  expect_match(hp, "<td class=\"yf-valcell\">All</td>", fixed = TRUE)           # the cell as sent, next to its line
  # A row with no finding says so.
  expect_match(html(mebr:::.yf_row_findings(yf_synthetic(vrec(), vdf()), "Metadata", 4L)), "no finding", fixed = TRUE)
  expect_identical(mebr:::.yf_row_heading(3L, TRUE, 10L), "Findings for row 3 (10 findings)")
  expect_identical(mebr:::.yf_row_heading(3L, FALSE, 10L), "Findings for data row 3 (10 findings)")
  expect_identical(mebr:::.yf_row_heading(1500L, TRUE, 1200L), "Findings for row 1,500 (1,200 findings)")
  expect_identical(mebr:::.yf_row_heading(3L, TRUE), "Findings for row 3")
  # One finding is "(1 finding)".
  expect_identical(mebr:::.yf_row_heading(3L, TRUE, 1L), "Findings for row 3 (1 finding)")
})

test_that("the heading names the row by the values of the identifying columns, as the file writes them (decision Option B)", {
  # The sheet's first column, and Raw_data_identifier when the sheet has one, in the file's own spelling.
  df <- data.frame(meta_id = c("6", "7", NA), Sensor = c("a", "b", "c"),
                   Raw_data_identifier = c("DemoPlot6_Temperature", NA, "  "), stringsAsFactors = FALSE)
  yf <- yf_synthetic(rbind(pr_row(1, "Sensor", "X1", "MAJOR"), pr_row(2, "Sensor", "X2", "MAJOR"),
                           pr_row(2, "Sensor", "X3", "MINOR"), pr_row(3, "Sensor", "X4", "MINOR")), df)
  head <- function(row) sub("^.*<h6>(.*?)</h6>.*$", "\\1", html(mebr:::.yf_row_findings(yf, "Metadata", row)), perl = TRUE)
  expect_identical(head(1L), "Findings for data row 1: meta_id 6, Raw_data_identifier DemoPlot6_Temperature (1 finding)")
  # An empty identifier is left out.
  expect_identical(head(2L), "Findings for data row 2: meta_id 7 (2 findings)")
  # And when every identifier is empty, the heading is the row alone.
  expect_identical(head(3L), "Findings for data row 3 (1 finding)")
  # A sheet without Raw_data_identifier names its first column only.
  y2 <- yf_synthetic(pr_row(2, "Licence", "LIC", "MAJOR"))
  expect_match(html(mebr:::.yf_row_findings(y2, "Metadata", 2L)), "<h6>Findings for data row 2: meta_id 2 (1 finding)</h6>", fixed = TRUE)
  # A row with no finding is named too, with no count.
  expect_match(html(mebr:::.yf_row_findings(y2, "Metadata", 3L)), "<h6>Findings for data row 3: meta_id 3</h6>", fixed = TRUE)
  # Thousands separators in the row; the text of the identifier is as it is.
  expect_identical(mebr:::.yf_row_heading(1500L, TRUE, 2L, "meta_id 1500, Raw_data_identifier X"),
                   "Findings for row 1,500: meta_id 1500, Raw_data_identifier X (2 findings)")
  # The value of a column that was not text: the number as it is shown.
  expect_identical(mebr:::.yf_ident_text(list(data = data.frame(id = "12", stringsAsFactors = FALSE)), 1L), "id 12")
})

# Eight findings on one row, of every severity, in a mixed order.
many_rec <- function() rbind(
  pr_row(1, "Licence", "C1", "MINOR"), pr_row(1, "Elevation", "C2", "ADJUSTED"),
  pr_row(1, "Licence", "C3", "MAJOR"), pr_row(1, "Elevation", "C4", "CRITICAL"),
  pr_row(1, "Licence", "C5", "MINOR"), pr_row(1, "Elevation", "C6", "MAJOR"),
  pr_row(1, "Site", "C7", "CRITICAL"), pr_row(1, NA, "C8", "MINOR"))
many_flags <- function() data.frame(
  sheet = "METADATA", column = c("LICENCE", "ELEVATION", "LICENCE", "ELEVATION", "LICENCE", "ELEVATION", "SITE", ""),
  flag_code = paste0("C", 1:8),
  severity = c("Minor", "Adjusted", "Major", "Critical", "Minor", "Major", "Critical", "Minor"),
  stringsAsFactors = FALSE)

test_that("the panel shows five findings, then 'Show the other N' for the rest", {
  yf <- yf_synthetic(many_rec(), vdf())
  h5 <- html(mebr:::.yf_row_findings(yf, "Metadata", 1L, flags = many_flags()))
  expect_match(h5, "Findings for data row 1: Site S1, raw_DATA_identifier r1 (8 findings)", fixed = TRUE)
  pills <- sub("yf-pill ", "", regmatches(h5, gregexpr("yf-pill (crit|major|minor|adjusted)", h5))[[1]])
  expect_identical(pills, c("crit", "crit", "major", "major", "minor"))     # five, worst first
  expect_match(h5, "Show the other 3", fixed = TRUE)
  expect_match(h5, "id=\"yf_more\"", fixed = TRUE)
  # Opened: all eight, in severity order, no link.
  h8 <- html(mebr:::.yf_row_findings(yf, "Metadata", 1L, flags = many_flags(), all = TRUE))
  pills8 <- sub("yf-pill ", "", regmatches(h8, gregexpr("yf-pill (crit|major|minor|adjusted)", h8))[[1]])
  expect_identical(pills8, c("crit", "crit", "major", "major", "minor", "minor", "minor", "adjusted"))
  expect_false(grepl("Show the other", h8, fixed = TRUE))
  # Five or fewer: no link at all.
  y3 <- yf_synthetic(vrec(), vdf())
  expect_false(grepl("Show the other", html(mebr:::.yf_row_findings(y3, "Metadata", 2L)), fixed = TRUE))
  expect_identical(mebr:::.yf_other_text(1234L), "Show the other 1,234")
})

test_that("in a card's view the finding you came from comes first, with a tag", {
  yf <- yf_synthetic(many_rec(), vdf())
  # C5 is a Minor: by severity alone it would be sixth; here it is first and tagged.
  ctx <- mebr:::.yf_make_ctx(yf, mebr:::.yf_key("METADATA", "C5", "LICENCE", "Minor"))
  h <- html(mebr:::.yf_row_findings(yf, "Metadata", 1L, ctx = ctx, flags = many_flags()))
  pills <- sub("yf-pill ", "", regmatches(h, gregexpr("yf-pill (crit|major|minor|adjusted)", h))[[1]])
  expect_identical(pills, c("minor", "crit", "crit", "major", "major"))
  expect_identical(length(gregexpr("class=\"yf-tag\"", h, fixed = TRUE)[[1]]), 1L)
  expect_true(regexpr("yf-tag", h, fixed = TRUE) < regexpr("yf-pill crit", h, fixed = TRUE))
  expect_match(h, "<span class=\"yf-tag\">this finding</span>", fixed = TRUE)
  # In the findings view nothing is tagged.
  expect_false(grepl("yf-tag", html(mebr:::.yf_row_findings(yf, "Metadata", 1L, flags = many_flags())), fixed = TRUE))
})

test_that("How to fix folds the card out under the finding: a button, announced, one at a time, no switch of tab", {
  yf <- yf_synthetic(vrec(), vdf())
  h <- html(mebr:::.yf_row_findings(yf, "Metadata", 2L, flags = vflags()))
  keys <- regmatches(h, gregexpr("data-yf=\"[^\"]+\"", h))[[1]]
  keys <- sub("\"$", "", sub("^data-yf=\"", "", keys))
  expect_identical(keys, c(vkey("LIC"), vkey("RANGE"), vkey("LEVELS")))
  # A real control: a button, with its state and what it opens.
  expect_identical(length(gregexpr("<button type=\"button\" class=\"yf-fix\"", h, fixed = TRUE)[[1]]), 3L)
  expect_identical(length(gregexpr("aria-expanded=\"false\"", h, fixed = TRUE)[[1]]), 3L)
  expect_match(h, ">How to fix</button>", fixed = TRUE)
  ids <- regmatches(h, gregexpr("aria-controls=\"[^\"]+\"", h))[[1]]
  ids <- sub("\"$", "", sub("^aria-controls=\"", "", ids))
  expect_identical(length(unique(ids)), 3L)
  # Each opens a row of its own right under the finding, hidden until asked for.
  for (id in ids) expect_match(h, sprintf("<tr id=\"%s\" class=\"yf-fold\" hidden>", id), fixed = TRUE)
  expect_true(regexpr(ids[1], h, fixed = TRUE)[1] < regexpr(sprintf("<tr id=\"%s\"", ids[1]), h, fixed = TRUE)[1])
  # The fold-out is the card of the Findings tab, built by the same code, without the link to the rows.
  fl <- vflags(); fl$detail <- NA_character_
  card <- html(mebr:::.yf_fold_card(fl, vkey("RANGE")))
  expect_match(card, "class=\"flagx\"", fixed = TRUE)
  expect_match(card, "<details class=\"fixx\" open>", fixed = TRUE)         # How to fix is shown open
  expect_false(grepl("class=\"yf-link\"|Show (this|these [0-9,]+) rows? in your file", card))
  same <- html(mebr:::.flag_card(mebr:::.sort_by_severity(fl[fl$sheet == "METADATA", ]),
                                 which(mebr:::.sort_by_severity(fl[fl$sheet == "METADATA", ])$flag_code == "RANGE"),
                                 FALSE, fix_open = TRUE))
  expect_identical(card, same)
  # Without the cards (or when none of them matches) there is no button and no row to open.
  expect_false(grepl("class=\"yf-fix\"", html(mebr:::.yf_row_findings(yf, "Metadata", 2L)), fixed = TRUE))
  other <- vflags(); other$flag_code <- paste0("X_", other$flag_code)
  expect_false(grepl("class=\"yf-fix\"|class=\"yf-fold\"", html(mebr:::.yf_row_findings(yf, "Metadata", 2L, flags = other))))
  # The page script folds the card out and shuts the others; it does not go to
  # the Findings tab.
  js <- mebr:::.yf_js()
  expect_match(js, "el.closest('.yf-fix')", fixed = TRUE)
  expect_match(js, "aria-expanded", fixed = TRUE)
  expect_match(js, "aria-controls", fixed = TRUE)
  expect_match(js, ".hidden=", fixed = TRUE)
  expect_false(grepl("__yfFix|yf-flash|details.fgroup", js))
  expect_false(grepl("yf-flash", mebr:::.yf_css(), fixed = TRUE))
})

test_that("the card folded out is the Findings tab's card: the accepted values and the advice written for the file", {
  # A levels violation: the accepted values are on the card, so they are in the fold-out too.
  fl <- data.frame(sheet = "METADATA", column = "LICENCE", flag_code = "SCHEMA_LEVELS_VIOLATION",
                   severity = "Major", detail = "Values should be in the list: 'ZZ'", stringsAsFactors = FALSE)
  li <- data.frame(sheet = "METADATA", column = "LICENCE", submitted = "ZZ", stringsAsFactors = FALSE)
  key <- mebr:::.yf_key("METADATA", "SCHEMA_LEVELS_VIOLATION", "LICENCE", "Major")
  fold <- html(mebr:::.yf_fold_card(fl, key, levels_info = li))
  expect_match(plain(fold), "You submitted: .ZZ", perl = TRUE)
  expect_match(fold, "Allowed values", fixed = TRUE)
  # Everything the card says, the fold-out says; the only difference is that its advice and its
  # Allowed values list are open.
  card <- html(mebr:::.flag_card(fl, 1L, FALSE, levels_info = li))
  expect_identical(gsub("<details class=\"fixx\" open>", "<details class=\"fixx\">", fold, fixed = TRUE), card)
  expect_identical(lengths(regmatches(fold, gregexpr("<details class=\"fixx\" open>", fold, fixed = TRUE))), 2L)
  expect_match(plain(mebr:::.render_flags_accordion(fl, levels_info = li)), plain(card), fixed = TRUE)
  # A card that has the file's own advice shows it, as the card does.
  fl2 <- data.frame(sheet = "METADATA", column = NA_character_, flag_code = "GEO_SPATIAL_OUTLIER",
                    severity = "Minor",
                    detail = "One site sits far from the rest. Fix: Please check the coordinates of this site.",
                    stringsAsFactors = FALSE)
  k2 <- mebr:::.yf_key("METADATA", "GEO_SPATIAL_OUTLIER", NA, "Minor")
  expect_match(plain(mebr:::.yf_fold_card(fl2, k2)), "Please check the coordinates of this site", fixed = TRUE)
})

test_that("the key of a finding's link finds the card whose link holds that finding (real check)", {
  skip_on_cran()
  d <- yf_demo(); yf <- d$payload
  fl <- d$flags[d$flags$kind != "", ]
  fl$severity <- as.character(fl$severity)
  expect_gt(nrow(yf$findings), 0L)
  for (id in seq_len(nrow(yf$findings))) {
    key <- mebr:::.yf_card_for(yf, fl, id)
    f <- yf$findings[id, ]
    expect_false(is.na(key), info = paste(f$code, f$column))
    k <- mebr:::.yf_unkey(key)
    got <- mebr:::.yf_card_findings(yf, k$sheet, k$code, k$column, k$severity)
    expect_true(id %in% as.integer(rownames(got)), info = paste(f$code, f$column))
    # And that card has the link the "How to fix" link will look for.
    expect_false(is.null(mebr:::.yf_card_link(yf, k$sheet, k$code, k$column, k$severity)))
  }
})

# ---- the tab, on a result handed to it ---------------------------------------------------------

test_that("the four texts for what could not be shown are, and each shows in its own case", {
  skip_if_not_installed("bslib"); skip_if_not_installed("DT")
  txt <- mebr:::.YF_TEXT
  # The wording.
  expect_identical(txt$no_read, paste(
    "We could not read the sheets of your file, so there is nothing to show here.",
    "The message at the top of the page says why."))
  expect_identical(txt$build_error, paste(
    "We could not show your file for this check, because of an error on our side.",
    "Your findings are not affected: they are all on the Findings tab."))
  expect_identical(txt$not_excel, paste(
    "Your file is not an Excel file, so it has no Excel row numbers:",
    "Data row counts the rows of this sheet in order, starting at 1."))
  expect_identical(txt$untraced, paste(
    "We could not work out the Excel row numbers of this sheet, so Data row counts",
    "its rows in order, starting at 1, leaving out blank rows."))
  # Before any check.
  expect_match(yf_run(NULL, verdicts = NULL)$panel, txt$before_check, fixed = TRUE)
  # The sheets could not be read: nothing at all (a rejected file), or the dataset had no sheet.
  expect_match(yf_run(NULL, verdicts = c(DS = "REJECTED"))$panel, txt$no_read, fixed = TRUE)
  # A file with no dataset in it: a check that ended with no verdict at all.
  expect_match(yf_run(NULL, verdicts = character(0))$panel, txt$no_read, fixed = TRUE)
  unread <- mebr:::.yf_payload(list(norm_orig = list(DS = list()), paths = character(0)), "DS")
  expect_true(isTRUE(unread$unread))
  expect_length(unread$sheets, 0L)
  expect_match(yf_run(unread)$panel, txt$no_read, fixed = TRUE)
  expect_match(yf_run(unread, verdicts = c(DS = "REJECTED"))$panel, txt$no_read, fixed = TRUE)
  expect_false(grepl(txt$build_error, yf_run(unread)$panel, fixed = TRUE))
  # The tab could not be built: no payload after a check that was not rejected.
  expect_match(yf_run(NULL)$panel, txt$build_error, fixed = TRUE)
  expect_match(yf_run(NULL, verdicts = c(DS = "PASS"))$panel, txt$build_error, fixed = TRUE)
  expect_false(grepl(txt$no_read, yf_run(NULL)$panel, fixed = TRUE))
  # A file with only a time series sheet: nothing else to show, and the line that says where its findings are.
  empty <- structure(list(id = "DS", sheets = list(), findings = mebr:::.yf_no_findings()), secs = 0)
  expect_match(yf_run(empty)$panel, "This file has no sheets to show here.", fixed = TRUE)
  expect_false(grepl(txt$no_read, yf_run(empty)$panel, fixed = TRUE))
  # A sheet without Excel rows: the file is not an Excel file, or its rows could not be traced.
  pr <- pr_row(2, "Elevation", "X", "MAJOR")
  csv <- yf_run(yf_synthetic(pr, paths = "/data/submission.csv"))
  expect_match(csv$note, txt$not_excel, fixed = TRUE)
  expect_false(grepl(txt$untraced, csv$note, fixed = TRUE))
  xl <- yf_run(yf_synthetic(pr, paths = "/nowhere/submission.xlsx"))
  expect_match(xl$note, txt$untraced, fixed = TRUE)
  expect_false(grepl(txt$not_excel, xl$note, fixed = TRUE))
})


test_that("the panel says what it holds: the sheets, the intro, and the control over the table", {
  skip_if_not_installed("bslib"); skip_if_not_installed("DT")
  # Sheets without Excel rows: the intro does not claim Excel's row numbers.
  yf <- yf_synthetic(pr_row(2, "Elevation", "X", "MAJOR"))
  p <- yf_run(yf)
  expect_match(p$panel, "Metadata · 1 row with a finding", fixed = TRUE)
  expect_false(grepl("Row numbers are the row numbers in Excel", p$panel, fixed = TRUE))
  expect_false(grepl("Only rows with a finding", p$panel, fixed = TRUE))
  # The findings view has two steps and no card: the findings (1 row) and the whole sheet (4 rows).
  expect_identical(bar_line(p$bar), "All findings (1) Whole sheet (4)")
  expect_false(grepl("From the card", p$bar, fixed = TRUE))
  expect_false(grepl("This finding", p$bar, fixed = TRUE))
})

test_that("with Excel rows the intro says the row numbers are Excel's, and the sheet needs no note", {
  skip_on_cran()
  skip_if_not_installed("bslib"); skip_if_not_installed("DT")
  p <- yf_run(yf_demo()$payload)
  expect_match(p$panel, "Row numbers are the row numbers in Excel.", fixed = TRUE)
  expect_match(p$panel, "Metadata · 5 rows with a finding", fixed = TRUE)
  expect_match(p$panel, "People · 1 row with a finding", fixed = TRUE)   # an owner link read another way
  expect_identical(trimws(p$note), "")
})

test_that("the control is one group of radio buttons that a screen reader can read (decision Option C)", {
  skip_if_not_installed("bslib"); skip_if_not_installed("DT")
  yf <- yf_synthetic(vrec(), vdf())
  p <- yf_run(yf, flags = vflags())
  h <- html(p$bar)
  # One radio group, named, with the btn-check pattern: an input and the label that names it.
  expect_identical(length(gregexpr("role=\"radiogroup\"", h, fixed = TRUE)[[1]]), 1L)
  expect_match(h, "aria-label=\"What to show in the table\"", fixed = TRUE)
  expect_identical(length(gregexpr("<input type=\"radio\" class=\"btn-check\" name=\"yf_scope_pick\"", h, fixed = TRUE)[[1]]), 2L)
  expect_match(h, "<label class=\"btn\" for=\"yf_scope_all\">All findings (3)</label>", fixed = TRUE)
  expect_match(h, "<label class=\"btn\" for=\"yf_scope_sheet\">Whole sheet (4)</label>", fixed = TRUE)
  # The findings view starts on All findings.
  expect_match(h, "id=\"yf_scope_all\" value=\"all\" autocomplete=\"off\" checked", fixed = TRUE)
  expect_false(grepl("id=\"yf_scope_sheet\" value=\"sheet\" autocomplete=\"off\" checked", h, fixed = TRUE))
  # The arrow keys are the radio group's own; the page script sends the choice to the server.
  js <- mebr:::.yf_js()
  expect_match(js, "name!=='yf_scope_pick'", fixed = TRUE)
  expect_match(js, "Shiny.setInputValue('yf_scope'", fixed = TRUE)
  # Thousands separators in the counts.
  expect_identical(mebr:::.yf_scope_label("sheet", 1204L), "Whole sheet (1,204)")
  expect_identical(mebr:::.yf_scope_label("this", 3L), "This finding (3)")
  expect_identical(mebr:::.yf_scope_label("all", 5L), "All findings (5)")
})

test_that("the control follows the steps: all findings and the whole sheet in the findings view; the card's finding first after a link", {
  skip_if_not_installed("bslib"); skip_if_not_installed("DT")
  yf <- yf_synthetic(vrec(), vdf())
  got <- yf_run(yf, flags = vflags(), then = function(session, input, output, rv, got) {
    line <- function() bar_line(out_html(output$yf_bar))
    got$l <- list(line())
    got$scopes <- list(rv$yf_scope)
    session$setInputs(yf_scope = "sheet")
    got$scopes[[2]] <- rv$yf_scope
    # A card's link: that finding is the view, and its step comes first.
    session$setInputs(yf_show = list(key = vkey("RANGE"), n = 1))
    got$ctx <- rv$yf_ctx
    got$scopes[[3]] <- rv$yf_scope
    got$bar_card <- out_html(output$yf_bar)
    got$l[[2]] <- line()
    # The other two steps keep the card, so "This finding" stays available.
    session$setInputs(yf_scope = "all")
    got$scopes[[4]] <- rv$yf_scope
    got$l[[3]] <- line()
    session$setInputs(yf_scope = "sheet")
    got$l[[4]] <- line()
    session$setInputs(yf_scope = "this")
    got$scopes[[5]] <- rv$yf_scope
    # The finding of one row: the count is rows.
    session$setInputs(yf_show = list(key = vkey("LIC"), n = 2))
    got$l[[5]] <- line()
    # Another sheet is another question: the card, and the step, are for the sheet they were on.
    session$setInputs(yf_sheet = "Metadata")
  })
  expect_identical(got$ctx$sheet, "Metadata")
  expect_identical(got$ctx$rows, 1:2)
  expect_identical(unlist(got$scopes), c("all", "sheet", "this", "all", "this"))
  l <- got$l
  expect_identical(l[[1]], "All findings (3) Whole sheet (4)")
  expect_identical(l[[2]], paste("From the card: RANGE (Metadata, column ELEVATION)",
                                 "This finding (2) All findings (3) Whole sheet (4)"))
  expect_identical(l[[3]], l[[2]])
  expect_identical(l[[4]], l[[2]])
  expect_match(l[[5]], "^From the card: LIC \\(Metadata, column LICENCE\\) This finding \\(1\\) All findings \\(3\\)")
  # "This finding" is the chosen one after a card link; the others are not.
  expect_match(html(got$bar_card), "id=\"yf_scope_this\" value=\"this\" autocomplete=\"off\" checked", fixed = TRUE)
})

test_that("a sheet picked after a card's link drops the card: its context lasts until another sheet is picked or another card followed", {
  skip_if_not_installed("bslib"); skip_if_not_installed("DT")
  yf <- yf_synthetic(vrec(), vdf(), extra = list(Other = vdf()))
  got <- yf_run(yf, flags = vflags(), then = function(session, input, output, rv, got) {
    session$setInputs(yf_show = list(key = vkey("RANGE"), n = 1))
    got$ctx1 <- rv$yf_ctx; got$scope1 <- rv$yf_scope
    # The card link's own change of the picker keeps the card.
    session$setInputs(yf_sheet = "Metadata")
    got$ctx2 <- rv$yf_ctx; got$scope2 <- rv$yf_scope
    # Another card: another finding.
    session$setInputs(yf_show = list(key = vkey("LIC"), n = 2))
    got$ctx3 <- rv$yf_ctx
    # Another sheet: the card goes, the findings view comes back.
    session$setInputs(yf_sheet = "Other")
    got$ctx4 <- rv$yf_ctx; got$scope4 <- rv$yf_scope
    got$bar4 <- bar_line(out_html(output$yf_bar))
    # The control is drawn for the new step, not for the one chosen on the other sheet.
    session$setInputs(yf_scope = "sheet")
    session$setInputs(yf_sheet = "Metadata")
    got$scope5 <- rv$yf_scope
    got$bar5 <- out_html(output$yf_bar)
  })
  expect_identical(got$ctx1$code, "RANGE"); expect_identical(got$scope1, "this")
  expect_identical(got$ctx2$code, "RANGE"); expect_identical(got$scope2, "this")
  expect_identical(got$ctx3$code, "LIC")
  expect_null(got$ctx4); expect_identical(got$scope4, "all")
  expect_identical(got$bar4, "All findings (0) Whole sheet (4)")
  expect_identical(got$scope5, "all")
  expect_match(got$bar5, "id=\"yf_scope_all\" value=\"all\" autocomplete=\"off\" checked", fixed = TRUE)
  expect_false(grepl("id=\"yf_scope_sheet\" value=\"sheet\" autocomplete=\"off\" checked", got$bar5, fixed = TRUE))
})

test_that("a finding with no column of its own: the card's step shows every column, and the line has no column", {
  skip_if_not_installed("bslib"); skip_if_not_installed("DT")
  pr <- rbind(vrec(), pr_row(4, NA, "GEO_SPATIAL_OUTLIER", "MINOR", "far away"))
  yf <- yf_synthetic(pr, vdf())
  got <- yf_run(yf, then = function(session, input, output, rv, got) {
    session$setInputs(yf_show = list(key = mebr:::.yf_key("METADATA", "GEO_SPATIAL_OUTLIER", "", "Minor"), n = 1))
    got$line <- bar_line(out_html(output$yf_bar))
  })
  expect_identical(got$line, paste("From the card: GEO_SPATIAL_OUTLIER (Metadata)",
                                   "This finding (1) All findings (4) Whole sheet (4)"))
})

test_that("the text over the control reads like the card: with a column, without, and a thousand rows", {
  expect_identical(mebr:::.yf_from_card_text("SENSOR_LENGTH_UNEXPECTED", "Sensor_length", "Metadata"),
                   "From the card: SENSOR_LENGTH_UNEXPECTED (Metadata, column Sensor_length)")
  expect_identical(mebr:::.yf_from_card_text("CROSSREF_RDI_NOT_IN_TIMESERIES", NA, "Metadata"),
                   "From the card: CROSSREF_RDI_NOT_IN_TIMESERIES (Metadata)")
  expect_identical(mebr:::.yf_from_card_text("X", "", "Metadata"), "From the card: X (Metadata)")
})

test_that("the row selected in the table gives the panel its findings; Show the other N opens the rest", {
  skip_if_not_installed("bslib"); skip_if_not_installed("DT")
  yf <- yf_synthetic(many_rec(), vdf())
  got <- yf_run(yf, flags = many_flags(), then = function(session, input, output, rv, got) {
    got$before <- out_html(output$yf_detail)
    session$setInputs(yf_table_rows_selected = 1L)
    got$five <- out_html(output$yf_detail)
    session$setInputs(yf_more = 1)
    got$all <- out_html(output$yf_detail)
  })
  expect_match(got$before, "Click a row to see its findings.", fixed = TRUE)
  expect_match(got$five, "Show the other 3", fixed = TRUE)
  expect_false(grepl("Show the other", got$all, fixed = TRUE))
  expect_identical(length(gregexpr("class=\"yf-pill", got$five, fixed = TRUE)[[1]]), 5L)
  expect_identical(length(gregexpr("class=\"yf-pill", got$all, fixed = TRUE)[[1]]), 8L)
})

test_that("the selected row stays selected when the step changes, and the first row is selected when it is not in the new step", {
  skip_if_not_installed("bslib"); skip_if_not_installed("DT")
  yf <- yf_synthetic(vrec(), vdf())
  got <- yf_run(yf, flags = vflags(), then = function(session, input, output, rv, got) {
    picked <- function() {
      dt <- output$yf_table
      x <- jsonlite::fromJSON(dt, simplifyVector = FALSE)$x
      list(selected = unlist(x$selection$selected), start = x$options$displayStart)
    }
    # Nothing chosen: nothing selected, in any step.
    got$p0 <- picked()
    session$setInputs(yf_scope = "sheet"); got$p1 <- picked()
    # Row 3 is chosen in the whole sheet (the third row of four).
    session$setInputs(yf_table_rows_selected = 3L)
    session$setInputs(yf_scope = "all"); got$p2 <- picked()           # row 3 is the third of the three rows with a finding
    session$setInputs(yf_scope = "sheet"); got$p3 <- picked()         # and the third again
    # Row 4 (no finding) is chosen; the findings view does not hold it: the first row is selected.
    session$setInputs(yf_table_rows_selected = 4L)
    session$setInputs(yf_scope = "all"); got$p4 <- picked()
    # A card's link selects the first row of its finding; the other steps keep it.
    session$setInputs(yf_show = list(key = vkey("LIC"), n = 1)); got$p5 <- picked()      # row 2 of the sheet
    session$setInputs(yf_scope = "sheet"); got$p6 <- picked()                             # still row 2: the second of four
    session$setInputs(yf_scope = "all"); got$p7 <- picked()                               # and the second of three
  })
  expect_length(got$p0$selected, 0L)
  expect_length(got$p1$selected, 0L)
  expect_identical(got$p2$selected, 3L)
  expect_identical(got$p3$selected, 3L)
  expect_identical(got$p4$selected, 1L)
  expect_identical(got$p5$selected, 1L)
  expect_identical(got$p6$selected, 2L)
  expect_identical(got$p7$selected, 2L)
})

# ---- the app: a check, the links, the view, the switch --------------------------------------

# Check the demo workbook in the app and hand back what the screen then holds.
yf_in_app <- function(p, on = TRUE, then = NULL) {
  withr::local_options(mebr.app_your_file = on, mebr.temp_root = withr::local_tempdir())
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  if (file.exists(file.path(root, "DESCRIPTION"))) withr::local_envvar(MEBR_DEV_PKG = root)
  got <- new.env()
  shiny::testServer(mebr:::app_server, {
    session$setInputs(file = data.frame(name = "demo_k1.xlsx", size = file.size(p), type = "",
                                        datapath = p, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    testthat::expect_true(pump_until(session, function() run_finished(rv)),
                          info = "the check did not finish")
    got$your_file <- rv$your_file
    got$flags_html <- paste(unlist(output$flags), collapse = " ")
    # With the switch off no such output is registered at all.
    got$panel <- tryCatch(paste(unlist(output$yf_panel), collapse = " "),
                          error = function(e) "no such output")
    if (is.function(then)) then(session, input, output, rv, got)
    session$close()
  })
  as.list(got)
}

test_that("a check hands the sheets to the app, and the cards link to them (end to end)", {
  skip_on_cran()
  for (p in c("bslib", "DT", "callr")) skip_if_not_installed(p)
  r <- yf_in_app(yf_workbook(), then = function(session, input, output, rv, got) {
    # The panel lists the sheets with their counts.
    got$choices <- paste(unlist(output$yf_panel), collapse = " ")
    got$bar0 <- bar_line(out_html(output$yf_bar))
    # A card link sets the view to that finding, and the table holds only its rows.
    session$setInputs(yf_show = list(
      key = mebr:::.yf_key("METADATA", "LICENCE_NOT_ACCEPTED", "LICENCE", "Critical"), n = 1))
    got$ctx <- rv$yf_ctx
    session$setInputs(yf_sheet = "Metadata")
    got$bar1 <- bar_line(out_html(output$yf_bar))
    got$filtered <- output$yf_table
    session$setInputs(yf_sheet = "People")
    got$after_sheet <- rv$yf_ctx
  })
  expect_false(is.null(r$your_file))
  expect_true(all(c("Metadata", "People") %in% names(r$your_file$sheets)))
  expect_match(r$flags_html, "Show these 4 rows in your file", fixed = TRUE)
  expect_match(r$panel, "Metadata · 5 rows with a finding", fixed = TRUE)
  expect_match(r$panel, "Time series sheets are not shown here", fixed = TRUE)
  expect_identical(r$bar0, "All findings (5) Whole sheet (5)")
  expect_identical(r$ctx$sheet, "Metadata")
  expect_identical(r$ctx$rows, 5L)
  expect_identical(r$bar1, paste("From the card: LICENCE_NOT_ACCEPTED (Metadata, column LICENCE)",
                                 "This finding (1) All findings (5) Whole sheet (5)"))
  expect_null(r$after_sheet)
})

test_that("a build keeps the tab and the links, on the rows the build's own findings give (end to end)", {
  skip_on_cran()
  for (p in c("bslib", "DT", "callr", "rmarkdown")) skip_if_not_installed(p)
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  withr::local_options(mebr.app_your_file = TRUE, mebr.temp_root = withr::local_tempdir())
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  if (file.exists(file.path(root, "DESCRIPTION"))) withr::local_envvar(MEBR_DEV_PKG = root)
  got <- new.env()
  shiny::testServer(mebr:::app_server, {
    session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    testthat::expect_true(pump_until(session, function() run_finished(rv)))
    got$after_check <- rv$your_file
    got$check_links <- paste(unlist(output$flags), collapse = " ")
    # The two questions the build waits for: the height unit and the Major findings.
    session$setInputs(heights_unit = "cm")
    session$setInputs(major_choice = "as_is")
    session$setInputs(generate = 1)
    testthat::expect_true(pump_until(session, function() run_finished(rv) && !is.null(rv$dl_kind),
                                     max_real_secs = 600))
    got$after_build <- rv$your_file
    got$build_links <- paste(unlist(output$flags), collapse = " ")
    session$close()
  })
  expect_false(is.null(got$after_check))
  expect_false(is.null(got$after_build))
  expect_identical(names(got$after_build$sheets), names(got$after_check$sheets))
  expect_identical(got$after_build$sheets$Metadata$excel, got$after_check$sheets$Metadata$excel)
  expect_match(got$check_links, "Show this row in your file", fixed = TRUE)
  expect_match(got$build_links, "Show this row in your file", fixed = TRUE)
})

test_that("with the switch off a check keeps nothing for the tab and the cards have no links (end to end)", {
  skip_on_cran()
  for (p in c("bslib", "DT", "callr")) skip_if_not_installed(p)
  r <- yf_in_app(yf_workbook(), on = FALSE)
  expect_null(r$your_file)
  expect_false(grepl(link_re, r$flags_html))
  expect_identical(r$panel, "no such output")
})

# ---- the colours -----------------------------------------------------------------------

# WCAG contrast of the severity pills, from the variables the app defines
# (app_ui.R), in both themes: the text of a pill on the pill's own background,
# laid over the page and over the tint of a Critical, Major or Minor row. The
# text of a tinted row outside a pill is the page's own text colour, which this
# test does not check.
test_that("the severity pills reach 4.5:1 in the light and the dark theme", {
  src <- test_path("..", "..", "R", "app_ui.R")
  skip_if_not(file.exists(src), "package sources not available")
  ui <- paste(readLines(src, warn = FALSE), collapse = "\n")
  var <- function(name, nth) {
    m <- regmatches(ui, gregexpr(sprintf("--%s:(#[0-9a-fA-F]{6}|rgba\\([0-9., ]+\\))", name), ui))[[1]]
    sub(sprintf("^--%s:", name), "", m[nth])
  }
  rgba <- function(s) {
    if (startsWith(s, "#")) return(c(strtoi(substring(s, c(2, 4, 6), c(3, 5, 7)), 16L), 1))
    v <- as.numeric(strsplit(gsub("rgba\\(|\\)| ", "", s), ",")[[1]]); v
  }
  over <- function(top, bot) {
    a <- top[4] + bot[4] * (1 - top[4])
    c((top[1:3] * top[4] + bot[1:3] * bot[4] * (1 - top[4])) / a, a)
  }
  lum <- function(c) { l <- (c[1:3] / 255); l <- ifelse(l <= 0.03928, l / 12.92, ((l + 0.055) / 1.055)^2.4); sum(l * c(0.2126, 0.7152, 0.0722)) }
  ratio <- function(a, b) { x <- lum(a); y <- lum(b); (max(x, y) + 0.05) / (min(x, y) + 0.05) }
  pages <- list(light = c(255, 255, 255, 1), dark = c(33, 37, 41, 1))     # Bootstrap's body backgrounds
  css <- yf_css_flat()
  for (theme in c("light", "dark")) {
    nth <- if (theme == "light") 1L else 2L
    for (sev in c("crit", "major", "minor", "adjusted")) {
      bg <- rgba(var(paste0("sev-", sev, "-bg"), nth))
      # The text colour the pill has: Major takes the darker amber (--sev-major-solid).
      fgname <- if (sev == "major") "sev-major-solid" else paste0("sev-", sev, "-fg")
      expect_true(grepl(sprintf("\\.yf-pill\\.%s\\{background:var\\(--sev-%s-bg\\);color:var\\(--%s\\)", sev, sev, fgname), css),
                  info = paste(sev, "pill colours in the css"))
      fg <- rgba(var(fgname, nth))
      for (tint in c("page", "crit", "major", "minor")) {
        under <- pages[[theme]]
        if (tint != "page") under <- over(rgba(var(paste0("sev-", tint, "-bg"), nth)), under)
        pill <- over(bg, under)
        expect_gte(ratio(over(fg, pill), pill), 4.5)
      }
    }
  }
})

# ---- the texts ----------------------------------------------------------

new_texts <- function() {
  yf <- yf_synthetic(vrec(), vdf())
  ctx <- mebr:::.yf_make_ctx(yf, vkey("RANGE"))
  many <- yf_synthetic(many_rec(), vdf())
  c(unlist(mebr:::.YF_TEXT), mebr:::.YF_TAB,
    mebr:::.yf_link_text(1L), mebr:::.yf_link_text(2L), mebr:::.yf_link_text(1500L),
    mebr:::.yf_sheet_choice("Metadata", 0L), mebr:::.yf_sheet_choice("Metadata", 1L),
    mebr:::.yf_sheet_choice("Metadata", 2L), mebr:::.yf_sheet_choice("Metadata", 1500L),
    mebr:::.yf_scope_label("this", 3L), mebr:::.yf_scope_label("all", 5L),
    mebr:::.yf_scope_label("sheet", 1204L), mebr:::.yf_scope_label("sheet", 2500L),
    mebr:::.yf_from_card_text("SENSOR_LENGTH_UNEXPECTED", "Sensor_length", "Metadata"),
    mebr:::.yf_from_card_text("CROSSREF_RDI_NOT_IN_TIMESERIES", NA, "Metadata"),
    mebr:::.yf_row_heading(3L, TRUE, 10L, "meta_id 6, Raw_data_identifier X"),
    mebr:::.yf_row_heading(3L, FALSE, 1L), mebr:::.yf_row_heading(1500L, TRUE, 2L), mebr:::.yf_row_heading(3L, TRUE),
    plain(mebr:::.yf_scope_control(c("this", "all", "sheet"), "this", list(this = 3L, all = 5L, sheet = 1204L))),
    mebr:::.yf_more_text(9L), mebr:::.yf_more_text(1500L),
    mebr:::.yf_other_text(5L), mebr:::.yf_other_text(1500L),
    # The words over a row's findings and in its cells.
    plain(mebr:::.yf_row_findings(yf, "Metadata", 2L, flags = vflags())),
    plain(mebr:::.yf_row_findings(many, "Metadata", 1L, ctx = mebr:::.yf_make_ctx(many, mebr:::.yf_key("METADATA", "C5", "LICENCE", "Minor")),
                                  flags = many_flags())),
    unlist(lapply(yf_frame(yf, ctx = ctx, scope = "this")$frame$Finding, plain)),
    unlist(lapply(yf_frame(many, scope = "sheet")$frame$Finding, plain)))
}

# The comment lines directly above a line of the source, as one string.
block_above <- function(l, i) {
  out <- character(0); j <- i - 1L
  while (j >= 1L && grepl("^\\s*#", l[j])) { out <- c(l[j], out); j <- j - 1L }
  paste(out, collapse = " ")
}

test_that("the new texts keep the app's voice", {
  txt <- new_texts()
  txt <- txt[!is.na(txt)]
  expect_gt(length(txt), 40L)
  all <- paste(txt, collapse = "\n")
  expect_false(grepl("—|–", all))                # no em-dash, no en-dash
  expect_false(grepl("\\bfire[sd]?\\b|\\breadings?\\b", all, ignore.case = TRUE))
  expect_false(grepl("\\btemplate\\b", all, ignore.case = TRUE))     # "the submission template" or nothing
  # "time series" in two words; the one-word name is the existing tab's.
  one <- regmatches(all, gregexpr("[Tt]imeseries", all))[[1]]
  expect_true(all(grepl("Timeseries findings tab", regmatches(all, gregexpr("Timeseries findings tab", all))[[1]])))
  expect_identical(length(one), length(regmatches(all, gregexpr("Timeseries findings tab", all))[[1]]))
  # "tab" only for the app's own tabs.
  expect_false(grepl("\\btab\\b", gsub("Timeseries findings tab|the Findings tab", "", all)))
  # The sheets are sheets.
  expect_false(grepl("\\b(worksheet|spreadsheet)s?\\b", all, ignore.case = TRUE))
  # No text says "you must", "you need to" or "you have to".
  expect_false(grepl("\\b(you must|you need to|you have to)\\b", all, ignore.case = TRUE))
  # Numbers with a thousands separator.
  expect_false(grepl("(^|[^0-9,.])[0-9]{4,}([^0-9,]|$)", gsub("[0-9]{1,3}(,[0-9]{3})+", "", all)))
  expect_true(any(grepl("1,500", txt, fixed = TRUE)))
  expect_true(any(grepl("2,500", txt, fixed = TRUE)))
  expect_true(any(grepl("+1,500 more", txt, fixed = TRUE)))
  expect_true(any(grepl("Show the other 1,500", txt, fixed = TRUE)))
})
