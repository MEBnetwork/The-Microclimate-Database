# Small wording and table checks in the app and the report: the template link, the heights card, the
# coordinate repair table, empty sheets, the submission name, and the country by name.

html_of <- function(x) paste(as.character(x), collapse = " ")

test_that("the template link sits flush against the text after it", {
  h <- html_of(.app_link_template_text(
    "3 rows are the submission template's own example rows."))
  expect_match(h, "the submission template</a>'s own example rows", fixed = TRUE)
  expect_match(h, 'href="https://meb-network.com/how-to-submit-data/"', fixed = TRUE)
  # Text around it is escaped, not read as HTML.
  expect_match(html_of(.app_link_template_text("a < b, see the submission template")),
               "a &lt; b", fixed = TRUE)
})

test_that("the heights card shows the logger beside each sensor", {
  tbl <- data.frame(Sensor = c("S1", "S2"), Logger = c("TOMST TMS-4", ""),
                    Location = c("Plot1", "Plot2"), Measurement = "T", Height = c(-6, 15),
                    stringsAsFactors = FALSE)
  h <- html_of(.app_height_unit_preview(tbl, 2L))
  expect_match(h, ">Logger<", fixed = TRUE)
  expect_match(h, "TOMST TMS-4", fixed = TRUE)
  h2 <- html_of(.app_height_table(tbl, 2L))
  expect_match(h2, "TOMST TMS-4", fixed = TRUE)
  # A file that gives no logger keeps the old columns.
  tbl$Logger <- ""
  expect_false(grepl(">Logger<", html_of(.app_height_unit_preview(tbl, 2L)), fixed = TRUE))
})

test_that("the coordinate repair table gives the country and EPSG", {
  sub <- data.frame(SITE_ID = "P1", LATITUDE = "41234567", LONGITUDE = "70487222",
                    EPSG = 4326, COUNTRY_CODE = "ARG", stringsAsFactors = FALSE)
  cln <- transform(sub, LATITUDE = "-41.234567", LONGITUDE = "-70.487222")
  t <- .app_change_table(sub, cln)
  expect_true(all(c("EPSG", "Country") %in% names(t)))
  # A three-letter code gets its name beside it, as in every site table.
  expect_identical(t$Country, "ARG (Argentina)")
})

test_that("a not-sure heights answer reads as answered, not as open", {
  h <- html_of(.app_verify_checklist(list(), has_heights = TRUE, unit = "unsure"))
  expect_match(h, "You're not sure of the sensor height unit", fixed = TRUE)
  expect_match(h, "not a submission package", fixed = TRUE)
})

test_that("a large submission is named so, with the time limit (N-18)", {
  n <- .app_capacity_note(list(decision = "beyond_measured", est_peak_gib = NA_real_,
                               budget_gib = 32))
  expect_match(n, "^Your file may be too big for the MDB submission check to process\\.")
})

# A workbook with an empty optional sheet: Vegetation data has its header and no
# rows, Species details has no cells at all.
wb_with_empty_sheets <- function() {
  p <- tempfile(fileext = ".xlsx")
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Metadata")
  openxlsx::writeData(wb, "Metadata", data.frame(meta_id = 1:2, Raw_data_identifier = c("a", "b")))
  openxlsx::addWorksheet(wb, "People")
  openxlsx::writeData(wb, "People", data.frame(meta_id = 1L, FIRSTNAME = "Ann"))
  openxlsx::addWorksheet(wb, "Vegetation data")
  openxlsx::writeData(wb, "Vegetation data", data.frame(meta_id = integer(0), Plot = character(0)))
  openxlsx::addWorksheet(wb, "Species details")
  openxlsx::saveWorkbook(wb, p)
  p
}

test_that("the loader names the empty sheets it drops", {
  p <- wb_with_empty_sheets()
  sh <- suppressMessages(read_all_sheets(p, format = "xlsx"))
  expect_identical(names(sh), c("Metadata", "People"))
  expect_identical(attr(sh, "empty_sheets"), c("Vegetation data", "Species details"))
})

test_that("an empty optional sheet is recorded where it went, unless a file fills it", {
  empty <- list("Demo.xlsx" = c("Vegetation data", "Species details", "Sheet2"))
  raw   <- list("Demo.xlsx" = list(Metadata = data.frame(a = 1)))
  data  <- list(Demo = list(Metadata = data.frame(a = 1)))
  got <- .empty_sheets_dropped(empty, raw, data)
  # Sheet2 is no optional sheet of the template, so it is not named.
  expect_identical(vapply(got, `[[`, "", "sheet"), c("Vegetation data", "Species details"))
  expect_identical(unique(vapply(got, `[[`, "", "id")), "Demo")
  # A separate file of the same submission fills Species details: not left out.
  data$Demo[["SPECIES DETAILS"]] <- data.frame(x = 1)
  expect_identical(vapply(.empty_sheets_dropped(empty, raw, data), `[[`, "", "sheet"),
                   "Vegetation data")

  id <- "WalkEmptySheets1015"
  on.exit(flush_transformations(id), add = TRUE)
  .record_empty_sheets(got)
  tx <- get_transformations(id)
  expect_identical(nrow(tx), 0L)          # recorded under the dataset's own id
  .record_empty_sheets(lapply(got, function(e) { e$id <- id; e }))
  tx <- get_transformations(id)
  expect_identical(tx$stage, rep("omit_empty_optional", 2))
  expect_identical(tx$sheet, c("Vegetation data", "Species details"))
  expect_match(tx$note[1], "^Your 'Vegetation data' sheet is empty, so we left it out\\.")
  expect_false(any(grepl("BEXIS|skeleton|downstream", tx$note)))
  flush_transformations("Demo")
})

test_that("the review workbook lists the empty sheets under Sheets not exported", {
  sdf <- data.frame(`Flag code` = "SCHEMA_RANGE_VIOLATION", Severity = "MAJOR",
    Kind = "issue", Source = "", Description = "", Sheet = "METADATA",
    Column = "ELEVATION", `Example value` = "", `Rows affected` = "1",
    `Sample rows` = "1", `Suggested action` = "", check.names = FALSE,
    stringsAsFactors = FALSE)
  path <- file.path(withr::local_tempdir(), "X_for_review.xlsx")
  suppressMessages(.write_for_review_xlsx_styled(path, sdf, augmented_sheets = list(),
    skipped_empty_names = c("Vegetation data", "Species details"), verdict = "PASS"))
  s <- openxlsx::read.xlsx(path, "Summary", colNames = FALSE, skipEmptyRows = FALSE)
  cells <- unlist(s, use.names = FALSE)
  expect_true("Sheets not exported (for information, nothing to fix)" %in% cells)
  expect_true(all(c("Vegetation data", "Species details") %in% cells))
  expect_true(any(startsWith(cells[!is.na(cells)], "Empty - the sheet holds no data")))
})

test_that("a sheet emptied after loading says it held no data of its own", {
  expect_match(.empty_sheet_note("Species details", at_load = FALSE),
               "^Your 'Species details' sheet holds no data of your own, so we left it out\\.")
})

test_that("the upload panel names the empty sheets we leave out", {
  p <- wb_with_empty_sheets()
  pk <- .app_peek_file("Demo.xlsx", p)
  expect_identical(pk$empty_optional, c("Vegetation data", "Species details"))
  expect_identical(html_of(.app_empty_sheets_note(pk$empty_optional)),
    paste0('<div class="small text-muted mt-n2 mb-2">Empty sheets we\'ll leave out: ',
           'Vegetation data, Species details</div>'))
  expect_match(html_of(.app_empty_sheets_note("Species details")),
               "Empty sheet we'll leave out: Species details", fixed = TRUE)
  expect_null(.app_empty_sheets_note(character(0)))
})

test_that("Findings says what Adjusted means, only when there is one", {
  fl <- data.frame(sheet = "METADATA", severity = c("Major", "Minor"), stringsAsFactors = FALSE)
  expect_null(.app_adjusted_note(fl))
  fl$severity[2] <- "Adjusted"
  h <- gsub("[[:space:]]+", " ", html_of(.app_adjusted_note(fl)))
  expect_match(h, "<b>Adjusted: </b> we changed something in your data on an assumption",
               fixed = TRUE)
  expect_match(h, "never what it means.", fixed = TRUE)
})

test_that("the submission name locks after a check and opens again", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  p <- wb_with_empty_sheets()
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Demo.xlsx", size = file.size(p), type = "",
                                        datapath = p, stringsAsFactors = FALSE))
    got$open <- paste(unlist(output$name_field), collapse = " ")
    rv$verdicts <- c(Demo = "PASS")
    session$flushReact()
    got$locked <- paste(unlist(output$name_field), collapse = " ")
    session$setInputs(name_change = 1)
    got$reopened <- paste(unlist(output$name_field), collapse = " ")
  })
  expect_match(got$open, 'id="submission_id"', fixed = TRUE)
  expect_match(got$open, 'value="Demo"', fixed = TRUE)
  expect_false(grepl("Change the name", got$open, fixed = TRUE))
  expect_false(grepl('id="submission_id"', got$locked, fixed = TRUE))
  expect_match(got$locked, "readonly", fixed = TRUE)
  expect_match(got$locked, 'value="Demo"', fixed = TRUE)
  expect_match(got$locked, "Change the name", fixed = TRUE)
  expect_match(got$reopened, 'id="submission_id"', fixed = TRUE)
  expect_match(got$reopened, "A new name is used the next time you check or build.",
               fixed = TRUE)
})

test_that("the coordinate system choice gives the unit in bold", {
  skip_if_not_installed("shiny")
  rv <- list(dl_kind = NULL, mode = NULL, proc = NULL, verdicts = c(X = "PASS"),
             build_note = NULL,
             flags = data.frame(flag_code = "GEO_CRS_MISMATCH", severity = "Major",
                                stringsAsFactors = FALSE),
             meta_preview = data.frame(LATITUDE = 4.35, LONGITUDE = 50.8, EPSG = 31370L))
  h <- gsub("[[:space:]]+", " ", html_of(.app_geo_decision_ui(rv)))
  expect_match(h, "Build as EPSG:4326 (<b>degrees</b>)", fixed = TRUE)
  expect_match(h, "Build as EPSG:31370 (<b>metres</b>, as submitted)", fixed = TRUE)
  expect_false(grepl("as we read them", h, fixed = TRUE))
  expect_match(h, 'value="wgs84"', fixed = TRUE)
  expect_match(h, 'value="as_submitted"', fixed = TRUE)
})

test_that("the site tables give the country by name with its code", {
  # The code first, then the name, for a two-letter code as for a three-letter
  # one.
  expect_identical(.app_country_label(c("AR", "", NA, "XX")),
                   c("AR (Argentina)", "", NA, "XX"))
  t <- .app_site_coords(data.frame(SITE_ID = "P1", LATITUDE = -45.1, LONGITUDE = -70.2,
                                   EPSG = 4326L, COUNTRY_CODE = "AR"))
  expect_identical(t$Country, "AR (Argentina)")
})
