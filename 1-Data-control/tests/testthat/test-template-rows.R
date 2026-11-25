# The submission template comes filled in with its own example rows (e.g.,
# "Achillea_millefolium" on "Plot3"). The loader leaves a row out, with an
# Adjusted finding (TEMPLATE_EXAMPLE_ROWS_REMOVED), only when it is the
# template's row cell for cell (.template_example_mask in template_rows.R),
# ignoring only what reading a file changes. Otherwise, such rows would be
# packaged as data.
#
# Candidate rows are picked by one column (that of each template row's first
# filled cell), so a large timeseries stays quick. Past 200,000 rows that column
# is compared as read, so an identifier with stray spaces is not found.

# The upload panel, as test-app-sheet-copies.R drives it.
.panel_info_tpl <- function(paths) {
  lapply(paths, function(p) {
    pk <- .app_peek_file(basename(p), p)
    list(name = basename(p), multi = pk$multi, role = .app_detect_role(pk),
         roles_inside = pk$roles_inside, sheets = pk$sheets, sheet_cols = pk$sheet_cols)
  })
}
.questions_tpl <- function(paths, roles) {
  .app_copy_questions(.app_copy_members(.panel_info_tpl(paths), paths, roles),
                      .app_copy_evidence, gen = 3L)
}

# The template's Vegetation data sheet, as the July 2026 and May 2023 one-sensor
# versions give it.
.veg_cols <- c("Survey_id", "Site_id", "Species_name", "Presence", "Biomass",
               "Biomass_unit", "Cover", "Cover_scale", "Cover_unit", "LAI",
               "Density", "Density_unit", "Vegetation layer", "Comments")
.veg <- function(...) {
  rows <- list(...)
  d <- as.data.frame(stats::setNames(replicate(length(.veg_cols),
         rep(NA, length(rows)), simplify = FALSE), .veg_cols), check.names = FALSE)
  for (i in seq_along(rows)) for (k in names(rows[[i]])) d[[k]][i] <- rows[[i]][[k]]
  d
}
.achillea  <- list(Survey_id = 1, Site_id = "Plot3", Species_name = "Achillea_millefolium",
                   Presence = 1, Cover = 3, Cover_scale = 5, `Vegetation layer` = 6)
.trifolium <- list(Survey_id = 1, Site_id = "Plot3", Species_name = "Trifolium_repens",
                   Presence = 1, Cover = 5, Cover_scale = 1, `Vegetation layer` = 6)
.ellipsis  <- list(Site_id = intToUtf8(8230L))
.real_veg  <- list(Survey_id = 1, Site_id = "DemoPlot1", Species_name = "Festuca_rubra",
                   Presence = 1, Cover = 30, Cover_unit = "%", `Vegetation layer` = 6)

# The template's 'Raw time series' sheet (one-sensor versions): two loggers'
# example readings, the "..." placeholders and the note under them.
.tpl_ts <- function() {
  e <- intToUtf8(8230L)
  data.frame(
    Raw_data_identifier = c("Plot3_1", "Plot3_1", e, "Plot3_2", "Plot3_2", e,
      "Raw_data_identifier = a name that matches EXACTLY with the name in the metadata file (see next sheet)."),
    Year = c(2023, 2023, NA, 2023, 2023, NA, NA), Month = c(1, 1, NA, 1, 1, NA, NA),
    Day = c(1, 1, NA, 1, 1, NA, NA),
    `Time (24h)` = c(0.5, 13 / 24, NA, 0.5, 13 / 24, NA, NA),
    Temperature = c(20, 20.1, NA, 15, 15.5, NA, NA),
    check.names = FALSE, stringsAsFactors = FALSE)
}

test_that("a row is the template's only when every cell is", {
  d <- .veg(.achillea, .trifolium, .ellipsis, .real_veg,
            utils::modifyList(.achillea, list(Cover = 4)),          # one cell changed
            utils::modifyList(.achillea, list(Comments = "seen")),  # one more cell
            .achillea[c("Survey_id", "Site_id", "Species_name")])   # cells missing
  expect_identical(as.vector(.template_example_mask(d)),
                   c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE))
  # What reading a file changes does not count: spaces around a value, a number
  # read as text, the columns in another order or spelled as a converted file
  # has them.
  t <- .veg(.trifolium)
  t$Site_id <- " Plot3 "; t$Cover <- "5.0"
  t <- t[, rev(names(t))]
  names(t)[names(t) == "Vegetation layer"] <- "VEGETATION_LAYER"
  expect_true(as.vector(.template_example_mask(t)))
  # Case is not reading: "plot3" is someone's data.
  t$Site_id <- "plot3"
  expect_false(as.vector(.template_example_mask(t)))
})

test_that("a time of day matches however it was read", {
  ts <- .tpl_ts()
  expect_true(all(.template_example_mask(ts)))
  # As text, as a csv gives it, and as a date-time on Excel's day zero.
  ts$`Time (24h)` <- c("12:00", "13:00", NA, "12:00:00", "13:00", NA, NA)
  expect_true(all(.template_example_mask(ts)))
  ts$`Time (24h)` <- as.POSIXct("1899-12-31 12:00:00", tz = "UTC") + c(0, 3600, NA, 0, 3600, NA, NA)
  expect_true(all(.template_example_mask(ts)))
  # Another time, another reading: data.
  ts$`Time (24h)`[2] <- ts$`Time (24h)`[2] + 3600
  expect_identical(as.vector(.template_example_mask(ts)), c(TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE))
})

test_that("the network's own people in the May 2023 template are never left out", {
  ppl <- function(...) as.data.frame(list(...), stringsAsFactors = FALSE)
  alex <- ppl(Firstname = "Alex", Middlename_initials = "J.", Lastname = "Example",
               Email = "alex.example@example.org", Second_email = "alex.example@example.net",
               OrcID = "0000-0002-1825-0097", SoilTemp_update = "Yes", meta_id = "1 - 2",
               Status_timeseries = "Owner/Contact", survey_id = "NA", Status_species_data = "Contact")
  expect_false(.template_example_mask(alex))
  john <- ppl(Firstname = "John", Middlename_initials = "J.", Lastname = "Doe",
              Email = "john.doe@example.com", Second_email = "j.doe@example.edu",
              OrcID = "0000-0000-0000-0000", SoilTemp_update = "Yes", meta_id = "1 - 2",
              Status_timeseries = "Owner/Contact", survey_id = "NA", Status_species_data = "Contact")
  expect_true(.template_example_mask(john))
  # Every template row is listed once, and none of the network's people is.
  ids <- .tpl_reference()$ids
  expect_false(anyNA(ids))
  expect_false(anyDuplicated(ids) > 0L)
  firsts <- vapply(.TEMPLATE_EXAMPLE_ROWS, function(r)
    if ("Firstname" %in% names(r)) r[["Firstname"]] else "", character(1))
  expect_false(any(firsts %in% c("Alex", "Sam")))
})

test_that("the template's rows are no data rows, so they are no second copy", {
  expect_identical(.sheet_data_rows(.veg(.achillea, .trifolium, .ellipsis)), 0L)
  expect_identical(.sheet_data_rows(.veg(.achillea, .real_veg)), 1L)
  # A sheet the loader already stripped is counted as it is.
  s <- .veg(.real_veg); attr(s, "mebr_template_stripped") <- TRUE
  expect_identical(.sheet_data_rows(s), 1L)
})

test_that("a workbook's template rows, examples included, give way to the separate file", {
  d <- withr::local_tempdir()
  p <- c(.wb(d, set = list("Vegetation data" = .veg(.achillea, .trifolium, .ellipsis))),
         .csv(d, "VEGETATION DATA_Demo.csv", .veg(.real_veg)))
  # The panel asks nothing ...
  expect_length(.questions_tpl(p, c("workbook", "veg_data")), 0L)
  # ... and the loader uses the file, with no sheet given twice.
  st <- suppressMessages(phase_load(d))
  expect_length(st$sheet_copies_used, 0L)
  sh <- st$norm$data$Demo
  veg <- sh[toupper(names(sh)) == "VEGETATION DATA"]
  expect_length(veg, 1L)
  expect_identical(veg[[1]]$Species_name, "Festuca_rubra")
  e <- st$template_rows_dropped
  expect_length(e, 1L)
  expect_identical(c(e[[1]]$id, e[[1]]$sheet, as.character(e[[1]]$n), as.character(e[[1]]$n_notes)),
                   c("Demo", "Vegetation data", "3", "0"))
  expect_identical(e[[1]]$detail, "Plot3, Achillea_millefolium, Trifolium_repens")
})

test_that("the template's timeseries gives way to the logger file", {
  d <- withr::local_tempdir()
  .wb(d, set = list("Raw time series" = .tpl_ts()), drop = "Raw time series data")
  .csv(d, "TIMESERIES_Demo.csv", .ex_sheet("Raw time series data"))
  st <- suppressMessages(phase_load(d))
  sh <- st$norm$data$Demo
  rows <- vapply(sh, nrow, integer(1))
  expect_identical(unname(rows[["TIMESERIES"]]), 24L)
  expect_identical(sum(rows[names(rows) != "TIMESERIES" &
                            vapply(names(sh), function(s) identical(.copy_role(s, sh[[s]]), "TIMESERIES"),
                                   logical(1))]), 0L)
  # Four readings and the two "..." rows are its example; the line under them is
  # a free-text note, which detect_commentary_rows leaves out, so it is not
  # counted here.
  e <- st$template_rows_dropped[[1]]
  expect_identical(c(e$n, e$n_notes), c(6L, 0L))
  expect_identical(.template_rows_note(e), paste(
    "6 rows on the 'Raw time series' sheet are the submission template's own example",
    "rows (Plot3_1, Plot3_2); they were left out."))
})

test_that("a check passes without the template's rows and says they were left out", {
  skip_on_cran()
  d <- withr::local_tempdir(); out <- withr::local_tempdir()
  .wb(d, set = list("Raw time series" = .tpl_ts(),
                    "Vegetation data" = .veg(.achillea, .trifolium, .real_veg)),
      drop = "Raw time series data")
  .csv(d, "TIMESERIES_Demo.csv", .ex_sheet("Raw time series data"))
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(d, out, validate_only = TRUE)))))
  # Otherwise, the template's Plot3_1 readings would give a Critical and the
  # verdict would be FAIL.
  expect_identical(unname(st$verdicts), "PASS")
  f <- list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  fl <- utils::read.csv(f[[1]], stringsAsFactors = FALSE)
  tp <- fl[fl$flag_code == "TEMPLATE_EXAMPLE_ROWS_REMOVED", , drop = FALSE]
  expect_identical(nrow(tp), 2L)
  expect_true(all(tp$severity == "Adjusted" & tp$kind == "advisory"))
  expect_true(all(is.na(tp$column) | tp$column == ""))
  expect_identical(sort(tp$sheet), c("METADATA", "TIMESERIES"))
  expect_true(any(startsWith(tp$detail, paste(
    "2 rows on the Vegetation data sheet are the submission template's own example rows",
    "(Plot3, Achillea_millefolium, Trifolium_repens); they were left out."))))
  expect_false(any(fl$flag_code == "CROSSREF_RDI_NOT_IN_METADATA"))
  # Each sheet has its record in the transformations.
  recs <- st$state_after_clean$transform_records_at_clean$Demo
  tx <- do.call(rbind, lapply(recs, function(r)
    data.frame(stage = r$stage, sheet = r$sheet, n_affected = as.integer(r$n_affected),
               note = r$note, stringsAsFactors = FALSE)))
  tx <- tx[tx$stage == "drop_template_rows", , drop = FALSE]
  expect_identical(sort(tx$sheet), c("Raw time series", "Vegetation data"))
  expect_identical(sort(tx$n_affected), c(2L, 6L))
  expect_true(all(endsWith(tx$note, "A row is left out only when every cell is exactly as the submission template gives it.")))
  expect_identical(plain_stage_label("drop_template_rows"),
                   "Left out the submission template's example rows")
})

test_that("the template's own notes go and are recorded, with no finding", {
  # detect_commentary_rows, the rule that finds free-text notes, does not look
  # at a sheet with fewer than 5 rows, because so few rows give no reliable
  # median. Without the removal of the template's own notes, the template's note
  # would therefore stay a Metadata row (its text in meta_id).
  d <- withr::local_tempdir()
  md <- .ex_sheet("Metadata")
  note <- md[1, , drop = FALSE]; note[1, ] <- NA
  note$meta_id <- "IMPORTANT GENERAL INFORMATION [REMOVE WHEN SUBMITTING]:"
  .wb(d, set = list(Metadata = rbind(md, note)))
  st <- suppressMessages(phase_load(d))
  expect_identical(nrow(st$norm$data$Demo$Metadata), 1L)
  e <- st$template_rows_dropped[[1]]
  expect_identical(c(e$n, e$n_notes), c(0L, 1L))
  expect_length(.template_rows_results(st$template_rows_dropped), 0L)
  .transform_env$records <- list()
  .record_template_rows(st$template_rows_dropped)
  tx <- get_transformations("Demo")
  expect_identical(tx$note, paste(
    "1 row on the Metadata sheet is one of the submission template's own notes; it was",
    "left out. A row is left out only when every cell is exactly as the submission template gives it."))
  expect_identical(tx$n_affected, 1L)
  .transform_env$records <- list()
})

test_that("the app's finding names the sheet and the rows, not only the glossary's example", {
  d <- paste("6 rows on the 'Raw time series' sheet are the submission template's own",
             "example rows (Plot3_1, Plot3_2); they were left out. Fix: Nothing needs fixing.")
  expect_identical(.app_finding_detail("TEMPLATE_EXAMPLE_ROWS_REMOVED", d), paste(
    "6 rows on the 'Raw time series' sheet are the submission template's own",
    "example rows (Plot3_1, Plot3_2); they were left out."))
})

test_that("the note is in the glossary's three maps and is an automatic correction", {
  code <- "TEMPLATE_EXAMPLE_ROWS_REMOVED"
  expect_identical(.FLAG_GLOSSARY[[code]]$severity, "ADJUSTED")
  expect_true(nzchar(.FLAG_EXAMPLES[[code]]))
  expect_true(nzchar(.FLAG_LOCATIONS[[code]]))
  expect_identical(flag_kind(code), "advisory")
  expect_identical(unname(.FLAG_RENAME["template_example_rows"]), code)
  expect_identical(unname(.BUILD_ERROR_TABLE_FLAG_RENAME["template_example_rows"]), code)
  txt <- c(.FLAG_GLOSSARY[[code]]$description, .FLAG_GLOSSARY[[code]]$suggestion,
           .FLAG_EXAMPLES[[code]], .FLAG_LOCATIONS[[code]])
  expect_false(any(grepl(intToUtf8(8212L), txt, fixed = TRUE)))   # no em-dash
  expect_true("drop_template_rows" %in% .STAGE_VOCABULARY)
})
