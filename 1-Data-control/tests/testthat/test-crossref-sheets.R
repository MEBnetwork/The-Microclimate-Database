# Which sheets the identifier cross-reference (validate_crossref) reads.
#
# CROSSREF_RDI_NOT_IN_METADATA and CROSSREF_RDI_NOT_IN_TIMESERIES (both
# Critical) compare the identifiers listed in Metadata with those that have
# measurements. Both read the sheets .ts_check_sheets() keeps for the Time and
# date checks, plus those the package build puts in the timeseries.
#
# This prevents an identifier on a Species details, Vegetation or DOI sheet from
# counting as one with measurements. Such an identifier was never measured, yet
# it gave a Critical that could alone block a file.
#
# If .ts_check_sheets() errors, every sheet with an identifier column is read
# and none is reported as left out.
#
# UNPROCESSABLE_SHEETS (Major) tells the submitter which sheets are left out of
# the archive the MDB processes. The same rule applies, so a DOI sheet is not
# left out unnoticed.

.cs_meta <- function(ids) {
  data.frame(Raw_data_identifier = ids, Latitude = 50, Longitude = 4,
             stringsAsFactors = FALSE)
}
.cs_people <- function() data.frame(Firstname = "A", stringsAsFactors = FALSE)
.cs_ts <- function(id) {
  data.frame(Raw_data_identifier = id, Year = 2020L, Month = 6L, Day = 1:3,
             Time = c("00:00", "08:00", "16:00"), T1 = c(5, 6, 7),
             stringsAsFactors = FALSE)
}
# Sheets that carry an identifier column and hold no series.
.cs_others <- function(id) {
  list(
    `Species details` = data.frame(
      Raw_data_identifier = id, Species_name = "Carex nigra",
      Species_trait_value = 12, stringsAsFactors = FALSE),
    `Vegetation data` = data.frame(
      Survey_id = 1L, Species_name = "Carex nigra", Cover = 5,
      Raw_data_identifier = id, stringsAsFactors = FALSE),
    DOI = data.frame(Raw_data_identifier = id, DOI = "10.5281/zenodo.1",
                     stringsAsFactors = FALSE))
}
.cs_sheets <- function(meta_ids, ts_id, extra = list()) {
  c(list(Metadata = .cs_meta(meta_ids), People = .cs_people(),
         `Raw time series data` = .cs_ts(ts_id)), extra)
}
.cs_flag <- function(res, code) res$flags[res$flags$flag == code, , drop = FALSE]


# ---- the validator on its own ------------------------------------------------

test_that("identifiers only on a species, vegetation or DOI sheet are not missing from Metadata", {
  others <- .cs_others("X9")
  for (nm in names(others)) {
    res <- mebr:::validate_crossref(.cs_sheets("R1", "R1", others[nm]), "D")
    expect_identical(nrow(.cs_flag(res, "rdi_ts_not_in_meta")), 0L, info = nm)
    # Nothing in the reverse direction either: R1 has its readings.
    expect_identical(nrow(.cs_flag(res, "rdi_meta_not_in_ts")), 0L, info = nm)
  }
})

test_that("the same identifiers on a measurement sheet are still missing from Metadata", {
  res <- mebr:::validate_crossref(
    .cs_sheets("R1", "R1", list(`Raw time series data B` = .cs_ts("X9"))), "D")
  f <- .cs_flag(res, "rdi_ts_not_in_meta")
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "CRITICAL")
  expect_identical(f$description,
                   "1 identifier on the time series sheet has no row in Metadata.\n• X9")
})

test_that("a Metadata identifier found only on a species sheet has no readings", {
  # The reverse check reads the same sheets, so the two cannot disagree.
  res <- mebr:::validate_crossref(
    .cs_sheets(c("R1", "R2"), "R1", .cs_others("R2")["Species details"]), "D")
  f <- .cs_flag(res, "rdi_meta_not_in_ts")
  expect_identical(nrow(f), 1L)
  # Critical since v0.9.99.
  expect_identical(f$severity, "CRITICAL")
  expect_identical(f$description,
                   "1 identifier in Metadata has no measurements in the time series sheet.\n• R2")
  expect_identical(nrow(.cs_flag(res, "rdi_ts_not_in_meta")), 0L)

  # With R2's readings on a measurement sheet, neither check says anything.
  res <- mebr:::validate_crossref(
    .cs_sheets(c("R1", "R2"), "R1",
               c(.cs_others("R2")["Species details"],
                 list(`Raw time series data B` = .cs_ts("R2")))), "D")
  expect_identical(nrow(.cs_flag(res, "rdi_meta_not_in_ts")), 0L)
  expect_identical(nrow(.cs_flag(res, "rdi_ts_not_in_meta")), 0L)
})

test_that("identifiers on a sheet the assembler packages as a timeseries are still checked", {
  # An identifier and a Time-like column but no readings: .ts_check_sheets()
  # leaves the sheet out, yet the assembler packages it as a timeseries,
  # identifiers and all. So an identifier on it that Metadata lacks reaches the
  # package's timeseries, and is still missing from Metadata.
  packaged <- data.frame(Raw_data_identifier = "X9", Time_difference = "UTC+1",
                         Note = c("x", "y"), stringsAsFactors = FALSE)
  sheets <- .cs_sheets("R1", "R1", list(P = packaged))
  expect_true("P" %in% mebr:::classify_sheets(sheets)$timeseries)
  expect_false("P" %in% mebr:::.ts_check_sheets(sheets))
  res <- mebr:::validate_crossref(sheets, "D")
  f <- .cs_flag(res, "rdi_ts_not_in_meta")
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "CRITICAL")
  expect_identical(f$description,
                   "1 identifier on the time series sheet has no row in Metadata.\n• X9")

  # The reverse check reads the same sheets: a Metadata identifier whose rows
  # are on that sheet has rows in the package's timeseries.
  res <- mebr:::validate_crossref(
    .cs_sheets(c("R1", "X9"), "R1", list(P = packaged)), "D")
  expect_identical(nrow(.cs_flag(res, "rdi_meta_not_in_ts")), 0L)
  expect_identical(nrow(.cs_flag(res, "rdi_ts_not_in_meta")), 0L)
})

test_that("the returned sheet and identifier lists still cover every identifier sheet", {
  res <- mebr:::validate_crossref(
    .cs_sheets("R1", "R1", .cs_others("X9")["Species details"]), "D")
  expect_setequal(res$ts_sheets, c("Raw time series data", "Species details"))
  expect_setequal(res$ts_ids, c("R1", "X9"))
})

test_that("if the measurement-sheet rule fails, every identifier sheet is read", {
  testthat::local_mocked_bindings(
    .ts_check_sheets = function(sheets) stop("rule broke"), .package = "mebr")
  sheets <- .cs_sheets("R1", "R1", .cs_others("X9")["Species details"])
  expect_message(res <- mebr:::validate_crossref(sheets, "D"),
                 "measurement-sheet rule failed")
  # As before the rule existed: the species identifier counts.
  f <- .cs_flag(res, "rdi_ts_not_in_meta")
  expect_identical(nrow(f), 1L)
  expect_match(f$description, "\n• X9", fixed = TRUE)
  # And the rule's error never becomes a finding of its own.
  out <- suppressMessages(
    mebr:::validate_crossref_batch(list(D = sheets), verbose = FALSE))
  expect_false("crossref_error" %in% out$D$flags$flag)
  expect_true("rdi_ts_not_in_meta" %in% out$D$flags$flag)
})


# ---- sheets left out of the package ------------------------------------------

test_that("a sheet with an identifier column and no readings is reported as left out", {
  res <- mebr:::validate_crossref(
    .cs_sheets("R1", "R1", .cs_others("R1")["DOI"]), "D")
  f <- .cs_flag(res, "UNPROCESSABLE_SHEETS")
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "MAJOR")
  expect_identical(f$column, "DOI")
  expect_match(f$description, "'DOI' (1 row)", fixed = TRUE)
})

test_that("the left-out note says what happens in plain words, for one sheet and for several", {
  # The texts are written to the submitter, so they do not speak of the schema,
  # BEXIS, the curator or the submitter.
  one <- .cs_flag(mebr:::validate_crossref(
    .cs_sheets("R1", "R1", .cs_others("R1")["DOI"]), "D"), "UNPROCESSABLE_SHEETS")
  # The package keeps the submitter's own file, so it is the archive that leaves
  # the sheet out.
  expect_identical(one$description, paste(
    "Only the sheets of the submission template are checked and packaged.",
    "1 sheet in your file is not part of the submission template, so we left it",
    "out: 'DOI' (1 row). It is not in the archive the MDB processes. The copy of",
    "your file in the package still has it."))
  # Nothing to do comes first.
  expect_identical(one$suggestion, paste(
    "If you do not need this sheet, there is nothing to do. If it holds data you",
    "want included, put that data into the sheets of the submission template, or",
    "contact the MDB team."))

  peat <- data.frame(Depth = c(10, 20), Peat_type = c("a", "b"), stringsAsFactors = FALSE)
  two <- .cs_flag(mebr:::validate_crossref(
    .cs_sheets("R1", "R1", c(.cs_others("R1")["DOI"], list(Peat = peat))), "D"),
    "UNPROCESSABLE_SHEETS")
  expect_match(two$description, paste0(
    "^Only the sheets of the submission template are checked and packaged\\. ",
    "2 sheets in your file are not part of the submission template, so we left ",
    "them out: .*'Peat' \\(2 rows\\)\\. They are not in the archive the MDB ",
    "processes\\. The copy of your file in the package still has them\\.$"))
  expect_match(two$suggestion, "If you do not need these sheets, there is nothing to do.",
               fixed = TRUE)

  for (txt in c(one$description, one$suggestion, two$description, two$suggestion))
    expect_false(grepl("schema|BEXIS|curator|submitter", txt))
})

test_that("species and vegetation sheets with an identifier column are not reported", {
  # They are packaged under their own roles, identifiers and all.
  others <- .cs_others("R1")[c("Species details", "Vegetation data")]
  others$`Vegetation metadata` <- data.frame(
    survey_id = 1L, Observation_date_year = 2020L, Plot_size = 4,
    Raw_data_identifier = "R1", stringsAsFactors = FALSE)
  res <- mebr:::validate_crossref(.cs_sheets("R1", "R1", others), "D")
  expect_identical(nrow(.cs_flag(res, "UNPROCESSABLE_SHEETS")), 0L)
})

test_that("a timeseries sheet is not reported as left out", {
  # Readings with no Time column: the build leaves it out, and the Critical
  # TS_TIME_MISSING says so, not this note.
  no_time <- .cs_ts("R1")[, names(.cs_ts("R1")) != "Time"]
  # An identifier and a Time-like column but no readings: the assembler
  # packages it as a timeseries, so it is not left out.
  packaged <- data.frame(Raw_data_identifier = "R1", Time_difference = "UTC+1",
                         Note = "x", stringsAsFactors = FALSE)
  expect_identical(mebr:::classify_sheets(list(P = packaged))$timeseries, "P")
  res <- mebr:::validate_crossref(
    .cs_sheets("R1", "R1", list(B = no_time, P = packaged)), "D")
  expect_identical(nrow(.cs_flag(res, "UNPROCESSABLE_SHEETS")), 0L)
})

test_that("a sheet packaged under a role the submitter confirmed is not reported as left out", {
  # The app's Sheets review offers a role for a sheet whose name, in another
  # spelling, is a role name. Once the submitter confirms it, the assembler
  # reads mebr.sheet_reclassify and packages the sheet under that role.
  veg <- data.frame(Survey_id = "S1", Species_name = "Carex nigra",
                    Raw_data_identifier = "R1", stringsAsFactors = FALSE)
  sheets <- .cs_sheets("R1", "R1", list(Vegetation_metadata = veg))

  # Unconfirmed, the assembler leaves it out, and the note says so.
  withr::local_options(mebr.sheet_reclassify = NULL)
  res <- mebr:::validate_crossref(sheets, "D")
  expect_identical(.cs_flag(res, "UNPROCESSABLE_SHEETS")$column,
                   "Vegetation_metadata")

  # Confirmed as Vegetation data, it is packaged, so there is no note.
  withr::local_options(
    mebr.sheet_reclassify = c(Vegetation_metadata = "VEGETATION_DATA"))
  roles <- mebr:::classify_sheets(
    sheets, reclassify = getOption("mebr.sheet_reclassify"))
  expect_identical(roles$veg_data, "Vegetation_metadata")
  res <- mebr:::validate_crossref(sheets, "D")
  expect_identical(nrow(.cs_flag(res, "UNPROCESSABLE_SHEETS")), 0L)
})

test_that("if the measurement-sheet rule fails, no identifier sheet is reported as left out", {
  testthat::local_mocked_bindings(
    .ts_check_sheets = function(sheets) stop("rule broke"), .package = "mebr")
  sheets <- .cs_sheets("R1", "R1", .cs_others("R1")["DOI"])
  res <- suppressMessages(mebr:::validate_crossref(sheets, "D"))
  expect_identical(nrow(.cs_flag(res, "UNPROCESSABLE_SHEETS")), 0L)
  out <- suppressMessages(
    mebr:::validate_crossref_batch(list(D = sheets), verbose = FALSE))
  expect_false("crossref_error" %in% out$D$flags$flag)
})


# ---- end to end: what the check reports --------------------------------------

.cs_fixture <- function() testthat::test_path("fixtures", "ExamplePass.xlsx")

.cs_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("readxl")
  skip_if_not(file.exists(.cs_fixture()))
}

# ExamplePass with `species` written to its Species details sheet (Metadata
# then declares trait data) and with each element of `extra` added as a sheet.
.cs_workbook <- function(species = NULL, extra = list()) {
  fx  <- .cs_fixture()
  md  <- as.data.frame(readxl::read_excel(fx, sheet = "Metadata"))
  dir <- tempfile("cs_in_"); dir.create(dir)
  wb  <- openxlsx::loadWorkbook(fx)
  if (!is.null(species)) {
    openxlsx::writeData(wb, "Species details", species)
    openxlsx::writeData(wb, "Metadata", "YES",
                        startCol = which(names(md) == "Species_trait"),
                        startRow = 2L, colNames = FALSE)
  }
  for (nm in names(extra)) {
    openxlsx::addWorksheet(wb, nm)
    openxlsx::writeData(wb, nm, extra[[nm]])
  }
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"), overwrite = TRUE)
  dir
}

# A validate-only check, as the app's Check button runs it: the verdict and the
# rows of _FLAGS.csv, which is what the app's Findings tab and chips read.
.cs_check <- function(dir) {
  out <- tempfile("cs_out_"); dir.create(out)
  on.exit(unlink(c(dir, out), recursive = TRUE), add = TRUE)
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  f <- list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  fl <- if (length(f)) utils::read.csv(f[[1]], stringsAsFactors = FALSE) else
    data.frame(flag_code = character(0), severity = character(0),
               detail = character(0))
  list(verdict = unname(st$verdicts[1]), flags = fl)
}

.cs_species <- function(id) {
  md <- as.data.frame(readxl::read_excel(.cs_fixture(), sheet = "Metadata"))
  data.frame(Site_id = md$Site_id[1], Species_name = "Carex nigra",
             Species_trait = "Plant height", Species_trait_unit = "cm",
             Species_trait_value = 12.5, Raw_data_identifier = id,
             stringsAsFactors = FALSE)
}

test_that("identifiers on a Species details sheet do not fail the check", {
  .cs_skip()
  r <- .cs_check(.cs_workbook(species = .cs_species("NotInMetadata_1")))
  expect_false("CROSSREF_RDI_NOT_IN_METADATA" %in% r$flags$flag_code)
  expect_false("CROSSREF_RDI_NOT_IN_TIMESERIES" %in% r$flags$flag_code)
  # Packaged as Species details, so not reported as left out either.
  expect_false("UNPROCESSABLE_SHEETS" %in% r$flags$flag_code)
  expect_identical(r$verdict, "PASS")
})

test_that("a DOI sheet with an identifier column is reported as left out", {
  .cs_skip()
  md <- as.data.frame(readxl::read_excel(.cs_fixture(), sheet = "Metadata"))
  doi <- data.frame(Raw_data_identifier = md$Raw_data_identifier,
                    DOI = "10.1000/DATA/1000001", stringsAsFactors = FALSE)
  r <- .cs_check(.cs_workbook(extra = list(DOI = doi)))
  f <- r$flags[r$flags$flag_code == "UNPROCESSABLE_SHEETS", , drop = FALSE]
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "Major")
  expect_identical(f$column, "DOI")
  expect_match(f$detail, "so we left it out: 'DOI' (", fixed = TRUE)
  # A Major note, so the file still passes.
  expect_identical(r$verdict, "PASS")
})

test_that("the glossary's sheets-left-out text opens with the approved sentence and keeps the team line", {
  # Both texts are pinned whole: the opening sentence, and the team line at the
  # end of How to fix.
  g <- mebr:::.FLAG_GLOSSARY$UNPROCESSABLE_SHEETS
  expect_identical(g$description, paste(
    "Only the sheets of the submission template are checked and packaged. Some sheets in",
    "your file are not part of the submission template, so we leave them out. They are not",
    "in the archive the MDB processes, though the copy of your file in the package still has",
    "them. The rest of your data is checked and packaged as usual."))
  expect_identical(g$suggestion, paste(
    "If you do not need a sheet that is left out, there is nothing to do. If it holds data",
    "you want included, put that data into the sheets of the submission template, or",
    "contact the MDB team."))
})
