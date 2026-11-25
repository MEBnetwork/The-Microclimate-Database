# Facts about how the pipeline behaves that other parts of the package rely on.
# Each one is pinned to the code, so a change that breaks an assumption fails the
# suite instead of going unnoticed.

test_that("the pipeline stages all exist", {
  for (f in c("load_files", "clean_ghosts", "strip_instruction_rows",
              "normalise_na_sentinels_batch", "canonicalise_levels",
              "canonicalise_special_columns", "default_sensor_shielding_batch",
              "validate_schema", "translate_errors", "build_error_table",
              "bexis_eval"))
    expect_true(exists(f, envir = asNamespace("mebr")), info = f)
  for (o in c(".LEVEL_ALIASES", ".PRE_VALIDATION_REWRITES", ".NA_SENTINELS",
              ".SYNTHETIC_SCHEMA_FLAGS"))
    expect_true(exists(o, envir = asNamespace("mebr")), info = o)
})

test_that("literal NA is still a sentinel, and Namibia is still the exception", {
  # '"NA" becomes a real NA in CLEAN and never reaches the vocabulary check.
  # Except in COUNTRY_CODE, where bare "NA" is Namibia.'
  expect_true("NA" %in% mebr:::.NA_SENTINELS)
  d <- data.frame(SENSOR_SHIELDING = "NA", COUNTRY_CODE = "NA",
                  stringsAsFactors = FALSE)
  out <- mebr:::normalise_na_sentinels_one(d, "DS", "Metadata")
  expect_true(is.na(out$SENSOR_SHIELDING))
  expect_identical(out$COUNTRY_CODE, "NA")     # Namibia survives
})

test_that("the aliases the level canonicaliser depends on still fire", {
  a <- mebr:::.LEVEL_ALIASES
  expect_true("SHIELD"      %in% a$YES)
  expect_true("NO_SHIELD"   %in% a$NO)
  expect_true("ACKNOWLEDGE" %in% a$ACKNOWLEDGEMENT)
  expect_true("RH"          %in% a$RELATIVE_HUMIDITY)
})

test_that("per-column findings still reach METADATA and PEOPLE only", {
  # The claim that most affects what anyone is told. If the report ever covers
  # the vegetation sheets, this has to change with it.
  src <- readLines(testthat::test_path("..", "..", "R", "translate_errors.R"),
                   warn = FALSE)
  expect_true(any(grepl('for \\(sheet in c\\("METADATA", "PEOPLE"\\)\\)', src)))
  # ... while whole-sheet findings reach any sheet.
  expect_true("SCHEMA_HEADERLESS_SHEET" %in% mebr:::.SYNTHETIC_SCHEMA_FLAGS)
  expect_false("schema_missing_col" %in% mebr:::.SYNTHETIC_SCHEMA_FLAGS)
})

test_that("only CRITICAL blocks a submission", {
  empty <- list(MISSING = character(0), ERRORS = list())
  pass  <- list(METADATA = list(Critical = empty, Major = empty, Minor = empty))
  expect_false(mebr:::bexis_eval(pass))
  major <- pass; major$METADATA$Major$MISSING <- "SOMETHING"
  expect_false(mebr:::bexis_eval(major))       # MAJOR does not block
  crit <- pass; crit$METADATA$Critical$MISSING <- "SOMETHING"
  expect_true(mebr:::bexis_eval(crit))
})

test_that("clean runs sentinels before aliases before the shielding default", {
  # The order is the whole point, so pin it rather than trust the comments.
  ph <- readLines(testthat::test_path("..", "..", "R", "phases.R"), warn = FALSE)
  step <- function(pat) grep(pat, ph)[1]
  expect_lt(step('\\[clean\\] NA sentinels'), step('\\[clean\\] canonicalise values'))
  expect_lt(step('\\[clean\\] canonicalise values'),
            step('\\[clean\\] default sensor shielding'))
  expect_lt(step('\\[clean\\] default sensor shielding'), step('PHASE: VALIDATE'))
})

test_that("a resume refuses only the clean-stage answers", {
  expect_true(is.function(mebr:::run_revalidate))
  expect_true(is.function(mebr:::run_build))
  # The two options below are read during the build, not before it.
  expect_match(readLines(test_path("..", "..", "R", "assemble_bexis.R"), warn = FALSE),
               "mebr.sheet_reclassify", all = FALSE, fixed = TRUE)
  expect_match(readLines(test_path("..", "..", "R", "export_bexis.R"), warn = FALSE),
               "mebr.geo_review_as_submitted", all = FALSE, fixed = TRUE)
  dir <- withr::local_tempdir()
  file.copy(test_path("fixtures", "ExamplePass.xlsx"), file.path(dir, "ExamplePass.xlsx"))
  out <- withr::local_tempdir()
  base <- mdb_config(dir, out, validate_only = TRUE)
  before <- mebr:::.mdb_resume_inputs(base)

  # An answer applied after clean is resumable; the geolocation ones, which
  # rewrite coordinates inside clean, are not.
  for (after_clean in list(list(sheet_drop = "Species details"),
                           list(sensor_height_convert = "all_m"),
                           list(sheet_reclassify = c("Vegetation data" = "VEGETATION_METADATA")))) {
    cfg <- do.call(mdb_config, c(list(dir, out, validate_only = TRUE), after_clean))
    expect_true(mebr:::.mdb_check_clean_inputs(before, cfg))
  }
  for (in_clean in list(list(geo_apply_swap = TRUE),
                        list(geo_apply_crs4326 = TRUE),
                        list(geo_apply_decimal_restore = TRUE),
                        list(geo_review_as_submitted = TRUE))) {
    cfg <- do.call(mdb_config, c(list(dir, out, validate_only = TRUE), in_clean))
    expect_error(mebr:::.mdb_check_clean_inputs(before, cfg),
                 class = "mebr_cannot_resume")
  }
})

test_that("every caller that parses the schema applies the code-side overrides", {
  # The rules a run validates with are parse_schema() followed by
  # .apply_schema_overrides(). A caller that forgets the second step validates
  # against the template's old rule (TEMPORAL_RESOLUTION 0 to 180) in silence.
  expect_true(is.function(mebr:::.apply_schema_overrides))
  dir <- testthat::test_path("..", "..", "R")
  skip_if(!dir.exists(dir), "package sources not available")
  for (f in setdiff(list.files(dir, "[.][Rr]$", full.names = TRUE),
                    file.path(dir, "validate_schema.R"))) {
    code <- sub("#.*$", "", readLines(f, warn = FALSE))
    if (any(grepl("parse_schema(", code, fixed = TRUE)))
      expect_true(any(grepl(".apply_schema_overrides(", code, fixed = TRUE)),
                  info = basename(f))
  }
})

test_that("the three columns another check takes over still are taken over", {
  # LICENCE belongs to validate_licence (checked_by), the rows of SENSOR_HEIGHT
  # whose measurement needs a height to validate_microclimate (rows_checked_by),
  # and the above-ground temperature and humidity rows with no SENSOR_SHIELDING
  # to validate_sensor_shielding (rows_checked_by, the column standing aside only
  # when every row is handed over), so none gets the schema's own findings there.
  sch <- mebr:::.apply_schema_overrides(mebr:::parse_schema(
    system.file("extdata", "columns_v3.xlsx", package = "mebr")))
  expect_identical(sch$rules$METADATA$LICENCE$checked_by, "validate_licence")
  expect_identical(sch$rules$METADATA$SENSOR_HEIGHT$rows_checked_by,
                   "validate_microclimate")
  expect_identical(sch$rules$METADATA$SENSOR_SHIELDING$rows_checked_by,
                   "validate_sensor_shielding")
  expect_identical(sch$rules$METADATA$SENSOR_SHIELDING$column_stands_aside,
                   "every_row")
  expect_length(mebr:::.HEIGHT_REQUIRED_MEASUREMENTS, 11L)
})

test_that("the outline functions and the one place for the send instruction exist", {
  # Country outlines come only from get_country_sf() and get_country_sf_buffered(),
  # a check that errored is "could not be run" (.geo_checks_not_run), and the send
  # instruction is .mdb_send_it().
  for (f in c("get_country_sf", "get_country_sf_buffered", ".geo_checks_not_run",
              ".mdb_send_it"))
    expect_true(exists(f, envir = asNamespace("mebr")), info = f)
  expect_true(file.exists(testthat::test_path("test-send-instruction.R")))
})

test_that("the Review tab's DOI question is a gate before the Major findings gate, and applies nothing", {
  # An answer that changes nothing is held on rv, reaches the report only through
  # submitter_confirmations, and has no mdb_config key. The DOI question is that
  # kind: a PASS-branch gate before the Major findings gate, never counted among
  # the Critical questions, with its own record topic and PDF block.
  for (f in c(".app_doi_gate_open", "detect_dataset_dois", ".doi_cut", ".doi_cut_all", ".doi_pdf_block",
              ".app_answerable_topics", ".app_n_answerable_questions",
              ".app_build_gate_open", ".app_submitter_confirmations"))
    expect_true(exists(f, envir = asNamespace("mebr")), info = f)
  src <- readLines(testthat::test_path("..", "..", "R", "app_server.R"), warn = FALSE)
  gate <- grep(".app_build_gate_open <- function", src, fixed = TRUE)
  body <- paste(src[gate:(gate + 40L)], collapse = " ")
  expect_lt(regexpr(".app_doi_gate_open", body, fixed = TRUE)[[1]],
            regexpr(".app_major_gate_open", body, fixed = TRUE)[[1]])
  # No mdb_config key, and nothing for a resumed build to refuse.
  expect_false(any(grepl("doi", names(formals(mebr::mdb_config)), ignore.case = TRUE)))
  expect_false(any(grepl("doi", names(mebr:::.MDB_RESUME_LABELS), ignore.case = TRUE)))
  # Not an applied decision: the answer is held like the sensor-height unit.
  expect_false(any(grepl("doi_(answer|which)", mebr:::.APP_DECISION_FIELDS)))
  expect_true("doi_detection" %in% mebr:::.APP_STATE_SNAPSHOT_FIELDS)
  # Never counted among the Critical questions.
  expect_false(any(grepl("doi", c(deparse(body(mebr:::.app_n_answerable_questions)),
                                  deparse(body(mebr:::.app_answerable_topics))),
                         ignore.case = TRUE)))
})
