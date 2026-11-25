# Sheet types ticked at more than one Apply. Each re-check applies the whole map
# of sheet types to the data as cleaned, so the sheets of a later Apply are
# added to the earlier ones (.app_merge_reclassify), the newer answer winning
# for a sheet in both. Otherwise, an Apply that ticked a second sheet-type card
# would replace the map of the first, and the first sheet would go back to its
# old type.

skip_if_not_installed("shiny")

test_that("the sheet types of a later Apply are added to the earlier ones", {
  merge_map <- mebr:::.app_merge_reclassify
  a <- c(Sheet1 = "METADATA")
  b <- c(Sheet2 = "PEOPLE")
  m <- merge_map(a, b)
  expect_identical(m, c(Sheet1 = "METADATA", Sheet2 = "PEOPLE"))
  # Nothing before, or nothing new.
  expect_identical(merge_map(NULL, b), b)
  expect_identical(merge_map(a, NULL), a)
  expect_null(merge_map(NULL, NULL))
  # The newer answer wins for the same sheet.
  m2 <- merge_map(m, c(Sheet1 = "SPECIES_DETAILS"))
  expect_identical(m2[["Sheet1"]], "SPECIES_DETAILS")
  expect_identical(m2[["Sheet2"]], "PEOPLE")
  expect_length(m2, 2L)
  # The pairs ticked as switched ride along, in both maps.
  sw1 <- c(S1 = "PEOPLE", S2 = "METADATA"); attr(sw1, "switched") <- list(c("S1", "S2"))
  sw2 <- c(S3 = "SPECIES_DETAILS", S4 = "VEGETATION_DATA")
  attr(sw2, "switched") <- list(c("S3", "S4"))
  both <- merge_map(sw1, sw2)
  expect_identical(names(both), c("S1", "S2", "S3", "S4"))
  expect_identical(attr(both, "switched"), list(c("S1", "S2"), c("S3", "S4")))
  # An earlier pair with a sheet answered again is no longer that switch.
  again <- merge_map(sw1, c(S1 = "VEGETATION_DATA"))
  expect_identical(again[["S1"]], "VEGETATION_DATA")
  expect_null(attr(again, "switched"))
  # And the record reads the merged map: the pair as the one switch, the other
  # sheets as their own answers.
  rv <- list(verdicts = c(DS = "FAIL"))
  rec <- mebr:::.app_submitter_confirmations(rv, function(id) NULL, record_geo = FALSE,
                                             sheet_reclassify = merge_map(sw1, b))
  expect_identical(vapply(rec, `[[`, "", "answer"), c("Switch the two sheets", "Yes"))
})

# Two sheet-type questions asked one Apply apart. The five sheet roles leave no
# file in which the pipeline itself finds two independent ones, so the questions
# are put on the Review tab as the check would (rv$sheet_detections) over a real
# upload, and everything after the click is the real app: the Apply, the worker's
# re-check, the record and the step back.
.mislabel <- function(sheet, detected, named = "VEGETATION_DATA")
  list(case = "mislabel", sheet = sheet, named = named, detected = detected)

test_that("two sheet types ticked at two Applies both stay applied; a step back undoes the last (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- .wb(withr::local_tempdir(), id = "TwoMislabels")
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "TwoMislabels.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    rv$sheet_detections <- list(.mislabel("Sheet1", "PEOPLE"), .mislabel("Sheet2", "METADATA"))
    session$flushReact()
    got$titles0 <- .app_review_open_titles(rv, ans)

    # The first card ticked and applied; the second left unticked.
    session$setInputs(verify_stage_1 = TRUE)
    session$setInputs(verify_apply = 1)
    got$map1 <- rv$sheet_reclassify
    pump_until(session, function() !is.null(rv$proc), max_real_secs = 30)
    got$rechecked1 <- pump_until(session, function() run_finished(rv))
    got$conf1 <- Filter(function(x) identical(x$topic, "Sheet types"), rv$confirmations)

    # The other one asked about at the re-check and applied at the second Apply:
    # the first stays applied.
    rv$sheet_detections <- list(.mislabel("Sheet2", "METADATA"))
    session$flushReact()
    session$setInputs(verify_stage_1 = TRUE)
    session$setInputs(verify_apply = 2)
    got$map2 <- rv$sheet_reclassify
    pump_until(session, function() !is.null(rv$proc), max_real_secs = 30)
    got$rechecked2 <- pump_until(session, function() run_finished(rv))
    got$map2_after <- rv$sheet_reclassify
    got$conf2 <- Filter(function(x) identical(x$topic, "Sheet types"), rv$confirmations)

    # Back: the second Apply is undone, the first stays.
    session$setInputs(verify_step_back = 1)
    session$setInputs(confirm_step_back = 1)
    got$map3 <- rv$sheet_reclassify
    got$conf3 <- Filter(function(x) identical(x$topic, "Sheet types"), rv$confirmations)
  })
  expect_true(got$checked)
  # One title for the sheet types, whatever their number.
  expect_identical(sum(got$titles0 == "Confirm your sheet types"), 1L)
  expect_identical(got$map1, c(Sheet1 = "PEOPLE"))
  expect_true(got$rechecked1)
  expect_length(got$conf1, 1L)
  expect_identical(got$map2, c(Sheet1 = "PEOPLE", Sheet2 = "METADATA"))
  expect_true(got$rechecked2)
  # Still both after the second re-check, which applies the whole map.
  expect_identical(got$map2_after, c(Sheet1 = "PEOPLE", Sheet2 = "METADATA"))
  expect_identical(vapply(got$conf2, `[[`, "", "subject"), c("Sheet1", "Sheet2"))
  # A step back restores the map as the first Apply left it.
  expect_identical(got$map3, c(Sheet1 = "PEOPLE"))
  expect_length(got$conf3, 1L)
})

# The same for the duplicate sheets removed: a sheet removed at one Apply has no
# card at the next, so the removal set keeps the earlier removals. Otherwise, a
# set holding only that step's ticks would bring the sheet back.
test_that("duplicate sheets removed at two Applies both stay removed (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  md <- .ex_sheet("Metadata")
  fx <- .wb(withr::local_tempdir(), id = "TwoCopies",
            set = list(`Metadata (2)` = md, `Metadata (3)` = md))
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "TwoCopies.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    rv$sheet_detections <- list(list(case = "duplicate", sheet = "Metadata (2)"),
                                list(case = "duplicate", sheet = "Metadata (3)"))
    session$flushReact()
    session$setInputs(verify_drop_1 = TRUE)
    session$setInputs(verify_apply = 1)
    got$drop1 <- rv$sheet_drop
    pump_until(session, function() !is.null(rv$proc), max_real_secs = 30)
    got$rechecked1 <- pump_until(session, function() run_finished(rv))
    # The other copy asked about at the re-check and removed at the second Apply.
    rv$sheet_detections <- list(list(case = "duplicate", sheet = "Metadata (3)"))
    session$flushReact()
    session$setInputs(verify_drop_1 = TRUE)
    session$setInputs(verify_apply = 2)
    got$drop2 <- rv$sheet_drop
  })
  expect_true(got$checked)
  expect_identical(got$drop1, "Metadata (2)")
  expect_true(got$rechecked1)
  expect_identical(got$drop2, c("Metadata (2)", "Metadata (3)"))
})
