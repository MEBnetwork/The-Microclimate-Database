# TEMPORAL_RESOLUTION is above 0 and up to 1440 minutes, set in code over the
# template's 0 to 180. The template file is not edited, so its fingerprint in
# test-app.R does not move: the override is applied after parse_schema(), never
# inside it.

tres_template <- function() {
  p <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(p) || !file.exists(p), "columns_v3.xlsx not found")
  mebr:::parse_schema(p)
}

test_that("the template still says 0 to 180; the override says above 0, up to 1440", {
  raw <- tres_template()
  r0 <- raw$rules$METADATA$TEMPORAL_RESOLUTION
  expect_identical(r0$type, "RANGE")
  expect_equal(c(r0$min, r0$max), c(0, 180))
  expect_null(r0$min_exclusive)

  sch <- mebr:::.apply_schema_overrides(raw)
  r <- sch$rules$METADATA$TEMPORAL_RESOLUTION
  expect_equal(c(r$min, r$max), c(0, 1440))
  expect_true(r$min_exclusive)
  expect_identical(r$severity, r0$severity)
  # Idempotent, and no rule moves that is not itself overridden (LICENCE has an
  # override of its own, test-licence.R).
  expect_identical(mebr:::.apply_schema_overrides(sch), sch)
  for (o in mebr:::.SCHEMA_RULE_OVERRIDES) {
    raw$rules[[o$sheet]][[o$column]] <- NULL
    sch$rules[[o$sheet]][[o$column]] <- NULL
  }
  expect_identical(sch, raw)
})

test_that("an override never forces a range onto a column of another type", {
  raw <- tres_template()
  raw$rules$METADATA$TEMPORAL_RESOLUTION$type <- "NUMERIC"
  out <- mebr:::.apply_schema_overrides(raw)
  expect_identical(out$rules$METADATA$TEMPORAL_RESOLUTION,
                   raw$rules$METADATA$TEMPORAL_RESOLUTION)
})

test_that("mdb_explain accepts 1440 and under a minute, flags 0 and 1441", {
  sch <- tres_template()            # as parsed: mdb_explain applies the override
  ex <- function(v) mdb_explain("Metadata", "TEMPORAL_RESOLUTION", v, schema = sch)
  for (v in c("1440", "0.5", "240", "181")) expect_null(ex(v)$code, info = v)
  for (v in c("0", "1441", "-1380")) {
    x <- ex(v)
    expect_identical(x$code, "SCHEMA_RANGE_VIOLATION", info = v)
    expect_false(x$blocks, info = v)
  }
  # The trace states the range the way it is checked.
  expect_true(any(grepl("above 0 and at most 1440", ex("60")$steps$detail,
                        fixed = TRUE)))
  # And with no schema given, the bundled one gets the same override.
  expect_null(mdb_explain("Metadata", "TEMPORAL_RESOLUTION", "1440")$code)
  expect_identical(mdb_explain("Metadata", "TEMPORAL_RESOLUTION", "0")$code,
                   "SCHEMA_RANGE_VIOLATION")
})

test_that("the out-of-range wording reads right for an exclusive lower bound", {
  sch <- mebr:::.apply_schema_overrides(tres_template())
  md <- data.frame(meta_id = 1:5,
                   Temporal_resolution = c("0", "0.5", "240", "1440", "1441"),
                   stringsAsFactors = FALSE)
  res <- mebr:::validate_schema(md, "Metadata", sch)
  det <- res$details[["Temporal_resolution"]]
  expect_identical(sort(as.character(det[["Temporal_resolution"]])),
                   c("0", "1441"))
  expect_identical(unique(det$error),
                   "Values out of range (must be above 0 and at most 1440)")
  fl <- res$flags[res$flags$column == "Temporal_resolution", , drop = FALSE]
  expect_identical(fl$suggestion, "Values must be numeric in (0, 1440]")
  expect_match(fl$description, "out of range (0, 1440]: 0, 1441", fixed = TRUE)

  # An inclusive bound keeps its old wording.
  rule <- list(min = 1, max = 12)
  expect_identical(mebr:::.rule_bounds_words(rule), "between 1 and 12")
  expect_identical(mebr:::.rule_interval(rule), "[1, 12]")
  expect_identical(mebr:::.rule_bounds_words(list(min = 0, max = NA,
                                                  min_exclusive = TRUE)),
                   "above 0")
})

test_that("a run validates with the override: 240 passes, 0 is reported", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  run_with <- function(value) {
    dir <- withr::local_tempdir(.local_envir = parent.frame())
    out <- withr::local_tempdir(.local_envir = parent.frame())
    wb <- openxlsx::loadWorkbook(fx)
    hdr <- names(openxlsx::read.xlsx(wb, "Metadata", rows = 1:2))
    openxlsx::writeData(wb, "Metadata", value,
                        startCol = which(hdr == "Temporal_resolution"),
                        startRow = 2L, colNames = FALSE)
    openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
    utils::capture.output(st <- suppressWarnings(suppressMessages(
      run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
    f <- list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
    fl <- utils::read.csv(f[[1]], stringsAsFactors = FALSE)
    list(state = st,
         tres = fl[grepl("TEMPORAL", toupper(fl$column)), , drop = FALSE])
  }
  honest <- run_with(240)
  expect_identical(nrow(honest$tres), 0L)
  expect_equal(honest$state$schema$rules$METADATA$TEMPORAL_RESOLUTION$max, 1440)

  zero <- run_with(0)
  expect_identical(zero$tres$flag_code, "SCHEMA_RANGE_VIOLATION")
  expect_identical(zero$tres$severity, "Major")
  expect_match(zero$tres$detail, "above 0 and at most 1440", fixed = TRUE)
})
