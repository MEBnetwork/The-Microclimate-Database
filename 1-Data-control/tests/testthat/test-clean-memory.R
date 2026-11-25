# Memory is released between the heavy steps of the clean phase. R collects the
# vectors a step has finished with only when its own threshold is reached, and
# it knows nothing of the container's memory limit. A gc() after the quality
# diagnostics, the cadence probe and the collapse, and at the end of the phase,
# keeps the heap at what is still in use. This prevents the garbage of those
# steps from staying in the heap while the later steps allocate on top of it,
# e.g., on a file of 84 million rows. The rows and the findings do not change.

test_that("phase_clean releases memory after the quality diagnostics, the probe, the collapse and at its end", {
  src <- deparse(body(mebr:::phase_clean), width.cutoff = 500L)
  at <- function(txt) {
    i <- grep(txt, src, fixed = TRUE)
    expect_gte(length(i), 1L)
    i[1]
  }
  gcs <- grep("gc()", src, fixed = TRUE)
  marks <- c(at("validate_quality_batch(norm)"), at("cadence_probe_batch(norm"),
             at("collapse_duplicate_timeseries_rows_batch(norm$data)"),
             at("ts_conflict_step_batch(norm$data"), length(src))
  # Each step is followed by a release before the next step starts.
  for (k in seq_len(length(marks) - 1L))
    expect_true(any(gcs > marks[k] & gcs < marks[k + 1L]),
                info = paste("no gc() after", src[marks[k]]))
  # The diagnostics' result is only logged, so it is not kept alive.
  expect_true(any(grepl("rm(quality_results)", src, fixed = TRUE)))
})

test_that("the clean phase still runs to the end and keeps its findings after the releases", {
  skip_on_cran()
  # The releases are plain gc() calls, but rm() of a name a later line reads would
  # break the phase: run it, from the load, on the small passing fixture.
  f   <- test_path("fixtures", "ExamplePass.xlsx")
  out <- tempfile("mebr_mem_"); dir.create(out)
  cfg <- mdb_config(f, out, reference_year = 2026L, validate_only = TRUE)
  st  <- suppressWarnings(suppressMessages(run_pipeline(cfg)))
  expect_equal(unname(st$verdicts), "PASS")
  expect_true(!is.null(st$cadence_results))
})
