test_that(".preflight_step_bound is a monotone per-format bound with a measured ceiling", {
  pb <- function(fmt, r) mebr:::.preflight_step_bound(fmt, r)

  # The bound is the measured envelope TIMES a per-format safety factor (so it
  # is a conservative upper bound, not a point prediction).
  fp <- mebr:::.PREFLIGHT_SAFETY[["parquet"]]
  fx <- mebr:::.PREFLIGHT_SAFETY[["xlsx"]]

  # parquet: below the smallest measured file uses the fixed-cost floor, never
  # "beyond"; mid-range picks the smallest threshold at or above the count.
  expect_equal(pb("parquet", 500000)$est_peak_gib, 1.39 * fp)
  expect_false(pb("parquet", 500000)$beyond_measured)
  expect_equal(pb("parquet", 3e6)$est_peak_gib, 4.12 * fp)

  # exactly the measured ceiling is in range; one row past it is beyond.
  expect_equal(pb("parquet", 41894502)$est_peak_gib, 28.25 * fp)
  expect_false(pb("parquet", 41894502)$beyond_measured)
  expect_true(pb("parquet", 41894503)$beyond_measured)
  expect_true(is.na(pb("parquet", 41894503)$est_peak_gib))

  # the factor makes the bound strictly conservative vs the raw envelope.
  expect_gt(pb("parquet", 3e6)$est_peak_gib, 4.12)

  # never decreasing as rows grow.
  bounds <- vapply(c(1e6, 2e6, 4e6, 8e6, 40e6),
                   function(r) pb("parquet", r)$est_peak_gib, numeric(1))
  expect_false(is.unsorted(bounds))

  # xlsx has its own (much lower) envelope, factor, and ceiling.
  expect_equal(pb("xlsx", 200000)$est_peak_gib, 2.08 * fx)
  expect_true(pb("xlsx", 1.1e6)$beyond_measured)

  # unknown format or unknown row count -> NA / NA, never an error.
  expect_true(is.na(pb("csvish", 100)$est_peak_gib))
  expect_true(is.na(pb("parquet", NA_real_)$est_peak_gib))
})

test_that("mdb_preflight_estimate reads the bundled example and gates on a budget", {
  skip_if_not_installed("readxl")
  p <- system.file("extdata", "ExamplePass.xlsx", package = "mebr")
  skip_if(!nzchar(p) || !file.exists(p))

  # No budget -> estimate only, but a real ts_rows + est_peak from a detected sheet.
  e0 <- mdb_preflight_estimate(p, budget_gib = NA_real_)
  expect_s3_class(e0, "mdb_preflight")
  expect_identical(e0$format, "xlsx")
  expect_true(is.finite(e0$ts_rows) && e0$ts_rows > 0)
  expect_gt(length(e0$ts_sheets), 0L)
  expect_true(is.finite(e0$est_peak_gib))
  expect_identical(e0$decision, "estimate_only")

  # Default budget is 32 GiB (the measured deployment floor) -> a gate is applied.
  edef <- mdb_preflight_estimate(p)
  expect_identical(edef$budget_gib, 32)
  expect_identical(edef$decision, "ok")

  # A generous budget clears it; a tiny one warns (est ~0.9 > 0.8 * 0.5).
  expect_identical(mdb_preflight_estimate(p, budget_gib = 32)$decision, "ok")
  expect_identical(mdb_preflight_estimate(p, budget_gib = 0.5)$decision, "warn")

  # print method returns its argument invisibly and mentions the verdict.
  expect_output(print(e0), "Pre-flight estimate")

  expect_error(mdb_preflight_estimate(tempfile(fileext = ".xlsx")), "not found")
})
