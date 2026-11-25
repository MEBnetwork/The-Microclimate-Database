# The value check (.ts_value_conflicts) spans all timeseries sheets of a
# dataset. This prevents a timeseries given twice, as two sheets with two
# values, from being packaged with every timestamp twice and no finding, as
# would happen if each sheet were scanned on its own.

test_that("a reading given on two timeseries sheets with two values is a conflict", {
  ts <- .ex_sheet("Raw time series data")
  ts2 <- ts; ts2$clim_ts_values <- ts2$clim_ts_values + 1
  sheets <- list(Metadata = .ex_sheet("Metadata"), A = ts, B = ts2)
  conf <- .ts_value_conflicts(sheets)
  # Scanned one sheet at a time, there was none.
  expect_identical(nrow(.ts_value_conflicts_one_sheet(ts)), 0L)
  expect_identical(nrow(conf), 24L)
  expect_identical(unique(conf$rdi), "DemoPlot1_Temperature")
  expect_true(all(abs(conf$spread - 1) < 1e-9))
  # The example the finding quotes holds both values.
  expect_identical(.tcs_sample_for_row(conf[1, ], sheets), "11, 12")
  # A logger split over two sheets with no reading in common is no conflict, and
  # one sheet is scanned as before.
  late <- ts2; late$Year <- late$Year + 1
  expect_identical(nrow(.ts_value_conflicts(list(A = ts, B = late))), 0L)
  expect_identical(.ts_value_conflicts(list(A = ts2)), .ts_value_conflicts_one_sheet(ts2))
})

