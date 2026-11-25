# Guards for the two ways the column-projected parquet reader could fail
# silently. Neither would produce a wrong answer, which is precisely why they
# need tests: a wrong answer announces itself, and these would not.

test_that("the projected reader restores Arrow's global state after a normal read", {
  skip_if_not_installed("arrow")

  # .load_parquet_projected sets arrow.use_threads = FALSE and pins cpu_count to
  # 1 for the duration of the read - it has to, because a parallel scan
  # interleaves rows and this pipeline is not order-blind. Both are GLOBAL to
  # the R process and are restored via on.exit.
  #
  # If that restoration ever broke, nothing would error: every later operation
  # in the process would just silently run single-threaded, including report
  # rendering, which has its own parallel workers.
  before_cpu <- arrow::cpu_count()
  before_opt <- getOption("arrow.use_threads")

  p <- tempfile(fileext = ".parquet")
  arrow::write_parquet(
    data.frame(SheetName = rep("S1", 3), v = c("a", "b", "c"),
               stringsAsFactors = FALSE), p)
  invisible(mebr:::.load_parquet_projected(p))

  expect_identical(arrow::cpu_count(), before_cpu)
  expect_identical(getOption("arrow.use_threads"), before_opt)
})

test_that("the projected reader restores Arrow's global state after an ERROR", {
  skip_if_not_installed("arrow")

  # The error path is the one that matters and the one no ordinary run
  # exercises. on.exit is registered before open_dataset() precisely so a
  # failure there still unwinds the thread settings; this asserts it, rather
  # than trusting the ordering to survive a future edit.
  before_cpu <- arrow::cpu_count()
  before_opt <- getOption("arrow.use_threads")

  missing <- file.path(tempdir(), "definitely-not-here-9f2a.parquet")
  expect_error(mebr:::.load_parquet_projected(missing))

  expect_identical(arrow::cpu_count(), before_cpu)
  expect_identical(getOption("arrow.use_threads"), before_opt)
})

test_that(".parquet_live_cols pushes the null-count down instead of falling back", {
  skip_if_not_installed("arrow")

  # .parquet_live_cols wraps its aggregate in tryCatch and, on failure, returns
  # every column with only a message(). That is the right fallback - it degrades
  # to reading all columns rather than to a wrong answer - but it means a broken
  # pushdown looks exactly like a working one from the outside, except slower
  # and far heavier. This test checks that the pushdown runs without falling
  # back.
  p <- tempfile(fileext = ".parquet")
  df <- data.frame(
    SheetName = c("S1", "S1", "S2", "S2"),
    live_both = c("a", "b", "c", "d"),
    only_s2   = c(NA, NA, "x", "y"),
    dead_1    = rep(NA_character_, 4),
    dead_2    = rep(NA_character_, 4),
    stringsAsFactors = FALSE)
  arrow::write_parquet(df, p)

  ds <- arrow::open_dataset(p)
  msgs <- character(0)
  live <- withCallingHandlers(
    mebr:::.parquet_live_cols(ds, "S1"),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })

  expect_false(any(grepl("pushdown unavailable", msgs, fixed = TRUE)))
  # S1 has SheetName and live_both; only_s2 and both dead columns are null there.
  expect_setequal(live, c("SheetName", "live_both"))
  expect_lt(length(live), length(names(ds)))
})
