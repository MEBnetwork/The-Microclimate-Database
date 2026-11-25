# The app's browser tab name, its Beta tag and the running caption.

test_that("the browser tab is named the app, nothing else", {
  skip_if_not_installed("bslib")
  head <- paste(as.character(htmltools::renderTags(app_ui())$head), collapse = " ")
  titles <- regmatches(head, gregexpr("<title>[^<]*</title>", head))[[1]]
  # With the beta tag after the title, set off by a middle dot.
  expect_identical(titles, "<title>MDB submission check · Beta</title>")
})

test_that("the header carries a small Beta tag right after the title", {
  skip_if_not_installed("bslib")
  page <- paste(as.character(app_ui()), collapse = " ")
  expect_match(page, paste0("<span class=\"meb-title\">MDB submission check</span>",
                            "[[:space:]]*<span class=\"meb-beta\">Beta</span>"))
  # Once, and styled as a pill.
  expect_identical(lengths(regmatches(page, gregexpr("class=\"meb-beta\"", page))), 1L)
  expect_match(page, ".meb-beta{", fixed = TRUE)
})

test_that("the running caption names every check step in plain words", {
  expect_identical(.app_validate_label("  [validate] translate_errors"),
                   "writing up the findings")
  expect_identical(.app_validate_label(
    "  [validate] verdict tally: PASS=1 FAIL=0 REJECTED=0 UNKNOWN=0"), "the verdict")
  expect_identical(.app_validate_label("[validate] something new"), "checking your data")
  # Every marker the pipeline writes has its own words, so none is shown raw.
  phases <- test_path("..", "..", "R", "phases.R")
  skip_if_not(file.exists(phases), "package source not available")
  src <- readLines(phases, warn = FALSE)
  marks <- regmatches(src, regexpr("\\[validate\\] [^\"%]+", src))
  marks <- unique(trimws(sub("^\\[validate\\] ", "", marks)))
  marks <- marks[!startsWith(marks, "verdict tally")]
  expect_gt(length(marks), 15L)
  for (m in marks)
    expect_false(identical(.app_validate_label(paste("[validate]", m)), "checking your data"),
                 info = m)
})
