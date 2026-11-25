# The licence question shows what the file gives on every Metadata row, with the
# people linked to those rows.

md <- function(lic, meta_id = seq_along(lic))
  data.frame(meta_id = meta_id, Raw_data_identifier = paste0("L", seq_along(lic)),
             Licence = lic, stringsAsFactors = FALSE)
people <- data.frame(
  Firstname = c("FirstnameA", "FirstnameB", NA), Middlename_initials = c("X.", NA, NA),
  Lastname = c("LastnameA", "LastnameB", NA), Coauthor_name = c(NA, NA, "J. Coauthor"),
  meta_id = c("1 - 2", "2", "3"), Status_timeseries = c("Owner/Contact", "Co-author", NA),
  stringsAsFactors = FALSE)

test_that("rows are grouped by licence and people, with meta_id ranges", {
  ov <- .licence_overview(md(c("CC-BY", NA, NA, NA)), people)
  expect_identical(names(ov), c("Licence in your file", "Metadata rows (meta_id)",
                                "People linked to these rows (role)"))
  expect_identical(ov[[1]], c("CC-BY", "(none given)", "(none given)", "(none given)"))
  expect_identical(ov[[2]], c("1", "2", "3", "4"))
  expect_identical(ov[[3]], c("FirstnameA X. LastnameA (Owner/Contact)",
                              "FirstnameA X. LastnameA (Owner/Contact); FirstnameB LastnameB (Co-author)",
                              "J. Coauthor", "No one linked"))
  same <- .licence_overview(md(c(NA, NA, "CC0")), people[c(1, 1), ])
  expect_identical(same[[2]][1], "1-2")
})

test_that("without a usable meta_id it counts rows, and without People it says so", {
  ov <- .licence_overview(md(c("CC-BY", "x"), meta_id = c("a", "b")), NULL)
  # As Excel numbers them, the row with the column names being row 1 (row
  # numbers must be unambiguous), so the first row is 2.
  expect_identical(names(ov)[2], "Metadata rows (Excel row numbers)")
  expect_identical(ov[[2]], c("2", "3"))
  expect_identical(ov[[3]], c("No one linked", "No one linked"))
})

test_that("the first question carries the overview and the card shows it", {
  res <- validate_licence(md(c("CC-BY", NA)), people_df = people)
  expect_length(res$detections, 1L)
  ov <- res$detections[[1]]$overview
  expect_identical(ov[[1]], c("CC-BY", "(none given)"))
  h <- paste(as.character(.app_verify_card_licence(res$detections[[1]], 1L)), collapse = " ")
  expect_match(h, "The licence on each of your Metadata rows, as you submitted it:", fixed = TRUE)
  expect_match(h, "FirstnameA X. LastnameA (Owner/Contact)", fixed = TRUE)
  # A question without one renders as before.
  d <- res$detections[[1]]; d$overview <- NULL
  expect_false(grepl("each of your Metadata rows",
                     paste(as.character(.app_verify_card_licence(d, 1L)), collapse = " ")))
})

test_that("the batch hands the People sheet over", {
  out <- validate_licence_batch(list(ds = list(METADATA = md(c(NA, "CC0")),
                                               PEOPLE = people)))
  expect_identical(out$detections$ds[[1]]$overview[[3]][1], "FirstnameA X. LastnameA (Owner/Contact)")
})
