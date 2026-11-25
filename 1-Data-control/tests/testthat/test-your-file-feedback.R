# The Your file tab test: the rows and columns the checks record.
#
#   * The location findings name their columns, as the file writes them, in one record
#     per site: "Latitude, Longitude" (and the country code column for a site outside
#     its country); the range violation takes the card's severity; the records sit on
#     the sheet the checks read, whatever its case.
#   * Three findings about specific rows now record them: the simple latitude/longitude
#     swap (the rows with a latitude beyond 90), the Metadata rows that share a
#     Raw_data_identifier, and the rows whose SENSOR_SHIELDING_TYPE was rewritten.
#   * A card finds its rows: the location cards (column "Latitude/Longitude") and the
#     few cards that sit under another sheet than their rows.
#
# What the tab does with them is in test-your-file.R.

skip_if_not_installed("shiny")

pr_row_fb <- function(row, column, code, severity, detail = "d", sheet = "Metadata") {
  data.frame(identifier = "DS", sheet = sheet, row = as.integer(row), column = column,
             flag_code = code, severity = severity, detail = detail, stringsAsFactors = FALSE)
}

# ---- the location findings ---------------------------------------------------------

fb_geo <- function(range = NULL, swap = NULL, country = NULL, outliers = NULL,
                   cols = c(lat = "Latitude", lon = "Longitude", cc = "Country_code"),
                   sheet = "Metadata", post = NULL) {
  g <- list()
  if (!is.null(range)) g$range <- range
  if (!is.null(swap)) g$latlon_swap <- swap
  if (!is.null(country)) g$country_match <- country
  if (!is.null(outliers)) g$spatial_outliers <- outliers
  if (!is.null(post)) g$post_swap <- post
  structure(g, data_sheet = sheet, loc_cols = cols)
}
fb_range <- function(lat = integer(0), lon = integer(0), zero = integer(0)) {
  issues <- list()
  if (length(lat) || length(lon))
    issues$out_of_range <- list(lat_rows = lat, lon_rows = lon, message = "coordinates outside the range")
  if (length(zero)) issues$zero_zero <- list(rows = zero, message = "(0, 0)")
  list(check = "range", status = "flag", issues = issues)
}

test_that("a location record names the columns the file has, joined, one record per site", {
  g <- fb_geo(range = fb_range(lat = 2L), cols = c(lat = "latitude", lon = "Lon", cc = "Country"),
              country = list(status = "flag", outside_rows = c(3L, 5L)),
              outliers = list(status = "flag", issues = list(outliers = list(rows = 4L, n_sites = 1L, message = "far"))))
  pr <- mebr:::.geo_to_per_row("DS", g)
  col <- function(code) unique(pr$column[pr$flag_code == code & !is.na(pr$row)])
  expect_identical(col("GEO_RANGE_VIOLATION"), "latitude, Lon")
  expect_identical(col("GEO_SPATIAL_OUTLIER"), "latitude, Lon")
  # A site outside its country names the country code column too.
  expect_identical(col("GEO_COUNTRY_MISMATCH"), "latitude, Lon, Country")
  expect_identical(sum(pr$flag_code == "GEO_COUNTRY_MISMATCH"), 2L)
  # The finding of the whole sheet keeps what it had.
  g2 <- fb_geo(swap = list(status = "pass"))
  g2$crs_plausibility <- list(status = "flag", issues = list(mismatch = list(severity = "MAJOR", message = "m")))
  crs <- mebr:::.geo_to_per_row("DS", g2)
  expect_identical(crs$column, "Latitude/Longitude")
  expect_true(is.na(crs$row))
  # Records without the attribute (results kept by an older run) use the template\'s names.
  g3 <- g; attr(g3, "loc_cols") <- NULL
  expect_identical(unique(mebr:::.geo_to_per_row("DS", g3)$column[mebr:::.geo_to_per_row("DS", g3)$flag_code == "GEO_COUNTRY_MISMATCH"]),
                   "Latitude, Longitude, Country_code")
  # A sheet without a country code column names the two coordinate columns.
  g4 <- fb_geo(country = list(status = "flag", outside_rows = 1L), cols = c(lat = "Latitude", lon = "Longitude", cc = NA))
  expect_identical(mebr:::.geo_to_per_row("DS", g4)$column, "Latitude, Longitude")
})

test_that("the records sit on the sheet the checks read, under the name it has", {
  for (nm in c("Metadata", "METADATA", "metadata", "Site data")) {
    pr <- mebr:::.geo_to_per_row("DS", fb_geo(range = fb_range(lat = 1L), sheet = nm))
    expect_identical(unique(pr$sheet), nm)
  }
  # Without the attribute: Metadata, as before.
  g <- fb_geo(range = fb_range(lat = 1L)); attr(g, "data_sheet") <- NULL
  expect_identical(unique(mebr:::.geo_to_per_row("DS", g)$sheet), "Metadata")
})

test_that("the range violation has the card\'s severity: Critical for a latitude or a (0, 0) site, Major for a longitude alone", {
  sev <- function(...) unique(mebr:::.geo_to_per_row("DS", fb_geo(range = fb_range(...)))$severity)
  expect_identical(sev(lat = 2L), "CRITICAL")
  expect_identical(sev(zero = 3L), "CRITICAL")
  expect_identical(sev(lat = 2L, lon = 4L), "CRITICAL")          # the card is one finding, Critical
  expect_identical(sev(lon = 4L), "MAJOR")
  # It is the severity .route_geo_flags gives the card.
  for (a in list(list(lat = 2L), list(zero = 3L), list(lon = 4L), list(lat = 2L, lon = 4L))) {
    g <- fb_geo(range = do.call(fb_range, a))
    card <- mebr:::.route_geo_flags(list(), g)$METADATA
    lvl <- c("Critical", "Major")[c(length(card$Critical$ERRORS) > 0L, length(card$Major$ERRORS) > 0L)]
    expect_identical(toupper(lvl), unique(mebr:::.geo_to_per_row("DS", g)$severity))
  }
})

test_that("a card finds its rows whatever its column: the location cards are written 'Latitude/Longitude'", {
  pr <- rbind(
    mebr:::.geo_to_per_row("DS", fb_geo(range = fb_range(lat = 2L), country = list(status = "flag", outside_rows = c(1L, 3L)))),
    mebr:::.geo_to_per_row("DS", fb_geo(outliers = list(status = "flag", issues = list(outliers = list(rows = 4L, n_sites = 1L, message = "far"))))))
  pr <- pr[!is.na(pr$row), ]
  df <- data.frame(meta_id = as.character(1:4), Latitude = c("1", "95.5", "3", "4"),
                   Longitude = c("1", "2", "3", "4"), Country_code = c("BE", "BE", "NL", "BE"), stringsAsFactors = FALSE)
  st <- list(norm_orig = list(DS = list(Metadata = df)), paths = character(0))
  yf <- mebr:::.yf_payload(st, "DS", pr = pr)
  rows <- function(code, severity) sort(unique(mebr:::.yf_card_findings(yf, "METADATA", code, "Latitude/Longitude", severity)$row))
  expect_identical(rows("GEO_RANGE_VIOLATION", "Critical"), 2L)
  expect_identical(rows("GEO_COUNTRY_MISMATCH", "Major"), c(1L, 3L))
  expect_identical(rows("GEO_SPATIAL_OUTLIER", "Minor"), 4L)
  # A Major range card does not take the Critical records.
  expect_identical(rows("GEO_RANGE_VIOLATION", "Major"), integer(0))
  # The cells of the columns are all outlined: latitude and longitude, and the country code for the mismatch.
  ce <- yf$sheets$Metadata$cells
  expect_setequal(ce$col[ce$row == 1L], c(2L, 3L, 4L))
  expect_setequal(ce$col[ce$row == 2L], 2:3)
  # And the card\'s view shows those columns beside the ones that identify the row.
  ctx <- mebr:::.yf_make_ctx(yf, mebr:::.yf_key("METADATA", "GEO_COUNTRY_MISMATCH", "Latitude/Longitude", "Major"))
  expect_identical(ctx$cols, 2:4)
  expect_identical(ctx$rows, c(1L, 3L))
  expect_identical(mebr:::.yf_view(yf, "Metadata", ctx, "this")$cols, 1:4)
  # The record\'s columns are the ones the file writes, found whatever the case.
  expect_identical(mebr:::.yf_record_cols(c("meta_id", "LATITUDE", "longitude"), "Latitude, Longitude"), 2:3)
  expect_identical(mebr:::.yf_record_cols(c("a", "b, c", "d"), "b, c"), 2L)         # a name with a comma in it
  expect_identical(mebr:::.yf_record_cols(c("a", "b"), "x, y"), integer(0))
  expect_identical(mebr:::.yf_record_cols(c("a", "b"), NA), integer(0))
  expect_identical(mebr:::.yf_record_cols(c("a", "b"), "b"), 2L)
})

test_that("the cards that sit under another sheet than their rows take the records of the sheet they are on", {
  pr <- rbind(pr_row_fb(2, NA, "PEOPLE_LINKAGE_RECOVERED", "ADJUSTED", sheet = "People"),
              pr_row_fb(1, "Elevation", "OTHER_CODE", "MAJOR", sheet = "People"))
  yf <- mebr:::.yf_payload(list(norm_orig = list(DS = list(Metadata = data.frame(meta_id = "1", stringsAsFactors = FALSE),
                                                          People = data.frame(Name = c("a", "b"), Elevation = c("1", "2"),
                                                                              stringsAsFactors = FALSE))),
                                paths = character(0)), "DS", pr = pr)
  rows <- function(code, sheet) sort(unique(mebr:::.yf_card_findings(yf, sheet, code, "", "Adjusted")$row))
  # The card is in the Metadata section; its rows are on People.
  expect_identical(rows("PEOPLE_LINKAGE_RECOVERED", "METADATA"), 2L)
  # Any other code still needs its own sheet.
  expect_identical(sort(unique(mebr:::.yf_card_findings(yf, "METADATA", "OTHER_CODE", "Elevation", "Major")$row)), integer(0))
  expect_identical(sort(unique(mebr:::.yf_card_findings(yf, "PEOPLE", "OTHER_CODE", "Elevation", "Major")$row)), 1L)
})


# ---- the simple swap rule keeps its rows ----------------------------------------------------

test_that("the swap found by the simple rule records the rows with a latitude beyond 90", {
  df <- data.frame(Latitude = c(10, 95.5, 20, 120, NA), Longitude = c(30, 40, 50, 60, 70), stringsAsFactors = FALSE)
  sw <- mebr:::check_latlon_swap(df, "Latitude", "Longitude", "Country_code")
  expect_identical(sw$status, "flag")
  expect_identical(sw$issues$heuristic$rows, c(2L, 4L))
  # A latitude without a longitude to go with it is not one the rule reads.
  df2 <- data.frame(Latitude = c(10, 95.5, 20), Longitude = c(30, NA, 50), stringsAsFactors = FALSE)
  expect_identical(mebr:::check_latlon_swap(df2, "Latitude", "Longitude", "Country_code")$status, "pass")
  # The rows reach the records, with the check\'s own text, on the two columns.
  g <- fb_geo(swap = sw, range = list(status = "pass", issues = list()))
  pr <- mebr:::.geo_to_per_row("DS", g)
  s <- pr[pr$flag_code == "GEO_LATLON_SWAP", ]
  expect_identical(s$row, c(2L, 4L))
  expect_identical(unique(s$column), "Latitude, Longitude")
  expect_identical(unique(s$severity), "MAJOR")
  expect_identical(unique(s$detail), sw$issues$heuristic$message)
  # Swap deferral is as it was: the range of the swapped columns decides the range violation.
  post <- list(range = list(status = "pass", issues = list()))
  both <- fb_geo(swap = sw, range = fb_range(lat = c(2L, 4L)), post = post)
  prb <- mebr:::.geo_to_per_row("DS", both)
  expect_false("GEO_RANGE_VIOLATION" %in% prb$flag_code)       # the swap is its story
  expect_true("GEO_LATLON_SWAP" %in% prb$flag_code)
  # Reviewed as submitted: the same rows are a range violation as well, as the cards say.
  withr::local_options(mebr.geo_review_as_submitted = TRUE)
  prc <- mebr:::.geo_to_per_row("DS", both)
  expect_identical(sort(prc$row[prc$flag_code == "GEO_RANGE_VIOLATION"]), c(2L, 4L))
  expect_identical(sort(prc$row[prc$flag_code == "GEO_LATLON_SWAP"]), c(2L, 4L))
})

test_that("the country polygon test of the swap names no rows, as before", {
  g <- fb_geo(swap = list(status = "flag", issues = list(polygon_test = list(frac_normal = 0.1, frac_swapped = 0.9,
                                                                            message = "most sites fit swapped"))))
  expect_identical(nrow(mebr:::.geo_to_per_row("DS", g)), 0L)
})

test_that("a real validate_geo run keeps the columns it read and the rows of the simple swap", {
  skip_if_not_installed("sf")
  skip_on_cran()
  df <- data.frame(Latitude = c(50.8, 95.5, 51.2), Longitude = c(4.3, 4.5, 4.6),
                   Country_code = c("BE", "BE", "BE"), EPSG = 4326L, stringsAsFactors = FALSE)
  res <- suppressMessages(mebr:::validate_geo(list(Metadata = df), identifier = "DS"))
  expect_identical(attr(res, "loc_cols"), c(lat = "Latitude", lon = "Longitude", cc = "Country_code"))
  expect_identical(res$latlon_swap$issues$heuristic$rows, 2L)
  # Respelled in the spelling of the submitted sheet.
  sent <- list(DS = list(Metadata = stats::setNames(df, c("latitude", "LONGITUDE", "country code", "EPSG"))))
  res2 <- mebr:::.geo_attach_columns(list(DS = res), sent)$DS
  expect_identical(attr(res2, "loc_cols"), c(lat = "latitude", lon = "LONGITUDE", cc = "country code"))
  pr <- mebr:::.geo_to_per_row("DS", res2)
  expect_identical(unique(pr$column[pr$flag_code == "GEO_LATLON_SWAP"]), "latitude, LONGITUDE")
  # A name the submitted sheet does not have stays as it was.
  res3 <- mebr:::.geo_attach_columns(list(DS = res), list(DS = list(Metadata = data.frame(x = 1))))$DS
  expect_identical(attr(res3, "loc_cols"), attr(res, "loc_cols"))
})

# ---- the Metadata rows that share an identifier -----------------------------------------

fb_meta <- function(ids, code = "T1") {
  data.frame(meta_id = seq_along(ids), Site_id = paste0("S", seq_along(ids)), Raw_data_identifier = ids,
             Sensor_code = code, stringsAsFactors = FALSE)
}
fb_ts <- function(ids) {
  d <- seq(as.Date("2020-01-01"), by = "day", length.out = 3)
  do.call(rbind, lapply(unique(ids), function(i) data.frame(
    Raw_data_identifier = i, Year = 2020L, Month = 1L, Day = 1:3, `Time (24H)` = "12:00:00",
    clim_ts_values = c(1, 2, 3), check.names = FALSE, stringsAsFactors = FALSE)))
}

test_that("the Metadata rows that share a Raw_data_identifier (and Sensor_code) are recorded and marked", {
  skip_on_cran()
  meta <- fb_meta(c("A", "B", "A", "C", "A"))
  sheets <- list(Metadata = meta, `Raw time series data` = fb_ts(c("A", "B", "C")))
  res <- mebr:::validate_crossref_batch(list(D = sheets), verbose = FALSE)$D
  expect_identical(res$dup_rows, c(1L, 3L, 5L))
  expect_identical(res$dup_row_ids, c("A", "A", "A"))
  expect_identical(res$dup_meta_rows, 5L)
  expect_length(res$dup_key, length(res$dup_key_ids))
  expect_true(all(res$dup_key_ids == "A"))
  pr <- mebr:::gather_per_row_issues("D", crossref_results = list(D = res), norm_orig = list(D = sheets))
  dk <- pr[pr$flag_code == "CROSSREF_DUPLICATE_KEY", ]
  # The finding of the sheet (no row) and one record per row that shares the key.
  expect_identical(sum(is.na(dk$row)), 1L)
  expect_identical(sort(dk$row[!is.na(dk$row)]), c(1L, 3L, 5L))
  expect_true(all(dk$severity == "CRITICAL"))
  # The columns of the key: the identifier, and the Sensor_code the sheet has.
  expect_true(all(dk$column[!is.na(dk$row)] == "Raw_data_identifier, Sensor_code"))
  # What each row says is what the card says about its identifier.
  txt <- unique(dk$detail[!is.na(dk$row)])
  expect_length(txt, 1L)
  expect_identical(txt, paste(res$dup_key, collapse = " "))
  expect_match(txt, "Raw_data_identifier A", fixed = TRUE)
  # The workbook\'s Summary still has one row for the finding, now with its rows.
  sm <- mebr:::.build_summary_df(pr)
  d1 <- sm[sm[["Flag code"]] == "CROSSREF_DUPLICATE_KEY", ]
  expect_identical(nrow(d1), 1L)
  expect_identical(d1[["Rows affected"]], "3")
  expect_identical(d1$Description, mebr:::.split_own_fix(dk$detail[is.na(dk$row)])$issue)
  # And the data sheet marks the rows.
  aug <- mebr:::.augment_sheet_with_flags(meta, "Metadata", pr)
  expect_identical(nzchar(aug[["_FLAGS_"]]), c(TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_identical(aug[["_MAX_SEVERITY_"]], c("CRITICAL", "", "CRITICAL", "", "CRITICAL"))
  # The Sensor_code is part of the key: the same identifier with other codes is not a repeat.
  meta2 <- fb_meta(c("A", "A", "B")); meta2$Sensor_code <- c("T1", "T2", "T1")
  res2 <- mebr:::validate_crossref_batch(list(D = list(Metadata = meta2, `Raw time series data` = fb_ts(c("A", "B")))),
                                         verbose = FALSE)$D
  expect_length(res2$dup_rows, 0L)
})

test_that("the rows of a repeated identifier are used only when they are the rows the check read", {
  meta <- fb_meta(c("A", "B", "A"))
  sheets <- list(Metadata = meta, `Raw time series data` = fb_ts(c("A", "B")))
  res <- mebr:::validate_crossref_batch(list(D = sheets), verbose = FALSE)$D
  part <- res$per_row
  loc <- function(orig) mebr:::.crossref_locate_dup_rows("D", part, res, orig)
  expect_identical(sort(loc(sheets)$row[!is.na(loc(sheets)$row)]), c(1L, 3L))
  # A submitted sheet with another number of rows: nothing is marked.
  expect_identical(nrow(loc(list(Metadata = fb_meta(c("A", "B", "A", "C"))))), nrow(part))
  # Another identifier on those rows: nothing is marked.
  expect_identical(nrow(loc(list(Metadata = fb_meta(c("A", "B", "Z"))))), nrow(part))
  # Spaces and capitals around the identifier do not matter (the check trims).
  expect_identical(sort(loc(list(Metadata = fb_meta(c(" a", "B", "A "))))$row[!is.na(loc(list(Metadata = fb_meta(c(" a", "B", "A "))))$row)]), c(1L, 3L))
  # No Metadata sheet, no rows: nothing.
  expect_identical(nrow(loc(list(Other = meta))), nrow(part))
  expect_identical(nrow(mebr:::.crossref_locate_dup_rows("D", part, list(), sheets)), nrow(part))
})

# ---- the shield type rewrites ------------------------------------------------------------------

fb_shield <- function(shield, type) {
  data.frame(Raw_data_identifier = paste0("R", seq_along(shield)), Sensor_shielding = shield,
             Sensor_shielding_type = type, stringsAsFactors = FALSE)
}

test_that("the rows whose shield type was rewritten as an Adjusted finding are recorded, each with its card line", {
  md <- fb_shield(shield = c("NO", "NO", "YES", "YES", "YES", "YES", "NO"),
                  type = c("No", "N", "Y", "Homemade", "homemade", "Company-provided", NA))
  res <- mebr:::.shield_type_results(list(D = list(Metadata = md)))
  pr <- res$D$per_row
  expect_identical(sort(pr$row), c(1L, 2L, 3L, 4L, 5L, 6L))      # the empty type (row 7) is not Adjusted
  expect_true(all(pr$flag_code == "SENSOR_SHIELDING_TYPE_ADJUSTED" & pr$severity == "ADJUSTED"))
  expect_true(all(pr$column == "Sensor_shielding_type" & pr$sheet == "Metadata"))
  expect_identical(pr$rdi[match(1:6, pr$row)], paste0("R", 1:6))
  # The line a row has is the card\'s line for its kind of rewrite.
  expect_identical(pr$detail[pr$row == 1L], pr$detail[pr$row == 2L])
  expect_match(pr$detail[pr$row == 1L], "We wrote 'No' as NA on 2 rows", fixed = TRUE)        # sums both spellings
  expect_match(pr$detail[pr$row == 3L], "We wrote 'Y' as 'YES' on 1 row:", fixed = TRUE)
  expect_match(pr$detail[pr$row == 4L], "We wrote 'Homemade' as 'YES' on 1 row:", fixed = TRUE)
  expect_match(pr$detail[pr$row == 6L], "We wrote 'Company-provided' as 'NO' on 1 row:", fixed = TRUE)
  # The same lines as the card (translate_errors): from the log of the same rewrite.
  tenv <- mebr:::.transform_env; old_records <- tenv$records; tenv$records <- list()
  withr::defer(tenv$records <- old_records)
  invisible(suppressMessages(mebr:::normalise_sensor_shielding_type_batch(list(D = list(Metadata = md)))))
  tx <- mebr:::get_transformations("D")
  tx <- tx[tx$stage == "sensor_shield_type_adjusted", ]
  card <- mebr:::.shield_type_adjusted_lines(tx)
  expect_setequal(unique(pr$detail), card)
  # Nothing to record: no dataset in the result.
  expect_length(mebr:::.shield_type_results(list(D = list(Metadata = fb_shield(c("YES", "NO"), c("YES", NA))))), 0L)
  expect_length(mebr:::.shield_type_results(list(D = list(Other = md))), 0L)
  expect_length(mebr:::.shield_type_results(list()), 0L)
  # They merge into the check\'s results the way the other checks\' records do.
  merged <- mebr:::merge_sh_into_sl(list(), res)
  expect_identical(nrow(merged$D$per_row), 6L)
  pr2 <- mebr:::gather_per_row_issues("D", sl_results = merged, norm_orig = list(D = list(Metadata = md)))
  expect_identical(sum(pr2$flag_code == "SENSOR_SHIELDING_TYPE_ADJUSTED"), 6L)
  # An Adjusted finding alone tints nothing in the workbook, and is in the row\'s _FLAGS_ cell.
  aug <- mebr:::.augment_sheet_with_flags(md, "Metadata", pr2)
  expect_identical(aug[["_MAX_SEVERITY_"]], rep("", 7L))
  expect_true(all(grepl("SENSOR_SHIELDING_TYPE_ADJUSTED [Sensor_shielding_type]", aug[["_FLAGS_"]][1:6], fixed = TRUE)))
})
