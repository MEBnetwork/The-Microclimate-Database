# A value the app reads through the alias table (.LEVEL_ALIASES) as another word
# for a submission template value gets the Adjusted finding
# SCHEMA_ALIAS_ADJUSTED, one for each sheet and column, with no question and no
# verdict change. A rewrite that changes only capitals, spaces, underscores,
# slashes or superscripts is standardised and stays on the Transformations tab.
# The texts name the template "the submission template" throughout. The words of
# every text are pinned here, the "Where it appears" line too. Section 7 of this
# file holds the column rewrites before the alias table (licence forms, the
# promised species answers), which follow the same rule.

skip_if_not_installed("shiny")

nal_code <- "SCHEMA_ALIAS_ADJUSTED"
nal_means <- paste0(
  "We read a value that was written in another way as the submission template's value ",
  "with the same meaning, for example 'Incident radiation' as SOLAR_RADIATION. Your ",
  "submission package uses the submission template's value; the review workbook's sheets ",
  "keep your value as you sent it.")
# The glossary's How to fix text for SCHEMA_ALIAS_ADJUSTED.
nal_fix <- paste0(
  "Please check that each value was read correctly and as you intended. In case a value ",
  "was not processed correctly, please correct it in your file and upload it again. If you ",
  "believe the value as you submitted it should be kept, please contact the MDB team.")
nal_example <- paste0("A MICROCLIMATE_MEASUREMENT of 'Incident radiation' becomes ",
                      "SOLAR_RADIATION in your submission package.")
nal_where <- paste0(
  "Varies by column (a value read as another word). The sheet and column are named with ",
  "the finding, and the review workbook's Transformations tab lists each value as you ",
  "sent it and as we read it.")
nal_dash <- paste0("[", intToUtf8(c(0x2013, 0x2014)), "]")

nal_html <- function(x) paste(as.character(shiny::tagList(x)), collapse = " ")
# The Findings card as text: the submission template is a link there, so the tags go.
nal_text <- function(x) gsub("<[^>]+>", "", nal_html(x))
nal_reset_log <- function(env = parent.frame()) {
  tenv <- mebr:::.transform_env
  old <- tenv$records
  tenv$records <- list()
  withr::defer(tenv$records <- old, envir = env)
}
nal_empty_report <- function() {
  empty <- list(MISSING = character(0), ERRORS = list())
  list(METADATA = list(Critical = empty, Major = empty, Minor = empty))
}
nal_schema <- function() {
  mebr:::.apply_schema_overrides(mebr:::parse_schema(
    system.file("extdata", "columns_v3.xlsx", package = "mebr")))
}
# One sheet through the clean step that reads the alias table, then the router.
nal_route <- function(df, sheet = "Metadata", id = "A", report = nal_empty_report()) {
  suppressMessages(mebr:::canonicalise_levels(df, sheet, nal_schema(), id))
  mebr:::.route_alias_adjustments(report, id)
}
nal_entries <- function(report, sheet = "METADATA") report[[sheet]]$Adjusted$ERRORS
nal_by_column <- function(report, sheet = "METADATA") {
  e <- nal_entries(report, sheet)
  setNames(e, vapply(e, function(x) x$errors$column[1], ""))
}
nal_lines <- function(entry) strsplit(entry$errors$description[1], "\n", fixed = TRUE)[[1]]

# =============================================================================
# 1. Standardised or adjusted: every entry of the alias table
# =============================================================================

# The five aliases that only change how a unit is written (superscripts, a missing
# slash): they stay on the Transformations tab. Every other alias reads another word.
nal_standardised <- c("M3M3", "M³/M³", "WM2", "W/M²", "MS")

test_that("each alias is standardised or adjusted by its letters and digits", {
  al <- mebr:::.LEVEL_ALIASES
  for (canon in names(al)) {
    for (a in al[[canon]]) {
      expect_identical(mebr:::.alias_is_adjusted(a, canon), !(a %in% nal_standardised),
                       info = paste(a, "->", canon))
    }
  }
  # The five are exactly the ones named: m3/m3, W/m2 and "MS" as m/s.
  expect_setequal(intersect(unlist(al), nal_standardised), nal_standardised)
})

test_that("the examples of the decision", {
  std <- list(c("m³/m³", "m3/m3"), c("W/m²", "W/m2"), c("M3M3", "m3/m3"),
              c("WM2", "W/m2"), c("MS", "m/s"), c("ms", "m/s"), c("Wm2", "W/m2"),
              c("m3m3", "m3/m3"), c("YES", "YES"), c("  Yes ", "YES"),
              c("Owner / Contact", "OWNER/CONTACT"), c("dew_point", "DEW POINT"))
  for (p in std)
    expect_false(mebr:::.alias_is_adjusted(p[1], p[2]), info = paste(p, collapse = " -> "))
  adj <- list(c("Incident radiation", "SOLAR_RADIATION"), c("RH", "RELATIVE_HUMIDITY"),
              c("Acknowledge", "ACKNOWLEDGEMENT"), c("Rainfall", "PRECIPITATION"),
              c("Shield", "YES"), c("No shield", "NO"), c("Soil radiation", "SOLAR_RADIATION"),
              c("CC-YB", "CC-BY"), c("CC-Zero", "CC0"), c("Count count", "Count"),
              c("Dew point temperature", "DEW_POINT"), c("Soil water content", "SOIL_MOISTURE"),
              c("Rel. Humidity", "RELATIVE_HUMIDITY"))
  for (p in adj)
    expect_true(mebr:::.alias_is_adjusted(p[1], p[2]), info = paste(p, collapse = " -> "))
  # An empty value or a missing one is nothing to report.
  expect_identical(mebr:::.alias_is_adjusted(c(NA, "RH"), c("YES", NA)), c(FALSE, FALSE))
})

test_that("the producer's note marks the alias path, and the case path does not carry it", {
  nal_reset_log()
  df <- data.frame(Microclimate_measurement = c("RH", "relative humidity"), stringsAsFactors = FALSE)
  suppressMessages(mebr:::canonicalise_levels(df, "Metadata", nal_schema(), "A"))
  tx <- mebr:::get_transformations("A")
  expect_identical(nrow(tx), 2L)
  expect_true(all(tx$stage == "canonicalise_levels"))
  expect_identical(grepl(mebr:::.ALIAS_NOTE_MARK, tx$note, fixed = TRUE),
                   tx$original == "RH")
})

# =============================================================================
# 2. The finding: one for each sheet and column, from the records
# =============================================================================

nal_mixed <- function() data.frame(
  Microclimate_measurement = c("RH", "RH", "Rainfall", "Incident radiation",
                               "relative humidity", "TEMPERATURE"),
  Unit = c("m³/m³", "W/m²", "MS", "Count count", "wm2", "Count"),
  stringsAsFactors = FALSE)

test_that("another word is the finding, one for each column; a standardised unit and a case match are not", {
  nal_reset_log()
  rep <- nal_route(nal_mixed())
  e <- nal_by_column(rep)
  # Microclimate_measurement: three values (RH twice), the case match is left out.
  expect_setequal(names(e), c("Microclimate_measurement", "Unit"))
  expect_identical(nal_lines(e$Microclimate_measurement)[-1], c(
    "We read 3 values in this column as the submission template's values:",
    "• 'RH' as RELATIVE_HUMIDITY (2 rows)",
    "• 'Rainfall' as PRECIPITATION (1 row)",
    "• 'Incident radiation' as SOLAR_RADIATION (1 row)"))
  # Unit: only "Count count"; m3/m3, W/m2 (twice) and m/s are standardised spellings.
  expect_identical(nal_lines(e$Unit)[-1], "We read 'Count count' as Count (1 row).")
  # Both lead with the general line, and carry the advice.
  for (x in e) {
    expect_identical(nal_lines(x)[1], nal_means)
    expect_identical(unique(x$errors$suggestion), nal_fix)
    expect_identical(x$reference, "adjusted")
  }
  # The rows, as the records list them, each with the value as it was sent.
  expect_identical(e$Microclimate_measurement$errors$row, c(1L, 2L, 3L, 4L))
  expect_identical(e$Microclimate_measurement$errors$value, c("RH", "RH", "Rainfall", "Incident radiation"))
  expect_identical(e$Unit$errors$row, 4L)
  # The standardised unit spellings are on the Transformations tab, as before.
  tx <- mebr:::get_transformations("A")
  std <- tx[tx$column == "Unit" & tx$original != "Count count", , drop = FALSE]
  expect_setequal(std$original, c("m³/m³", "W/m²", "MS", "wm2"))
  expect_true(all(grepl(mebr:::.ALIAS_NOTE_MARK, std$note, fixed = TRUE)))
  # Nothing but the Adjusted bucket was touched.
  expect_identical(rep$METADATA$Critical, nal_empty_report()$METADATA$Critical)
  expect_identical(rep$METADATA$Major, nal_empty_report()$METADATA$Major)
  expect_identical(rep$METADATA$Minor, nal_empty_report()$METADATA$Minor)
})

test_that("one value reads 'We read ... as ... (12 rows).' and one row reads '(1 row)'", {
  nal_reset_log()
  rep <- nal_route(data.frame(Microclimate_measurement = rep("RH", 12L), stringsAsFactors = FALSE))
  e <- nal_entries(rep)
  expect_length(e, 1L)
  expect_identical(nal_lines(e[[1]]),
                   c(nal_means, "We read 'RH' as RELATIVE_HUMIDITY (12 rows)."))
  expect_identical(e[[1]]$errors$row, 1:5)                  # a record keeps the first five rows
  nal_reset_log()
  one <- nal_route(data.frame(Microclimate_measurement = c("RH", "TEMPERATURE"), stringsAsFactors = FALSE))
  expect_identical(nal_lines(nal_entries(one)[[1]])[2], "We read 'RH' as RELATIVE_HUMIDITY (1 row).")
})

test_that("nothing to report when only a case, a standardised spelling or nothing was changed", {
  for (df in list(
    data.frame(Microclimate_measurement = c("relative humidity", "Temperature"), stringsAsFactors = FALSE),
    data.frame(Unit = c("m³/m³", "M3M3", "MS", "w/m²", "wm2"), stringsAsFactors = FALSE),
    data.frame(Microclimate_measurement = "TEMPERATURE", Sensor_shielding = c("yes"), stringsAsFactors = FALSE))) {
    nal_reset_log()
    expect_identical(nal_route(df), nal_empty_report())
  }
  # A dataset with no records, or no id, is untouched.
  expect_identical(mebr:::.route_alias_adjustments(nal_empty_report(), "NOT_THERE"), nal_empty_report())
  expect_identical(mebr:::.route_alias_adjustments(nal_empty_report(), NULL), nal_empty_report())
  # A record of another stage that happens to say 'alias match' is not this finding.
  nal_reset_log()
  mebr:::record_transformation("B", stage = "canonicalise_special", kind = "canonicalise",
    sheet = "Metadata", column = "Timezone", original = "EST (UTC-5)", canonical = "EST",
    n_affected = 1L, sample = "1", note = "rewrote 1 row(s) via alias match")
  expect_identical(mebr:::.route_alias_adjustments(nal_empty_report(), "B"), nal_empty_report())
})

test_that("the People sheet gets its own finding for each column, with no contact detail in it", {
  nal_reset_log()
  df <- data.frame(Status_timeseries = c("Acknowledge", "Acknowledge", "OWNER"),
                   Status_species_data = c("Acknowledge", "OWNER", "OWNER"), stringsAsFactors = FALSE)
  rep <- nal_route(df, "People")
  expect_identical(names(rep), c("METADATA", "PEOPLE"))
  expect_identical(length(nal_entries(rep, "METADATA")), 0L)
  e <- nal_by_column(rep, "PEOPLE")
  expect_setequal(names(e), c("Status_timeseries", "Status_species_data"))
  expect_identical(nal_lines(e$Status_timeseries)[-1], "We read 'Acknowledge' as ACKNOWLEDGEMENT (2 rows).")
  expect_identical(nal_lines(e$Status_species_data)[-1], "We read 'Acknowledge' as ACKNOWLEDGEMENT (1 row).")
  # Another sheet gets its own bucket too.
  nal_reset_log()
  vm <- nal_route(data.frame(Licence = "CC-Zero", stringsAsFactors = FALSE), "Vegetation metadata")
  expect_identical(nal_lines(nal_entries(vm, "VEGETATION_METADATA")[[1]])[2], "We read 'CC-Zero' as CC0 (1 row).")
})

test_that("routing again replaces the entries instead of adding to them", {
  nal_reset_log()
  rep1 <- nal_route(nal_mixed())
  rep2 <- mebr:::.route_alias_adjustments(rep1, "A")
  expect_identical(rep2, rep1)
  expect_length(nal_entries(rep2), 2L)
  # An entry of another code on the sheet is kept.
  keep <- rep1
  keep$METADATA$Adjusted$ERRORS[["GEO_COUNTRY_CODE_ADJUSTED"]] <-
    list(errors = data.frame(row = 1L, column = "Country_code", stringsAsFactors = FALSE), reference = "adjusted")
  expect_true("GEO_COUNTRY_CODE_ADJUSTED" %in% names(nal_entries(mebr:::.route_alias_adjustments(keep, "A"))))
})

test_that("the shield-type dictionary and the alias table never report the same value", {
  nal_reset_log()
  md <- data.frame(Raw_data_identifier = c("R1", "R2"), Sensor_shielding = c("Shield", "No shield"),
                   Sensor_shielding_type = c("Homemade", "No"), stringsAsFactors = FALSE)
  out <- suppressMessages(mebr:::canonicalise_levels(md, "Metadata", nal_schema(), "A"))
  # The alias table reads the shield answer; the type column has no rule, so it is left alone.
  expect_identical(out$Sensor_shielding, c("YES", "NO"))
  expect_identical(out$Sensor_shielding_type, c("Homemade", "No"))
  suppressMessages(mebr:::normalise_sensor_shielding_type_batch(list(A = list(Metadata = out))))
  rep <- mebr:::.route_shield_type_adjustments(mebr:::.route_alias_adjustments(nal_empty_report(), "A"), "A")
  expect_setequal(names(nal_entries(rep)), c(nal_code, "SENSOR_SHIELDING_TYPE_ADJUSTED"))
  expect_identical(nal_entries(rep)[[nal_code]]$errors$column[1], "Sensor_shielding")
  expect_identical(nal_entries(rep)[["SENSOR_SHIELDING_TYPE_ADJUSTED"]]$errors$column[1], "Sensor_shielding_type")
  expect_identical(nal_lines(nal_entries(rep)[[nal_code]])[-1], c(
    "We read 2 values in this column as the submission template's values:",
    "• 'Shield' as YES (1 row)", "• 'No shield' as NO (1 row)"))
})

# =============================================================================
# 3. The glossary: the words, the place, the example, the kind
# =============================================================================

test_that("the glossary has the approved words for the code", {
  g <- mebr:::.FLAG_GLOSSARY[[nal_code]]
  expect_identical(g$severity, "ADJUSTED")
  expect_identical(g$description, nal_means)
  expect_identical(g$suggestion, nal_fix)
  expect_identical(mebr:::.FLAG_EXAMPLES[[nal_code]], nal_example)
  expect_identical(mebr:::.glossary_description(nal_code), nal_means)
  expect_identical(mebr:::.glossary_suggestion(nal_code, "Adjusted"), nal_fix)
  expect_identical(mebr:::.glossary_example(nal_code), nal_example)
  d <- mebr::mdb_flag_glossary()
  row <- d[d[["Flag code"]] == nal_code, , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(c(row[["Severity"]], row[["What it means"]], row[["How to fix"]], row[["Example"]]),
                   c("ADJUSTED", nal_means, nal_fix, nal_example))
  # The place: it names the sheet and column with the finding, and says where each
  # value can be checked.
  where <- mebr:::.FLAG_LOCATIONS[[nal_code]]
  expect_identical(where, nal_where)
  expect_identical(row[["Where it appears"]], where)
  expect_false(grepl("DRAFT", where, fixed = TRUE))
  ef <- mebr::mdb_explain_flag(nal_code)
  expect_identical(c(ef$description, ef$suggestion, unname(ef$example), ef$where),
                   c(nal_means, nal_fix, nal_example, where))
  expect_false(ef$blocks)
  # The words: the one name, no dash, no "fires", no "readings", no bare "template".
  txt <- c(g$description, g$suggestion, mebr:::.FLAG_EXAMPLES[[nal_code]], where)
  expect_false(any(grepl(nal_dash, txt)))
  expect_false(any(grepl("\\bfire[sd]?\\b|\\breadings?\\b", txt, ignore.case = TRUE)))
  expect_false(any(grepl("(?<!submission )\\btemplate", txt, perl = TRUE, ignore.case = TRUE)))
  expect_true(grepl("the submission template's value", g$description, fixed = TRUE))
})

test_that("it is a correction, like the other Adjusted findings, and changes no verdict", {
  expect_true(nal_code %in% mebr:::.FLAG_ADVISORY_KINDS)
  expect_identical(mebr:::flag_kind(c(nal_code, "SCHEMA_LEVELS_VIOLATION")), c("advisory", "issue"))
  for (code in mebr:::.FLAG_ADVISORY_KINDS)
    expect_identical(mebr:::.FLAG_GLOSSARY[[code]]$severity, "ADJUSTED", info = code)
  expect_length(setdiff(names(mebr:::.FLAG_GLOSSARY), names(mebr:::.FLAG_EXAMPLES)), 0L)
  expect_length(setdiff(names(mebr:::.FLAG_GLOSSARY), names(mebr:::.FLAG_LOCATIONS)), 0L)
  # No verdict moves: with or without the finding, and with a Critical one beside it.
  nal_reset_log()
  clean <- nal_empty_report()
  with <- nal_route(nal_mixed())
  expect_false(mebr:::bexis_eval(clean))
  expect_identical(mebr:::bexis_eval(with), mebr:::bexis_eval(clean))
  crit <- clean
  crit$METADATA$Critical$ERRORS[["LICENCE_NOT_ACCEPTED"]] <-
    list(errors = data.frame(row = 1L, stringsAsFactors = FALSE), reference = "x")
  expect_true(mebr:::bexis_eval(crit))
  nal_reset_log()
  expect_true(mebr:::bexis_eval(nal_route(nal_mixed(), report = crit)))
})

# =============================================================================
# 4. The error table behind _FLAGS.csv, the PDF's corrections table and the workbook's
#    Automatic corrections tab
# =============================================================================

test_that("in the error table it is an automatic correction, one row for each column, with the approved lines", {
  nal_reset_log()
  rep <- nal_route(nal_mixed())
  for (after in c(FALSE, TRUE)) {            # a check (_FLAGS.csv) and a build (PDF, workbook)
    et <- mebr:::build_error_table(rep, after_build = after)
    expect_identical(nrow(et), 2L)
    expect_identical(unique(c(et$Sheet, et$Severity, et$Kind, et$Flag)),
                     c("METADATA", "Adjusted", "advisory", nal_code))
    expect_setequal(et$Column, c("Microclimate_measurement", "Unit"))
    i <- which(et$Column == "Unit")
    j <- which(et$Column == "Microclimate_measurement")
    body_unit <- paste0(nal_means, "\nWe read 'Count count' as Count (1 row).")
    body_meas <- paste0(
      nal_means, "\n",
      "We read 3 values in this column as the submission template's values:\n",
      "• 'RH' as RELATIVE_HUMIDITY (2 rows)\n",
      "• 'Rainfall' as PRECIPITATION (1 row)\n",
      "• 'Incident radiation' as SOLAR_RADIATION (1 row)")
    expect_true(startsWith(et$Issue[i], body_unit))
    expect_true(startsWith(et$Issue[j], body_meas))
    # The advice, being the same for both, prints once for the
    # sheet's group of this code (.dedupe_group_fix_hints), on the first row.
    expect_identical(sum(grepl(paste0("\nFix: ", nal_fix), et$Issue, fixed = TRUE)), 1L)
    expect_identical(et$Issue[1], paste0(c(body_meas, body_unit)[match(et$Column[1], c("Microclimate_measurement", "Unit"))],
                                         "\nFix: ", nal_fix))
  }
})

test_that("a single value is a one-line finding after the general line, with the advice", {
  nal_reset_log()
  rep <- nal_route(data.frame(Microclimate_measurement = c("RH", "RH"), stringsAsFactors = FALSE))
  et <- mebr:::build_error_table(rep, after_build = TRUE)
  expect_identical(nrow(et), 1L)
  expect_identical(et$Issue, paste0(nal_means, "\nWe read 'RH' as RELATIVE_HUMIDITY (2 rows).\nFix: ", nal_fix))
})

test_that("the PDF's table shows the finding whole, the cut leaves it alone", {
  # Many values: longer than the cut, which would drop the advice.
  vals <- c("RH", "Rainfall", "Incident radiation", "Soil radiation", "Dew point temperature",
            "Soil water content", "Rel. Humidity")
  nal_reset_log()
  rep <- nal_route(data.frame(Microclimate_measurement = vals, stringsAsFactors = FALSE))
  et <- mebr:::build_error_table(rep, after_build = TRUE)
  expect_gt(nchar(et$Issue), 350L)
  expect_identical(mebr:::.pdf_cut_issue(et$Issue, et$Flag), et$Issue)
  expect_match(et$Issue, nal_fix, fixed = TRUE)
  # ... and its lines become the table's rows, the bullets hanging.
  fl <- mebr:::.latex_finding_lines(mebr:::latex_break_at_underscore(et$Issue))
  expect_gt(length(fl), 8L)
  expect_true(any(grepl("hangindent", fl, fixed = TRUE)))
})

# =============================================================================
# 5. The Findings tab: the Adjusted group, the card
# =============================================================================

test_that("the card gives the general line once, then the value, then the advice and the example", {
  nal_reset_log()
  rep <- nal_route(data.frame(Microclimate_measurement = c("RH", "RH"), stringsAsFactors = FALSE))
  et <- mebr:::build_error_table(rep, after_build = FALSE)
  fl <- data.frame(sheet = et$Sheet, column = et$Column, severity = et$Severity, flag_code = et$Flag,
                   detail = et$Issue, stringsAsFactors = FALSE)
  h <- nal_text(mebr:::.render_flags_accordion(fl))
  expect_identical(lengths(regmatches(h, gregexpr(nal_means, h, fixed = TRUE))), 1L)
  expect_match(h, "We read 'RH' as RELATIVE_HUMIDITY (2 rows).", fixed = TRUE)
  # The advice once, under "How to fix", not again inside the finding's own lines.
  expect_identical(lengths(regmatches(h, gregexpr(nal_fix, h, fixed = TRUE))), 1L)
  expect_match(h, nal_example, fixed = TRUE)
  expect_match(h, "1 Adjusted", fixed = TRUE)
  expect_match(h, nal_code, fixed = TRUE)
  # "the submission template" is the link the rest of the app makes.
  raw <- nal_html(mebr:::.render_flags_accordion(fl))
  expect_match(raw, "<a href=\"https://meb-network.com/how-to-submit-data/\" target=\"_blank\">the submission template</a>",
               fixed = TRUE)
})

test_that("several values are a heading and a bullet for each, and one card for each column", {
  nal_reset_log()
  rep <- nal_route(nal_mixed())
  et <- mebr:::build_error_table(rep, after_build = FALSE)
  fl <- data.frame(sheet = et$Sheet, column = et$Column, severity = et$Severity, flag_code = et$Flag,
                   detail = et$Issue, stringsAsFactors = FALSE)
  raw <- nal_html(mebr:::.render_flags_accordion(fl))
  h <- nal_text(mebr:::.render_flags_accordion(fl))
  expect_match(h, "We read 3 values in this column as the submission template's values:", fixed = TRUE)
  for (b in c("'RH' as RELATIVE_HUMIDITY (2 rows)", "'Rainfall' as PRECIPITATION (1 row)",
              "'Incident radiation' as SOLAR_RADIATION (1 row)"))
    expect_match(h, paste0("• ", b), fixed = TRUE)
  expect_match(h, "We read 'Count count' as Count (1 row).", fixed = TRUE)
  expect_match(h, "2 Adjusted", fixed = TRUE)
  # The bullets wrap under their text, like the other lists (fline-b).
  expect_gte(lengths(regmatches(raw, gregexpr("fline-b", raw, fixed = TRUE))), 3L)
  # Each column has its own card: the general line is on both, the rows differ.
  cards <- strsplit(raw, "<div class=\"flagx\">", fixed = TRUE)[[1]][-1]
  expect_length(cards[grepl(nal_code, cards, fixed = TRUE)], 2L)
})

# =============================================================================
# 6. End to end: a check run, a build, and the real file path
# =============================================================================

nal_example_file <- function(put, people = NULL, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  wb <- openxlsx::loadWorkbook(test_path("fixtures", "ExamplePass.xlsx"))
  hdr <- names(openxlsx::read.xlsx(wb, "Metadata", rows = 1:2))
  for (col in names(put))
    openxlsx::writeData(wb, "Metadata", put[[col]], startCol = which(hdr == col),
                        startRow = 2L, colNames = FALSE)
  if (length(people)) {
    ph <- names(openxlsx::read.xlsx(wb, "People", rows = 1:2))
    for (col in names(people))
      openxlsx::writeData(wb, "People", people[[col]], startCol = which(ph == col),
                          startRow = 2L, colNames = FALSE)
  }
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  dir
}
nal_check <- function(dir, env = parent.frame()) {
  out <- withr::local_tempdir(.local_envir = env)
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  attr(st, "out") <- out
  st
}
nal_flags_csv <- function(st) {
  f <- list.files(attr(st, "out"), "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  utils::read.csv(f[[1]], stringsAsFactors = FALSE)
}
nal_keys <- function(f) sort(paste(f$sheet, f$column, f$flag_code, f$severity)[f$flag_code != nal_code])

test_that("end to end: a shield written as 'Shield' is YES in the package, Adjusted once, and the verdict is the control's", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  st  <- nal_check(nal_example_file(list(Sensor_shielding = "Shield")))
  ctl <- nal_check(nal_example_file(list(Sensor_shielding = "YES")))
  id <- names(st$verdicts)[1]
  expect_identical(st$norm$data[[id]]$Metadata$Sensor_shielding[1], "YES")        # the package
  expect_identical(st$norm_orig[[id]]$Metadata$Sensor_shielding[1], "Shield")     # what the workbook shows
  f <- nal_flags_csv(st); fc <- nal_flags_csv(ctl)
  hit <- f[f$flag_code == nal_code, , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(c(hit$sheet, hit$severity, hit$kind, hit$column),
                   c("METADATA", "Adjusted", "advisory", "Sensor_shielding"))
  expect_identical(hit$detail, paste0(nal_means, "\nWe read 'Shield' as YES (1 row).\nFix: ", nal_fix))
  expect_false(nal_code %in% fc$flag_code)
  # No verdict moves, and nothing else in the findings does.
  expect_identical(unname(st$verdicts), unname(ctl$verdicts))
  expect_identical(unname(st$verdicts), "PASS")
  expect_identical(nal_keys(f), nal_keys(fc))
  # The banner's Adjusted count goes up by one and nothing else in it moves.
  n <- function(fl, lv) sum(fl$severity == lv)
  for (lv in c("Critical", "Major", "Minor"))
    expect_identical(n(f, lv), n(fc, lv), info = lv)
  expect_identical(n(f, "Adjusted"), n(fc, "Adjusted") + 1L)
  # The record is still there for the Transformations tab, as before.
  recs <- st$state_after_clean$transform_records_at_clean[[id]]
  alias <- Filter(function(r) grepl(mebr:::.ALIAS_NOTE_MARK, r$note, fixed = TRUE), recs)
  expect_identical(vapply(alias, function(r) paste(r$original, r$canonical), ""), "Shield YES")
})

test_that("end to end: 'RH' is RELATIVE_HUMIDITY in the package and one Adjusted finding; the control's findings are the same", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  st  <- nal_check(nal_example_file(list(Microclimate_measurement = "RH")))
  ctl <- nal_check(nal_example_file(list(Microclimate_measurement = "RELATIVE_HUMIDITY")))
  id <- names(st$verdicts)[1]
  expect_identical(st$norm$data[[id]]$Metadata$Microclimate_measurement[1], "RELATIVE_HUMIDITY")
  expect_identical(st$norm_orig[[id]]$Metadata$Microclimate_measurement[1], "RH")
  f <- nal_flags_csv(st); fc <- nal_flags_csv(ctl)
  hit <- f[f$flag_code == nal_code, , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(hit$detail, paste0(nal_means, "\nWe read 'RH' as RELATIVE_HUMIDITY (1 row).\nFix: ", nal_fix))
  expect_false(nal_code %in% fc$flag_code)
  expect_identical(unname(st$verdicts), unname(ctl$verdicts))
  expect_identical(nal_keys(f), nal_keys(fc))
})

test_that("end to end: the People sheet's 'Acknowledge' is one finding on that sheet and column", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  st  <- nal_check(nal_example_file(list(), people = list(Status_timeseries = "Acknowledge")))
  ctl <- nal_check(nal_example_file(list(), people = list(Status_timeseries = "ACKNOWLEDGEMENT")))
  f <- nal_flags_csv(st); fc <- nal_flags_csv(ctl)
  hit <- f[f$flag_code == nal_code, , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(c(hit$sheet, hit$severity, hit$column), c("PEOPLE", "Adjusted", "Status_timeseries"))
  expect_identical(hit$detail, paste0(nal_means, "\nWe read 'Acknowledge' as ACKNOWLEDGEMENT (1 row).\nFix: ", nal_fix))
  expect_false(nal_code %in% fc$flag_code)
  expect_identical(unname(st$verdicts), unname(ctl$verdicts))
  expect_identical(nal_keys(f), nal_keys(fc))
})

test_that("end to end: a standardised unit spelling is no finding, and the findings are the control's", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  put <- list(Microclimate_measurement = "Soil moisture", Sensor_height = -5)
  st  <- nal_check(nal_example_file(c(put, list(Unit = "M3M3"))))
  ctl <- nal_check(nal_example_file(c(put, list(Unit = "m3/m3"))))
  id <- names(st$verdicts)[1]
  expect_identical(st$norm$data[[id]]$Metadata$Unit[1], "m3/m3")
  f <- nal_flags_csv(st); fc <- nal_flags_csv(ctl)
  expect_false(nal_code %in% f$flag_code)
  expect_identical(nal_keys(f), nal_keys(fc))
  expect_identical(unname(st$verdicts), unname(ctl$verdicts))
  # ... but it is a transformation record, as before.
  recs <- st$state_after_clean$transform_records_at_clean[[id]]
  alias <- Filter(function(r) grepl(mebr:::.ALIAS_NOTE_MARK, r$note, fixed = TRUE), recs)
  expect_true("M3M3 m3/m3" %in% vapply(alias, function(r) paste(r$original, r$canonical), ""))
})

test_that("end to end: after a build the PDF's corrections table and the workbook's Automatic corrections tab list it, and the workbook keeps the value as sent", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  dir <- nal_example_file(list(Sensor_shielding = "Shield"),
                          people = list(Status_timeseries = "Acknowledge"))
  out <- withr::local_tempdir()
  # Keep the .tex next to the PDF so the rendered text can be read back.
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, reference_year = 2026L)))))
  expect_identical(unname(st$verdicts), "PASS")
  wbk <- list.files(out, "_for_review[.]xlsx$", recursive = TRUE, full.names = TRUE)
  expect_true(length(wbk) >= 1L)
  # The Automatic corrections tab lists it, with its words.
  ac <- openxlsx::read.xlsx(wbk[[1]], "Automatic corrections", sep.names = " ")
  hit <- ac[ac[["Code"]] == nal_code, , drop = FALSE]
  expect_identical(nrow(hit), 2L)                       # one for each sheet and column
  expect_identical(unname(hit[["Severity"]]), c("Adjusted", "Adjusted"))
  expect_setequal(paste(hit[["Sheet"]], hit[["Column"]]),
                  c("METADATA Sensor_shielding", "PEOPLE Status_timeseries"))
  said <- setNames(hit[["What changed and what to do"]], hit[["Sheet"]])
  expect_identical(unname(said[["METADATA"]]), paste0(
    nal_means, "\nWe read 'Shield' as YES (1 row).\nFix: ", nal_fix))
  expect_identical(unname(said[["PEOPLE"]]), paste0(
    nal_means, "\nWe read 'Acknowledge' as ACKNOWLEDGEMENT (1 row).\nFix: ", nal_fix))
  # The Transformations tab has the records, as before.
  tx <- openxlsx::read.xlsx(wbk[[1]], "Transformations")
  tx <- tx[tx$Stage == "Standardised category values" &
             grepl("via alias match", tx$Note, fixed = TRUE), , drop = FALSE]
  expect_identical(nrow(tx), 2L)
  # The workbook's own sheets keep the values as sent (the claim in the text) ...
  md <- openxlsx::read.xlsx(wbk[[1]], "METADATA")
  expect_identical(unique(md[[grep("^sensor_shielding$", names(md), ignore.case = TRUE)[1]]]), "Shield")
  pp <- openxlsx::read.xlsx(wbk[[1]], "PEOPLE")
  expect_true("Acknowledge" %in% pp[[grep("^status_timeseries$", names(pp), ignore.case = TRUE)[1]]])
  expect_false("ACKNOWLEDGEMENT" %in% pp[[grep("^status_timeseries$", names(pp), ignore.case = TRUE)[1]]])
  # ... while the package carries the template's value, in the objects and in the files.
  id <- names(st$verdicts)[1]
  expect_identical(st$norm$data[[id]]$Metadata$Sensor_shielding[1], "YES")
  pkg_md <- list.files(out, "-metadata[.]csv$", recursive = TRUE, full.names = TRUE)
  pkg_md <- pkg_md[grepl("/submission/", pkg_md, fixed = TRUE)]
  expect_length(pkg_md, 1L)
  pm <- utils::read.csv(pkg_md, stringsAsFactors = FALSE)
  expect_identical(unique(pm[[grep("^sensor_shielding$", names(pm), ignore.case = TRUE)[1]]]), "YES")
  pkg_pp <- list.files(out, "-people[.]csv$", recursive = TRUE, full.names = TRUE)
  pkg_pp <- pkg_pp[grepl("/submission/", pkg_pp, fixed = TRUE)]
  pq <- utils::read.csv(pkg_pp, stringsAsFactors = FALSE)
  expect_true("ACKNOWLEDGEMENT" %in% pq[[grep("^status_timeseries$", names(pq), ignore.case = TRUE)[1]]])
  expect_false("Acknowledge" %in% pq[[grep("^status_timeseries$", names(pq), ignore.case = TRUE)[1]]])
  # The PDF: a row of the "Automatic corrections (please verify)" table, with the words.
  tex <- list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE)
  expect_length(tex, 1L)
  lines <- readLines(tex[[1]], warn = FALSE)
  head <- grep("subsection{Automatic corrections (please", lines, fixed = TRUE)
  expect_length(head, 1L)
  at <- grep("SCHEMA\\_\\allowbreak{}ALIAS\\_\\allowbreak{}ADJUSTED", lines, fixed = TRUE)
  expect_true(length(at) >= 1L && all(at > head))
  expect_true(any(grepl("with the same meaning, for example 'Incident radiation' as", lines, fixed = TRUE)))
  expect_true(any(grepl("We read 'Shield' as YES (1 row).", lines, fixed = TRUE)))
  expect_true(any(grepl("We read 'Acknowledge' as ACKNOWLEDGEMENT (1 row).", lines, fixed = TRUE)))
  expect_true(any(grepl("Fix: Please check that each value was read correctly and as you intended.",
                        lines, fixed = TRUE)))
})

# =============================================================================
# 7. The column rewrites before the alias table: licence forms, promised species
# answers
# =============================================================================
# LICENCE_ACCEPTED_FORMS and SPECIES_COMPOSITION_PROMISED / SPECIES_TRAIT_PROMISED
# (clean_values.R, .PRE_VALIDATION_REWRITES) run before canonicalise_levels. Where
# the value is another word they give SCHEMA_ALIAS_ADJUSTED by the same comparison
# as the alias table; where only capitals, spaces or dashes change they stay
# standardised, on the Transformations tab alone. What the rewrites do is unchanged.

nal_note <- "YES records that the data exists; it does not claim the data has been sent."

# One sheet through the clean steps that rewrite values (the special columns, then the
# levels), then the router.
nal_route2 <- function(df, sheet = "Metadata", id = "A", report = nal_empty_report()) {
  d <- suppressMessages(mebr:::canonicalise_special_columns(df, sheet, id))
  suppressMessages(mebr:::canonicalise_levels(d, sheet, nal_schema(), id))
  mebr:::.route_alias_adjustments(report, id)
}

test_that("a licence form is Adjusted when it is another word, standardised when only the writing changes", {
  adj <- function(v) mebr:::.alias_is_adjusted(v, mebr:::.licence_canonical(v))
  # Another word: a version, another name, the full name after a colon.
  said <- c("CC-BY 4.0", "CC0 1.0", "CC0 1.0 Universal", "CC-Zero", "cc0-1.0", "CC-BY v4",
            "CC-BY: Creative Commons Attribution 4.0 International")
  expect_true(all(adj(said)))
  # Only capitals, spaces, dashes or quotes: the same letters and digits.
  plain <- c("CC BY", "cc-by", "CC-BY", "CC_BY", "Cc By", " CC0 ", "'CC-BY'", "CC0", "C", "c")
  expect_false(any(adj(plain)))
  # The rewrite itself is unchanged.
  expect_identical(
    mebr:::.licence_canonical(c("CC-BY 4.0", "CC0 1.0 Universal", "CC-Zero", "CC BY", "cc-by",
                                "CC-BY-SA", "No", NA)),
    c("CC-BY", "CC0", "CC0", "CC-BY", "CC-BY", "CC-BY-SA", "No", NA))
})

test_that("every promise answer is another word, and a Yes is not", {
  f <- mebr:::.promised_species_yes
  said <- c("Not yet", "NOT YET", "Partially, on request", "Will be provided later",
            "Data will be completed", "Yes, but not provied yet", "Yes but not provided yet")
  expect_true(all(mebr:::.alias_is_adjusted(said, f(said))))
  expect_false(any(mebr:::.alias_is_adjusted(c("Yes", "YES", "yes"), f(c("Yes", "YES", "yes")))))
  expect_identical(f(said), rep("Yes", length(said)))        # the rewrite itself, unchanged
})

test_that("only the three rewrites are routed, and the table says which", {
  r <- mebr:::.alias_special_rules()
  expect_identical(paste(r$sheet, r$column),
                   c("METADATA SPECIES_COMPOSITION", "METADATA SPECIES_TRAIT", "METADATA LICENCE"))
  expect_identical(r$card_note, c(nal_note, nal_note, NA_character_))
  flagged <- names(Filter(function(x) isTRUE(x$alias_finding), mebr:::.PRE_VALIDATION_REWRITES))
  expect_setequal(flagged, c("SPECIES_COMPOSITION_PROMISED", "SPECIES_TRAIT_PROMISED",
                             "LICENCE_ACCEPTED_FORMS"))
  expect_false(isTRUE(mebr:::.PRE_VALIDATION_REWRITES$TIMEZONE_PARENS_STRIP$alias_finding))
  expect_false(isTRUE(mebr:::.PRE_VALIDATION_REWRITES$EPSG_DECORATION_STRIP$alias_finding))
})

test_that("one licence form is the alias card's line, with its rows", {
  nal_reset_log()
  rep <- nal_route2(data.frame(Licence = c("CC-BY 4.0", "CC-BY 4.0", "CC-BY 4.0", "CC-BY"),
                               stringsAsFactors = FALSE))
  e <- nal_entries(rep)
  expect_length(e, 1L)
  expect_identical(nal_lines(e[[1]]), c(nal_means, "We read 'CC-BY 4.0' as CC-BY (3 rows)."))
  expect_identical(e[[1]]$errors$column, rep("Licence", 3L))
  expect_identical(e[[1]]$errors$row, 1:3)
  expect_identical(e[[1]]$errors$value, rep("CC-BY 4.0", 3L))
  expect_identical(e[[1]]$errors$suggestion[1], nal_fix)
  expect_identical(e[[1]]$reference, "adjusted")
  # One row reads "(1 row)".
  nal_reset_log()
  one <- nal_route2(data.frame(Licence = c("CC0 1.0", "CC0"), stringsAsFactors = FALSE))
  expect_identical(nal_lines(nal_entries(one)[[1]])[2], "We read 'CC0 1.0' as CC0 (1 row).")
})

test_that("each licence form that is another word, CC0 1.0, CC0 1.0 Universal and CC-Zero too", {
  for (v in list(c("CC0 1.0", "CC0"), c("CC0 1.0 Universal", "CC0"), c("CC-Zero", "CC0"),
                 c("CC-BY 4.0", "CC-BY"), c("cc0-1.0", "CC0"))) {
    nal_reset_log()
    rep <- nal_route2(data.frame(Licence = v[1], stringsAsFactors = FALSE))
    expect_identical(nal_lines(nal_entries(rep)[[1]])[2],
                     sprintf("We read '%s' as %s (1 row).", v[1], v[2]), info = v[1])
  }
})

test_that("several licence values are the alias card's heading and a bullet for each, as sent", {
  nal_reset_log()
  rep <- nal_route2(data.frame(Licence = c("CC-BY 4.0", "CC0 1.0", "CC-Zero", "CC-BY 4.0", "CC BY"),
                               stringsAsFactors = FALSE))
  e <- nal_entries(rep)
  expect_length(e, 1L)
  expect_identical(nal_lines(e[[1]]), c(
    nal_means,
    "We read 3 values in this column as the submission template's values:",
    "• 'CC-BY 4.0' as CC-BY (2 rows)",
    "• 'CC0 1.0' as CC0 (1 row)",
    "• 'CC-Zero' as CC0 (1 row)"))
  # The licence card has no reason sentence under the list.
  expect_false(any(grepl(nal_note, nal_lines(e[[1]]), fixed = TRUE)))
})

test_that("CC BY and cc-by are standardised, on the Transformations tab alone", {
  nal_reset_log()
  rep <- nal_route2(data.frame(Licence = c("CC BY", "cc-by", "Cc By", "CC_BY", "CC-BY"),
                               stringsAsFactors = FALSE))
  expect_identical(rep, nal_empty_report())
  tx <- mebr:::get_transformations("A")
  std <- tx[tx$stage == "canonicalise_special" & toupper(tx$column) == "LICENCE", , drop = FALSE]
  expect_setequal(std$original, c("CC BY", "cc-by", "Cc By", "CC_BY"))
  expect_true(all(std$canonical == "CC-BY"))
  # With a version beside them, only the version is in the card.
  nal_reset_log()
  both <- nal_route2(data.frame(Licence = c("CC BY", "CC-BY 4.0", "cc-by"), stringsAsFactors = FALSE))
  expect_identical(nal_lines(nal_entries(both)[[1]])[-1], "We read 'CC-BY 4.0' as CC-BY (1 row).")
  expect_identical(nal_entries(both)[[1]]$errors$row, 2L)
})

test_that("a species promise keeps its reason on the line, approved whole", {
  for (col in c("Species_trait", "Species_composition")) {
    nal_reset_log()
    rep <- nal_route2(setNames(data.frame(rep("Not yet", 124L), stringsAsFactors = FALSE), col))
    e <- nal_entries(rep)
    expect_length(e, 1L)
    expect_identical(nal_lines(e[[1]]), c(
      nal_means,
      "We read 'Not yet' as YES (124 rows): YES records that the data exists; it does not claim the data has been sent."),
      info = col)
    expect_identical(e[[1]]$errors$column[1], col)
    expect_identical(e[[1]]$errors$row, 1:5)            # a record keeps its first five rows
    expect_identical(unique(e[[1]]$errors$suggestion), nal_fix)
  }
  # The value is whatever was sent, in its own spelling; one row reads "(1 row)".
  nal_reset_log()
  one <- nal_route2(data.frame(Species_trait = c("Will be provided later", "NO"), stringsAsFactors = FALSE))
  expect_identical(nal_lines(nal_entries(one)[[1]])[2],
                   "We read 'Will be provided later' as YES (1 row): YES records that the data exists; it does not claim the data has been sent.")
})

test_that("the template's value is written YES, whatever the rewrite record's own spelling", {
  nal_reset_log()
  nal_route2(data.frame(Species_trait = "Not yet", stringsAsFactors = FALSE))
  rec <- mebr:::get_transformations("A")
  sp <- rec[rec$stage == "canonicalise_special", , drop = FALSE]
  expect_identical(sp$canonical, "Yes")                 # the record is as it was
  rep <- mebr:::.route_alias_adjustments(nal_empty_report(), "A")
  expect_match(nal_lines(nal_entries(rep)[[1]])[2], "as YES (1 row)", fixed = TRUE)
  expect_false(grepl("as Yes", nal_lines(nal_entries(rep)[[1]])[2], fixed = TRUE))
})

test_that("several promise answers in one column are the several-values form, the reason under the list", {
  nal_reset_log()
  rep <- nal_route2(data.frame(
    Species_trait = c("Not yet", "Not yet", "Will be provided later", "Data will be completed", "NO"),
    stringsAsFactors = FALSE))
  e <- nal_entries(rep)
  expect_length(e, 1L)
  expect_identical(nal_lines(e[[1]]), c(
    nal_means,
    "We read 3 values in this column as the submission template's values:",
    "• 'Not yet' as YES (2 rows)",
    "• 'Will be provided later' as YES (1 row)",
    "• 'Data will be completed' as YES (1 row)",
    nal_note))
  # Two spellings of one answer stay two bullets, each as sent.
  nal_reset_log()
  two <- nal_route2(data.frame(Species_trait = c("Not yet", "NOT YET", "NOT YET"), stringsAsFactors = FALSE))
  expect_identical(nal_lines(nal_entries(two)[[1]])[-1], c(
    "We read 2 values in this column as the submission template's values:",
    "• 'Not yet' as YES (1 row)", "• 'NOT YET' as YES (2 rows)", nal_note))
})

test_that("the two species columns and the licence are a card each, side by side", {
  nal_reset_log()
  rep <- nal_route2(data.frame(Licence = "CC-BY 4.0", Species_composition = "Not yet",
                               Species_trait = "Will be provided later", stringsAsFactors = FALSE))
  e <- nal_by_column(rep)
  expect_setequal(names(e), c("Licence", "Species_composition", "Species_trait"))
  expect_identical(nal_lines(e$Licence)[2], "We read 'CC-BY 4.0' as CC-BY (1 row).")
  expect_match(nal_lines(e$Species_composition)[2], "^We read 'Not yet' as YES \\(1 row\\): YES records")
  expect_match(nal_lines(e$Species_trait)[2], "^We read 'Will be provided later' as YES \\(1 row\\): YES records")
  # Nothing but the Adjusted bucket was touched.
  expect_identical(rep$METADATA$Critical, nal_empty_report()$METADATA$Critical)
  expect_identical(rep$METADATA$Major, nal_empty_report()$METADATA$Major)
  expect_identical(rep$METADATA$Minor, nal_empty_report()$METADATA$Minor)
  # Routing again replaces the entries.
  expect_identical(mebr:::.route_alias_adjustments(rep, "A"), rep)
})

test_that("a promise and an alias in one column share a card; the reason follows the list", {
  nal_reset_log()
  # The same column through the alias table too: a record of canonicalise_levels beside the promise.
  mebr:::record_transformation("A", stage = "canonicalise_levels", kind = "canonicalise",
    sheet = "Metadata", column = "Species_trait", original = "Shield", canonical = "YES",
    n_affected = 1L, sample = "3", note = "rewrote 1 row(s) via alias match to canonical schema form")
  mebr:::record_transformation("A", stage = "canonicalise_special", kind = "canonicalise",
    sheet = "Metadata", column = "Species_trait", original = "Not yet", canonical = "Yes",
    n_affected = 2L, sample = "1;2", note = "Read an answer that promises species trait data as 'Yes'.")
  rep <- mebr:::.route_alias_adjustments(nal_empty_report(), "A")
  e <- nal_entries(rep)
  expect_length(e, 1L)
  expect_identical(nal_lines(e[[1]])[-1], c(
    "We read 2 values in this column as the submission template's values:",
    "• 'Shield' as YES (1 row)", "• 'Not yet' as YES (2 rows)", nal_note))
  # An alias beside no promise has no reason line.
  nal_reset_log()
  mebr:::record_transformation("A", stage = "canonicalise_levels", kind = "canonicalise",
    sheet = "Metadata", column = "Species_trait", original = "Shield", canonical = "YES",
    n_affected = 1L, sample = "3", note = "rewrote 1 row(s) via alias match to canonical schema form")
  one <- mebr:::.route_alias_adjustments(nal_empty_report(), "A")
  expect_identical(nal_lines(nal_entries(one)[[1]])[-1], "We read 'Shield' as YES (1 row).")
})

test_that("an empty species cell set to NO stays a Transformations line, with no finding", {
  nal_reset_log()
  nd <- list(A = list(Metadata = data.frame(Species_composition = c("", NA, "NO"),
                                            Species_trait = c("NO", NA, "YES"),
                                            stringsAsFactors = FALSE)))
  out <- suppressMessages(mebr:::default_veg_trait_no_batch(nd))
  expect_identical(out$A$Metadata$Species_composition, c("NO", "NO", "NO"))
  tx <- mebr:::get_transformations("A")
  expect_setequal(tx$stage, "default_veg_trait")           # the record is there ...
  expect_identical(sort(tx$column), c("Species_composition", "Species_trait"))
  expect_identical(mebr:::.route_alias_adjustments(nal_empty_report(), "A"), nal_empty_report())  # ... and no finding
  # Nor when a promise is in the same file: only the promise is a finding.
  nal_reset_log()
  suppressMessages(mebr:::default_veg_trait_no_batch(nd))
  d <- suppressMessages(mebr:::canonicalise_special_columns(
    data.frame(Species_trait = c("Not yet", "NO"), stringsAsFactors = FALSE), "Metadata", "A"))
  rep <- mebr:::.route_alias_adjustments(nal_empty_report(), "A")
  e <- nal_entries(rep)
  expect_length(e, 1L)
  expect_identical(e[[1]]$errors$column[1], "Species_trait")
  expect_false(any(grepl("(empty)", nal_lines(e[[1]]), fixed = TRUE)))
})

test_that("the other special rewrites, EPSG and TIMEZONE, get no finding", {
  nal_reset_log()
  d <- suppressMessages(mebr:::canonicalise_special_columns(
    data.frame(EPSG = c("EPSG-4326 [WGS84]", "WGS84"), Timezone = c("EST (UTC-5)", "EST"),
               stringsAsFactors = FALSE), "Metadata", "A"))
  tx <- mebr:::get_transformations("A")
  expect_true(all(c("EPSG", "Timezone") %in% tx$column))   # they are records ...
  expect_identical(mebr:::.route_alias_adjustments(nal_empty_report(), "A"), nal_empty_report())  # ... not findings
  # A licence column on another sheet is not this rewrite (the sheet is part of the rule).
  nal_reset_log()
  suppressMessages(mebr:::canonicalise_special_columns(
    data.frame(Licence = "CC-BY 4.0", stringsAsFactors = FALSE), "People", "A"))
  expect_identical(nrow(mebr:::get_transformations("A")), 0L)
})

test_that("the card and the tables show the licence and species lines, and no verdict moves", {
  nal_reset_log()
  rep <- nal_route2(data.frame(Licence = c(rep("CC-BY 4.0", 3L), rep("CC-BY", 121L)),
                               Species_trait = rep("Not yet", 124L), stringsAsFactors = FALSE))
  for (after in c(FALSE, TRUE)) {
    et <- mebr:::build_error_table(rep, after_build = after)
    expect_identical(nrow(et), 2L)
    expect_identical(unique(c(et$Sheet, et$Severity, et$Kind, et$Flag)),
                     c("METADATA", "Adjusted", "advisory", nal_code))
    i <- which(et$Column == "Licence"); j <- which(et$Column == "Species_trait")
    expect_true(startsWith(et$Issue[i], paste0(nal_means, "\nWe read 'CC-BY 4.0' as CC-BY (3 rows).")))
    expect_true(startsWith(et$Issue[j], paste0(nal_means, "\nWe read 'Not yet' as YES (124 rows): ", nal_note)))
    expect_identical(mebr:::.pdf_cut_issue(et$Issue, et$Flag), et$Issue)
  }
  et <- mebr:::build_error_table(rep, after_build = FALSE)
  fl <- data.frame(sheet = et$Sheet, column = et$Column, severity = et$Severity, flag_code = et$Flag,
                   detail = et$Issue, stringsAsFactors = FALSE)
  h <- nal_text(mebr:::.render_flags_accordion(fl))
  expect_match(h, "We read 'CC-BY 4.0' as CC-BY (3 rows).", fixed = TRUE)
  expect_match(h, paste0("We read 'Not yet' as YES (124 rows): ", nal_note), fixed = TRUE)
  expect_match(h, "2 Adjusted", fixed = TRUE)
  expect_false(grepl("DRAFT", h, fixed = TRUE))
  # The verdict: the same with and without the findings, and a Critical beside them still blocks.
  expect_false(mebr:::bexis_eval(rep))
  expect_identical(mebr:::bexis_eval(rep), mebr:::bexis_eval(nal_empty_report()))
  crit <- rep
  crit$METADATA$Critical$ERRORS[["LICENCE_NOT_ACCEPTED"]] <-
    list(errors = data.frame(row = 1L, stringsAsFactors = FALSE), reference = "x")
  expect_true(mebr:::bexis_eval(crit))
})

test_that("the several-values card shows the reason on its own line under the list", {
  nal_reset_log()
  rep <- nal_route2(data.frame(Species_trait = c("Not yet", "Will be provided later"),
                               stringsAsFactors = FALSE))
  et <- mebr:::build_error_table(rep, after_build = FALSE)
  fl <- data.frame(sheet = et$Sheet, column = et$Column, severity = et$Severity, flag_code = et$Flag,
                   detail = et$Issue, stringsAsFactors = FALSE)
  raw <- nal_html(mebr:::.render_flags_accordion(fl))
  expect_match(raw, paste0("<div class=\"fline\">", nal_note, "</div>"), fixed = TRUE)
  expect_gte(lengths(regmatches(raw, gregexpr("fline-b", raw, fixed = TRUE))), 2L)
})

test_that("the new lines keep to the app's voice", {
  nal_reset_log()
  rep <- nal_route2(data.frame(Licence = c("CC-BY 4.0", "CC0 1.0"), Species_trait = c("Not yet", "Later"),
                               Species_composition = c("Not yet", "Will be provided later"),
                               stringsAsFactors = FALSE))
  txt <- unlist(lapply(nal_entries(rep), nal_lines))
  expect_false(any(grepl(nal_dash, txt)))
  expect_false(any(grepl("\\bfire[sd]?\\b|\\breadings?\\b|\\bplease\\b", txt, ignore.case = TRUE)))
  expect_false(any(grepl("(?<!submission )\\btemplate", txt, perl = TRUE, ignore.case = TRUE)))
  expect_false(grepl(nal_dash, nal_note))
})

test_that("end to end: a licence 'CC-BY 4.0' and a promise 'Not yet' are Adjusted once each, and the verdict is the control's", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  st  <- nal_check(nal_example_file(list(Licence = "CC-BY 4.0", Species_trait = "Not yet")))
  ctl <- nal_check(nal_example_file(list(Licence = "CC-BY", Species_trait = "YES")))
  id <- names(st$verdicts)[1]
  # The package carries the template's values; the rewrites themselves are as before.
  expect_identical(st$norm$data[[id]]$Metadata$Licence[1], "CC-BY")
  expect_identical(st$norm$data[[id]]$Metadata$Species_trait[1], "YES")
  expect_identical(st$norm_orig[[id]]$Metadata$Licence[1], "CC-BY 4.0")
  f <- nal_flags_csv(st); fc <- nal_flags_csv(ctl)
  hit <- f[f$flag_code == nal_code, , drop = FALSE]
  expect_identical(nrow(hit), 2L)
  expect_setequal(paste(hit$sheet, hit$severity, hit$kind, hit$column),
                  c("METADATA Adjusted advisory Licence", "METADATA Adjusted advisory Species_trait"))
  said <- setNames(hit$detail, hit$column)
  expect_true(startsWith(said[["Licence"]],
                         paste0(nal_means, "\nWe read 'CC-BY 4.0' as CC-BY (1 row).")))
  expect_true(startsWith(said[["Species_trait"]], paste0(
    nal_means, "\nWe read 'Not yet' as YES (1 row): ", nal_note)))
  expect_false(nal_code %in% fc$flag_code)
  # No verdict moves, and nothing else in the findings does; the Adjusted count goes up by two.
  expect_identical(unname(st$verdicts), unname(ctl$verdicts))
  expect_identical(nal_keys(f), nal_keys(fc))
  n <- function(fl, lv) sum(fl$severity == lv)
  for (lv in c("Critical", "Major", "Minor"))
    expect_identical(n(f, lv), n(fc, lv), info = lv)
  expect_identical(n(f, "Adjusted"), n(fc, "Adjusted") + 2L)
  # The records are still there for the Transformations tab, as before.
  recs <- st$state_after_clean$transform_records_at_clean[[id]]
  sp <- Filter(function(r) identical(r$stage, "canonicalise_special"), recs)
  expect_setequal(vapply(sp, function(r) paste(r$column, r$original, r$canonical), ""),
                  c("Licence CC-BY 4.0 CC-BY", "Species_trait Not yet Yes"))
})
