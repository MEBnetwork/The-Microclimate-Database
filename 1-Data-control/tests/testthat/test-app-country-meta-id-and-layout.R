# Three-letter country codes, the build button's own line, the meta_id beside
# row numbers, the list of sensors with no height, progress messages without a
# counter and the order of the location findings. These tests pin the
# behaviour; one section per change.

skip_if_not_installed("shiny")

l21_html <- function(x) paste(as.character(shiny::tagList(x)), collapse = " ")
# The visible text as the browser gets the markup (renderTags writes it unbroken).
l21_text <- function(x) trimws(gsub("[[:space:]]+", " ",
  gsub("<[^>]+>", "", as.character(htmltools::renderTags(x)$html))))
# The cells of every table row in some HTML, as a list of character vectors.
l21_rows <- function(h) {
  tr <- regmatches(h, gregexpr("(?s)<tr>.*?</tr>", h, perl = TRUE))[[1]]
  lapply(tr, function(r) {
    cells <- regmatches(r, gregexpr("(?s)<t[hd][^>]*>(.*?)</t[hd]>", r, perl = TRUE))[[1]]
    gsub("<[^>]+>", "", cells)
  })
}
# WCAG contrast ratio of two "#rgb" or "#rrggbb" colours.
l21_contrast <- function(a, b) {
  rgb <- function(h) {
    h <- sub("^#", "", h)
    if (nchar(h) == 3L) h <- paste0(strsplit(h, "")[[1]], strsplit(h, "")[[1]], collapse = "")
    strtoi(substring(h, c(1, 3, 5), c(2, 4, 6)), 16L) / 255
  }
  lum <- function(h) {
    v <- rgb(h)
    v <- ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4)
    sum(c(0.2126, 0.7152, 0.0722) * v)
  }
  la <- lum(a); lb <- lum(b)
  (max(la, lb) + 0.05) / (min(la, lb) + 0.05)
}

# =============================================================================
# A three-letter Country_code is written as its two-letter code in
# the submission package, and recorded
# =============================================================================

# ExamplePass (one Belgian site at 51.18 / 4.42) with its country, and optionally
# its coordinates, replaced.
l21_example <- function(cc, lat = NULL, lon = NULL, env = parent.frame()) {
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  dir <- withr::local_tempdir(.local_envir = env)
  wb <- openxlsx::loadWorkbook(fx)
  hdr <- names(openxlsx::read.xlsx(wb, "Metadata", rows = 1:2))
  put <- list(Country_code = cc, Latitude = lat, Longitude = lon)
  for (col in names(put))
    if (!is.null(put[[col]]))
      openxlsx::writeData(wb, "Metadata", put[[col]], startCol = which(hdr == col),
                          startRow = 2L, colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  dir
}
l21_check <- function(dir, env = parent.frame()) {
  out <- withr::local_tempdir(.local_envir = env)
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  attr(st, "out") <- out
  st
}
# The findings the check wrote (_FLAGS.csv), as a data frame.
l21_flags_csv <- function(st) {
  f <- list.files(attr(st, "out"), "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  utils::read.csv(f[[1]], stringsAsFactors = FALSE)
}
l21_reset_log <- function(env = parent.frame()) {
  tenv <- mebr:::.transform_env
  old <- tenv$records
  tenv$records <- list()
  withr::defer(tenv$records <- old, envir = env)
}

test_that("a three-letter code is written as its two-letter code, and nothing else in the column", {
  l21_reset_log()
  md <- data.frame(Country_code = c("ARG", "AR", "ar", "XYZ", "BEL", "", NA, " arg ", "NA"),
                   Latitude = 1:9, Longitude = 1:9, stringsAsFactors = FALSE)
  ppl <- data.frame(Country_code = "ARG", stringsAsFactors = FALSE)
  nd <- list(X = list(Metadata = md, People = ppl))
  out <- suppressMessages(mebr:::normalise_country_code_batch(nd))
  expect_identical(out$X$Metadata$Country_code,
                   c("AR", "AR", "ar", "XYZ", "BE", "", NA, "AR", "NA"))
  # Only the cells that were a three-letter code with a two-letter code changed.
  expect_identical(out$X$Metadata$Latitude, md$Latitude)
  expect_identical(out$X$People, ppl)
  # The submitted copy the caller holds is not touched (the workbook is written from it).
  expect_identical(nd$X$Metadata$Country_code[1], "ARG")
  # One record per code, with the rows it changed.
  tx <- mebr:::get_transformations("X")
  tx <- tx[tx$stage == "validate_geo_cc", ]
  expect_identical(sort(tx$original), c("ARG", "BEL"))
  expect_identical(tx$canonical[match(c("ARG", "BEL"), tx$original)], c("AR", "BE"))
  expect_identical(tx$n_affected[match(c("ARG", "BEL"), tx$original)], c(2L, 1L))
  expect_true(all(tx$column == "Country_code" & tx$sheet == "Metadata" & tx$kind == "canonicalise"))
  # The label the Transformations tab and the PDF use for the stage is the existing one.
  expect_identical(mebr:::plain_stage_label("validate_geo_cc"), "Standardised country codes")
})

test_that("the column is found as the cleaning steps find it; a column without codes is left alone", {
  l21_reset_log()
  md <- data.frame(`Country code` = c("ARG", "ARG"), check.names = FALSE, stringsAsFactors = FALSE)
  out <- suppressMessages(mebr:::normalise_country_code_batch(list(Y = list(Metadata = md))))
  expect_identical(out$Y$Metadata[["Country code"]], c("AR", "AR"))
  none <- data.frame(Site = c("ARG", "BEL"), stringsAsFactors = FALSE)
  expect_identical(mebr:::normalise_country_code_batch(list(Z = list(Metadata = none)))$Z$Metadata, none)
  num <- data.frame(Country_code = c(1, 2))
  expect_identical(mebr:::normalise_country_code_batch(list(Z = list(Metadata = num)))$Z$Metadata, num)
  # A dataset with no sheets passes through.
  expect_silent(mebr:::normalise_country_code_batch(list(Q = list())))
})

test_that("mdb_explain follows a three-letter country code through the same step", {
  ex <- mebr::mdb_explain("Metadata", "COUNTRY_CODE", "ARG")
  expect_identical(ex$final, "AR")
  expect_null(ex$code)                                        # no levels finding: it is converted first
  expect_true(any(grepl("ARG becomes AR", ex$steps$what, fixed = TRUE)))
  # A code that is not a three-letter one with a two-letter code is as it was.
  expect_identical(mebr::mdb_explain("Metadata", "COUNTRY_CODE", "BE")$final, "BE")
  expect_identical(mebr::mdb_explain("Metadata", "COUNTRY_CODE", "XYZ")$code, "SCHEMA_LEVELS_VIOLATION")
  # Another column is not touched.
  expect_identical(mebr::mdb_explain("Metadata", "SITE_ID", "ARG")$final, "ARG")
})

test_that("the PDF's location note reads as approved, with the file's own codes", {
  gr <- list(normalised_codes = list(status = "flag", mapping = c(ARG = "AR")))
  n <- mebr:::geo_to_notes(gr)
  expect_identical(n[1], "== COUNTRY CODE FORMAT ==")
  # Finding: the first two sentences. Action: the last. No Why.
  expect_identical(n[2], paste0("  'ARG' is a three-letter country code. The template uses ",
                                "two-letter codes, so we changed it to 'AR' in your submission."))
  expect_identical(n[3], "  Action: Nothing to do; you can use two-letter codes in your file next time.")
  expect_length(n, 3L)
  expect_false(any(grepl("Why", n)))
  # The three sentences together are the whole note.
  expect_identical(paste(trimws(n[2]), sub("^ *Action: *", "", n[3])),
                   paste0("'ARG' is a three-letter country code. The template uses two-letter ",
                          "codes, so we changed it to 'AR' in your submission. Nothing to do; ",
                          "you can use two-letter codes in your file next time."))
  # Two codes: each is named with its own two-letter code, one Action.
  n2 <- mebr:::geo_to_notes(list(normalised_codes = list(status = "flag",
                                                         mapping = c(ARG = "AR", BEL = "BE"))))
  expect_match(n2[2], "'ARG' is a three-letter country code.*changed it to 'AR'")
  expect_match(n2[3], "'BEL' is a three-letter country code.*changed it to 'BE'")
  expect_length(grep("Action:", n2), 1L)
  # No en or em dash in the note.
  expect_false(any(grepl(paste0("[", intToUtf8(c(0x2013, 0x2014)), "]"), n)))
  # And the PDF parses the section into a Finding and an Action, no Why (the Rmd
  # classifies a line by its label). The test checks only that the Rmd has a
  # title for the section.
  rmd <- paste(readLines(test_path("..", "..", "inst", "report", "pipeline_report.Rmd"), warn = FALSE),
               collapse = "\n")
  skip_if_not(nzchar(rmd), "package sources not available")
  expect_match(rmd, "\"COUNTRY CODE FORMAT\"       = \"Country code format\"", fixed = TRUE)
})

test_that("the location note is still written when the cleaning step did the conversion", {
  l21_reset_log()
  md <- data.frame(Latitude = 50.9, Longitude = 4.4, Country_code = "BEL", EPSG = 4326L,
                   stringsAsFactors = FALSE)
  # A direct call on raw data converts on its own working copy, as before.
  raw <- suppressMessages(mebr:::validate_geo(list(Metadata = md)))
  expect_identical(raw$normalised_codes$mapping, c(BEL = "BE"))
  # After the cleaning step the data holds BE, and the note comes from the log.
  clean <- suppressMessages(mebr:::normalise_country_code_batch(list(D = list(Metadata = md))))
  expect_identical(clean$D$Metadata$Country_code, "BE")
  after <- suppressMessages(mebr:::validate_geo(clean$D, identifier = "D"))
  expect_identical(after$normalised_codes$mapping, c(BEL = "BE"))
  expect_identical(after$normalised_codes$status, "flag")
  expect_match(mebr:::geo_to_notes(after)[2], "'BEL' is a three-letter country code", fixed = FALSE)
  # A dataset with no conversion has no note.
  l21_reset_log()
  ok <- suppressMessages(mebr:::validate_geo(list(Metadata = transform(md, Country_code = "BE")),
                                             identifier = "D"))
  expect_null(ok$normalised_codes)
})

test_that("the country match and the swap check give the same answers on 'ARG' and on 'AR'", {
  skip_if_not_installed("sf")
  skip_if_not_installed("rnaturalearth")
  clear_geo_cache()
  withr::defer(clear_geo_cache())
  l21_reset_log()
  set.seed(7)
  # Eight sites in Patagonia (Argentina), declared "ARG".
  pat <- data.frame(Latitude = -41 + runif(8, 0, 0.5), Longitude = -71.5 + runif(8, 0, 0.5),
                    Country_code = "ARG", EPSG = 4326L, stringsAsFactors = FALSE)
  cases <- list(
    # Latitude and longitude in each other's columns: the swap check flags it.
    swapped = transform(pat, Latitude = pat$Longitude, Longitude = pat$Latitude),
    # Two of the sites are in Chile (and one in Uruguay): the country match flags it.
    mismatch = rbind(pat, data.frame(Latitude = c(-33.4, -33.6, -34.9),
                                     Longitude = c(-70.7, -70.5, -56.2),
                                     Country_code = "ARG", EPSG = 4326L)),
    # Nothing wrong: both checks pass, on either spelling.
    clean = pat)
  expect_flag <- c(swapped = "latlon_swap", mismatch = "country_match", clean = NA)
  for (nm in names(cases)) {
    ar <- cases[[nm]]
    as_sent <- suppressMessages(mebr:::validate_geo(list(Metadata = ar), identifier = "S"))
    cleaned <- suppressMessages(mebr:::normalise_country_code_batch(list(C = list(Metadata = ar))))
    expect_true(all(cleaned$C$Metadata$Country_code == "AR"), info = nm)
    after <- suppressMessages(mebr:::validate_geo(cleaned$C, identifier = "C"))
    # The comparison is not of two empty results: the case's own check flags.
    if (!is.na(expect_flag[[nm]]))
      expect_identical(as_sent[[expect_flag[[nm]]]]$status, "flag", info = nm)
    else
      expect_true(all(c(as_sent$latlon_swap$status, as_sent$country_match$status) == "pass"), info = nm)
    for (k in c("latlon_swap", "country_match", "range", "crs_plausibility",
                "spatial_outliers", "post_swap"))
      expect_identical(after[[k]], as_sent[[k]], info = paste(nm, k))
    expect_identical(attr(after, "data_sheet"), attr(as_sent, "data_sheet"))
  }
})

test_that("end to end: the check cleans ARG to AR, keeps the submitted copy, and records it", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  st <- l21_check(l21_example("BEL"))
  id <- names(st$verdicts)[1]
  expect_identical(unname(st$verdicts), "PASS")
  expect_identical(st$norm$data[[id]]$Metadata$Country_code[1], "BE")          # what is packaged
  expect_identical(st$norm_orig[[id]]$Metadata$Country_code[1], "BEL")         # what the workbook shows
  recs <- st$state_after_clean$transform_records_at_clean[[id]]
  stages <- vapply(recs, function(r) as.character(r$stage), "")
  rec <- recs[[which(stages == "validate_geo_cc")[1]]]
  expect_identical(c(rec$original, rec$canonical, rec$column), c("BEL", "BE", "Country_code"))
  expect_identical(st$geo_results[[id]]$normalised_codes$mapping, c(BEL = "BE"))
  expect_match(st$batch_tr$notes[[id]][2], "'BEL' is a three-letter country code", fixed = FALSE)
  # The same file declared "BE" has no record and no note, and the same location checks.
  ctl <- l21_check(l21_example("BE"))
  idc <- names(ctl$verdicts)[1]
  expect_false("validate_geo_cc" %in% vapply(ctl$state_after_clean$transform_records_at_clean[[idc]],
                                             function(r) as.character(r$stage), ""))
  expect_null(ctl$geo_results[[idc]]$normalised_codes)
  for (k in c("latlon_swap", "country_match", "range", "spatial_outliers"))
    expect_identical(st$geo_results[[id]][[k]], ctl$geo_results[[idc]][[k]], info = k)
  # The findings are the same set, bar one: the code is converted before the
  # schema's levels check, so a three-letter code is no longer a COUNTRY_CODE
  # levels finding (the "nothing to do" of the note), and the only addition is
  # the Adjusted finding that says it was converted (GEO_COUNTRY_CODE_ADJUSTED,
  # tested in test-country-code-adjusted.R). The control, declared "BE", has
  # none.
  f_st <- l21_flags_csv(st); f_ctl <- l21_flags_csv(ctl)
  expect_identical(sort(paste(f_st$flag_code, f_st$column)[f_st$flag_code != "GEO_COUNTRY_CODE_ADJUSTED"]),
                   sort(paste(f_ctl$flag_code, f_ctl$column)))
  expect_identical(sum(f_st$flag_code == "GEO_COUNTRY_CODE_ADJUSTED"), 1L)
  expect_false("GEO_COUNTRY_CODE_ADJUSTED" %in% f_ctl$flag_code)
  expect_false(any(l21_flags_csv(st)$flag_code == "SCHEMA_LEVELS_VIOLATION" &
                     toupper(l21_flags_csv(st)$column) == "COUNTRY_CODE"))
})

test_that("end to end: the package carries AR, the workbook's METADATA sheet still says ARG, and the correction is listed", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  out <- withr::local_tempdir()
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(l21_example("BEL"), out, reference_year = 2026L)))))
  expect_identical(unname(st$verdicts), "PASS")
  pass <- list.dirs(out, recursive = TRUE)
  pass <- pass[grepl("PASS.ExamplePass$", pass)][1]
  # The package: BEXIS data and csv.
  plain <- readRDS(list.files(file.path(pass, "data"), "dataset[.]rds$", full.names = TRUE)[1])
  expect_identical(unique(plain$DATA$METADATA$COUNTRY_CODE), "BE")
  csv <- list.files(file.path(pass, "data", "csv"), "metadata[.]csv$", full.names = TRUE)
  csv <- csv[!grepl("vegetation", basename(csv))][1]
  d <- utils::read.csv(csv, check.names = FALSE, stringsAsFactors = FALSE)
  expect_identical(unique(d[[grep("country", names(d), ignore.case = TRUE)[1]]]), "BE")
  # The workbook shows the file as sent, and lists the change.
  wb <- list.files(pass, "_for_review[.]xlsx$", full.names = TRUE)[1]
  md <- openxlsx::read.xlsx(wb, "METADATA")
  expect_identical(unique(md[[grep("country_code", names(md), ignore.case = TRUE)[1]]]), "BEL")
  tx <- openxlsx::read.xlsx(wb, "Transformations")
  hit <- tx[tx$Stage == "Standardised country codes", ]
  expect_identical(nrow(hit), 1L)
  expect_identical(c(hit$Original, hit$Canonical), c("BEL", "BE"))
})

# =============================================================================
# "Show me the Major findings" on its own line above the choice, filled
# =============================================================================

l21_gate <- function(n) mebr:::.banner_major_gate(n, locked = shiny::div("locked"),
                                                  live = shiny::div("live"), note = shiny::div("note"))

test_that("the button has a line of its own, above the choice, filled, with the same label and action", {
  for (n in c(5L, 1L)) {
    h <- l21_html(l21_gate(n))
    label <- if (n == 1L) "Show me the Major finding" else "Show me the Major findings"
    # Its own line: a block whose only child is the button.
    line <- regmatches(h, regexpr("(?s)<div class=\"ab-decision-show\">.*?</div>", h, perl = TRUE))
    expect_length(line, 1L)
    expect_identical(gsub("[[:space:]]+", " ", trimws(gsub("<button.*</button>", "", line))),
                     "<div class=\"ab-decision-show\"> </div>")
    # The label and the click action (class and tab) are as they were.
    expect_match(line, sprintf(">%s</button>", label), fixed = TRUE)
    expect_match(line, "mebr-tab-link mebr-show-major\" data-tab=\"Findings\"", fixed = TRUE)
    # A filled button, not an outline one.
    expect_match(line, "class=\"btn btn-major btn-sm ", fixed = TRUE)
    expect_false(grepl("outline", line, fixed = TRUE))
    # Below the explanation, above the choice.
    expect_lt(regexpr("ab-decision-why", h, fixed = TRUE), regexpr("ab-decision-show", h, fixed = TRUE))
    expect_lt(regexpr("ab-decision-show", h, fixed = TRUE), regexpr("name=\"major_choice\"", h, fixed = TRUE))
    # The explanation no longer carries it on its line.
    why <- regmatches(h, regexpr("(?s)<div class=\"ab-decision-why\">.*?</div>", h, perl = TRUE))
    expect_false(grepl("button", why, fixed = TRUE))
    expect_match(why, "such as a value that looks wrong.", fixed = TRUE)
  }
  # The choice under it is the same two answers.
  h <- l21_html(l21_gate(5L))
  expect_match(h, "value=\"as_is\"", fixed = TRUE)
  expect_match(h, "value=\"correct\"", fixed = TRUE)
})

test_that("the button takes the Major colour and its text is legible in light and dark mode", {
  src <- paste(readLines(test_path("..", "..", "R", "app_ui.R"), warn = FALSE), collapse = "\n")
  skip_if_not(nzchar(src), "package sources not available")
  # The class the button carries is styled from the button variables.
  expect_match(src, ".btn.btn-major{--bs-btn-color:var(--sev-major-solid-fg);", fixed = TRUE)
  # A theme's block of colour variables, from its first variable to the last Major one.
  tok <- function(theme_open) {
    blk <- regmatches(src, regexpr(paste0("(?s)", theme_open, ".*?--sev-major-solid-hover"),
                                   src, perl = TRUE))
    expect_length(blk, 1L)
    get <- function(key) sub(paste0("(?s).*", key, ":(#[0-9a-fA-F]{3,6});.*"), "\\1", blk, perl = TRUE)
    list(solid = get("--sev-major-solid"), fg = get("--sev-major-solid-fg"),
         major = get("--sev-major-fg"))
  }
  light <- tok(":root\\{--sev-crit-bg")
  dark  <- tok("\\[data-bs-theme=dark\\]\\{--sev-crit-bg")
  # Legible: text on the fill at 4.5:1 or better, in both themes.
  expect_gte(l21_contrast(light$fg, light$solid), 4.5)
  expect_gte(l21_contrast(dark$fg, dark$solid), 4.5)
  # The app's own Major colour: in the dark theme exactly, in the light theme the
  # same amber one step darker (white on #a8690a itself is 4.48:1).
  expect_identical(tolower(dark$solid), tolower(dark$major))
  expect_identical(tolower(light$major), "#a8690a")
  rgbv <- function(h) strtoi(substring(sub("^#", "", h), c(1, 3, 5), c(2, 4, 6)), 16L)
  ratio <- rgbv(light$solid) / rgbv(light$major)
  expect_true(all(ratio < 1 & ratio > 0.8))
  expect_lt(diff(range(ratio)), 0.03)
  # Dark mode: dark text on the light amber.
  expect_gt(l21_contrast(dark$fg, dark$solid), l21_contrast("#ffffff", dark$solid))
})

# =============================================================================
# The height card's table has a meta_id column after Row, lists
# every sensor in workbook row order, and scrolls past ten rows
# =============================================================================

l21_md <- function(n, meas = "TEMPERATURE", meta_id = TRUE) {
  d <- data.frame(RAW_DATA_IDENTIFIER = sprintf("S%02d_T1", seq_len(n)),
                  LOGGER_CODE = sprintf("L%02d", seq_len(n)), SENSOR_CODE = "T1",
                  MICROCLIMATE_MEASUREMENT = meas, SITE_ID = sprintf("SITE%d", seq_len(n)),
                  stringsAsFactors = FALSE)
  if (meta_id) d$META_ID <- 100L + seq_len(n)
  d
}

test_that("the table gets meta_id, the template's own name, right after Row", {
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  # The label is the template's own name for the column (the Metadata sheet's first header).
  expect_identical(mebr:::.META_ID_LABEL,
                   names(openxlsx::read.xlsx(fx, "Metadata", rows = 1:2))[1])
  md <- l21_md(3)
  rows <- l21_rows(l21_html(mebr:::.app_height_missing_table(list(rows = 1:3), md)))
  expect_identical(rows[[1]], c("Row", "meta_id", "Raw_data_identifier", "Site", "Logger",
                                "Sensor", "Measurement"))
  expect_identical(rows[[2]], c("2", "101", "S01_T1", "SITE1", "L01", "T1", "TEMPERATURE"))
  expect_identical(rows[[4]], c("4", "103", "S03_T1", "SITE3", "L03", "T1", "TEMPERATURE"))
})

test_that("the column is matched loosely by name; no column, an empty cell", {
  md <- l21_md(2, meta_id = FALSE)
  for (nm in c("meta_id", "Meta_ID", "META ID", "meta_id*")) {
    m <- md; m[[nm]] <- c(" 7 ", NA)
    rows <- l21_rows(l21_html(mebr:::.app_height_missing_table(list(rows = 1:2), m)))
    expect_identical(rows[[2]][2], "7", info = nm)         # trimmed
    expect_identical(rows[[3]][2], "", info = nm)          # a blank cell is empty
    expect_identical(rows[[1]][2], "meta_id", info = nm)
  }
  rows <- l21_rows(l21_html(mebr:::.app_height_missing_table(list(rows = 1:2), md)))
  expect_identical(rows[[1]][1:3], c("Row", "meta_id", "Raw_data_identifier"))
  expect_identical(rows[[2]], c("2", "", "S01_T1", "SITE1", "L01", "T1", "TEMPERATURE"))
  expect_identical(rows[[3]], c("3", "", "S02_T1", "SITE2", "L02", "T1", "TEMPERATURE"))
})

test_that("all sensors are listed in row order, the temperature ones included, and the box scrolls", {
  # 68 sensors: the first 30 measure soil moisture, the other 38 temperature.
  # The missing-height card lists every sensor in a scrolling table. Finding all
  # 38 temperature rows shows that it is not cut off after ten soil rows.
  md <- l21_md(68)
  md$MICROCLIMATE_MEASUREMENT <- c(rep("SOIL_MOISTURE", 30), rep("TEMPERATURE", 38))
  tbl <- mebr:::.app_height_missing_table(list(rows = 1:68), md)
  h <- l21_html(tbl)
  rows <- l21_rows(h)
  expect_length(rows, 69L)                                       # the header and every sensor
  expect_identical(vapply(rows[-1], `[`, "", 1L), as.character(2:69))       # in workbook row order
  meas <- vapply(rows[-1], `[`, "", 7L)
  expect_identical(sum(meas == "SOIL_MOISTURE"), 30L)
  expect_identical(sum(meas == "TEMPERATURE"), 38L)
  # No "...and N more" line: every row is listed.
  expect_false(grepl("more.", h, fixed = TRUE))
  expect_false(grepl("…", h, fixed = TRUE))
  # The box scrolls vertically, about ten rows (a 24px header and 20px rows) showing,
  # the header staying in view.
  expect_match(h, "mebr-height-missing mebr-height-scroll", fixed = TRUE)
  mh <- as.numeric(sub(".*max-height:([0-9]+)px.*", "\\1", h))
  expect_true(mh >= 24 + 10 * 20 && mh < 24 + 11 * 20 + 20)
  expect_match(h, "overflow-y:auto", fixed = TRUE)
  expect_match(h, "position:sticky;top:0", fixed = TRUE)
  # In the rows' order even when the question gives them in another.
  shuf <- l21_rows(l21_html(mebr:::.app_height_missing_table(list(rows = c(5L, 2L, 9L)), l21_md(9))))
  expect_identical(vapply(shuf[-1], `[`, "", 1L), c("3", "6", "10"))
})

test_that("up to ten rows the table does not scroll; from eleven it does", {
  for (n in c(1L, 10L)) {
    h <- l21_html(mebr:::.app_height_missing_table(list(rows = seq_len(n)), l21_md(n)))
    expect_length(l21_rows(h), n + 1L)
    expect_false(grepl("max-height", h, fixed = TRUE), info = n)
    expect_false(grepl("mebr-height-scroll", h, fixed = TRUE), info = n)
    expect_false(grepl("position:sticky", h, fixed = TRUE), info = n)
  }
  h11 <- l21_html(mebr:::.app_height_missing_table(list(rows = 1:11), l21_md(11)))
  expect_length(l21_rows(h11), 12L)
  expect_match(h11, "max-height", fixed = TRUE)
})

test_that("the card shows the whole list, and the rest of the card is as it was", {
  md <- l21_md(68)
  md$MICROCLIMATE_MEASUREMENT <- "TEMPERATURE"
  d <- mebr:::detect_missing_heights(list(Metadata = transform(md, SENSOR_HEIGHT = NA_real_)))[[1]]
  h <- l21_html(mebr:::.app_verify_card_missing_height(d, md))
  expect_length(l21_rows(h), 69L)
  # The lead only names the problem ("68 sensors have no height."), without the
  # instruction "If they all sit at the same height, enter it here; if not, add
  # the heights to your file and upload it again."
  expect_match(h, "68 sensors have no height.", fixed = TRUE)
  expect_false(grepl("enter it here; if not", h, fixed = TRUE))
  expect_lt(regexpr("<table", h, fixed = TRUE), regexpr("verify_height_value", h, fixed = TRUE))
})

# =============================================================================
# The check's progress messages drop the "(check N of ~16)" counter and keep
# their text
# =============================================================================

test_that("a progress message in the checks has its text and no counter", {
  rv <- list(proc = TRUE, stage_max = 3L, mode = "validate", review = FALSE,
             verdicts = NULL)
  # The caption as the browser gets it, with no space before the colon.
  # Otherwise, with the stage name and the colon on separate lines in the
  # markup, the browser would show one. It is compared as written, and
  # test-country-code-adjusted.R checks the markup itself.
  cap <- function(substep) l21_text(mebr:::.render_stepper_caption(rv, substep))
  expect_identical(cap("[validate] schema"), "Checking: columns and values")
  expect_identical(cap("[validate] geo"), "Checking: site locations")
  expect_identical(cap("[validate] translate_errors"), "Checking: writing up the findings")
  expect_identical(cap("[validate] verdict tally: PASS=1 FAIL=0 REJECTED=0 UNKNOWN=0"),
                   "Checking: the verdict")
  expect_identical(cap(NULL), "Checking: Running the checks")
  # No counter in any form, for any sub-step.
  for (s in c(paste("[validate]", names(mebr:::.APP_VALIDATE_LABEL)), NA)) {
    txt <- cap(if (is.na(s)) NULL else s)
    expect_false(grepl("[0-9]", txt), info = s)
    expect_false(grepl("of ~|check [0-9]|\\([0-9]|[0-9]/[0-9]", txt), info = s)
  }
  # The other stages' messages are as they were.
  rv$stage_max <- 1L
  expect_identical(cap(NULL), "Loading: Reading your file")
})

test_that("the counter and what built it are gone", {
  expect_identical(names(formals(mebr:::.render_stepper_caption)), c("rv", "substep"))
  ns <- asNamespace("mebr")
  expect_false(exists(".app_validate_count", envir = ns, inherits = FALSE))
  expect_false(exists(".APP_VALIDATE_STEPS", envir = ns, inherits = FALSE))
  for (f in c("app_server.R", "app_backend.R")) {
    src <- paste(readLines(test_path("..", "..", "R", f), warn = FALSE), collapse = "\n")
    skip_if_not(nzchar(src), "package sources not available")
    expect_false(grepl("check %d of", src, fixed = TRUE), info = f)
    expect_false(grepl("vcount", src, fixed = TRUE), info = f)
  }
})

# =============================================================================
# On the Findings tab, within each severity, the location findings come first
# =============================================================================

l21_flags <- function() {
  data.frame(
    severity  = c("Minor", "Critical", "Minor", "Major", "Major", "Adjusted", "Minor",
                  "Adjusted", "Critical", "Major"),
    flag_code = c("SCHEMA_X1", "SCHEMA_C1", "GEO_SPATIAL_OUTLIER", "SCHEMA_M1",
                  "GEO_COUNTRY_MISMATCH", "LOGGER_TYPE_CANONICALISED", "SCHEMA_X2",
                  "GEO_DECIMAL_ADJUSTED", "GEO_RANGE_VIOLATION", "SCHEMA_M2"),
    sheet = "METADATA", column = NA_character_, stringsAsFactors = FALSE)
}

test_that("location findings lead within each severity; the severities keep their order", {
  s <- mebr:::.sort_by_severity(l21_flags())
  expect_identical(s$flag_code, c(
    "GEO_RANGE_VIOLATION", "SCHEMA_C1",                                   # Critical
    "GEO_DECIMAL_ADJUSTED", "LOGGER_TYPE_CANONICALISED",                  # Adjusted
    "GEO_COUNTRY_MISMATCH", "SCHEMA_M1", "SCHEMA_M2",                     # Major
    "GEO_SPATIAL_OUTLIER", "SCHEMA_X1", "SCHEMA_X2"))                     # Minor: the location one on top
  # Critical and Major still come before Minor.
  expect_identical(s$severity, c("Critical", "Critical", "Adjusted", "Adjusted",
                                 "Major", "Major", "Major", "Minor", "Minor", "Minor"))
  # The others keep the order they came in (the sort is stable).
  expect_identical(s$flag_code[s$severity == "Major" & !grepl("^GEO_", s$flag_code)],
                   c("SCHEMA_M1", "SCHEMA_M2"))
  # A frame with no codes is still sorted by severity; a frame with no severity
  # comes back as it was.
  nocode <- l21_flags()[, c("severity", "sheet")]
  expect_identical(mebr:::.sort_by_severity(nocode)$severity,
                   c("Critical", "Critical", "Adjusted", "Adjusted", "Major", "Major", "Major",
                     "Minor", "Minor", "Minor"))
  expect_identical(mebr:::.sort_by_severity(l21_flags()[, c("flag_code", "sheet")]),
                   l21_flags()[, c("flag_code", "sheet")])
})

test_that("a Minor location finding sits at the top of the Minors on the Findings tab", {
  fl <- l21_flags()
  fl <- fl[fl$severity %in% c("Major", "Minor"), ]
  h <- l21_html(mebr:::.render_flags_accordion(fl))
  codes <- regmatches(h, gregexpr("class=\"fcode\">[A-Z0-9_]+<", h))[[1]]
  codes <- sub("class=\"fcode\">([A-Z0-9_]+)<", "\\1", codes)
  expect_identical(codes, c("GEO_COUNTRY_MISMATCH", "SCHEMA_M1", "SCHEMA_M2",
                            "GEO_SPATIAL_OUTLIER", "SCHEMA_X1", "SCHEMA_X2"))
  # The sheets keep their order of worst severity first.
  two <- rbind(fl, data.frame(severity = "Critical", flag_code = "PEOPLE_C", sheet = "PEOPLE",
                              column = NA_character_, stringsAsFactors = FALSE))
  names2 <- regmatches(l21_html(mebr:::.render_flags_accordion(two)),
                       gregexpr("fgroup-name\">[A-Z]+<", l21_html(mebr:::.render_flags_accordion(two))))[[1]]
  expect_identical(sub("fgroup-name\">([A-Z]+)<", "\\1", names2), c("PEOPLE", "METADATA"))
})

test_that("the PDF's findings table is built by another route and is left as it is", {
  # The PDF draws one table per severity (render_sev_tables) in the order Critical,
  # Major, Minor, Adjusted, from build_error_table, which lists a sheet's findings in
  # the order the report holds them. It does not use .sort_by_severity.
  expect_identical(mebr:::.REPORT_TABLE_SEVERITIES, c("Critical", "Major", "Minor", "Adjusted"))
  expect_identical(mebr:::.APP_TABLE_ORDER, c("Critical", "Adjusted", "Major", "Minor"))
  src <- paste(readLines(test_path("..", "..", "R", "report_helpers.R"), warn = FALSE), collapse = "\n")
  skip_if_not(nzchar(src), "package sources not available")
  expect_false(grepl(".sort_by_severity", src, fixed = TRUE))
})

# =============================================================================
# The location findings that list rows give the meta_id beside each row
# number, in the PDF and in the review workbook
# =============================================================================

# Thirty Namibian sites and three far away in Antarctica (spatial outliers),
# with meta_ids that are not the row numbers.
l21_sites <- function() {
  set.seed(1)
  d <- data.frame(Latitude = c(-22 + runif(30, 0, 0.3), rep(-77.50, 3)),
                  Longitude = c(15.7 + runif(30, 0, 0.3), rep(162.50, 3)),
                  Country_code = "NA", EPSG = 4326L, stringsAsFactors = FALSE)
  d$meta_id <- as.character(200L + seq_len(nrow(d)))
  d
}
l21_geo <- function(d) {
  testthat::local_mocked_bindings(
    get_country_sf = function(...) stop("no outline needed here"),
    get_country_sf_buffered = function(...) stop("no outline needed here"),
    .package = "mebr", .env = parent.frame())
  suppressMessages(mebr:::validate_geo(list(Metadata = d), identifier = "M"))
}

test_that("the helper puts the meta_id beside a row number, the template's name for it", {
  f <- mebr:::.row_with_meta_id
  expect_identical(f(c(5L, 9L), c("a", "b", "c", "d", "12", "x", "y", "z", "13")),
                   c("5 (meta_id 12)", "9 (meta_id 13)"))
  expect_identical(f(5L, NULL), "5")                                   # no meta_ids: the number alone
  expect_identical(f(c(1L, 2L, 99L), c("7", "", "9")), c("1 (meta_id 7)", "2", "99"))   # blank, beyond the sheet
  expect_identical(f(5L, c("a", "b", "c", "d", "12"), shown = 6L), "6 (meta_id 12)")
  expect_identical(f(integer(0), c("1")), character(0))
})

test_that("the meta_ids come from the submitted copy of the sheet the checks read", {
  clean <- l21_sites(); sent <- l21_sites()
  clean$meta_id <- as.character(seq_len(nrow(clean)))       # a cleaning step renumbered them
  gr <- list(M = structure(list(range = list(status = "pass")), data_sheet = "Metadata"))
  out <- mebr:::.geo_attach_meta_ids(gr, list(M = list(Metadata = sent)),
                                     list(M = list(Metadata = clean)))
  expect_identical(attr(out$M, "meta_ids"), sent$meta_id)    # as submitted, not as renumbered
  # No meta_id column, a different row count, or an error result: nothing is added.
  nomid <- sent; nomid$meta_id <- NULL
  expect_null(attr(mebr:::.geo_attach_meta_ids(gr, list(M = list(Metadata = nomid)),
                                               list(M = list(Metadata = clean)))$M, "meta_ids"))
  expect_null(attr(mebr:::.geo_attach_meta_ids(gr, list(M = list(Metadata = sent[-1, ])),
                                               list(M = list(Metadata = clean)))$M, "meta_ids"))
  er <- mebr:::.geo_attach_meta_ids(list(M = list(error = "x")), list(M = list(Metadata = sent)),
                                    list(M = list(Metadata = clean)))
  expect_identical(er, list(M = list(error = "x")))
  # The column is found loosely, as the other steps find it.
  caps <- sent; names(caps)[names(caps) == "meta_id"] <- "Meta_ID"
  expect_identical(attr(mebr:::.geo_attach_meta_ids(gr, list(M = list(Metadata = caps)),
                                                    list(M = list(Metadata = clean)))$M, "meta_ids"),
                   sent$meta_id)
})

test_that("the PDF's location section gives the meta_id beside each outlier row", {
  g <- l21_geo(l21_sites())
  expect_identical(g$spatial_outliers$issues$outliers$rows, 31:33)
  # Without the meta_ids, the lines give the row number alone.
  plain <- mebr:::geo_to_notes(g)
  expect_identical(sum(grepl("^  - Row 3[123]: [0-9.]+ km from spatial median$", plain)), 3L)
  expect_false(any(grepl("meta_id", plain)))
  # With them: "Row 31 (meta_id 231): ...".
  attr(g, "meta_ids") <- l21_sites()$meta_id
  withm <- mebr:::geo_to_notes(g)
  hit <- grep("^  - Row ", withm, value = TRUE)
  expect_length(hit, 3L)
  expect_match(hit[1], "^  - Row 31 \\(meta_id 231\\): [0-9.]+ km from spatial median$")
  expect_match(hit[3], "^  - Row 33 \\(meta_id 233\\): ")
  # Nothing else in the note changed.
  expect_identical(sub(" \\(meta_id [0-9]+\\)", "", withm), plain)
})

test_that("the PDF's coordinate-range rows give the meta_id too", {
  rng <- list(status = "flag", issues = list(out_of_range = list(
    message = "2 coordinate value(s) outside valid range",
    lat_rows = c(3L, 8L), lon_rows = integer(0))))
  g <- structure(list(range = rng), meta_ids = c(letters[1:2], "m3", letters[4:7], "m8"))
  n <- mebr:::geo_to_notes(g)
  expect_true("  Affected rows: 3 (meta_id m3), 8 (meta_id m8)" %in% n)
  expect_true("  Affected rows: 3, 8" %in% mebr:::geo_to_notes(list(range = rng)))
})

test_that("the review workbook's Summary gives the meta_id beside each sample row of a location finding only", {
  g <- l21_geo(l21_sites())
  pr <- rbind(mebr:::.geo_to_per_row("M", g),
              data.frame(identifier = "M", sheet = "Metadata", row = c(3L, 4L), column = "Site_id",
                         flag_code = "SCHEMA_NUMERIC_INVALID", severity = "MAJOR",
                         detail = "x", stringsAsFactors = FALSE))
  mids <- l21_sites()$meta_id
  s <- mebr:::.build_summary_df(pr, meta_ids = mids)
  geo <- s[s[["Flag code"]] == "GEO_SPATIAL_OUTLIER", ]
  expect_identical(nrow(geo), 1L)
  # The tab row (data row + 1), then the meta_id of that data row.
  expect_identical(geo[["Sample rows"]],
                   "32 (meta_id 231), 33 (meta_id 232), 34 (meta_id 233)")
  expect_identical(geo[["Rows affected"]], "3")
  # Another finding's row list is left as it is.
  oth <- s[s[["Flag code"]] == "SCHEMA_NUMERIC_INVALID", ]
  expect_identical(oth[["Sample rows"]], "4, 5")
  # Without meta_ids the Summary is what it was.
  s0 <- mebr:::.build_summary_df(pr)
  expect_identical(s0[s0[["Flag code"]] == "GEO_SPATIAL_OUTLIER", "Sample rows"], "32, 33, 34")
  expect_identical(s[, setdiff(names(s), "Sample rows")], s0[, setdiff(names(s0), "Sample rows")])
  # More than eight rows: the first eight, then how many more.
  many <- mebr:::.summary_sample_rows(1:12, "METADATA", NULL, meta_ids = as.character(101:112))
  expect_identical(many, paste0(paste(sprintf("%d (meta_id %d)", 2:9, 101:108), collapse = ", "),
                                " (+4 more)"))
  # The rows the workbook's Summary carries for the location finding are the ones the PDF names.
  expect_true(all(c(31L, 32L, 33L) %in% pr$row[pr$flag_code == "GEO_SPATIAL_OUTLIER"]))
})

test_that("only the location findings that list rows are given the meta_id", {
  expect_setequal(mebr:::.GEO_ROW_FLAGS, c("GEO_RANGE_VIOLATION", "GEO_LATLON_SWAP",
                                           "GEO_COUNTRY_MISMATCH", "GEO_SPATIAL_OUTLIER"))
  # They are the codes .geo_to_per_row emits with rows.
  expect_true(all(mebr:::.GEO_ROW_FLAGS %in% names(mebr:::.FLAG_GLOSSARY)))
  expect_false("GEO_CRS_MISMATCH" %in% mebr:::.GEO_ROW_FLAGS)
})
