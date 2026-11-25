# The exact longitude wrap runs before the dropped-decimal repair in
# phase_clean. In the other order, a Belgian longitude one full turn off
# (-355.58 for 4.42) would be "repaired" by the decimal step to 3.5558, which is
# also in Belgium and so would be accepted, 60 km from the site, and reported as
# GEO_DECIMAL_ADJUSTED.

# Run ExamplePass (Belgium, one row at 51.18 / 4.42) through a validate-only
# check with its longitude replaced, and hand back what CLEAN left plus the
# findings a submitter sees.
.wrap_first_run <- function(longitude) {
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  out <- withr::local_tempdir(.local_envir = parent.frame())
  wb <- openxlsx::loadWorkbook(fx)
  hdr <- names(openxlsx::read.xlsx(wb, "Metadata", rows = 1:2))
  openxlsx::writeData(wb, "Metadata", longitude,
                      startCol = which(hdr == "Longitude"), startRow = 2L,
                      colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  clean <- st$state_after_clean
  id <- names(clean$norm$data)[1]
  recs <- clean$transform_records_at_clean[[id]]
  stages <- vapply(recs, function(r) as.character(r$stage), character(1))
  f <- list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  fl <- utils::read.csv(f[[1]], stringsAsFactors = FALSE)
  list(lon = as.numeric(clean$norm$data[[id]]$Metadata$Longitude),
       lat = as.numeric(clean$norm$data[[id]]$Metadata$Latitude),
       stages = stages, recs = recs, flags = fl$flag_code, verdict = unname(st$verdicts))
}

test_that("a longitude one full turn off comes back as itself, not as a moved decimal", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  r <- .wrap_first_run(-355.58)
  expect_equal(r$lon, 4.42, tolerance = 1e-9)
  expect_equal(r$lat, 51.18, tolerance = 1e-9)
  # The wrap's own record and finding, and nothing from the decimal repair.
  expect_true("normalise_longitude" %in% r$stages)
  expect_false("repair_coordinates" %in% r$stages)
  wrap <- r$recs[[which(r$stages == "normalise_longitude")[1]]]
  expect_identical(as.character(wrap$original), "-355.58")
  expect_identical(as.character(wrap$canonical), "4.42")
  expect_true("GEO_LONGITUDE_ADJUSTED" %in% r$flags)
  expect_false("GEO_DECIMAL_ADJUSTED" %in% r$flags)
  expect_identical(r$verdict, "PASS")
})

test_that("a longitude that lost its decimal point is still repaired", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  # 442 wraps to 82, far outside Belgium, so the wrap leaves it alone and the
  # decimal repair puts the point back.
  r <- .wrap_first_run(442)
  expect_equal(r$lon, 4.42, tolerance = 1e-9)
  expect_true("repair_coordinates" %in% r$stages)
  expect_false("normalise_longitude" %in% r$stages)
  expect_true("GEO_DECIMAL_ADJUSTED" %in% r$flags)
  expect_false("GEO_LONGITUDE_ADJUSTED" %in% r$flags)
  expect_identical(r$verdict, "PASS")
})
