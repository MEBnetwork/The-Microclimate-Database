test_that("full run builds a BEXIS archive that decrypts to the assembled DATA", {
  skip_on_cran()
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")

  f   <- test_path("fixtures", "ExamplePass.xlsx")
  out <- tempfile("mebr_full_"); dir.create(out)
  cfg <- mdb_config(f, out, reference_year = 2026L)
  st  <- suppressWarnings(suppressMessages(run_pipeline(cfg)))
  expect_equal(unname(st$verdicts), "PASS")

  pass <- list.dirs(out, recursive = TRUE)
  pass <- pass[grepl("PASS.ExamplePass$", pass)][1]
  expect_true(!is.na(pass) && dir.exists(pass))

  plain <- readRDS(list.files(file.path(pass, "data"), "dataset[.]rds$",
                              full.names = TRUE)[1])
  zp <- list.files(file.path(pass, "data"), "BEXIS.*[.]zip$", full.names = TRUE)[1]
  td <- tempfile("dec_"); dir.create(td)
  utils::unzip(zp, exdir = td)
  rds <- list.files(td, "[.]rds$", recursive = TRUE, full.names = TRUE)[1]
  dec <- decrypt_bexis(rds)
  expect_identical(dec$DATA, plain$DATA)
})
