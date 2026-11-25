test_that("mdb_config validates its inputs", {
  expect_error(mdb_config(), "data_dir")
  expect_error(mdb_config("no_such_dir_xyz_123", tempdir()), "does not exist")
  cfg <- mdb_config(tempdir(), tempdir())
  expect_s3_class(cfg, "mdb_config")
  expect_false(cfg$validate_only)
  expect_true(is.integer(cfg$reference_year))
  expect_error(mdb_config(tempdir(), tempdir(), run_tag = c("a", "b")), "run_tag")
})

test_that("mdb_config accepts a single file, not only a folder", {
  f <- test_path("fixtures", "ExamplePass.xlsx")
  cfg <- mdb_config(f, tempdir())
  expect_identical(normalizePath(cfg$data_dir, mustWork = FALSE),
                   normalizePath(dirname(f),  mustWork = FALSE))
  # file_filter is now an anchored, regex-escaped exact match for the basename
  expect_match(basename(f), cfg$file_filter)
})

test_that("print.mdb_config returns its input invisibly", {
  cfg <- mdb_config(tempdir(), tempdir())
  expect_output(print(cfg), "mdb_config")
  expect_identical(withVisible(print(cfg))$visible, FALSE)
})

test_that("a single-file data_dir matches only that exact file", {
  d <- tempfile("mebr_sf_"); dir.create(d)
  target <- file.path(d, "site (1).xlsx")   # name with regex metacharacters
  file.create(target)
  file.create(file.path(d, "xsite (1).xlsx"))  # sibling: a substring match would also catch it
  cfg <- mdb_config(target, tempdir())
  bn  <- basename(list.files(d))
  sel <- bn[grepl(paste(cfg$file_filter, collapse = "|"), bn)]
  expect_identical(sel, "site (1).xlsx")
})
