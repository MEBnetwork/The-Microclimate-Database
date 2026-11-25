test_that("BEXIS passphrase resolves arg > env > option > placeholder", {
  old_env <- Sys.getenv("MEBR_BEXIS_PASSPHRASE", unset = NA_character_)
  old_opt <- getOption("mebr.bexis_passphrase")
  on.exit({
    if (is.na(old_env)) Sys.unsetenv("MEBR_BEXIS_PASSPHRASE")
    else Sys.setenv(MEBR_BEXIS_PASSPHRASE = old_env)
    options(mebr.bexis_passphrase = old_opt)
  }, add = TRUE)

  # default: placeholder (no real secret baked in)
  Sys.unsetenv("MEBR_BEXIS_PASSPHRASE"); options(mebr.bexis_passphrase = NULL)
  k_placeholder <- bexis_key()
  expect_identical(k_placeholder, openssl::sha256(charToRaw(.MEBR_BEXIS_PLACEHOLDER)))

  # option overrides placeholder
  options(mebr.bexis_passphrase = "opt-secret")
  expect_identical(bexis_key(), openssl::sha256(charToRaw("opt-secret")))

  # env overrides option
  Sys.setenv(MEBR_BEXIS_PASSPHRASE = "env-secret")
  expect_identical(bexis_key(), openssl::sha256(charToRaw("env-secret")))

  # explicit argument overrides everything
  expect_identical(bexis_key("arg-secret"),
                   openssl::sha256(charToRaw("arg-secret")))

  # different passphrases -> different keys
  expect_false(identical(bexis_key("a"), bexis_key("b")))
})

test_that("no real passphrase is hardcoded in the key derivation", {
  # A stand-in for a real passphrase. The package code must hold only the
  # placeholder: nothing else may reach the key unless it is supplied at run
  # time.
  stand_in <- "synthetic-legacy-passphrase-for-this-test"
  body_txt <- paste(deparse(body(bexis_key)),
                    deparse(body(.mebr_bexis_passphrase)),
                    .MEBR_BEXIS_PLACEHOLDER, collapse = " ")
  expect_false(grepl(stand_in, body_txt, fixed = TRUE))
  # With nothing supplied the key is the placeholder's, not another phrase's.
  old_env <- Sys.getenv("MEBR_BEXIS_PASSPHRASE", unset = NA_character_)
  old_opt <- getOption("mebr.bexis_passphrase")
  on.exit({
    if (is.na(old_env)) Sys.unsetenv("MEBR_BEXIS_PASSPHRASE")
    else Sys.setenv(MEBR_BEXIS_PASSPHRASE = old_env)
    options(mebr.bexis_passphrase = old_opt)
  }, add = TRUE)
  Sys.unsetenv("MEBR_BEXIS_PASSPHRASE"); options(mebr.bexis_passphrase = NULL)
  expect_false(identical(bexis_key(), openssl::sha256(charToRaw(stand_in))))
  expect_identical(bexis_key(), openssl::sha256(charToRaw(.MEBR_BEXIS_PLACEHOLDER)))
})
