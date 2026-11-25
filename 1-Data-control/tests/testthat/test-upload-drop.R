# The upload's "Receiving your file..." state follows Shiny's own upload, and
# the whole sidebar takes a dropped file. The script sets the state when the
# file input raises 'change' (Shiny raises it when it takes a dropped file, the
# browser when a file is picked), not on the raw drop. It hands a drop beside
# the box to Shiny, and hands over a drop on the box that Shiny has not taken
# within a second.
#
# This prevents a drop that Shiny never uploads (no uploadInit, e.g., the first
# drop after opening the app in Firefox) from leaving the button on "Receiving
# your file..." until the app's time limit.
#
# These tests pin the script only; what the browser does with it was checked by
# hand in Firefox and with synthetic drops in Chromium.

page_js <- function() paste(as.character(app_ui()), collapse = "\n")

test_that("the receiving state is set when the file input changes, not on the raw drop", {
  js <- page_js()
  expect_match(js, "jQuery(document).on('change.mebrUpload','#file'", fixed = TRUE)
  expect_match(js, "window.__mebrShinyTookAt=Date.now();", fixed = TRUE)
  # The old hooks are gone: a native 'change' listener that sent upload_started, and a
  # drop listener that sent it for any drop in the input's container.
  expect_false(grepl("if(!e.target.closest('.shiny-input-container'))return;", js, fixed = TRUE))
  expect_false(grepl("if(!f||f.type!=='file'||!f.files||!f.files.length)return;", js, fixed = TRUE))
  # upload_started is sent from one place only.
  expect_identical(lengths(regmatches(js, gregexpr("setInputValue('upload_started'", js, fixed = TRUE))), 1L)
})

test_that("the whole sidebar takes a drop, and a drop Shiny does not take is handed over", {
  js <- page_js()
  # Only drops inside the sidebar are handled here.
  expect_match(js, "t.closest('aside.sidebar')", fixed = TRUE)
  # A drop beside the box is handed to Shiny at once, and the browser does not open the file.
  expect_match(js, "if(!(g&&g.querySelector('#file'))){e.preventDefault();", fixed = TRUE)
  # A drop on the box is Shiny's own; after a second it is handed over unless Shiny took it.
  expect_match(js, "if((window.__mebrShinyTookAt||0)<at)window.__mebrGiveFiles(files);},1000);", fixed = TRUE)
  # Handing over is what Shiny's drop code does: the files on the input, then 'change'.
  expect_match(js, "el.files=d.files;", fixed = TRUE)
  expect_match(js, "jQuery(el).trigger('change');", fixed = TRUE)
})

test_that("the sidebar the script looks for is the one bslib draws", {
  ui <- as.character(app_ui())
  expect_match(ui, "<aside[^>]*class=\"sidebar\"")
  expect_match(ui, "id=\"file\"", fixed = TRUE)
})
