# The app reads an uploaded file's headers in a process of its own
# (R/app_peek.R, option `mebr.app_async_peek`, default TRUE). A testServer() has
# no clock to wait for that process unless the test pumps one, so a test that
# uploads a file and presses Check in the next line would find the headers not
# back yet.
#
# So the suite runs with the option FALSE, which reads the headers in the test's
# own process, and test-upload-peek.R, which tests the separate process, turns
# it on for its own tests with withr::with_options().
old_async_peek <- options(mebr.app_async_peek = FALSE)
withr::defer(options(old_async_peek), teardown_env())
