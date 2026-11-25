# The app streams every pipeline message into a per-run log file, and that log
# is embedded verbatim in the downloadable error report - a file submitters are
# asked to EMAIL to the team. Anything a message interpolates therefore leaves
# the machine.
#
# The pipeline refers to people by count and by meta_id, never by name, email or
# ORCID. This test keeps it that way, because the failure mode is a one-line
# debugging aid ("message(sprintf('author %s', email))") that leaks PII into a
# file people forward by mail.
#
# It is a TRIPWIRE, not a proof: it inspects deparsed function bodies for a
# PII column referenced inside a message-emitting call. It cannot catch PII
# reached through an intermediate variable, so it lowers the odds of a
# regression rather than eliminating them.

test_that("no message/warning/stop interpolates a PII column", {
  pii <- c("EMAIL", "SECOND_EMAIL", "FIRSTNAME", "LASTNAME", "SURNAME",
           "MIDDLENAME_INITIALS", "ORCID")
  emitters <- c("message", "warning", "stop", "packageStartupMessage")

  ns  <- asNamespace("mebr")
  bad <- character(0)

  for (nm in ls(ns, all.names = TRUE)) {
    obj <- tryCatch(get(nm, envir = ns), error = function(e) NULL)
    if (!is.function(obj)) next
    src <- tryCatch(paste(deparse(body(obj)), collapse = "\n"),
                    error = function(e) "")
    if (!nzchar(src)) next
    for (line in strsplit(src, "\n", fixed = TRUE)[[1]]) {
      hits_emitter <- any(vapply(emitters,
        function(e) grepl(paste0(e, "("), line, fixed = TRUE), logical(1)))
      if (!hits_emitter) next
      hits_pii <- any(vapply(pii,
        function(p) grepl(p, line, fixed = TRUE), logical(1)))
      if (hits_pii) bad <- c(bad, paste0(nm, ": ", trimws(line)))
    }
  }

  expect_identical(sort(unique(bad)), character(0),
    info = paste0(
      "These emit a PII column into a message, which reaches the run log and ",
      "thence the error report submitters email to the team:\n  ",
      paste(sort(unique(bad)), collapse = "\n  "),
      "\nRefer to people by count or meta_id instead."))
})
