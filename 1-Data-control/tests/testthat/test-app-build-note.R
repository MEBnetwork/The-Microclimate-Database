# The one line that explains why the numbers moved (.app_build_resolved_note).
# Applying a confirmed decision re-validates, so the counts the submitter was
# looking at change while the build runs. Choosing the coordinate swap resolves
# GEO_LATLON_SWAP and GEO_COUNTRY_MISMATCH and leaves GEO_SWAP_ADJUSTED behind,
# which reads on screen as 7 Major becoming 5 Major and 1 Adjusted. Without a
# word on why, a submitter can take that for a glitch. The chips are hidden for
# the length of the build; this note is what replaces them afterwards, so the
# submitter is told what caused the change.

skip_if_not_installed("shiny")

sev_flags <- function(...) data.frame(severity = c(...),
                                      stringsAsFactors = FALSE)
rv_of <- function(before, after) {
  list(check_state = list(flags = before), flags = after)
}
txt <- function(tag) {
  if (is.null(tag)) return(NA_character_)
  trimws(gsub("[[:space:]]+", " ",
              gsub("<[^>]+>", " ",
                   paste(as.character(tag), collapse = " "))))
}

test_that("a swap build says what the choice resolved and what it left", {
  # A coordinate swap build: 7 Major in, 5 Major and 1 Adjusted out.
  note <- .app_build_resolved_note(
    rv_of(sev_flags(rep("Major", 7)),
          sev_flags(rep("Major", 5), "Adjusted")))
  h <- txt(note)
  expect_match(h, "resolved 2 findings")
  expect_match(h, "listed as Adjusted")
  # It has to name the submitter's own act, not the app's - the point of the
  # line is that the numbers moved because of something they chose.
  expect_match(h, "What you confirmed")
})

test_that("counts that did not move say nothing at all", {
  expect_null(.app_build_resolved_note(
    rv_of(sev_flags(rep("Major", 5)), sev_flags(rep("Major", 5)))))
  # A build that found MORE is not a success story; it is not this line's job.
  expect_null(.app_build_resolved_note(
    rv_of(sev_flags("Major"), sev_flags("Major", "Major"))))
})

test_that("singular and plural are both written out", {
  expect_match(txt(.app_build_resolved_note(
    rv_of(sev_flags("Major", "Major"), sev_flags("Major")))),
    "resolved 1 finding\\.")
  expect_match(txt(.app_build_resolved_note(
    rv_of(sev_flags("Major"), sev_flags("Major", "Adjusted")))),
    "The change we made is")
  expect_match(txt(.app_build_resolved_note(
    rv_of(sev_flags("Major"), sev_flags("Major", "Adjusted", "Adjusted")))),
    "The 2 changes we made are")
})

test_that("Critical and Minor count as resolved too, and severity case is free", {
  h <- txt(.app_build_resolved_note(
    rv_of(sev_flags("CRITICAL", "minor", "Major"), sev_flags("Major"))))
  expect_match(h, "resolved 2 findings")
})

test_that("a first build with no check behind it is silent", {
  expect_null(.app_build_resolved_note(
    list(check_state = NULL, flags = sev_flags("Major"))))
  expect_null(.app_build_resolved_note(
    list(check_state = list(flags = sev_flags(character(0))),
         flags = sev_flags("Major"))))
})

test_that("the banner hides the chips while a build is running", {
  # Counts that are about to change are worse than no counts: the submitter
  # watches them rewrite themselves mid-operation. Pinned by reading the source,
  # because the condition lives inside the render and has no other handle.
  src <- paste(readLines(test_path("..", "..", "R", "app_server.R"),
                         warn = FALSE), collapse = "\n")
  expect_match(src, 'building <- identical(rv$mode, "generate")', fixed = TRUE)
  expect_match(src, "chips = if (building) NULL else .banner_chips(rv$flags)",
               fixed = TRUE)
})
