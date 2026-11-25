# Who is allowed to start a build (.app_build_gate_open, app_server.R).
#
# The two geolocation gates swap their locked Build button for a live one on the
# client side, through a conditionalPanel on input.geo_confirm /
# input.geo_choice, and output$verdict_banner has no reactive dependency on
# either input. So ticking the coordinate box does not re-render the banner: the
# live button appears and the gate that should come next is never shown. The
# guard in observeEvent(input$generate) is what stops that build.
#
# Otherwise, a submission with both a coordinate decision and a mislabelled
# sheet would be packaged under the sheet name the submitter gave it rather than
# the type its columns match, which can silently drop the columns belonging only
# to the right type from the archive the submitter sends us.
#
# The order of the tests below mirrors the order of the gates in .banner_action.
# If the guard and the banner ever drift apart, a submitter gets a live button
# that refuses to do anything, so the test "the guard covers every gate the
# banner asks about" checks that the guard consults each of the banner's gates.

skip_if_not_installed("shiny")

gets <- function(...) {
  v <- list(...)
  function(id) if (id %in% names(v)) v[[id]] else NULL
}
flags <- function(...) {
  rows <- list(...)
  if (!length(rows)) return(data.frame(severity = character(0),
                                       flag_code = character(0),
                                       sheet = character(0), column = character(0),
                                       stringsAsFactors = FALSE))
  do.call(rbind, lapply(rows, function(r) data.frame(
    severity = r[[1]], flag_code = r[[2]], sheet = "METADATA",
    column = NA_character_, stringsAsFactors = FALSE)))
}
# A submission with nothing outstanding at all.
clean_rv <- function() list(
  verdicts = c(X = "PASS"), flags = flags(), sheet_detections = list(),
  unit_detections = list(), height_detections = list(), has_heights = FALSE,
  geo_transforms = NULL, meta_preview = NULL, decimal_restore = FALSE,
  sensor_height_convert = NULL, geo_decision = NULL)
open <- function(rv, get = gets()) mebr:::.app_build_gate_open(rv, get)


test_that("a submission with nothing outstanding may build", {
  expect_false(open(clean_rv()))
})

test_that("a duplicate sheet blocks the build on any verdict", {
  # It cannot be packaged at all, and the banner offers only the review build.
  rv <- clean_rv()
  rv$sheet_detections <- list(list(case = "duplicate", sheet = "Metadata (2)"))
  expect_true(open(rv))
  rv$verdicts <- c(X = "FAIL")
  expect_true(open(rv))
})

test_that("a failing submission is not gated - the report is what it builds", {
  # None of the confirmations below has any hold over a report-and-workbook run,
  # and blocking it would take away the output that says what to fix.
  rv <- clean_rv()
  rv$verdicts <- c(X = "FAIL")
  rv$sheet_detections <- list(list(case = "mislabel", sheet = "Sheet1",
                                   named = "METADATA", detected = "PEOPLE"))
  expect_false(open(rv))
})

test_that("an unanswered coordinate choice blocks the build", {
  rv <- clean_rv()
  rv$flags <- flags(c("Major", "GEO_LATLON_SWAP"))
  # The flag is a Major finding, so the Major findings question, asked after
  # this one, holds the build too; answered here (test-app-major-prompt.R).
  rv$major_choice <- "as_is"
  # The choice is read from rv, not from the widget: a re-check re-renders the
  # radio and clears it, so the widget cannot be the record of what was decided.
  expect_true(open(rv))                                  # nothing picked
  rv$geo_decision <- "swapped"
  expect_false(open(rv))                                 # picked
  rv$geo_decision <- ""
  expect_true(open(rv))                                  # empty is not a pick
})

test_that("an unticked coordinate confirmation blocks the build", {
  # The pipeline repaired a coordinate; the submitter has to confirm the result.
  rv <- clean_rv()
  rv$geo_transforms <- data.frame(stage = "repair_coordinates", n_affected = 2L,
                                  original = "1", canonical = "2", note = "",
                                  stringsAsFactors = FALSE)
  expect_true(open(rv))
  rv$geo_decision <- "confirmed"
  expect_false(open(rv))
  rv$geo_decision <- NULL
  # ... unless it was already confirmed on the Geolocation tab and applied.
  rv$decimal_restore <- TRUE
  expect_false(open(rv))
})

test_that("THE BUG: confirming the coordinates does not unlock a queued gate", {
  # Both pending. The banner shows the coordinate card first, and ticking it
  # swaps in a live Build button without re-rendering, so the sheet card is
  # never seen. Before this guard, that build ran.
  rv <- clean_rv()
  rv$geo_transforms <- data.frame(stage = "repair_coordinates", n_affected = 2L,
                                  original = "1", canonical = "2", note = "",
                                  stringsAsFactors = FALSE)
  rv$sheet_detections <- list(list(case = "mislabel", sheet = "Sheet1",
                                   named = "METADATA", detected = "PEOPLE"))
  expect_true(open(rv))                              # coordinates outstanding
  rv$geo_decision <- "confirmed"
  expect_true(open(rv))                              # and now the sheet is
})

test_that("the coordinate control is on the Geolocation tab, not in the banner", {
  # A checkbox inside the banner would cause two problems. A submitter could
  # tick it without ever opening the map it asks them to check, and because the
  # banner re-renders whenever anything else on it changes, a re-rendered
  # checkboxInput would come back at value = FALSE, so picking a sensor height
  # unit would silently throw away a coordinate confirmation already given.
  skip_if_not_installed("shiny")
  html <- function(x) paste(as.character(
    shiny::tagList(x, attr(x, "side_action"))), collapse = " ")
  rv <- clean_rv()
  rv$geo_transforms <- data.frame(stage = "normalise_longitude", n_affected = 48L,
                                  original = "-341.2345", canonical = "18.7655",
                                  note = "Same location.", stringsAsFactors = FALSE)

  banner <- html(mebr:::.banner_action(rv, uncertain_acked = TRUE, geo_open = TRUE))
  expect_false(grepl("geo_confirm", banner, fixed = TRUE))
  expect_match(banner, "Go to the Locations tab")
  # It still says WHICH coordinates, so the pointer is not contentless.
  expect_match(banner, "341.2345")

  tab <- paste(as.character(mebr:::.app_geo_decision_ui(rv)), collapse = " ")
  expect_match(tab, "geo_confirm")
  expect_match(tab, "341.2345")
  # "below", not "above": the decision box renders between the checks and the
  # maps, so the maps it points at are underneath it.
  expect_match(tab, "checked the map below")

  # And the banner moves on once it is ticked, which is only safe because the
  # control is no longer the thing being re-rendered.
  expect_true(mebr:::.app_geo_decision_open(rv))
  rv$geo_decision <- "confirmed"
  expect_false(mebr:::.app_geo_decision_open(rv))
})

test_that("a built submission stops asking about coordinates", {
  skip_if_not_installed("shiny")
  rv <- clean_rv()
  rv$geo_transforms <- data.frame(stage = "normalise_longitude", n_affected = 1L,
                                  original = "-341", canonical = "19",
                                  note = "", stringsAsFactors = FALSE)
  expect_false(is.null(mebr:::.app_geo_decision_ui(rv)))
  rv$dl_kind <- "package"
  expect_null(mebr:::.app_geo_decision_ui(rv))
})

test_that("skip_geo asks about everything except the coordinates", {
  rv <- clean_rv()
  rv$geo_transforms <- data.frame(stage = "repair_coordinates", n_affected = 2L,
                                  original = "1", canonical = "2", note = "",
                                  stringsAsFactors = FALSE)
  # Coordinates alone: the gate is open, but nothing ELSE is pending.
  expect_true(mebr:::.app_build_gate_open(rv, gets()))
  expect_false(mebr:::.app_build_gate_open(rv, gets(), skip_geo = TRUE))
  # Add a second gate and both answers become TRUE.
  rv$has_heights <- TRUE
  expect_true(mebr:::.app_build_gate_open(rv, gets(), skip_geo = TRUE))
})

test_that("an unacknowledged uncertain sheet blocks the build", {
  rv <- clean_rv()
  rv$sheet_detections <- list(list(case = "uncertain", sheet = "Sheet9"))
  expect_true(open(rv))
  expect_false(open(rv, gets("verify_ack_1" = TRUE)))
})

test_that("an open unit question blocks the build until its answer is applied", {
  rv <- clean_rv()
  rv$unit_detections <- list(list(measurement = "SOIL_MOISTURE", state = "blank",
                                  allowed = c("%", "m3/m3", "Count")))
  expect_true(open(rv))
  expect_true(open(rv, gets("verify_unit_1" = "unknown")))  # not a resolution
  # Picked but not applied. The build uses only the applied answers
  # (rv$unit_answers), so letting it through here would package the unit blank.
  expect_true(open(rv, gets("verify_unit_1" = "Count")))
  # Applied and re-checked: the answered group is no longer detected.
  rv$unit_detections <- list()
  rv$unit_answers <- c("SOIL_MOISTURE|blank" = "Count")
  expect_false(open(rv, gets("verify_unit_1" = "Count")))
})

test_that("Build before Apply does not drop a picked unit (in the running app)", {
  # This prevents a build with no unit answer at all: a gate that counted a
  # picked unit as resolved on a PASS would let the banner offer a live Build,
  # and the build reads only what Apply has stored.
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    rv$verdicts <- c(ExamplePass = "PASS")
    rv$flags <- flags()
    rv$unit_detections <- list(list(measurement = "TEMPERATURE", state = "blank",
                                    allowed = c("CELSIUS", "FAHRENHEIT", "K")))
    session$flushReact()
    session$setInputs(verify_unit_1 = "CELSIUS")
    got$banner <- paste(unlist(output$verdict_banner), collapse = " ")
    got$footer <- paste(unlist(output$verify_footer), collapse = " ")
    session$setInputs(generate = 1)        # a click already on its way
    got$launched <- !is.null(rv$proc) || length(rv$history) > 0L
    session$close()
  })
  expect_false(got$launched)
  # The banner sends them to the Review tab rather than offering the build ...
  expect_false(grepl('id="generate"', got$banner, fixed = TRUE))
  expect_match(got$banner, "Go to the Review tab")
  # ... where the pick waits on a live Apply.
  expect_match(got$footer, "verify_apply")
})

test_that("an unconfirmed sensor height unit blocks the build", {
  rv <- clean_rv()
  rv$has_heights <- TRUE
  expect_true(open(rv))
  expect_true(open(rv, gets("heights_unit" = "unsure")))
  expect_false(open(rv, gets("heights_unit" = "cm")))
})

test_that("the Review tab counts the coordinate decision it does not host", {
  # The map-based coordinate decisions are listed on the Review checklist,
  # without a control, since they are settled against the maps on the Locations
  # tab, which counts them on its own badge. This prevents a submitter from
  # ticking every row on the Review tab and still finding the build refused with
  # no reason listed there.
  skip_if_not_installed("shiny")
  html <- function(x) paste(as.character(x), collapse = " ")
  rv <- clean_rv()
  rv$flags <- flags(c("Major", "GEO_LATLON_SWAP"))
  expect_true(mebr:::.app_geo_decision_open(rv))
  rv2 <- rv; rv2$geo_decision <- "swapped"
  expect_false(mebr:::.app_geo_decision_open(rv2))

  listed <- html(mebr:::.app_verify_checklist(list(), geo_decision = TRUE))
  expect_match(listed, "Decide about your coordinates")
  expect_match(listed, "Locations tab")
  expect_false(grepl("Decide about your coordinates",
                     html(mebr:::.app_verify_checklist(list())), fixed = TRUE))

  # A failing submission has no such gate, so nothing is claimed about it.
  rv$verdicts <- c(X = "FAIL")
  expect_false(mebr:::.app_geo_decision_open(rv))
})

test_that("the guard covers every gate the banner asks about", {
  # The two must not drift: a gate the banner shows but the guard ignores is a
  # build that escapes, and a gate the guard holds but the banner does not show
  # is a live button that does nothing. The guard's code is read from the
  # source, but the list of predicates below is kept by hand, so a new gate is
  # checked here only once its predicate is added to that list.
  src <- readLines(testthat::test_path("..", "..", "R", "app_server.R"),
                   warn = FALSE)
  # Each of these predicates decides a gate inside .banner_action's PASS branch,
  # and each must be consulted by .app_build_gate_open.
  guard <- paste(src[grep(".app_build_gate_open <- function", src, fixed = TRUE):
                     (grep(".app_build_gate_open <- function", src,
                           fixed = TRUE) + 40L)], collapse = " ")
  for (p in c(".app_verify_dup_count", ".app_geo_decision_open",
              ".app_verify_units", ".app_verify_uncertain",
              ".app_units_gate_open", ".app_heights_gate_open",
              ".app_doi_gate_open", ".app_major_gate_open"))
    expect_true(grepl(p, guard, fixed = TRUE),
                info = paste("build gate never consults", p))

  # And the build observer must authorise through the guard, not through the
  # individual gates it used to check.
  obs <- grep("observeEvent(input$generate", src, fixed = TRUE)[1]
  expect_true(any(grepl(".app_build_gate_open", src[obs:(obs + 20L)],
                        fixed = TRUE)))
})


# ---- the badge counts a different thing from the gate -----------------------

test_that("\"I don't know\" stops the badge counting, but not the gate", {
  # These are two questions. Reading one number for both would leave a submitter
  # who answered "I don't know" looking at "1 to resolve" for the rest of the
  # session, beside a banner offering them the report and workbook. The badge
  # asks what still needs them; the gate asks what stops a package.
  none <- character(1)                      # unanswered
  said <- "unknown"                         # "I don't know"
  real <- "Count"                           # a unit we can write

  expect_identical(mebr:::.app_unit_unanswered(none), 1L)
  expect_identical(mebr:::.app_unit_unanswered(said), 0L)   # they answered
  expect_identical(mebr:::.app_unit_unanswered(real), 0L)

  # And the gate genuinely stays shut on "I don't know", which is the half that
  # must not regress: it is the only thing standing between an unknown unit and
  # a published series nobody can interpret.
  rv <- clean_rv()
  rv$unit_detections <- list(list(measurement = "SOIL_MOISTURE", state = "blank",
                                  allowed = c("%", "m3/m3", "Count")))
  expect_true(mebr:::.app_units_gate_open(rv, gets("verify_unit_1" = "unknown")))
  expect_true(mebr:::.app_units_gate_open(rv, gets("verify_unit_1" = "")))
})

test_that("\"Not sure\" on the height unit behaves the same way", {
  hd <- list()
  un <- function(u) mebr:::.app_height_unanswered(hd, TRUE, logical(0), u)
  pe <- function(u) mebr:::.app_height_pending(hd, TRUE, logical(0), u)

  expect_identical(un(NULL), 1L);      expect_identical(pe(NULL), 1L)
  expect_identical(un("unsure"), 0L);  expect_identical(pe("unsure"), 1L)
  expect_identical(un("cm"), 0L);      expect_identical(pe("cm"), 0L)
  # Metres and millimetres are answered, but the conversion they stage still has
  # to be applied: the gate keeps holding, and the badge counts it as the Apply
  # still to press (below), once for everything waiting on that button.
  expect_identical(un("metres"), 0L);  expect_identical(pe("metres"), 1L)
  expect_identical(un("mm"), 0L);      expect_identical(pe("mm"), 1L)
  rv <- clean_rv(); rv$has_heights <- TRUE
  expect_identical(mebr:::.app_review_badge_count(rv, gets("heights_unit" = "metres")), 1L)
  expect_identical(mebr:::.app_review_badge_count(rv, gets("heights_unit" = "unsure")), 0L)
  # An applied convert settles it either way.
  expect_identical(mebr:::.app_height_unanswered(hd, TRUE, logical(0), NULL,
                                                 converted = TRUE), 0L)
})


# ---- the badge never reads zero while the build is refused ------------------

test_that("ticking every sheet and duplicate box does not empty the badge", {
  # A sheet-type correction and a duplicate removal clear only through "Apply
  # and re-check". This prevents the badge from counting each as done the moment
  # it is ticked, which would send it to zero while the build is still refused.
  badge <- function(rv, get = gets()) mebr:::.app_review_badge_count(rv, get)
  rv <- clean_rv()
  rv$sheet_detections <- list(
    list(case = "mislabel", sheet = "Sheet1", named = "METADATA", detected = "PEOPLE"),
    list(case = "mislabel", sheet = "Sheet2", named = "PEOPLE", detected = "METADATA"),
    list(case = "duplicate", sheet = "Metadata (2)"))
  expect_identical(badge(rv), 3L)
  # The first tick swaps one open item for the Apply still to press, so the
  # count stays at 3; each further tick counts down ...
  one <- gets("verify_stage_1" = TRUE)
  expect_identical(badge(rv, one), 3L)              # 2 left + the Apply
  all <- gets("verify_stage_1" = TRUE, "verify_stage_2" = TRUE, "verify_drop_1" = TRUE)
  # ... but with everything ticked the Apply is still to press, and the build is
  # still refused, so the badge says one.
  expect_true(open(rv, all))
  expect_identical(badge(rv, all), 1L)
  # A failing submission with a ticked duplicate: the same, on any verdict.
  rv$verdicts <- c(X = "FAIL")
  expect_true(open(rv, all))
  expect_identical(badge(rv, all), 1L)
  # Applied and re-checked, nothing is left and the badge goes.
  rv$sheet_detections <- list()
  expect_identical(badge(rv, all), 0L)
  # Once built it is a record, not a to-do list.
  rv2 <- clean_rv(); rv2$sheet_detections <- list(
    list(case = "duplicate", sheet = "Metadata (2)"))
  rv2$dl_kind <- "review"
  expect_identical(badge(rv2), 0L)
})

test_that("whenever the gate refuses a build, the badge counts something", {
  # The badge and the gate answer different questions on exactly two answers,
  # "I don't know" for a unit and "Not sure" for the height unit (above). Any
  # other refused state must show on the badge, or the submitter is told there is
  # nothing left while the Build button does nothing. The Major findings
  # question is asked in the banner, not on the Review tab, so it is left out
  # of the walk through the gates here (below).
  unit_q <- list(list(measurement = "SOIL_MOISTURE", state = "blank",
                      allowed = c("%", "m3/m3", "Count")))
  hd <- mebr:::detect_height_confirmations(data.frame(
    RAW_DATA_IDENTIFIER = c("R1", "R2"),
    MICROCLIMATE_MEASUREMENT = c("TEMPERATURE", "SOIL_MOISTURE"),
    SENSOR_HEIGHT = c(2980, 50), LOGGER_TYPE = c("TMS4", "5TM"),
    LOGGER_BRAND = NA_character_, stringsAsFactors = FALSE))
  sheets <- list(
    list(case = "mislabel", sheet = "Sheet1", named = "METADATA", detected = "PEOPLE"),
    list(case = "duplicate", sheet = "Metadata (2)"),
    list(case = "uncertain", sheet = "Sheet9"))
  rvs <- list(
    sheets = within(clean_rv(), sheet_detections <- sheets),
    units = within(clean_rv(), unit_detections <- unit_q),
    heights = within(clean_rv(), { has_heights <- TRUE; height_detections <- hd }),
    geo = within(clean_rv(), flags <- flags(c("Major", "GEO_LATLON_SWAP"))))
  answers <- list(
    nothing = gets(),
    ticked = gets("verify_stage_1" = TRUE, "verify_drop_1" = TRUE,
                  "verify_ack_1" = TRUE, "verify_unit_1" = "Count",
                  "verify_hpick_1" = "fix", "verify_hpick_2" = "fix",
                  "heights_unit" = "cm"),
    converting = gets("verify_hpick_1" = "keep", "verify_hpick_2" = "keep",
                      "heights_unit" = "mm"))
  for (r in names(rvs)) for (a in names(answers)) {
    if (mebr:::.app_build_gate_open(rvs[[r]], answers[[a]], skip_major = TRUE)) {
      # The coordinate decision is settled on the Locations tab, which counts it
      # on its own badge: the Review tab counts the questions on itself only.
      # Everything else shows on the Review tab.
      if (identical(r, "geo")) {
        expect_identical(mebr:::.app_review_badge_count(rvs[[r]], answers[[a]]), 0L,
                         label = paste(r, a))
        expect_true(mebr:::.app_geo_decision_pending(rvs[[r]]), label = paste(r, a))
      } else {
        expect_gt(mebr:::.app_review_badge_count(rvs[[r]], answers[[a]]), 0L,
                  label = paste(r, a))
      }
    }
  }
})

test_that("the Review tab's badge leaves out the coordinate question settled on the Locations tab", {
  # The test file has one open licence question on the Review tab and one open
  # decision about a possible latitude/longitude swap (GEO_LATLON_SWAP), which
  # the submitter settles on the Locations tab. The Review tab's badge (the
  # number on its tab heading) must count only the licence question: 1 before
  # and after the coordinate decision, 0 when only that decision is open.
  # Otherwise it would also count the coordinate decision. The Review checklist
  # keeps its line that points to the Locations tab.
  skip_if_not_installed("shiny")
  rv <- clean_rv()
  rv$verdicts <- c(X = "FAIL")
  rv$licence_detections <- list(list(key = "No", value = "No", blank = FALSE))
  rv$flags <- rbind(flags(c("Critical", "LICENCE_NOT_ACCEPTED")),
                    flags(c("Major", "GEO_LATLON_SWAP")))
  expect_true(mebr:::.app_geo_decision_pending(rv))
  expect_identical(mebr:::.app_review_badge_count(rv, gets()), 1L)
  # With the coordinate decision made, nothing changes on the Review tab.
  rv$geo_decision <- "swapped"
  expect_identical(mebr:::.app_review_badge_count(rv, gets()), 1L)
  # Only the coordinate decision open: nothing is counted on the Review tab.
  rv$licence_detections <- list()
  rv$geo_decision <- NULL
  expect_identical(mebr:::.app_review_badge_count(rv, gets()), 0L)
  # The row stays on the Review tab's checklist, pointing to the Locations tab.
  txt <- paste(as.character(mebr:::.app_verify_checklist(list(), geo_decision = TRUE)),
               collapse = " ")
  expect_match(txt, "Decide about your coordinates", fixed = TRUE)
  expect_match(txt, "This one is settled on the", fixed = TRUE)
  expect_match(txt, "Locations tab", fixed = TRUE)
})

test_that("the Major findings question holds the build but is not on the Review tab", {
  # It is asked in the banner, with its own way to the findings, once nothing on
  # the Review tab is left; counted on the tab's badge, it would send the
  # submitter to a tab with nothing to answer.
  rv <- clean_rv()
  rv$flags <- flags(c("Major", "SENSOR_LENGTH_UNEXPECTED"))
  expect_true(open(rv))
  expect_false(mebr:::.app_build_gate_open(rv, gets(), skip_major = TRUE))
  expect_identical(mebr:::.app_review_badge_count(rv, gets()), 0L)
  rv$major_choice <- "as_is"
  expect_false(open(rv))
})

test_that("the badge drives the Review tab's count in the running app", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  got <- new.env()
  shiny::testServer(app_server, {
    rv$verdicts <- c(X = "PASS")
    rv$flags <- flags()
    rv$sheet_detections <- list(list(case = "mislabel", sheet = "Sheet1",
                                     named = "METADATA", detected = "PEOPLE"))
    session$flushReact()
    got$before <- paste(unlist(output$verify_tab_badge), collapse = " ")
    session$setInputs(verify_stage_1 = TRUE)
    got$after <- paste(unlist(output$verify_tab_badge), collapse = " ")
    got$refused <- mebr:::.app_build_gate_open(rv, function(id) input[[id]])
  })
  expect_match(got$before, ">1<")
  # Ticked but not applied: the build is refused, so the count stays.
  expect_true(got$refused)
  expect_match(got$after, ">1<")
})

test_that("an applied height conversion leaves no stale answer to count", {
  # After "Apply and re-check" converts metres to centimetres, the unit question
  # leaves the card, but the radio button's last answer stays on the server: the
  # reset sent with the Apply reaches a control that is no longer on the page.
  # Otherwise, counted as a convert still to apply, that answer would keep the
  # badge at 1 and a do-nothing Apply live while the build is allowed.
  rv <- clean_rv(); rv$has_heights <- TRUE
  rv$sensor_height_convert <- "all_m"
  stale <- gets("heights_unit" = "metres")
  expect_false(open(rv, stale))
  expect_identical(mebr:::.app_review_badge_count(rv, stale), 0L)
  # Before it is applied, the same answer is the Apply still to press.
  rv$sensor_height_convert <- NULL
  expect_identical(mebr:::.app_review_badge_count(rv, stale), 1L)

  skip_if_not_installed("bslib")
  got <- new.env()
  shiny::testServer(app_server, {
    rv$verdicts <- c(X = "PASS")
    rv$flags <- flags()
    rv$has_heights <- TRUE
    rv$sensor_height_convert <- "all_m"
    session$setInputs(heights_unit = "metres")
    session$flushReact()
    got$badge  <- paste(unlist(output$verify_tab_badge), collapse = " ")
    got$footer <- paste(unlist(output$verify_footer), collapse = " ")
  })
  expect_false(grepl("mebr-tab-badge", got$badge, fixed = TRUE))
  expect_false(grepl("verify_apply", got$footer, fixed = TRUE))
})


# ---- the coordinate decision is pending on ANY verdict ----------------------

test_that("a failing submission still has its coordinate decision listed", {
  # The Locations tab's badge and the Review checklist ask whether a coordinate
  # decision is pending on any verdict (.app_geo_decision_pending), not the
  # build gate's question (.app_geo_decision_open), which applies only on a
  # PASS. Otherwise, a failing submission would show one outstanding item on the
  # Review tab and a separate one on the Locations tab, with nothing joining
  # them, and the banner would name only the first as though it were the whole
  # story.
  rv <- clean_rv()
  rv$verdicts <- c(X = "FAIL")
  rv$flags <- flags(c("Major", "GEO_LATLON_SWAP"))

  expect_true(mebr:::.app_geo_decision_pending(rv))   # there IS a decision
  expect_false(mebr:::.app_geo_decision_open(rv))     # but it blocks nothing yet

  # Answering it settles both questions.
  rv$geo_decision <- "swapped"
  expect_false(mebr:::.app_geo_decision_pending(rv))

  # And on a passing submission the two agree again.
  rv2 <- clean_rv()
  rv2$flags <- flags(c("Major", "GEO_LATLON_SWAP"))
  expect_true(mebr:::.app_geo_decision_pending(rv2))
  expect_true(mebr:::.app_geo_decision_open(rv2))
})

test_that("the banner stops naming one question when two are waiting", {
  skip_if_not_installed("shiny")
  pl <- function(a) paste(as.character(
    shiny::tagList(a, attr(a, "side_action"))), collapse = " ")
  rv <- clean_rv()
  rv$verdicts <- c(X = "FAIL")
  rv$unit_detections <- list(list(measurement = "SOIL_MOISTURE", state = "blank",
                                  allowed = c("%", "Count")))
  rv$flags <- rbind(
    flags(c("Critical", "MC_UNIT_MISSING")),
    flags(c("Major", "GEO_LATLON_SWAP")))

  # It names NOTHING. Whatever it named was either one item out of several,
  # reading as the whole story, or a duplicate of the subtitle above it. The
  # Review tab is the one surface allowed to be specific, and it lists them all.
  both <- pl(mebr:::.banner_action(rv, uncertain_acked = TRUE))
  expect_false(grepl("soil moisture", both, fixed = TRUE))
  expect_false(grepl("coordinates", both, fixed = TRUE))
  expect_match(both, "Answer on the Review tab")

  # Still nothing once one of the two is settled - the rule does not depend on
  # how many are left.
  rv$geo_decision <- "swapped"
  alone <- pl(mebr:::.banner_action(rv, uncertain_acked = TRUE))
  expect_false(grepl("soil moisture", alone, fixed = TRUE))
  expect_match(alone, "Answer on the Review tab")
})

test_that("a chip that counts nothing is not shown", {
  skip_if_not_installed("shiny")
  h <- function(fl) paste(as.character(mebr:::.banner_chips(fl)), collapse = " ")
  passing <- h(flags(c("Major", "X"), c("Minor", "Y")))
  expect_false(grepl("0 Critical", passing, fixed = TRUE))
  expect_match(passing, "1 Major")
  expect_match(passing, "1 Minor")
  expect_match(h(flags(c("Critical", "Z"))), "1 Critical")
})


test_that("the three coordinate helpers agree about the dropped decimal", {
  # .app_geo_decision_pending and .app_geo_decision_open both return FALSE for
  # decimal_restore, because that case asks its own question with its own button
  # in .app_geo_decimal_restore_ui. .app_geo_decision_ui must return NULL for it
  # too. Otherwise, a restore submission that also carries a major geo flag
  # would fall through to the generic confirmation and draw a second control for
  # the same coordinates, one that neither predicate counts, so ticking it would
  # change nothing at all.
  # The case is mocked rather than built. Reaching it for real needs a projected
  # EPSG, a country code, sf, the country polygons, and the restoration to land
  # more than half the sites inside that country, so a hand-made fixture either
  # drags the spatial stack into a unit test or quietly resolves to a different
  # case and skips. What is pinned is the agreement between the three helpers,
  # and the mock states that premise outright.
  skip_if_not_installed("shiny")
  rv <- clean_rv()
  rv$flags <- flags(c("Critical", "GEO_CRS_MISMATCH"),
                    c("Major", "GEO_COUNTRY_MISMATCH"))
  testthat::local_mocked_bindings(
    .app_geo_build_case = function(fl, md) "decimal_restore",
    .package = "mebr")
  expect_identical(mebr:::.app_geo_build_case(rv$flags, rv$meta_preview),
                   "decimal_restore")            # the mock is in force
  expect_null(mebr:::.app_geo_decision_ui(rv))   # no second control
  expect_false(mebr:::.app_geo_decision_pending(rv))
  expect_false(mebr:::.app_geo_decision_open(rv))
})

test_that("a major geo flag that is NOT a restore still gets its control", {
  # The guard above must not swallow the ordinary cases: same flags, real case
  # resolution, and the box is expected to render.
  skip_if_not_installed("shiny")
  rv <- clean_rv()
  rv$flags <- flags(c("Major", "GEO_COUNTRY_MISMATCH"))
  rv$meta_preview <- data.frame(LATITUDE = 4.35, LONGITUDE = 50.8, EPSG = 4326L)
  expect_false(identical(
    mebr:::.app_geo_build_case(rv$flags, rv$meta_preview), "decimal_restore"))
  expect_false(is.null(mebr:::.app_geo_decision_ui(rv)))
  expect_true(mebr:::.app_geo_decision_pending(rv))
})
