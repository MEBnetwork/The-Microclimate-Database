# The shared shapes of the texts of the findings that write their own advice:
# "How to fix" with one advice line per kind found, and a description listing
# what was found as bullets grouped by kind.

lines_of <- function(x) strsplit(x, "\n", fixed = TRUE)[[1]]

test_that("number words run from one to five, then digits", {
  expect_identical(vapply(1:7, .number_word, character(1)),
                   c("one", "two", "three", "four", "five", "6", "7"))
  expect_identical(.number_word(1200L), "1,200")
})

test_that("one kind: its line alone, without its prefix, first letter capitalised", {
  a <- .advice_lines("if they are the same sensor, use one identifier for it in both sheets.",
                     "Written another way")
  expect_identical(a, "If they are the same sensor, use one identifier for it in both sheets.")
  # No opening line, no number, either way round.
  expect_identical(.advice_lines("use the same spelling, capitals included, in both sheets.",
                                 "Only the capitals differ", about = "measurements"),
                   "Use the same spelling, capitals included, in both sheets.")
})

test_that("one kind without a prefix: the line kept whole", {
  copy <- paste("For each pair, find out which sensor actually recorded these measurements, and replace the",
                "copy with that sensor's respective data.")
  expect_identical(.advice_lines(copy, NA, about = "measurements"), copy)
  expect_identical(.advice_lines(copy, "", about = "measurements"), copy)
  # A line that only looks like "Prefix: text" is not cut.
  twice <- paste("The same sensor appears to have been entered twice (identical Metadata and measurements,",
                 "apart from the identifier and meta_id): remove one identifier's measurements and its",
                 "Metadata row.")
  expect_identical(.advice_lines(twice, about = "measurements"), twice)
})

test_that("several kinds: the settled opening line, then the lines numbered with their prefixes", {
  a <- lines_of(.advice_lines(
    c("if they are the same sensor, use one identifier for it in both sheets.",
      paste("add a Metadata row describing each of these sensors, or remove their measurements if",
            "they do not belong in this submission.")),
    c("Written another way", "Not in Metadata at all")))
  expect_identical(a, c(
    "We found two kinds of problem with these identifiers:",
    "1. Written another way: if they are the same sensor, use one identifier for it in both sheets.",
    paste("2. Not in Metadata at all: add a Metadata row describing each of these sensors, or remove",
          "their measurements if they do not belong in this submission.")))
  m <- lines_of(.advice_lines(c("x.", "y.", "z."), c("A", NA, "C"), about = "measurements"))
  expect_identical(m, c("We found three kinds of problem in your measurements:",
                        "1. A: x.", "2. y.", "3. C: z."))
  # Above five, digits.
  six <- lines_of(.advice_lines(paste0("t", 1:6, "."), LETTERS[1:6]))
  expect_identical(six[1], "We found 6 kinds of problem with these identifiers:")
  expect_identical(six[7], "6. F: t6.")
  expect_length(six, 7L)
})

test_that("a closing line follows, unnumbered; no kind found gives NA", {
  close <- "It may well be that the original raw data is needed."
  expect_identical(lines_of(.advice_lines("a.", "K", about = "measurements", closing = close)),
                   c("A.", close))
  expect_identical(lines_of(.advice_lines(c("a.", "b."), c("K", "L"), about = "measurements",
                                          closing = close))[4], close)
  expect_identical(.advice_lines(character(0)), NA_character_)
  expect_error(.advice_lines("a.", about = "readings"))
})

test_that("one group: the opening, its own sentence in place of the heading, then its bullets", {
  open <- "2 identifiers on the time series sheet have no row in Metadata."
  g <- .bullet_group("Probably written another way in Metadata ({n}):",
                     c("T1_a (Metadata: T1-a)", "T2_a (Metadata: T2-a)"),
                     alone = "Each looks like a Metadata identifier written another way:")
  expect_identical(lines_of(.bullet_groups(open, list(g))), c(
    open, "Each looks like a Metadata identifier written another way:",
    "• T1_a (Metadata: T1-a)", "• T2_a (Metadata: T2-a)"))
  # Without its own sentence the bullets follow the opening directly.
  n <- .bullet_group("Not in Metadata at all ({n}):", c("X1", "• X2"))
  expect_identical(lines_of(.bullet_groups(open, list(n))),
                   c(open, "• X1", "• X2"))
})

test_that("several groups: each heading, its count filled in, with its bullets under it", {
  open <- "4 identifiers on the time series sheet have no row in Metadata."
  gs <- list(
    .bullet_group("Probably written another way in Metadata ({n}):", "T1_a (Metadata: T1-a)",
                  alone = "Each looks like a Metadata identifier written another way:"),
    .bullet_group("Only the capitals differ from Metadata ({n}):", character(0)),
    .bullet_group("Not in Metadata at all ({n}):", c("X1", "X2", "X3")))
  expect_identical(lines_of(.bullet_groups(open, gs)), c(
    open,
    "Probably written another way in Metadata (1):", "• T1_a (Metadata: T1-a)",
    "Not in Metadata at all (3):", "• X1", "• X2", "• X3"))
})

test_that("the cap: 10 bullets in all, then how many more; 10 is not cut, 11 is", {
  open <- "Opening."
  ten <- .bullet_groups(open, list(.bullet_group("H ({n}):", sprintf("id%02d", 1:10))))
  expect_length(lines_of(ten), 11L)
  expect_false(grepl("more, all listed", ten, fixed = TRUE))
  eleven <- lines_of(.bullet_groups(open, list(.bullet_group("H ({n}):", sprintf("id%02d", 1:11)))))
  expect_length(eleven, 12L)
  expect_identical(eleven[11], "• id10")
  expect_identical(eleven[12], "and 1 more, all listed under this finding.")
  # Across groups: a turn each, so a small group is not hidden behind a large
  # one, and every heading keeps its full count.
  gs <- list(.bullet_group("Big ({n}):", sprintf("b%03d", 1:1200)),
             .bullet_group("Small ({n}):", c("s1", "s2")))
  l <- lines_of(.bullet_groups(open, gs))
  expect_identical(l[2], "Big (1,200):")
  expect_identical(l[11], "Small (2):")
  expect_identical(l[12:13], c("• s1", "• s2"))
  expect_identical(sum(startsWith(l, "• ")), 10L)
  expect_identical(l[length(l)], "and 1,192 more, all listed under this finding.")
  # A cap of 3 over three groups of 2: one each.
  three <- lines_of(.bullet_groups(open, list(.bullet_group("A ({n}):", c("a1", "a2")),
                                             .bullet_group("B ({n}):", c("b1", "b2")),
                                             .bullet_group("C ({n}):", c("c1", "c2"))), cap = 3L))
  expect_identical(three, c(open, "A (2):", "• a1", "B (2):", "• b1", "C (2):", "• c1",
                            "and 3 more, all listed under this finding."))
})

test_that("no cap: every bullet listed (TS_DUPLICATE_SERIES lists every pair)", {
  pairs <- sprintf("S%02d_a (Temperature, +100 cm) and S%02d_b (Temperature, +100 cm)", 1:25, 1:25)
  for (cap in list(NULL, NA, Inf)) {
    l <- lines_of(.bullet_groups("25 pairs of sensors recorded exactly the same measurements.",
                                 list(.bullet_group("Copies ({n}):", pairs)), cap = cap))
    expect_length(l, 26L)
    expect_false(any(grepl("more, all listed", l, fixed = TRUE)))
  }
})

test_that("no groups with bullets: the opening alone", {
  expect_identical(.bullet_groups("Opening.", list(.bullet_group("H ({n}):", character(0)))), "Opening.")
  expect_identical(.bullet_groups(NULL, list(.bullet_group("H:", "x"))), "• x")
})
