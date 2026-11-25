# =============================================================================
# own_advice.R
# The two layouts shared by the findings that write their own text for the file
# (.OWN_FIX_FLAGS in flags.R): a description that lists what was found as bullet
# lines grouped by kind, and a "How to fix" with one advice line per kind found.
#
# Both return one string with its lines joined by "\n". Every place that shows
# the text displays the "\n" as a line break: the app's finding card, the review
# workbook's cells (wrapped), _FLAGS.csv (inside the quoted field) and the PDF
# report's table (\newline).
#
# The wording belongs to the caller. These functions only assemble the lines
# they are given, so a text is changed where the finding writes it.
# =============================================================================

# Bullet lines start with this, everywhere a finding lists something.
.BULLET <- paste0(intToUtf8(0x2022L), " ")

# "one" to "five", then digits.
#' @noRd
.number_word <- function(n) {
  n <- as.integer(n)
  if (!is.na(n) && n >= 1L && n <= 5L) c("one", "two", "three", "four", "five")[n]
  else format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
}

# "if they are ..." -> "If they are ...".
#' @noRd
.capitalise_first <- function(x) {
  ok <- !is.na(x) & nzchar(x)
  x[ok] <- paste0(toupper(substr(x[ok], 1L, 1L)), substr(x[ok], 2L, nchar(x[ok])))
  x
}

#' A finding's "How to fix": one advice line per kind of problem found.
#' One kind: its line alone, without its prefix and with its first letter
#' capitalised, with no opening line and no number. Several kinds: an opening
#' line ("We found two kinds of problem with these identifiers:"), then each
#' line numbered, "1. Prefix: text". A line without a prefix is kept whole
#' either way.
#'
#' @param text    Character, one advice text per kind found, in order, without
#'                its prefix: "if they are the same sensor, use one identifier
#'                for it in both sheets."
#' @param prefix  Character, the kind's name for each text ("Written another
#'                way"), or NA / "" for a line kept whole. Recycled from length 1.
#' @param about   "identifiers" for the two unmatched-identifier findings and
#'                CROSSREF_DUPLICATE_KEY ("... with these identifiers:"),
#'                "measurements" for TS_DUPLICATE_SERIES, TS_TIME_NOT_DISTINCT and
#'                TS_VALUE_CONFLICT ("... in your measurements:").
#' @param closing Optional line(s) after the advice lines, never numbered.
#' @return One string, lines joined by "\n"; NA when no kind was found.
#' @noRd
.advice_lines <- function(text, prefix = NA_character_,
                          about = c("identifiers", "measurements"), closing = NULL) {
  about <- match.arg(about)
  text <- as.character(text)
  n <- length(text)
  if (!n) return(NA_character_)
  prefix <- rep_len(as.character(prefix), n)
  has <- !is.na(prefix) & nzchar(trimws(prefix))
  lines <- if (n == 1L) {
    if (has) .capitalise_first(text) else text
  } else {
    paste0(seq_len(n), ". ", ifelse(has, paste0(prefix, ": ", text), text))
  }
  opening <- if (n > 1L)
    sprintf(if (about == "identifiers") "We found %s kinds of problem with these identifiers:"
            else "We found %s kinds of problem in your measurements:", .number_word(n))
  paste(c(opening, lines, closing[!is.na(closing) & nzchar(closing)]), collapse = "\n")
}

#' One group of bullet lines for .bullet_groups().
#'
#' @param heading The group's heading, shown when there are several groups.
#'                "{n}" in it becomes the number of bullets in the group (all of
#'                them, not only those shown): "Not in Metadata at all ({n}):".
#' @param bullets Character, one line per item, with or without the leading
#'                "• " (added where it is missing).
#' @param alone   Optional sentence shown in place of the heading when this is
#'                the only group ("Each looks like a Metadata identifier written
#'                another way:"). Without it, a lone group's bullets follow the
#'                opening directly.
#' @noRd
.bullet_group <- function(heading, bullets, alone = NULL)
  list(heading = heading, bullets = as.character(bullets), alone = alone)

#' A finding's description: an opening sentence, then its items as bullet lines
#' grouped by kind.
#'
#' With one group, the result is the opening, the group's `alone` sentence when
#' it has one, then its bullets. With several groups, it is the opening, then
#' each heading with its bullets under it, in the order given. At most `cap`
#' bullets are shown in all; the rest are counted in a last line, "and 12 more,
#' all listed under this finding." (the app's fold-out list under the finding
#' holds them all). The bullets that are shown are shared out across the groups,
#' one bullet per group in turn, so a small group is never hidden behind a large
#' one. Each group keeps its own order.
#'
#' @param opening Sentence(s) before the list, or NULL / "" for none.
#' @param groups  A list of .bullet_group(); groups without bullets are left out.
#' @param cap Bullets shown in all. NULL,
#'                NA or Inf lists every bullet (TS_DUPLICATE_SERIES lists every
#'                pair).
#' @return One string, lines joined by "\n".
#' @noRd
.bullet_groups <- function(opening, groups, cap = 10L) {
  groups <- Filter(function(g) length(g$bullets) > 0L, groups)
  open <- if (length(opening)) opening[!is.na(opening) & nzchar(opening)] else character(0)
  if (!length(groups)) return(paste(open, collapse = "\n"))
  sizes <- vapply(groups, function(g) length(g$bullets), integer(1))
  no_cap <- is.null(cap) || length(cap) != 1L || is.na(cap) || is.infinite(cap)
  shown <- if (no_cap || sum(sizes) <= cap) sizes else {
    # A turn each, in order, until the cap is reached.
    s <- integer(length(sizes)); left <- as.integer(cap)
    while (left > 0L) {
      for (k in seq_along(sizes)) {
        if (left == 0L) break
        if (s[k] < sizes[k]) { s[k] <- s[k] + 1L; left <- left - 1L }
      }
    }
    s
  }
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  bullet <- function(x) ifelse(startsWith(x, .BULLET), x, paste0(.BULLET, x))
  body <- if (length(groups) == 1L) {
    g <- groups[[1L]]
    alone <- g$alone[!is.na(g$alone) & nzchar(g$alone)]
    c(alone, bullet(utils::head(g$bullets, shown[1L])))
  } else {
    unlist(lapply(seq_along(groups), function(k) {
      g <- groups[[k]]
      c(gsub("{n}", big(sizes[k]), g$heading, fixed = TRUE),
        bullet(utils::head(g$bullets, shown[k])))
    }), use.names = FALSE)
  }
  more <- sum(sizes) - sum(shown)
  paste(c(open, body,
          if (more > 0L) sprintf("and %s more, all listed under this finding.", big(more))),
        collapse = "\n")
}
