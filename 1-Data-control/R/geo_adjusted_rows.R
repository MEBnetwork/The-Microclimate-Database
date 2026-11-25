# =============================================================================
# geo_adjusted_rows.R
#
# THE ROWS OF THE AUTOMATIC COORDINATE AND COUNTRY CODE CORRECTIONS
# The corrections made by canonicalise_geo.R happen in the clean step and are
# recorded in the transformations log, but the log keeps only the first five
# rows of a rewrite, or none. The Your file tab and the review workbook mark
# every row that was changed, so the rows are worked out here, once the clean
# step has made the corrections: each cell of the sheet as submitted (norm_orig)
# is compared with the sheet as the clean step left it, for the columns and
# values the log says were rewritten. Each row gets one per-row record in the
# format merge_sh_into_sl() takes, with that correction's standard line as its
# detail.
# =============================================================================

#' The sentence shown for one repaired coordinate. Its first part says what
#' looked wrong. It is chosen by comparing the sign and the digits of the number
#' as submitted (`was`) with the number written (`now`). The cases are the
#' decimal point only, the minus sign only, wrong or missing, and the decimal
#' point together with a minus sign that was wrong or missing. `x` is the cell
#' as submitted and `y` the value written, both as text.
#' @noRd
.geo_decimal_line <- function(x, was, now, y) {
  flipped <- is.finite(was) && is.finite(now) && was != 0 && now != 0 && sign(was) != sign(now)
  same_digits <- is.finite(was) && is.finite(now) &&
    abs(abs(was) - abs(now)) <= 1e-9 * max(1, abs(was))
  why <- if (!flipped) "The decimal point looked misplaced,"
         else if (same_digits && now > 0) "The minus sign looked wrong,"
         else if (same_digits) "A minus sign looked missing,"
         else if (now < 0) "The decimal point looked misplaced and a minus sign looked missing,"
         # the decimal point moved and the minus sign taken away (a repair can make this;
         # -5118 to 51.18 in Belgium).
         else "The decimal point looked misplaced and the minus sign looked wrong,"
  sprintf("We changed %s to %s. %s and %s falls inside the country in COUNTRY_CODE.", x, y, why, y)
}

#' The per-row records of the corrections GEO_COUNTRY_CODE_ADJUSTED,
#' GEO_LONGITUDE_ADJUSTED, GEO_DECIMAL_ADJUSTED and GEO_SWAP_ADJUSTED, for every
#' dataset, as sl_results entries of the form list(flags, per_row). Only
#' datasets that have such rows are in the result. The flags reach the report
#' from the transformations log, through .route_geo_adjustments, so `flags` is
#' empty here.
#' @param norm_orig The sheets as submitted, per dataset.
#' @param norm_data The sheets as CLEAN left them, per dataset.
#' @param ids       The datasets; all of `norm_data` by default.
#' @return A named list, id -> list(flags, per_row).
#' @noRd
.geo_adjusted_results <- function(norm_orig, norm_data, ids = names(norm_data)) {
  empty_flags <- data.frame(severity = character(0), flag = character(0),
                            column = character(0), description = character(0),
                            suggestion = character(0), stringsAsFactors = FALSE)
  stages <- c("validate_geo_cc", "normalise_longitude", "repair_coordinates", "apply_geo_swap")
  out <- list()
  for (id in ids) {
    tryCatch({
      tx <- get_transformations(id)
      tx <- tx[tx$stage %in% stages, , drop = FALSE]
      if (!nrow(tx)) next
      sent_sheets <- norm_orig[[id]]; now_sheets <- norm_data[[id]]
      if (is.null(sent_sheets) || is.null(now_sheets)) next
      parts <- list()
      col_in <- function(df, cn) {
        at <- match(normalise_colname(cn), normalise_colname(names(df)))
        if (is.na(at)) NA_character_ else names(df)[at]
      }
      num <- function(x) suppressWarnings(as.numeric(as.character(x)))
      txt <- function(df, cn) .yf_chr(df[, cn, drop = FALSE])[[1]]
      # Formats a value with at most six decimals, as the correction wrote it.
      # R's default of seven significant digits would cut -212.654321 /
      # 147.345679 to 147.3457.
      show <- function(x) format(round(x, 6), digits = 15, scientific = FALSE, trim = TRUE,
                                 drop0trailing = TRUE)
      add <- function(sheet, rows, column, code, detail) {
        if (!length(rows)) return(invisible())
        sent <- sent_sheets[[sheet]]
        rc <- if (is.data.frame(sent)) find_rdi_col(sent) else NA_character_
        parts[[length(parts) + 1L]] <<- data.frame(
          sheet = sheet, row = as.integer(rows), column = column, flag_code = code,
          severity = "ADJUSTED", detail = rep(detail, length.out = length(rows)),
          rdi = if (is.na(rc)) NA_character_ else as.character(sent[[rc]])[rows],
          stringsAsFactors = FALSE)
        invisible()
      }
      # The sheet the coordinate steps read: the first sheet that has both
      # columns, trying the other sheets before the Metadata sheet, as the steps
      # themselves do.
      geo_sheet <- function(lat, lon, meta_sheet = "Metadata") {
        cands <- names(sent_sheets)
        for (s in c(setdiff(cands, meta_sheet), intersect(cands, meta_sheet)))
          if (is.data.frame(sent_sheets[[s]]) && !is.na(col_in(sent_sheets[[s]], lat)) &&
              !is.na(col_in(sent_sheets[[s]], lon))) return(s)
        NA_character_
      }
      # A three-letter country code written as its two-letter code.
      for (i in which(tx$stage == "validate_geo_cc")) {
        s <- tx$sheet[i]
        sent <- sent_sheets[[s]]; now <- now_sheets[[s]]
        if (!is.data.frame(sent) || !is.data.frame(now)) next
        cn <- col_in(sent, tx$column[i]); cm <- col_in(now, tx$column[i])
        if (is.na(cn) || is.na(cm)) next
        rows <- which(toupper(trimws(as.character(sent[[cn]]))) == toupper(tx$original[i]) &
                      toupper(trimws(as.character(now[[cm]]))) == toupper(tx$canonical[i]))
        add(s, rows, cn, "GEO_COUNTRY_CODE_ADJUSTED",
            sprintf("We changed %s to %s.", trimws(txt(sent, cn)[rows]), trimws(txt(now, cm)[rows])))
      }
      # A longitude beyond -180 to 180 written within it.
      for (i in which(tx$stage == "normalise_longitude")) {
        s <- tx$sheet[i]
        sent <- sent_sheets[[s]]; now <- now_sheets[[s]]
        if (!is.data.frame(sent) || !is.data.frame(now)) next
        cn <- col_in(sent, tx$column[i]); cm <- col_in(now, tx$column[i])
        if (is.na(cn) || is.na(cm)) next
        was <- num(sent[[cn]]); is_now <- num(now[[cm]])
        rows <- which(is.finite(was) & abs(was) > 180 & is.finite(is_now) &
                      abs(is_now - (((was + 180) %% 360) - 180)) < 1e-4)
        add(s, rows, cn, "GEO_LONGITUDE_ADJUSTED",
            sprintf(paste("We changed %s to %s. It is the same longitude written within -180 to",
                          "180, and it matches the country in COUNTRY_CODE."),
                    trimws(txt(sent, cn)[rows]), show(is_now[rows])))
      }
      # A coordinate with a misplaced decimal point (or a lost minus sign) repaired.
      for (i in which(tx$stage == "repair_coordinates")) {
        ll <- strsplit(tx$column[i], "/", fixed = TRUE)[[1]]
        if (length(ll) != 2L) next
        s <- geo_sheet(ll[1], ll[2])
        row <- suppressWarnings(as.integer(tx$sample[i]))
        if (is.na(s) || is.na(row)) next
        sent <- sent_sheets[[s]]; now <- now_sheets[[s]]
        if (!is.data.frame(now) || row > nrow(sent) || row > nrow(now)) next
        for (cn in ll) {
          cs <- col_in(sent, cn); cm <- col_in(now, cn)
          if (is.na(cs) || is.na(cm)) next
          was <- num(sent[[cs]])[row]; is_now <- num(now[[cm]])[row]
          if (!is.finite(was) || !is.finite(is_now) || abs(was - is_now) < 1e-9) next
          # There is one form for each kind of change (see .geo_decimal_line).
          add(s, row, cs, "GEO_DECIMAL_ADJUSTED",
              .geo_decimal_line(trimws(txt(sent, cs)[row]), was, is_now, show(is_now)))
        }
      }
      # The swap of latitude and longitude that the submitter confirmed. The
      # rows to mark are those that show the swap is needed, found on the sheet
      # as submitted: a latitude beyond 90, or a site that lies inside its
      # country only when swapped.
      for (i in which(tx$stage == "apply_geo_swap")) {
        ll <- strsplit(tx$column[i], "/", fixed = TRUE)[[1]]
        s <- tx$sheet[i]
        sent <- sent_sheets[[s]]
        if (length(ll) != 2L || !is.data.frame(sent)) next
        lat <- col_in(sent, ll[1]); lon <- col_in(sent, ll[2])
        if (is.na(lat) || is.na(lon)) next
        probe <- sent
        probe[[lat]] <- num(sent[[lat]]); probe[[lon]] <- num(sent[[lon]])
        cc <- col_in(sent, "Country_code")
        if (!is.na(cc)) probe[[cc]] <- tryCatch(normalise_country_code(probe[[cc]]),
                                                error = function(e) probe[[cc]])
        sw <- tryCatch(check_latlon_swap(probe, lat, lon, if (is.na(cc)) "Country_code" else cc),
                       error = function(e) list(status = "skip"))
        rows <- sort(unique(c(sw$issues$heuristic$rows, sw$issues$polygon_test$rows)))
        # The first pair is latitude and longitude as submitted: the row's two
        # cells in the order the tab shows them. The second pair has the same
        # two values the other way round.
        la <- trimws(txt(sent, lat)[rows]); lo <- trimws(txt(sent, lon)[rows])
        add(s, rows, paste(c(lat, lon), collapse = ", "), "GEO_SWAP_ADJUSTED",
            sprintf(paste("We changed (%s, %s) to (%s, %s). We swapped LATITUDE and LONGITUDE,",
                          "as you confirmed."), la, lo, lo, la))
      }
      if (length(parts))
        out[[id]] <- list(flags = empty_flags, per_row = do.call(rbind, parts))
    }, error = function(e) warning(sprintf(
      ".geo_adjusted_results [%s]: %s", id, conditionMessage(e))))
  }
  out
}
