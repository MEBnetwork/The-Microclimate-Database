# =============================================================================
# COLLISION TOOLS
# =============================================================================
# Console helpers for inspecting and resolving ingest collisions. A collision is
# two files that resolve to the same dataset identifier, e.g., a workbook and a
# parquet file. normalise_structure() detects collisions and analyse_collision()
# describes each one, both in ingest.R. The app and the check do not call these
# helpers.
# =============================================================================


# ---- Pretty-print a collision report ----------------------------------------
#' @param report  A single per-sheet collision report from analyse_collision().
#' @noRd
print_collision <- function(report) {
  cat("\n", strrep("-", 60), "\n", sep = "")
  cat(" COLLISION: sheet '", report$sheet_name,
      "' vs '", report$new_file, "'\n", sep = "")
  cat(" Relationship: ", report$relationship, "\n", sep = "")
  cat(strrep("-", 60), "\n")
  
  # File timestamps when available
  has_ts <- !is.na(report$sheet_mtime) || !is.na(report$new_mtime)
  if (has_ts) {
    if (!is.na(report$sheet_mtime))
      cat(sprintf(" Spreadsheet last modified : %s\n", report$sheet_mtime))
    if (!is.na(report$new_mtime))
      cat(sprintf(" Flat file last modified   : %s\n", report$new_mtime))
    cat("\n")
  }
  
  # Dimension summary - align row counts on the longer of the two labels
  label_sheet <- paste0(" Sheet '", report$sheet_name, "'")
  label_new   <- paste0(" ", report$new_file)
  w <- max(nchar(label_sheet), nchar(label_new))
  cat(sprintf("%-*s  %8d rows  x %3d cols\n",
              w, label_sheet, report$sheet_rows, report$sheet_cols))
  cat(sprintf("%-*s  %8d rows  x %3d cols\n",
              w, label_new, report$new_rows, report$new_cols))
  cat(sprintf("\n Column overlap: %d shared (%.0f%% of sheet columns)\n",
              length(report$shared_cols), report$column_coverage * 100))
  
  # Key alignment
  if (length(report$key_alignment) > 0) {
    cat("\n Key alignment (sheet values found in flat file):\n")
    for (ka in report$key_alignment) {
      if (is.na(ka$coverage)) {
        cat(sprintf("   %-22s  no non-NA values in sheet\n", ka$key))
      } else {
        pct   <- sprintf("%.0f%%", ka$coverage * 100)
        label <- if (ka$coverage == 1) " [all matched]" else
          if (ka$coverage == 0) " [none matched]" else ""
        cat(sprintf("   %-22s  %d / %d values found (%s)%s\n",
                    ka$key, ka$n_found, ka$n_sheet, pct, label))
      }
    }
  } else if (length(report$shared_cols) == 0) {
    cat("\n No shared columns - key alignment check not possible.\n")
  }
  
  # Extra columns
  if (length(report$only_in_new) > 0 && length(report$only_in_new) <= 10) {
    cat("\n Columns only in flat file: ",
        paste(report$only_in_new, collapse = ", "), "\n", sep = "")
  } else if (length(report$only_in_new) > 10) {
    cat(sprintf("\n Columns only in flat file: %d (too many to list)\n",
                length(report$only_in_new)))
  }
  if (length(report$only_in_sheet) > 0 && length(report$only_in_sheet) <= 10) {
    cat(" Columns only in sheet:     ",
        paste(report$only_in_sheet, collapse = ", "), "\n", sep = "")
  }
  
  # Content match summary
  cd <- report$content_diffs
  if (!is.null(cd) && length(cd) > 0) {
    n_skipped <- sum(vapply(cd, `[[`, logical(1), "skipped"))
    checked   <- Filter(function(x) !x$skipped, cd)
    
    if (length(checked) > 0) {
      # Columns where sheet has values not in new file
      has_sheet_only <- Filter(function(x) x$n_only_in_sheet > 0, checked)
      # Columns where data is identical
      n_identical <- sum(vapply(checked, function(x)
        x$n_only_in_sheet == 0 && x$n_only_in_new == 0, logical(1)))
      
      cat(sprintf("\n Content match (%d columns checked", length(checked)))
      if (n_skipped > 0) cat(sprintf(", %d skipped", n_skipped))
      cat("):\n")
      cat(sprintf("   Identical values: %d  |  Sheet has extra: %d\n",
                  n_identical, length(has_sheet_only)))
      
      if (length(has_sheet_only) > 0) {
        cat("\n   Columns with values only in sheet (potential new data):\n")
        for (d in has_sheet_only) {
          cat(sprintf("     %-22s  %d value(s) only in sheet",
                      d$column, d$n_only_in_sheet))
          if (length(d$sample_only_sheet) > 0) {
            sample_str <- paste(d$sample_only_sheet, collapse = ", ")
            if (nchar(sample_str) > 50) sample_str <- paste0(substr(sample_str, 1, 47), "...")
            cat(sprintf("  [e.g. %s]", sample_str))
          }
          cat("\n")
        }
      }
    } else if (n_skipped > 0) {
      cat(sprintf("\n Content match: all %d columns skipped (too many unique values)\n",
                  n_skipped))
    }
  }
  
  cat("\n")
  invisible(report)
}


# ---- Collision resolver (interactive) ----------------------------------------
#' Interactively resolve collisions from normalise_structure().
#'
#' For each colliding identifier, the function prints the report for every
#' sheet. It then asks for one decision that covers the whole identifier:
#'   keep_sheets  - keep the spreadsheet sheets, discard the flat file.
#'   keep_flat    - replace all spreadsheet sheets with the flat file.
#'   keep_both    - keep the sheets and add the flat file as an extra sheet.
#'
#' @param norm       Object returned by normalise_structure().
#' @param decisions  Optional named list of pre-set decisions. Names are
#'                   identifiers, values are one of "keep_sheets", "keep_flat",
#'                   "keep_both". Identifiers not in this list will be prompted
#'                   interactively.
#' @return The normalised_data object with collisions resolved.
#' @noRd
resolve_collisions <- function(norm, decisions = NULL) {
  
  if (!inherits(norm, "normalised_data")) {
    stop("Expected an object from normalise_structure().")
  }
  
  if (length(norm$collisions) == 0) {
    message("No collisions to resolve.")
    return(norm)
  }
  
  valid_choices <- c("keep_sheets", "keep_flat", "keep_both")
  
  for (id in names(norm$collisions)) {
    coll    <- norm$collisions[[id]]
    reports <- coll$reports   # named list of per-sheet reports
    new_df  <- coll$new_df
    
    # Print one report per sheet
    for (sheet_nm in names(reports)) {
      print_collision(reports[[sheet_nm]])
    }
    
    # One decision for the whole identifier
    if (!is.null(decisions) && id %in% names(decisions)) {
      choice <- match.arg(decisions[[id]], valid_choices)
      cat(" Pre-set decision: ", choice, "\n\n", sep = "")
    } else {
      new_file <- reports[[1]]$new_file   # same for all sheets
      cat(" Options (apply to all sheets for '", id, "'):\n", sep = "")
      cat("   1 = keep_sheets - keep spreadsheet sheets, discard '",
          new_file, "'\n", sep = "")
      cat("   2 = keep_flat   - replace sheets with '",
          new_file, "'\n", sep = "")
      cat("   3 = keep_both   - keep sheets AND add '",
          new_file, "' as an extra sheet\n\n", sep = "")
      
      ans <- readline(prompt = paste0(" Choice for '", id, "' [1/2/3]: "))
      choice <- switch(trimws(ans),
                       "1" = "keep_sheets",
                       "2" = "keep_flat",
                       "3" = "keep_both",
                       {
                         message("  Invalid input - defaulting to keep_sheets.")
                         "keep_sheets"
                       }
      )
    }
    
    new_file <- reports[[1]]$new_file
    
    # Apply
    is_nested_coll <- isTRUE(coll$nested)
    
    if (choice == "keep_sheets") {
      message("  -> Keeping sheets for '", id, "', discarding '", new_file, "'.")
      
    } else if (choice == "keep_flat") {
      if (is_nested_coll) {
        message("  -> Replacing sheets for '", id, "' with all sheets from '", new_file, "'.")
        norm$data[[id]] <- new_df   # new_df is already a named list of sheets
      } else {
        message("  -> Replacing sheets for '", id, "' with '", new_file, "'.")
        norm$data[[id]] <- list(Data = new_df)
      }
      
    } else if (choice == "keep_both") {
      if (is_nested_coll) {
        # Merge sheets from both, avoiding name clashes
        for (new_sn in names(new_df)) {
          slot <- new_sn
          if (slot %in% names(norm$data[[id]])) {
            ext  <- tools::file_ext(new_file)
            slot <- paste0(new_sn, "_", ext)
          }
          norm$data[[id]][[slot]] <- new_df[[new_sn]]
        }
        message("  -> Merged ", length(new_df), " sheet(s) from '", new_file,
                "' into '", id, "'.")
      } else {
        ext  <- tools::file_ext(new_file)
        slot <- paste0("Data_", ext)
        if (slot %in% names(norm$data[[id]])) {
          i <- 2L
          while (paste0(slot, "_", i) %in% names(norm$data[[id]])) i <- i + 1L
          slot <- paste0(slot, "_", i)
        }
        message("  -> Adding '", new_file, "' as '", id, "' / '", slot, "'.")
        norm$data[[id]][[slot]] <- new_df
      }
    }
  }
  
  norm$collisions <- list()
  message("\nAll collisions resolved.")
  norm
}


# =============================================================================
# Visual inspection helper for normalise_structure collisions.
# =============================================================================

#' Inspect a collision: compare shared columns between existing sheets and
#' the incoming flat file.
#'
#' @param norm       A `normalised_data` object (with $data and $collisions).
#' @param name       Name (character) or index (integer) into norm$collisions.
#' @param n_sample   Number of sample values to show per column (default 3).
#' @return Invisibly returns the comparison data.frame.
#' @noRd
inspect_collision <- function(norm, name = 1L, n_sample = 3L) {
  
  
  # ---- resolve collision ----------------------------------------------------
  if (is.numeric(name)) {
    if (name > length(norm$collisions)) stop("Collision index out of range.")
    name <- names(norm$collisions)[name]
  }
  coll   <- norm$collisions[[name]]
  if (is.null(coll)) stop("No collision named '", name, "'.")
  
  reports <- coll$reports
  new_data <- coll$new_df
  is_nested_coll <- isTRUE(coll$nested)
  
  # For nested collisions, stack new sheets into a single frame for comparison.
  # For flat collisions, new_data is already a single data.frame.
  if (is_nested_coll) {
    new_df <- as.data.frame(
      data.table::rbindlist(new_data, use.names = TRUE, fill = TRUE)
    )
  } else {
    new_df <- new_data
  }
  
  # The shared columns, the relationship and the content comparison are taken
  # from the first report, which compares the new file with the first existing
  # sheet. Columns the new file shares only with a later sheet are not shown.
  # TODO: Show the shared columns of every existing sheet.
  report <- reports[[1]]
  
  # ---- gather existing sheets -----------------------------------------------
  sheets <- norm$data[[name]]
  if (is.null(sheets)) stop("No existing data for '", name, "' in norm$data.")
  
  shared <- report$shared_cols
  
  cat("\n")
  cat("==============================================================\n")
  cat("  COLLISION INSPECTION: ", name, "\n")
  cat("  Relationship: ", report$relationship, "\n")
  cat("  Shared columns: ", length(shared), "\n")
  cat("==============================================================\n\n")
  
  # ---- build per-column comparison ------------------------------------------
  # Stack all existing sheets into one frame (shared cols only) for comparison
  sheet_frames <- lapply(names(sheets), function(s) {
    df <- sheets[[s]]
    cols_present <- intersect(shared, names(df))
    if (length(cols_present) == 0) return(NULL)
    df[, cols_present, drop = FALSE]
  })
  sheet_frames <- Filter(Negate(is.null), sheet_frames)
  
  if (length(sheet_frames) > 0) {
    sheet_combined <- as.data.frame(
      data.table::rbindlist(sheet_frames, use.names = TRUE, fill = TRUE)
    )
  } else {
    sheet_combined <- data.frame()
  }
  
  # ---- helper: summarise one column -----------------------------------------
  col_summary <- function(col_name, df) {
    if (!col_name %in% names(df) || nrow(df) == 0) {
      return(list(
        class  = NA_character_,
        n      = 0L,
        na_pct = NA_real_,
        unique = 0L,
        sample = ""
      ))
    }
    x <- df[[col_name]]
    na_pct  <- round(100 * mean(is.na(x)), 1)
    uniq    <- length(unique(x[!is.na(x)]))
    # Grab a few non-NA unique values as a readable sample
    vals <- unique(x[!is.na(x)])
    vals <- head(vals, n_sample)
    sample_str <- paste(as.character(vals), collapse = " | ")
    if (nchar(sample_str) > 60) sample_str <- paste0(substr(sample_str, 1, 57), "...")
    
    list(
      class  = paste(class(x), collapse = "/"),
      n      = nrow(df),
      na_pct = na_pct,
      unique = uniq,
      sample = sample_str
    )
  }
  
  # ---- assemble comparison table --------------------------------------------
  rows <- lapply(shared, function(col) {
    s <- col_summary(col, sheet_combined)
    n <- col_summary(col, new_df)
    data.frame(
      column        = col,
      class_sheets  = s$class,
      class_new     = n$class,
      type_match    = identical(s$class, n$class),
      na_pct_sheets = s$na_pct,
      na_pct_new    = n$na_pct,
      uniq_sheets   = s$unique,
      uniq_new      = n$unique,
      sample_sheets = s$sample,
      sample_new    = n$sample,
      stringsAsFactors = FALSE
    )
  })
  comp <- do.call(rbind, rows)
  
  # ---- print comparison table -----------------------------------------------
  cat("--- Shared-column comparison ---\n\n")
  # Print with some alignment
  print(comp[, c("column", "class_sheets", "class_new", "type_match",
                 "na_pct_sheets", "na_pct_new", "uniq_sheets", "uniq_new")],
        row.names = FALSE, right = FALSE)
  
  cat("\n--- Sample values (sheets \u2192 new file) ---\n\n")
  for (i in seq_len(nrow(comp))) {
    cat(sprintf("  %-25s  sheets: %s\n", comp$column[i], comp$sample_sheets[i]))
    cat(sprintf("  %-25s  new:    %s\n", "",              comp$sample_new[i]))
  }
  
  # ---- sheet-level detail ---------------------------------------------------
  cat("\n--- Existing sheets ---\n\n")
  for (s in names(sheets)) {
    df <- sheets[[s]]
    cat(sprintf("  %-20s %d rows x %d cols\n", s, nrow(df), ncol(df)))
  }
  
  if (is_nested_coll) {
    cat(sprintf("\n--- New file (%s): %d sheet(s) ---\n\n", coll$new_file,
                length(new_data)))
    for (s in names(new_data)) {
      cat(sprintf("  %-20s %d rows x %d cols\n", s, nrow(new_data[[s]]),
                  ncol(new_data[[s]])))
    }
  } else {
    cat(sprintf("\n--- New file: %d rows x %d cols ---\n", report$new_rows, report$new_cols))
  }
  
  if (length(report$only_in_new) > 0) {
    extra <- report$only_in_new
    cat(sprintf("  Columns only in new file (%d): ", length(extra)))
    if (length(extra) <= 10) {
      cat(paste(extra, collapse = ", "), "\n")
    } else {
      cat(paste(head(extra, 10), collapse = ", "), ", ...\n")
    }
  }
  
  # ---- content match detail --------------------------------------------------
  cd <- report$content_diffs
  if (!is.null(cd) && length(cd) > 0) {
    cat("\n--- Content match (per shared column) ---\n\n")
    cat(sprintf("  Verdict: %s\n\n", report$content_verdict))
    
    checked <- Filter(function(x) !x$skipped, cd)
    skipped <- Filter(function(x) x$skipped, cd)
    
    if (length(checked) > 0) {
      # Build summary table
      cm_rows <- lapply(checked, function(d) {
        data.frame(
          column         = d$column,
          uniq_sheet     = d$n_unique_sheet,
          uniq_new       = d$n_unique_new,
          only_in_sheet  = d$n_only_in_sheet,
          only_in_new    = d$n_only_in_new,
          sheet_covered  = if (!is.na(d$pct_sheet_covered))
            sprintf("%.0f%%", d$pct_sheet_covered * 100) else "NA",
          stringsAsFactors = FALSE
        )
      })
      cm_df <- do.call(rbind, cm_rows)
      print(cm_df, row.names = FALSE, right = FALSE)
      
      # Show samples for columns with sheet-only values
      has_extra <- Filter(function(x) x$n_only_in_sheet > 0, checked)
      if (length(has_extra) > 0) {
        cat("\n  Values only in sheet (potential new data):\n")
        for (d in has_extra) {
          cat(sprintf("    %-22s  %s\n", d$column,
                      paste(d$sample_only_sheet, collapse = ", ")))
        }
      }
    }
    
    if (length(skipped) > 0) {
      cat(sprintf("\n  Skipped %d column(s) (too many unique values):\n",
                  length(skipped)))
      for (d in skipped) {
        cat(sprintf("    %-22s  %s\n", d$column, d$reason))
      }
    }
  }
  
  cat("\n")
  invisible(comp)
}
