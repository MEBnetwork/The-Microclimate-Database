# =============================================================================
# run_from_env.R
#
# The environment-variable adapter for running the pipeline from the command
# line. run_pipeline_from_env() reads the MDB_* variables it needs once and
# resolves an output directory, by asking in an interactive session if needed.
# It then builds an mdb_config and calls run_pipeline(), which takes its
# settings from that config. The command-line entry point is a one-liner that
# calls run_pipeline_from_env().
# =============================================================================

# Write (or replace) a KEY=value line in a .Renviron file.
.write_renviron_entry <- function(key, value, path = ".Renviron") {
  lines <- if (file.exists(path)) readLines(path) else character(0)
  lines <- lines[!grepl(sprintf("^\\s*%s\\s*=", key), lines)]
  lines <- c(lines, sprintf("%s=%s", key, value))
  writeLines(lines, path)
  cat(sprintf("Saved %s=%s to %s\n",
              key, value, normalizePath(path, mustWork = FALSE)))
}

# Resolve the output directory: env var wins; otherwise prompt in an interactive
# session (offering to persist to .Renviron), or error in a non-interactive one.
.resolve_output_dir <- function() {
  override <- Sys.getenv("MDB_OUTPUT_DIR", unset = "")
  if (nzchar(override)) return(override)

  if (!interactive()) {
    stop(paste0(
      "MDB_OUTPUT_DIR is not set and no interactive R session is available.\n",
      "Set it in .Renviron at the repo root, e.g.:\n",
      "  MDB_OUTPUT_DIR=/path/to/output\n",
      "Or via shell env before invoking Rscript."), call. = FALSE)
  }

  home <- if (.Platform$OS.type == "windows") {
    Sys.getenv("USERPROFILE", unset = path.expand("~"))
  } else {
    Sys.getenv("HOME", unset = "~")
  }
  suggested <- file.path(home, "MDB_EXPORT")
  cat("\n", strrep("-", 64), "\n", sep = "")
  cat("MDB_OUTPUT_DIR not yet configured for this machine.\n")
  cat(sprintf("Suggested default:  %s\n", suggested))
  cat("Press Enter to accept, or paste a different absolute path:\n")
  cat(strrep("-", 64), "\n", sep = "")
  response <- trimws(readline("> "))
  chosen <- if (nzchar(response)) response else suggested

  cat(sprintf("\nUsing OUTPUT_DIR = %s\n", chosen))
  cat("Save to .Renviron so future runs skip this prompt? (Y/n): ")
  persist <- trimws(readline(""))
  if (!identical(tolower(substr(persist, 1, 1)), "n")) {
    .write_renviron_entry("MDB_OUTPUT_DIR", chosen)
    cat("Tip: run `readRenviron('.Renviron')` to load it into the current ",
        "session, or restart R.\n", sep = "")
  }
  chosen
}

#' Run the pipeline from MDB_* environment variables
#'
#' Reads `MDB_DATA_DIR`, `MDB_OUTPUT_DIR`, `MDB_FILE_FILTER`,
#' `MDB_VALIDATE_ONLY`, and `MDB_REFERENCE_YEAR`, builds an [mdb_config()], and
#' calls [run_pipeline()]. This is the command-line entry point;
#' [run_pipeline()]
#' itself takes its settings from the config rather than from these variables.
#'
#' @return The pipeline `state`, invisibly.
#' @export
run_pipeline_from_env <- function() {
  data_dir <- Sys.getenv("MDB_DATA_DIR", unset = NA_character_)
  if (is.na(data_dir) || !nzchar(data_dir)) {
    stop("MDB_DATA_DIR is not set. Set it before running, e.g.\n",
         "  Sys.setenv(MDB_DATA_DIR = '/path/to/input')\n",
         "  -- or use run_batches().", call. = FALSE)
  }
  if (!dir.exists(data_dir)) {
    stop("MDB_DATA_DIR points at a folder that does not exist:\n  ", data_dir, call. = FALSE)
  }

  output_dir <- .resolve_output_dir()
  if (!dir.exists(output_dir)) {
    if (!dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)) {
      stop(sprintf("OUTPUT_DIR '%s' is not writable.", output_dir), call. = FALSE)
    }
  }
  message(sprintf("Output directory: %s", output_dir))

  ff <- Sys.getenv("MDB_FILE_FILTER", unset = "")
  file_filter <- if (nzchar(trimws(ff))) trimws(strsplit(ff, ",")[[1]]) else NULL

  validate_only <- mdb_validate_only()

  ry <- suppressWarnings(as.integer(Sys.getenv("MDB_REFERENCE_YEAR", "")))
  reference_year <- if (is.na(ry)) as.integer(format(Sys.Date(), "%Y")) else ry

  cfg <- mdb_config(
    data_dir       = data_dir,
    output_dir     = output_dir,
    validate_only  = validate_only,
    file_filter    = file_filter,
    reference_year = reference_year
  )
  run_pipeline(cfg)
}
