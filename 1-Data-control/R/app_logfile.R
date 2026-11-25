# =============================================================================
# app_logfile.R
# Where the app's log lines go. The container log (the app's stderr) is the only
# place the server keeps them, and it is lost every time the container is
# replaced, which happens on every update. So when a log file is named, every
# [mebr-run], [mebr-check] and [mebr-peek] line is also appended to it, one line
# each, in UTF-8. The file can sit on a folder of the host (docker run -v), so
# it outlives the container.
#
#   * The environment variable MEBR_APP_LOG_FILE or the option mebr.app_log_file
#     names the file. mdb_run_app() reads it once at launch, as it reads
#     MEBR_APP_ASYNC_PEEK. When neither is set, the lines go to stderr only.
#   * When the file is over 20 MB (the option mebr.app_log_max_bytes, which the
#     tests lower) it is renamed to <file>.1, replacing an older one, and a new
#     file is started. So the log takes at most about 40 MB.
#   * A failure to write to the file, whatever its reason (no folder, no
#     permission, a full disk), never reaches the session: the line has already
#     gone to stderr.
#
# The lines hold no file name, no submission name and no values. check_errors.R
# and run_reference.R describe what they do hold.
# =============================================================================

# The size past which the file is started afresh.
.APP_LOG_MAX_BYTES <- 20 * 1024^2

# The file mdb_run_app() starts the app with: the environment variable
# MEBR_APP_LOG_FILE when it is set, else the option mebr.app_log_file, else NULL
# (no file).
#' @noRd
.app_log_file_setting <- function(env = Sys.getenv("MEBR_APP_LOG_FILE", ""),
                                  opt = getOption("mebr.app_log_file")) {
  v <- trimws(env)
  if (!nzchar(v)) {
    v <- if (is.character(opt) && length(opt) == 1L && !is.na(opt)) trimws(opt) else ""
  }
  if (nzchar(v)) path.expand(v) else NULL
}

# At launch, says where the lines also go and whether that file can be written.
# Opening the file for appending creates it (empty) when it is missing, so a
# missing folder or a permission problem shows up at launch and not when the
# first line is written.
#' @noRd
.app_log_file_announce <- function(path = getOption("mebr.app_log_file")) {
  if (is.null(path)) return(invisible(NULL))
  ok <- tryCatch({
    con <- file(path, open = "ab")
    close(con)
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  message(if (ok) sprintf("mebr: the run log lines are also written to %s", path)
          else sprintf(paste("mebr: cannot write to the run log file %s;",
                             "the lines go to the container log only"), path))
  invisible(ok)
}

# Append one line to the file at `path`, starting a new file first when it is
# over the size limit. TRUE when it was written. Never an error and never a
# warning.
#' @noRd
.app_log_append <- function(line, path) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path))
    return(invisible(FALSE))
  ok <- tryCatch({
    max <- suppressWarnings(as.numeric(getOption("mebr.app_log_max_bytes",
                                                 .APP_LOG_MAX_BYTES)))
    if (length(max) != 1L || !is.finite(max)) max <- .APP_LOG_MAX_BYTES
    size <- suppressWarnings(file.size(path))
    if (!is.na(size) && size > max) {
      older <- paste0(path, ".1")
      suppressWarnings({ unlink(older); file.rename(path, older) })
    }
    con <- file(path, open = "ab")
    on.exit(close(con), add = TRUE)
    writeBin(charToRaw(enc2utf8(paste0(line, "\n"))), con)
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  invisible(isTRUE(ok))
}

# The one way a log line leaves the app: it is written to stderr, which the
# container log keeps, and to the log file when one is named. Line breaks in the
# text are replaced by spaces, so the line stays one line. A logging failure
# never reaches the session.
#' @noRd
.app_log_write <- function(line) {
  line <- tryCatch(gsub("[\r\n]+", " ", as.character(line)[1]), error = function(e) NA_character_)
  if (is.na(line)) return(invisible(NULL))
  try(cat(line, "\n", sep = "", file = stderr()), silent = TRUE)
  try(.app_log_append(line, getOption("mebr.app_log_file")), silent = TRUE)
  invisible(line)
}
