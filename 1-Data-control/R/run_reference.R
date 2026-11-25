# =============================================================================
# run_reference.R
# Two short identifiers that tie the app's log lines to one submitter's attempt
# without a name in them.
#
#   REFERENCE  MDB-YYYYMMDD-HHMMSS-xxxx, made in the main process, one for each
#              upload. Every [mebr-peek], [mebr-check] and [mebr-run] line of that
#              upload's checks, re-checks and builds carries it as ref=, the error
#              banner and the error report show it as "Reference ...", and the
#              worker can read it with .mdb_run_reference(). So a reference a
#              submitter quotes is one search in the log for the whole attempt.
#   FINGERPRINT the first 12 hex characters of the SHA-256 of the uploaded file's
#              bytes (fp=). The same file gives the same fingerprint however many
#              times and by whoever it is sent, so a file that keeps failing can be
#              followed across attempts. It holds nothing of the file's name or
#              content.
#
# Neither is built from the submission: the reference is a clock stamp and four
# random characters, the fingerprint a hash of bytes.
# =============================================================================

# The reference a run is part of, as the worker sees it: the app's main process
# hands it to the worker with every call (options(mebr.run_reference = ...)), so
# a text made in the worker can quote it ("please mention reference ..."). NULL
# when there is none: a batch run, or any code outside the app's worker.
#' @noRd
.mdb_run_reference <- function() {
  r <- getOption("mebr.run_reference")
  if (is.character(r) && length(r) == 1L && !is.na(r) && nzchar(trimws(r))) trimws(r) else NULL
}

# The references this process made in the second its latest reference was made,
# so that two references made in the same second always differ. Four random hex
# characters alone would now and then give the same reference twice.
.reference_env <- new.env(parent = emptyenv())
.reference_env$stamp <- ""
.reference_env$used  <- character(0)

# Four random hex characters. Not from R's random number generator: drawing from
# it would move the stream a caller who set a seed relies on.
#' @noRd
.mdb_random_hex4 <- function() {
  tryCatch(paste(as.character(openssl::rand_bytes(2L)), collapse = ""),
           error = function(e) {
             # If openssl fails, fall back to the clock in milliseconds plus a
             # counter.
             n <- (.reference_env$counter %||% 0L) + 1L
             .reference_env$counter <- n
             sprintf("%04x", as.integer((as.numeric(Sys.time()) * 1000 + n * 7919) %% 65536))
           })
}

#' A new reference: "MDB-YYYYMMDD-HHMMSS-xxxx", the server's local time and four
#' random hex characters. Two made in the same second differ.
#' @noRd
.mdb_new_reference <- function(time = Sys.time()) {
  stamp <- format(time, "%Y%m%d-%H%M%S")
  if (!identical(.reference_env$stamp, stamp)) {
    .reference_env$stamp <- stamp
    .reference_env$used  <- character(0)
  }
  tail <- .mdb_random_hex4()
  for (i in seq_len(100L)) {
    if (!tail %in% .reference_env$used) break
    tail <- .mdb_random_hex4()
  }
  .reference_env$used <- c(.reference_env$used, tail)
  paste0("MDB-", stamp, "-", tail)
}

#' TRUE for a string in the reference format.
#' @noRd
.mdb_is_reference <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) &&
    grepl("^MDB-[0-9]{8}-[0-9]{6}-[0-9a-f]{4}$", x)
}

#' The fingerprint of an upload. For one file, it is the first 12 hex characters
#' of the SHA-256 of its bytes (what `sha256sum file | cut -c1-12` prints). For
#' several files, it is the first 12 hex characters of the SHA-256 of their
#' per-file hashes, sorted and joined with no separator, so the order the files
#' came in does not matter. NA when a file cannot be read, because a fingerprint
#' of part of an upload would mislead.
#'
#' Reads the whole file, so the app normally makes it in the separate process
#' that takes the quick look at an uploaded file (app_peek.R), not in the main
#' process that serves every visitor.
#' @noRd
.mdb_file_fingerprint <- function(paths) {
  paths <- as.character(paths)
  if (!length(paths) || anyNA(paths)) return(NA_character_)
  hs <- tryCatch(vapply(paths, .mdb_sha256_file, character(1), USE.NAMES = FALSE),
                 error = function(e) NA_character_, warning = function(w) NA_character_)
  if (anyNA(hs) || !all(grepl("^[0-9a-f]{64}$", hs))) return(NA_character_)
  all <- if (length(hs) == 1L) hs
         else paste(unclass(openssl::sha256(charToRaw(paste(sort(hs, method = "radix"),
                                                            collapse = "")))), collapse = "")
  substr(all, 1L, 12L)
}

# The SHA-256 of a file's bytes as 64 hex characters, read in chunks (a 49 MB file
# takes about 0.1 s and no memory to speak of).
#' @noRd
.mdb_sha256_file <- function(path) {
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  paste(unclass(openssl::sha256(con)), collapse = "")
}

#' @noRd
.mdb_is_fingerprint <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && grepl("^[0-9a-f]{12}$", x)
}

# A reference or a fingerprint as one token for a key=value log line. A
# reference is trimmed, any character other than a letter, a digit or _ . : -
# becomes _, and a missing or empty one becomes "-". A fingerprint is given as
# it is when it is a valid one, else "-". The line is read by people and
# searched with grep, so nothing in it may contain a space or a line break.
#' @noRd
.mdb_log_ref_token <- function(x) {
  x <- tryCatch(as.character(x)[1], error = function(e) NA_character_)
  if (length(x) != 1L || is.na(x)) return("-")
  x <- gsub("[^A-Za-z0-9_.:-]", "_", trimws(x))
  if (nzchar(x)) x else "-"
}

#' @noRd
.mdb_log_fp_token <- function(x) {
  x <- tryCatch(as.character(x)[1], error = function(e) NA_character_)
  if (.mdb_is_fingerprint(x)) x else "-"
}
