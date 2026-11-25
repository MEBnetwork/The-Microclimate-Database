# The app runs the pipeline in a callr worker. Code that is SERIALISED into that
# worker does not execute inside the package namespace, so it can only see what
# the worker attached - and in production the worker attaches the package with
# library(mebr), which exposes only EXPORTED names.
#
# During development the worker instead uses pkgload::load_all(), which attaches
# every object including internals. That difference is what makes this class of
# bug invisible on a developer machine: an unexported helper called unqualified
# from the worker body works locally and fails in every deployed build.
#
# For example, .extract_meta_coords() or get_transformations() called
# unqualified would fail with "could not find function" in the Docker image.
# Because their call sites sit inside tryCatch(error = NULL), the Geolocation
# map and the EPSG decision card would silently disappear from the app, with
# nothing logged.
#
# This test walks the worker bodies and fails if any mebr object is referenced
# unqualified, so the next such call is caught at check time rather than by a
# user.

# Collect the anonymous functions handed to the worker session, i.e. the
# arguments of `<session>$call(...)` and `<session>$run(...)`.
.worker_bodies <- function(fn) {
  found <- list()
  walk <- function(e) {
    if (is.call(e)) {
      hd <- e[[1]]
      # Match X$call / X$run
      if (is.call(hd) && identical(as.character(hd[[1]]), "$") &&
          as.character(hd[[3]]) %in% c("call", "run")) {
        for (a in as.list(e)[-1]) {
          if (is.call(a) && identical(as.character(a[[1]]), "function")) found[[length(found) + 1]] <<- a
        }
      }
      for (a in as.list(e)) if (!missing(a)) try(walk(a), silent = TRUE)
    }
    invisible(NULL)
  }
  walk(body(fn))
  found
}

# Every name used in call position.
.called_names <- function(e, acc = character(0)) {
  if (is.call(e)) {
    hd <- e[[1]]
    if (is.name(hd)) acc <- c(acc, as.character(hd))
    for (a in as.list(e)) if (!missing(a)) acc <- .called_names(a, acc)
  }
  acc
}

# Names bound locally inside the body (function args, <- and = assignments).
.local_names <- function(e, acc = character(0)) {
  if (is.call(e)) {
    if (as.character(e[[1]])[1] %in% c("<-", "=", "<<-") && is.name(e[[2]]))
      acc <- c(acc, as.character(e[[2]]))
    if (identical(as.character(e[[1]])[1], "function") && !is.null(names(e[[2]])))
      acc <- c(acc, names(e[[2]]))
    for (a in as.list(e)) if (!missing(a)) acc <- .local_names(a, acc)
  }
  acc
}

test_that("worker bodies never reference mebr objects unqualified", {
  ns       <- asNamespace("mebr")
  exported <- getNamespaceExports("mebr")
  bodies   <- .worker_bodies(mebr:::app_server)

  # If this fails the detection is broken, not the code under test.
  expect_gt(length(bodies), 0)

  offenders <- character(0)
  for (b in bodies) {
    fn     <- eval(b)
    called <- unique(.called_names(body(fn)))
    locals <- unique(c(.local_names(body(fn)), names(formals(fn))))
    for (nm in setdiff(called, locals)) {
      # A qualified call appears as `::`/`:::`, never as the bare name, so it
      # cannot reach here. Only unqualified references to package objects can.
      if (exists(nm, envir = ns, inherits = FALSE) && !(nm %in% exported))
        offenders <- c(offenders, nm)
    }
  }

  expect_identical(
    sort(unique(offenders)), character(0),
    info = paste0(
      "These mebr objects are called unqualified inside a callr worker body: ",
      paste(sort(unique(offenders)), collapse = ", "),
      ". They resolve under pkgload::load_all() in development but NOT under ",
      "library(mebr) in a deployed build. Reach them with ",
      "utils::getFromNamespace(<name>, 'mebr') instead, or export them."))
})
