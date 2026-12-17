## Background model compiles
##
## Between `.rxCompileAsyncBegin()` and `.rxCompileAsyncEnd()` a model that needs a
## C compile (`rxCompile()`) is generated as usual, but `R CMD SHLIB` runs in the
## background and `rxode2()` returns at once with the model variables the library
## will hold (codegen serializes them into it).  The caller keeps working -- the next
## model's symbolic work, data preparation -- while gcc runs.  A pending library is
## joined (waited for, renamed into place, loaded, checked) at its first load
## (`rxDynLoad()`, `rxAssignPtr()`, any solve), when the same library is compiled
## again, and at `.rxCompileAsyncEnd()`.  At most `.rxCompileAsyncJobs()` builds run at
## once; later ones queue and start (`.rxCompileAsyncPump()`) as slots come free, so R
## never waits for a build it does not need yet.  The libraries are the same files a
## synchronous build writes, so results are the same.
.rxCompileAsyncEnv <- new.env(parent = emptyenv())
.rxCompileAsyncEnv$on <- 0L
.rxCompileAsyncEnv$pend <- list()
.rxCompileAsyncEnv$cores <- integer(0)

#' How many background compiles may run at once
#'
#' Background compiles are on unless `options(rxode2.compile.async = FALSE)`.
#' `options(rxode2.compile.jobs = n)` sets the number (0 turns them off); otherwise
#' it is `min(3, cores)` for the `cores` the innermost open scope was begun with
#' (`.rxCompileAsyncBegin()`), or `min(3, getRxThreads())` outside a scope.
#' @param cores cores the caller's control allows; NULL takes the open scope's
#' @return integer
#' @noRd
.rxCompileAsyncJobs <- function(cores = NULL) {
  if (!isTRUE(getOption("rxode2.compile.async", TRUE))) {
    return(0L)
  }
  .j <- getOption("rxode2.compile.jobs", NULL)
  if (is.null(.j)) {
    if (is.null(cores)) {
      .n <- length(.rxCompileAsyncEnv$cores)
      cores <- if (.n) .rxCompileAsyncEnv$cores[.n] else getRxThreads()
    }
    .j <- min(3L, cores)
  }
  .j <- suppressWarnings(as.integer(.j)[1])
  if (is.na(.j) || .j < 0L) 0L else .j
}

#' Is a background compile allowed now?
#' @noRd
.rxCompileAsyncOn <- function() {
  .rxCompileAsyncEnv$on > 0L && .rxCompileAsyncJobs() > 0L
}

#' Start a scope in which model compiles run in the background
#'
#' @param cores cores the caller's control allows (for nlmixr2est, the fit's
#'   `rxControl(cores=)`); at most `min(3, cores)` builds run at once.  NULL or
#'   below 1 takes `getRxThreads()`.
#' @return a token for `.rxCompileAsyncEnd()`
#' @noRd
.rxCompileAsyncBegin <- function(cores = NULL) {
  .c <- suppressWarnings(as.integer(cores)[1])
  if (is.na(.c) || .c < 1L) {
    .c <- getRxThreads()
  }
  .tok <- new.env(parent = emptyenv())
  .tok$open <- .rxCompileAsyncJobs(.c) > 0L
  if (.tok$open) {
    .rxCompileAsyncEnv$on <- .rxCompileAsyncEnv$on + 1L
    .rxCompileAsyncEnv$cores <- c(.rxCompileAsyncEnv$cores, .c)
  }
  .tok
}

#' End a background-compile scope: join every pending build (idempotent per token)
#' @param tok token from `.rxCompileAsyncBegin()`
#' @param keep library paths (`rxDll()`) left pending: joined at their first load or
#'   bind, or by `.rxCompileJoin()`
#' @return invisible NULL; an error of a failed build
#' @noRd
.rxCompileAsyncEnd <- function(tok, keep = character(0)) {
  if (!is.environment(tok)) {
    return(invisible())
  }
  if (isTRUE(tok$open)) {
    # the scope closes at once, so a caller that drops the token after an
    # interrupt does not leave later compiles in the background
    tok$open <- FALSE
    tok$join <- TRUE
    .rxCompileAsyncEnv$on <- max(0L, .rxCompileAsyncEnv$on - 1L)
    .rxCompileAsyncEnv$cores <- utils::head(.rxCompileAsyncEnv$cores, -1L)
  }
  if (!isTRUE(tok$join)) {
    # already joined (an on.exit() after an explicit end): leave `keep` pending
    return(invisible())
  }
  # An interrupt in the join leaves `tok$join` set (and any build error on the
  # token), so calling this again joins what is still pending.
  on.exit({
    if (!length(setdiff(names(.rxCompileAsyncEnv$pend), keep))) {
      tok$join <- FALSE
    }
  })
  .rxCompileJoinAll(keep, tok)
}

.rxCompileAsyncSync <- function() {
  .Call(`_rxode2_rxCompilePendingSet`, length(.rxCompileAsyncEnv$pend))
}

#' Record a background build and start it when a build slot is free
#'
#' `p$run` holds what starts it: the `R CMD SHLIB` command and arguments, the model
#' directory and the build environment (`R_MAKEVARS_USER`, `BINPREF`) as they were
#' when `rxCompile()` generated the model, so a queued build starts later exactly as
#' an immediate one would.
#' @noRd
.rxCompileAsyncAdd <- function(p) {
  p$pid <- NULL
  p$status <- NULL
  .rxCompileAsyncEnv$pend[[p$dll]] <- p
  .rxCompileAsyncSync()
  .rxCompileAsyncPump()
  invisible()
}

#' Start one queued build
#' @noRd
.rxCompileAsyncStart <- function(dll) {
  .p <- .rxCompileAsyncEnv$pend[[dll]]
  .r <- .p$run
  .ev <- c("R_MAKEVARS_USER", "BINPREF")
  .old <- Sys.getenv(.ev, unset = NA_character_)
  on.exit(
    {
      for (.v in .ev) {
        if (is.na(.old[[.v]])) Sys.unsetenv(.v) else do.call(Sys.setenv, stats::setNames(list(.old[[.v]]), .v))
      }
    },
    add = TRUE
  )
  for (.v in .ev) {
    if (is.na(.r$env[[.v]])) Sys.unsetenv(.v) else do.call(Sys.setenv, stats::setNames(list(.r$env[[.v]]), .v))
  }
  .pid <- tryCatch(
    .rxWithCleanCompileEnv(.rxWithWd(.r$dir, {
      sys::exec_background(
        cmd = .r$cmd,
        args = .r$args,
        std_out = paste0(.p$tmp, ".out"),
        std_err = paste0(.p$tmp, ".err")
      )
    })),
    error = function(e) {
      # not started: finished with a failure, reported (as a failed build) when joined
      writeLines(conditionMessage(e), paste0(.p$tmp, ".err"))
      NULL
    }
  )
  if (is.null(.pid)) {
    .p$pid <- NA_integer_
    .p$status <- 127L
  } else {
    .p$pid <- .pid
  }
  .rxCompileAsyncEnv$pend[[dll]] <- .p
  invisible()
}

#' Note finished builds; the number still running
#' @noRd
.rxCompileAsyncRunning <- function() {
  .run <- 0L
  for (.d in names(.rxCompileAsyncEnv$pend)) {
    .p <- .rxCompileAsyncEnv$pend[[.d]]
    if (!is.null(.p$pid) && is.null(.p$status)) {
      .st <- sys::exec_status(.p$pid, wait = FALSE)
      if (is.na(.st)) {
        .run <- .run + 1L
      } else {
        .p$status <- .st
        .rxCompileAsyncEnv$pend[[.d]] <- .p
      }
    }
  }
  .run
}

#' Note finished builds and start queued ones while fewer than the allowed number run
#'
#' Called whenever a model is generated or a build is joined; never waits.
#' @noRd
.rxCompileAsyncPump <- function() {
  if (!length(.rxCompileAsyncEnv$pend)) {
    return(invisible())
  }
  .run <- .rxCompileAsyncRunning()
  .j <- max(1L, .rxCompileAsyncJobs())
  for (.d in names(.rxCompileAsyncEnv$pend)) {
    if (.run >= .j) {
      break
    }
    if (is.null(.rxCompileAsyncEnv$pend[[.d]]$pid)) {
      .rxCompileAsyncStart(.d)
      .run <- .run + 1L
    }
  }
  invisible()
}
