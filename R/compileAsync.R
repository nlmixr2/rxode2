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

#' How many background compiles may run at once
#'
#' Background compiles are off unless `options(rxode2.compile.async = TRUE)`.  Then
#' `options(rxode2.compile.jobs = n)` sets the number; default `min(4, getRxThreads())`,
#' and 0 turns them off.
#' @return integer
#' @noRd
.rxCompileAsyncJobs <- function() {
  if (!isTRUE(getOption("rxode2.compile.async", FALSE))) {
    return(0L)
  }
  .j <- getOption("rxode2.compile.jobs", NULL)
  if (is.null(.j)) {
    .j <- min(4L, getRxThreads())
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
#' @return a token for `.rxCompileAsyncEnd()`
#' @noRd
.rxCompileAsyncBegin <- function() {
  .tok <- new.env(parent = emptyenv())
  .tok$open <- .rxCompileAsyncJobs() > 0L
  if (.tok$open) {
    .rxCompileAsyncEnv$on <- .rxCompileAsyncEnv$on + 1L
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
  if (!(is.environment(tok) && isTRUE(tok$open))) {
    # already ended (an on.exit() after an explicit end): leave `keep` pending
    return(invisible())
  }
  tok$open <- FALSE
  .rxCompileAsyncEnv$on <- max(0L, .rxCompileAsyncEnv$on - 1L)
  .rxCompileJoinAll(keep)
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

#' Note finished builds and start queued ones while fewer than the allowed number run
#'
#' Called whenever a model is generated or a build is joined; never waits.
#' @noRd
.rxCompileAsyncPump <- function() {
  .pend <- .rxCompileAsyncEnv$pend
  if (!length(.pend)) {
    return(invisible())
  }
  .run <- 0L
  for (.d in names(.pend)) {
    .p <- .pend[[.d]]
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
  .j <- max(1L, .rxCompileAsyncJobs())
  for (.d in names(.pend)) {
    if (.run >= .j) {
      break
    }
    if (is.null(.pend[[.d]]$pid)) {
      .rxCompileAsyncStart(.d)
      .run <- .run + 1L
    }
  }
  invisible()
}

#' Join every pending build (but `keep`), in launch order
#'
#' All are joined even when one fails; the first failure is then raised.
#' @param keep library paths left pending
#' @noRd
.rxCompileJoinAll <- function(keep = character(0)) {
  .err <- NULL
  while (length(.d <- setdiff(names(.rxCompileAsyncEnv$pend), keep))) {
    .e <- tryCatch(
      {
        .rxCompileJoin(.d[1])
        NULL
      },
      error = function(e) e
    )
    if (is.null(.err)) .err <- .e
  }
  if (!is.null(.err)) {
    stop(.err)
  }
  invisible()
}

#' Join one model's pending background build now
#'
#' For a caller whose next step depends on whether the model built (a fallback in its
#' own `tryCatch()`, as around a synchronous `rxode2()`): a failed build raises its
#' error here, with the messages a synchronous build gives.  A model that is not
#' pending is left alone.
#' @param obj compiled model (`rxode2()` result)
#' @return invisibly TRUE when a pending build was joined, else FALSE
#' @noRd
.rxCompileAsyncJoinModel <- function(obj) {
  if (!length(.rxCompileAsyncEnv$pend)) {
    return(invisible(FALSE))
  }
  .d <- as.vector(unclass(rxDll(obj)))[1]
  if (is.null(.rxCompileAsyncEnv$pend[[.d]])) {
    return(invisible(FALSE))
  }
  .rxCompileJoin(.d)
  invisible(TRUE)
}

#' Drop pending builds without loading them (`rxDelete()`, `rxClean()`)
#'
#' Waits for each running build, then removes its files and lock, so a deleted model
#' is not resurrected by a later join and a cleaned directory is not written to.
#' @param dll library paths to drop; `NULL` drops all
#' @noRd
.rxCompileAsyncDiscard <- function(dll = NULL) {
  .d <- names(.rxCompileAsyncEnv$pend)
  if (!is.null(dll)) {
    .d <- intersect(.d, dll)
  }
  for (.k in .d) {
    .p <- .rxCompileAsyncEnv$pend[[.k]]
    if (!is.null(.p$pid) && !is.na(.p$pid) && is.null(.p$status)) {
      try(sys::exec_status(.p$pid, wait = TRUE), silent = TRUE)
    }
    .rxCompileAsyncEnv$pend[[.k]] <- NULL
    unlink(.p$lock, recursive = TRUE)
    if (!is.null(.p$mk)) {
      unlink(.p$mk)
    }
    unlink(c(.p$tmp, paste0(.p$tmp, c(".out", ".err"))))
  }
  .rxCompileAsyncSync()
  .rxCompileAsyncPump()
  invisible()
}

#' Join the pending build of a prefix for C code: the error message, or ""
#'
#' The C binders without `BEGIN_RCPP` call this so an R error never crosses them.
#' @param prefix model prefix
#' @noRd
.rxCompileJoinPrefixMsg <- function(prefix) {
  tryCatch(
    {
      .rxCompileJoinPrefix(prefix)
      ""
    },
    error = function(e) {
      .m <- conditionMessage(e)
      if (length(.m) != 1L || !nzchar(.m)) "error building model" else .m
    }
  )
}

#' Join the pending build of the model with this prefix (the C binding hooks)
#' @param prefix model prefix (`trans["prefix"]`)
#' @noRd
.rxCompileJoinPrefix <- function(prefix) {
  for (.d in names(.rxCompileAsyncEnv$pend)) {
    if (identical(unname(as.character(.rxCompileAsyncEnv$pend[[.d]]$prefix)), unname(as.character(prefix)))) {
      .rxCompileJoin(.d)
    }
  }
  invisible()
}

#' Do a joined library's model variables belong to the model `rxCompile()` returned?
#'
#' `model_vars()` hands back rxode2's in-process copy of the variables when it still
#' holds one for this prefix: a library rebuilt at the same path (after `rxClean()`
#' wiped the cache while the model was registered) from the model's normalized text, as
#' nlmixr2est inflates its cached bundles.  That copy is the model the library was named
#' for, and a synchronous build returns it too, but it carries the first text's md5s (a
#' re-parse of the normalized text hashes differently).  Every other entry -- the model,
#' its variables and its C entry names, which carry the library's prefix -- must be
#' identical.
#' @param a,b model variables
#' @noRd
.rxCompileSameModelVars <- function(a, b) {
  if (identical(a, b)) {
    return(TRUE)
  }
  .strip <- function(x) {
    if (is.list(x) && is.character(x$md5)) {
      x$md5[] <- ""
    }
    x
  }
  identical(.strip(a), .strip(b))
}

#' Join one background build: wait, put the library in place, load it and check that
#' it holds the model variables `rxCompile()` returned
#' @param dll library path (the key of the pending build)
#' @noRd
.rxCompileJoin <- function(dll) {
  .p <- .rxCompileAsyncEnv$pend[[dll]]
  if (is.null(.p)) {
    return(invisible())
  }
  # a queued build starts now
  if (is.null(.p$pid)) {
    .rxCompileAsyncStart(dll)
    .p <- .rxCompileAsyncEnv$pend[[dll]]
  }
  # wait, starting queued builds as slots free; an interrupt leaves the build
  # pending (its process, lock and files untouched) to be joined again
  # (re-read each time: a pump may reap this build and record its status)
  while (is.null(.status <- .p$status)) {
    .st <- sys::exec_status(.p$pid, wait = FALSE)
    if (is.na(.st)) {
      .rxCompileAsyncPump()
      Sys.sleep(0.02)
      .p <- .rxCompileAsyncEnv$pend[[dll]]
    } else {
      .p$status <- .st
    }
  }
  # off the list, and the C-side join hook off while this one loads: loading the
  # library assigns its pointers (rxAssignPtr), which would join all the others
  .rxCompileAsyncEnv$pend[[dll]] <- NULL
  .Call(`_rxode2_rxCompilePendingSet`, 0L)
  on.exit(
    {
      .rxCompileAsyncSync()
      unlink(.p$lock, recursive = TRUE)
      if (!is.null(.p$mk)) {
        unlink(.p$mk)
      }
      unlink(c(.p$tmp, paste0(.p$tmp, c(".out", ".err"))))
    },
    add = TRUE
  )
  .rxCompileAsyncPump()
  .rd <- function(f) if (file.exists(f)) paste(readLines(f, warn = FALSE), collapse = "\n") else ""
  .stdout <- .rd(paste0(.p$tmp, ".out"))
  .stderr <- .rd(paste0(.p$tmp, ".err"))
  .rxCompileEnv$lst <- list()
  if (nzchar(.stderr)) {
    .rxCompileEnv$lst[["stderr"]] <- .stderr
  }
  .rxCompileEnv$success <- TRUE
  .bad <- function(msg, kind = "compile", detail = NULL) {
    .rxCompileEnv$lst[["stdout"]] <- .stdout
    .rxCompileEnv$lst[["msg"]] <- gettext(msg)
    if (kind == "compile" && file.exists(.p$c)) {
      .rxCompileEnv$lst[["c"]] <- paste(readLines(.p$c), collapse = "\n")
    }
    if (length(detail) > 0L) {
      .rxCompileEnv$lst[["stderr"]] <- paste(c(.rxCompileEnv$lst[["stderr"]], detail), collapse = "\n")
    }
    .rxCompileEnv$success <- FALSE
    .rxBadBuildMsg(msg, .rxCompileEnv$lst[["stderr"]], kind)
    stop(msg, call. = FALSE)
  }
  if (identical(as.integer(.status), 0L) && file.exists(.p$tmp)) {
    file.rename(.p$tmp, .p$dll)
  }
  if (!(identical(as.integer(.status), 0L) && file.exists(.p$dll))) {
    .bad("error building model")
  }
  .tmp <- try(dynLoad(.p$dll), silent = TRUE)
  if (inherits(.tmp, "try-error")) {
    # as a synchronous build: unload the rxode2 libraries and try once more
    rxUnloadAll()
    .tmp <- try(dynLoad(.p$dll), silent = TRUE)
    if (inherits(.tmp, "try-error")) {
      .bad("Error loading model (though dll exists)", kind = "load", detail = conditionMessage(attr(.tmp, "condition")))
    }
    warning("unloaded all rxode2 dlls before loading the current DLL", call. = FALSE)
  }
  .mvn <- sprintf("%smodel_vars", .p$prefix)
  if (!is.loaded(.mvn)) {
    .bad("Error, model doesn't have correct model variables.", kind = "modelVars")
  }
  .mv <- eval(parse(text = sprintf(".Call(\"%s\")", .mvn)), envir = .GlobalEnv)
  if (!.rxCompileSameModelVars(.mv, .p$mv)) {
    stop(
      "internal error: the background-built library '",
      basename(.p$dll),
      "' holds other model variables than its model",
      call. = FALSE
    )
  }
  invisible()
}
