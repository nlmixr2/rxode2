## Joining background builds (scheduled in R/compileAsync.R)
##
## A pending build is finished here: waited for, its library put in place, loaded
## and checked against the model variables rxCompile() returned -- or dropped
## (rxDelete(), rxClean()) without loading.

#' Join every pending build (but `keep`), in launch order
#'
#' All are joined even when one fails; the first failure is then raised.
#' @param keep library paths left pending
#' @param tok scope token, or NULL: keeps the first failure across an interrupted
#'   join, so a later join raises it
#' @noRd
.rxCompileJoinAll <- function(keep = character(0), tok = NULL) {
  .err <- if (is.environment(tok)) tok$err else NULL
  while (length(.d <- setdiff(names(.rxCompileAsyncEnv$pend), keep))) {
    .e <- tryCatch(
      {
        .rxCompileJoin(.d[1])
        NULL
      },
      error = function(e) e
    )
    if (is.null(.err)) {
      .err <- .e
      if (is.environment(tok)) tok$err <- .e
    }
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
  # a queued build takes the next free slot, ahead of the other queued ones
  if (is.null(.p$pid)) {
    .j <- max(1L, .rxCompileAsyncJobs())
    while (.rxCompileAsyncRunning() >= .j) {
      Sys.sleep(0.02)
    }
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
  # a failed direct `make` is built again with `R CMD SHLIB` (`.rxShlibDirect()`)
  if (!is.null(.p$run$fallback) && !(identical(as.integer(.status), 0L) && file.exists(.p$tmp))) {
    unlink(c(.p$tmp, sub("\\.c$", ".o", .p$c)))
    .p$run[c("cmd", "args")] <- .p$run$fallback
    .p$run$fallback <- NULL
    .p$pid <- NULL
    .p$status <- NULL
    .rxCompileAsyncEnv$pend[[dll]] <- .p
    return(.rxCompileJoin(dll))
  }
  .rxCompileEnv$route <- if (is.null(.p$run$fallback)) "SHLIB" else "make"
  # off the list, and the C-side join hook off while this one loads: loading the
  # library assigns its pointers (rxAssignPtr), which would join all the others
  .rxCompileAsyncEnv$pend[[dll]] <- NULL
  .Call(`_rxode2_rxCompilePendingSet`, 0L)
  on.exit(
    {
      .rxCompileAsyncSync()
      .rxCompileAsyncRemoveFiles(.p)
    },
    add = TRUE
  )
  .rxCompileAsyncPump()
  # the captured output is only diagnostic: a file Windows still holds locked
  # (#2706) reads as empty rather than failing the join
  .rd <- function(f) {
    if (!file.exists(f)) {
      return("")
    }
    tryCatch(paste(readLines(f, warn = FALSE), collapse = "\n"), error = function(e) "", warning = function(w) "")
  }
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
