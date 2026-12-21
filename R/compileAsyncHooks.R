## Hooks into background builds (R/compileAsync.R) for the rest of rxode2: the C
## binders join a model's pending build by prefix, rxDelete()/rxClean() drop builds.

#' Remove a pending build's lock, makefile and captured output
#' @param p the pending-build record
#' @noRd
.rxCompileAsyncRemoveFiles <- function(p) {
  unlink(p$lock, recursive = TRUE)
  if (!is.null(p$mk)) {
    unlink(p$mk)
  }
  unlink(c(p$tmp, paste0(p$tmp, c(".out", ".err"))))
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
    .rxCompileAsyncRemoveFiles(.p)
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
