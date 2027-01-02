# A solve that builds no output columns
#
# `rxSolve(..., returnType = "pointer")` stops before the output data frame is
# built and returns a handle with the size of the solve.  C code can read the live
# solve (the rxDfWalk entry points) until the next solve; asking the handle for
# its values solves again with the same arguments and random state.

# The handle rxSolve.default() returns; the generic adds what a replay needs
.rxSolvePointerNew <- function(meta) {
  meta <- unclass(meta)
  .env <- new.env(parent = emptyenv())
  .env$replay <- NULL
  .env$data <- NULL
  structure(
    list(
      nrow = as.double(meta$nrow),
      ncol = if (isTRUE(meta$exactNcol)) as.integer(meta$ncol) else NA_integer_,
      env = .env
    ),
    class = "rxSolvePointer"
  )
}

# The pipeline state rxSolve() reads and clears
.rxSolvePointerPipe <- function() {
  .n <- ls(.etInfo, pattern = "^pipeline", sorted = FALSE)
  mget(.n, envir = .etInfo)
}

# The random and pipeline state before a solve, taken on every rxSolve() since
# the return type can come from the model
.rxSolvePointerStart <- function(returnType) {
  if (
    is.null(.rxGetRandomSeed()) &&
      (identical(returnType, "pointer") || isTRUE(all.equal(returnType, 6)))
  ) {
    # start the session's generator, so that there is a state to replay from
    stats::runif(1L)
  }
  list(seed = .rxGetSeed(), pipe = .rxSolvePointerPipe())
}

# A copy of an argument that the caller can change by reference
.rxSolvePointerCopy <- function(x) {
  if (is.rxEt(x)) {
    # the copy's own data frame shell is empty, so keep the one of `x`
    attr(x, ".rxEtEnv") <- .rxEtEnv(.etMethodCopy(.rxEtEnv(x)))
    x
  } else if (inherits(x, "data.table")) {
    data.table::copy(x)
  } else {
    x
  }
}

# Called as each rxSolve() generic exits, so the outermost call is what is kept:
# replaying it repeats the setup of the ui and function methods.  `frame` is the
# generic's frame, whose promises are already evaluated.
.rxSolvePointerBind <- function(x, start, frame) {
  if (!inherits(x, "rxSolvePointer")) {
    return(invisible())
  }
  .n <- setdiff(names(formals(rxSolve)), c("...", "envir", "returnType"))
  .n <- .n[!vapply(.n, function(n) eval(call("missing", as.name(n)), frame), logical(1))]
  .args <- c(
    mget(.n, envir = frame),
    eval(quote(list(...)), frame),
    list(returnType = "data.frame", envir = get("envir", envir = frame))
  )
  start$args <- lapply(.args, .rxSolvePointerCopy)
  start$pipe <- lapply(start$pipe, .rxSolvePointerCopy)
  .env <- unclass(x)$env
  .env$replay <- start
  invisible()
}

# The solved data frame, solved once and kept for later asks
.rxSolvePointerData <- function(x) {
  .env <- unclass(x)$env
  if (is.null(.env$data)) {
    .replay <- .env$replay
    if (is.null(.replay)) {
      stop("this solve cannot be repeated for its values; solve with 'rxSolve()'", call. = FALSE)
    }
    .pipe <- .rxSolvePointerPipe()
    on.exit(list2env(.pipe, envir = .etInfo), add = TRUE)
    .env$data <- rxWithPreserveSeed({
      .rxSetSeed(.replay$seed)
      list2env(.replay$pipe, envir = .etInfo)
      do.call(rxSolve, .replay$args, quote = TRUE)
    })
    .env$replay <- NULL
  }
  .env$data
}

#' @export
#' @noRd
print.rxSolvePointer <- function(x, ...) {
  .dim <- dim(x)
  cat(sprintf(
    "rxode2 solve without output columns: %s rows x %s columns\n",
    format(.dim[1], big.mark = ",", scientific = FALSE),
    if (is.na(.dim[2])) "?" else format(.dim[2])
  ))
  if (is.null(unclass(x)$env$data)) {
    cat("as.data.frame() solves for the values\n")
  } else {
    cat("values already solved for; shown by as.data.frame()\n")
  }
  invisible(x)
}

#' @export
#' @noRd
dim.rxSolvePointer <- function(x) {
  .l <- unclass(x)
  if (is.null(.l$env$data)) {
    c(as.integer(.l$nrow), .l$ncol)
  } else {
    dim(.l$env$data)
  }
}

#' @export
#' @noRd
as.data.frame.rxSolvePointer <- function(x, row.names = NULL, optional = FALSE, ...) {
  as.data.frame(.rxSolvePointerData(x), row.names = row.names, optional = optional, ...)
}

#' @export
#' @noRd
as.matrix.rxSolvePointer <- function(x, ...) {
  as.matrix(.rxSolvePointerData(x), ...)
}

#' @export
#' @noRd
names.rxSolvePointer <- function(x) {
  names(.rxSolvePointerData(x))
}

#' @export
#' @noRd
head.rxSolvePointer <- function(x, n = 6L, ...) {
  utils::head(.rxSolvePointerData(x), n = n, ...)
}

#' @export
#' @noRd
tail.rxSolvePointer <- function(x, n = 6L, ...) {
  utils::tail(.rxSolvePointerData(x), n = n, ...)
}

#' @export
#' @noRd
`[.rxSolvePointer` <- function(x, ...) {
  .rxSolvePointerData(x)[...]
}

#' @export
#' @noRd
`[[.rxSolvePointer` <- function(x, ...) {
  .rxSolvePointerData(x)[[...]]
}

#' @export
#' @noRd
`$.rxSolvePointer` <- function(x, name) {
  .rxSolvePointerData(x)[[name]]
}
