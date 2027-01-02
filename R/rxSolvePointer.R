# A solve that builds no output columns
#
# `rxSolve(..., returnType = "pointer")` stops before the output data frame is
# built and returns a handle with the size of the solve.  C code can read the live
# solve (the rxDfWalk entry points) until the next solve; asking the handle for
# its values solves again with the same arguments and random state.

# The handle rxSolve.default() returns; the generic adds what a replay needs
.rxSolvePointerNew <- function(meta, seed) {
  meta <- unclass(meta)
  .env <- new.env(parent = emptyenv())
  .env$seed <- seed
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
