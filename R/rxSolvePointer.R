# A solve that keeps its output in the solver's own memory
#
# `rxSolve(..., returnType = "pointer")` runs the solve and stops before the
# output data frame is built: no column is allocated and no row is filled, so a
# solve that is only asked how big it is, or is handed to C code that reads the
# solve directly (the rxDfWalk entry points of the function-pointer table), never
# pays for the R vectors.  What comes back is a handle that reports the row count
# the solve settled, and that solves again through the ordinary path when the
# values themselves are asked for.

# Builds the handle rxSolve() returns, from the metadata the solve reported
.rxSolvePointerNew <- function(meta, warnings, call, envir) {
  for (.w in warnings) {
    warning(.w, call. = FALSE)
  }
  .env <- new.env(parent = emptyenv())
  .env$call <- call
  .env$envir <- envir
  .env$data <- NULL
  structure(
    list(
      nrow = as.double(meta$nrow),
      ncol = if (isTRUE(meta$exactNcol)) as.integer(meta$ncol) else NA_integer_,
      gen = as.double(meta$gen),
      env = .env
    ),
    class = "rxSolvePointer"
  )
}

# The solved data frame, solved once and kept for later asks
.rxSolvePointerData <- function(x) {
  .env <- x$env
  if (is.null(.env$data)) {
    .env$data <- eval(.env$call, .env$envir)
  }
  .env$data
}

#' @export
#' @noRd
print.rxSolvePointer <- function(x, ...) {
  .ncol <- if (is.na(x$ncol)) "?" else format(x$ncol)
  cat(sprintf(
    "rxode2 solve kept in the solver's memory: %s rows x %s columns\n",
    format(x$nrow, big.mark = ",", scientific = FALSE),
    .ncol
  ))
  if (is.null(x$env$data)) {
    cat("no output columns were built; as.data.frame() solves for the values\n")
  } else {
    cat("values already solved for; shown by as.data.frame()\n")
  }
  invisible(x)
}

#' @export
#' @noRd
dim.rxSolvePointer <- function(x) {
  c(as.integer(x$nrow), x$ncol)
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
  .l <- unclass(x)
  if (name %in% names(.l)) {
    return(.l[[name]])
  }
  .rxSolvePointerData(x)[[name]]
}
