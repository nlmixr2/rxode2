## rxPde(): recognizing the shapes of grid statements.

## Statement kind: list(kind, op, lhs, rhs) or NULL for a non-assignment.
.rxPdeStatement <- function(e) {
  if (!is.call(e) || !(as.character(e[[1]]) %in% c("=", "<-", "~")) || length(e) != 3L) {
    return(NULL)
  }
  list(op = as.character(e[[1]]), lhs = e[[2]], rhs = e[[3]])
}

## Gridded variable written as C[x] or C[x, y]: list(var, grid) with the grid
## names in order, or NULL.
.rxPdeIndexed <- function(e, grids) {
  if (!is.call(e) || !identical(e[[1]], as.name("[")) || length(e) < 3L || !is.name(e[[2]])) {
    return(NULL)
  }
  .a <- as.list(e)[-(1:2)]
  if (!is.null(names(.a)) && any(names(.a) != "")) {
    return(NULL)
  }
  if (!all(vapply(.a, is.name, logical(1)))) {
    return(NULL)
  }
  .g <- vapply(.a, as.character, character(1))
  if (!all(.g %in% names(grids))) {
    return(NULL)
  }
  if (anyDuplicated(.g)) {
    stop("a gridded variable cannot repeat a grid: ", .rxPdeDeparse(e), call. = FALSE)
  }
  if (length(.g) > 2L) {
    stop("a gridded variable has at most two grids: ", .rxPdeDeparse(e), call. = FALSE)
  }
  list(var = as.character(e[[2]]), grid = .g)
}

## Gridded state of d/dt(C[x]), or NULL.
.rxPdeDdtLhs <- function(lhs, grids) {
  if (
    is.call(lhs) &&
      identical(lhs[[1]], as.name("/")) &&
      length(lhs) == 3L &&
      identical(lhs[[2]], as.name("d")) &&
      is.call(lhs[[3]]) &&
      identical(lhs[[3]][[1]], as.name("dt")) &&
      length(lhs[[3]]) == 2L
  ) {
    return(.rxPdeIndexed(lhs[[3]][[2]], grids))
  }
  NULL
}

## Gridded state of C[x](0) or C(0), or NULL.
.rxPdeIniLhs <- function(lhs, grids, vars) {
  if (is.call(lhs) && length(lhs) == 2L && is.numeric(lhs[[2]]) && isTRUE(lhs[[2]] == 0)) {
    .f <- lhs[[1]]
    .ix <- .rxPdeIndexed(.f, grids)
    if (!is.null(.ix)) {
      return(.ix)
    }
    if (is.name(.f) && as.character(.f) %in% names(vars)) {
      return(list(var = as.character(.f), grid = vars[[as.character(.f)]]))
    }
  }
  NULL
}

## flux(C, x = b) / value(C, x = b) boundary condition, or NULL.
.rxPdeBcLhs <- function(lhs) {
  if (
    is.call(lhs) &&
      is.name(lhs[[1]]) &&
      as.character(lhs[[1]]) %in% c("flux", "value") &&
      length(lhs) == 3L &&
      is.name(lhs[[2]])
  ) {
    .nm <- names(lhs)
    if (is.null(.nm) || .nm[3] == "") {
      stop(
        "'",
        as.character(lhs[[1]]),
        "()' needs a named boundary, e.g. ",
        as.character(lhs[[1]]),
        "(",
        as.character(lhs[[2]]),
        ", x = 0)",
        call. = FALSE
      )
    }
    return(list(
      type = as.character(lhs[[1]]),
      var = as.character(lhs[[2]]),
      grid = .nm[3],
      at = lhs[[3]]
    ))
  }
  NULL
}

