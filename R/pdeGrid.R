## rxPde(): grid geometry and cell sizes.

## Format a number for generated code.
.rxPdeNum <- function(x) {
  format(x, digits = 15, scientific = FALSE, trim = TRUE)
}

.rxPdeDeparse <- function(e) {
  paste(deparse(e, width.cutoff = 500L), collapse = " ")
}

## A numeric constant when `e` has no variables, otherwise the expression.
.rxPdeConst <- function(e) {
  if (is.numeric(e)) {
    return(as.numeric(e))
  }
  if (is.call(e) && length(all.vars(e)) == 0L) {
    .v <- try(eval(e, baseenv()), silent = TRUE)
    if (is.numeric(.v) && length(.v) == 1L) {
      return(as.numeric(.v))
    }
  }
  e
}

.rxPdeGridDef <- function(e) {
  .f <- function(name, from, to, n) NULL
  .mc <- try(match.call(.f, e), silent = TRUE)
  if (inherits(.mc, "try-error")) {
    stop("'grid()' takes (name, from, to, n): ", .rxPdeDeparse(e), call. = FALSE)
  }
  .mc <- as.list(.mc)[-1]
  if (!all(c("name", "from", "to", "n") %in% names(.mc))) {
    stop("'grid()' needs name, from, to and n: ", .rxPdeDeparse(e), call. = FALSE)
  }
  if (!is.name(.mc$name)) {
    stop("the grid name must be a variable name: ", .rxPdeDeparse(e), call. = FALSE)
  }
  .name <- as.character(.mc$name)
  if (.name %in% c("t", "time")) {
    stop("a grid cannot be named '", .name, "'", call. = FALSE)
  }
  .n <- .rxPdeConst(.mc$n)
  if (!is.numeric(.n) || length(.n) != 1L || is.na(.n) || .n < 1 || .n != round(.n)) {
    stop("'n' in grid(", .name, ") must be a positive integer constant or a fixed ini() value", call. = FALSE)
  }
  .from <- .rxPdeConst(.mc$from)
  .to <- .rxPdeConst(.mc$to)
  .num <- is.numeric(.from) && is.numeric(.to)
  if (.num && .to <= .from) {
    stop("grid(", .name, ") needs 'to' > 'from'", call. = FALSE)
  }
  .h <- if (.num) {
    .rxPdeNum((.to - .from) / .n)
  } else {
    paste0("(((", .rxPdeDeparse(.mc$to), ") - (", .rxPdeDeparse(.mc$from), "))/", .n, ")")
  }
  .h2 <- if (.num) {
    .rxPdeNum(((.to - .from) / .n)^2)
  } else {
    paste0("(", .h, ")^2")
  }
  list(name = .name, n = as.integer(.n), from = .from, to = .to, num = .num, h = .h, h2 = .h2)
}

## Which boundary ("left"/"right") a value denotes, for grid g.
.rxPdeSide <- function(g, b, what) {
  .b <- .rxPdeConst(b)
  .same <- function(bound) {
    if (is.numeric(.b) && is.numeric(bound)) isTRUE(all.equal(.b, bound)) else identical(.b, bound)
  }
  if (.same(g$from)) {
    return("left")
  }
  if (.same(g$to)) {
    return("right")
  }
  stop(what, ": the boundary must be ", g$name, " = from or ", g$name, " = to of its grid", call. = FALSE)
}

