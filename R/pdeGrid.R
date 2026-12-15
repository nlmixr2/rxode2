## rxPde(): grid geometry, finite-volume difference operators and point values.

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

## Text of the center of cell i.
.rxPdeCenter <- function(g, i) {
  if (g$num) {
    return(.rxPdeNum(g$from + (i - 0.5) * (g$to - g$from) / g$n))
  }
  paste0("(", .rxPdeDeparse(g$from), " + ", .rxPdeNum(i - 0.5), "*", g$h, ")")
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

.rxPdeSym <- function(var, i) paste0(var, "_", i)

## Difference stencils for gridded variable `v` on grid g at cell i.
.rxPdeD2 <- function(v, g, i, bc) {
  .n <- g$n
  .c <- .rxPdeSym(v, i)
  if (i > 1L && i < .n) {
    return(paste0(
      "(",
      .rxPdeSym(v, i - 1L),
      " - 2*",
      .c,
      " + ",
      .rxPdeSym(v, i + 1L),
      ")/",
      g$h2
    ))
  }
  ## h * (face gradient) on the right and left faces
  .r <- if (i < .n) {
    paste0(.rxPdeSym(v, i + 1L), " - ", .c)
  } else if (!is.null(bc$right) && bc$right$type == "value") {
    paste0("2*((", bc$right$expr, ") - ", .c, ")")
  } else {
    NULL
  }
  .l <- if (i > 1L) {
    paste0(.c, " - ", .rxPdeSym(v, i - 1L))
  } else if (!is.null(bc$left) && bc$left$type == "value") {
    paste0("2*(", .c, " - (", bc$left$expr, "))")
  } else {
    NULL
  }
  if (is.null(.r) && is.null(.l)) {
    return("0")
  }
  .num <- if (is.null(.l)) {
    paste0("(", .r, ")")
  } else if (is.null(.r)) {
    paste0("(-(", .l, "))")
  } else {
    paste0("((", .r, ") - (", .l, "))")
  }
  paste0(.num, "/", g$h2)
}

.rxPdeD1 <- function(v, g, i, bc, method) {
  .n <- g$n
  .bcv <- function(side, edge) {
    .b <- bc[[side]]
    if (!is.null(.b) && .b$type == "value") paste0("(", .b$expr, ")") else edge
  }
  ## value on face j + 1/2 (j = 0..n)
  .face <- function(j) {
    if (j == 0L) {
      if (method == "forward") .rxPdeSym(v, 1L) else .bcv("left", .rxPdeSym(v, 1L))
    } else if (j == .n) {
      if (method == "backward") .rxPdeSym(v, .n) else .bcv("right", .rxPdeSym(v, .n))
    } else {
      switch(
        method,
        backward = .rxPdeSym(v, j),
        forward = .rxPdeSym(v, j + 1L),
        central = paste0("(", .rxPdeSym(v, j), " + ", .rxPdeSym(v, j + 1L), ")/2")
      )
    }
  }
  .r <- .face(i)
  .l <- .face(i - 1L)
  if (identical(.r, .l)) {
    return("0")
  }
  paste0("((", .r, ") - (", .l, "))/", g$h)
}

## Linear interpolation of gridded variable v at the constant point `at`.
.rxPdeInterp <- function(v, g, at, bc, what) {
  .at <- .rxPdeConst(at)
  if (!is.numeric(.at)) {
    stop(what, ": the point must be a numeric constant", call. = FALSE)
  }
  if (!g$num) {
    stop(what, ": point values need a grid with numeric 'from' and 'to'", call. = FALSE)
  }
  if (.at < g$from || .at > g$to) {
    stop(what, ": the point is outside the grid", call. = FALSE)
  }
  .h <- (g$to - g$from) / g$n
  .pos <- c(g$from, g$from + (seq_len(g$n) - 0.5) * .h, g$to)
  .edge <- function(side, sym) {
    .b <- bc[[side]]
    if (!is.null(.b) && .b$type == "value") paste0("(", .b$expr, ")") else sym
  }
  .val <- c(
    .edge("left", .rxPdeSym(v, 1L)),
    .rxPdeSym(v, seq_len(g$n)),
    .edge("right", .rxPdeSym(v, g$n))
  )
  .j <- findInterval(.at, .pos, rightmost.closed = TRUE)
  .w <- (.at - .pos[.j]) / (.pos[.j + 1L] - .pos[.j])
  if (isTRUE(all.equal(.w, 0))) {
    return(.val[.j])
  }
  if (isTRUE(all.equal(.w, 1))) {
    return(.val[.j + 1L])
  }
  paste0("(", .rxPdeNum(1 - .w), "*", .val[.j], " + ", .rxPdeNum(.w), "*", .val[.j + 1L], ")")
}
