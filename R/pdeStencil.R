## Finite-volume stencils, boundary values and interpolation along one grid
## axis, for the method-of-lines expansion in R/pde.R.

## Text of the center of cell i (i = 0 and n + 1 are the boundaries).
.rxPdeCenter <- function(g, i) {
  if (i == 0L || i == g$n + 1L) {
    .b <- if (i == 0L) g$from else g$to
    return(if (is.numeric(.b)) .rxPdeNum(.b) else paste0("(", .rxPdeDeparse(.b), ")"))
  }
  if (g$num) {
    return(.rxPdeNum(g$from + (i - 0.5) * (g$to - g$from) / g$n))
  }
  paste0("(", .rxPdeDeparse(g$from), " + ", .rxPdeNum(i - 0.5), "*", g$h, ")")
}

## Name of the cell of `var` with indices `idx` (one per grid, in grid order).
.rxPdeCell <- function(var, idx) {
  paste(c(var, idx), collapse = "_")
}

## Cells of variables on grids `gn` as a matrix, one row per cell, with the
## first grid varying fastest.
.rxPdeCells <- function(gn, env) {
  .n <- lapply(gn, function(g) seq_len(env$grids[[g]]$n))
  names(.n) <- gn
  as.matrix(expand.grid(.n, KEEP.OUT.ATTRS = FALSE))
}

## Expanded boundary condition of `v` on grid `a`, side `side`, of kind
## `type`, along the edge cell given by `ctx` (the indices on its other
## grids), or NULL.
.rxPdeBcAt <- function(env, v, a, side, ctx, type) {
  .b <- env$bc[[v]][[a]][[side]]
  if (is.null(.b) || .b$type != type) {
    return(NULL)
  }
  .other <- setdiff(env$vars[[v]], a)
  .ctx <- if (length(.other) == 0L) NULL else ctx[.other]
  .expr <- if (.rxPdeUses(.b$rhs, env)) .rxPdeDeparse(.rxPdeExpr(.b$rhs, env, .ctx)) else .b$expr
  list(type = .b$type, expr = .expr)
}

## One axis of gridded variable v at cell ctx: the grid, the index along it,
## the symbol of cell k along it, and its fixed-value boundaries there.
.rxPdeAxis <- function(v, env, ctx, a) {
  .idx <- ctx[env$vars[[v]]]
  list(
    g = env$grids[[a]],
    i = ctx[[a]],
    sym = function(k) {
      .c <- .idx
      .c[[a]] <- k
      .rxPdeCell(v, .c)
    },
    bc = list(
      left = .rxPdeBcAt(env, v, a, "left", .idx, "value"),
      right = .rxPdeBcAt(env, v, a, "right", .idx, "value")
    )
  )
}

## Difference stencils along axis `ax` (from .rxPdeAxis()).
.rxPdeD2 <- function(ax) {
  .g <- ax$g
  .n <- .g$n
  .i <- ax$i
  .c <- ax$sym(.i)
  .bc <- ax$bc
  if (.i > 1L && .i < .n) {
    return(paste0("(", ax$sym(.i - 1L), " - 2*", .c, " + ", ax$sym(.i + 1L), ")/", .g$h2))
  }
  ## h * (face gradient) on the right and left faces
  .r <- if (.i < .n) {
    paste0(ax$sym(.i + 1L), " - ", .c)
  } else if (!is.null(.bc$right) && .bc$right$type == "value") {
    paste0("2*((", .bc$right$expr, ") - ", .c, ")")
  } else {
    NULL
  }
  .l <- if (.i > 1L) {
    paste0(.c, " - ", ax$sym(.i - 1L))
  } else if (!is.null(.bc$left) && .bc$left$type == "value") {
    paste0("2*(", .c, " - (", .bc$left$expr, "))")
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
  paste0(.num, "/", .g$h2)
}

.rxPdeD1 <- function(ax, method) {
  .n <- ax$g$n
  .bcv <- function(side, edge) {
    .b <- ax$bc[[side]]
    if (!is.null(.b) && .b$type == "value") paste0("(", .b$expr, ")") else edge
  }
  ## value on face j + 1/2 (j = 0..n)
  .face <- function(j) {
    if (j == 0L) {
      if (method == "forward") ax$sym(1L) else .bcv("left", ax$sym(1L))
    } else if (j == .n) {
      if (method == "backward") ax$sym(.n) else .bcv("right", ax$sym(.n))
    } else {
      switch(
        method,
        backward = ax$sym(j),
        forward = ax$sym(j + 1L),
        central = paste0("(", ax$sym(j), " + ", ax$sym(j + 1L), ")/2")
      )
    }
  }
  .r <- .face(ax$i)
  .l <- .face(ax$i - 1L)
  if (identical(.r, .l)) {
    return("0")
  }
  paste0("((", .r, ") - (", .l, "))/", ax$g$h)
}

## Interpolation weights of the constant point `at` on grid g: positions k
## (0 and n + 1 are the boundaries, 1..n the cell centers) and weights w.
.rxPdeInterpW <- function(g, at, what) {
  .at <- .rxPdeConst(at)
  if (!is.numeric(.at)) {
    .rxPdeStop(what, ": the point must be a numeric constant")
  }
  if (!g$num) {
    .rxPdeStop(what, ": point values need a grid with numeric 'from' and 'to'")
  }
  if (.at < g$from || .at > g$to) {
    .rxPdeStop(what, ": the point is outside the grid")
  }
  .h <- (g$to - g$from) / g$n
  .pos <- c(g$from, g$from + (seq_len(g$n) - 0.5) * .h, g$to)
  .j <- findInterval(.at, .pos, rightmost.closed = TRUE)
  .w <- (.at - .pos[.j]) / (.pos[.j + 1L] - .pos[.j])
  if (isTRUE(all.equal(.w, 0))) {
    return(list(k = .j - 1L, w = 1))
  }
  if (isTRUE(all.equal(.w, 1))) {
    return(list(k = .j, w = 1))
  }
  list(k = c(.j - 1L, .j), w = c(1 - .w, .w))
}

## Value of `v` at position idx (named by its grids, 0..n + 1 per grid): a
## cell, or a fixed boundary value at an edge; a boundary without one takes
## the nearest cell (zero gradient).  At a corner the first grid of `order`
## with a fixed value wins.
.rxPdeGenVal <- function(v, env, idx, order = env$vars[[v]]) {
  .gn <- env$vars[[v]]
  .clamp <- idx
  for (.a in .gn) {
    .clamp[[.a]] <- min(max(idx[[.a]], 1L), env$grids[[.a]]$n)
  }
  for (.a in order) {
    .k <- idx[[.a]]
    if (.k == 0L || .k == env$grids[[.a]]$n + 1L) {
      ## a corner reads the edge value at the boundary coordinate
      .b <- .rxPdeBcAt(env, v, .a, if (.k == 0L) "left" else "right", idx, "value")
      if (!is.null(.b)) {
        return(paste0("(", .b$expr, ")"))
      }
    }
  }
  .rxPdeCell(v, .clamp[.gn])
}
