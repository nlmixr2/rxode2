## rxPde(): grids in rxUi models (model lines, piping and ini() grid sizes).

## Grid name of a model line `grid(name, ...)` (arguments in any order), or
## NULL for any other line.
.rxPdeGridName <- function(line) {
  if (!is.call(line) || !identical(line[[1]], as.name("grid"))) {
    return(NULL)
  }
  .mc <- try(match.call(function(name, from, to, n) NULL, line), silent = TRUE)
  if (inherits(.mc, "try-error") || !is.name(.mc$name)) {
    return(NULL)
  }
  as.character(.mc$name)
}

## TRUE for a model line `grid(name, ...)`.
.rxPdeIsGridLine <- function(line) {
  !is.null(.rxPdeGridName(line))
}

## Line of the model's `grid()` with the same name as the piped one, or -1L to
## append a new grid.
.rxPdeGridModelLine <- function(line, rxui) {
  .name <- .rxPdeGridName(line)
  .w <- which(vapply(
    rxui$lstExpr,
    function(e) identical(.rxPdeGridName(e), .name),
    logical(1)
  ))
  if (length(.w) == 0L) {
    return(-1L)
  }
  .w[1]
}

## Expand the grids of a `{` block of model lines (before code that re-prints
## calls positionally, like .rxPrune()); other blocks are returned unchanged.
.rxPdeExpandBlock <- function(x) {
  .lines <- as.list(x)[-1]
  if (!any(vapply(.lines, .rxPdeIsGridLine, logical(1)))) {
    return(x)
  }
  .txt <- .rxPdeExpand(paste(vapply(.lines, deparse1, character(1)), collapse = "\n"))
  str2lang(paste0("{\n", .txt, "\n}"))
}

## Grid size `n` set by a fixed ini() constant: the model line keeps the
## constant's name in the "rxPdeN" attribute while its `n` holds the value, so
## every model built from the ui sees a number and `ini()` piping can update it.

## The ini() value of the grid size `nm`.
.rxPdeIniN <- function(nm, iniDf) {
  .w <- which(iniDf$name == nm & !is.na(iniDf$ntheta))
  if (length(.w) != 1L) {
    return(NULL)
  }
  if (!isTRUE(iniDf$fix[.w])) {
    stop("the grid size '", nm, "' must be fixed in ini(): ", nm, " <- fix(", iniDf$est[.w], ")", call. = FALSE)
  }
  iniDf$est[.w]
}

## A grid line with its `n` resolved from ini(), or the line unchanged.
.rxPdeIniGridLine <- function(line, iniDf) {
  if (!.rxPdeIsGridLine(line)) {
    return(line)
  }
  .mc <- as.list(match.call(function(name, from, to, n) NULL, line))[-1]
  .nm <- attr(line, "rxPdeN")
  if (is.null(.nm) && is.name(.mc$n)) {
    .nm <- as.character(.mc$n)
  }
  if (is.null(.nm)) {
    return(line)
  }
  .n <- .rxPdeIniN(.nm, iniDf)
  if (is.null(.n)) {
    return(line)
  }
  .mc$n <- .n
  .ret <- .rxPdeGridCall(.mc)
  attr(.ret, "rxPdeN") <- .nm
  .ret
}

## `grid(name, from = , to = , n = )` from matched arguments.
.rxPdeGridCall <- function(mc) {
  as.call(c(list(quote(grid), mc$name), mc[c("from", "to", "n")]))
}

## Resolve the ini() grid sizes of model lines (a list or a `{` call).
.rxPdeIniGrid <- function(lines, iniDf) {
  .block <- is.call(lines) && identical(lines[[1]], quote(`{`))
  .lines <- if (.block) as.list(lines)[-1] else lines
  if (!any(vapply(.lines, .rxPdeIsGridLine, logical(1)))) {
    return(lines)
  }
  if (!is.data.frame(iniDf)) {
    iniDf <- as.data.frame(iniDf)
  }
  .lines <- lapply(.lines, .rxPdeIniGridLine, iniDf = iniDf)
  if (.block) {
    return(as.call(c(list(quote(`{`)), .lines)))
  }
  .lines
}

## Mark the parsed grid lines of `env$lstExpr` whose size came from ini(), by
## grid name, as in the resolved model block `x`.
.rxPdeIniGridTag <- function(env, x) {
  .lines <- as.list(x)[-1]
  .grid <- vapply(
    .lines,
    function(l) {
      .nm <- attr(l, "rxPdeN")
      if (is.null(.nm)) NA_character_ else .rxPdeGridName(l)
    },
    character(1)
  )
  .w <- which(!is.na(.grid))
  if (length(.w) == 0L) {
    return(invisible())
  }
  .size <- setNames(vapply(.lines[.w], attr, character(1), which = "rxPdeN"), .grid[.w])
  .lst <- env$lstExpr
  for (.i in seq_along(.lst)) {
    .g <- .rxPdeGridName(.lst[[.i]])
    if (!is.null(.g) && .g %in% names(.size)) {
      attr(.lst[[.i]], "rxPdeN") <- .size[[.g]]
    }
  }
  env$lstExpr <- .lst
  invisible()
}

## ini() names used as grid sizes in model lines.
.rxPdeIniGridNames <- function(lines) {
  unlist(lapply(lines, function(l) attr(l, "rxPdeN")), use.names = FALSE)
}

## Model lines with ini() grid sizes written by name again (for printing and
## re-parsing the model function).
.rxPdeIniGridRestore <- function(lines) {
  lapply(lines, function(l) {
    .nm <- attr(l, "rxPdeN")
    if (is.null(.nm)) {
      return(l)
    }
    .mc <- as.list(match.call(function(name, from, to, n) NULL, l))[-1]
    .mc$n <- as.name(.nm)
    .rxPdeGridCall(.mc)
  })
}

## TRUE when an ini() grid size of the ui no longer matches its ini() value.
.rxPdeIniGridChanged <- function(rxui) {
  .lines <- if (is.environment(rxui)) get0("lstExpr", envir = rxui, inherits = FALSE)
  if (!is.list(.lines)) {
    return(FALSE)
  }
  for (.l in .lines) {
    if (!is.null(attr(.l, "rxPdeN")) && !identical(.rxPdeIniGridLine(.l, rxui$iniDf), .l)) {
      return(TRUE)
    }
  }
  FALSE
}

## Parse the ui again, in place, when ini() changed a grid size (the states
## change with it).
.rxPdeIniGridRebuild <- function(rxui) {
  if (!.rxPdeIniGridChanged(rxui)) {
    return(invisible())
  }
  .new <- rxUiDecompress(rxui$fun())
  # the ui keeps its own user functions and name
  for (.i in setdiff(ls(envir = .new, all.names = TRUE), c("meta", "modelName"))) {
    assign(.i, get(.i, envir = .new), envir = rxui)
  }
  invisible()
}

## ini() names a grid line uses as its size (tagged or still written by name).
.rxPdeIniGridUsed <- function(lines) {
  unlist(
    lapply(lines, function(l) {
      if (!.rxPdeIsGridLine(l)) {
        return(NULL)
      }
      .nm <- attr(l, "rxPdeN")
      if (!is.null(.nm)) {
        return(.nm)
      }
      .n <- match.call(function(name, from, to, n) NULL, l)$n
      if (is.name(.n)) as.character(.n) else NULL
    }),
    use.names = FALSE
  )
}

## Drop the ini() grid sizes in `before` that no grid line of the ui uses any
## more (eg after piping a grid with a numeric size).
.rxPdeIniGridDrop <- function(rxui, before) {
  for (.v in setdiff(before, .rxPdeIniGridUsed(rxui$lstExpr))) {
    .removeVariableFromIniDf(.v, rxui)
  }
  invisible()
}
