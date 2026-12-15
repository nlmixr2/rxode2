## rxPde(): grid lines in rxUi models (finding, replacing and expanding them).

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
