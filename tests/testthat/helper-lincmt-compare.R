# Comparisons of linCmt() solve outputs shared by the test-lincmt-*.R files

# the value and sensitivity columns
.linCmtTestCols <- function(a) grep("^(cp|d[0-9]+)$", names(a), value = TRUE)

# both outputs carry the same non-empty value/sensitivity columns and rows
.linCmtTestSameShape <- function(a, b) {
  cols <- .linCmtTestCols(a)
  length(cols) > 0L && identical(cols, .linCmtTestCols(b)) && nrow(a) > 0L && nrow(a) == nrow(b)
}

# bitwise: only where one instantiation computes both sides
.linCmtTestSameBits <- function(a, b) {
  .linCmtTestSameShape(a, b) &&
    all(vapply(
      .linCmtTestCols(a),
      function(cc) all(is.finite(a[[cc]])) && identical(a[[cc]], b[[cc]]),
      TRUE
    ))
}

# largest elementwise relative distance; a non-finite, empty or misshapen
# input fails (Inf)
.linCmtTestRelMax <- function(x, y) {
  if (!identical(dim(x), dim(y))) {
    return(Inf)
  }
  x <- as.numeric(x)
  y <- as.numeric(y)
  if (
    length(x) == 0L ||
      !identical(length(x), length(y)) ||
      !all(is.finite(x)) ||
      !all(is.finite(y))
  ) {
    return(Inf)
  }
  sc <- pmax(abs(x), abs(y))
  d <- abs(x - y)
  max(ifelse(sc > 0, d / sc, d))
}

# .linCmtTestRelMax() over the value and every sensitivity column
.linCmtTestRelCols <- function(a, b) {
  if (!.linCmtTestSameShape(a, b)) {
    return(Inf)
  }
  max(vapply(.linCmtTestCols(a), function(cc) .linCmtTestRelMax(a[[cc]], b[[cc]]), 0))
}

# largest elementwise distance relative to the reference b (floored at 1e-8)
.linCmtTestRelDiff <- function(a, b, cols = .linCmtTestCols(a)) {
  max(vapply(
    cols,
    function(cc) {
      max(abs(a[[cc]] - b[[cc]]) / pmax(1e-8, abs(b[[cc]])))
    },
    0
  ))
}

# distance scaled by each reference column's largest magnitude: a sensitivity
# that crosses zero has no meaningful relative error at the crossing
.linCmtTestColDiff <- function(a, b) {
  max(vapply(
    .linCmtTestCols(a),
    function(cc) {
      sc <- max(abs(b[[cc]]))
      if (sc == 0) 0 else max(abs(a[[cc]] - b[[cc]])) / sc
    },
    0
  ))
}
