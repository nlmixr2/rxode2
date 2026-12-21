# A model text is parsed once per question asked of it: rxOptExpr()'s later
# passes read the text the first pass wrote, and rxode2() of a plain model
# parses its text once, not once to look for linCmt() and again to build it.
.parseCount <- function(expr) {
  .ns <- asNamespace("rxode2")
  .env <- new.env()
  .env$n <- 0L
  suppressMessages(trace(
    ".rxModelVarsCharacter",
    where = .ns,
    print = FALSE,
    tracer = bquote(assign("n", get("n", .(.env)) + 1L, envir = .(.env)))
  ))
  on.exit(suppressMessages(untrace(".rxModelVarsCharacter", where = .ns)))
  force(expr)
  .env$n
}

test_that("rxode2() of a plain model parses its text once", {
  .txt <- "d/dt(a) = -ka*a\nd/dt(b) = ka*a - kel*b\ncp = b/v"
  .n <- .parseCount(rxode2(.txt))
  expect_equal(.n, 1L)
})

test_that("rxOptExpr() parses a model text once however many passes it makes", {
  .txt <- paste(
    c(
      "d/dt(a) = -exp(lka+eta.ka)*a",
      "d/dt(b) = exp(lka+eta.ka)*a - exp(lcl-lv)*b",
      "cp = b/exp(lv)",
      "ee = exp(lcl-lv)*exp(lka+eta.ka)*cp",
      "ff = exp(exp(lcl-lv))"
    ),
    collapse = "\n"
  )
  .n <- .parseCount(.opt <- rxOptExpr(.txt))
  expect_equal(.n, 1L)
  expect_true(grepl("rx_expr_", .opt))
})
