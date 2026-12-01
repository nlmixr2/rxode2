rxOptExprC <- utils::getFromNamespace(".rxOptExprC", "rxode2")

# The C common-subexpression pass takes calls and statements with more than 32
# arguments (a param() list of a large model); it used to decline them, and the
# whole model then went through the much slower R walker.
test_that("the C pass covers a param() statement with many names", {
  p <- sprintf("p%d", 1:40)
  txt <- paste(
    c(
      sprintf("param(%s)", paste(p, collapse = ", ")),
      "a = exp(p1 + p2)*p3 + exp(p1 + p2)*p4",
      "b = exp(p1 + p2)*p5 + sqrt(p6*p7)",
      "d/dt(x) = -sqrt(p6*p7)*x + a + b"
    ),
    collapse = "\n"
  )
  n <- rxNorm(txt)
  cse <- rxOptExprC(n, character(0))
  expect_false(is.na(cse))
  withr::with_options(list(rxode2.optExprC = FALSE), r <- suppressMessages(rxOptExpr(txt)))
  expect_identical(suppressMessages(rxOptExpr(txt)), r)
})

test_that("a call with many arguments is shared by the C pass as by R", {
  args <- paste(sprintf("q%d", 1:36), collapse = ", ")
  txt <- paste(
    c(
      sprintf("y1 = max(%s) + 1", args),
      sprintf("y2 = max(%s) * 2", args)
    ),
    collapse = "\n"
  )
  cse <- rxOptExprC(rxNorm(txt), character(0))
  expect_false(is.na(cse))
  withr::with_options(list(rxode2.optExprC = FALSE), r <- suppressMessages(rxOptExpr(txt)))
  expect_identical(suppressMessages(rxOptExpr(txt)), r)
})
