# The report of an 'if'/'while' with no statement for its body, pinned exactly
# ("'if' needs a statement for its body"); the dparser syntax-error report is in
# test-syntax-error-report.R.

.bodilessIfWhileCases <- list(
  ifElse = list(
    model = "if (a > 1) else {k = 2}\nd/dt(x) = -k*x",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      ":001: 'if' needs a statement for its body; use 'if (...) {}' for an empty one:",
      "      if (a > 1) else {k = 2}",
      "                      ^",
      "",
      "rxode2 syntax error:",
      ":002: d/dt(x) = -k*x",
      "                   ^",
      "================================================================================"
    ),
    message = "rxode2 syntax error:\n:002: d/dt(x) = -k*x\n                   ^\nmore errors could be listed above"
  ),
  ifEof = list(
    model = "d/dt(x) = -k*x\nif (a > 1)",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      ":001: d/dt(x) = -k*x",
      ":002: 'if' needs a statement for its body; use 'if (...) {}' for an empty one:",
      "      if (a > 1)",
      "               ^",
      "================================================================================"
    ),
    message = "syntax errors (see above)"
  ),
  whileEof = list(
    model = "d/dt(x) = -k*x\nwhile (a > 1)",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      ":001: d/dt(x) = -k*x",
      ":002: 'while' needs a statement for its body; use 'while (...) {}' for an empty one:",
      "      while (a > 1)",
      "                  ^",
      "================================================================================"
    ),
    message = "syntax errors (see above)"
  ),
  ifSameLine = list(
    model = "if (a > 1) \nelse k = 2\nd/dt(x) = -k*x",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      ":001: if (a > 1) ",
      ":002: 'if' needs a statement for its body; use 'if (...) {}' for an empty one:",
      "      else k = 2",
      "           ^",
      "",
      "rxode2 syntax error:",
      ":003: d/dt(x) = -k*x",
      "            ^",
      "================================================================================"
    ),
    message = "rxode2 syntax error:\n:003: d/dt(x) = -k*x\n            ^\nmore errors could be listed above"
  )
)

test_that("the 'if'/'while' needs-a-statement report keeps its text, its caret and its message", {
  .expectSyntaxErrorReports(.bodilessIfWhileCases)
})
