# A characterisation of the report of a syntax error, pinned exactly: the text
# just before the error ("syntax error after 'x'"), its underline, the
# "'if' needs a statement" form and the message of the condition.  It records
# what the report prints, odd lines included (an error can be reported "after
# 'y'" on the line that follows it, and the first line of some reports is
# repeated), so it fails on any change, not only on a wrong one.

.syntaxErrorReport <- function(model) {
  withr::local_options(crayon.enabled = FALSE, rxode2.suppress.syntax.info = 0L)
  .out <- utils::capture.output(.msg <- tryCatch(rxode2(model), error = function(e) conditionMessage(e)))
  list(output = .out, message = .msg)
}

.syntaxErrorCases <- list(
  missingOperand = list(
    model = "a = b + ;\nd/dt(x) = -k*x",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      "",
      "rxode2 syntax error after '+'",
      ":001: a = b + ;",
      "            ~~^",
      ":001: a = b + ;",
      "",
      "rxode2 syntax error:",
      ":002: d/dt(x) = -k*x",
      "               ^",
      "================================================================================"
    ),
    message = "rxode2 syntax error after '+':\n\n:001: a = b + ;\n            ~~^\nmore errors could be listed above"
  ),
  missingOperandLater = list(
    model = "k = 1\nd/dt(x) = -k*x +\ny = x",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      ":001: k = 1",
      ":002: d/dt(x) = -k*x +",
      "",
      "rxode2 syntax error after 'y'",
      ":003: y = x",
      "      ~~^",
      "================================================================================"
    ),
    message = "rxode2 syntax error after 'y':\n\n:003: y = x\n      ~~^\nmore errors could be listed above"
  ),
  badParen = list(
    model = "d/dt(x) = -k*(x + 1\ny = x",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      ":001: d/dt(x) = -k*(x + 1",
      "",
      "rxode2 syntax error:",
      ":002: y = x",
      "      ^",
      "================================================================================"
    ),
    message = "rxode2 syntax error:\n:002: y = x\n      ^\nmore errors could be listed above"
  ),
  twoTokens = list(
    model = "k = 1\ny = x z\nd/dt(x) = -k*x",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      ":001: k = 1",
      ":002: y = x z",
      "",
      "rxode2 syntax error:",
      ":003: d/dt(x) = -k*x",
      "      ^",
      "================================================================================"
    ),
    message = "rxode2 syntax error:\n:003: d/dt(x) = -k*x\n      ^\nmore errors could be listed above"
  ),
  firstToken = list(
    model = "= 3\nd/dt(x) = -k*x",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      "",
      "rxode2 syntax error:",
      ":001: = 3",
      "      ^",
      ":001: d/dt(x) = -k*x",
      "================================================================================"
    ),
    message = "rxode2 syntax error:\n:001: = 3\n      ^\nmore errors could be listed above"
  ),
  twoErrors = list(
    model = "a = 1\nb = 2 +\nc = 3 3\nd/dt(x) = -k*x",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      ":001: a = 1",
      ":002: b = 2 +",
      "",
      "rxode2 syntax error after 'c'",
      ":003: c = 3 3",
      "      ~~^",
      ":003: c = 3 3",
      "",
      "rxode2 syntax error:",
      ":004: d/dt(x) = -k*x",
      "         ^",
      "================================================================================"
    ),
    message = "rxode2 syntax error after 'c':\n\n:003: c = 3 3\n      ~~^\nmore errors could be listed above"
  ),
  longName = list(
    model = "someVeryLongVariableNameThatKeepsGoing = otherLongName *\ny = 1",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      ":001: someVeryLongVariableNameThatKeepsGoing = otherLongName *",
      "",
      "rxode2 syntax error after 'y'",
      ":002: y = 1",
      "      ~~^",
      "================================================================================"
    ),
    message = "rxode2 syntax error after 'y':\n\n:002: y = 1\n      ~~^\nmore errors could be listed above"
  ),
  tabbed = list(
    model = "k = 1\n\ty = x z\nd/dt(x) = -k*x",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      ":001: k = 1",
      ":002: \ty = x z",
      "",
      "rxode2 syntax error:",
      ":003: d/dt(x) = -k*x",
      "      ^",
      "================================================================================"
    ),
    message = "rxode2 syntax error:\n:003: d/dt(x) = -k*x\n      ^\nmore errors could be listed above"
  ),
  afterEq = list(
    model = "k =\nd/dt(x) = -k*x",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      ":001: k =",
      "",
      "rxode2 syntax error after ')'",
      ":002: d/dt(x) = -k*x",
      "            ~~^",
      "================================================================================"
    ),
    message = "rxode2 syntax error after ')':\n\n:002: d/dt(x) = -k*x\n            ~~^\nmore errors could be listed above"
  ),
  columnZero = list(
    model = "k = 1\nd/dt(x) = -k*x\n)",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      ":001: k = 1",
      ":002: d/dt(x) = -k*x",
      "",
      "rxode2 syntax error:",
      ":003: )",
      "      ^",
      "================================================================================"
    ),
    message = "rxode2 syntax error:\n:003: )\n      ^\nmore errors could be listed above"
  ),
  badName = list(
    model = "k = 1\n3x = 2\nd/dt(x) = -k*x",
    output = c(
      "rxode2 model syntax error:",
      "================================================================================",
      ":001: k = 1",
      "",
      "rxode2 syntax error:",
      ":002: 3x = 2",
      "      ^",
      ":002: 3x = 2",
      "",
      "rxode2 syntax error:",
      ":003: d/dt(x) = -k*x",
      "       ^",
      "================================================================================"
    ),
    message = "rxode2 syntax error:\n:002: 3x = 2\n      ^\nmore errors could be listed above"
  ),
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

test_that("the syntax-error report keeps its text before the error, its underline and its message", {
  for (.nm in names(.syntaxErrorCases)) {
    .case <- .syntaxErrorCases[[.nm]]
    .got <- .syntaxErrorReport(.case$model)
    expect_identical(.got$output, .case$output, info = .nm)
    expect_identical(.got$message, .case$message, info = .nm)
  }
})
