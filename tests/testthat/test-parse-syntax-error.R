## A syntax error's report must not depend on what was parsed before it.  An
## error underlined with "~" (here an invalid simeta() index) used to make the
## next syntax error copy text out of dparser's internal parse nodes through a
## struct layout that differs from dparser's build: an access violation on
## Windows, "string segment too long in rc_dup_str" elsewhere.

.syntaxErrorReport <- function(code) {
  .out <- utils::capture.output(
    .err <- tryCatch(rxModelVars(code), error = function(e) e),
    type = "output"
  )
  list(out = paste(.out, collapse = "\n"), err = .err)
}

test_that("a syntax error is reported the same way after an underlined error", {
  .bad <- "d/dt(depot) <- -depot; x <- rxode2::tad(depot)"
  .before <- .syntaxErrorReport(.bad)
  expect_s3_class(.before$err, "error")
  expect_match(
    conditionMessage(.before$err),
    "rxode2 syntax error after 'rxode2'",
    fixed = TRUE
  )
  expect_match(conditionMessage(.before$err), "~~~~~~^", fixed = TRUE)
  .underlined <- .syntaxErrorReport("d/dt(depot) <- -depot; x <- simeta(-1)")
  expect_s3_class(.underlined$err, "error")
  ## the "~" underline is the state the next report used to act on; "^~" is
  ## the literal caret and tilde printErrorLineHighlightPoint() prints
  expect_match(.underlined$out, "^~", fixed = TRUE)
  .after <- .syntaxErrorReport(.bad)
  expect_identical(conditionMessage(.after$err), conditionMessage(.before$err))
  expect_identical(.after$out, .before$out)
})

test_that("a syntax error names the text it follows and underlines it with ~", {
  .r <- .syntaxErrorReport("a = b + c\nd = foo + bar baz")
  expect_match(
    conditionMessage(.r$err),
    "rxode2 syntax error after 'baz'",
    fixed = TRUE
  )
  expect_match(conditionMessage(.r$err), "~~~^", fixed = TRUE)
})

test_that("the ~ underline starts at the text just before the error", {
  ## an earlier copy of the same text on the line is not underlined
  .r <- .syntaxErrorReport("d = baz + bar baz")
  expect_match(
    conditionMessage(.r$err),
    "\n                    ~~~^",
    fixed = TRUE
  )
  ## text at column 0 is found too
  .r <- .syntaxErrorReport("x = 1\nx = x x")
  expect_match(
    conditionMessage(.r$err),
    "rxode2 syntax error after 'x'",
    fixed = TRUE
  )
})
