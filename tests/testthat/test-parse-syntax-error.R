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
  expect_match(conditionMessage(.before$err), "rxode2 syntax error:", fixed = TRUE)
  .underlined <- .syntaxErrorReport("d/dt(depot) <- -depot; x <- simeta(-1)")
  expect_s3_class(.underlined$err, "error")
  ## the "~" underline is the state the next report used to act on; "^~" is
  ## the literal caret and tilde printErrorLineHighlightPoint() prints
  expect_match(.underlined$out, "^~", fixed = TRUE)
  .after <- .syntaxErrorReport(.bad)
  expect_identical(conditionMessage(.after$err), conditionMessage(.before$err))
  expect_identical(.after$out, .before$out)
})

## Each error below is the first token on its line, so its column is the same
## with every dparser.

test_that("a report shows each model line once, with its own number", {
  ## the first error's line is not printed again before the second error,
  ## and the lines after the last error, an empty one included, carry their
  ## own numbers
  .rep <- .syntaxErrorReport("a = 1\n) b = 2\n) c = 3\nd = 4\n\ne = 5")
  expect_s3_class(.rep$err, "error")
  expect_identical(
    .rep$out,
    paste(
      c(
        "rxode2 model syntax error:",
        strrep("=", 80),
        ":001: a = 1",
        "",
        "rxode2 syntax error:",
        ":002: ) b = 2",
        "      ^",
        "",
        "rxode2 syntax error:",
        ":003: ) c = 3",
        "      ^",
        ":004: d = 4",
        ":005: ",
        ":006: e = 5",
        strrep("=", 80)
      ),
      collapse = "\n"
    )
  )
})

test_that("two semantic errors on one line leave the next lines' numbers", {
  ## each error shows its line, and the lines after them keep their own
  ## numbers; a semantic error's column comes from rxode2's own offset into
  ## the model, not from dparser
  .rep <- .syntaxErrorReport(
    "d/dt(depot) = -depot\ndepot = 3; depot = 4\nc = 3\nd = 4"
  )
  expect_s3_class(.rep$err, "error")
  .assign <- paste(
    ":002: Cannot assign state variable depot;",
    "For initial condition assigment use 'depot(0) =':"
  )
  expect_identical(
    .rep$out,
    paste(
      c(
        "rxode2 model syntax error:",
        strrep("=", 80),
        ":001: d/dt(depot) = -depot",
        .assign,
        "      depot = 3; depot = 4",
        "      ^~~~~",
        .assign,
        "      depot = 3; depot = 4",
        "                 ^~~~~",
        ":003: c = 3",
        ":004: d = 4",
        strrep("=", 80)
      ),
      collapse = "\n"
    )
  )
})

test_that("an error on a one-character line keeps its caret", {
  ## the highlighted character is clamped to the line's last one, so the
  ## line's terminating NUL never enters the report or the message
  .rep <- .syntaxErrorReport("a = 1\n+")
  expect_identical(
    conditionMessage(.rep$err),
    paste0(
      "rxode2 syntax error:\n:002: +\n      ^\n",
      "more errors could be listed above"
    )
  )
  expect_identical(
    .rep$out,
    paste(
      c(
        "rxode2 model syntax error:",
        strrep("=", 80),
        ":001: a = 1",
        "",
        "rxode2 syntax error:",
        ":002: +",
        "      ^",
        strrep("=", 80)
      ),
      collapse = "\n"
    )
  )
})
