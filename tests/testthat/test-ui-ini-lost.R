rxTest({
  test_that("only the innermost caller keeps an ini() stash alive (#2800)", {
    .tok <- function(callers) {
      .t <- new.env(parent = emptyenv())
      .t$callers <- callers
      .t
    }
    .dead <- (function() environment())()
    # a live ancestor does not keep a stash whose caller is gone
    expect_true(.rxIniOrphaned(.tok(list(.dead, environment()))))
    expect_false(.rxIniOrphaned(.tok(list(environment()))))
  })

  test_that("a lost handler under a live ancestor does not leak the ini() (#2800)", {
    # test_that() is an active ancestor of every ini() below
    .lostThenError <- function() {
      ini({
        tka <- 0.45
      })
      on.exit(NULL, add = FALSE)
      stop("lost")
    }
    .noIni <- function() {
      model({
        b <- 1
      })
    }
    expect_error(.lostThenError(), "lost")
    expect_warning(.ui <- .noIni(), "replacing its")
    expect_equal(nrow(.ui$iniDf), 0L)
    expect_null(.rxState$lastIniToken)
    # caught inside a model function, it does not leak into that one either
    .tryLost <- function() {
      try(.lostThenError(), silent = TRUE)
      model({
        b <- 1
      })
    }
    expect_warning(.ui <- .tryLost(), "replacing its")
    expect_equal(nrow(.ui$iniDf), 0L)
    # an outer ini() of a live caller is still restored
    .outerLost <- function() {
      ini({
        tv <- 1
      })
      try(.lostThenError(), silent = TRUE)
      model({
        v <- exp(tv)
      })
    }
    expect_warning(.ui <- .outerLost(), "replacing its")
    expect_equal(.ui$iniDf$name, "tv")
    # nor does it drop the intact ini() of a helper that caught it
    .lostInHelper <- function() {
      ini({
        tka <- 0.45
      })
      try(.lostThenError(), silent = TRUE)
      invisible()
    }
    .withLostInHelper <- function() {
      .lostInHelper()
      model({
        ka <- exp(tka)
      })
    }
    expect_warning(.ui <- .withLostInHelper(), "replacing its")
    expect_equal(.ui$iniDf$name, "tka")
    # the caller's own error is not masked by the warning
    .lostThenOwnError <- function() {
      ini({
        tka <- 0.45
      })
      try(.lostThenError(), silent = TRUE)
      stop("own error")
    }
    expect_error(
      tryCatch(.lostThenOwnError(), warning = function(w) stop("warned")),
      "own error"
    )
    expect_null(.rxState$lastIniToken)
    # a helper aborted by a caught warning hands on no ini()
    .warnHelper <- function() {
      .lostInHelper()
      warning("helper warning")
    }
    .withWarnHelper <- function() {
      tryCatch(.warnHelper(), warning = function(w) NULL)
      model({
        b <- 1
      })
    }
    expect_equal(nrow(.withWarnHelper()$iniDf), 0L)
    # a loss with no stash left still warns
    .lostHelper2 <- function() {
      ini({
        tka <- 0.45
      })
      on.exit(NULL)
      invisible()
    }
    .claimThenLost <- function() {
      ini({
        tv <- 1
      })
      .m <- model({
        v <- tv
      })
      .lostHelper2()
      invisible(.m)
    }
    .afterClaim <- function() {
      .claimThenLost()
      model({
        b <- 1
      })
    }
    expect_warning(.ui <- .afterClaim(), "replacing its")
    expect_equal(nrow(.ui$iniDf), 0L)
    expect_null(.rxState$lastIniToken)
    # a failed ini() between the loss and model() keeps the warning
    .bad2 <- function() {
      ini({
        z <- 1
      })
      stop("bad2")
    }
    .afterClaimBad <- function() {
      .claimThenLost()
      try(.bad2(), silent = TRUE)
      model({
        b <- 1
      })
    }
    expect_warning(.ui <- .afterClaimBad(), "replacing its")
    expect_equal(nrow(.ui$iniDf), 0L)
    # an error in the function enclosing the loss drops it without a warning
    .claimLostError <- function() {
      .claimThenLost()
      stop("x")
    }
    .afterClaimError <- function() {
      try(.claimLostError(), silent = TRUE)
      model({
        b <- 1
      })
    }
    expect_no_warning(.ui <- .afterClaimError())
    expect_equal(nrow(.ui$iniDf), 0L)
    # a warning turned into an error still consumes the stash
    .lostInHelper()
    withr::with_options(list(warn = 2), {
      expect_error(.noIni(), "replacing its")
    })
    expect_null(.rxState$lastIniToken)
    expect_equal(nrow(.noIni()$iniDf), 0L)
    # an intact handler still hands a helper's ini() to its caller
    .iniHelper <- function() {
      ini({
        tka <- 0.45
      })
    }
    .withHelper <- function() {
      .iniHelper()
      model({
        ka <- exp(tka)
      })
    }
    expect_equal(.withHelper()$iniDf$name, "tka")
    # a lost handler cannot tell a normal return from an error: it warns
    .lostHelper <- function() {
      ini({
        tka <- 0.45
      })
      on.exit(NULL)
      invisible()
    }
    .withLostHelper <- function() {
      .lostHelper()
      model({
        b <- 1
      })
    }
    expect_warning(.ui <- .withLostHelper(), "replacing its")
    expect_equal(nrow(.ui$iniDf), 0L)
  })

  test_that("ini() in a function called through a pipe does not loop (#2800)", {
    # magrittr lists such a function as its own parent in sys.parents()
    .gen <- function(x) UseMethod(".gen")
    .gen.default <- function(x) {
      ini({
        tka <- 0.45
      })
      model({
        ka <- exp(tka)
      })
    }
    .ui <- 1 %>% .gen()
    expect_equal(.ui$iniDf$name, "tka")
    # the frames recorded past it still hand the ini() on and drop it
    .pipedIni <- function(x) UseMethod(".pipedIni")
    .pipedIni.default <- function(x) {
      ini({
        tka <- 0.45
      })
      invisible(x)
    }
    .pipedThenModel <- function() {
      1 %>% .pipedIni()
      model({
        ka <- exp(tka)
      })
    }
    expect_equal(.pipedThenModel()$iniDf$name, "tka")
    .pipedThenError <- function() {
      1 %>% .pipedIni()
      stop("after the pipe")
    }
    expect_error(.pipedThenError(), "after the pipe")
    .noIni <- function() {
      model({
        b <- 1
      })
    }
    expect_equal(nrow(.noIni()$iniDf), 0L)
  })
})
