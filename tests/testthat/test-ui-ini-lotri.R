rxTest({
  test_that("ini will strip covariances and renumber if needed", {
    one.cmt <- function() {
      ini({
        tka <- 0.45
        tcl <- log(c(0, 2.7, 100))
        tv <- 3.45
        eta.ka ~ 0.6
        eta.cl ~ 0.3
        eta.v ~ 0.1
        add.sd <- 0.7
      })
      model({
        ka <- exp(tka + eta.ka)
        cl <- exp(tcl + eta.cl)
        v <- exp(tv + eta.v)
        linCmt() ~ add(add.sd)
      })
    }

    suppressMessages(
      f <- rxode2(one.cmt) |>
        ini(eta.v + eta.ka + eta.cl ~ c(1,
                                        0.01, 1,
                                        -0.01, 0.01, 1))
    )
    expect_equal(dimnames(f$omega)[[1]], c("eta.v", "eta.ka", "eta.cl"))

    suppressMessages(
      f <- rxode2(one.cmt) |>
        ini(eta.v + eta.cl ~ c(1,
                               0.01, 1))
    )
    expect_equal(dimnames(f$omega)[[1]], c("eta.ka", "eta.v", "eta.cl"))
  })

  test_that("a stale ini() does not leak into a later model without one (#2703)", {
    # an ini() whose model() never ran, eg the model block errored first
    .bad <- function() {
      ini({
        tka <- 0.45
        eta.cl ~ 0.1
      })
      stop("before model")
    }
    expect_error(.bad(), "before model")
    .noIni <- function() {
      model({
        b <- 1
      })
    }
    .ui <- .noIni()
    expect_s3_class(.ui, "rxUi")
    expect_equal(nrow(.ui$iniDf), 0L)
    # an ini() evaluated in another environment still belongs to its caller
    .withEnvir <- function() {
      ini(
        {
          tka <- 0.45
        },
        envir = globalenv()
      )
      model({
        ka <- exp(tka)
      })
    }
    expect_equal(.withEnvir()$iniDf$name, "tka")
    # an ini() run by a helper of the model function belongs to it too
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
    # model() run by a helper of the function that called ini()
    .modelHelper <- function() {
      model({
        ka <- exp(tka)
      })
    }
    .withModelHelper <- function() {
      ini({
        tka <- 0.45
      })
      .modelHelper()
    }
    expect_equal(.withModelHelper()$iniDf$name, "tka")
    # an abandoned ini() caught inside a model function does not leak into it
    .tryBad <- function() {
      try(.bad(), silent = TRUE)
      model({
        b <- 1
      })
    }
    expect_equal(nrow(.tryBad()$iniDf), 0L)
    # an error after a helper ran ini() drops it too
    .helperBad <- function() {
      .iniHelper()
      stop("after the helper")
    }
    expect_error(.helperBad(), "after the helper")
    expect_equal(nrow(.noIni()$iniDf), 0L)
    # an inner ini() abandoned by an error gives back the outer one
    .outer <- function() {
      ini({
        tv <- 1
      })
      try(.bad(), silent = TRUE)
      model({
        v <- exp(tv)
      })
    }
    expect_equal(.outer()$iniDf$name, "tv")
    # two ini() calls in one function that errors both unwind
    .twoBad <- function() {
      ini({
        a <- 1
      })
      ini({
        b <- 2
      })
      stop("two")
    }
    expect_error(.twoBad(), "two")
    expect_equal(nrow(.noIni()$iniDf), 0L)
    # and so do two ini() calls of a helper whose caller errors
    .twoHelper <- function() {
      ini({
        a <- 1
      })
      ini({
        b <- 2
      })
    }
    .twoHelperBad <- function() {
      .twoHelper()
      stop("two helper")
    }
    expect_error(.twoHelperBad(), "two helper")
    expect_equal(nrow(.noIni()$iniDf), 0L)
  })

  test_that("ini() in a function called through a pipe does not loop (#2703)", {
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
  })

  test_that("a lost on.exit() handler does not leak the ini() stash (#2786)", {
    .tok <- function(callers) {
      .t <- new.env(parent = emptyenv())
      .t$callers <- callers
      .t
    }
    .dead <- (function() environment())()
    expect_true(.rxIniOrphaned(.tok(list(.dead))))
    # a live ancestor does not keep a stash whose caller is gone (#2800)
    expect_true(.rxIniOrphaned(.tok(list(.dead, environment()))))
    expect_false(.rxIniOrphaned(.tok(list(environment()))))
    expect_false(.rxIniOrphaned(.tok(list())))
    # user code replaces the handler: the stash survives the handler ...
    .replaced <- function() {
      ini({
        tv <- 1
      })
      on.exit(NULL, add = FALSE)
      invisible()
    }
    .replaced()
    .t <- .rxState$lastIniToken
    expect_false(is.null(.t))
    # ... but its calling function is gone, which model() now detects
    expect_true(.rxIniOrphaned(.tok(.t$callers[1L])))
    # model() drops an orphaned stash
    .t$callers <- .t$callers[1L]
    expect_true(.rxIniDropOrphaned())
    expect_null(.rxState$lastIniToken)
    expect_null(.rxState$lastIni)
    # a live caller still hands its ini() to a helper's model()
    .helperModel <- function() {
      model({
        a <- tv
      })
    }
    .live <- function() {
      ini({
        tv <- 1
      })
      .helperModel()
    }
    expect_equal(.live()$iniDf$name, "tv")
    # a helper that returned normally hands the stash to its callers
    .t3 <- new.env(parent = emptyenv())
    .t3$callers <- list(environment())
    .rxState$lastIniToken <- .t3
    .rxIniDropOnError(1, .t3, list())
    .rxState$lastIniToken <- NULL
    expect_equal(length(.t3$callers), 0L)
    expect_false(.rxIniOrphaned(.t3))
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
})
