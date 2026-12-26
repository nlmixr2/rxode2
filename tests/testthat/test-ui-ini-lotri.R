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

  test_that("an ini() a function returns without model() is dropped (#2785)", {
    .noIni <- function() {
      model({
        b <- 1
      })
    }
    # a function that runs ini() and returns something else abandons it
    .iniOnly <- function() {
      ini({
        tka <- 0.45
      })
      1
    }
    expect_equal(.iniOnly(), 1)
    expect_equal(nrow(.noIni()$iniDf), 0L)
    # so does a function that calls a helper running ini() and returns
    .helper <- function() {
      ini({
        tka <- 0.45
      })
    }
    .callsHelper <- function() {
      .helper()
      2
    }
    expect_equal(.callsHelper(), 2)
    expect_equal(nrow(.noIni()$iniDf), 0L)
    # an ini() helper and a model() helper of the same function still pair up
    .modelHelper <- function() {
      model({
        ka <- exp(tka)
      })
    }
    .bothHelpers <- function() {
      .helper()
      .modelHelper()
    }
    expect_equal(.bothHelpers()$iniDf$name, "tka")
    # a helper returning its ini() through another helper keeps it
    .helper2 <- function() {
      .helper()
    }
    .withHelper2 <- function() {
      .helper2()
      model({
        ka <- exp(tka)
      })
    }
    expect_equal(.withHelper2()$iniDf$name, "tka")
    expect_equal(nrow(.noIni()$iniDf), 0L)
  })
})
