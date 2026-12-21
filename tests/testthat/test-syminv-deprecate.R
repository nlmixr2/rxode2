rxTest({
  .resetWarned <- function() {
    assign("warned", character(), envir = .rxSymInvEnv)
  }
  .oldWarned <- .rxSymInvEnv$warned

  test_that("the Omega^-1 handle warns once per function and says it is deprecated", {
    .resetWarned()
    expect_warning(rxSymInvCholN(), "'rxSymInvCholN\\(\\)' is deprecated")
    expect_no_warning(rxSymInvCholN())

    expect_warning(rxBlockZeros(diag(2), 1L), "'rxBlockZeros\\(\\)' is deprecated")
    expect_no_warning(rxBlockZeros(diag(2), 1L))

    .m <- matrix(c(1, 0.5, 0.5, 1), 2)
    expect_warning(
      suppressMessages(.x <- rxSymInvCholCreate(.m, create.env = FALSE)),
      "'rxSymInvCholCreate\\(\\)' is deprecated"
    )
    expect_no_warning(suppressMessages(rxSymInvCholCreate(.m, create.env = FALSE)))

    .resetWarned()
    expect_warning(rxSymInvChol(.x, .x$ini, "omegaInv"), "'rxSymInvChol\\(\\)' is deprecated")
    expect_no_warning(rxSymInvChol(.x, .x$ini, "omegaInv"))
    expect_equal(dim(rxSymInvChol(.x, .x$ini, "omegaInv")), c(2L, 2L))
  })

  test_that("one call warns once: nested deprecated calls and $ access stay silent", {
    .resetWarned()
    .m <- lotri::lotri(a + b ~ c(1, 0.5, 1), c ~ 2)
    .w <- character()
    .e <- withCallingHandlers(
      suppressMessages(rxSymInvCholCreate(.m)),
      warning = function(w) {
        .w <<- c(.w, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    expect_length(.w, 1L)
    expect_match(.w, "'rxSymInvCholCreate\\(\\)' is deprecated")
    expect_no_warning(.e$omegaInv)
    expect_no_warning(.e$d.omegaInv)
    expect_false("rxSymInvChol" %in% .rxSymInvEnv$warned)
  })

  test_that("rxSymInvChol(matrix) warns once, not again for the rxSymInvCholCreate() it calls", {
    .resetWarned()
    .w <- character()
    withCallingHandlers(
      suppressMessages(rxSymInvChol(lotri::lotri(a + b ~ c(1, 0.5, 1)))),
      warning = function(w) {
        .w <<- c(.w, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    expect_length(.w, 1L)
    expect_match(.w, "'rxSymInvChol\\(\\)' is deprecated")
    expect_false("rxSymInvCholCreate" %in% .rxSymInvEnv$warned)
  })

  test_that("calls from the nlmixr2est namespace do not warn", {
    .resetWarned()
    .ns <- new.env(parent = globalenv())
    .ns$.__NAMESPACE__. <- new.env(parent = baseenv())
    .ns$.__NAMESPACE__.$spec <- c(name = "nlmixr2est", version = "0.0.0")
    expect_equal(environmentName(topenv(.ns)), "nlmixr2est")
    .ns$f <- function() rxSymInvCholN()
    environment(.ns$f) <- .ns
    expect_no_warning(.ns$f())
    # nlmixr2est's C++ calls through an Rcpp Function, which evaluates in the global env
    .ns$g <- function() eval(quote(rxSymInvCholN()), globalenv())
    environment(.ns$g) <- .ns
    expect_no_warning(.ns$g())
    expect_false("rxSymInvCholN" %in% .rxSymInvEnv$warned)
    expect_warning(eval(quote(rxSymInvCholN()), globalenv()), "'rxSymInvCholN\\(\\)' is deprecated")
  })

  test_that("rxInv() is not deprecated", {
    .resetWarned()
    expect_no_warning(rxInv(matrix(c(2, 1, 1, 2), 2)))
  })
  assign("warned", .oldWarned, envir = .rxSymInvEnv)
})
