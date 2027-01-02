rxTest({
  # Event sensitivities of a lagged modeled rate()/dur() start reading tad0():
  # its tables read the dose history the solve read (#2630)
  .cs <- names(.mstP0)

  test_that("a lagged modeled start reads tad0() as the unlagged one does: third order", {
    for (.c in list(
      .mstLines[[1]],
      .mstLines[[2]],
      c("f(depot) <- exp(eta_f + 0.004*tad0())\ndur(depot) <- exp(tka) + 1", -2)
    )) {
      .r <- as.numeric(.c[2])
      .mk <- function(lag) {
        rxode2(.mstTxt(.c[1], lag), calcSens = .cs, calcSens2 = .cs, calcSens3 = .cs)
      }
      .a <- .mstSolve(.mk(0), .mstEv(.r, n = 10))
      .b <- .mstSolve(.mk(0.3), .mstEv(.r, 0.3, n = 10))
      for (.n in setdiff(names(.a), c("time", "ka"))) {
        expect_equal(.b[[.n]], .a[[.n]], tolerance = 1e-6, label = paste(.c[1], .n))
      }
    }
  })

  test_that("lagged modeled start reading tad0(): sensitivities match central differences", {
    # the sensitivities keep the rate read at the start, as these controls do
    .solveS <- function(m, ev, p = .mstP0) {
      .mstSolve(m, ev, p, durAtDoseTime = TRUE, rateAtDoseTime = TRUE)
    }
    # the first dose's tafd0() is 0 at its start too
    for (.c in c(.mstLines, list(c("dur(depot) <- exp(eta_f)*(2 + tafd0()/100)", -2)))) {
      .ev <- .mstEv(as.numeric(.c[2]), 0.3)
      .m <- rxode2(.mstTxt(.c[1], 0.3))
      .s <- .solveS(rxode2(.mstTxt(.c[1], 0.3), calcSens = .cs), .ev)
      for (.n in .cs) {
        .err <- .mstCdErr(.s, function(p) .solveS(.m, .ev, p), .mstP0, .n)
        expect_lt(.err, 1e-5, label = paste(.c[1], .n))
      }
    }
  })

  test_that("a parameter-dependent lag: sensitivities of a dur() reading tad0()", {
    .t <- paste0(
      "ka <- exp(tka)\nalag(depot) <- exp(tlag)\n",
      "dur(depot) <- exp(eta_f + 0.04*tad0())\n",
      "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    )
    .p <- c(.mstP0, tlag = log(0.3))
    .ev <- .mstEv(-2, n = 10)
    .sv <- function(m, p) .mstSolve(m, .ev, p, durAtDoseTime = TRUE)
    .m <- rxode2(.t)
    .s <- .sv(rxode2(.t, calcSens = names(.p)), .p)
    for (.n in names(.p)) {
      expect_lt(.mstCdErr(.s, function(p) .sv(.m, p), .p, .n), 1e-5, label = .n)
    }
  })
})
