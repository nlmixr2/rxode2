rxTest({
  test_that("event sensitivities compile when f() reads delay() (#2765)", {
    .mod <- "y(0)<-10\nd/dt(y) <- -k*y\nd/dt(y2) <- 0\nf(y2) <- p*delay(y, 2)"
    expect_warning(
      .m <- rxode2(.mod, calcSens = c("p", "k"), calcJac = TRUE),
      "treat delay\\(\\) in f"
    )
    .ev <- et(amt = 3, time = 5, cmt = "y2") |> et(c(4, 6, 8))
    .pars <- c(k = 0.2, p = 0.5)
    .s <- rxSolve(.m, .pars, .ev, method = "dop853", atol = 1e-12, rtol = 1e-12)
    .fd <- function(.nm, .h = 1e-6) {
      .up <- .pars
      .dn <- .pars
      .up[.nm] <- .up[.nm] + .h
      .dn[.nm] <- .dn[.nm] - .h
      .f <- function(.p) {
        .m0 <- rxode2(.mod)
        rxSolve(.m0, .p, .ev, method = "dop853", atol = 1e-12, rtol = 1e-12)$y2
      }
      (.f(.up) - .f(.dn)) / (2 * .h)
    }
    expect_equal(.s$rx__sens_y2_BY_p__, .fd("p"), tolerance = 1e-5)
    # y(t_dose - 2) * amt for the dose at t = 5
    expect_equal(.s$rx__sens_y2_BY_p__[.s$time >= 5], rep(3 * 10 * exp(-0.2 * 3), 2), tolerance = 1e-6)
  })
})

test_that(".rxEventSensDelayC rewrites nested delay() calls (#2765)", {
  .sc <- c(y = 1L, z = 2L)
  expect_equal(
    .rxEventSensDelayC("a+delay(y, delay(z, 1)+f(2))", .sc),
    "a+_rxDelay(_ind, 0, t, (double)(_rxDelay(_ind, 1, t, (double)(1))+f(2)))"
  )
  expect_equal(.rxEventSensDelayC("delay(w, 1)", .sc), "delay(w, 1)")
})
