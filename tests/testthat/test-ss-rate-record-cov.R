rxTest({
  test_that("a lagged steady-state rate()/dur() reads the dose record's covariate, not another record's at its time", {
    obs <- c(491, 494, 497, 501, 506)
    ctl <- list(
      atol = 1e-10,
      rtol = 1e-10,
      ssAtol = 1e-10,
      ssRtol = 1e-10,
      maxSS = 5000,
      covsInterpolation = "locf",
      returnType = "data.frame"
    )
    solve <- function(m, d) {
      x <- do.call(rxSolve, c(list(m, c(tr = if (d$rate[1] == -1) 100 / 3 else 3), d), ctl))
      x[x$time > 490, ]
    }
    for (kind in c("rate", "dur")) {
      txt <- paste0(kind, "(central) <- tr * wt / 90\nalag(central) <- 1.3\nd/dt(central) <- -0.1 * central")
      dose <- function(time, ss, ii) {
        data.frame(time = time, evid = 1, amt = 100, ss = ss, ii = ii, rate = if (kind == "rate") -1 else -2, wt = 90)
      }
      other <- data.frame(time = 490, evid = 2, amt = 0, ss = 0, ii = 0, rate = 0, wt = 50)
      rec <- data.frame(time = obs, evid = 0, amt = 0, ss = 0, ii = 0, rate = 0, wt = 90)
      sens <- rxode2(txt, calcSens = "tr")
      want <- solve(sens, rbind(dose(490 - 12 * (40:0), 0, 0), other, rec))
      for (ss in 1:2) {
        got <- solve(sens, rbind(dose(490, ss, 12), other, rec))
        expect_equal(got$central, want$central, tolerance = 1e-6)
        expect_equal(got$rx__sens_central_BY_tr__, want$rx__sens_central_BY_tr__, tolerance = 1e-6)
        expect_equal(solve(rxode2(txt), rbind(dose(490, ss, 12), other, rec))$central, want$central, tolerance = 1e-6)
      }
    }
  })
})
