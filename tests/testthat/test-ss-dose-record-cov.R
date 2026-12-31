rxTest({
  .ev <- function(time, amt = 0, rate = 0, ss = 0, ii = 0, cmt = "central", evid = as.integer(amt != 0), wt = 70) {
    data.frame(id = 1, time, evid, amt, rate, ss, ii, cmt, wt)
  }
  .obs <- .ev(c(1, 5, 11))
  .solve <- function(model, data, ...) {
    rxSolve(
      model,
      data,
      returnType = "data.frame",
      atol = 1e-12,
      rtol = 1e-12,
      ssAtol = 1e-11,
      ssRtol = 1e-11,
      maxSS = 20000,
      ...
    )
  }

  test_that("a steady state reads the covariates of its dose's own record", {
    ode <- rxode2({
      cl <- exp(-0.1 + 0.75 * log(wt / 70))
      v <- exp(2.3 + 0.9 * log(wt / 70))
      d/dt(central) <- -cl / v * central
      cp <- central / v
    })
    k <- function(w) exp(-0.1 + 0.75 * log(w / 70)) / exp(2.3 + 0.9 * log(w / 70))
    t <- c(1.5, 3, 8)
    # rate 40 for 2.5 h every 12 h, the trough with the dose record's weight
    trough <- 40 / k(90) * (1 - exp(-k(90) * 2.5)) * exp(-k(90) * 9.5) / (1 - exp(-12 * k(90)))
    a <- trough *
      exp(-k(55) * t) +
      40 / k(55) * ifelse(t <= 2.5, 1 - exp(-k(55) * t), (1 - exp(-k(55) * 2.5)) * exp(-k(55) * (t - 2.5)))
    cp <- a / exp(2.3 + 0.9 * log(55 / 70))
    d <- rbind(.ev(6, 100, 40, 1, 12, wt = 90), .ev(c(6, 7.5, 9, 14), evid = c(2, 0, 0, 0), wt = 55))
    for (i in c("locf", "nocb", "midpoint")) {
      x <- .solve(ode, d, covsInterpolation = i)
      expect_equal(x$cp[x$time > 6], cp, tolerance = 1e-6, info = i)
    }
  })

  test_that("x(0) at a steady-state record reads that record's covariates", {
    m <- rxode2({
      d/dt(central) <- -0.1 * central
      d/dt(b) <- 0
      b(0) <- wt
    })
    d <- rbind(.ev(0, evid = 0, wt = 55), .ev(6, 100, 0, 1, 12, wt = 90), .ev(c(7, 9), wt = 55))
    for (r in c(TRUE, FALSE)) {
      for (rate in c(0, 40)) {
        d$rate <- ifelse(d$amt > 0, rate, 0)
        d$ss <- ifelse(d$amt > 0, 1, 0)
        x <- .solve(m, d, ssReset = r)
        expect_equal(x$b, c(55, 90, 90), info = paste(r, rate))
        # ss = 2 adds its steady state to what was there
        d$ss <- ifelse(d$amt > 0, 2, 0)
        x <- .solve(m, d, ssReset = r)
        expect_equal(x$b, c(55, 145, 145), info = paste(r, rate))
      }
    }
  })

  test_that("a pushed steady-state dose solves as the same dose written at a record", {
    pk <- "cl <- wt / 70\nv <- 10\nd/dt(central) <- -cl / v * central\ncp <- central / v"
    m <- rxode2(pk)
    push <- rxode2(paste0(pk, "\nif (t < 1e-8) evid_(6, 1, 0, 1, 5, 0, 0, 1)"))
    obs <- data.frame(
      id = 1,
      time = c(0, 6, 7, 9, 20),
      evid = 0,
      amt = 0,
      rate = 0,
      ss = 0,
      ii = 0,
      cmt = 1,
      wt = c(55, 90, 55, 55, 70)
    )
    dose <- obs[2, ]
    dose$evid <- 1
    dose$rate <- 5
    dose$ss <- 1
    d <- rbind(obs[1:2, ], dose, obs[3:5, ])
    for (i in c("locf", "nocb", "linear", "midpoint")) {
      a <- .solve(push, obs, covsInterpolation = i)
      b <- .solve(m, d, covsInterpolation = i, addDosing = FALSE)
      expect_equal(a$cp[a$time > 6], b$cp[b$time > 6], tolerance = 1e-8, info = i)
    }
  })
})
