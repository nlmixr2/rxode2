rxTest({
  tol <- list(atol = 1e-12, rtol = 1e-12)
  .solve <- function(model, p, d, ...) do.call(rxSolve, c(list(model, p, d, ...), tol))
  .ev <- function(TIME, EVID, AMT, RATE, X) {
    data.frame(ID = 1, TIME = TIME, EVID = EVID, AMT = AMT, RATE = RATE, X = X)
  }
  .check <- function(txt, p, d, ...) {
    m <- rxode2(txt)
    s <- rxode2(txt, calcSens = names(p))
    plain <- .solve(m, p, d, ...)
    sens <- .solve(s, p, d, ...)
    expect_equal(sens$central, plain$central, tolerance = 1e-8)
    for (n in names(p)) {
      h <- 1e-5
      up <- dn <- p
      up[n] <- p[n] + h
      dn[n] <- p[n] - h
      fd <- (.solve(m, up, d, ...)$central - .solve(m, dn, d, ...)$central) / (2 * h)
      expect_equal(sens[[paste0("rx__sens_central_BY_", n, "__")]], fd, tolerance = 1e-5)
    }
  }
  kel <- "cp <- central/10; d/dt(central) <- -0.05*central;"
  rate <- paste("rate(central) <- tr*50/X;", kel)
  dur <- paste("dur(central) <- td*X;", kel)
  fl <- "f(central) <- exp(tf); alag(central) <- tl;"
  d1 <- .ev(c(0, 1, 2, 3, 6), c(1, 0, 0, 0, 0), c(100, 0, 0, 0, 0), c(-1, 0, 0, 0, 0), c(4, 2, 1, 1.5, 1))
  d2 <- d1
  d2$RATE <- c(-2, 0, 0, 0, 0)
  two <- .ev(
    c(0, 0.7, 1, 2, 3, 4.2, 8),
    c(1, 1, 0, 0, 0, 0, 0),
    c(100, 80, 0, 0, 0, 0, 0),
    c(-1, -1, 0, 0, 0, 0, 0),
    c(4, 3, 2, 1.5, 2.9, 1, 1)
  )
  two2 <- two
  two2$RATE <- c(-2, -2, 0, 0, 0, 0, 0)
  cut <- d2
  cut$X <- c(4, 4, 1, 1, 1)

  for (nonmem in c(FALSE, TRUE)) {
    test_that(paste("event sensitivities follow a re-read modeled rate() / dur(), nonmem =", nonmem), {
      .check(rate, c(tr = 1), d1, nonmem = nonmem)
      .check(dur, c(td = 1.3), d2, nonmem = nonmem)
      .check(paste(rate, fl), c(tr = 1, tf = 0.1, tl = 0.4), d1, nonmem = nonmem)
      .check(paste(dur, fl), c(td = 1.3, tf = 0.1, tl = 0.4), d2, nonmem = nonmem)
      # several running infusions
      .check(rate, c(tr = 0.8), two, nonmem = nonmem)
      .check(dur, c(td = 1.1), two2, nonmem = nonmem)
      # a new duration that ends the infusion now
      .check(dur, c(td = 1.3), cut, nonmem = nonmem)
      # a rate that reads the state, or the time
      .check(paste("rate(central) <- tr*(30+0.2*central);", kel), c(tr = 1), d1, nonmem = nonmem)
      .check(paste("rate(central) <- tr*(30+5*t);", kel), c(tr = 1), d1, nonmem = nonmem)
    })
  }

  # second and third order against central differences of the order below
  .checkHigh <- function(txt, p, d, ...) {
    n <- names(p)
    s <- rxode2(txt, calcSens = n, calcSens2 = n, calcSens3 = n)
    sens <- .solve(s, p, d, ...)
    for (r in n) {
      h <- 1e-5
      up <- dn <- p
      up[r] <- p[r] + h
      dn[r] <- p[r] - h
      u <- .solve(s, up, d, ...)
      v <- .solve(s, dn, d, ...)
      for (q in n) {
        low <- paste0("rx__sens_central_BY_", q, "__")
        high <- paste0("rx__sens_central_BY_", q, "_BY_", r, "__")
        expect_equal(sens[[high]], (u[[low]] - v[[low]]) / (2 * h), tolerance = 1e-5)
        for (q2 in n) {
          low <- paste0("rx__sens_central_BY_", q2, "_BY_", q, "__")
          high <- paste0("rx__sens_central_BY_", q2, "_BY_", q, "_BY_", r, "__")
          expect_equal(sens[[high]], (u[[low]] - v[[low]]) / (2 * h), tolerance = 1e-4)
        }
      }
    }
  }

  for (nonmem in c(FALSE, TRUE)) {
    test_that(paste("second and third order follow a re-read modeled rate() / dur(), nonmem =", nonmem), {
      rate2 <- paste("rate(central) <- tr*tr*50/X;", kel)
      dur2 <- paste("dur(central) <- td*td*X;", kel)
      for (x in list(d1$X, c(4, 2, 2, 2, 2), rep(3.1, 5))) {
        d <- d1
        d$X <- x
        .checkHigh(rate2, c(tr = 1), d, nonmem = nonmem)
        d$RATE <- c(-2, 0, 0, 0, 0)
        .checkHigh(dur2, c(td = 1.1), d, nonmem = nonmem)
      }
      .checkHigh(paste(rate2, fl), c(tr = 1, tf = 0.1, tl = 0.4), d1, nonmem = nonmem)
      .checkHigh(paste(dur2, fl), c(td = 1.1, tf = 0.1, tl = 0.4), d2, nonmem = nonmem)
      .checkHigh(rate2, c(tr = 0.8), two, nonmem = nonmem)
      .checkHigh(dur2, c(td = 1.05), two2, nonmem = nonmem)
      .checkHigh(paste("rate(central) <- tr*tr*(30+0.2*central);", kel), c(tr = 1), d1, nonmem = nonmem)
      # only the second derivative changes
      .checkHigh(paste("rate(central) <- 50+(tr-1)*(tr-1)*X*10;", kel), c(tr = 1), d1, nonmem = nonmem)
    })
  }

  test_that("a re-read at a lagged dose reads the state with its total derivatives", {
    sr <- paste("rate(central) <- tr*(30+0.2*central)/X; alag(central) <- tl;", kel)
    sd <- paste("dur(central) <- td*(3+0.02*central)*X/3; alag(central) <- tl;", kel)
    bolus <- .ev(
      c(0, 0.5, 1, 2, 3, 6),
      c(1, 1, 0, 0, 0, 0),
      c(50, 100, 0, 0, 0, 0),
      c(0, -1, 0, 0, 0, 0),
      c(4, 4, 2, 1, 1.5, 1)
    )
    for (nonmem in c(FALSE, TRUE)) {
      .check(sr, c(tr = 1, tl = 0.4), d1, nonmem = nonmem)
      .checkHigh(sr, c(tr = 1, tl = 0.4), d1, nonmem = nonmem)
      .check(sd, c(td = 1, tl = 0.4), d2, nonmem = nonmem)
      .checkHigh(sd, c(td = 1, tl = 0.4), d2, nonmem = nonmem)
      .check(sr, c(tr = 1, tl = 0.4), bolus, nonmem = nonmem)
      .checkHigh(sr, c(tr = 1, tl = 0.4), bolus, nonmem = nonmem)
    }
  })

  test_that("a first re-read after another record reads f() as the infusion's start did", {
    ft <- paste("f(central) <- exp(tf)*(1+0.1*t); alag(central) <- tl;", rate)
    fx <- paste("f(central) <- exp(tf)*X/4; alag(central) <- tl;", rate)
    bolus <- .ev(
      c(0, 0.5, 1, 2, 3, 6),
      c(1, 1, 0, 0, 0, 0),
      c(100, 10, 0, 0, 0, 0),
      c(-1, 0, 0, 0, 0, 0),
      c(4, 4, 2, 1, 1, 1)
    )
    p <- c(tr = 1, tf = 0.1, tl = 0.4)
    for (nonmem in c(FALSE, TRUE)) {
      .check(ft, p, bolus, nonmem = nonmem)
      .checkHigh(ft, p, bolus, nonmem = nonmem)
      .check(fx, p, bolus, nonmem = nonmem, covsInterpolation = "linear")
    }
  })

  test_that("a re-read keeps the deferred jumps of another dose", {
    two4 <- paste(
      "d/dt(depot) <- -0.5*depot; d/dt(central) <- 0.5*depot - 0.05*central;",
      "alag(depot) <- tl; alag(central) <- tl; rate(central) <- tr*50/X;"
    )
    d <- .ev(
      c(0, 0, 1, 2, 6),
      c(1, 1, 0, 0, 0),
      c(100, 100, 0, 0, 0),
      c(0, -1, 0, 0, 0),
      c(4, 4, 2, 1, 1)
    )
    d$CMT <- c("depot", "central", "central", "central", "central")
    for (nonmem in c(FALSE, TRUE)) {
      .checkHigh(two4, c(tr = 1, tl = 0.4), d, nonmem = nonmem)
    }
  })

  test_that("a re-read at a dose record with alag() = 0 does not move with its lag", {
    n <- c("tr", "tl", "tz")
    two4 <- paste(
      "d/dt(depot) <- -0.5*depot; d/dt(central) <- 0.5*depot - 0.05*central;",
      "alag(depot) <- tz; alag(central) <- tl; rate(central) <- tr*50/X;"
    )
    s <- rxode2(two4, calcSens = n, calcSens2 = n, calcSens3 = n)
    d <- .ev(
      c(0, 1, 2, 3, 6),
      c(1, 1, 0, 0, 0),
      c(100, 50, 0, 0, 0),
      c(-1, 0, 0, 0, 0),
      c(4, 2, 1, 1, 1)
    )
    d$CMT <- c("central", "depot", "central", "central", "central")
    p <- c(tr = 1, tl = 0.4, tz = 0)
    for (nonmem in c(FALSE, TRUE)) {
      sens <- .solve(s, p, d, nonmem = nonmem)
      # tr and tl against central differences at alag(depot) = 0
      for (v in c("tr", "tl")) {
        up <- dn <- p
        up[v] <- p[v] + 1e-5
        dn[v] <- p[v] - 1e-5
        fd <- (.solve(s, up, d, nonmem = nonmem)$central - .solve(s, dn, d, nonmem = nonmem)$central) / 2e-5
        expect_equal(sens[[paste0("rx__sens_central_BY_", v, "__")]], fd, tolerance = 1e-5)
      }
      # tz from above: a negative lag does not exist
      above <- .solve(s, c(tr = 1, tl = 0.4, tz = 1e-7), d, nonmem = nonmem)
      expect_equal(
        sens$rx__sens_central_BY_tz__[sens$time > 1.5],
        above$rx__sens_central_BY_tz__[above$time > 1.5],
        tolerance = 1e-5
      )
    }
  })

  test_that("a rate() of the time is re-read without any covariate", {
    d <- d1
    d$X <- NULL
    for (r in c("tr*(30+5*t)", "tr*(30+5*time)")) {
      .check(paste0("rate(central) <- ", r, "; ", kel), c(tr = 1), d)
    }
  })

  test_that("rateAtDoseTime / durAtDoseTime = TRUE keep the sensitivities of the dose's rate", {
    s <- rxode2(rate, calcSens = "tr")
    d <- d1
    d$X <- 4
    expect_equal(
      .solve(s, c(tr = 1), d1, rateAtDoseTime = TRUE)$rx__sens_central_BY_tr__,
      .solve(s, c(tr = 1), d, rateAtDoseTime = TRUE)$rx__sens_central_BY_tr__
    )
  })

  test_that("a steady-state infusion stops the solve only when its rate changes while it runs", {
    s <- rxode2(rate, calcSens = "tr", calcSens2 = "tr")
    ss <- .ev(c(0, 1, 2, 3, 6), c(1, 0, 0, 0, 0), c(50, 0, 0, 0, 0), c(-1, 0, 0, 0, 0), 4)
    ss$SS <- c(1, 0, 0, 0, 0)
    ss$II <- c(24, 0, 0, 0, 0)
    change <- ss
    change$X <- c(4, 2, 1, 1, 1)
    # the next record, read with nonmem = TRUE, is after the infusion ends
    late <- .ev(c(0, 8, 12), c(1, 0, 0), c(100, 0, 0), c(-1, 0, 0), c(4, 2, 2))
    late$SS <- c(1, 0, 0)
    late$II <- c(24, 0, 0)
    # a reset ends the infusion before the covariate changes
    reset <- .ev(c(0, 1, 1, 2, 3), c(1, 3, 1, 0, 0), c(100, 0, 10, 0, 0), c(-1, 0, 0, 0, 0), c(4, 4, 4, 2, 2))
    reset$SS <- c(1, 0, 0, 0, 0)
    reset$II <- c(24, 0, 0, 0, 0)
    for (method in c("liblsoda", "lsoda", "dop853", "dop5", "ros4", "bs")) {
      expect_error(rxSolve(s, c(tr = 1), ss, method = method), NA)
      expect_error(rxSolve(s, c(tr = 1), change, method = method))
      expect_error(rxSolve(s, c(tr = 1), late, method = method, nonmem = TRUE))
      expect_error(rxSolve(s, c(tr = 1), reset, method = method), NA)
    }
    # dense output integrates across observations
    expect_error(rxSolve(s, c(tr = 1), change, method = "dop853", dense = TRUE))
  })
})
rxTest({
  test_that("a steady-state modeled infusion that a later ss = 1 dose cancelled is not read again", {
    .e <- data.frame(time = c(0, 1, 2, 3, 5, 7), evid = c(1, 0, 1, 0, 0, 0), amt = c(60, 0, 30, 0, 0, 0))
    .e$rate <- c(-1, 0, 0, 0, 0, 0)
    .e$ii <- c(12, 0, 12, 0, 0, 0)
    .e$ss <- c(1, 0, 1, 0, 0, 0)
    .e$wt <- c(1, 1, 1, 0, 0, 0)
    .m <- rxode2("rate(A) = 10*wt*exp(0.1*k)\nd/dt(A) = -exp(k)*A", calcSens = "k")
    .s <- function(...) suppressWarnings(rxSolve(.m, c(k = -1), .e, returnType = "data.frame", ...))
    expect_equal(.s(rateAtDoseTime = FALSE), .s(rateAtDoseTime = TRUE))
  })
})
