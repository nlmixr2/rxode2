rxTest({
  # Event ("jump") sensitivity tests ported from the cOde package
  # (dkaschek/cOde: tests/testthat/test-saltation-root-events.R and
  # test-sensitivitiesSymb.R, 2026).  cOde fixed its event sensitivities for
  # right-hand sides that are nonlinear in the states: the event-time jump is
  # the saltation f(x-) - f(x+), not its linearization J*(x- - x+).  rxode2 has
  # no root-triggered events, so the event time here is a parameter-dependent
  # alag() instead of a root.

  # dx/dt = -k*x^2*t with an event at tau = alag that adds v, replaces by v or
  # multiplies by v (v enters as the bioavailability of a unit amount).  x(t)
  # has a closed form, so every 1st- and 2nd-order sensitivity is checked
  # against its symbolic derivative -- no finite differences.
  .closedForm <- function(method) {
    .xm <- quote(2 * x0 / (k * tau^2 * x0 + 2))
    .post <- switch(method, add = bquote(.(.xm) + v), replace = quote(v), multiply = bquote(.(.xm) * v))
    list(
      pre = quote(2 * x0 / (k * t^2 * x0 + 2)),
      post = bquote(1 / (k * (t^2 - tau^2) / 2 + 1 / .(.post)))
    )
  }

  .saltPars <- c("x0", "k", "v", "tau")
  .saltMod <- function() {
    rxode2("
      x(0) <- x0
      alag(x) <- tau
      f(x) <- v
      d/dt(x) <- -k * x^2 * t
    ", calcSens = .saltPars, calcSens2 = .saltPars, eventSens = "jump")
  }

  test_that("jump sensitivities match the closed form through a nonlinear event (1st and 2nd order)", {
    m <- .saltMod()
    p <- c(x0 = 1, k = 1, v = 1.5, tau = 1.3)
    for (.method in c("add", "replace", "multiply")) {
      .evid <- c(add = 1L, replace = 5L, multiply = 6L)[[.method]]
      e <- et(amt = 1, cmt = "x", evid = .evid) |> et(seq(0.05, 4, by = 0.1))
      s <- rxSolve(m, e, p, atol = 1e-12, rtol = 1e-12)
      .cf <- .closedForm(.method)
      .env <- c(as.list(p), list(t = s$time))
      .pw <- function(a, b) {
        .v <- ifelse(s$time < p[["tau"]], eval(a, .env), eval(b, .env))
        rep_len(.v, length(s$time))
      }
      expect_equal(s$x, .pw(.cf$pre, .cf$post), tolerance = 1e-8, label = paste(.method, "x"))
      for (.a in .saltPars) {
        expect_equal(
          s[[paste0("rx__sens_x_BY_", .a, "__")]],
          .pw(D(.cf$pre, .a), D(.cf$post, .a)),
          tolerance = 1e-8,
          label = paste(.method, "dx/d", .a)
        )
        for (.b in .saltPars) {
          expect_equal(
            s[[paste0("rx__sens_x_BY_", .a, "_BY_", .b, "__")]],
            .pw(D(D(.cf$pre, .a), .b), D(D(.cf$post, .a), .b)),
            tolerance = 1e-7,
            label = paste(.method, "d2x/d", .a, "d", .b)
          )
        }
      }
    }
  })

  test_that("additive-bolus lag jump is the exact saltation for Michaelis-Menten elimination", {
    # f is nonlinear in the dosed state: the linearized jump -J(x-)*delta is
    # off by (km + dose)/km here.
    ode <- "
      alag(central) <- exp(tlag)
      vm <- exp(tvm)
      km <- exp(tkm)
      d/dt(central) = -vm*central/(km+central)
    "
    pars <- c(tvm = log(2), tkm = log(5), tlag = log(0.5))
    e <- et(amt = 10, cmt = "central") |> et(seq(0.55, 8, by = 0.5))
    mj <- rxode2(ode, calcSens = c("tlag", "tvm"), eventSens = "jump")
    mf <- rxode2(ode, eventSens = "fd")
    sj <- rxSolve(mj, e, pars, atol = 1e-12, rtol = 1e-12)
    .fd <- function(a, h = 1e-6) {
      pp <- pars
      pp[a] <- pp[a] + h
      pm <- pars
      pm[a] <- pm[a] - h
      (rxSolve(mf, e, pp, atol = 1e-12, rtol = 1e-12)$central -
        rxSolve(mf, e, pm, atol = 1e-12, rtol = 1e-12)$central) /
        (2 * h)
    }
    expect_equal(sj$rx__sens_central_BY_tlag__, .fd("tlag"), tolerance = 1e-6)
    expect_equal(sj$rx__sens_central_BY_tvm__, .fd("tvm"), tolerance = 1e-6)
  })

  test_that("matExp() replace/multiply jump sensitivities match the ODE model (1st and 2nd order)", {
    ode <- "
      alag(depot) <- exp(tlag)
      f(depot)    <- expit(tf)
      d/dt(depot)   = -ka * depot
      d/dt(central) =  ka * depot - cl/v * central
    "
    sp <- c("tlag", "tf", "ka")
    pars <- c(ka = 0.5, cl = 0.2, v = 10, tlag = log(0.5), tf = qlogis(0.7))
    mexp <- rxode2(rxSensMatExp(ode, calcSens = sp, calcSens2 = sp))
    # indLin=TRUE used to expand the sensitivities twice and crash.
    mil <- rxode2(ode, calcSens = sp, calcSens2 = sp, indLin = TRUE, eventSens = "jump")
    expect_false(any(grepl("rx__sens_rx__sens", rxModelVars(mil)$state)))
    mc <- rxode2(paste0("cl2 <- cl/v\n", ode), calcSens = sp, indLin = TRUE, collapseModel = TRUE)
    expect_false("cl2" %in% rxModelVars(mc)$lhs)
    mode <- rxode2(ode, calcSens = sp, calcSens2 = sp, eventSens = "jump")
    for (.evid in c(5L, 6L)) {
      e <- et(amt = 50, cmt = "depot") |>
        et(amt = 2, cmt = "depot", time = 1.2, evid = .evid) |>
        et(seq(0.55, 10, by = 0.5))
      a <- rxSolve(mexp, e, pars, method = "indLin", atol = 1e-12, rtol = 1e-12)
      il <- rxSolve(mil, e, pars, atol = 1e-12, rtol = 1e-12)
      b <- rxSolve(mode, e, pars, atol = 1e-12, rtol = 1e-12)
      for (.n in grep("^rx__sens_central_BY_", names(b), value = TRUE)) {
        expect_equal(a[[.n]], b[[.n]], tolerance = 1e-8, label = paste(.evid, .n))
        expect_equal(il[[.n]], b[[.n]], tolerance = 1e-8, label = paste("indLin", .evid, .n))
      }
    }
  })

  test_that("jump sensitivities are the default for a model with sensitivities", {
    ode <- "
      alag(central) <- exp(tlag)
      d/dt(central) = -k*central
    "
    m <- rxode2(ode, calcSens = c("tlag", "k"))
    expect_equal(m$eventSens, "jump")
    expect_false(is.null(m$eventSensInfo))
    mf <- rxode2(ode, calcSens = c("tlag", "k"), eventSens = "fd")
    expect_null(mf$eventSensInfo)
    pars <- c(k = 0.3, tlag = log(0.5))
    e <- et(amt = 10, cmt = "central") |> et(seq(0.55, 8, by = 0.5))
    s <- rxSolve(m, e, pars)
    .ex <- with(as.list(pars), 10 * k * exp(tlag) * exp(-k * (s$time - exp(tlag))))
    expect_equal(s$rx__sens_central_BY_tlag__, .ex, tolerance = 1e-5)
  })

  test_that("a state-dependent alag() has its jump, from the sensitivities at the time the lag was read", {
    m <- rxode2("
      d/dt(y) <- -ky * y
      alag(x) <- tau * (1 + y)
      d/dt(x) <- -k * x
    ", calcSens = c("ky", "k", "tau"), eventSens = "jump")
    expect_equal(m$eventSens, "jump")
    e <- et(amt = 1, cmt = "y") |>
      et(amt = 10, cmt = "x", time = 2) |>
      et(c(1, 3.3, 5, 8))
    p <- c(ky = 0.3, k = 0.2, tau = 0.5)
    solve <- function(p) rxSolve(m, p, e, method = "dop853", atol = 1e-12, rtol = 1e-12)
    s <- solve(p)
    for (q in names(p)) {
      hi <- lo <- p
      hi[q] <- hi[q] + 1e-5
      lo[q] <- lo[q] - 1e-5
      expect_equal(
        s[[paste0("rx__sens_x_BY_", q, "__")]],
        (solve(hi)$x - solve(lo)$x) / 2e-5,
        tolerance = 1e-6,
        info = q
      )
    }
    m2 <- rxode2("
      d/dt(y) <- -ky * y
      alag(x) <- tau
      d/dt(x) <- -k * x
    ", calcSens = c("ky", "k", "tau"), eventSens = "jump")
    expect_equal(m2$eventSens, "jump")
  })
})
