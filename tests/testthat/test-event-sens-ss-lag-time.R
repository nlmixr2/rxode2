rxTest({
  # A classic steady-state bolus record (110: ss = 1, 120: ss = 2) that a modeled
  # alag() moves: the steady state reads its covariates at the lagged time and t
  # on its own 0..ii clock, so the lag column has to carry how the steady state
  # moves with the covariates' time, and the cycle clock (#2461).
  .rhs <- c(
    t = "d/dt(central) <- exp(tka + eka)*depot - exp(tcl)*central*(1 + 0.05*t)",
    covAdd = "d/dt(central) <- exp(tka + eka)*depot - exp(tcl)*central + 2*cv",
    covMult = "d/dt(central) <- exp(tka + eka)*depot - exp(tcl)*central*(1 + 0.4*cv)"
  )
  .mod <- function(rhs, sens) {
    .txt <- paste0(
      "param(tka, tcl, eka)\nd/dt(depot) <- -exp(tka + eka)*depot\n",
      rhs,
      "\nalag(depot) <- exp(-0.3 + eka)"
    )
    if (sens) rxode2(.txt, calcSens = "eka", eventSens = "jump") else rxode2(.txt)
  }
  .tobs <- c(7.9, 9.5, 13.2, 20.4, 29.5)
  .ev <- function(evid) {
    .e <- data.frame(
      id = 1,
      time = c(0, 6, .tobs),
      amt = c(100, 50, rep(0, length(.tobs))),
      ii = c(0, 12, rep(0, length(.tobs))),
      evid = c(101, evid, rep(0, length(.tobs))),
      cmt = 1
    )
    .e$cv <- 0.05 * .e$time
    .e
  }
  .sol <- function(m, e, p) {
    rxSolve(
      m,
      p,
      e,
      covsInterpolation = "linear",
      atol = 1e-12,
      rtol = 1e-12,
      ssAtol = 1e-12,
      ssRtol = 1e-12,
      ssAtolSens = 1e-12,
      ssRtolSens = 1e-12,
      cores = 1,
      method = "liblsoda"
    )
  }
  .p <- c(tka = log(1.1), tcl = log(0.1), eka = 0.03)
  # ss = 2 on an additive covariate also needs the superposition term of #2428
  .cases <- list(
    c("t", 110),
    c("covAdd", 110),
    c("covMult", 110),
    c("t", 120),
    c("covMult", 120)
  )
  for (.c in .cases) {
    test_that(paste("lag column after a lagged steady-state bolus;", .c[1], "evid", .c[2]), {
      .e <- .ev(as.integer(.c[2]))
      .s <- .sol(.mod(.rhs[[.c[1]]], TRUE), .e, .p)
      .m0 <- .mod(.rhs[[.c[1]]], FALSE)
      .d <- function(h) {
        .up <- .dn <- .p
        .up["eka"] <- .p[["eka"]] + h
        .dn["eka"] <- .p[["eka"]] - h
        (.sol(.m0, .e, .up)$central - .sol(.m0, .e, .dn)$central) / (2 * h)
      }
      .rich <- (4 * .d(1e-3) - .d(2e-3)) / 3
      expect_equal(.s$rx__sens_central_BY_eka__, .rich, tolerance = 1e-6)
    })
  }
})
