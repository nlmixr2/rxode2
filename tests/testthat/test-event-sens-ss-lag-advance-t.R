rxTest({
  # A steady-state record (evid 1, ss = 1 or 2) whose dose a modeled alag()
  # delays: the record's state is the cycle's at clock ii - lag, so on a
  # right-hand side that reads t the lag column takes the cycle's velocity at
  # that clock (#2461).
  .mod <- function(sens) {
    .txt <- paste0(
      "param(tka, tcl, eka, lg)\nd/dt(depot) <- -exp(tka + eka)*depot\n",
      "d/dt(central) <- exp(tka + eka)*depot - exp(tcl)*central*(1 + 0.05*t)\n",
      "alag(depot) <- exp(lg + eka)"
    )
    if (sens) rxode2(.txt, calcSens = "eka", eventSens = "jump") else rxode2(.txt)
  }
  .tobs <- c(8.4, 9.5, 13.2, 20.4, 29.5)
  .ev <- function(ss, rate) {
    data.frame(
      id = 1,
      time = c(0, 6, .tobs),
      amt = c(100, 50, rep(0, length(.tobs))),
      ii = c(0, 12, rep(0, length(.tobs))),
      evid = c(1, 1, rep(0, length(.tobs))),
      ss = c(0, ss, rep(0, length(.tobs))),
      rate = c(0, rate, rep(0, length(.tobs))),
      cmt = 1
    )
  }
  .sol <- function(m, e, p) {
    rxSolve(
      m,
      p,
      e,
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
  .ms <- .mod(TRUE)
  .m0 <- .mod(FALSE)
  .cases <- expand.grid(ss = 1:2, lg = c(-0.3, 2.6), rate = 0)
  for (.r in seq_len(nrow(.cases))) {
    .c <- .cases[.r, ]
    .lab <- paste0("ss = ", .c$ss, ", lag ", if (.c$lg > 0) "> ii" else "< ii", ", rate ", .c$rate)
    test_that(paste("lag column after a delayed steady-state record reading t;", .lab), {
      .e <- .ev(.c$ss, .c$rate)
      .p <- c(tka = log(1.1), tcl = log(0.1), eka = 0.03, lg = .c$lg)
      .s <- .sol(.ms, .e, .p)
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
