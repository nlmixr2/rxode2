rxTest({
  # A steady-state record (evid 1, ss = 1 or 2) whose dose a modeled alag()
  # delays: the record's state is the cycle's at clock ii - lag, so on a
  # right-hand side that reads t the lag column takes the cycle's velocity at
  # that clock (#2461).
  .mod <- function(sens, modeled) {
    .txt <- paste0(
      "param(tka, tcl, eka, lg)\nd/dt(depot) <- -exp(tka + eka)*depot\n",
      "d/dt(central) <- exp(tka + eka)*depot - exp(tcl)*central*(1 + 0.05*t)\n",
      if (modeled) "rate(depot) <- 5*exp(0.1*eka)\n" else "",
      "alag(depot) <- exp(lg + eka)"
    )
    if (sens) rxode2(.txt, calcSens = "eka", eventSens = "jump") else rxode2(.txt)
  }
  .tobs <- c(8.4, 9.5, 13.2, 20.4, 29.5)
  .ev <- function(ss, rate, dur) {
    .n <- length(.tobs)
    data.frame(
      id = 1,
      time = c(0, 6, .tobs),
      amt = c(100, 50, rep(0, .n)),
      ii = c(0, 12, rep(0, .n)),
      evid = c(1, 1, rep(0, .n)),
      ss = c(0, ss, rep(0, .n)),
      rate = c(min(rate, 0), rate, rep(0, .n)),
      dur = c(0, dur, rep(0, .n)),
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
  # ss, lag (log), a fixed rate (or -1: modeled), a duration from the data
  .cases <- data.frame(
    lab = c(
      "bolus",
      "bolus",
      "bolus, lag > ii",
      "bolus, lag > ii",
      "infusion",
      "infusion, record during the infusion",
      "infusion longer than ii",
      "modeled rate"
    ),
    ss = c(1, 2, 1, 2, 1, 2, 1, 1),
    lg = c(-0.3, -0.3, 2.6, 2.6, -0.3, 1.2, -0.3, 1.2),
    rate = c(0, 0, 0, 0, 25, 5, 0, -1),
    dur = c(0, 0, 0, 0, 0, 0, 15, 0)
  )
  for (.r in seq_len(nrow(.cases))) {
    .c <- .cases[.r, ]
    test_that(paste0("lag column after a delayed steady-state record reading t; ", .c$lab, ", ss = ", .c$ss), {
      .modeled <- .c$rate < 0
      .e <- .ev(.c$ss, .c$rate, .c$dur)
      .p <- c(tka = log(1.1), tcl = log(0.1), eka = 0.03, lg = .c$lg)
      .s <- .sol(.mod(TRUE, .modeled), .e, .p)
      .m0 <- .mod(FALSE, .modeled)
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
