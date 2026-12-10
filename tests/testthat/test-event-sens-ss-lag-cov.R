rxTest({
  # A steady-state infusion into a compartment with a modeled alag() and a
  # time-varying covariate read by the ODE, with event sensitivities active,
  # recursed without end (C stack overflow).
  .mod <- function(dose, sens) {
    .txt <- paste0(
      "ka <- exp(0.45); cl <- exp(1 + eta_cl) * wt / 70; v <- exp(3.45)\n",
      "alag(depot) <- exp(-1 + eta_lag)\n",
      dose,
      "\n",
      "d/dt(depot) <- -ka * depot\nd/dt(center) <- ka * depot - cl / v * center\ncp <- center / v"
    )
    if (sens) rxode2(.txt, calcSens = c("eta_cl", "eta_lag", "eta_d"), eventSens = "jump") else rxode2(.txt)
  }
  .tobs <- c(0.7, 1.2, 3.6, 5.5, 7.7)
  .ev <- function(dur, ss, n = 60) {
    .r <- if (dur) -2 else -1
    .e <- if (ss) {
      et(amt = 100, rate = .r, ss = 1, ii = 12, cmt = "depot")
    } else {
      et(amt = 100, rate = .r, ii = 12, addl = n, cmt = "depot")
    }
    .e <- as.data.frame(et(.e, .tobs + if (ss) 0 else 12 * n) |> et(12 * n + 40))
    # the covariate differs only after the compared times
    .e$wt <- ifelse(.e$time > 12 * n + 30, 71, 70)
    .e
  }
  .sol <- function(m, e, p) {
    rxSolve(
      m,
      p,
      e,
      cores = 1,
      method = "liblsoda",
      atol = 1e-12,
      rtol = 1e-12,
      ssAtol = 1e-12,
      ssRtol = 1e-12,
      ssAtolSens = 1e-12,
      ssRtolSens = 1e-12
    )
  }
  .p <- c(eta_cl = 0.1, eta_lag = 0.05, eta_d = 0.02)
  for (.dur in c(FALSE, TRUE)) {
    .dose <- if (.dur) "dur(depot) <- exp(0.7 + eta_d)" else "rate(depot) <- exp(3.9 + eta_d)"
    test_that(paste("steady-state infusion, alag, event sensitivities, covariate;", if (.dur) "dur" else "rate"), {
      .s <- .sol(.mod(.dose, TRUE), .ev(.dur, TRUE), .p)
      .m <- .mod(.dose, FALSE)
      .long <- function(p) .sol(.m, .ev(.dur, FALSE), p)$cp[1:5]
      expect_equal(.s$cp[1:5], .long(.p), tolerance = 1e-8)
      for (.n in names(.p)) {
        .d <- function(h) {
          .up <- .dn <- .p
          .up[.n] <- .p[[.n]] + h
          .dn[.n] <- .p[[.n]] - h
          (.long(.up) - .long(.dn)) / (2 * h)
        }
        .rich <- (4 * .d(0.005) - .d(0.01)) / 3
        expect_equal(.s[[paste0("rx__sens_center_BY_", .n, "__")]][1:5] / exp(3.45), .rich, tolerance = 1e-6)
      }
    })
  }
})
