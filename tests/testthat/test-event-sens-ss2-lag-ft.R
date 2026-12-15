rxTest({
  # The second-order lag terms after a lagged classic ss = 2 record take the time partial f_t of a right-hand side
  # that reads t or a time-varying covariate (#2445).  The time-dependent term multiplies a state the added regimen
  # leaves at 0, so the regimen's own steady state does not read the time and the first order is exact.
  .txt <- function(form, lagCmt) {
    paste0(
      "param(tka, tcl, tv, eka, ecl)\n",
      "d/dt(depot) = -exp(tka+eka)*depot\n",
      "d/dt(central) = exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))",
      form,
      "\nd/dt(eff) = -0.1*eff\neff(0) = 5\n",
      "alag(",
      lagCmt,
      ") = exp(-0.3 + eka)\n"
    )
  }
  .p <- c(tka = 0.3, tcl = 1, tv = 3, eka = 0.1, ecl = -0.05)
  .tl <- list(
    atol = 1e-12,
    rtol = 1e-12,
    ssAtol = 1e-12,
    ssRtol = 1e-12,
    maxSS = 100000L,
    covsInterpolation = "linear",
    atolSens = 1e-12,
    rtolSens = 1e-12,
    ssAtolSens = 1e-12,
    ssRtolSens = 1e-12
  )
  .st <- c("depot", "central", "eff")
  .ev <- function(rec) {
    .d <- rbind(
      data.frame(time = 0, amt = 100, ii = 0, evid = 101),
      rec,
      data.frame(time = c(1, 4, 7, 8, 12, 20), amt = NA, ii = NA, evid = 0)
    )
    .d <- .d[order(.d$time, .d$evid == 0), ]
    .d$cv <- 0.05 * .d$time
    .d
  }
  .check <- function(form, rec, lagCmt) {
    .fw <- rxode2(.txt(form, lagCmt), calcSens = c("eka", "ecl"), calcSens2 = c("eka", "ecl"))
    .pl <- rxode2(.txt(form, lagCmt))
    .d <- .ev(rec)
    .s <- as.data.frame(do.call(rxSolve, c(list(.fw, .p, .d), .tl)))
    .f <- function(q) as.matrix(as.data.frame(do.call(rxSolve, c(list(.pl, q, .d), .tl)))[, .st])
    .q <- function(h1, h2) {
      .r <- .p
      .r["eka"] <- .r["eka"] + h1 + h2
      .r
    }
    .d2 <- function(h) (.f(.q(h, h)) - 2 * .f(.q(0, 0)) + .f(.q(-h, -h))) / (4 * h^2)
    .fd <- (4 * .d2(5e-4) - .d2(1e-3)) / 3
    .fs <- as.matrix(.s[, paste0("rx__sens_", .st, "_BY_eka_BY_eka__")])
    expect_lt(max(abs(.fs - .fd)) / max(abs(.fd)), 1e-5)
  }
  .bolus <- data.frame(time = 6, amt = 50, ii = 12, evid = 120)
  .inf <- data.frame(time = c(5, 7), amt = c(30, -30), ii = c(12, 0), evid = 10220)

  test_that("second-order lag terms after a lagged classic ss = 2 record whose right-hand side reads t (#2445)", {
    .check(" - 0.02*t*central*eff", .bolus, "depot")
    .check(" - 0.02*t*central*eff", .inf, "central")
  })

  test_that("second-order lag terms after a lagged classic ss = 2 record whose right-hand side reads a covariate (#2445)", {
    .check(" - 0.4*cv*central*eff", .bolus, "depot")
    .check(" - 0.4*cv*central*eff", .inf, "central")
  })
})
