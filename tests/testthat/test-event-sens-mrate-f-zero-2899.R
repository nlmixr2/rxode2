rxTest({
  # f() moves the stop of a modeled rate() infusion, so its second- and third-order
  # terms do not vanish where f() is 0 (rxode2#2899)
  .p <- c(ka = 1.3, ke = 0.2, fp = 0, r = 50, lg = 0.7)
  .body <- "\nrate(depot) <- r\nd/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - ke*central"
  .sens <- function(m, e, fp) {
    .p["fp"] <- fp
    .s <- as.data.frame(rxSolve(
      m,
      .p,
      e,
      atol = 1e-11,
      rtol = 1e-11,
      atolSens = 1e-11,
      rtolSens = 1e-11,
      ssAtol = 1e-11,
      ssRtol = 1e-11
    ))
    as.matrix(.s[, grep("^rx__sens_", names(.s))])
  }
  .ev <- function(ss) {
    et(time = 0, amt = 100, rate = -1, ii = if (ss > 0) 6 else 0, ss = ss, cmt = "depot") |>
      et(c(0.32, 1.71, 3.31, 5.21))
  }

  test_that("second order: f() = 0 matches f() > 0 for a modeled rate()", {
    for (.lag in c("", "\nalag(depot) <- lg")) {
      .cs <- c("fp", "r", if (nzchar(.lag)) "lg")
      .m <- rxode2(paste0("f(depot) <- fp", .lag, .body), calcSens = .cs, calcSens2 = .cs)
      for (.ss in 0:2) {
        .s0 <- .sens(.m, .ev(.ss), 0)
        .s1 <- .sens(.m, .ev(.ss), 1e-6)
        expect_gt(max(abs(.s1[, "rx__sens_depot_BY_fp_BY_fp__"])), 10)
        expect_lt(max(abs(.s0 - .s1)), 1e-2, label = paste(.lag, .ss))
      }
    }
  })

  test_that("third order: f() = 0 matches f() > 0 for a modeled rate()", {
    .m <- rxode2(paste0("f(depot) <- fp", .body), calcSens = "fp", calcSens2 = "fp", calcSens3 = "fp")
    for (.ss in 0:1) {
      .s0 <- .sens(.m, .ev(.ss), 0)
      .s1 <- .sens(.m, .ev(.ss), 1e-6)
      expect_gt(max(abs(.s1[, grep("BY.*BY.*BY", colnames(.s1))])), 10)
      expect_lt(max(abs(.s0 - .s1)) / max(abs(.s1)), 1e-3)
    }
  })
})
