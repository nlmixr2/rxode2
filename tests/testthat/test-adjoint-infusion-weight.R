rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # An infusion window's F*amt weight (and a fixed-rate window's dF weight) is
  # read as the forward solve reads it: after the dose is counted in the dose
  # history, at the dose's record (#2505).
  .adjWeightMethods <- c("cvodesadj", "liblsodaadj", "rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")
  # the rk4s family reads a window's dF/dtheta block with the end-of-solve dose
  # history (#2502): a case whose dF/dtf reads dosenum() leaves tf out there
  .adjRowsDoseHist <- c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")

  test_that("an infusion's F*amt weight with an f() reading dosenum() matches Richardson differences", {
    skip_on_cran()
    .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\n"
    .fD <- "f(depot) <- expit(tf + 0.25*dosenum())\n"
    .obs <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 30, 40)
    .two <- function(...) {
      et(amt = 100, cmt = "depot", time = 1, ...) |>
        et(amt = 60, cmt = "depot", time = 12, ...) |>
        et(.obs)
    }
    .cases <- list(
      modeledDur = list(
        m = paste0(.fD, "dur(depot) <- 50/r"),
        p = c(ka = 1.2, k = 0.2, tf = 0.4, r = 20),
        ev = .two(rate = -2)
      ),
      modeledRate = list(
        m = paste0(.fD, "rate(depot) <- r"),
        p = c(ka = 1.2, k = 0.2, tf = 0.4, r = 20),
        ev = .two(rate = -1)
      ),
      # F (not dF/dtf) depends on the dose history: the window's stretch weight
      fixedRate = list(
        dFok = TRUE,
        m = "f(depot) <- expit(tf) + 0.1*dosenum()\n",
        p = c(ka = 1.2, k = 0.2, tf = 0.4),
        ev = .two(rate = 20)
      ),
      # newind at the first record (1 at the dose, 2 at every later step)
      modeledDurNewindFirst = list(
        m = "f(depot) <- expit(0.4 + 0.3*(newind > 1))\ndur(depot) <- 50/r",
        p = c(ka = 1.2, k = 0.2, r = 20),
        ev = et(amt = 100, cmt = "depot", time = 0, rate = -2) |> et(.obs)
      ),
      # two windows started at one time: each reads its own dose's count
      modeledDurTied = list(
        m = paste0(.fD, "dur(depot) <- 50/r"),
        p = c(ka = 1.2, k = 0.2, tf = 0.4, r = 20),
        ev = et(amt = 100, cmt = "depot", time = 1, rate = -2) |>
          et(amt = 60, cmt = "depot", time = 1, rate = -2) |>
          et(.obs)
      ),
      modeledRateCovTied = list(
        m = "f(depot) <- expit(0.4 + 0.3*x)\nrate(depot) <- r",
        p = c(ka = 1.2, k = 0.2, r = 20),
        ev = data.frame(
          id = 1,
          time = c(0, 6, 6, 10, 20, 30),
          evid = c(0, 1, 0, 0, 0, 0),
          amt = c(0, 100, 0, 0, 0, 0),
          rate = c(0, -1, 0, 0, 0, 0),
          cmt = "depot",
          x = c(0, 0, 1, 1, 1, 1)
        )
      ),
      # a covariate that changes at a record tied with the dose: the dose's own
      modeledDurCovTied = list(
        m = "f(depot) <- expit(0.4 + 0.3*x)\ndur(depot) <- 50/r",
        p = c(ka = 1.2, k = 0.2, r = 20),
        ev = data.frame(
          id = 1,
          time = c(0, 6, 6, 10, 20, 30),
          evid = c(0, 1, 0, 0, 0, 0),
          amt = c(0, 100, 0, 0, 0, 0),
          rate = c(0, -2, 0, 0, 0, 0),
          cmt = "depot",
          x = c(0, 0, 1, 1, 1, 1)
        )
      ),
      # a lagged window: F, read at the start record, stretches its data-time length
      fixedRateLag = list(
        dFok = TRUE,
        m = "f(depot) <- expit(tf) + 0.02*t\nalag(depot) <- 0.5\n",
        p = c(ka = 1.2, k = 0.2, tf = 0.4),
        ev = .two(rate = 20)
      ),
      fixedDur = list(
        m = .fD,
        p = c(ka = 1.2, k = 0.2, tf = 0.4),
        ev = .two(dur = 3)
      )
    )
    for (.nm in names(.cases)) {
      .txt <- paste0(.base, .cases[[.nm]]$m)
      .p <- .cases[[.nm]]$p
      .ev <- .cases[[.nm]]$ev
      .fd <- .adjFd(.txt, .ev, .p, rateAtDoseTime = TRUE, durAtDoseTime = TRUE)
      for (.m in .adjWeightMethods) {
        .cs <- names(.p)
        if (.m %in% .adjRowsDoseHist && !isTRUE(.cases[[.nm]]$dFok)) {
          .cs <- setdiff(.cs, "tf")
        }
        .a <- as.data.frame(rxSolveAdjointRk4(
          .txt,
          .ev,
          params = .p,
          calcSens = .cs,
          method = .m,
          atol = 1e-10,
          rtol = 1e-10,
          rateAtDoseTime = TRUE,
          durAtDoseTime = TRUE
        ))
        for (.n in intersect(names(.fd), names(.a))) {
          expect_equal(.a[[.n]], .fd[[.n]], tolerance = 1e-6, label = paste(.nm, .m, .n))
        }
      }
    }
  })
})
