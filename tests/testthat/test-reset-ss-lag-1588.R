rxTest({
  # An ss=1 dose resets the system, so a lagged dose recorded before it that
  # has not yet arrived is cancelled, as NONMEM does (rxode2#1588).
  .m <- rxode2({
    cl <- 2
    v <- 20
    ka <- 0.15
    alag(depot) <- 2
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - cl / v * central
    cp <- central / v
  })
  .obs <- c(10.5, 11.5, 12.5, 15, 21, 30)
  .ss <- data.frame(
    ID = 1,
    TIME = c(10, .obs),
    EVID = c(1, rep(0, 6)),
    AMT = c(100, rep(0, 6)),
    CMT = c(1, rep(2, 6)),
    SS = c(1, rep(0, 6)),
    II = c(12, rep(0, 6))
  )
  .bolus <- function(time, amt = 100, ss = 0, ii = 0) {
    data.frame(ID = 1, TIME = time, EVID = 1, AMT = amt, CMT = 1, SS = ss, II = ii)
  }
  .solve <- function(d, ss2cancelAllPending = TRUE, ...) {
    rxSolve(
      .m,
      d,
      nonmem = TRUE,
      ssAtDoseTime = TRUE,
      ss2cancelAllPending = ss2cancelAllPending,
      atol = 1e-12,
      rtol = 1e-12,
      ssAtol = 1e-12,
      ssRtol = 1e-12,
      ...
    )$cp
  }
  # NONMEM 7.6.0 (ferx-core anchor ss_reset_tie_lag, ID 10): the ss-only profile
  .nonmem <- c(3.7914509, 3.5948086, 3.7463033, 4.4433054, 4.0684173, 2.3404553)

  test_that("an ss=1 reset cancels an earlier bolus whose lagged arrival is after it", {
    expect_equal(.solve(.ss), .nonmem, tolerance = 1e-6)
    # arrives at 11
    expect_equal(.solve(rbind(.bolus(9), .ss)), .nonmem, tolerance = 1e-6)
    # arrives exactly at the reset
    expect_equal(.solve(rbind(.bolus(8), .ss)), .nonmem, tolerance = 1e-6)
    # co-timed before the ss record, arrives at 12
    expect_equal(.solve(rbind(.bolus(10), .ss)), .nonmem, tolerance = 1e-6)
    # the pending arrival of an earlier ss=1 dose
    expect_equal(.solve(rbind(.bolus(9, ss = 1, ii = 12), .ss)), .nonmem, tolerance = 1e-6)
  })

  test_that("resetCancelsPending=FALSE keeps the earlier lagged bolus after an ss=1 reset", {
    k <- 0.1
    ka <- 0.15
    arr <- ifelse(
      .obs > 11,
      100 * ka / (ka - k) * (exp(-k * (.obs - 11)) - exp(-ka * (.obs - 11))) / 20,
      0
    )
    expect_equal(
      .solve(rbind(.bolus(9), .ss), resetCancelsPending = FALSE),
      .nonmem + arr,
      tolerance = 1e-6
    )
  })

  test_that("an ss=2 dose keeps an earlier lagged bolus unless ss2cancelAllPending", {
    ss2 <- .ss
    ss2$SS[1] <- 2
    a <- .solve(ss2, FALSE)
    b <- .solve(rbind(.bolus(9), ss2), FALSE)
    expect_true(all(b[-1] > a[-1]))
    expect_equal(.solve(rbind(.bolus(9), ss2)), .solve(ss2), tolerance = 1e-6)
  })
})
