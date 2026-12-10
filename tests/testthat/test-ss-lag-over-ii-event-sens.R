rxTest({
  # Forward event sensitivities of a steady-state dose with a modeled alag():
  # the jump of the non-dosed states' sensitivities at the arrival of the
  # lagged dose was lost (1) for a steady-state dose that is not the first
  # record at time 0 (the cycles run on the 0..ii clock) and (2) for lag > ii,
  # where the doses of the earlier intervals arrive inside the first interval
  # as pushed extra doses.
  .txt <- "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central
alag(depot) = exp(tlag)"
  .cs <- c("lka", "lcl", "lv", "tlag")
  .p0 <- c(lka = log(1.2), lcl = log(3), lv = log(30), tlag = log(9))
  .plain <- rxode2(.txt)
  .fwd <- rxode2(.txt, calcSens = .cs)
  .tol <- 1e-12

  .fd <- function(ev, p, n) {
    .f <- function(p) {
      .s <- as.data.frame(rxSolve(
        .plain,
        p,
        ev,
        atol = .tol,
        rtol = .tol,
        ssAtol = .tol,
        ssRtol = .tol,
        maxSS = 100000L
      ))
      as.matrix(.s[, c("depot", "central")])
    }
    .d <- function(h) {
      .a <- p
      .b <- p
      .a[n] <- .a[n] + h
      .b[n] <- .b[n] - h
      (.f(.a) - .f(.b)) / (2 * h)
    }
    (4 * .d(5e-4) - .d(1e-3)) / 3
  }

  .check <- function(ev, p = .p0) {
    .s <- as.data.frame(rxSolve(
      .fwd,
      p,
      ev,
      atol = .tol,
      rtol = .tol,
      atolSens = .tol,
      rtolSens = .tol,
      ssAtol = .tol,
      ssRtol = .tol,
      maxSS = 100000L
    ))
    for (.n in c("lka", "lcl", "lv", "tlag")) {
      .ref <- .fd(ev, p, .n)
      for (.j in 1:2) {
        .st <- c("depot", "central")[.j]
        .fw <- .s[[paste0("rx__sens_", .st, "_BY_", .n, "__")]]
        .sc <- max(abs(.ref))
        expect_lt(max(abs(.fw - .ref[, .j])) / .sc, 1e-6, label = paste(.st, .n))
      }
    }
  }

  test_that("ss bolus, lag longer than ii: all forward sensitivities", {
    .ev <- as.data.frame(
      et(amt = 320, cmt = "depot", ii = 6, ss = 1) |>
        et(c(0.5, 1, 2, 3.5, 4, 5.5))
    )
    .ev$id <- 1L
    .check(.ev)
  })

  test_that("ss bolus + addl, lag longer than ii: all forward sensitivities", {
    .ev <- as.data.frame(
      et(amt = 320, cmt = "depot", ii = 6, ss = 1, addl = 3) |>
        et(c(0.5, 4, 9.5, 12, 20, 30))
    )
    .ev$id <- 1L
    .check(.ev)
  })

  test_that("ss bolus, lag shorter than ii stays right", {
    .ev <- as.data.frame(
      et(amt = 320, cmt = "depot", ii = 24, ss = 1) |>
        et(c(0.75, 2, 4, 8, 12, 23))
    )
    .ev$id <- 1L
    .check(.ev, c(.p0[1:3], tlag = log(3)))
  })
  test_that("ss bolus after another dose: all forward sensitivities", {
    for (.lag in c(0.5, 3)) {
      .p <- c(.p0[1:3], tlag = log(.lag))
      .ev <- as.data.frame(
        et(amt = 100, cmt = "depot") |>
          et(time = 5, amt = 320, cmt = "depot", ii = 24, ss = 1) |>
          et(c(2, 6, 7, 9, 12, 20, 29))
      )
      .ev$id <- 1L
      .check(.ev, .p)
    }
  })

  test_that("ss = 2 after another dose, and a second ss dose", {
    .p <- c(.p0[1:3], tlag = log(3))
    .ev <- as.data.frame(
      et(amt = 100, cmt = "depot") |>
        et(time = 5, amt = 320, cmt = "depot", ii = 24, ss = 2) |>
        et(c(2, 6, 7, 9, 12, 20, 29))
    )
    .ev$id <- 1L
    .check(.ev, .p)
    .ev <- as.data.frame(
      et(amt = 320, cmt = "depot", ii = 24, ss = 1) |>
        et(time = 30, amt = 320, cmt = "depot", ii = 24, ss = 1) |>
        et(c(2, 12, 31, 35, 50))
    )
    .ev$id <- 1L
    .check(.ev, .p)
  })

  test_that("lag > ii: f() of a pushed dose is read at its arrival", {
    .txtF <- paste0(.txt, "\nf(depot) = exp(-0.1*t)")
    .plainF <- rxode2(.txtF)
    .fwdF <- rxode2(.txtF, calcSens = .cs)
    .solve <- function(m, obs) {
      as.data.frame(rxSolve(
        m,
        .p0,
        et(amt = 320, cmt = "depot", ii = 6, ss = 1) |> et(obs)
      ))
    }
    .a <- .solve(.plainF, c(3.5, 5.5))
    .b <- .solve(.plainF, c(4.9, 5.5))
    .s <- .solve(.fwdF, c(3.5, 5.5))
    # the states do not depend on the sampling grid nor on calcSens
    expect_equal(.a$depot[2], .b$depot[2], tolerance = 1e-6)
    expect_equal(.a$depot, .s$depot, tolerance = 1e-5)
    expect_equal(.a$central, .s$central, tolerance = 1e-5)
  })
})
