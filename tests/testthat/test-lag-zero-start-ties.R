# an alag() that reads a state keeps the order of the records given at its dose's time
rxTest({
  .ode <- "ka=1.5; ke=0.1; d/dt(depot) = -ka*depot; d/dt(center) = ka*depot - ke*center; "
  .solve <- function(model, data, ...) {
    rxSolve(model, data, atol = 1e-12, rtol = 1e-12, addDosing = FALSE, returnType = "data.frame", ...)
  }

  # a state lag against the same constant lag, whatever shares the dose's time
  .three <- paste0(
    "d/dt(depot) = -0.7*depot; d/dt(center) = 0.7*depot - 0.15*center; d/dt(drv) = 0.1*(t > 1); ",
    "mtime(m1) = 6; alag(center) = "
  )
  .same <- function(events, lags = c("0", "0.5")) {
    for (lag in lags) {
      a <- rxode2(paste0(.three, lag))
      b <- rxode2(paste0(.three, lag, " + 0*drv"))
      for (tie in c("evid", "data")) {
        expect_equal(
          .solve(b, events, tieOrder = tie)$center,
          .solve(a, events, tieOrder = tie)$center,
          tolerance = 1e-7
        )
      }
    }
  }

  test_that("a steady-state dose and a dose into another compartment at its time keep their order", {
    for (ss in 1:2) {
      for (time in c(0, 6)) {
        e <- et(amt = 100, cmt = "center", time = time, ii = 8, ss = ss) |>
          et(amt = 100, cmt = "depot", time = time) |>
          et(amt = 50, cmt = "center", time = 0) |>
          et(c(5, 7, 9))
        .same(e)
        .same(e, "0")
        e <- et(amt = 100, cmt = "depot", time = time, ii = 8, ss = ss) |>
          et(amt = 100, cmt = "center", time = time) |>
          et(c(5, 7, 9))
        .same(e)
      }
    }
  })

  test_that("so does one that the lag moves itself, without ssAtDoseTime", {
    a <- rxode2(paste0(.three, "0"))
    b <- rxode2(paste0(.three, "0*drv"))
    e <- et(amt = 100, cmt = "center", time = 0, ii = 8, ss = 1) |>
      et(amt = 100, cmt = "depot", time = 0) |>
      et(c(0.5, 2, 5))
    expect_equal(.solve(b, e, ssAtDoseTime = FALSE)$center, .solve(a, e, ssAtDoseTime = FALSE)$center, tolerance = 1e-7)
  })

  test_that("the row of an mtime() at the time of such a dose stays behind the dose", {
    .same(et(amt = 100, cmt = "center", time = 6) |> et(c(5, 7, 9)))
    m <- rxode2(paste0(.three, "0*depot"))
    got <- .solve(m, et(amt = 100, cmt = "center", time = 6) |> et(c(5, 7)))
    expect_equal(got$center[got$time == 6], 100)
  })

  test_that("such a lag sees a dose into another compartment at the same time", {
    # written before and after the lagged dose
    for (first in c("depot", "center")) {
      e <- data.frame(
        time = c(0, 2, 2, 3, 6),
        evid = c(1, 1, 1, 0, 0),
        amt = c(100, 100, 100, 0, 0),
        cmt = c("depot", first, setdiff(c("depot", "center"), first), "center", "center")
      )
      m <- rxode2(paste0(.ode, "alag(center) = 0.02*depot"))
      lag <- 0.02 * (100 * exp(-1.5 * 2) + 100)
      want <- .solve(
        rxode2(paste0(.ode, "alag(center) = lg")),
        data.frame(e, lg = ifelse(e$cmt == "center" & e$evid == 1, lag, 0))
      )
      for (tie in c("evid", "data")) {
        expect_equal(.solve(m, e, tieOrder = tie)$center, want$center, tolerance = 1e-7)
      }
    }
  })
})
