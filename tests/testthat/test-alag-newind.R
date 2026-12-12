rxTest({
  # rxode2#1662: alag() reads the newind of the dose's own record, and the dose
  # row reports the time the solve used
  mA <- rxode2({
    d / dt(depot) <- -depot
    alag(depot) <- ifelse(newind <= 1, 0.5, 2)
    ni <- newind
  })
  tObs <- c(1, 7, 7.5, 8.5, 9)
  # first dose lands at 0.5 (newind 1), the second at 6 + 2 = 8 (newind 2)
  expected <- 100 * exp(-(tObs - 0.5)) + ifelse(tObs >= 8, 100 * exp(-(tObs - 8)), 0)

  checkSolve <- function(ev, method) {
    s <- as.data.frame(rxSolve(mA, ev, addDosing = TRUE, method = method, atol = 1e-10, rtol = 1e-10))
    expect_false(is.unsorted(s$time), label = method)
    expect_equal(s$time[s$evid == 1], c(0.5, 8), label = method)
    expect_equal(s$depot[s$evid == 0], expected, tolerance = 1e-6, label = method)
  }

  test_that("second dose record reads newind 2 in alag()", {
    ev <- et(amt = 100, time = 0) |> et(amt = 100, time = 6) |> et(tObs)
    for (m in c("liblsoda", "dop853")) {
      checkSolve(ev, m)
    }
  })

  test_that("addl repeat reads newind 2 in alag()", {
    ev <- et(amt = 100, time = 0, ii = 6, addl = 1) |> et(tObs)
    for (m in c("liblsoda", "dop853")) {
      checkSolve(ev, m)
    }
  })

  # an infusion stop reads its start's newind, so the infusion keeps its length
  mI <- rxode2({
    d / dt(depot) <- 0
    alag(depot) <- ifelse(newind <= 1, 0.5, 2)
  })
  mR <- rxode2({
    d / dt(depot) <- 0
    alag(depot) <- ifelse(newind <= 1, 0.5, 2)
    rate(depot) <- 100
  })
  mD <- rxode2({
    d / dt(depot) <- 0
    alag(depot) <- ifelse(newind <= 1, 0.5, 2)
    dur(depot) <- 1
  })
  tInf <- c(1, 1.5, 2, 3, 7, 8, 8.5, 9, 10)
  # first infusion over [0.5, 1.5], the second over [8, 9]
  expInf <- c(50, 100, 100, 100, 100, 100, 150, 200, 200)

  test_that("an infusion stop reads the newind of its start in alag()", {
    cases <- list(
      list(mI, 100),
      list(mI, NA),
      list(mR, -1),
      list(mD, -2)
    )
    for (dar in c(FALSE, TRUE)) {
      for (cs in cases) {
        ev <- if (is.na(cs[[2]])) {
          et(amt = 100, dur = 1, time = 0) |> et(amt = 100, dur = 1, time = 6)
        } else {
          et(amt = 100, rate = cs[[2]], time = 0) |> et(amt = 100, rate = cs[[2]], time = 6)
        }
        ev <- et(ev, tInf)
        s <- as.data.frame(rxSolve(cs[[1]], ev, doseAtRecord = dar))
        expect_equal(s$depot, expInf, tolerance = 1e-6,
                     label = paste("rate", cs[[2]], "doseAtRecord", dar))
      }
    }
  })
})
