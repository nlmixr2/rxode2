# A steady-state dose keeps the calculated variables of the record before it:
# lag() of one reads the same value in d/dt() as in the output.
rxTest({
  test_that("a lagged calculated variable is the same in d/dt() and in the output after a steady-state dose", {
    m <- rxode2({
      w <- WT
      l <- lag0(w)
      l2 <- lag0(l)
      d/dt(a) <- -0.1 * a
      d/dt(b) <- l2
    })
    for (ss in 0:3) {
      for (rate in c(0, 25)) {
        d <- data.frame(
          ID = 1,
          TIME = c(0, 4, 5, 9),
          EVID = c(1, 1, 0, 0),
          AMT = c(60, 100, 0, 0),
          RATE = c(0, rate, 0, 0),
          II = c(0, if (ss > 0) 12 else 0, 0, 0),
          SS = c(0, ss, 0, 0),
          CMT = 1,
          WT = c(70, 75, 80, 85)
        )
        # the dose rows are kept: the interval after the dose is the one a
        # cleared previous value changes; dop853 restarts at each record
        solve <- function(d) {
          r <- rxSolve(
            m,
            d,
            returnType = "data.frame",
            covsInterpolation = "locf",
            addDosing = TRUE,
            method = "dop853"
          )
          r[match(d$TIME, r$time), ]
        }
        r <- solve(d)
        r0 <- solve(transform(d, II = 0, SS = 0))
        expect_equal(r$l2, r0$l2)
        # b has no dose: what it gains between records is l2 only
        expect_equal(diff(r$b), diff(r0$b), tolerance = 1e-6)
        expect_equal(r$b[3] - r$b[2], 70, tolerance = 1e-6)
      }
    }
  })

  test_that("a steady state is solved with the lagged calculated variable of the record before the dose", {
    m <- rxode2({
      w <- WT
      k <- 0.01 * lag0(w)
      d/dt(a) <- -k * a
    })
    k <- 0.2 # from the weight of the second record
    for (ss in 1:3) {
      for (rate in c(0, 25)) {
        d <- data.frame(
          ID = 1,
          TIME = c(0, 4, 8, 9),
          EVID = c(0, 0, 1, 0),
          AMT = c(0, 0, 100, 0),
          RATE = c(0, 0, rate, 0),
          II = c(0, 0, 12, 0),
          SS = c(0, 0, ss, 0),
          CMT = 1,
          WT = c(10, 20, 30, 40)
        )
        r <- rxSolve(m, d, returnType = "data.frame", covsInterpolation = "locf", addDosing = TRUE)
        r <- r[r$time == 8, ]
        want <- if (rate == 0) {
          100 / (1 - exp(-k * 12))
        } else {
          rate / k * (1 - exp(-k * 4)) * exp(-k * 8) / (1 - exp(-k * 12))
        }
        expect_equal(r$k, k)
        expect_equal(r$a, want, tolerance = 1e-4, info = paste(ss, rate))
      }
    }
  })

  test_that("a steady-state dose that is the first record after time 0 has no previous value", {
    # a hidden record at time 0 precedes it in the solve, but not in the output
    m <- rxode2({
      w <- WT
      l <- lag0(w)
      l2 <- lag0(l)
      d/dt(a) <- -0.1 * a
      d/dt(b) <- l2
    })
    for (ss in 1:3) {
      d <- data.frame(
        ID = 1,
        TIME = c(4, 5, 9),
        EVID = c(1, 0, 0),
        AMT = c(100, 0, 0),
        II = c(12, 0, 0),
        SS = c(ss, 0, 0),
        CMT = 1,
        WT = c(75, 80, 85)
      )
      # dop853 restarts at each record, where lag() makes d/dt() jump
      r <- rxSolve(
        m,
        d,
        returnType = "data.frame",
        covsInterpolation = "locf",
        addDosing = TRUE,
        method = "dop853"
      )
      expect_equal(r$l2, c(0, 0, 75))
      expect_equal(r$b, c(0, 0, 300), tolerance = 1e-6)
    }
  })
})
