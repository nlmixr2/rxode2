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
        r <- rxSolve(m, d, returnType = "data.frame", covsInterpolation = "locf")
        r0 <- rxSolve(m, transform(d, II = 0, SS = 0), returnType = "data.frame", covsInterpolation = "locf")
        expect_equal(r$l2, r0$l2)
        # b has no dose: what it gains between records is l2 only
        expect_equal(diff(r$b), diff(r0$b), tolerance = 1e-6)
      }
    }
  })
})
