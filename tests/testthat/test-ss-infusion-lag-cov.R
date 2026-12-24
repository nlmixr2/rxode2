rxTest({
  test_that("lag0() in a steady-state infusion counts from the dose record (#3063)", {
    a <- "cl <- 2*(lag0(wt)/70 + 0.2)\nv <- 10\n"
    ode <- rxode2(paste0(a, "d/dt(dep) <- -1.1*dep\nd/dt(cen) <- 1.1*dep - cl/v*cen\ncp <- cen/v"))
    lin <- rxode2(paste0(a, "ka <- 1.1\ncp <- linCmt()"))
    d <- data.frame(
      time = c(0, 0.5, 0.9, 2.2),
      evid = c(0, 1, 0, 0),
      amt = c(0, 100, 0, 0),
      rate = c(0, 45, 0, 0),
      ii = c(0, 7, 0, 0),
      ss = c(0, 1, 0, 0),
      wt = c(60, 67, 82, 92)
    )
    # without and with a record before the dose; the stop (at 2.72) sorts last
    for (dat in list(d[-1, ], d)) {
      for (meth in c("liblsoda", "dop853")) {
        s <- rxSolve(ode, NULL, dat, method = meth, atol = 1e-11, rtol = 1e-11, returnType = "data.frame")
        r <- rxSolve(lin, NULL, dat, returnType = "data.frame")
        i <- which(s$time == 0.9)
        expect_equal(s$cp[i], r$cp[i], tolerance = 1e-6, info = paste(meth, nrow(dat)))
      }
    }
  })
})
