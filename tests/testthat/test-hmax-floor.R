rxTest({
  # The computed hmax comes from the observation spacing; a subject whose
  # observations cluster right after a late or steady-state dose got a cap too
  # small to cover the earlier gap or the ss cycle within maxsteps (#2494)
  test_that("tightly clustered observations do not make the solve fail (#2494)", {
    m <- rxode2({
      param(tka, tcl, eka, lg)
      d / dt(depot) <- -exp(tka + eka) * depot
      d / dt(central) <- exp(tka + eka) * depot - exp(tcl) * central
      alag(depot) <- exp(lg + eka)
    })
    p <- c(tka = log(1.1), tcl = log(0.1), eka = 0.03, lg = -0.3)
    .ev <- function(tdose, tobs, ss) {
      n <- length(tobs)
      data.frame(
        id = 1,
        time = c(0, tdose, tobs),
        amt = c(100, 50, rep(0, n)),
        ii = c(0, 12 * ss, rep(0, n)),
        evid = c(1, 1, rep(0, n)),
        ss = c(0, ss, rep(0, n)),
        cmt = 1
      )
    }
    .check <- function(tdose, ss, lg, method) {
      tobs <- tdose + c(0.0001, 0.0003)
      .p <- p
      .p["lg"] <- lg
      s <- rxSolve(m, .p, .ev(tdose, tobs, ss), method = method, returnType = "data.frame")
      # a later observation gives an ordinary hmax
      ref <- rxSolve(m, .p, .ev(tdose, c(tobs, tdose + 2), ss), method = method, returnType = "data.frame")
      expect_equal(s$time, tobs)
      expect_equal(s$central, ref$central[1:2], tolerance = 1e-5)
      expect_equal(s$depot, ref$depot[1:2], tolerance = 1e-5)
    }
    for (method in c("liblsoda", "lsoda", "dop853")) {
      # the reproducer: a lagged steady-state dose
      .check(6, 1, -0.3, method)
      # a steady-state dose without a lag to speak of
      .check(6, 1, -50, method)
      # a late plain dose
      .check(20, 0, -50, method)
    }
  })
})
