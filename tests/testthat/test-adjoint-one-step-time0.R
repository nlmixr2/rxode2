rxTest({
  test_that("one-step adjoints read a rate guarded at time 0 at 0", {
    .e <- et(c(0, 0.5, 1, 4))
    .t <- c(0, 0.5, 1, 4)
    # H(t) = sqrt(t): x = exp(-lam * sqrt(t))
    .m <- "h=0\nif (t>0) h=0.5*t^(-0.5)\nd/dt(x)=-lam*h*x\nx(0)=1"
    .a <- rxSolveAdjointRk4(
      .m,
      .e,
      params = c(lam = 0.3),
      calcSens = "lam",
      method = "dop853s",
      atol = 1e-8,
      rtol = 1e-8
    )
    expect_equal(.a$x, exp(-0.3 * sqrt(.t)), tolerance = 1e-5)
    expect_equal(.a$rx__sens_x_BY_lam__, -sqrt(.t) * exp(-0.3 * sqrt(.t)), tolerance = 1e-5)
    .m <- "h=1\nif (t>0) h=sin(t)*sin(t)/(t*t)\nd/dt(x)=-lam*h*x\nx(0)=1"
    .ref <- rxSolve(rxode2(.m), c(lam = 0.3), .e, method = "dop853", atol = 1e-12, rtol = 1e-12)$x
    for (.me in c("dop853s", "ros43s", "ros6s")) {
      .a <- rxSolveAdjointRk4(.m, .e, params = c(lam = 0.3), calcSens = "lam", method = .me, atol = 1e-8, rtol = 1e-8)
      expect_equal(.a$x, .ref, tolerance = 1e-6, info = .me)
      expect_equal(.a$rx__sens_x_BY_lam__, log(.ref) / 0.3 * .ref, tolerance = 1e-6, info = .me)
    }
  })

  test_that("an mtime() above a hidden d/dt(x)~ stays above it", {
    .p <- c(k = 1, ke = 0.3)
    .e <- data.frame(
      time = c(0, 1, 3, 5, 9),
      amt = c(100, 0, 0, 0, 0),
      ii = c(12, 0, 0, 0, 0),
      ss = c(1, 0, 0, 0, 0),
      evid = c(1, 0, 0, 0, 0),
      cmt = c("x", "y", "y", "y", "y")
    )
    .m <- "mtime(m1)=2\nd/dt(x)~-k*x*(1+(t>m1))\nd/dt(y)=k*x-ke*y"
    .ref <- rxSolve(rxode2(.m), .p, .e, method = "dop853", atol = 1e-10, rtol = 1e-10)$y
    for (.me in c("dop853s", "ros4s")) {
      .a <- rxSolveAdjointRk4(.m, .e, params = .p, calcSens = names(.p), method = .me, atol = 1e-9, rtol = 1e-9)
      expect_equal(.a$y, .ref, tolerance = 1e-6, info = .me)
    }
  })
})
