test_that("a dense solve stops at an mtime() record", {
  skip_on_cran()
  mod <- rxode2({
    ltsw <- 1
    mtime(tsw) <- exp(ltsw)
    d/dt(a) <- ifelse(t >= tsw, -2 * a, -0.1 * a)
  })
  ev <- et(amt = 10, cmt = "a") |> et(c(1, 2, 3, 4, 6))
  ts <- c(1, 2, 3, 4, 6)
  tsw <- exp(1)
  exact <- 10 * exp(-0.1 * pmin(ts, tsw)) * exp(-2 * pmax(ts - tsw, 0))
  for (meth in c("bs", "dop5", "dop853", "ros4", "cvode")) {
    for (dn in c(FALSE, TRUE)) {
      s <- rxSolve(mod, ev, method = meth, dense = dn, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
      s <- s[s$time %in% ts, ]
      expect_equal(s$a, exact, tolerance = 1e-6, label = paste(meth, "dense =", dn))
    }
  }
})
