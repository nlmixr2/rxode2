rxTest({
  # second and third order of f() reading a covariate through a modeled lag,
  # with addl repeats: the covariate's first to third time derivatives at the
  # arrival (exact for linear, spline and pchip) for each addlKeepsCov
  .ev <- data.frame(
    time = c(0, 1, 2, 2.5, 4, 5, 6.5, 8, 9.5, 12, 14),
    evid = c(1, rep(0, 10)),
    amt = c(320, rep(0, 10)),
    ii = c(4, rep(0, 10)),
    addl = c(2, rep(0, 10)),
    cmt = c("depot", rep(NA, 10)),
    id = 1L
  )
  .ev$WT <- .esCovWt(.ev$time)
  .ob <- .ev$time[.ev$evid == 0]
  .txt <- "d/dt(depot) = -exp(tka)*depot
d/dt(central) = exp(tka)*depot - exp(tcl-tv)*central
f(depot) = exp(tf + b*WT/100)
alag(depot) = exp(tl)"
  .p <- c(tka = log(1.2), tcl = log(3), tv = log(30), tf = 0.1, b = 1, tl = log(3))

  for (.akc in c(FALSE, TRUE)) {
    test_that(paste("second and third order, addlKeepsCov =", .akc), {
      for (.ci in .esCovInterp) {
        .w <- .esCovHigher(.txt, .ev, .p, c("tf", "b", "tl"), .ob, addlKeepsCov = .akc, covsInterpolation = .ci)
        expect_gt(.w[["n2"]], 0)
        expect_gt(.w[["n3"]], 0)
        expect_lt(.w[["second"]], 1e-6, label = paste(.ci, "second order"))
        expect_lt(.w[["third"]], 1e-6, label = paste(.ci, "third order"))
      }
    })
  }
})
