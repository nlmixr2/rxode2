rxTest({
  # needSort holds one bit per dosing property the solve must sort by and read
  # again: f() and mtime() 1, alag() 2, dur() 4, rate() 8, past() 16
  test_that("rxModelVars()$needSort does not depend on the order of the statements", {
    .st <- c(
      "alag(depot) <- 0.6",
      "f(depot) <- 0.8",
      "dur(depot) <- 2",
      "rate(central) <- 3",
      "mtime(mt) <- 5",
      "past(central, 1) <- 0"
    )
    .base <- "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - k * central + delay(central, 1)"
    .idx <- as.matrix(expand.grid(rep(list(seq_along(.st)), length(.st))))
    .idx <- .idx[apply(.idx, 1, function(.r) !anyDuplicated(.r)), , drop = FALSE]
    expect_identical(nrow(.idx), 720L)
    .ns <- apply(.idx, 1, function(.r) rxModelVars(paste(c(.base, .st[.r]), collapse = "\n"))$needSort)
    expect_identical(unique(.ns), 31L)
  })

  test_that("a state-dependent alag() and dur() written before an mtime() are read at the dose", {
    # s decays from 4; the bolus into a lands at 2 + s(2), and the modeled
    # infusion into b lasts 1 + s(2).  Without their bits the solve used s(0).
    .m <- rxode2({
      s(0) <- 4
      d/dt(s) <- -0.5 * s
      d/dt(a) <- 0
      d/dt(b) <- 0
      alag(a) <- s
      dur(b) <- 1 + s
      mtime(mt) <- 20
    })
    .obs <- c(1, 3, 4, 5, 6, 7, 10)
    .d <- rbind(
      data.frame(id = 1, time = 2, evid = 1, cmt = c("a", "b"), amt = 10, rate = c(0, -2)),
      data.frame(id = 1, time = .obs, evid = 0, cmt = "a", amt = 0, rate = 0)
    )
    .s2 <- 4 * exp(-1)
    for (.meth in c("liblsoda", "dop853")) {
      .s <- rxSolve(.m, .d, method = .meth, durAtDoseTime = TRUE, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
      .s <- .s[.s$time %in% .obs, ]
      expect_equal(.s$a, 10 * (.obs >= 2 + .s2), label = paste(.meth, "a"))
      expect_equal(.s$b, pmin(pmax(.obs - 2, 0) * 10 / (1 + .s2), 10), tolerance = 1e-7, label = paste(.meth, "b"))
    }
  })
})
