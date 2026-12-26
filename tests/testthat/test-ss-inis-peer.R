rxTest({
  ## nlmixr2est solves narrower peer models inside the pool of the widest one; x(0) set before a
  ## steady-state bolus (#2898) is the peer's, not the pool model's (which wrote past the peer's states)
  test_that("a peer's x(0) before a steady-state dose is its own", {
    .pool <- rxode2({
      param(ka, kel)
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - kel * center
      d/dt(p1) <- kel * center - p1
      d/dt(p2) <- kel * center - p2
      d/dt(p3) <- kel * center - p3
      d/dt(p4) <- kel * center - p4
      center(0) <- 100 * ka
      p1(0) <- ka
      p2(0) <- 2 * ka
      p3(0) <- 3 * ka
      p4(0) <- 4 * ka
    })
    .peer <- rxode2({
      param(ka, kel)
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - kel * center
      d/dt(z) <- 0
      center(0) <- 5 * ka
      z(0) <- 7 * ka
    })
    rxAssignPtr(.peer)
    .p <- c(ka = 1, kel = 0.2)
    for (.ss in 1:2) {
      rxAssignPtr(.peer)
      .ev <- et(amt = 100, ii = 24, ss = .ss, cmt = "depot") |>
        et(c(0.5, 1, 2, 4, 8, 12, 24)) |>
        et(id = 1:2)
      .ref <- rxSolve(.peer, .p, .ev, ssReset = FALSE, atol = 1e-10, rtol = 1e-10)
      invisible(rxSolve(.pool, .p, .ev, ssReset = FALSE, atol = 1e-10, rtol = 1e-10))
      .got <- .Call("_rxode2_rxPeerSolveTest", rxModelVars(.peer), 3L, PACKAGE = "rxode2")
      .got <- .got[.got[, 2] == 0, , drop = FALSE]
      expect_equal(.got[, 3], .ref$depot, tolerance = 1e-6, label = paste("depot, ss", .ss))
      expect_equal(.got[, 4], .ref$center, tolerance = 1e-6, label = paste("center, ss", .ss))
      expect_equal(.got[, 5], .ref$z, tolerance = 1e-6, label = paste("z, ss", .ss))
    }
  })
})
