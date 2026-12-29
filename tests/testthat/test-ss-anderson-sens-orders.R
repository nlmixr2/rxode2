rxTest({
  # rxControl(ssMethod = "anderson") solves the orders of the sensitivities in turn, lowest first
  .txt <- "
    ka <- 1.2
    d/dt(depot) <- -ka * depot
    d/dt(center) <- ka * depot - cl / v * center
    cp <- center / v
  "
  .pars <- c(cl = 2e-4, v = 30)

  test_that("the orders of a sensitivity are accelerated in turn, whatever the output times", {
    .m <- rxode2(.txt, calcSens = "cl", calcSens2 = "cl", calcSens3 = "cl")
    .e <- quote(100 * exp(-cl / 30 * t) / (1 - exp(-cl / 30 * 24)))
    .d3 <- D(D(D(.e, "cl"), "cl"), "cl")
    # the output times set the largest solver step, hence the round-off of a cycle: fitted all together, the four
    # orders' repeated eigenvalue made the accelerator give up for some of them
    for (.tm in list(c(1, 4), c(1, 4, 12, 24))) {
      .ev3 <- et(amt = 100, cmt = "center", ii = 24, ss = 1) |> et(.tm, cmt = "center")
      .ref <- vapply(.tm, function(t) eval(.d3, list(cl = 2e-4, t = t)), numeric(1))
      for (.tol in c(1e-6, 1e-8)) {
        expect_no_warning(
          .aa <- as.data.frame(rxSolve(
            .m,
            .pars,
            .ev3,
            atol = 1e-12,
            rtol = 1e-12,
            maxSS = 300L,
            ssMethod = "anderson",
            ssRtol = .tol
          ))
        )
        expect_equal(.aa$rx__sens_center_BY_cl_BY_cl_BY_cl__, .ref, tolerance = 1e-4)
      }
    }
  })

  test_that("the orders still to be solved do not hold up the ones below them", {
    # q lowers the elimination rate, so the sensitivities start positive: extrapolated with the fit of the orders below,
    # they left the accelerator's bounds (or went negative and shortened the step to nothing) and it gave up
    .m <- rxode2("d/dt(x) <- -k0 * exp(-q) * x", calcSens = "q", calcSens2 = "q", calcSens3 = "q")
    .e <- quote(exp(-k0 * exp(-q) * t) / (1 - exp(-k0 * exp(-q))))
    .tm <- c(0.2, 0.5)
    .ev1 <- et(amt = 1, cmt = "x", ii = 1, ss = 1) |> et(.tm, cmt = "x")
    for (.p in list(c(k0 = 3e-4, q = 0), c(k0 = 1e-3, q = 0.3), c(k0 = 3e-4, q = 0.3))) {
      expect_no_warning(
        .aa <- as.data.frame(rxSolve(.m, .p, .ev1, atol = 1e-12, rtol = 1e-12, maxSS = 300L, ssMethod = "anderson"))
      )
      .d <- .e
      for (.v in c("x", paste0("rx__sens_x", strrep("_BY_q", 1:3), "__"))) {
        .ref <- vapply(.tm, function(t) eval(.d, c(as.list(.p), t = t)), numeric(1))
        expect_equal(.aa[[.v]], .ref, tolerance = 1e-4)
        .d <- D(.d, "q")
      }
    }
  })

  test_that("a steady state that depends on the way there keeps its sensitivities", {
    .ev1 <- et(amt = 1, cmt = "x", ii = 1, ss = 1) |> et(1)
    # y only collects what q gives off: y = p/kq, whatever the accelerator skips
    .m <- rxode2("d/dt(x) = -x\nd/dt(q) = -kq*q\nq(0) = 1\nd/dt(y) = p*q", calcSens = "p")
    for (.kq in c(0.1, 0.02)) {
      .aa <- as.data.frame(rxSolve(.m, c(kq = .kq, p = 1), .ev1, ssMethod = "anderson"))
      expect_equal(.aa$y, 1 / .kq, tolerance = 1e-5)
      expect_equal(.aa$rx__sens_y_BY_p__, 1 / .kq, tolerance = 1e-5)
    }
    # all of aa and cc ends in bb
    .m <- rxode2(
      paste(
        "d/dt(x) = -x",
        "d/dt(aa) = -ka*aa",
        "d/dt(bb) = ka*aa + kc*cc",
        "d/dt(cc) = -kc*cc",
        "aa(0) = 1",
        "cc(0) = 1",
        sep = "\n"
      ),
      calcSens = c("ka", "kc")
    )
    .aa <- as.data.frame(rxSolve(.m, c(ka = 0.1, kc = 0.1), .ev1, ssMethod = "anderson"))
    expect_equal(.aa$bb, 2, tolerance = 1e-5)
    expect_lt(max(abs(c(.aa$rx__sens_bb_BY_ka__, .aa$rx__sens_bb_BY_kc__))), 1e-5)
    # the derivative keeps growing: there is no steady state to report
    .m <- rxode2("d/dt(x) = -x\nd/dt(y) = p - k*z\nd/dt(z) = p - b*z", calcSens = "p")
    expect_warning(
      rxSolve(
        .m,
        c(p = 0, b = 1e-5, k = 9.99e-6),
        .ev1,
        atol = 1e-12,
        rtol = 1e-12,
        maxSS = 2000L,
        ssMethod = "anderson"
      ),
      "maxSS"
    )
  })
})
