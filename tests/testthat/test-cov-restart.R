# how the lsoda family goes on from a record where a covariate changes
rxTest({
  meth <- c("liblsoda", "lsoda", "bdf", "liblsodaadj")

  # the amount at each of times, for a' = u - k a with u linear in each interval
  linearInput <- function(times, k, a0, left, right) {
    h <- diff(times)
    s <- (right - left) / h
    Reduce(
      function(a, j) {
        e <- exp(-k * h[j])
        a * e + left[j] * (1 - e) / k + s[j] * (h[j] / k - (1 - e) / k^2)
      },
      seq_along(h),
      a0,
      accumulate = TRUE
    )
  }

  test_that("a stiff model at its steady state restarts at a covariate jump", {
    k <- 1e5
    m <- rxode2("d/dt(fast) = k * (x - fast); d/dt(slow) = fast - 0.01 * slow; fast(0) = 1; slow(0) = 100")
    for (x in c(0.5, 0.725, 2)) {
      d <- data.frame(time = c(0, 10000, 10024, 10168), evid = 0, x = c(1, x, x, x))
      h <- c(24, 168)
      # slow reads fast = x + (1 - x) exp(-k h) after the jump
      b <- (1 - x) / (0.01 - k)
      slow <- 100 * x + (100 - 100 * x - b) * exp(-0.01 * h)
      for (mt in meth) {
        s <- rxSolve(m, c(k = k), d, covsInterpolation = "locf", method = mt, returnType = "data.frame")
        expect_equal(s$slow, c(100, 100, slow), tolerance = 1e-5, info = paste(mt, x))
        expect_equal(s$fast, c(1, 1, x, x), tolerance = 5e-5, info = paste(mt, x))
      }
    }
  })

  test_that("a switch on time at a record where a linear covariate turns does not stop the solve", {
    m <- rxode2("d/dt(a) = (t > 100) * 500 + x - 0.2 * a; a(0) = 40")
    times <- c(0, 50, 90, 100, 101, 105, 120)
    x <- c(2, 2, 8, 3, 3, 6, 1)
    on <- 500 * (times >= 100)
    n <- length(times)
    exact <- linearInput(times, 0.2, 40, (x + on)[-n], x[-1] + on[-n])
    d <- data.frame(time = times, evid = 0, x = x)
    for (tol in c(1e-8, 1e-10, 1e-12)) {
      for (mt in meth) {
        printed <- capture.output(
          s <- rxSolve(
            m,
            NULL,
            d,
            covsInterpolation = "linear",
            method = mt,
            atol = tol,
            rtol = tol,
            returnType = "data.frame"
          )
        )
        expect_equal(s$a, exact, tolerance = 200 * tol, info = paste(mt, tol))
        # no message of a step that was solved again
        expect_identical(printed, character(0), info = paste(mt, tol))
      }
    }
  })

  test_that("it does not stop the solve after a long last step to that record", {
    # the solver's own time is then short of the record by more than the rounding of its time
    m <- rxode2("d/dt(a) = (t > 100) * 500 + x - k * a; a(0) = 1")
    times <- c(0, 100, 140, 180)
    x <- c(2, 2, 6, 1)
    k <- 1e-4
    exact <- linearInput(times, k, 1, x[-4] + c(0, 500, 500), x[-1] + c(0, 500, 500))
    d <- data.frame(time = times, evid = 0, x = x)
    for (mt in meth) {
      s <- rxSolve(
        m,
        c(k = k),
        d,
        covsInterpolation = "linear",
        method = mt,
        atol = 1e-8,
        rtol = 1e-8,
        returnType = "data.frame"
      )
      expect_equal(s$a, exact, tolerance = 5e-7, info = mt)
    }
  })

  test_that("nor does a switch where a spline covariate turns", {
    m <- rxode2("d/dt(a) = (t > 100) * 500 + x - 0.2 * a; a(0) = 40")
    d <- data.frame(time = c(0, 50, 90, 100, 101, 105, 120), evid = 0, x = c(2, 2, 8, 3, 3, 6, 1))
    for (interp in c("spline", "pchip")) {
      one <- function(method, tol) {
        rxSolve(
          m,
          NULL,
          d,
          covsInterpolation = interp,
          method = method,
          atol = tol,
          rtol = tol,
          returnType = "data.frame"
        )$a
      }
      ref <- one("dop853", 1e-12)
      for (mt in meth) {
        expect_equal(one(mt, 1e-9), ref, tolerance = 5e-8, info = paste(mt, interp))
      }
    }
  })

  # the lines DLSODA or DLSODE print on their own (not the warning of the solve)
  solverLines <- function(...) {
    out <- capture.output(expect_error(rxSolve(..., returnType = "data.frame"), "could not solve"))
    grep("DLSOD[AE]-", out, value = TRUE)
  }

  test_that("a failed solve with a changing covariate keeps the message of the solver", {
    m <- rxode2("d/dt(a) = x - 1e4 * a; d/dt(b) = a * sin(50 * t)")
    d <- data.frame(time = c(0, 1, 2, 3, 60), evid = 0, x = c(1, 1, 2, 2, 5))
    for (mt in c("lsoda", "bdf")) {
      expect_match(
        solverLines(m, NULL, d, covsInterpolation = "linear", method = mt, maxsteps = 200),
        "At current T",
        info = mt
      )
    }
  })

  test_that("an R error in d/dt() does not silence the solver in later solves", {
    fails <- function(a, t) {
      if (t > 5) {
        stop("stopped in d/dt()")
      }
      -a
    }
    m <- rxode2("d/dt(a) = fails(a, t) + x; a(0) = 1")
    later <- rxode2("d/dt(a) = 1 - 1e4 * a; d/dt(b) = a * sin(50 * t)")
    # solved in the generic record loop
    cross <- rxode2("d/dt(a) = 1 - 1e4 * a; d/dt(b) = a * sin(50 * t); ct = crossTime(b - 1)")
    d <- data.frame(time = c(0, 1, 2, 3, 60), evid = 0, x = c(1, 1, 2, 2, 5))
    for (mt in c("lsoda", "bdf")) {
      expect_error(rxSolve(m, NULL, d, covsInterpolation = "linear", method = mt), info = mt)
      expect_match(
        solverLines(later, NULL, d[c("time", "evid")], method = mt, maxsteps = 50),
        "At current T",
        info = mt
      )
      expect_error(rxSolve(m, NULL, d, covsInterpolation = "linear", method = mt), info = mt)
      expect_match(
        solverLines(cross, NULL, d[c("time", "evid")], method = mt, maxsteps = 5),
        "At current T",
        info = mt
      )
    }
  })

  test_that("the adjoint sensitivities are those of the solve that restarts there", {
    d <- data.frame(time = c(0, 50, 90, 100, 101, 105, 120), evid = 0, x = c(2, 2, 8, 3, 3, 6, 1))
    txt <- "d/dt(a) = (t > 100) * 500 + x - k * a; a(0) = 40"
    sens <- function(m, method) {
      rxSolve(
        m,
        c(k = 0.2),
        d,
        covsInterpolation = "linear",
        method = method,
        atol = 1e-10,
        rtol = 1e-10,
        returnType = "data.frame"
      )$rx__sens_a_BY_k__
    }
    adj <- sens(rxode2(.rxAdjointExpand(txt, "k")$text), "liblsodaadj")
    fwd <- sens(rxode2(txt, calcSens = "k"), "dop853")
    expect_equal(adj, fwd, tolerance = 1e-7)
  })

  test_that("the adjoint sensitivities of a state at rest until then are accurate", {
    kin <- 5
    kout <- 0.05
    d <- data.frame(time = c(0, 50, 90, 100, 101, 105, 120, 160), evid = 0, x = c(0, 0, 0, 0, 0.5, 1, 0.2, 0))
    txt <- "R(0) <- kin / kout\nd/dt(R) <- kin * (1 + x) - kout * R + (t > 100) * 50"
    m <- rxode2(.rxAdjointExpand(txt, c("kin", "kout"))$text)
    # dR/dkin follows s' = 1 + x - kout s from 1 / kout
    exact <- linearInput(d$time, kout, 1 / kout, 1 + d$x[-8], 1 + d$x[-1])
    s <- rxSolve(
      m,
      c(kin = kin, kout = kout),
      d,
      covsInterpolation = "linear",
      method = "liblsodaadj",
      atol = 1e-10,
      rtol = 1e-10,
      returnType = "data.frame"
    )
    # within 7e-10; without the displacement of the resting state, off by 1e-4
    expect_lt(max(abs(s$rx__sens_R_BY_kin__ - exact)), 1e-6)
  })

  test_that("they are also accurate where only the second, displaced forward has to restart", {
    # Whether the steps of the solution get past the switch while those of the displaced one do not depends on the
    # step sizes, which can differ between platforms: several sizes of the switch, and the values alone are asserted
    m <- rxode2(
      .rxAdjointExpand(
        "d/dt(g) <- -kg * g\nf(g) <- tF\na(0) <- 0\nd/dt(a) <- (t > 100) * size + x - 2 * a",
        c("kg", "tF")
      )$text
    )
    times <- c(0, 100, 140, 180, 220)
    d <- data.frame(time = c(0, times), evid = c(1, 0, 0, 0, 0, 0), cmt = "g", x = c(0, 0, 0, 1, 0.2, 0))
    d$amt <- 100 * d$evid
    for (size in c(5, 50, 500, 5000)) {
      s <- rxSolve(
        m,
        c(kg = 0.1, tF = 0, size = size),
        d,
        covsInterpolation = "linear",
        method = "liblsodaadj",
        atol = 1e-10,
        rtol = 1e-10,
        returnType = "data.frame"
      )
      # within 2e-10; with the resting states of the next segment off by 8e-5, without the displacement by 5
      expect_lt(max(abs(s$rx__sens_g_BY_tF__ - 100 * exp(-0.1 * times))), 1e-6, label = paste("size", size))
    }
  })

  test_that("a decay with a covariate that changes at every record keeps its values", {
    times <- c(seq(0, 24, by = 0.5), seq(28, 200, by = 4))
    d <- data.frame(time = times, evid = 0, x = 1 + times / 100)
    m <- rxode2("d/dt(a) = -k * x * a; a(0) = 1")
    for (k in c(0.02, 0.1, 0.4)) {
      exact <- exp(-k * c(0, cumsum(d$x[-nrow(d)] * diff(times))))
      for (mt in c(meth, "dop853")) {
        s <- rxSolve(
          m,
          c(k = k),
          d,
          covsInterpolation = "locf",
          method = mt,
          atol = 1e-10,
          rtol = 1e-10,
          returnType = "data.frame"
        )
        # an absolute error: far below atol the solution has no relative accuracy, nor a sign.  Within 3e-8; with the
        # covariate of the next record, or of the middle of the interval, off by 9e-4 or more
        expect_lt(max(abs(s$a - exact)), 1e-6, label = paste("error of", mt, "at k =", k))
      }
    }
  })

  test_that("a steady-state dose after a covariate jump starts as without the jump", {
    m <- rxode2("d/dt(fast) = 1000 * (x - fast); d/dt(slow) = fast - 0.01 * slow; fast(0) = 1; slow(0) = 100")
    one <- function(x0) {
      d <- data.frame(
        time = c(0, 5000, 10000, 10024, 10048),
        evid = c(0, 0, 0, 1, 0),
        amt = c(0, 0, 0, 10, 0),
        cmt = "slow",
        ss = c(0, 0, 0, 1, 0),
        ii = c(0, 0, 0, 24, 0),
        x = c(x0, x0, 0.5, 0.5, 0.5)
      )
      s <- rxSolve(m, NULL, d, covsInterpolation = "locf", returnType = "data.frame")
      unlist(s[nrow(s), c("fast", "slow")])
    }
    # within 2e-14; with a first step left over from the jump, off by 3e-6
    expect_equal(one(1), one(0.5), tolerance = 1e-8)
  })
})
