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
        expect_equal(s$slow, c(100, 100, slow), tolerance = 2e-6, info = paste(mt, x))
        expect_equal(s$fast, c(1, 1, x, x), tolerance = 1e-5, info = paste(mt, x))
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
        expect_equal(s$a, exact, tolerance = 50 * tol, info = paste(mt, tol))
        # no message of a step that was solved again
        expect_identical(printed, character(0), info = paste(mt, tol))
      }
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
        # an absolute error: far below atol the solution has no relative accuracy, nor a sign
        expect_lt(max(abs(s$a - exact)), 5e-8)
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
    expect_equal(one(1), one(0.5), tolerance = 1e-10)
  })
})
