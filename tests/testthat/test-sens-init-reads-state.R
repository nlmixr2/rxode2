rxTest({
  test_that("sensitivities of an initial condition that reads another state", {
    skip_if_not_installed("symengine")
    txt <- "d/dt(a) <- -0.1*a\nd/dt(b) <- -0.2*b\na(0) <- 10*k\nb(0) <- 2*a + k\n"
    s <- rxode2(txt, calcSens = "k", eventSens = "jump")
    x <- rxSolve(s, c(k = 1), et(c(0.4, 3, 10)), returnType = "data.frame")
    # b(0) = 21 k
    expect_equal(x$rx__sens_b_BY_k__, 21 * exp(-0.2 * x$time), tolerance = 1e-6)
  })

  test_that("the state an initial condition reads may have a dot in its name", {
    skip_if_not_installed("symengine")
    txt <- "d/dt(a.x) <- -0.1*a.x\nd/dt(b) <- -0.2*b\na.x(0) <- 10*k\nb(0) <- 2*a.x + k\n"
    s <- rxode2(txt, calcSens = "k", eventSens = "jump")
    x <- rxSolve(s, c(k = 1), et(c(0.4, 3, 10)), returnType = "data.frame")
    expect_equal(x$rx__sens_b_BY_k__, 21 * exp(-0.2 * x$time), tolerance = 1e-6)
  })

  test_that("an initial condition reads zero from its own state and from one set after it", {
    skip_if_not_installed("symengine")
    for (.i in c("b(0) <- k*a + k\na(0) <- 10*k\n", "a(0) <- 10*k\nb(0) <- k*b + k\n")) {
      s <- rxode2(paste0("d/dt(a) <- -0.1*a\nd/dt(b) <- -0.2*b\n", .i), calcSens = "k", eventSens = "jump")
      x <- rxSolve(s, c(k = 1), et(c(0, 3, 10)), atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
      expect_equal(x$b, exp(-0.2 * x$time), tolerance = 1e-6)
      expect_equal(x$rx__sens_b_BY_k__, exp(-0.2 * x$time), tolerance = 1e-6)
    }
  })

  test_that("an initial condition follows the sensitivities of a state it reads and inis() does not set", {
    skip_if_not_installed("symengine")
    # `a` has a numeric x(0) or none, so a steady-state dose sets b from its current value
    p <- c(k = 0.3, tb = 2)
    v <- names(p)
    ev <- et(amt = 1, cmt = "a") |> et(time = 3, amt = 10, cmt = "d", ii = 12, ss = 1) |> et(c(0, 1, 4, 8))
    solve <- function(m, q, ...) {
      rxSolve(
        m,
        ev,
        q,
        atol = 1e-12,
        rtol = 1e-12,
        ssAtol = 1e-11,
        ssRtol = 1e-11,
        returnType = "data.frame",
        ...
      )
    }
    fd <- function(m, n, col, ...) {
      u <- d <- p
      u[n] <- u[n] + 1e-5
      d[n] <- d[n] - 1e-5
      (solve(m, u, ...)[[col]] - solve(m, d, ...)[[col]]) / 2e-5
    }
    for (i in c("a(0) <- 10\n", "")) {
      txt <- paste0("d/dt(d) <- -k*d\nd/dt(a) <- -k*a + 0.1*tb\nd/dt(b) <- 0\n", i, "b(0) <- 2*a^2*k")
      m <- rxode2(txt)
      check <- function(m1, m2, ...) {
        s <- solve(m2, p, ...)
        for (x in v) {
          s1 <- paste0("rx__sens_b_BY_", x, "__")
          expect_equal(s[[s1]], fd(m, x, "b", ...), tolerance = 1e-5, info = paste(i, s1))
          for (y in v) {
            s2 <- paste0("rx__sens_b_BY_", x, "_BY_", y, "__")
            expect_equal(s[[s2]], fd(m1, y, s1, ...), tolerance = 1e-5, info = paste(i, s2))
          }
        }
      }
      m1 <- rxode2(txt, calcSens = v)
      m2 <- rxode2(txt, calcSens = v, calcSens2 = v)
      check(m1, m2)
      check(m1, m2, inits = c(a = 20))
      check(rxode2(rxSensMatExp(txt, v)), rxode2(rxSensMatExp(txt, v, v)), method = "indLin")
      withr::with_options(list(rxode2.sensPrune = TRUE), check(m1, rxode2(txt, calcSens = v, calcSens2 = v)))
    }
  })

  test_that("the continuous adjoint follows the state an initial condition reads", {
    skip_if_not_installed("symengine")
    for (i in c("a(0) <- 10*k\nb(0) <- 2*a + k", "a(0) <- 10\nb(0) <- 2*a*k + k")) {
      m <- rxode2(paste0("d/dt(a) <- -0.1*a\nd/dt(b) <- -0.2*b\n", i))
      x <- .rxAdjointSolve(m, c(k = 1), et(c(1, 3, 10)), "k", c(1, 3, 10))
      expect_equal(as.numeric(x$rx__sens_b_BY_k__), 21 * exp(-0.2 * c(1, 3, 10)), tolerance = 1e-5)
    }
  })
})
