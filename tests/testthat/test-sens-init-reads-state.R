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

  # the value and sensitivities of state b, whose x(0) alone matters, at time 0
  .at0 <- function(txt, p) {
    x <- rxSolve(rxode2(txt), p, et(0:1), returnType = "data.frame", atol = 1e-12, rtol = 1e-12)
    unlist(x[1, grepl("^b$|^rx__sens_b_", names(x))])
  }

  test_that("a state with a numeric and an expression x(0) line is one that inis() sets", {
    skip_if_not_installed("symengine")
    txt <- "d/dt(b) <- -k*b\nd/dt(r) <- -k*r\nr(0) <- 0\nr(0) <- exp(tb)\nb(0) <- 2*r"
    p <- c(k = 0.3, tb = 2)
    expect_equal(.at0(rxode2(txt, calcSens = "tb"), p)[["rx__sens_b_BY_tb__"]], 2 * exp(2))
    expect_equal(.at0(rxSensMatExp(txt, "tb"), p)[["rx__sens_b_BY_tb__"]], 2 * exp(2))
  })

  test_that("a variable an initial condition reads keeps the value of its own line", {
    skip_if_not_installed("symengine")
    ode <- "d/dt(a) <- -0.1*a\nd/dt(b) <- -0.2*b\n"
    for (i in list(list("tmp <- 2*a\na(0) <- 10*k\n", 1), list("a(0) <- 10*k\ntmp <- 2*a\n", 21))) {
      txt <- paste0(ode, i[[1]], "b(0) <- tmp + k")
      s <- .at0(rxSensMatExp(txt, "k"), c(k = 1))
      expect_equal(s[["b"]], i[[2]])
      expect_equal(s[["rx__sens_b_BY_k__"]], i[[2]])
      x <- .rxAdjointSolve(rxode2(txt), c(k = 1), et(c(1, 3, 10)), "k", c(1, 3, 10))
      expect_equal(as.numeric(x$rx__sens_b_BY_k__), i[[2]] * exp(-0.2 * c(1, 3, 10)), tolerance = 1e-5)
    }
  })

  test_that("third-order and symmetric layouts chain the state an initial condition reads", {
    skip_if_not_installed("symengine")
    v <- c("k", "tb")
    p <- c(k = 0.3, tb = 2)
    # b is set again at the steady-state dose, from a(3) = tb * 5 * exp(-3 * k)
    txt <- "d/dt(d) <- -d\nd/dt(a) <- -k*a\nd/dt(b) <- 0\nb(0) <- k*a"
    ev <- et(amt = 5, cmt = "a") |> et(time = 3, amt = 1, cmt = "d", ii = 12, ss = 1) |> et(4)
    ref <- quote(k * tb * 5 * exp(-3 * k))
    txt <- paste0(txt, "\nf(a) <- tb")
    check <- function(m, ...) {
      x <- rxSolve(m, p, ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame", ...)
      n <- grep("^rx__sens_b_BY_", names(x), value = TRUE)
      for (c1 in n) {
        d <- ref
        for (y in strsplit(sub("__$", "", sub("^rx__sens_b_BY_", "", c1)), "_BY_")[[1]]) {
          d <- D(d, y)
        }
        expect_equal(x[[c1]], eval(d, as.list(p)), tolerance = 1e-5, info = c1)
      }
      length(n)
    }
    expect_equal(check(rxode2(txt, calcSens = v, calcSens2 = v, calcSens3 = v)), 14L)
    expect_equal(check(rxode2(rxSensMatExp(txt, v, v, v)), method = "indLin"), 14L)
    withr::local_options(rxode2.sensSymmetric = TRUE)
    expect_equal(check(rxode2(txt, calcSens = v, calcSens2 = v)), 5L)
  })
})
