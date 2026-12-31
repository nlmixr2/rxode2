rxTest({
  # The implicit methods solve a forward-sensitivity model block by block (src/sensBlock.h): the symbolic Jacobian
  # has the columns of the plain states only (the diagonal block, and the couplings in the rows of the sensitivity
  # states), for the models whose equations have the block form (.rxJacPlainOnly()).
  .methods <- c("ros4", "ros43", "ros6", "backwardEuler", "gauss6", "iiic6", "radauiia5", "geng5", "sdirk43", "iem")

  # x' = -a x^2 with its derivatives to a up to order 3: x = x0 / (1 + a x0 t)
  .m3 <- "
    d/dt(x) = -a*x^2
    d/dt(rx__sens_x_BY_a__) = -2*a*x*rx__sens_x_BY_a__ - x^2
    d/dt(rx__sens_x_BY_a_BY_a__) = -2*a*x*rx__sens_x_BY_a_BY_a__ - 2*a*rx__sens_x_BY_a__^2 -
      4*x*rx__sens_x_BY_a__
    d/dt(rx__sens_x_BY_a_BY_a_BY_a__) = -2*a*x*rx__sens_x_BY_a_BY_a_BY_a__ -
      6*a*rx__sens_x_BY_a__*rx__sens_x_BY_a_BY_a__ - 6*rx__sens_x_BY_a__^2 - 6*x*rx__sens_x_BY_a_BY_a__
    x(0) = 2
  "
  .exact3 <- function(t, a = 0.3, x0 = 2) {
    .u <- x0 * t
    .d <- 1 + a * .u
    cbind(x0 / .d, -x0 * .u / .d^2, 2 * x0 * .u^2 / .d^3, -6 * x0 * .u^3 / .d^4)
  }
  # two states and two parameters; y does not depend on b, so it has no b sensitivity
  .m2 <- "
    d/dt(y) = -a*y^2
    d/dt(x) = y - b*x/(1 + x)
    d/dt(rx__sens_y_BY_a__) = -2*a*y*rx__sens_y_BY_a__ - y^2
    d/dt(rx__sens_x_BY_a__) = rx__sens_y_BY_a__ - b/(1 + x)^2*rx__sens_x_BY_a__
    d/dt(rx__sens_x_BY_b__) = -b/(1 + x)^2*rx__sens_x_BY_b__ - x/(1 + x)
    d/dt(rx__sens_x_BY_a_BY_b__) = -b/(1 + x)^2*rx__sens_x_BY_a_BY_b__ +
      2*b/(1 + x)^3*rx__sens_x_BY_a__*rx__sens_x_BY_b__ - 1/(1 + x)^2*rx__sens_x_BY_a__
    y(0) = 2
  "

  test_that("the Jacobian model of a sensitivity model has the columns of the plain states only", {
    .df <- function(m, re = "^df\\(", ...) {
      sum(grepl(re, strsplit(.rxJacStateModel(rxode2(m), ...)$code, "\n")[[1]]))
    }
    expect_true(.rxJacPlainOnly(rxode2(.m2)))
    expect_true(.rxJacPlainOnly(rxode2(.m3)))
    .plain <- "^df\\((x|y)\\)"
    .byState <- "/dy\\((x|y)\\)"
    expect_equal(.df(.m3, .plain), 1L)
    expect_equal(.df(.m2, .plain), 4L)
    # every other line is a coupling: a sensitivity state's row by a plain state, zeros left out
    expect_equal(.df(.m3), 4L)
    expect_equal(.df(.m2), 8L)
    expect_equal(.df(.m2, .byState), 8L)
    expect_equal(.df(.m2, full = TRUE), 36L)
    expect_equal(rxModelVars(.rxJacStateModel(rxode2(.m2))$obj)$trans[["jac"]], "coupled")
    # couplings that are all zero still mark the Jacobian as the block one
    .j <- .rxJacStateModel(rxode2("d/dt(x) = -x; d/dt(rx__sens_x_BY_a__) = -rx__sens_x_BY_a__ + 1; x(0) = 1"))
    expect_equal(rxModelVars(.j$obj)$trans[["jac"]], "coupled")
  })

  test_that("a model with its own lines of the plain states gets the couplings", {
    .m <- rxode2(paste0(.m3, "\ndf(x)/dy(x) = -2*a*x\n"))
    expect_equal(rxModelVars(.m)$trans[["jac"]], "plain")
    .s <- as.data.frame(rxSolve(.m, c(a = 0.3), et(c(0, 1, 2, 4)), method = "ros6", atol = 1e-10, rtol = 1e-10))
    expect_equal(unname(as.matrix(.s[, rxModelVars(.m)$state])), unname(.exact3(.s$time)), tolerance = 1e-7)
  })

  test_that("the solve takes the block model also where its lines branch on a zero sensitivity", {
    # the branches must not send the model back to the whole Jacobian
    .rational <- rxode2("d/dt(c) = -vm*c/(km + c); c(0) = 10", calcSens = c("vm", "km"), calcSens2 = c("vm", "km"))
    expect_false(grepl("ifelse(", .rxJacStateModel(.rational)$code, fixed = TRUE))
    .m <- rxode2("d/dt(c) = -vm*c^1.5/(km + c^1.5); c(0) = 10", calcSens = c("vm", "km"), calcSens2 = c("vm", "km"))
    .j <- .rxJacStateModel(.m)
    expect_match(.j$code, "ifelse(", fixed = TRUE)
    expect_true(.rxJacPlainOnly(.j$obj))
    .s <- rxSolve(.m, c(vm = 1, km = 2), et(c(0, 1, 4)), method = "ros4")
    expect_equal(rxModelVars(.s)$trans[["jac"]], "coupled")
  })

  test_that("a model's own lines stay, also where they are not the derivative", {
    # the user's f_y and temporaries, plus the generated couplings
    .m <- rxode2(paste0(
      "rx_expr_rxJacShare_rate ~ 2*a\n",
      sub("d/dt(x) = -a*x^2", "d/dt(x) = -0.5*rx_expr_rxJacShare_rate*x^2", .m3, fixed = TRUE),
      "\ndf(x)/dy(x) = -rx_expr_rxJacShare_rate"
    ))
    .j <- .rxJacStateModel(.m)
    .line <- strsplit(.j$code, "\n")[[1]]
    expect_equal(sum(grepl("^df\\(x\\)/dy\\(x\\)", .line)), 1L)
    expect_match(grep("^df\\(x\\)/dy\\(x\\)", .line, value = TRUE), "rx_expr_rxJacShare_rate")
    expect_equal(sum(grepl("^df\\(rx__sens_", .line)), 3L)
    expect_equal(rxModelVars(.j$obj)$trans[["jac"]], "coupled")
    expect_equal(rxModelVars(.j$obj)$params, rxModelVars(.m)$params)
    # made again from the generated model, the model's temporary is still there
    expect_match(.rxJacDropLines(rxNorm(.j$obj)), "rx_expr_rxJacShare_rate~", fixed = TRUE)
    expect_false(grepl("df(", .rxJacDropLines(rxNorm(.j$obj)), fixed = TRUE))
    .s <- rxSolve(.m, c(a = 0.3), et(c(0, 1)), method = "ros6")
    expect_equal(rxModelVars(.s)$trans[["jac"]], "coupled")
  })

  test_that("a model with hand-written couplings keeps the whole Jacobian", {
    .m <- rxode2(paste0(
      "d/dt(x) = -a*x^2
       d/dt(rx__sens_x_BY_a__) = -2*a*x*rx__sens_x_BY_a__ - x^2
       x(0) = 2
       df(x)/dy(x) = -2*a*x
       df(rx__sens_x_BY_a__)/dy(x) = -2*a*rx__sens_x_BY_a__ - 2*x"
    ))
    expect_equal(rxModelVars(.m)$trans[["jac"]], "fulluser")
  })

  test_that("a switched-off compartment is out of the couplings too", {
    .m <- rxode2(
      "d/dt(d) = -d
       d/dt(x) = d - x
       d/dt(y) = a*x - y
       d/dt(rx__sens_y_BY_a__) = x - rx__sens_y_BY_a__"
    )
    .ev <- et(time = 0.25, cmt = "-x", evid = 2) |>
      et(time = 0.5, amt = 1, cmt = "d") |>
      et(c(0, 0.75))
    .s <- rxSolve(.m, c(a = 0), .ev, method = "ros6", hmin = 0.25)
    expect_equal(rxModelVars(.s)$trans[["jac"]], "coupled")
    expect_equal(.s$x, c(0, 0))
    expect_equal(.s$y, c(0, 0))
    expect_equal(.s$rx__sens_y_BY_a__, c(0, 0))
  })

  test_that("an infinite derivative times a zero sensitivity is 0, beside the finite terms", {
    # d(s')/dx = 1 + 0.75*k*s/sqrt(x) at x = 0, s = 0
    .m <- rxode2(
      "d/dt(x) = 1 + a*x + k*x^1.5
       d/dt(rx__sens_x_BY_a__) = x + (a + 1.5*k*x^0.5)*rx__sens_x_BY_a__"
    )
    .f <- function(method, ...) {
      rxSolve(.m, c(a = -1, k = 0), et(c(0, 0.25)), method = method, safePow = FALSE, safeZero = FALSE, ...)
    }
    .r <- .f("dop853", atol = 1e-12, rtol = 1e-12)
    expect_equal(.f("ros6", hmin = 0.25)$rx__sens_x_BY_a__, .r$rx__sens_x_BY_a__, tolerance = 1e-5)
  })

  test_that("every implicit method converges with its order on sensitivities up to the third", {
    .et <- et(c(0, 1, 2, 4))
    .m <- rxode2(.m3)
    .err <- function(...) {
      .s <- as.data.frame(rxSolve(.m, c(a = 0.3), .et, maxsteps = 1e6, ...))
      max(abs(as.matrix(.s[, .m$state]) - .exact3(.s$time)))
    }
    .order <- c(ros6 = 6, backwardEuler = 1, gauss6 = 6, iiic6 = 6, radauiia5 = 5, geng5 = 5, iem = 1)
    for (.me in names(.order)) {
      .h <- if (.order[[.me]] == 1) c(0.02, 0.01, 0.005) else c(0.5, 0.25, 0.125)
      .e <- vapply(.h, function(h) .err(method = .me, hmin = h), 0)
      # the coarsest step of ros6 is not yet in its asymptotic range (order 5.0, with the exact Jacobian too)
      expect_gt(log2(.e[2] / .e[3]), .order[[.me]] - 0.5)
      expect_gt(log2(.e[1] / .e[2]), .order[[.me]] - 1.1)
    }
    for (.me in c("ros4", "ros43", "sdirk43")) {
      expect_lt(.err(method = .me, atol = 1e-10, rtol = 1e-10), 1e-8)
    }
  })

  test_that("a pruned block and a mixed second-order block", {
    .et <- et(c(0, 1, 2, 4))
    .m <- rxode2(.m2)
    .p <- c(a = 0.3, b = 0.7)
    .st <- .m$state
    .r <- as.matrix(as.data.frame(rxSolve(.m, .p, .et, method = "dop853", atol = 1e-12, rtol = 1e-12))[, .st])
    for (.me in .methods) {
      .o1 <- .me %in% c("backwardEuler", "iem")
      .s <- rxSolve(
        .m,
        .p,
        .et,
        method = .me,
        atol = 1e-10,
        rtol = 1e-10,
        maxsteps = 1e6,
        hmin = if (.o1) 1e-3 else 0.02
      )
      expect_equal(as.matrix(as.data.frame(.s)[, .st]), .r, tolerance = if (.o1) 2e-3 else 1e-7)
    }
  })

  # errors against dop853, relative to the largest value of each state
  .against <- function(m, p, ev, method, tol = 1e-9, hmin = 0.02) {
    .f <- function(me, a) {
      .s <- rxSolve(m, p, ev, method = me, atol = a, rtol = a, hmin = hmin, maxsteps = 1e6)
      as.matrix(as.data.frame(.s)[, m$state])
    }
    .r <- .f("dop853", 1e-12)
    max(abs(t(.f(method, tol) - .r)) / (apply(abs(.r), 2, max) + 1e-8))
  }
  .rosenbrock <- c("ros4", "ros43", "ros6", "ros54p")

  test_that("a state that starts at zero in a fractional power, a logarithm or a Hill term", {
    .m <- rxode2(
      "d/dt(d) = -ka*d
       d/dt(c) = ka*d - vm*c^g/(km^g + c^g)
       d/dt(e) = c^1.5 - ke*e/(1 + e)
       d/dt(u) = ke + log(1 + e) - a*u^2.5
       d(0) = 10",
      calcSens = c("vm", "g", "a")
    )
    expect_true(.rxJacPlainOnly(.m))
    .p <- c(ka = 1, vm = 3, km = 2, g = 2.7, ke = 0.5, a = 0.4)
    for (.me in .rosenbrock) {
      expect_lt(.against(.m, .p, et(c(0, 0.5, 1, 2, 4)), .me), if (.me == "ros6") 1e-5 else 1e-7)
    }
    expect_lt(.against(.m, .p, et(c(0, 0.5, 1, 2, 4)), "iem", hmin = 0.002), 0.01)
  })

  test_that("the block solve takes the matrix of the whole Jacobian", {
    # the same method with the dense solve of every df()/dy() line of the sensitivity model: equal to rounding
    .m <- rxode2("d/dt(d) = -d; d/dt(x) = d - b*x^2/(1 + x^2)", calcSens = "b", calcSens2 = "b")
    .full <- .rxJacStateModel(.m, full = TRUE)$obj
    expect_equal(rxModelVars(.rxJacStateModel(.m)$obj)$trans[["jac"]], "coupled")
    expect_equal(rxModelVars(.full)$trans[["jac"]], "fulluser")
    .ev <- et(amt = 100, cmt = "d") |> et(c(0, 0.5, 1, 2))
    for (.me in .rosenbrock) {
      .f <- function(m) {
        as.matrix(as.data.frame(rxSolve(m, c(b = 5), .ev, method = .me, atol = 1e-9, rtol = 1e-9, hmin = 0.01))[,
          .m$state
        ])
      }
      expect_equal(.f(.m), .f(.full), tolerance = 1e-11)
    }
  })

  test_that("states of very different size, and a stiff one", {
    .m <- rxode2(
      "d/dt(d) = -ka*d
       d/dt(x) = ka*d*1e-14 - b*x/(1e-9 + x)
       d(0) = 1.6514e5",
      calcSens = "b"
    )
    .p <- c(ka = 1, b = 5e-10)
    .f <- function(...) as.matrix(as.data.frame(rxSolve(.m, .p, et(c(0, 0.5, 1, 2)), maxsteps = 1e6, ...))[, .m$state])
    .r <- .f(method = "dop853", atol = 1e-20, rtol = 1e-12)
    for (.me in c("ros4", "ros43", "ros54p")) {
      .d <- abs(.f(method = .me, atol = 1e-18, rtol = 1e-9) - .r)
      expect_lt(max(t(.d) / (apply(abs(.r), 2, max) + 1e-30)), 1e-7)
    }
    # the step is long against the time constant: h f is much larger than the state
    .m <- rxode2("d/dt(x) = -k*x/(1 + x); x(0) = 1", calcSens = "k")
    .s <- as.data.frame(rxSolve(.m, c(k = 1e4), et(c(0, 1e-4, 1e-3, 1)), method = "ros6", hmin = 1e-4))
    expect_true(all(is.finite(as.matrix(.s))))
    expect_lt(abs(.s$x[4]), 1e-8)
  })

  test_that("models with such names and other equations are solved with the whole Jacobian", {
    .ev <- et(c(0, 0.5, 1, 2))
    # a third-order block that reads a first-order one through a pair block without states
    .m4 <- rxode2(
      "d/dt(y1) = -a*y1
       d/dt(y2) = b*c*y1 - y2
       d/dt(rx__sens_y1_BY_a__) = -a*rx__sens_y1_BY_a__ - y1
       d/dt(rx__sens_y2_BY_a__) = b*c*rx__sens_y1_BY_a__ - rx__sens_y2_BY_a__
       d/dt(rx__sens_y2_BY_b__) = c*y1 - rx__sens_y2_BY_b__
       d/dt(rx__sens_y2_BY_c__) = b*y1 - rx__sens_y2_BY_c__
       d/dt(rx__sens_y2_BY_a_BY_b_BY_c__) = rx__sens_y1_BY_a__ - rx__sens_y2_BY_a_BY_b_BY_c__
       y1(0) = 2"
    )
    expect_false(.rxJacPlainOnly(.m4))
    expect_lt(.against(.m4, c(a = 0.3, b = 0.7, c = 1.2), .ev, "ros6", hmin = 0.1), 1e-8)
    .m5 <- rxode2(
      "d/dt(a) = 0
       d/dt(rx__sens_a_BY_k__) = -500*rx__sens_a_BY_k__
       a(0) = 1
       rx__sens_a_BY_k__(0) = 1"
    )
    .m6 <- rxode2(
      "d/dt(a) = -k*a + rx__sens_a_BY_k__
       d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__ - a
       a(0) = 1"
    )
    for (.me in c(.rosenbrock, "radauiia5")) {
      expect_lt(.against(.m5, c(z = 1), .ev, .me), 1e-7)
      expect_lt(.against(.m6, c(k = 1), .ev, .me), 1e-7)
    }
  })

  test_that("a compartment switched off, and models solved in turn", {
    .m <- rxode2(
      "d/dt(d) = -ka*d
       d/dt(c) = ka*d - vm*c/(km + c)
       d/dt(e) = c^1.5 - ke*e",
      calcSens = c("ka", "vm")
    )
    .p <- c(ka = 1, vm = 3, km = 2, ke = 0.5)
    .ev <- et(amt = 10, cmt = "d") |>
      et(time = 1.5, cmt = "-e", evid = 2) |>
      et(c(0, 0.5, 1, 2, 4, 6))
    for (.me in c("ros4", "ros54p", "sdirk43")) {
      expect_lt(.against(.m, .p, .ev, .me), 1e-5)
    }
    .m2b <- rxode2("d/dt(x) = -k*x^2; d/dt(y) = k*x^2 - y; x(0) = 3")
    .solve <- function(i, me) {
      if (i == 1L) {
        as.data.frame(rxSolve(.m, .p, .ev, method = me))
      } else {
        as.data.frame(rxSolve(.m2b, c(k = 0.3), et(0:4), method = me))
      }
    }
    for (.me in c("ros4", "radauiia5")) {
      .one <- .solve(1L, .me)
      .two <- .solve(2L, .me)
      expect_identical(.solve(1L, .me), .one)
      expect_identical(.solve(2L, .me), .two)
    }
  })
})
