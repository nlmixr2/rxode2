rxTest({
  # The implicit methods solve a forward-sensitivity model block by block (src/sensBlock.h): the symbolic Jacobian
  # has the plain states only, the couplings come from differences of dydt() and the names of the blocks, for the
  # models whose equations have the block form (.rxJacPlainOnly()).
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

  test_that("the Jacobian model of a sensitivity model has the plain states only", {
    .df <- function(m, ...) {
      sum(grepl("^df\\(", strsplit(.rxJacStateModel(rxode2(m), ...)$code, "\n")[[1]]))
    }
    expect_equal(.df(.m3), 1L)
    expect_equal(.df(.m2), 4L)
    expect_equal(.df(.m2, full = TRUE), 36L)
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

  test_that("the block form is for equations that have it, not for names", {
    .is <- function(...) .rxJacPlainOnly(rxode2(paste(..., sep = "\n")))
    .a <- "d/dt(a) = -k*a"
    expect_true(.is(.a, "d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__ - a"))
    # equations of its own
    expect_false(.is(.a, "d/dt(rx__sens_a_BY_k__) = -2*k*rx__sens_a_BY_k__ - a"))
    # an adjoint quadrature: it does not read itself
    expect_false(.is("d/dt(a) = -k*a", "d/dt(l) = k*l", "d/dt(rx__sens_a_BY_k__) = l*a"))
    # a plain state that reads a sensitivity
    expect_false(.is("d/dt(a) = -k*a + rx__sens_a_BY_k__", "d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__ - a"))
    # wrong in one branch only
    .if <- function(x) {
      .is(
        "if (t > 3) {",
        .a,
        "d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__ - a",
        "} else {",
        .a,
        paste0("d/dt(rx__sens_a_BY_k__) = -", x, "*rx__sens_a_BY_k__ - a"),
        "}"
      )
    }
    expect_true(.if("k"))
    expect_false(.if("3"))
    # wrong only in the inner else of the outer if, also among more conditions than are combined
    .nest <- function(x, n = 0L) {
      .is(
        paste(sprintf("z%d = ifelse(t > %d, 1, 2)", seq_len(n), seq_len(n)), collapse = "\n"),
        .a,
        "if (t > 3) {",
        "if (t > 5) {",
        "g = k",
        "} else {",
        paste0("g = ", x),
        "}",
        "} else {",
        "g = k",
        "}",
        "d/dt(rx__sens_a_BY_k__) = -g*rx__sens_a_BY_k__ - a"
      )
    }
    for (.n in c(0L, 5L)) {
      expect_true(.nest("k", .n))
      expect_false(.nest("3", .n))
    }
    # a tanh() of the model is no smoothed step, one in the derivative of a comparison is
    expect_false(.is(.a, "d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__ - a + tanh(rx__sens_a_BY_k__)"))
    expect_false(.is(.a, "d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__ - a + tanh(10*rx__sens_a_BY_k__)"))
    expect_false(.is("d/dt(a) = -k*tanh(a)", "d/dt(rx__sens_a_BY_k__) = -tanh(a)"))
    for (.f in c("d/dt(x) = -k*tanh(x)", "d/dt(x) = -k*x*(x > c0)", "d/dt(x) = -k*abs(x - c0)*x")) {
      .s <- rxNorm(rxode2(.f, calcSens = "k"))
      expect_true(.is(.s))
      expect_true(.is(suppressMessages(rxOptExpr(.s))))
    }
    expect_true(.is(.m2))
    expect_true(.is(.m3))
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

  test_that("the plain states' Jacobian is never taken for the whole one", {
    .m <- rxode2("d/dt(x) = -a*x^2; x(0) = 2", calcSens = "a")
    .ev <- et(c(0, 0.1, 1))
    .s <- rxSolve(.m, c(a = 100), .ev, method = "ros4")
    expect_equal(rxModelVars(.s)$trans[["jac"]], "plain")
    .t <- c(0, 0.1, 1)
    for (.me in c("lsoda", "lsode", "bdf", "indLin", "liblsoda", "ros4")) {
      .r <- as.data.frame(rxSolve(.s, .ev, method = .me, atol = 1e-10, rtol = 1e-10))
      expect_equal(.r$rx__sens_x_BY_a__, -4 * .t / (1 + 200 * .t)^2, tolerance = 1e-7)
    }
    .p <- .rxJacStateModel(.m)$obj
    expect_false(.rxGpuHasJac(.p))
    # the whole one from the model that has the plain states' lines, and one that is given
    .f <- .rxJacStateModel(.p, full = TRUE)$obj
    expect_equal(rxModelVars(.f)$trans[["jac"]], "fulluser")
    expect_true(.rxGpuHasJac(.f))
    # without sensitivity states the lines of all states are the whole Jacobian
    expect_equal(rxModelVars(.rxJacStateModel(rxode2("d/dt(x) = -a*x^2"))$obj)$trans[["jac"]], "fulluser")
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

  test_that("the memory estimate counts the block system for every implicit method", {
    .m <- rxode2("d/dt(x) = -a*x", calcSens = "a")
    .est <- function(...) rxMemoryEstimate(et(1:10), model = .m, control = rxControl(cores = 4L, ...))
    for (.me in c("ros4", "radauiia5", "ros6", "iem", "dop853+ros4")) {
      expect_gt(as.numeric(.est(method = .me)$sensBlkWork), 0)
    }
    expect_null(.est(method = "dop853")$sensBlkWork)
  })
})
