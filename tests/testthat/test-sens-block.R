rxTest({
  # The implicit methods solve a forward-sensitivity model block by block (src/sensBlock.h): the symbolic Jacobian
  # has the plain states only, the couplings come from differences of dydt() and the names of the blocks.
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
})
