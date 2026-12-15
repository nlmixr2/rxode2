rxTest({
  ## u_t = D u_xx on [0, 1], u(0) = u(1) = 0, u(x, 0) = sin(pi x):
  ## u = exp(-D pi^2 t) sin(pi x)
  .diffErr <- function(n) {
    .m <- rxode2(paste0("
      grid(x, from = 0, to = 1, n = ", n, ")
      d/dt(C[x]) = D * d2x(C)
      C[x](0) = sin(pi * x)
      value(C, x = 0) = 0
      value(C, x = 1) = 0
      cm = C[x = 0.5]
    "))
    .s <- rxSolve(.m, c(D = 0.1), et(seq(0, 2, by = 0.5)), atol = 1e-12, rtol = 1e-12)
    max(abs(.s$cm - exp(-0.1 * pi^2 * .s$time)))
  }

  test_that("diffusion with fixed-value boundaries matches the analytic solution", {
    .e <- vapply(c(10L, 20L, 40L), .diffErr, numeric(1))
    expect_lt(.e[1], 2e-2)
    expect_true(all(diff(.e) < 0))
    ## second order: error shrinks about 4-fold per halving of h
    expect_lt(.e[3], .e[1] / 10)
  })

  test_that("no-flux boundaries conserve the total amount", {
    .m <- rxode2("
      grid(x, from = 0, to = 2, n = 25)
      d/dt(C[x]) = D * d2x(C) - v * dx(C)
      C[x](0) = exp(-10 * (x - 0.5)^2)
      tot = integrate(C, x)
    ")
    expect_equal(length(rxState(.m)), 25L)
    .s <- rxSolve(.m, c(D = 0.05, v = 0), et(seq(0, 10, by = 1)))
    expect_equal(.s$tot, rep(.s$tot[1], length(.s$tot)), tolerance = 1e-6)
    ## an inward flux adds exactly its integral
    .m <- rxode2("
      grid(x, from = 0, to = 1, n = 10)
      d/dt(C[x]) = D * d2x(C)
      flux(C, x = 0) = kin
      tot = integrate(C, x)
    ")
    .s <- rxSolve(.m, c(D = 0.05, kin = 2), et(seq(0, 5, by = 1)))
    expect_equal(.s$tot, 2 * .s$time, tolerance = 1e-6)
  })

  test_that("n = 1 reduces to a one-compartment model", {
    .m <- rxode2("
      grid(x, from = 0, to = 1, n = 1)
      d/dt(C[x]) = D * d2x(C) - k * C[x]
    ")
    expect_equal(rxState(.m), "C_1")
    .e <- et(amt = 10, cmt = "C_1") |> et(seq(0, 10, by = 2))
    .s <- rxSolve(.m, c(D = 1, k = 0.3), .e)
    expect_equal(.s$C_1, 10 * exp(-0.3 * .s$time), tolerance = 1e-5)
  })

  ## forward sensitivities: the expanded model is a plain ODE system
  .pdeFd <- function(m, p, v, ev, what, h = 1e-5) {
    .p <- p
    .p[v] <- p[v] + h
    .up <- rxSolve(m, .p, ev, atol = 1e-12, rtol = 1e-12)[[what]]
    .p[v] <- p[v] - h
    .dn <- rxSolve(m, .p, ev, atol = 1e-12, rtol = 1e-12)[[what]]
    (.up - .dn) / (2 * h)
  }

  test_that("calcSens sensitivities of a gridded model match finite differences", {
    .m <- rxode2("
      grid(x, from = 0, to = 1, n = 6)
      d/dt(C[x]) = D * d2x(C) - k * C[x]
      flux(C, x = 0) = kin
    ")
    .ms <- rxode2(.m, calcSens = c("D", "k", "kin"))
    .ev <- et(seq(0, 4, by = 1))
    .p <- c(D = 0.05, k = 0.3, kin = 2)
    .s <- rxSolve(.ms, .p, .ev, atol = 1e-12, rtol = 1e-12)
    for (.v in names(.p)) {
      .fd <- .pdeFd(.m, .p, .v, .ev, "C_2")
      expect_equal(.s[[paste0("rx__sens_C_2_BY_", .v, "__")]], .fd, tolerance = 1e-5)
    }
  })

  test_that("FOCEi-style eta sensitivities of a gridded UI model match finite differences", {
    f <- function() {
      ini({
        tD <- log(0.05)
        tk <- log(0.3)
        eta.D ~ 0.1
        eta.k ~ 0.1
        add.sd <- 0.1
      })
      model({
        D <- exp(tD + eta.D)
        k <- exp(tk + eta.k)
        grid(x, from = 0, to = 1, n = 6)
        d/dt(C[x]) <- D * d2x(C) - k * C[x]
        value(C, x = 0) <- 1
        cp <- integrate(C, x)
        cp ~ add(add.sd)
      })
    }
    .ui <- rxode2(f)
    .base <- .ui$symengineModelPrune
    .etas <- c("eta.D", "eta.k")
    .mod <- .rxLoadPrune(rxModelVars(.base), FALSE)
    .st <- rxStateOde(.mod)
    expect_equal(.st, paste0("C_", 1:6))
    invisible(.rxJacobian(.mod, c(.st, .etas)))
    invisible(.rxSens(.mod, .etas))
    .ms <- rxode2(paste(c(paste0("cmt(", .st, ");"), .mod$..ddt, .mod$..jacobian, .mod$..sens),
      collapse = "\n"
    ))
    .ev <- et(seq(0, 6, by = 1))
    .p <- c(tD = log(0.05), tk = log(0.3), eta.D = 0.1, eta.k = -0.2)
    .s <- rxSolve(.ms, .p, .ev, atol = 1e-12, rtol = 1e-12)
    .m0 <- rxode2(paste(c(paste0("cmt(", .st, ");"), .mod$..ddt), collapse = "\n"))
    for (.v in .etas) {
      .fd <- .pdeFd(.m0, .p, .v, .ev, "C_3")
      expect_gt(max(abs(.fd)), 1e-3)
      expect_equal(.s[[paste0("rx__sens_C_3_BY_", .v, "__")]], .fd, tolerance = 1e-5)
    }
  })

  test_that(".rxStateBandwidth follows state dependencies through assignments", {
    .m <- rxode2("
      grid(x, from = 0, to = 1, n = 6)
      d/dt(C[x]) = D * d2x(C) - v * dx(C)
    ")
    expect_equal(.rxStateBandwidth(.m), c(1L, 1L))
    .m <- rxode2("
      d/dt(depot) = -ka * depot
      d/dt(center) = ka * depot - cl / v * center
      cp = center / v
      d/dt(eff) = kin - kout * (1 + cp) * eff
    ")
    expect_equal(.rxStateBandwidth(.m), c(1L, 0L))
    .m <- rxode2("
      d/dt(a) = -a
      d/dt(b) = -b
      if (t > 1) {
        d/dt(c) = a - c
      } else {
        d/dt(c) = -c
      }
      d/dt(a) = -a + c
    ")
    expect_equal(.rxStateBandwidth(.m), c(2L, 2L))
  })

  test_that("cvodeLinSolver = 'band' matches the dense solver on a gridded model", {
    .m <- rxode2("
      grid(x, from = 0, to = 1, n = 40)
      d/dt(C[x]) = D * d2x(C) - v * dx(C) - k * C[x]
      flux(C, x = 0) = kin
      tot = integrate(C, x)
    ")
    .ev <- et(seq(0, 10, by = 1))
    .p <- c(D = 0.01, v = 0.05, k = 0.1, kin = 1)
    .d <- rxSolve(.m, .p, .ev, method = "cvode", cvodeLinSolver = "dense")
    .b <- rxSolve(.m, .p, .ev, method = "cvode", cvodeLinSolver = "band")
    expect_equal(.b$tot, .d$tot, tolerance = 1e-5)
    expect_equal(.b$C_40, .d$C_40, tolerance = 1e-5)
    ## the bandwidth is reset after the solve
    expect_equal(.Call(`_rxode2_setRxBand`, -1L, -1L, -1L), c(-1L, -1L, -1L))
  })
})
