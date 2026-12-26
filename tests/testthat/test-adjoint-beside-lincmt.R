rxTest({
  test_that("the adjoint of ODE states beside linCmt() is that of the ODE states alone", {
    skip_on_cran()
    ode <- "d/dt(r) = exp(lkin) - exp(lko)*r\nr(0) = 60"
    both <- paste0("cl = 2\nv = 10\ncp = linCmt(cl, v)\n", ode)
    p <- c(lkin = log(10), lko = log(0.2))
    ev <- et(amt = 100, cmt = "central") |>
      et(c(12, 48))
    cp <- rxSolve(rxode2(both), ev, params = p)$cp
    for (m in c("rk4s", "ros4s", "dop853s", "liblsodaadj")) {
      a <- rxSolveAdjointRk4(both, ev, params = p, calcSens = names(p), method = m, atol = 1e-9, rtol = 1e-9)
      b <- rxSolveAdjointRk4(ode, et(c(12, 48)), params = p, calcSens = names(p), method = m, atol = 1e-9, rtol = 1e-9)
      expect_equal(a$rx__sens_r_BY_lkin__, b$rx__sens_r_BY_lkin__, info = m)
      expect_equal(a$rx__sens_r_BY_lko__, b$rx__sens_r_BY_lko__, info = m)
      expect_equal(a$cp, cp, info = m)
    }
    sets <- list(list(matrix(c(1, 1))))
    g <- rxSolveAdjointSeeded(both, ev, params = p, calcSens = names(p), sets = sets, atol = 1e-9, rtol = 1e-9)
    h <- rxSolveAdjointSeeded(
      ode,
      et(c(12, 48)),
      params = p,
      calcSens = names(p),
      sets = sets,
      atol = 1e-9,
      rtol = 1e-9
    )
    expect_equal(g$grad[[1]], h$grad[[1]])
    # a steady-state dose into linCmt() also takes the ODE states to their steady state
    ss <- et(amt = 100, cmt = "central", ss = 1, ii = 12) |>
      et(c(12, 48))
    expect_error(suppressWarnings(rxSolveAdjointRk4(both, ss, params = p, calcSens = names(p), method = "rk4s")))
  })

  test_that("an ODE system that reads linCmt() is refused by the adjoint", {
    skip_on_cran()
    p <- c(lkin = log(10))
    ev <- et(amt = 100) |>
      et(12)
    for (m in c(
      "cp = linCmt(cl, v)\nd/dt(r) = exp(lkin)*(1 + cp) - r",
      "cp = linCmt(cl, v)\nd/dt(r) = exp(lkin) - r\nr(0) = cp",
      "cp = linCmt(cl, v)\nd/dt(r) = exp(lkin) - central*r"
    )) {
      expect_error(rxSolveAdjointRk4(paste0("cl = 2\nv = 10\n", m), ev, params = p, calcSens = "lkin"), "linCmt")
    }
  })
})
