test_that("a mixed linCmt() + ODE model reads the linCmt amounts the same way on every method", {
  # The d/dt() uses the linCmt() central amount.  The methods that step a work
  # vector of the ODE states only used to hand the model memory past its end
  # for it (a wrong, run-dependent eff); now they get the full state vector
  # and agree with each other.
  mod <- rxode2({
    cp <- linCmt(ka, cl, v)
    d/dt(eff) <- ke0 * (central / v - eff)
  })
  e <- et(amt = 100, time = 0) |>
    et(amt = 50, time = 18) |>
    et(seq(0, 24, by = 1))
  p <- c(ka = 0.5, cl = 1, v = 10, ke0 = 0.3)
  .sol <- function(meth) {
    rxSolve(mod, p, e, method = meth, atol = 1e-10, rtol = 1e-10)
  }
  ref <- .sol("dop853")
  expect_true(all(is.finite(ref$eff)))
  expect_true(all(ref$eff[ref$time >= 3] > 0.5))
  for (meth in c("dop5", "bs", "rk4", "ros4")) {
    got <- .sol(meth)
    expect_equal(got$eff, ref$eff, tolerance = 1e-5, info = meth)
  }
})

test_that("in-model condition on a linCmt() amount agrees between dop853 and liblsoda", {
  mod <- rxode2({
    mtime(replaceAt) <- 12
    cp <- linCmt(ka, cl, v)
    d/dt(eff) <- ke0 * (cp - eff)
    if (t >= replaceAt && t < replaceAt + 0.5 && depot > 0) {
      replace(25, depot)
    }
  })
  e <- et(amt = 100, time = 0) |>
    et(amt = 50, time = 18) |>
    et(seq(0, 24, by = 1))
  p <- c(ka = 0.5, cl = 1, v = 10, ke0 = 0.3)
  ref <- rxSolve(mod, p, e, method = "liblsoda", atol = 1e-10, rtol = 1e-10)
  got <- rxSolve(mod, p, e, method = "dop853", atol = 1e-10, rtol = 1e-10)
  expect_equal(got$cp, ref$cp, tolerance = 1e-6)
  expect_equal(got$eff, ref$eff, tolerance = 1e-6)
})

test_that("an analytic Jacobian that reads a linCmt() amount gets the full state vector", {
  # calc_jac() read the linCmt amount past the end of the implicit steppers'
  # ODE-length vector, a wrong Jacobian that cost accuracy and steps.
  mod <- rxode2({
    cp <- linCmt(ka, cl, v)
    d/dt(eff) <- -k * central * eff + kin
    df(eff)/dy(eff) <- -k * central
  })
  e <- et(amt = 100, time = 0) |>
    et(amt = 50, time = 18) |>
    et(seq(0, 24, by = 1))
  p <- c(ka = 0.5, cl = 1, v = 10, k = 0.05, kin = 1)
  ref <- rxSolve(mod, p, e, method = "dop853", atol = 1e-10, rtol = 1e-10)
  for (meth in c("ros4", "ros6", "ros54p")) {
    got <- rxSolve(mod, p, e, method = meth, atol = 1e-8, rtol = 1e-8)
    expect_equal(got$eff, ref$eff, tolerance = 1e-8, info = meth)
  }
})

test_that("a mixed linCmt() + ODE peer model solved through ind_solve() gets the full state vector", {
  # A peer of a solve pool (nlmixr2est's odeSwapSolveInd) is integrated with
  # its own dydt(), not the installed model's; its linCmt tail was not
  # completed, so it read past the ODE-length work vector (issue #2295).
  mod <- rxode2({
    cp <- linCmt(ka, cl, v)
    d/dt(eff) <- ke0 * (central / v - eff)
  })
  peer <- rxode2({
    cp <- linCmt(ka, cl, v)
    d/dt(eff) <- ke0 * (central / v - eff)
    peerOnly <- 1
  })
  e <- et(amt = 100, time = 0) |>
    et(amt = 50, time = 18) |>
    et(seq(0, 24, by = 1))
  p <- c(ka = 0.5, cl = 1, v = 10, ke0 = 0.3)
  .neq <- length(rxState(mod))
  for (meth in c("liblsoda", "dop853", "dop5", "rk4", "bs", "ros4", "ros6", "iem", "cvode")) {
    ref <- rxSolve(mod, p, e, method = meth, atol = 1e-10, rtol = 1e-10)
    got <- .Call(
      "_rxode2_rxPeerSolveTest",
      rxModelVars(peer),
      as.integer(.neq),
      PACKAGE = "rxode2"
    )
    got <- got[got[, 2] == 0, , drop = FALSE]
    expect_equal(got[, 3], ref$eff, tolerance = 1e-8, info = meth)
  }
})

test_that("a peer whose linCmt() layout differs from the installed model's is refused (#2300)", {
  .ok <- function(peer, neq) {
    .Call("_rxode2_rxPeerSolvable_", rxModelVars(peer), as.integer(neq), PACKAGE = "rxode2")
  }
  .peer <- function(peer, neq) {
    .Call("_rxode2_rxPeerSolveTest", rxModelVars(peer), as.integer(neq), PACKAGE = "rxode2")
  }
  e <- et(amt = 100, time = 0) |>
    et(seq(0, 24, by = 4))
  p <- c(ka = 0.5, cl = 1, v = 10, ke0 = 0.3, k = 0.1, q = 2, vp = 20)
  one <- rxode2({
    cp <- linCmt(ka, cl, v)
    d/dt(eff) <- ke0 * (central / v - eff)
  })
  same <- rxode2({
    cp <- linCmt(ka, cl, v)
    d/dt(eff) <- ke0 * (central / v - eff)
    peerOnly <- 1
  })
  wide <- rxode2({
    cp <- linCmt(ka, cl, v)
    d/dt(eff) <- ke0 * (central / v - eff)
    d/dt(eff2) <- 0.1 * (eff - eff2)
  })
  iv2 <- rxode2({
    cp <- linCmt(cl, v, q, vp)
    d/dt(eff) <- ke0 * (central / v - eff)
  })
  ode <- rxode2({
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - cl / v * central
    d/dt(eff) <- ke0 * (central / v - eff)
  })
  ode1 <- rxode2({
    d/dt(x) <- -k * x
  })
  # installed mixed with two ODE states: a narrower mixed peer
  rxSolve(wide, p, e)
  expect_false(.ok(one, 3))
  expect_error(.peer(one, 3), "linCmt")
  expect_true(.ok(wide, 4))
  # installed mixed: the same layout, a pure-ODE peer, a different linCmt() layout
  rxSolve(one, p, e)
  expect_true(.ok(same, 3))
  expect_false(.ok(same, 2))
  expect_false(.ok(ode1, 1))
  expect_error(.peer(ode1, 1), "linCmt")
  expect_false(.ok(ode, 3))
  expect_false(.ok(iv2, 3))
  # installed pure ODE: a mixed peer is refused, a narrower pure-ODE peer is not
  rxSolve(ode, p, e)
  expect_false(.ok(one, 3))
  expect_true(.ok(ode1, 1))
  expect_true(.ok(ode1, 2))
  expect_false(.ok(ode, 2))
  expect_false(.Call("_rxode2_rxPeerSolvable_", list(), 1L, PACKAGE = "rxode2"))
})

test_that("a pure linCmt() peer dropping only the carry states of a pure linCmt() model is solvable (#2257)", {
  .ok <- function(peer, neq) {
    .Call("_rxode2_rxPeerSolvable_", rxModelVars(peer), as.integer(neq), PACKAGE = "rxode2")
  }
  base <- "rx__PTR__, t, 1, 1, 0, %d, %d, 1, 1, 10, 0.5, 0, 0, 0, 0"
  carry <- suppressWarnings(rxode2(paste0(
    "cp=linCmtB(", sprintf(base, -1L, -1L), ")\n",
    "r0=linCmtB(", sprintf(base, -6L, 0L), ")"
  )))
  noCarry <- suppressWarnings(rxode2(paste0("cp=linCmtB(", sprintf(base, -1L, -1L), ")")))
  mixed <- suppressWarnings(rxode2(paste0(
    "cp=linCmtB(", sprintf(base, -1L, -1L), ")\n",
    "d/dt(eff) <- 0.3 * (cp - eff)"
  )))
  nC <- length(rxModelVars(carry)$state)
  n0 <- length(rxModelVars(noCarry)$state)
  expect_equal(nC, n0 + 1L)
  e <- et(amt = 100) |> et(c(1, 2, 3.5))
  s0 <- rxSolve(noCarry, e, returnType = "data.frame")
  rxSolve(carry, e)
  expect_true(.ok(carry, nC))
  expect_true(.ok(noCarry, n0))
  # the carry-free peer only at its own state count
  expect_false(.ok(noCarry, nC))
  expect_false(.ok(mixed, length(rxModelVars(mixed)$state)))
  r <- .Call("_rxode2_rxPeerSolveTest", rxModelVars(noCarry), n0, PACKAGE = "rxode2")
  expect_equal(ncol(r), n0 + 2L)
  expect_equal(r[r[, 2] == 0, 3], s0$central, tolerance = 1e-10)
})
