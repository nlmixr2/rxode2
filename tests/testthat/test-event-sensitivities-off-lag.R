rxTest({
  # A compartment turn-off (evid 2, negative cmt) and a turn-on (evid 2, positive
  # cmt) of a compartment with a modeled alag() stay at their data time (#2275);
  # the lagged doses move into and out of the off window.  The forward
  # sensitivities with respect to a parameter of the lag are checked at each
  # order against Richardson central differences of the plain solve.

  .solve <- function(m, ev, p) {
    rxSolve(m, ev, p, atol = 1e-12, rtol = 1e-12, method = "dop853", returnType = "data.frame")
  }

  # Richardson central difference of f(h), f at the shifted parameter
  .rich <- function(f, h, order) {
    d <- function(h) {
      if (order == 1L) {
        (f(h) - f(-h)) / (2 * h)
      } else {
        (f(h) - 2 * f(0) + f(-h)) / h^2
      }
    }
    (4 * d(h / 2) - d(h)) / 3
  }

  .events <- function(rows) {
    ev <- rbind(
      rows,
      data.frame(time = c(0.37, seq(0.9, 12.2, by = 0.5)), evid = 0, amt = 0, cmt = 1)
    )
    ev <- ev[order(ev$time, -ev$evid), ]
    ev$id <- 1
    ev
  }

  # 1st and 2nd order against differences of the plain solve; 3rd order against
  # differences of the 2nd-order sensitivities (the plain solve is too noisy
  # for a third difference)
  .check <- function(mod, pars, ev, states, sp = "tlag", label = "") {
    mf <- rxode2(mod)
    m2 <- rxode2(mod, calcSens = sp, calcSens2 = sp, eventSens = "jump")
    m3 <- rxode2(mod, calcSens = sp, calcSens2 = sp, calcSens3 = sp, eventSens = "jump")
    s <- .solve(m3, ev, pars)
    .shift <- function(h) {
      pp <- pars
      pp[[sp]] <- pp[[sp]] + h
      pp
    }
    for (st in states) {
      .c <- function(ord) paste0("rx__sens_", st, paste(rep(paste0("_BY_", sp), ord), collapse = ""), "__")
      for (ord in 1:2) {
        .ref <- .rich(function(h) .solve(mf, ev, .shift(h))[[st]], h = c(1e-3, 1e-2)[ord], order = ord)
        expect_equal(s[[.c(ord)]], .ref, tolerance = 1e-6, ignore_attr = TRUE, label = paste(label, st, "order", ord))
      }
      .ref <- .rich(function(h) .solve(m2, ev, .shift(h))[[.c(2)]], h = 2e-3, order = 1L)
      expect_equal(s[[.c(3)]], .ref, tolerance = 1e-6, ignore_attr = TRUE, label = paste(label, st, "order 3"))
    }
  }

  withr::local_options(rxode2.useLinCmt = FALSE)

  .oral <- "
    alag(depot) <- exp(tlag)
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - k * central
  "
  .pOral <- c(tlag = log(1.3), ka = 0.7, k = 0.2)

  test_that("sensitivities with a turn-off and a turn-on of a lagged compartment (1st, 2nd, 3rd order)", {
    ev <- .events(data.frame(
      time = c(0, 2, 5, 8),
      evid = c(1, 2, 2, 1),
      amt = c(100, 0, 0, 50),
      cmt = c(1, -1, 1, 1)
    ))
    .check(.oral, .pOral, ev, c("depot", "central"), label = "off/on")
  })

  test_that("a dose that lands in an off compartment jumps the sensitivities", {
    ev <- .events(data.frame(
      time = c(0, 1, 1.5, 8),
      evid = c(1, 2, 1, 1),
      amt = c(100, 0, 40, 50),
      cmt = c(1, -1, 1, 1)
    ))
    .check(.oral, .pOral, ev, c("depot", "central"), label = "dose into off")
  })

  test_that("sensitivities with a turn-off and a turn-on of a lagged compartment with inflow", {
    .inflow <- "
      alag(periph) <- exp(tlag)
      d/dt(central) <- -k * central - q * central + q * periph
      d/dt(periph) <- q * central - q * periph
    "
    .p <- c(tlag = log(1.3), k = 0.2, q = 0.5)
    ev <- .events(data.frame(
      time = c(0, 1, 3),
      evid = c(1, 2, 2),
      amt = c(100, 0, 0),
      cmt = c(1, -2, 2)
    ))
    .check(.inflow, .p, ev, c("central", "periph"), label = "inflow")
    ev <- .events(data.frame(
      time = c(0, 1, 4),
      evid = c(1, 2, 1),
      amt = c(100, 0, 20),
      cmt = c(1, -2, 2)
    ))
    .check(.inflow, .p, ev, c("central", "periph"), label = "inflow, dose into off")
  })

  test_that("sensitivities with a turn-off and a nonlinear right-hand side", {
    .mm <- "
      alag(depot) <- exp(tlag)
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - vm * central / (km + central)
    "
    .p <- c(tlag = log(1.3), ka = 0.7, vm = 4, km = 8)
    ev <- .events(data.frame(
      time = c(0, 2, 5, 8),
      evid = c(1, 2, 2, 1),
      amt = c(100, 0, 0, 50),
      cmt = c(1, -1, 1, 1)
    ))
    .check(.mm, .p, ev, "central", label = "Michaelis-Menten")
  })
})
