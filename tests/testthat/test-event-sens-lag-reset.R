rxTest({
  # A lagged bolus's jump of the compartments it does not dose is deferred to the
  # first step past its landing time.  A reset (evid 3) is not integrated up to,
  # so when it is the next record that jump must be dropped with the state it
  # belongs to, not added after the reset (#2417).  Each order is checked against
  # Richardson central differences of the plain solve (3rd order: of the
  # 2nd-order sensitivities).

  .solve <- function(m, ev, p, method) {
    rxSolve(m, ev, p, atol = 1e-12, rtol = 1e-12, method = method, returnType = "data.frame")
  }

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

  .mod <- "
  param(tka, tcl, tlag)
  d/dt(depot) = -exp(tka)*depot
  d/dt(central) = exp(tka)*depot - exp(tcl)*central
  alag(depot) = exp(tlag)
  "
  .pars <- c(tka = 0.3, tcl = -0.2, tlag = log(0.5))

  .events <- function(rows, obs) {
    ev <- rbind(rows, data.frame(time = obs, evid = 0, amt = 0, cmt = 2))
    ev <- ev[order(ev$time, -ev$evid), ]
    ev$id <- 1
    ev
  }

  .check <- function(ev, method, label) {
    sp <- "tlag"
    mf <- rxode2(.mod)
    m2 <- rxode2(.mod, calcSens = sp, calcSens2 = sp, eventSens = "jump")
    m3 <- rxode2(.mod, calcSens = sp, calcSens2 = sp, calcSens3 = sp, eventSens = "jump")
    s <- .solve(m3, ev, .pars, method)
    .shift <- function(h) {
      pp <- .pars
      pp[[sp]] <- pp[[sp]] + h
      pp
    }
    for (st in c("depot", "central")) {
      .c <- function(ord) paste0("rx__sens_", st, paste(rep(paste0("_BY_", sp), ord), collapse = ""), "__")
      for (ord in 1:2) {
        .ref <- .rich(function(h) .solve(mf, ev, .shift(h), method)[[st]], h = c(1e-3, 1e-2)[ord], order = ord)
        expect_equal(s[[.c(ord)]], .ref, tolerance = 1e-6, ignore_attr = TRUE, label = paste(label, st, "order", ord))
      }
      .ref <- .rich(function(h) .solve(m2, ev, .shift(h), method)[[.c(2)]], h = 2e-3, order = 1L)
      expect_equal(s[[.c(3)]], .ref, tolerance = 1e-6, ignore_attr = TRUE, label = paste(label, st, "order 3"))
    }
  }

  withr::local_options(rxode2.useLinCmt = FALSE)

  test_that("a reset right after a lagged landing drops the deferred jump (#2417)", {
    # the bolus at 4 lands at 4.5; the next record is the reset at 6, then a
    # lagged bolus at 8 (its deferred jump used to carry the one from 4.5)
    .rows <- data.frame(time = c(0, 4, 6, 8), evid = c(1, 1, 3, 1), amt = c(100, 40, 0, 40), cmt = 1)
    .ev <- .events(.rows, c(0.25, 1, 2, 4, 6, 8, 12, 16))
    for (.m in c("liblsoda", "lsoda", "dop853")) {
      .check(.ev, .m, .m)
    }
    # the reset at the next record after the landing, with no record in between
    .check(.events(.rows, c(12, 16)), "liblsoda", "observations after the reset")
  })

  test_that("a reset with a record between the landing and the reset is unchanged", {
    .rows <- data.frame(time = c(0, 4, 6, 8), evid = c(1, 1, 3, 1), amt = c(100, 40, 0, 40), cmt = 1)
    .check(.events(.rows, c(0.25, 1, 2, 4, 5, 6, 8, 12, 16)), "liblsoda", "observation at 5")
  })
})
