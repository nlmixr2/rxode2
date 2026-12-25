rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A modeled alag() moves every dose-like record along the time axis.  For a state
  # map x+ = g(x-) at a landing time that moves with the lag, the state at a later
  # time changes by (g'(x-) f(x-) - f(x+)) per unit lag: g' = 1 for a bolus, the
  # replaced component is 0 for a replace, and the factor times that component for a
  # multiply.  Events landing together are taken in order, each with its own states
  # before and after.  The reference is Richardson central differences of a tight
  # dop853 solve, at times clear of every landing time.
  .leNl <- "d/dt(central) <- -Vm*central/(Km+central)\nalag(central) <- exp(tlag)"
  .leNlP <- c(Vm = 8, Km = 5, tlag = log(0.7))
  .leLin <- "d/dt(central) <- -k*central\nalag(central) <- exp(tlag)"
  .leLinP <- c(k = 0.2, tlag = log(0.7))
  .leTwo <- paste(
    "d/dt(central) <- -Vm*central/(Km+central) - k12*central + k21*periph",
    "d/dt(periph) <- k12*central - k21*periph",
    "alag(central) <- exp(tlag)",
    "alag(periph) <- exp(tlag)",
    sep = "\n"
  )
  .leTwoP <- c(Vm = 8, Km = 5, k12 = 0.3, k21 = 0.2, tlag = log(0.7))

  # Every driver of the one-step engines builds the lag term with the same helper
  # (rk4sLagDf / rk4sLagJump): explicit, composite, Rosenbrock and implicit
  # Runge-Kutta.  .leCore runs every case; .leAll adds the other methods of each
  # family on the cases marked `all`.  The first-order methods and the fixed-step
  # ones (rk4s, eulers, ...) need a small hmin.
  .leCore <- c("liblsodaadj", "dop853s", "ros4s", "rk4s", "radauiia5s", "dop853s+ros4s", "rk4s+ros4s")
  .leAll <- c(
    .leCore,
    "midpoints",
    "heuns",
    "dop5s",
    "ck54s",
    "bs32s",
    "vern65s",
    "vern76s",
    "dop87s",
    "f78s",
    "rk3s",
    "rk43s",
    "dop54s",
    "vern98s",
    "c108s",
    "o129s",
    "pp54s",
    "dp65s",
    "v78s",
    "dp85s",
    "s98s",
    "tmy7s",
    "tmy7sadj",
    "ros43s",
    "ros6s",
    "gauss6s",
    "geng5s",
    "sdirk43s",
    "iiic6s",
    "dop5s+ros4s",
    "dop853s+radauiia5s",
    "eulers",
    "backwardEulers"
  )
  .leHmin <- function(m) {
    if (m %in% c("eulers", "backwardEulers")) {
      1e-5
    } else if (m %in% c("rk4s", "midpoints", "heuns", "rk3s", "rk4s+ros4s")) {
      1e-3
    } else {
      0
    }
  }

  .leCheck <- function(txt, ev, p, label, methods = .leCore, tol = 1e-5, ...) {
    .fd <- .adjFd(txt, ev, p, ...)
    for (.meth in methods) {
      .a <- rxSolveAdjointRk4(
        txt,
        ev,
        params = p,
        calcSens = names(p),
        method = .meth,
        atol = 1e-12,
        rtol = 1e-12,
        hmin = .leHmin(.meth),
        ...
      )
      for (.cn in names(.fd)) {
        expect_lt(
          max(abs(.a[[.cn]] - .fd[[.cn]])) / max(abs(.fd[[.cn]]), 1),
          tol,
          label = paste(label, .meth, .cn)
        )
      }
    }
  }

  .obs <- c(0.3, 1.5, 3, 6, 7, 10)

  test_that("a lagged replace (evid 5) matches central differences", {
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 30, time = 4, cmt = "central", evid = 5) |>
      et(.obs)
    .leCheck(.leNl, .ev, .leNlP, "replace nonlinear", methods = .leAll)
    .leCheck(.leLin, .ev, .leLinP, "replace linear", methods = .leAll)
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 30, time = 4, cmt = "central", evid = 5) |>
      et(amt = 50, time = 4, cmt = "periph") |>
      et(.obs)
    .leCheck(.leTwo, .ev, .leTwoP, "replace two compartments")
  })

  test_that("a lagged multiply (evid 6) matches central differences", {
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 0.4, time = 4, cmt = "central", evid = 6) |>
      et(.obs)
    .leCheck(.leNl, .ev, .leNlP, "multiply nonlinear", methods = .leAll)
    .leCheck(.leLin, .ev, .leLinP, "multiply linear")
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 60, cmt = "periph") |>
      et(amt = 0.4, time = 4, cmt = "central", evid = 6) |>
      et(.obs)
    .leCheck(.leTwo, .ev, .leTwoP, "multiply two compartments", methods = .leAll)
  })

  test_that("two lagged boluses landing together match central differences", {
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 50, cmt = "central") |>
      et(.obs)
    .leCheck(.leNl, .ev, .leNlP, "same cmt nonlinear")
    .leCheck(.leLin, .ev, .leLinP, "same cmt linear", methods = .leAll)
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 60, cmt = "periph") |>
      et(.obs)
    .leCheck(.leTwo, .ev, .leTwoP, "two cmts")
  })

  test_that("a lagged bolus and replace landing together match central differences", {
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 40, time = 4, cmt = "central") |>
      et(amt = 30, time = 4, cmt = "central", evid = 5) |>
      et(.obs)
    .leCheck(.leNl, .ev, .leNlP, "bolus then replace nonlinear", methods = .leAll)
    .leCheck(.leLin, .ev, .leLinP, "bolus then replace linear")
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 40, time = 4, cmt = "central") |>
      et(amt = 0.4, time = 4, cmt = "central", evid = 6) |>
      et(.obs)
    .leCheck(.leNl, .ev, .leNlP, "bolus then multiply nonlinear")
  })

  test_that("a lagged replace or multiply during an infusion matches central differences", {
    # f at the landing time includes the infusion running then
    .ev <- et(amt = 100, rate = 20, cmt = "central") |>
      et(amt = 0.4, time = 2, cmt = "central", evid = 6) |>
      et(.obs)
    .leCheck(.leNl, .ev, .leNlP, "multiply during infusion")
    .ev <- et(amt = 100, rate = 20, cmt = "central") |>
      et(amt = 30, time = 2, cmt = "central", evid = 5) |>
      et(.obs)
    .leCheck(.leNl, .ev, .leNlP, "replace during infusion")
  })

  test_that("a lagged replace or multiply whose f() reads a moving covariate matches central differences", {
    # the value lands where f() reads the linearly interpolated covariate
    .cv <- paste(.leNl, "f(central) <- fb*(1+0.1*WT)", sep = "\n")
    .cvP <- c(.leNlP, fb = 0.9)
    .mk <- function(ev) {
      .d <- as.data.frame(ev)
      .d$id <- 1
      .d$WT <- .d$time
      .d
    }
    .o <- c(.obs, 3.9, 4.1, 4.5)
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 30, time = 4, cmt = "central", evid = 5) |>
      et(.o)
    .leCheck(.cv, .mk(.ev), .cvP, "replace f(cov)", methods = "liblsodaadj", covsInterpolation = "linear")
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 0.4, time = 4, cmt = "central", evid = 6) |>
      et(.o)
    .leCheck(.cv, .mk(.ev), .cvP, "multiply f(cov)", methods = "liblsodaadj", covsInterpolation = "linear")
  })

  test_that("the one-step methods add d(F amt)/dt to the lag column when f() reads a moving covariate", {
    # no parameter in f(): its dose-time dF/dtheta read is another matter
    .cv <- paste(.leNl, "f(central) <- 0.9*(1+0.1*WT)", sep = "\n")
    .mk <- function(ev) {
      .d <- as.data.frame(ev)
      .d$id <- 1
      .d$WT <- .d$time
      .d
    }
    .o <- c(0.3, 1.5, 3, 6, 7, 10)
    .ms <- c("liblsodaadj", "dop853s", "ros4s")
    .ev <- et(amt = 100, cmt = "central") |> et(.o)
    .leCheck(.cv, .mk(.ev), .leNlP, "bolus f(cov)", methods = .ms, covsInterpolation = "linear")
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 30, time = 4, cmt = "central", evid = 5) |>
      et(.o)
    .leCheck(.cv, .mk(.ev), .leNlP, "replace f(cov)", methods = .ms, covsInterpolation = "linear")
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 0.4, time = 4, cmt = "central", evid = 6) |>
      et(.o)
    .leCheck(.cv, .mk(.ev), .leNlP, "multiply f(cov)", methods = .ms, covsInterpolation = "linear")
  })
  test_that("a lagged replace or multiply at the first or last record time matches central differences", {
    # the state before the event is the one the forward solve reached there (#2222)
    .ic <- paste(.leNl, "central(0) <- 20", sep = "\n")
    .two <- paste(.leTwo, "central(0) <- 20", sep = "\n")
    .o <- c(1.5, 3, 6, 7, 10)
    .ev <- et(amt = 30, time = 0, cmt = "central", evid = 5) |> et(.o)
    .leCheck(.ic, .ev, .leNlP, "replace first record")
    .ev <- et(amt = 0.4, time = 0, cmt = "central", evid = 6) |> et(.o)
    .leCheck(.ic, .ev, .leNlP, "multiply first record")
    .ev <- et(amt = 30, time = 0, cmt = "central", evid = 5) |>
      et(amt = 10, time = 0, cmt = "periph") |>
      et(.o)
    .leCheck(.two, .ev, .leTwoP, "replace first record two compartments")
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 30, time = 9.3, cmt = "central", evid = 5) |>
      et(c(0.3, 1.5, 3, 6, 7, 10.5))
    .leCheck(.leNl, .ev, .leNlP, "replace last record")
  })

  test_that("a lagged dose a reset or steady-state dose cancels has no lag term", {
    # a reset at (or before) the landing time cancels the pending dose: the
    # sensitivities after it do not move with the lag (#2222)
    .ic <- paste(.leNl, "f(central) <- fb", "central(0) <- 20", sep = "\n")
    .icP <- c(.leNlP, fb = 0.9)
    .o <- c(1.5, 3, 4.9, 6)
    for (.rt in c(4.7, 4.6)) {
      .ev0 <- et(amt = 100, cmt = "central") |> et(time = .rt, evid = 3)
      .ev <- et(.ev0, amt = 30, time = 4, cmt = "central", evid = 5) |> et(.o)
      .leCheck(.ic, .ev, .icP, paste("replace reset", .rt))
      .ev <- et(.ev0, amt = 0.4, time = 4, cmt = "central", evid = 6) |> et(.o)
      .leCheck(.ic, .ev, .icP, paste("multiply reset", .rt))
      .ev <- et(.ev0, amt = 30, time = 4, cmt = "central") |> et(.o)
      .leCheck(.ic, .ev, .icP, paste("bolus reset", .rt))
    }
    .two <- paste(.leTwo, "f(central) <- fb", "central(0) <- 20", sep = "\n")
    .twoP <- c(.leTwoP, fb = 0.9)
    for (.st in c(4.7, 4.6)) {
      .ev0 <- et(amt = 100, cmt = "central") |>
        et(amt = 50, time = .st, ii = 12, ss = 1, cmt = "periph")
      .o <- c(1.5, 3, 4.9, 6, 10)
      .ev <- et(.ev0, amt = 30, time = 4, cmt = "central", evid = 5) |> et(.o)
      .leCheck(.two, .ev, .twoP, paste("replace ss dose", .st))
      .ev <- et(.ev0, amt = 0.4, time = 4, cmt = "central", evid = 6) |> et(.o)
      .leCheck(.two, .ev, .twoP, paste("multiply ss dose", .st))
      .ev <- et(.ev0, amt = 30, time = 4, cmt = "central") |> et(.o)
      .leCheck(.two, .ev, .twoP, paste("bolus ss dose", .st))
    }
  })
})
