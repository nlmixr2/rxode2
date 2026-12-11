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

  .leCheck <- function(txt, ev, p, label, methods = c("liblsodaadj", "dop853s", "ros4s"), tol = 1e-5, ...) {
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
    .leCheck(.leNl, .ev, .leNlP, "replace nonlinear")
    .leCheck(.leLin, .ev, .leLinP, "replace linear")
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
    .leCheck(.leNl, .ev, .leNlP, "multiply nonlinear")
    .leCheck(.leLin, .ev, .leLinP, "multiply linear")
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 60, cmt = "periph") |>
      et(amt = 0.4, time = 4, cmt = "central", evid = 6) |>
      et(.obs)
    .leCheck(.leTwo, .ev, .leTwoP, "multiply two compartments")
  })

  test_that("two lagged boluses landing together match central differences", {
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 50, cmt = "central") |>
      et(.obs)
    .leCheck(.leNl, .ev, .leNlP, "same cmt nonlinear")
    .leCheck(.leLin, .ev, .leLinP, "same cmt linear")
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
    .leCheck(.leNl, .ev, .leNlP, "bolus then replace nonlinear")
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
})
