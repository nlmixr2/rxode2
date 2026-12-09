rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A modeled alag() moves the dose along the time axis, so the jump of the state
  # with the lag is f(x-) - f(x+) at the landing time.  It is J*(x- - x+) only for
  # a right-hand side linear in x; with Michaelis-Menten elimination the lag
  # gradient of the discrete liblsoda adjoint was wrong.  Reference: Richardson
  # central differences of a tight dop853 solve, at times clear of the kinks.
  .lnTxt <- "d/dt(central) <- -Vm*central/(Km+central)\nalag(central) <- exp(tlag)"
  .lnP <- c(Vm = 8, Km = 5, tlag = log(0.7))
  .lnTwo <- paste(
    "d/dt(central) <- -Vm*central/(Km+central) - k12*central + k21*periph",
    "d/dt(periph) <- k12*central - k21*periph",
    "alag(central) <- exp(tlag)",
    "alag(periph) <- exp(tlag)",
    sep = "\n"
  )
  .lnTwoP <- c(Vm = 8, Km = 5, k12 = 0.3, k21 = 0.2, tlag = log(0.7))

  .lnCheck <- function(txt, ev, p, label, tol = 1e-6, methods = c("liblsodaadj", "dop853s")) {
    .fd <- .adjFd(txt, ev, p)
    for (.meth in methods) {
      .a <- rxSolveAdjointRk4(
        txt,
        ev,
        params = p,
        calcSens = names(p),
        method = .meth,
        atol = 1e-12,
        rtol = 1e-12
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

  test_that("a lagged bolus into nonlinear elimination: one dose", {
    .ev <- et(amt = 100, cmt = "central") |> et(c(0.3, 1.5, 3, 6, 10))
    .lnCheck(.lnTxt, .ev, .lnP, "one dose")
  })

  test_that("a lagged bolus into nonlinear elimination: two doses", {
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 100, time = 8, cmt = "central") |>
      et(c(0.3, 1.5, 3, 6, 7, 8.4, 9.5, 12))
    .lnCheck(.lnTxt, .ev, .lnP, "two doses")
  })

  test_that("a lagged bolus into nonlinear elimination: two boluses landing together", {
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 50, cmt = "central") |>
      et(c(0.3, 1.5, 3, 6, 10))
    # (only liblsodaadj: the dop853s adjoint is off for coincident boluses)
    .lnCheck(.lnTxt, .ev, .lnP, "same cmt", methods = "liblsodaadj")
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 60, cmt = "periph") |>
      et(c(0.3, 1.5, 3, 6, 10))
    .lnCheck(.lnTwo, .ev, .lnTwoP, "two cmts", methods = "liblsodaadj")
  })

  test_that("a lagged bolus into nonlinear elimination: with a modeled f()", {
    .txt <- paste0(.lnTxt, "\nf(central) <- fd")
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 100, time = 8, cmt = "central") |>
      et(c(0.3, 1.5, 3, 6, 7, 8.4, 9.5, 12))
    .lnCheck(.txt, .ev, c(.lnP, fd = 0.8), "f and alag")
  })

  test_that("a lagged bolus into linear elimination is unchanged", {
    .txt <- "d/dt(central) <- -k*central\nalag(central) <- exp(tlag)"
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 100, time = 8, cmt = "central") |>
      et(c(0.3, 1.5, 3, 6, 7, 8.4, 9.5, 12))
    .lnCheck(.txt, .ev, c(k = 0.2, tlag = log(0.7)), "linear")
  })
})
