rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A modeled alag() moves a dose-like record along the time axis; the state at a later
  # time changes by (g'(x-) f(x-) - f(x+)) per unit lag (g' = 1 for a bolus, the replaced
  # row 0 for a replace, the factor on that row for a multiply).  abs and cvodesadj
  # build that term from the states before and after each record, also for a nonlinear
  # f (for a linear f the old -F*amt*lambda^T J e_c was exact).  The reference is
  # Richardson central differences of a tight dop853 solve (helper-adjoint-fd.R), at
  # times clear of every landing time.
  .lnNl <- "d/dt(central) <- -Vm*central/(Km+central)\nalag(central) <- exp(tlag)"
  .lnNlP <- c(Vm = 8, Km = 5, tlag = log(0.7))
  .lnLin <- "d/dt(central) <- -k*central\nalag(central) <- exp(tlag)"
  .lnLinP <- c(k = 0.2, tlag = log(0.7))
  .lnObs <- c(0.3, 1.5, 3, 6, 7, 10)

  .lnCheck <- function(txt, ev, p, label, methods = c("abs", "cvodesadj"), tol = 1e-6) {
    .ref <- .adjFd(txt, ev, p)
    for (.m in methods) {
      .a <- rxSolveAdjointRk4(
        txt,
        ev,
        params = p,
        calcSens = names(p),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10
      )
      for (.n in names(.ref)) {
        expect_lt(
          max(abs(.a[[.n]] - .ref[[.n]])) / max(abs(.ref[[.n]]), 1),
          tol,
          label = paste(label, .m, .n)
        )
      }
    }
  }

  .lnBase <- function() et(amt = 100, cmt = "central")

  test_that("abs and cvodesadj: a lagged bolus, replace or multiply matches central differences", {
    for (.txt in list(list(.lnNl, .lnNlP, "nonlinear"), list(.lnLin, .lnLinP, "linear"))) {
      .ev <- .lnBase() |> et(amt = 50, time = 4, cmt = "central") |> et(.lnObs)
      .lnCheck(.txt[[1]], .ev, .txt[[2]], paste("bolus", .txt[[3]]))
      .ev <- .lnBase() |> et(amt = 30, time = 4, cmt = "central", evid = 5) |> et(.lnObs)
      .lnCheck(.txt[[1]], .ev, .txt[[2]], paste("replace", .txt[[3]]))
      .ev <- .lnBase() |> et(amt = 0.4, time = 4, cmt = "central", evid = 6) |> et(.lnObs)
      .lnCheck(.txt[[1]], .ev, .txt[[2]], paste("multiply", .txt[[3]]))
    }
  })

  test_that("abs and cvodesadj: lagged records landing together match central differences", {
    for (.txt in list(list(.lnNl, .lnNlP, "nonlinear"), list(.lnLin, .lnLinP, "linear"))) {
      .ev <- .lnBase() |> et(amt = 50, cmt = "central") |> et(.lnObs)
      .lnCheck(.txt[[1]], .ev, .txt[[2]], paste("two boluses", .txt[[3]]))
      .ev <- .lnBase() |>
        et(amt = 40, time = 4, cmt = "central") |>
        et(amt = 30, time = 4, cmt = "central", evid = 5) |>
        et(.lnObs)
      .lnCheck(.txt[[1]], .ev, .txt[[2]], paste("bolus then replace", .txt[[3]]))
      .ev <- .lnBase() |>
        et(amt = 40, time = 4, cmt = "central") |>
        et(amt = 0.4, time = 4, cmt = "central", evid = 6) |>
        et(.lnObs)
      .lnCheck(.txt[[1]], .ev, .txt[[2]], paste("bolus then multiply", .txt[[3]]))
    }
  })

  test_that("cvodesadj: a lagged infusion, and a replace or multiply during it, match central differences", {
    .inf <- et(amt = 100, rate = 20, cmt = "central")
    .lnCheck(.lnNl, .inf |> et(.lnObs), .lnNlP, "infusion nonlinear", "cvodesadj")
    .lnCheck(.lnLin, .inf |> et(.lnObs), .lnLinP, "infusion linear", "cvodesadj")
    .ev <- .inf |> et(amt = 30, time = 2, cmt = "central", evid = 5) |> et(.lnObs)
    .lnCheck(.lnNl, .ev, .lnNlP, "replace during infusion", "cvodesadj")
    .ev <- .inf |> et(amt = 0.4, time = 2, cmt = "central", evid = 6) |> et(.lnObs)
    .lnCheck(.lnNl, .ev, .lnNlP, "multiply during infusion", "cvodesadj")
  })

  test_that("abs refuses a lagged infusion instead of returning a wrong gradient", {
    .ev <- et(amt = 100, rate = 20, cmt = "central") |> et(.lnObs)
    expect_error(
      rxSolveAdjointRk4(
        .lnNl,
        .ev,
        params = .lnNlP,
        calcSens = names(.lnNlP),
        method = "abs",
        atol = 1e-10,
        rtol = 1e-10
      ),
      "cannot calculate sensitivities"
    )
  })
})
