rxTest({
  # A steady-state search starts from the initial conditions (ss = 3: from the current state).  A state with d/dt() = 0 keeps
  # that start through every period, and a slow one keeps part of it, so dY_ss/dp has a dx0/dp term.
  .txt <- function(dBase, extra = "") {
    paste0(
      "d/dt(depot) = -ka*depot\n",
      "d/dt(central) = ka*depot*base - k*central*(1 + central/(50 + central))\n",
      "d/dt(base) = ",
      dBase,
      "\nbase(0) = exp(tb)",
      extra
    )
  }
  .const <- .txt("0")
  .p <- c(ka = 1.2, k = 0.3, tb = 0.3)
  .obs <- c(1, 4, 8, 12)
  .meths <- c("liblsodaadj", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")

  .check <- function(txt, p, evs, meths = .meths, tol = 1e-5) {
    for (.nm in names(evs)) {
      .ref <- .adjFd(txt, evs[[.nm]], p)
      for (.m in meths) {
        .a <- rxSolveAdjointRk4(
          txt,
          evs[[.nm]],
          params = p,
          calcSens = names(p),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10,
          ssAtol = 1e-12,
          ssRtol = 1e-12,
          maxSS = 5000
        )
        for (.cn in names(.ref)) {
          expect_lt(max(abs(.a[[.cn]] - .ref[[.cn]])) / max(1, abs(.ref[[.cn]])), tol, label = paste(.nm, .m, .cn))
        }
      }
    }
  }
  .dose <- function(...) et(amt = 50, cmt = "depot") |> et(time = 3, cmt = "depot", ...) |> et(.obs)

  test_that("a constant state with an estimated initial value: bolus and infusion steady states", {
    .check(
      .const,
      .p,
      list(
        ss1 = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs),
        interior = .dose(amt = 100, ii = 12, ss = 1),
        ss2 = .dose(amt = 100, ii = 12, ss = 2),
        infusion = et(amt = 100, rate = 50, cmt = "depot", ii = 12, ss = 1) |> et(.obs)
      )
    )
  })

  test_that("a constant state with an estimated initial value: ss = 3 hands it to the state before the dose", {
    .check(.const, .p, list(ss3 = .dose(amt = 100, ii = 12, ss = 3), ss3cont = .dose(amt = 0, rate = 5, ss = 3)))
  })

  test_that("a constant state with an estimated initial value: continuous infusion", {
    .check(
      .const,
      .p,
      list(
        start = et(amt = 0, rate = 5, cmt = "depot", ss = 1) |> et(.obs),
        interior = .dose(amt = 0, rate = 5, ss = 1)
      )
    )
  })

  test_that("a constant state with an estimated initial value: a lagged steady-state dose", {
    .check(
      paste0(.const, "\nalag(depot) = exp(tl)"),
      c(.p, tl = -0.5),
      list(ss1 = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs))
    )
  })
})
