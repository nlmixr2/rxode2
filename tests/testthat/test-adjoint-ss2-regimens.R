rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Several ss = 2 doses with different regimens: each adds its own regimen's
  # steady state, so each needs its own dY_ss_new/dtheta (issue #2266).
  .txt <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center"
  .p <- c(ka = 1.2, k = 0.2)
  .obs <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 30, 40)

  .check <- function(ev) {
    .ref <- .adjFd(.txt, ev, .p)
    for (.m in c("rk4s", "ros4s", "radauiia5s", "dop853s", "dop853s+ros4s")) {
      .a <- rxSolveAdjointRk4(
        .txt,
        ev,
        params = .p,
        calcSens = names(.p),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10,
        hmin = if (.m == "rk4s") 0.001 else 0,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 50000
      )
      expect_equal(nrow(.a), length(.ref[[1]]), label = paste(.m, "rows"))
      for (.cn in names(.ref)) {
        expect_lt(max(abs(.a[[.cn]] - .ref[[.cn]])), 1e-6, label = paste(.m, .cn))
      }
    }
  }

  test_that("two ss = 2 boluses with different regimens match central differences", {
    .check(
      et(amt = 50, cmt = "depot") |>
        et(amt = 100, cmt = "depot", time = 6, ss = 2, ii = 24) |>
        et(amt = 70, cmt = "depot", time = 18, ss = 2, ii = 12) |>
        et(.obs)
    )
  })

  test_that("an ss = 2 bolus then an ss = 2 infusion into another compartment match central differences", {
    .check(
      et(amt = 50, cmt = "depot") |>
        et(amt = 100, cmt = "depot", time = 6, ss = 2, ii = 24) |>
        et(amt = 60, rate = 20, cmt = "center", time = 18, ss = 2, ii = 12) |>
        et(.obs)
    )
  })

  test_that("an ss = 2 bolus then a full-interval ss = 2 infusion match central differences", {
    .check(
      et(amt = 50, cmt = "depot") |>
        et(amt = 100, cmt = "depot", time = 6, ss = 2, ii = 24) |>
        et(amt = 120, rate = 10, cmt = "center", time = 18, ss = 2, ii = 12) |>
        et(.obs)
    )
  })
})
