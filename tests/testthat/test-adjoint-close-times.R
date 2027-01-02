rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Distinct event times that are almost equal: the backward sweep has to keep
  # their jumps apart wherever the forward solve did.
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center"
  .txtF <- paste0(.base, "\nf(depot) <- bio")
  .p0 <- c(ka = 1.2, k = 0.2)
  .pF <- c(ka = 1.2, k = 0.2, bio = 0.8)

  test_that("events closer together than 1e-8 stay distinct in every driver", {
    # distinct times closer than the old absolute matching tolerances (1e-8 in
    # liblsodaadj, 1e-9 in abs) must not be merged into one event time
    .near <- function(d) {
      list(
        multiplyDose = list(
          txt = .base,
          p = .p0,
          ev = et(amt = 100, cmt = "depot") |>
            et(time = 3, evid = 6, amt = 0.5, cmt = "depot") |>
            et(time = 3 + d, amt = 80, cmt = "depot") |>
            et(c(1, 4, 6))
        ),
        doseMultiply = list(
          txt = .base,
          p = .p0,
          ev = et(amt = 100, cmt = "depot") |>
            et(time = 3, amt = 80, cmt = "depot") |>
            et(time = 3 + d, evid = 6, amt = 0.5, cmt = "depot") |>
            et(c(1, 4, 6))
        ),
        doseMultiplyF = list(
          txt = .txtF,
          p = .pF,
          ev = et(amt = 100, cmt = "depot") |>
            et(time = 3, amt = 80, cmt = "depot") |>
            et(time = 3 + d, evid = 6, amt = 0.5, cmt = "center") |>
            et(c(1, 4, 6))
        ),
        multiplyBeforeLastObs = list(
          txt = .base,
          p = .p0,
          ev = et(amt = 100, cmt = "depot") |> et(c(1, 3)) |> et(time = 3 - d, evid = 6, amt = 0.5, cmt = "depot")
        )
      )
    }
    .cases <- c(.near(5e-9), stats::setNames(.near(5e-10), paste0(names(.near(5e-10)), "5e-10")))
    for (.nm in names(.cases)) {
      .k <- .cases[[.nm]]
      .ref <- .adjFd(.k$txt, .k$ev, .k$p)
      for (.m in c("rk4s", "ros4s", "liblsodaadj", "cvodesadj", "abs")) {
        .a <- rxSolveAdjointRk4(
          .k$txt,
          .k$ev,
          params = .k$p,
          calcSens = names(.k$p),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10,
          hmin = if (.m %in% c("rk4s", "abs")) 0.001 else 0
        )
        expect_equal(nrow(.a), length(.ref[[1]]), label = paste(.nm, .m, "rows"))
        for (.cn in names(.ref)) {
          expect_lt(max(abs(.a[[.cn]] - .ref[[.cn]])), 1e-6, label = paste(.nm, .m, .cn))
        }
      }
    }
  })

  test_that("events a few ulps apart at large times stay distinct in every driver", {
    # the matching tolerance scales with the time, so it must stay at the forward
    # solve's own (2 ulp) rather than a fixed fraction of the time
    .far <- function(t0, d) {
      list(
        obsDose = list(
          txt = .txtF,
          p = .pF,
          ev = et(time = t0, amt = 100, cmt = "depot") |>
            et(t0 + c(1, 3, 6)) |>
            et(time = t0 + 3 + d, amt = 80, cmt = "depot")
        ),
        multiplyDose = list(
          txt = .base,
          p = .p0,
          ev = et(time = t0, amt = 100, cmt = "depot") |>
            et(time = t0 + 3, evid = 6, amt = 0.5, cmt = "depot") |>
            et(time = t0 + 3 + d, amt = 80, cmt = "depot") |>
            et(t0 + c(1, 4, 6))
        ),
        doseMultiplyF = list(
          txt = .txtF,
          p = .pF,
          ev = et(time = t0, amt = 100, cmt = "depot") |>
            et(time = t0 + 3, amt = 80, cmt = "depot") |>
            et(time = t0 + 3 + d, evid = 6, amt = 0.5, cmt = "center") |>
            et(t0 + c(1, 4, 6))
        )
      )
    }
    # at t = 1e4 the finite difference itself is good to about 2e-6
    .grid <- list(
      list(t0 = 100, d = 2e-9, tol = 1e-6, meths = c("rk4s", "ros4s", "liblsodaadj", "cvodesadj", "abs")),
      list(t0 = 1e4, d = 1e-7, tol = 1e-5, meths = c("rk4s", "ros4s", "liblsodaadj", "cvodesadj"))
    )
    for (.g in .grid) {
      .cases <- .far(.g$t0, .g$d)
      for (.nm in names(.cases)) {
        .k <- .cases[[.nm]]
        .ref <- .adjFd(.k$txt, .k$ev, .k$p)
        for (.m in .g$meths) {
          .a <- rxSolveAdjointRk4(
            .k$txt,
            .k$ev,
            params = .k$p,
            calcSens = names(.k$p),
            method = .m,
            atol = 1e-10,
            rtol = 1e-10,
            hmin = if (.m %in% c("rk4s", "abs")) 0.001 else 0
          )
          expect_equal(nrow(.a), length(.ref[[1]]), label = paste(.nm, .g$t0, .m, "rows"))
          for (.cn in names(.ref)) {
            expect_lt(max(abs(.a[[.cn]] - .ref[[.cn]])), .g$tol, label = paste(.nm, .g$t0, .m, .cn))
          }
        }
      }
    }
  })

  test_that("abs groups close events as its forward stepped", {
    # abs takes no step across an interval within its own step tolerance (about
    # 1.5e-11 * |t| at the default maxsteps), but that interval is still a call,
    # so the events at its two ends stay apart; liblsodaadj and cvodesadj are the
    # controls
    .sc <- function(t0, d, p) {
      list(
        multiplyDose = list(
          txt = .base,
          p = p,
          ev = et(time = t0, amt = 100, cmt = "depot") |>
            et(time = t0 + 3, evid = 6, amt = 0.5, cmt = "depot") |>
            et(time = t0 + 3 + d, amt = 80, cmt = "depot") |>
            et(t0 + c(1, 4, 6))
        ),
        doseObsAfter = list(
          txt = .base,
          p = p,
          ev = et(time = t0, amt = 100, cmt = "depot") |>
            et(time = t0 + 3, amt = 80, cmt = "depot") |>
            et(t0 + c(1, 3 + d, 6))
        ),
        replaceDose = list(
          txt = .base,
          p = p,
          ev = et(time = t0, amt = 100, cmt = "depot") |>
            et(time = t0 + 3, evid = 5, amt = 30, cmt = "center") |>
            et(time = t0 + 3 + d, amt = 80, cmt = "depot") |>
            et(t0 + c(1, 4, 6))
        ),
        resetDose = list(
          txt = .base,
          p = p,
          ev = et(time = t0, amt = 100, cmt = "depot") |>
            et(time = t0 + 3, evid = 3) |>
            et(time = t0 + 3 + d, amt = 80, cmt = "depot") |>
            et(t0 + c(1, 4, 6))
        ),
        dosesLagged = list(
          txt = paste0(.base, "\nalag(depot) <- lg"),
          p = c(p, lg = 0.5),
          ev = et(time = t0, amt = 100, cmt = "depot") |>
            et(time = t0 + 3, amt = 80, cmt = "depot") |>
            et(time = t0 + 3 + d, amt = 50, cmt = "depot") |>
            et(t0 + c(1, 4.5, 6))
        )
      )
    }
    .slow <- c(ka = 0.05, k = 0.02)
    # per-method tolerances: at t = 1e4 abs reaches about 1.5e-5 and cvodesadj
    # about 1.2e-4 of the finite difference
    .tight <- c(abs = 1e-5, liblsodaadj = 1e-5, cvodesadj = 1e-5)
    .far <- c(abs = 1e-4, liblsodaadj = 1e-5, cvodesadj = 5e-4)
    .grid <- list(
      list(1e4, 1e-7, .slow, .far),
      list(100, 1e-9, .slow, .tight),
      list(1, 1e-11, .slow, .tight),
      list(1, 1e-12, .slow, .tight),
      list(100, 1e-13, .slow, .tight),
      list(100, 3e-11, .p0, .tight)
    )
    for (.g in .grid) {
      .cases <- .sc(.g[[1]], .g[[2]], .g[[3]])
      if (identical(.g[[3]], .slow)) {
        .cases <- .cases[c("multiplyDose", "doseObsAfter")]
      }
      for (.nm in names(.cases)) {
        .k <- .cases[[.nm]]
        .ref <- .adjFd(.k$txt, .k$ev, .k$p, method = "liblsoda", maxsteps = 1e6)
        for (.m in c("abs", "liblsodaadj", "cvodesadj")) {
          .a <- rxSolveAdjointRk4(
            .k$txt,
            .k$ev,
            params = .k$p,
            calcSens = names(.k$p),
            method = .m,
            atol = 1e-10,
            rtol = 1e-10,
            hmin = if (.m == "abs") 0.001 else 0
          )
          for (.cn in names(.ref)) {
            expect_lt(max(abs(.a[[.cn]] - .ref[[.cn]])), .g[[4]][[.m]], label = paste(.nm, .g[[1]], .g[[2]], .m, .cn))
          }
        }
      }
    }
  })
})
