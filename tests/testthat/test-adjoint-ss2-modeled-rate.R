rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # An ss = 2 infusion whose rate() or dur() is modeled: the added regimen's
  # steady state is the fixed point of its own period, whose ON phase moves with
  # the parameters, so its sensitivity carries the dR/dp forcing and the moving
  # ON->OFF boundary, as an ss = 1 one does (#2330).
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\n"
  .cases <- list(
    rate = list(txt = paste0(.base, "rate(depot) <- exp(lr)"), p = c(ka = 1.2, k = 0.2, lr = log(40)), rate = -1),
    dur = list(txt = paste0(.base, "dur(depot) <- exp(ld)"), p = c(ka = 1.2, k = 0.2, ld = log(2.5)), rate = -2),
    durF = list(
      txt = paste0(.base, "dur(depot) <- exp(ld)\nf(depot) <- expit(tf)"),
      p = c(ka = 1.2, k = 0.2, ld = log(2.5), tf = 0.4),
      rate = -2
    )
  )
  .ev <- function(rate) {
    et(amt = 50, cmt = "depot", rate = rate) |>
      et(amt = 100, cmt = "depot", time = 6, ss = 2, ii = 24, rate = rate) |>
      et(c(2.2, 5.3, 6.5, 7.4, 9.2, 12.3, 20.1))
  }

  .check <- function(.cs, .methods, .e = .ev(.cs$rate)) {
    .ref <- .adjFd(.cs$txt, .e, .cs$p)
    for (.m in .methods) {
      .a <- rxSolveAdjointRk4(
        .cs$txt,
        .e,
        params = .cs$p,
        calcSens = names(.cs$p),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10,
        hmin = if (.m == "rk4s") 0.001 else 0,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 50000
      )
      for (.cn in names(.ref)) {
        expect_lt(max(abs(.a[[.cn]] - .ref[[.cn]])), 1e-6, label = paste(.m, .cn))
      }
    }
  }

  for (.n in names(.cases)) {
    test_that(paste("an ss = 2 infusion with a modeled", .n, "matches central differences"), {
      .check(.cases[[.n]], c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s", "liblsodaadj"))
    })
  }

  test_that("two modeled ss = 2 infusions, and one at the first record, match central differences", {
    .two <- et(amt = 50, cmt = "depot", rate = -1) |>
      et(amt = 100, cmt = "depot", time = 6, ss = 2, ii = 24, rate = -1) |>
      et(amt = 80, cmt = "depot", time = 14, ss = 2, ii = 12, rate = -1) |>
      et(c(2.2, 6.5, 9.2, 13, 15, 20.1, 30))
    .check(.cases$rate, c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s"), .two)
    .first <- et(amt = 100, cmt = "depot", ss = 2, ii = 24, rate = -1) |> et(c(0.5, 2.2, 6.5, 20.1))
    .check(.cases$rate, c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s", "liblsodaadj"), .first)
  })

  # A fixed-rate or fixed-duration ss = 2 infusion with a modeled f(): F moves
  # the stop (fixed rate) or scales the rate (fixed dur) of the added regimen's
  # period and of the infusion the record starts.
  test_that("an ss = 2 fixed-rate or fixed-duration infusion with a modeled f() matches central differences", {
    .cs <- list(txt = paste0(.base, "f(depot) <- expit(tf)"), p = c(ka = 1.2, k = 0.2, tf = 0.4))
    .ms <- c("rk4s", "dop853s", "ros4s", "radauiia5s", "liblsodaadj")
    .mk <- function(...) {
      et(amt = 50, cmt = "depot") |>
        et(amt = 100, cmt = "depot", time = 6, ss = 2, ...) |>
        et(c(2.2, 6.5, 9.2, 15, 20.1, 30))
    }
    .check(.cs, .ms, .mk(ii = 24, rate = 40))
    .check(.cs, .ms, .mk(ii = 24, dur = 2.5))
    .check(.cs, .ms, .mk(ii = 8, rate = 5))
    .check(.cs, .ms, .mk(ii = 8, dur = 20))
  })

  # (the one-step methods reverse it: test-adjoint-ss-modeled-long.R)
  test_that("liblsodaadj still refuses an ss = 2 modeled infusion longer than ii", {
    .cs <- .cases$dur
    .cs$p["ld"] <- log(30)
    .run <- function(.m) {
      rxSolveAdjointRk4(.cs$txt, .ev(-2), params = .cs$p, calcSens = names(.cs$p), method = .m)
    }
    .l <- suppressWarnings(.run("liblsodaadj"))
    expect_true(all(is.na(.l$rx__sens_center_BY_ld__)))
  })
})
