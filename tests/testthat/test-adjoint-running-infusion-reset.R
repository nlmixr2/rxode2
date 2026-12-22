rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A modeled rate()/dur() infusion still running when a steady-state dose (ss = 1 or 2) or a reset arrives is cancelled by it:
  # the solve ignores the infusion's stop.  Its window then ends at that dose and does not move with the parameters;
  # the stop must not add a boundary term.  Observations avoid the stop times (a kink).
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center"
  .p <- c(ka = 1.2, k = 0.2)
  .obs <- c(0.4, 3, 6.4, 9, 10.3, 14, 17.5, 19, 24.6, 30.7, 40.9)
  .run <- function(txt, ev, p, method = "liblsodaadj", .fd = .adjFd(txt, ev, p)) {
    .a <- suppressWarnings(suppressMessages(
      rxSolveAdjointRk4(
        txt,
        ev,
        params = p,
        calcSens = names(p),
        method = method,
        atol = 1e-10,
        rtol = 1e-10,
        hmin = if (method == "rk4s") 0.001 else 0,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 50000
      )
    ))
    max(vapply(names(.fd), function(.n) max(abs(.a[[.n]] - .fd[[.n]])) / max(abs(.fd[[.n]]), 1), 0))
  }
  .ev <- function(rr, ss, dur) {
    et(amt = 60, cmt = "center", rate = rr) |>
      et(amt = 100, time = 5.1, cmt = "depot", ii = 12, ss = ss) |>
      et(.obs)
  }
  test_that("a modeled infusion running at an ss dose: gradient equals finite differences", {
    for (.ss in 1:2) {
      # duration 5.5 (running at the ss dose at 5.1), 2.4 (over before it), 30 (longer than ii)
      for (.d in c(5.5, 2.4, 30)) {
        .e <- .ev(-2, .ss)
        .r <- .run(paste0(.base, "\ndur(center) <- exp(td)"), .e, c(.p, td = log(.d)))
        # (a result declined by the engine is NaN: never a wrong number)
        expect_true(is.nan(.r) || .r < 1e-6, info = paste("dur", .d, "ss", .ss))
      }
      for (.d in c(5.5, 2.4)) {
        .r <- .run(paste0(.base, "\nrate(center) <- exp(tr)"), .ev(-1, .ss), c(.p, tr = log(60 / .d)))
        expect_true(is.nan(.r) || .r < 1e-6, info = paste("rate", .d, "ss", .ss))
      }
    }
  })
  .oneStep <- c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")
  test_that("one-step methods: a modeled infusion cancelled by an ss dose or a reset ends its window there", {
    .txtD <- paste0(.base, "\ndur(center) <- exp(td)")
    .txtR <- paste0(.base, "\nrate(center) <- exp(tr)")
    .txtDepot <- paste0(.base, "\ndur(depot) <- exp(td)")
    .reset <- et(amt = 60, cmt = "center", rate = -2) |>
      et(time = 5.1, evid = 3) |>
      et(amt = 100, time = 5.1, cmt = "depot") |>
      et(.obs)
    .cases <- list(
      list(.txtD, .ev(-2, 1), c(.p, td = log(5.5))),
      list(.txtD, .ev(-2, 2), c(.p, td = log(5.5))),
      list(.txtR, .ev(-1, 1), c(.p, tr = log(60 / 5.5))),
      list(.txtD, .reset, c(.p, td = log(5.5))),
      # the ss dose's own modeled infusion into the compartment of the one it cancels
      list(
        .txtDepot,
        et(amt = 50, cmt = "depot", rate = -2) |>
          et(amt = 100, time = 6, cmt = "depot", ii = 12, ss = 1, rate = -2) |>
          et(.obs),
        c(.p, td = log(7))
      ),
      list(
        .txtDepot,
        et(amt = 50, cmt = "depot", rate = -2) |>
          et(amt = 100, time = 6, cmt = "depot", ii = 12, ss = 2, rate = -2) |>
          et(.obs),
        c(.p, td = log(7))
      )
    )
    for (.k in seq_along(.cases)) {
      .c <- .cases[[.k]]
      .fd <- .adjFd(.c[[1]], .c[[2]], .c[[3]])
      for (.m in .oneStep) {
        expect_lt(.run(.c[[1]], .c[[2]], .c[[3]], .m, .fd), 1e-6, label = paste("case", .k, .m))
      }
    }
  })
  test_that("a fixed-duration or fixed-rate infusion with a modeled f() cancelled by an ss dose or a reset", {
    # f() scales the rate of a fixed duration only while the infusion runs and moves the end of a fixed rate only when
    # it is reached.  First a reset and a second dose, then ss doses, then a reset at the infusion's own start time.
    .txt <- paste0(.base, "\nf(center) <- exp(tf)")
    .pF <- c(.p, tf = -0.3)
    .inf <- list(et(amt = 60, cmt = "center", dur = 5.5), et(amt = 60, cmt = "center", rate = 7))
    for (.i in seq_along(.inf)) {
      .cases <- list(
        .inf[[.i]] |> et(time = 5.1, evid = 3) |> et(amt = 100, time = 5.1, cmt = "depot") |> et(.obs),
        .inf[[.i]] |> et(amt = 100, time = 5.1, cmt = "depot", ii = 12, ss = 1) |> et(.obs),
        .inf[[.i]] |> et(amt = 100, time = 5.1, cmt = "depot", ii = 12, ss = 2) |> et(.obs),
        .inf[[.i]] |> et(time = 0, evid = 3) |> et(amt = 100, time = 2, cmt = "center", dur = 3) |> et(.obs)
      )
      for (.k in seq_along(.cases)) {
        .fd <- .adjFd(.txt, .cases[[.k]], .pF)
        for (.m in c("liblsodaadj", .oneStep)) {
          expect_lt(.run(.txt, .cases[[.k]], .pF, .m, .fd), 1e-6, label = paste("infusion", .i, "case", .k, .m))
        }
      }
    }
  })
  test_that("the stop of a steady-state infusion ends neither its own bioavailability term nor another infusion's", {
    .txt <- paste0(.base, "\nf(center) <- exp(tf)")
    .pF <- c(.p, tf = -0.3)
    for (.ss in 1:2) {
      for (.inf in list(list(rate = 20), list(dur = 2.3), list(rate = 7))) {
        # alone, and with a second infusion running over the stop (rate = 7: longer than ii)
        for (.two in c(FALSE, TRUE)) {
          .ev2 <- do.call(et, c(list(amt = 60, time = 2, cmt = "center", ii = 6, ss = .ss), .inf)) |>
            et(amt = 20, time = 1, cmt = "depot")
          if (.two) {
            .ev2 <- et(.ev2, amt = 40, time = 3.2, cmt = "center", rate = 10)
          }
          .ev2 <- et(.ev2, .obs)
          .fd <- .adjFd(.txt, .ev2, .pF)
          for (.m in c("liblsodaadj", .oneStep)) {
            expect_lt(.run(.txt, .ev2, .pF, .m, .fd), 1e-6, label = paste("ss", .ss, names(.inf), .inf[[1]], .m))
          }
        }
      }
    }
  })
  test_that("the running infusion's window is served (not declined) when its stop is cancelled", {
    .r <- .run(paste0(.base, "\ndur(center) <- exp(td)"), .ev(-2, 2), c(.p, td = log(5.5)))
    expect_true(is.finite(.r) && .r < 1e-6)
  })
})
