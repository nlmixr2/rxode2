rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A modeled rate()/dur() infusion that a reset or steady-state dose cancels before it delivers anything (#2962): it starts
  # at the time of the steady-state dose, or its lagged start is still to land.  The one-step methods serve both.
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center"
  .dur <- "\ndur(center) <- exp(td)"
  .rate <- "\nrate(center) <- exp(tr)"
  .lag <- "\nalag(center) <- exp(tl)"
  .p <- c(ka = 1.2, k = 0.2)
  .pD <- c(.p, td = log(5.5))
  .pR <- c(.p, tr = log(60 / 5.5))
  .tl <- c(tl = log(1.3))
  .methods <- c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")
  .inf <- function(rate, time = 2, ...) et(amt = 60, cmt = "center", rate = rate, time = time, ...)
  .depot <- function(ev, time, ...) {
    et(ev, amt = 100, time = time, cmt = "depot", ...) |>
      et(c(0.4, 3, 6.4, 9, 10.3, 14, 17.5, 19))
  }
  .reset <- function(rate) .inf(rate) |> et(time = 2.5, evid = 3) |> .depot(2.7)
  .grad <- function(txt, ev, p, method, ...) {
    suppressWarnings(suppressMessages(rxSolveAdjointRk4(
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
      maxSS = 50000,
      ...
    )))
  }
  .expectFd <- function(cases, ..., states = "") {
    for (.nm in names(cases)) {
      .c <- cases[[.nm]]
      .fd <- .adjFd(.c$txt, .c$ev, .c$p, ...)
      for (.m in .methods) {
        .a <- .grad(.c$txt, .c$ev, .c$p, .m, ...)
        for (.s in grep(paste0("rx__sens_", states), names(.fd), value = TRUE)) {
          expect_lt(max(abs(.a[[.s]] - .fd[[.s]])) / max(abs(.fd[[.s]]), 1), 1e-6, label = paste(.nm, .m, .s))
        }
      }
    }
  }

  test_that("a modeled infusion starting at the time of the ss dose that cancels it", {
    .expectFd(list(
      durSs1 = list(txt = paste0(.base, .dur), ev = .depot(.inf(-2), 2, ii = 12, ss = 1), p = .pD),
      durSs2 = list(txt = paste0(.base, .dur), ev = .depot(.inf(-2), 2, ii = 12, ss = 2), p = .pD),
      rateSs2 = list(txt = paste0(.base, .rate), ev = .depot(.inf(-1), 2, ii = 12, ss = 2), p = .pR)
    ))
  })

  test_that("a lagged modeled infusion cancelled before its start lands", {
    .expectFd(list(
      durReset = list(txt = paste0(.base, .dur, .lag), ev = .reset(-2), p = c(.pD, .tl)),
      rateReset = list(txt = paste0(.base, .rate, .lag), ev = .reset(-1), p = c(.pR, .tl)),
      durFReset = list(
        txt = paste0(.base, .dur, .lag, "\nf(center) <- fd"),
        ev = .reset(-2),
        p = c(.pD, .tl, fd = 0.7)
      ),
      durSs1 = list(txt = paste0(.base, .dur, .lag), ev = .depot(.inf(-2), 2.5, ii = 12, ss = 1), p = c(.pD, .tl))
    ))
  })

  test_that("one infusion running and one still to land at the same reset, and one given after it", {
    .ev <- .inf(-2, 0) |>
      et(amt = 30, cmt = "center", rate = -2, time = 2) |>
      et(time = 2.5, evid = 3) |>
      et(amt = 40, cmt = "center", rate = -2, time = 3) |>
      .depot(2.7)
    .expectFd(list(mixed = list(txt = paste0(.base, .dur, .lag), ev = .ev, p = c(.pD, .tl))))
  })

  test_that("a phantom modeled infusion: cancelled before it lands, or open at a cancelled one's stop", {
    .txt <- paste0(.base, .dur, .lag)
    .expectFd(list(
      cancelled = list(txt = .txt, ev = .inf(-2, evid = 7) |> et(time = 2.5, evid = 3) |> .depot(2.7), p = c(.pD, .tl)),
      # a fixed lag: the lag gradient of a phantom infusion is not covered here
      openLater = list(
        txt = paste0(.base, .dur, "\nalag(center) <- 1.3"),
        ev = .inf(-2) |>
          et(time = 2.5, evid = 3) |>
          et(amt = 40, cmt = "center", rate = -2, evid = 7, time = 3) |>
          .depot(2.7),
        p = .pD
      )
    ))
  })

  test_that("a steady-state modeled infusion cancelled by another steady-state dose at its own time", {
    .txt <- paste0(.base, .dur)
    .first <- .inf(-2, ii = 12, ss = 1)
    .expectFd(list(
      ss1 = list(txt = .txt, ev = .depot(.first, 2, ii = 12, ss = 1), p = .pD),
      ss2 = list(txt = .txt, ev = .depot(.first, 2, ii = 12, ss = 2), p = .pD)
    ))
  })

  test_that("a lagged steady-state record kept whole (ssAtDoseTime = FALSE) and cancelled before it lands", {
    .pL <- c(.pD, .tl)
    .txt <- paste0(.base, .dur, .lag)
    .expectFd(
      list(
        durSs1 = list(txt = .txt, ev = .inf(-2, ii = 12, ss = 1) |> et(time = 2.5, evid = 3) |> .depot(2.7), p = .pL),
        durSs2 = list(txt = .txt, ev = .inf(-2, ii = 12, ss = 2) |> et(time = 2.5, evid = 3) |> .depot(2.7), p = .pL),
        durBySs = list(txt = .txt, ev = .inf(-2, ii = 12, ss = 1) |> .depot(2.5, ii = 12, ss = 1), p = .pL),
        bolus = list(
          txt = paste0(.base, .lag),
          ev = .inf(0, ii = 12, ss = 1) |> et(time = 2.5, evid = 3) |> .depot(2.7),
          p = c(.p, .tl)
        )
      ),
      ssAtDoseTime = FALSE
    )
  })

  test_that("a cancelled whole steady-state record that would land with the dose cancelling it", {
    # a fixed lag, so the two times stay equal
    .txt <- paste0(.base, "\ndur(depot) <- exp(td)\ndur(center) <- exp(tc)\nalag(depot) <- 1.5")
    .ev <- et(amt = 100, cmt = "depot", rate = -2, time = 2, ii = 12, ss = 1) |>
      et(amt = 60, cmt = "center", rate = -2, time = 3.5, ii = 12, ss = 1) |>
      et(c(0.4, 3, 6.4, 9, 10.3, 14))
    .expectFd(list(tie = list(txt = .txt, ev = .ev, p = c(.pD, tc = log(3)))), ssAtDoseTime = FALSE)
  })

  test_that("a cancelled whole steady-state record that lands with an unrelated applied one", {
    .txt <- paste(
      "d/dt(a) <- -ka*a",
      "d/dt(center) <- ka*a - k*center",
      "d/dt(p3) <- -k*p3",
      "dur(center) <- exp(tc)",
      "alag(center) <- 1.5",
      "dur(p3) <- exp(td)",
      "alag(p3) <- 1.5",
      sep = "\n"
    )
    .ev <- et(amt = 60, cmt = "p3", rate = -2, time = 2, ii = 12, ss = 1) |>
      et(amt = 100, cmt = "center", rate = -2, time = 2, ii = 12, ss = 1) |>
      et(amt = 60, cmt = "a", time = 2, ii = 12, ss = 1) |>
      et(c(0.4, 3, 6.4, 9.2, 10.3))
    # only the states the cancelled record reaches: the one that lands (p3) is not served
    .expectFd(
      list(third = list(txt = .txt, ev = .ev, p = c(.pD, tc = log(3)))),
      ssAtDoseTime = FALSE,
      states = "(a|center)_"
    )
  })

  test_that("a lagged steady-state modeled infusion replaced by another steady-state dose at its own time", {
    .ev <- .inf(-2, 0, ii = 12, ss = 1) |>
      et(amt = 100, cmt = "depot", time = 0, ii = 12, ss = 1) |>
      et(time = 3, evid = 3) |>
      .depot(4)
    .expectFd(list(replaced = list(txt = paste0(.base, .dur, .lag), ev = .ev, p = c(.pD, .tl))))
  })

  test_that("a lagged steady-state modeled infusion stays refused, not wrong", {
    # its lagged start is ignored by its own steady-state solve, not cancelled
    .txt <- paste0(.base, .dur, .lag)
    .ev <- .inf(-2, 0, ii = 5, ss = 1) |> et(c(0.4, 3, 6.4, 9))
    for (.m in .methods) {
      expect_error(.grad(.txt, .ev, c(.pD, .tl), .m), "could not solve the system", label = .m)
    }
    # also when a reset or a later steady-state dose follows, before or after the start lands
    .ss <- .inf(-2, 0, ii = 12, ss = 1)
    .evs <- list(
      .ss |> et(time = 3, evid = 3) |> .depot(4),
      .ss |> .depot(3, ii = 12, ss = 1),
      .ss |> et(time = 0.5, evid = 3) |> et(amt = 100, cmt = "depot", time = 0.7) |> .depot(6, ii = 12, ss = 1)
    )
    for (.k in seq_along(.evs)) {
      for (.m in .methods) {
        expect_error(.grad(.txt, .evs[[.k]], c(.pD, .tl), .m), "could not solve the system", label = paste(.k, .m))
      }
    }
    # a lag of 0 and an infusion longer than ii, cut by a reset before its stop
    .ev0 <- .inf(-2, 0, ii = 5, ss = 1) |> et(time = 3, evid = 3) |> et(c(1, 2, 4))
    for (.m in .methods) {
      expect_error(
        .grad(paste0(.base, .dur, "\nalag(center) <- 0*ka"), .ev0, c(.p, td = log(8)), .m),
        "could not solve the system",
        label = paste("zero lag", .m)
      )
    }
  })

  test_that("a lagged fixed-rate steady-state infusion is served with a later modeled one", {
    .ev <- et(amt = 60, cmt = "center", rate = 20, time = 0, ii = 12, ss = 1) |>
      et(amt = 100, cmt = "depot", rate = -2, time = 24, ii = 12, ss = 1) |>
      et(c(1, 6.4, 14, 25, 28, 33))
    .expectFd(list(fixed = list(txt = paste0(.base, .lag, "\ndur(depot) <- exp(td)"), ev = .ev, p = c(.pD, .tl))))
    # lasting exactly ii, with a later ss = 2 modeled infusion longer than its own ii
    .ev <- et(amt = 60, cmt = "center", rate = 5, time = 0, ii = 12, ss = 1) |>
      et(amt = 100, cmt = "depot", rate = -2, time = 24, ii = 5, ss = 2) |>
      et(c(1, 6.4, 14, 25, 30))
    .txt <- paste0(.base, "\nalag(center) <- 1.3\ndur(depot) <- exp(td)")
    .expectFd(list(fullIi = list(txt = .txt, ev = .ev, p = c(.p, td = log(8)))))
  })
})
