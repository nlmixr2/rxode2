rxTest({
  # A steady-state infusion reads f() before its own dose is counted, a steady-state bolus after it: the event
  # sensitivities of an f() that reads the dose history against central differences, mixed derivatives included.
  .obs <- c(0.4, 1.13, 2.21, 3.33, 4.71, 6.17, 8.23, 10.41, 13.7, 17.9)
  .ctl <- list(method = "dop853", atol = 1e-12, rtol = 1e-12, ssAtol = 1e-12, ssRtol = 1e-12, maxSS = 1000)
  .p <- c(tlag = -0.7, tcl = -1.2, tf = -0.1)
  .cent <- function(ev, ...) et(ev, cmt = "cent", ...)
  .withWT <- function(ev) {
    .e <- as.data.frame(ev |> et(.obs))
    .e$WT <- 6 + 3 * sin(1.7 * .e$time)
    .e
  }
  .txt <- function(hist, lag = "exp(tlag)", more = "") {
    paste0(
      "d/dt(cent) <- -exp(tcl) * cent\nf(cent) <- exp(tf) * (1 + ",
      hist,
      ")\n",
      if (nzchar(lag)) paste0("alag(cent) <- ", lag, "\n"),
      more
    )
  }
  .solve <- function(m, p, ev, ...) as.data.frame(do.call(rxSolve, c(list(m, p, ev), .ctl, list(...))))$cent
  .err <- function(a, b) max(abs(a - b)) / max(abs(b), 1e-3)
  .expectFd <- function(txt, p, ev, ..., tol2 = 1e-5) {
    .m <- rxode2(txt)
    .s <- rxode2(txt, calcSens = names(p), calcSens2 = names(p), eventSens = "jump")
    .y <- function(d) .solve(.m, p + d, ev, ...)
    .e <- function(i, h) h * (names(p) == i)
    .g <- as.data.frame(do.call(rxSolve, c(list(.s, p, ev), .ctl, list(...))))
    expect_equal(.g$cent, .y(0), tolerance = 1e-10)
    for (.i in names(p)) {
      .fd <- (.y(.e(.i, 1e-5)) - .y(.e(.i, -1e-5))) / 2e-5
      expect_lt(.err(.g[[sprintf("rx__sens_cent_BY_%s__", .i)]], .fd), 1e-7, label = .i)
      for (.j in names(p)) {
        .a <- .e(.i, 3e-4)
        .b <- .e(.j, 3e-4)
        .fd <- (.y(.a + .b) - .y(.a - .b) - .y(.b - .a) + .y(-.a - .b)) / (4 * 3e-4^2)
        expect_lt(.err(.g[[sprintf("rx__sens_cent_BY_%s_BY_%s__", .i, .j)]], .fd), tol2, label = paste(.i, .j))
      }
    }
  }
  .tl <- "0.02 * tlast0()"
  .td <- "0.1 * tad0()"
  .after <- function(...) .cent(et(), amt = 100) |> .cent(amt = 50, time = 4, ii = 12, ...)

  test_that("a steady-state data duration or rate without an earlier dose", {
    .expectFd(.txt(.tl), .p, .withWT(.cent(et(), amt = 100, dur = 3, ii = 12, ss = 1, time = 1)))
    .expectFd(.txt(.tl), .p, .withWT(.cent(et(), amt = 100, dur = 5, ii = 3, ss = 1)))
    .expectFd(.txt(.td), .p, .withWT(.cent(et(), amt = 100, rate = 20, ii = 3, ss = 1)))
  })

  test_that("a steady-state data duration or rate after an earlier dose", {
    .lag <- "exp(tlag) * (1 + 0.05 * WT)"
    .expectFd(.txt(.tl, .lag), .p, .withWT(.after(dur = 2, ss = 1)))
    .expectFd(.txt(.td, .lag), .p, .withWT(.after(dur = 2, ss = 2)))
    .expectFd(.txt(.td, .lag), .p, .withWT(.after(rate = 30, ss = 1)))
    .expectFd(.txt("0.1 * dosenum()", .lag), .p, .withWT(.after(rate = 30, ss = 2)))
  })

  test_that("the same without a lag, where no dose time moves", {
    .expectFd(.txt(.td, ""), .p[-1], .withWT(.after(rate = 30, ss = 1)))
    .expectFd(.txt(.td, ""), .p[-1], .withWT(.after(dur = 2, ss = 1)))
    .expectFd(.txt("0.1 * dosenum()", ""), .p[-1], .withWT(.after(dur = 2, ss = 2)))
  })

  test_that("a steady-state modeled rate() or dur()", {
    .ev <- .withWT(.cent(et(), amt = 100, rate = -1, ii = 8, ss = 1, time = 1))
    .expectFd(.txt(.td, more = "rate(cent) <- 27\n"), .p, .ev)
    .expectFd(.txt(.tl, more = "rate(cent) <- 27\n"), .p, .ev)
    .ev <- .withWT(.cent(et(), amt = 100, rate = -2, ii = 8, ss = 1, time = 1))
    .expectFd(.txt(.td, more = "dur(cent) <- 4\n"), .p, .ev)
  })

  test_that("a covariate in alag() of a bolus the steady state pushes (lag beyond ii)", {
    .ev <- .withWT(.cent(et(), amt = 100, ii = 2, ss = 1))
    .expectFd(.txt(.td, "5 * exp(tlag) * (1 + 0.05 * WT)"), .p, .ev)
  })

  test_that("a covariate in alag() of a steady-state data duration beyond ii", {
    .t <- .txt("0.05 * t", "exp(tlag) * (1 + 0.05 * WT)")
    .expectFd(.t, .p, .withWT(.cent(et(), amt = 50, time = 4, dur = 5, ii = 3, ss = 1)))
  })

  test_that("third order: the dose history of f() moves with the lag as f() reads it", {
    .o <- c(0.2, 2.4, 3, 8.2, 9.3, 14)
    .h <- 3e-3
    .one <- function(...) .cent(et(), amt = 100, time = 1, ...) |> et(.o)
    .two <- function(...) .after(...) |> et(.o)
    .expect3 <- function(txt, evs) {
      .m <- rxode2(txt)
      .s <- rxode2(txt, calcSens = "tlag", calcSens2 = "tlag", calcSens3 = "tlag", eventSens = "jump")
      for (.n in names(evs)) {
        .y <- function(d) .solve(.m, .p + d * (names(.p) == "tlag"), evs[[.n]])
        .fd <- (.y(2 * .h) - 2 * .y(.h) + 2 * .y(-.h) - .y(-2 * .h)) / (2 * .h^3)
        .g <- as.data.frame(do.call(rxSolve, c(list(.s, .p, evs[[.n]]), .ctl)))
        expect_lt(.err(.g$rx__sens_cent_BY_tlag_BY_tlag_BY_tlag__, .fd), 1e-4, label = .n)
      }
    }
    for (.f in c(.tl, .td)) {
      .expect3(
        .txt(.f),
        list(
          rate = .one(rate = 20),
          ssDur = .one(dur = 5, ss = 1, ii = 12),
          rateAfter = .two(rate = 20),
          ssRateAfter = .two(rate = 20, ss = 1),
          ssDurAfter = .two(dur = 2, ss = 1)
        )
      )
      .expect3(
        .txt(.f, more = "rate(cent) <- 20\n"),
        list(modRate = .one(rate = -1), ssModRate = .one(rate = -1, ss = 1, ii = 12))
      )
    }
    # the last dose went into another compartment, which has no lag
    .per <- function(...) {
      .cent(et(), amt = 100) |> et(amt = 20, cmt = "per", time = 2) |> .cent(amt = 50, time = 4, ...) |> et(.o)
    }
    for (.f in c(.tl, .td, "0.02 * tlast0() + 0.03 * tlast0(cent)")) {
      .expect3(
        .txt(.f, more = "d/dt(per) <- -0.2 * per\n"),
        list(
          perSsRate = .per(rate = 30, ss = 1, ii = 6),
          perSsDur = .per(dur = 5, ss = 1, ii = 3),
          perSs2Dur = .per(dur = 2, ss = 2, ii = 12),
          perRate = .per(rate = 30),
          perBolus = .per()
        )
      )
    }
  })
})
