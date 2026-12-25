# The jumps of the eta tangents at the dosing records (helper-adjoint-tangent-jump.R): replace, multiply, compartment off, resets, zero derivatives and ties
rxTest({
  .t0 <- c("tcl", "tvm")
  .E <- c("eta.cl", "eta.F")
  .EL <- c(.E, "eta.lag")
  .FL <- c(.t0, "tF", "tlag", .EL)
  .m <- paste0(.tjOne, .tjF, .tjL)

  test_that("replace, multiply, compartment off, resets and EVID 7", {
    .b0 <- et(amt = 100, cmt = "cent")
    .i0 <- .b0 |> et(amt = 100, time = 2, cmt = "cent", rate = 20)
    .off <- function(e, t, c = "cent") et(e, amt = 0, time = t, cmt = paste0("-", c), evid = 2)
    .x <- list(
      replace = et(.i0, amt = 4, time = 4, cmt = "cent", evid = 5),
      multiply = et(.i0, amt = 0.3, time = 4, cmt = "cent", evid = 6),
      `replace, lagged dose under way` = et(.b0, amt = 50, time = 0.3, cmt = "cent", evid = 5),
      `multiply, lagged dose under way` = et(.b0, amt = 0.5, time = 0.3, cmt = "cent", evid = 6),
      off = .off(.i0, 4) |> et(amt = 60, time = 8, cmt = "cent"),
      `off, two lagged doses at one time` = .off(.b0, 2) |>
        et(amt = 60, time = 3, cmt = "cent") |>
        et(amt = 20, time = 3, cmt = "cent"),
      reset = et(.i0, time = 3.5, evid = 3) |> et(amt = 60, time = 5, cmt = "cent"),
      `reset and dose` = et(.i0, amt = 60, time = 5, cmt = "cent", evid = 4),
      `wiped stop, then an infusion` = et(amt = 100, cmt = "cent", rate = 20) |>
        et(time = 3, evid = 3) |>
        et(amt = 50, time = 3, cmt = "cent", rate = 20),
      `evid 7` = et(.b0, amt = 50, time = 3, cmt = "cent", evid = 7)
    )
    for (.n in names(.x)) {
      .tjExpect(.n, .m, .EL, .FL, .tjEv(.x[[.n]]))
    }
    # a lagged dose that switches its compartment on while drug flows in
    .tjExpect(
      "off with inflow",
      paste0(.tjOral, .tjFd, .tjL),
      .EL,
      c("tka", .FL),
      .tjEv(.off(et(amt = 100, cmt = "depot"), 0.5) |> et(amt = 60, time = 3, cmt = "cent"))
    )
  })

  test_that("a lagged replace or multiply during an infusion whose rate a parameter moves", {
    # the tangents jump by L_a (g - 1) R there, so its derivative has R_p: f() of a fixed duration, rate() and dur()
    .r5 <- function(e) et(e, amt = 10, time = 2, cmt = "cent", evid = 5)
    .r6 <- function(e) et(e, amt = 0.5, time = 2, cmt = "cent", evid = 6)
    .fix <- et(amt = 100, cmt = "cent", dur = 5)
    .two <- et(.fix, amt = 60, time = 1, cmt = "cent", dur = 4)
    .p <- .tjP
    .p["tdur"] <- log(5)
    .er <- c(.EL, "eta.r")
    .ed <- c(.EL, "eta.d")
    .csR <- c(.t0, "tF", "tlag", "trate", .er)
    .csD <- c(.t0, "tF", "tlag", "tdur", .ed)
    .mr <- et(amt = 200, cmt = "cent", rate = -1)
    .md <- et(amt = 100, cmt = "cent", rate = -2)
    .tjExpect("replace, duration", .m, .EL, .FL, .tjEv(.r5(.fix)), fd = TRUE)
    .tjExpect("multiply, duration", .m, .EL, .FL, .tjEv(.r6(.fix)), fd = TRUE)
    .tjExpect("replace, two infusions", .m, .EL, .FL, .tjEv(.r5(.two)), fd = TRUE)
    .tjExpect("replace, rate()", paste0(.m, .tjR), .er, .csR, .tjEv(.r5(.mr)), fd = TRUE)
    .tjExpect("multiply, dur()", paste0(.m, .tjD), .ed, .csD, .tjEv(.r6(.md)), p = .p, fd = TRUE)
    # not an infusion that a reset has ended, nor one that starts or stops later at the same time
    .cut <- et(.fix, time = 1, evid = 3)
    .tjExpect("multiply after a reset", .m, .EL, .FL, .tjEv(.r6(et(.cut, amt = 50, time = 1.5, cmt = "cent"))))
    .tjExpect("start after it", .m, .EL, .FL, .tjEv(et(.r5(.fix), amt = 60, time = 2, cmt = "cent", dur = 3)))
    # an eta in the lag only, a theta in the rate
    .b <- paste0(.tjOne, "\nf(cent) <- exp(tF)", .tjL)
    .tjExpect("theta in f()", .b, "eta.lag", c(.t0, "tF", "tlag", "eta.lag"), .tjEv(.r5(.fix)), fd = TRUE)
  })

  test_that("an eta whose derivatives are all zero at the current parameters is seen", {
    .p <- c(.tjP, th = 0)
    .p[c("eta.F", "eta.lag")] <- 0
    .f <- paste0(.tjOne, "\nf(cent) <- exp(tF + th * eta.F)")
    .l <- paste0(.tjOne, "\nalag(cent) <- 0.5 + th * eta.lag")
    .cs <- c(.t0, "tF", "th", .E)
    .bol <- .tjEv(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent"))
    .ss <- .tjEv(et(amt = 100, cmt = "cent", ii = 12, ss = 1))
    .tjExpect("f()", .f, .E, .cs, .bol, p = .p, fd = TRUE)
    # d2 alag / dth deta is 1 while both first derivatives are 0
    .csL <- c(.t0, "th", "eta.cl", "eta.lag")
    # (against differences: the forward second-order sensitivities to alag() are 0 there)
    .r <- .tjBoth(.l, c("eta.cl", "eta.lag"), .csL, .bol, p = .p, fd = TRUE, fwd2 = FALSE)
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
    .inf <- .tjEv(et(amt = 100, cmt = "cent", rate = 40) |> et(amt = 60, time = 5, cmt = "cent", rate = 35))
    .tjExpect("alag() of an infusion", .l, c("eta.cl", "eta.lag"), .csL, .inf, p = .p, fd = TRUE)
    # a steady state too
    for (.th in c(0, 0.3)) {
      .p["th"] <- .th
      .r <- .tjBoth(.f, .E, .cs, .ss, p = .p, fd = TRUE, fwd2 = FALSE)
      expect_equal(as.integer(.r$ok), 1L)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-6)
    }
    .tjExpect(
      "steady state, no eta in f()",
      paste0(.tjOne, "\nf(cent) <- exp(tF)"),
      "eta.cl",
      c(.t0, "tF", "eta.cl"),
      .ss
    )
  })

  test_that("a lagged infusion that switches on a compartment with inflow is declined, a bolus is not", {
    .ev <- function(rate) {
      et(amt = 100, cmt = "depot") |>
        et(amt = 0, time = 0.5, cmt = "-cent", evid = 2) |>
        et(amt = 60, time = 3, cmt = "cent", rate = rate) |>
        .tjEv()
    }
    .b <- paste0(.tjOral, .tjL)
    .cs <- c("tka", .t0, "tlag", "eta.lag")
    .tjDeclined(.b, "eta.lag", .cs, .ev(20), why = "with inflow")
    .r <- .tjBoth(.b, "eta.lag", .cs, .ev(0))
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$ref), 1e-8)
  })

  test_that("ties: stops, doses and resets at one time and at the first and last observation", {
    .p <- .tjP
    .p[c("tF", "eta.F")] <- 0 # (an infusion of 100 at rate 25 stops at 4)
    .t <- c(0.5, 1.2, 4)
    .s <- et(amt = 100, cmt = "cent", rate = 25)
    .x <- list(
      stop = .s,
      `two stops` = et(.s, amt = 60, time = 2, cmt = "cent", rate = 30),
      `stop and replace` = et(.s, amt = 30, time = 4, cmt = "cent", evid = 5),
      `stop and bolus` = et(.s, amt = 30, time = 4, cmt = "cent"),
      `stop and reset` = et(.s, time = 4, evid = 3),
      `stop and start` = et(.s, amt = 50, time = 4, cmt = "cent", rate = 25),
      `cancelled stop` = et(.s, time = 2, evid = 3) |> et(amt = 10, time = 2.5, cmt = "cent"),
      `bolus at the last observation` = et(amt = 100, cmt = "cent") |> et(amt = 40, time = 4, cmt = "cent")
    )
    .f <- paste0(.tjOne, .tjF)
    .cs <- c(.t0, "tF", .E)
    for (.n in names(.x)) {
      .tjExpect(.n, .f, .E, .cs, et(.x[[.n]], .t), tobs = .t, p = .p)
    }
    .tjExpect("stop between observations' records", .f, .E, .cs, et(.s, c(0, .t, 6)), tobs = c(0, .t, 6), p = .p)
    .tjExpect(
      "two starts and a bolus at one time",
      .m,
      .EL,
      .FL,
      .tjEv(
        et(amt = 100, cmt = "cent", rate = 40) |>
          et(amt = 50, time = 0, cmt = "cent", dur = 3) |>
          et(amt = 20, time = 0, cmt = "cent")
      )
    )
    .tjExpect(
      "start and multiply at one time",
      .m,
      .EL,
      .FL,
      .tjEv(
        et(amt = 60, cmt = "cent") |>
          et(amt = 100, time = 5, cmt = "cent", rate = 40) |>
          et(amt = 0.5, time = 5, cmt = "cent", evid = 6)
      )
    )
  })
})
