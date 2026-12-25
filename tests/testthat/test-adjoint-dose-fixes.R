rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # Steady-state doses with a modeled lag (the record's state is the periodic solution BEFORE the lagged dose), ss = 2
  # superposition, and a steady-state infusion with a modeled rate() / dur(): the seeded gradient of liblsodaadj equals
  # fourth-order central differences of the plain model (and rxode2's own forward sensitivities where they are right).
  .base <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl-lv)*central"
  .p0 <- c(lka = log(1.2), lcl = log(3), lv = log(30))
  .mk <- function(extra, cs, p) {
    .txt <- paste0(.base, extra)
    .x <- .rxAdjointExpand(.txt, cs, slots = FALSE)
    .m <- rxode2(.x$text)
    .jm <- .rxAdjointVjpModel(.m, .x$jacComp$text)
    list(
      txt = .txt,
      cs = cs,
      p = p,
      x = .x,
      m = .m,
      plain = rxode2(.txt),
      jl = list(model = .jm, row = .x$jacComp$row, col = .x$jacComp$col, val = .x$jacComp$val)
    )
  }
  .fd <- function(S, ev, cv, obs) {
    .f <- function(p) {
      .s <- as.data.frame(rxSolve(
        S$plain,
        p,
        ev,
        atol = 1e-13,
        rtol = 1e-13,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 100000L
      ))
      .s <- .s[.s$time %in% obs, ]
      sum(cv * as.matrix(.s[, c("depot", "central")]))
    }
    vapply(
      S$cs,
      function(n) {
        .h <- 1e-4 * max(1, abs(S$p[[n]]))
        .d <- function(h) {
          .a <- S$p
          .b <- S$p
          .a[n] <- .a[n] + h
          .b[n] <- .b[n] - h
          (.f(.a) - .f(.b)) / (2 * h)
        }
        (4 * .d(.h / 2) - .d(.h)) / 3
      },
      numeric(1)
    )
  }
  # every parameter column against the central differences, on data that really activates the modifier
  .check <- function(S, ev, tol = 1e-6, active = NULL, method = "liblsodaadj") {
    .ev <- as.data.frame(ev)
    .ev$id <- 1L
    obs <- .ev$time[.ev$evid == 0]
    set.seed(2)
    .cv <- matrix(rnorm(length(obs) * 2), length(obs), 2)
    .r <- suppressWarnings(.rxAdjointSeeded(
      S$m,
      S$p,
      .ev,
      NULL,
      S$x$np,
      method = method,
      atol = 1e-10,
      rtol = 1e-10,
      ssAtol = 1e-10,
      ssRtol = 1e-10,
      maxSS = 100000L,
      passes = list(list(list(.cv))),
      jac = if (identical(method, "liblsodaadj")) S$jl else NULL
    ))
    expect_equal(as.integer(.r$ok), 1L)
    .g <- as.numeric(.r$grad[[1]][[1]])
    .ref <- .fd(S, .ev, .cv, obs)
    if (!is.null(active)) {
      # the modifier's parameter changes the solution: its FD column is not zero
      expect_true(abs(.ref[[active]]) > 1e-3 * max(abs(.ref)))
    }
    expect_equal(.g, unname(.ref), tolerance = tol)
    invisible(.g)
  }
  .obs <- c(0.2, 0.45, 1.1, 2.2, 4.3, 6.7, 8.1, 11.3, 16.4, 23.2)
  .SL <- function(lag) .mk("\nalag(depot) = exp(tlag)", c(names(.p0), "tlag"), c(.p0, tlag = log(lag)))

  test_that("a steady-state bolus into a lagged compartment", {
    for (.lag in c(0.9, 3)) {
      .S <- .SL(.lag)
      .check(.S, et(amt = 320, cmt = "depot", ii = 24, ss = 1) |> et(.obs), active = "tlag")
    }
    .S <- .SL(0.9)
    .check(.S, et(amt = 320, cmt = "depot", ii = 12, ss = 1) |> et(.obs[.obs < 12]), active = "tlag")
    # observations before the lagged dose arrives see only the steady state of the earlier doses
    .check(.S, et(amt = 320, cmt = "depot", ii = 24, ss = 1) |> et(c(0.2, 0.5)), active = "tlag")
    # ADDL, and an ss dose after a plain dose
    .check(.S, et(amt = 320, cmt = "depot", ii = 24, ss = 1, addl = 2) |> et(c(.obs, 30.3, 48.7, 60.1)))
    .check(
      .S,
      et(amt = 100, cmt = "depot") |>
        et(time = 5, amt = 320, cmt = "depot", ii = 24, ss = 1) |>
        et(c(2.2, 6.3, 7.4, 9.2, 12.3, 20.1, 29.4))
    )
  })

  test_that("the one-step methods: a lagged ss bolus at the window start, later, and with a lag over ii", {
    .S <- .SL(0.9)
    .check(.S, et(amt = 320, cmt = "depot", ii = 24, ss = 1) |> et(.obs), active = "tlag", method = "dop853s")
    .check(
      .S,
      et(amt = 100, cmt = "depot") |>
        et(time = 5, amt = 320, cmt = "depot", ii = 24, ss = 1) |>
        et(c(2.2, 6.3, 7.4, 9.2, 12.3, 20.1, 29.4)),
      method = "dop853s"
    )
    .check(.SL(30.5), et(amt = 320, cmt = "depot", ii = 24, ss = 1) |> et(.obs), active = "tlag", method = "dop853s")
  })

  test_that("a lag longer than the dosing interval", {
    .S <- .SL(30.5)
    .check(.S, et(amt = 320, cmt = "depot", ii = 24, ss = 1) |> et(.obs), active = "tlag")
    .check(.S, et(amt = 320, cmt = "depot", ii = 12, ss = 1) |> et(.obs[.obs < 12]), active = "tlag")
  })

  test_that("ss = 2 superposition, with and without a lag", {
    .t <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 29.4)
    .ev <- et(amt = 100, cmt = "depot") |> et(time = 6, amt = 320, cmt = "depot", ii = 24, ss = 2) |> et(.t)
    .check(.mk("", names(.p0), .p0), .ev)
    .check(.SL(0.9), .ev, active = "tlag")
  })

  test_that("a steady-state infusion with a lag", {
    .oD <- c(0.3, 0.9, 1.6, 2.4, 3.7, 5.2, 7.7, 9.3, 14.1, 20.3, 23.4)
    for (.lag in c(0.7, 11, 20)) {
      .S <- .mk("\nalag(central) = exp(tlag)", c(names(.p0), "tlag"), c(.p0, tlag = log(.lag)))
      .check(.S, et(amt = 320, rate = 40, cmt = "central", ii = 24, ss = 1) |> et(.oD), active = "tlag")
    }
  })

  test_that("a steady-state infusion with a modeled rate() or dur()", {
    .o <- c(0.5, 1, 2, 4, 6, 8, 12, 16, 23)
    .SR <- .mk("\nrate(central) = exp(trt)", c(names(.p0), "trt"), c(.p0, trt = log(100)))
    .SD <- .mk("\ndur(central) = exp(tdu)", c(names(.p0), "tdu"), c(.p0, tdu = log(3.2)))
    for (.ii in c(12, 24)) {
      .check(.SR, et(amt = 320, rate = -1, cmt = "central", ii = .ii, ss = 1) |> et(.o[.o < .ii]), active = "trt")
      .check(.SD, et(amt = 320, rate = -2, cmt = "central", ii = .ii, ss = 1) |> et(.o[.o < .ii]), active = "tdu")
    }
  })

  test_that("one and four threads give the same gradient, several subjects (lagged ss bolus, ss = 2, modeled ss infusion)", {
    .multi <- function(S, mk) {
      .ev <- do.call(
        rbind,
        lapply(1:6, function(i) {
          .e <- as.data.frame(mk(i))
          .e$id <- i
          .e
        })
      )
      set.seed(5)
      .cv <- lapply(1:6, function(i) matrix(rnorm(sum(.ev$id == i & .ev$evid == 0) * 2), ncol = 2))
      .f <- function(.c) {
        .rxAdjointSeeded(
          S$m,
          S$p,
          .ev,
          NULL,
          S$x$np,
          method = "liblsodaadj",
          atol = 1e-10,
          rtol = 1e-10,
          ssAtol = 1e-10,
          ssRtol = 1e-10,
          maxSS = 100000L,
          passes = list(list(.cv)),
          jac = S$jl,
          cores = .c
        )
      }
      .a <- .f(1L)
      .b <- .f(4L)
      expect_identical(.a$ok, rep(1L, 6L))
      expect_identical(.a$grad, .b$grad)
    }
    .o <- c(0.45, 1.1, 2.2, 4.3, 6.7, 11.3, 16.4, 23.2)
    .multi(.SL(0.9), function(i) et(amt = 100 + 30 * i, cmt = "depot", ii = 24, ss = 1) |> et(.o))
    .multi(.SL(0.9), function(i) {
      et(amt = 50, cmt = "depot") |>
        et(time = 6, amt = 100 + 30 * i, cmt = "depot", ii = 24, ss = 2) |>
        et(c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1))
    })
    .SD <- .mk("\ndur(central) = exp(tdu)", c(names(.p0), "tdu"), c(.p0, tdu = log(3.2)))
    .multi(.SD, function(i) et(amt = 100 + 30 * i, rate = -2, cmt = "central", ii = 24, ss = 1) |> et(.o))
  })

  # A steady-state record in classic EVID form (ss = 1: 110, ss = 2: 120, an ss infusion: 10210) is not split into an
  # unlagged ss record and its lagged dose: the whole record lands at its lagged time (issue #2220)
  .cl <- function(rows, obs) {
    .d <- rbind(rows, data.frame(time = obs, amt = NA, ii = NA, evid = 0))
    .d[order(.d$time, .d$evid == 0), ]
  }
  .rec <- function(evid, amt, time = 0, ii = 24) data.frame(time = time, amt = amt, ii = ii, evid = evid)

  test_that("a steady-state dose in classic EVID form moves with the lag as a whole (liblsodaadj)", {
    .S <- .SL(0.9)
    .t <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 29.4)
    .check(.S, .cl(.rec(110, 320), .obs), active = "tlag")
    .check(.S, .cl(rbind(.rec(101, 100, ii = 0), .rec(110, 320, time = 5)), .t), active = "tlag")
    .check(.S, .cl(rbind(.rec(101, 100, ii = 0), .rec(120, 320, time = 6)), .t), active = "tlag")
    .check(.SL(30.5), .cl(.rec(110, 320), c(.obs, 31, 40)), active = "tlag")
    .Si <- .mk("\nalag(central) = exp(tlag)", c(names(.p0), "tlag"), c(.p0, tlag = log(0.7)))
    .oD <- c(0.3, 0.9, 1.6, 2.4, 3.7, 5.2, 7.7, 9.3, 14.1, 20.3, 23.4)
    .check(.Si, .cl(rbind(.rec(10210, 40), .rec(10210, -40, time = 8, ii = 0)), .oD), active = "tlag")
    # an ss = 2 infusion: its start and stop move with the lag too
    .i2 <- rbind(
      .rec(10201, 40, ii = 0),
      .rec(10201, -40, time = 2, ii = 0),
      .rec(10220, 40, time = 5),
      .rec(10220, -40, time = 13, ii = 0)
    )
    .check(.Si, .cl(.i2, .oD), active = "tlag")
  })

  test_that("a steady-state dose in classic EVID form moves with the lag as a whole (one-step methods)", {
    .S <- .SL(0.9)
    .t <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 29.4)
    .Si <- .mk("\nalag(central) = exp(tlag)", c(names(.p0), "tlag"), c(.p0, tlag = log(0.7)))
    .oD <- c(0.3, 0.9, 1.6, 2.4, 3.7, 5.2, 7.7, 9.3, 14.1, 20.3, 23.4)
    for (.m in c("dop853s", "rk4s", "radauiia5s")) {
      .check(.S, .cl(.rec(110, 320), .obs), active = "tlag", method = .m)
      .check(.S, .cl(rbind(.rec(101, 100, ii = 0), .rec(110, 320, time = 5)), .t), active = "tlag", method = .m)
      .check(.S, .cl(rbind(.rec(101, 100, ii = 0), .rec(120, 320, time = 6)), .t), active = "tlag", method = .m)
      .check(.SL(30.5), .cl(.rec(110, 320), c(.obs, 31, 40)), active = "tlag", method = .m)
      .check(.Si, .cl(rbind(.rec(10210, 40), .rec(10210, -40, time = 8, ii = 0)), .oD), active = "tlag", method = .m)
      .i2 <- rbind(
        .rec(10201, 40, ii = 0),
        .rec(10201, -40, time = 2, ii = 0),
        .rec(10220, 40, time = 5),
        .rec(10220, -40, time = 13, ii = 0)
      )
      .check(.Si, .cl(.i2, .oD), active = "tlag", method = .m)
    }
    expect_true(.rxAdjointDoseFixes()[["lagSsClassic"]])
  })

  # A steady-state constant infusion (amt = 0, rate = R, ss = 1: the record 10240) replaces the state at its lagged time
  # (issue #2429)
  test_that("a lagged steady-state constant infusion has its lag term", {
    .oD <- c(0.3, 0.9, 1.6, 2.4, 3.7, 5.2, 7.7, 9.3, 14.1, 20.3, 23.4)
    .inf <- et(amt = 0, rate = 40, cmt = "central", ss = 1) |> et(.oD)
    .later <- et(amt = 100, cmt = "depot") |> et(time = 5, amt = 0, rate = 40, cmt = "central", ss = 1) |> et(.oD)
    .classic <- .cl(.rec(10240, 40, ii = 0), .oD)
    for (.m in c("liblsodaadj", "dop853s", "rk4s", "radauiia5s")) {
      for (.lag in c(0.7, 11)) {
        .S <- .mk("\nalag(central) = exp(tlag)", c(names(.p0), "tlag"), c(.p0, tlag = log(.lag)))
        .check(.S, .later, active = "tlag", method = .m)
      }
      .check(.S, .inf, active = "tlag", method = .m)
      .check(.S, .classic, active = "tlag", method = .m)
    }
    expect_true(.rxAdjointDoseFixes()[["lagSsInf"]])
  })
})
