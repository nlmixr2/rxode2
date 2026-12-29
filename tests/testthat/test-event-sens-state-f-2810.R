rxTest({
  # The event sensitivities of a dose whose f() reads a state, against central
  # differences of the order below (rxode2#2810)
  .p <- c(tka = log(0.8), b = 0.1)
  .obs <- c(2.5, 4, 6, 9, 12, 24)
  .nm <- function(...) {
    .a <- c(...)
    if (length(.a) == 1L) {
      return(.a)
    }
    paste0("rx__sens_", .a[1], "_BY_", paste(.a[-1], collapse = "_BY_"), "__")
  }
  # central is not empty at the first depot dose, nor depot at the second
  .ev <- function(...) {
    et(time = 0, amt = 20, cmt = "central") |>
      et(time = 1, amt = 100, cmt = "depot") |>
      et(time = 3, cmt = "depot", ...) |>
      et(.obs)
  }
  # max difference of the event sensitivities of order `ord` from central
  # differences, relative to the column's size
  .err <- function(ev, ord, p = .p, rhs = "", extra = "", ctl = list(), ...) {
    .m <- rxode2(
      paste0(
        "ka <- exp(tka)\n",
        "f(depot) <- 1 + b*(central + depot)/100\n",
        extra,
        "d/dt(depot) <- -ka * depot",
        rhs,
        "\nd/dt(central) <- ka * depot - central / 10\n"
      ),
      calcSens = names(p),
      calcSens2 = if (ord > 1) names(p),
      ...
    )
    .sv <- function(pp) {
      .tol <- list(atol = 1e-12, rtol = 1e-12, atolSens = 1e-12, rtolSens = 1e-12)
      .s <- as.data.frame(do.call(rxSolve, c(list(.m, pp, ev), .tol, ctl)))
      .s[.s$time %in% .obs, ]
    }
    .s <- .sv(p)
    h <- 3e-5
    .low <- if (ord > 1) as.list(names(p)) else list(character(0))
    .one <- function(st, w, q, u, l) {
      .fd <- (u[[.nm(st, w)]] - l[[.nm(st, w)]]) / (2 * h)
      max(abs(.s[[.nm(st, w, q)]] - .fd)) / max(1, abs(.fd))
    }
    .ret <- 0
    for (q in names(p)) {
      .u <- .sv(p + h * (names(p) == q))
      .l <- .sv(p - h * (names(p) == q))
      for (st in c("depot", "central")) {
        for (w in .low) {
          .ret <- max(.ret, .one(st, w, q, .u, .l))
        }
      }
    }
    .ret
  }

  test_that("second order of a bolus whose f() reads a state", {
    .e <- .ev(amt = 50)
    expect_lt(.err(.e, 1), 1e-6)
    expect_lt(.err(.e, 2), 1e-6)
    # a nonlinear right-hand side and a matrix-exponential model
    expect_lt(.err(.e, 2, rhs = "*(1 + 0.3*sin(t))*depot/(5 + depot)"), 1e-6)
    expect_lt(.err(.e, 2, indLin = TRUE), 1e-6)
  })

  test_that("second order of a replace and a multiply whose f() reads a state", {
    expect_lt(.err(.ev(amt = 50, evid = 5), 2), 1e-6)
    expect_lt(.err(.ev(amt = 2, evid = 6), 2), 1e-6)
  })

  .pl <- c(.p, tl = log(0.5))
  .lag <- "alag(depot) <- exp(tl)\n"

  test_that("a lag moves a bolus whose f() reads a state", {
    .e <- .ev(amt = 50)
    expect_lt(.err(.e, 1, .pl, extra = .lag), 1e-6)
    expect_lt(.err(.e, 2, .pl, extra = .lag), 1e-6)
    expect_lt(.err(.e, 2, .pl, extra = .lag, rhs = "*(1 + 0.3*sin(t))*depot/(5 + depot)"), 1e-6)
    expect_lt(.err(.e, 2, .pl, extra = .lag, indLin = TRUE), 1e-6)
    # a pushed dose
    .e <- et(time = 0, amt = 20, cmt = "central") |> et(1) |> et(.obs)
    .push <- "if (time == 1) {\nevid_(1, 1, 100, 1, 0, 0, 0, 0)\n}\n"
    expect_lt(.err(.e, 2, .pl, extra = paste0(.lag, .push)), 1e-6)
  })

  test_that("a lag moves a replace and a multiply whose f() reads a state", {
    for (.e in list(.ev(amt = 50, evid = 5), .ev(amt = 2, evid = 6))) {
      expect_lt(.err(.e, 1, .pl, extra = .lag), 1e-6)
      expect_lt(.err(.e, 2, .pl, extra = .lag), 1e-6)
    }
  })

  test_that("a lag that moves a bolus only at second order", {
    # d(alag)/d(tl) is 0 at tl = log(0.5), its second derivative is not
    .lag2 <- "alag(depot) <- 0.5 + (tl + 0.6931471805599453)^2\n"
    expect_lt(.err(.ev(amt = 50), 2, .pl, extra = .lag2), 1e-6)
  })

  test_that("a fixed-duration infusion whose f() reads a state", {
    # the two infusions overlap
    .e <- et(time = 0, amt = 20, cmt = "central") |>
      et(time = 1, amt = 100, dur = 3, cmt = "depot") |>
      et(time = 3, amt = 50, dur = 3, cmt = "depot") |>
      et(.obs)
    expect_lt(.err(.e, 1), 1e-6)
    expect_lt(.err(.e, 2), 1e-6)
    expect_lt(.err(.e, 1, .pl, extra = .lag), 1e-6)
    expect_lt(.err(.e, 2, .pl, extra = .lag), 1e-6)
    expect_lt(.err(.e, 2, .pl, extra = .lag, rhs = "*(1 + 0.3*sin(t))*depot/(5 + depot)"), 1e-6)
    expect_lt(.err(.e, 2, .pl, extra = .lag, indLin = TRUE), 1e-6)
  })

  test_that("a pushed fixed-duration infusion whose f() reads a state", {
    .e <- et(time = 0, amt = 20, cmt = "central") |> et(1) |> et(.obs)
    .push <- "if (time == 1) {\ninfuseDur(100, 3, 1, 0, 0, 0)\n}\n"
    expect_lt(.err(.e, 2, .pl, extra = paste0(.lag, .push)), 1e-6)
  })

  test_that("an infusion with its rate in the data whose f() reads a state (rxode2#2890)", {
    # the two infusions overlap
    .e <- et(time = 0, amt = 20, cmt = "central") |>
      et(time = 1, amt = 100, rate = 100 / 3, cmt = "depot") |>
      et(time = 3, amt = 50, rate = 50 / 3, cmt = "depot") |>
      et(.obs)
    expect_lt(.err(.e, 1), 1e-6)
    expect_lt(.err(.e, 2), 1e-6)
    expect_lt(.err(.e, 1, .pl, extra = .lag), 1e-6)
    expect_lt(.err(.e, 2, .pl, extra = .lag), 1e-6)
    expect_lt(.err(.e, 2, .pl, extra = .lag, rhs = "*(1 + 0.3*sin(t))*depot/(5 + depot)"), 1e-6)
    expect_lt(.err(.e, 2, .pl, extra = .lag, indLin = TRUE), 1e-6)
    # a pushed infusion
    .e <- et(time = 0, amt = 20, cmt = "central") |> et(1) |> et(.obs)
    .push <- "if (time == 1) {\ninfuse(100, 40, 1, 0, 0, 0)\n}\n"
    expect_lt(.err(.e, 2, .pl, extra = paste0(.lag, .push)), 1e-6)
  })

  test_that("addl and doseAtRecord infusions and boluses whose f() reads a state", {
    .b <- et(time = 0, amt = 20, cmt = "central")
    .dur <- et(.b, time = 1, amt = 100, dur = 3, cmt = "depot", addl = 2, ii = 2) |> et(.obs)
    .rate <- et(.b, time = 1, amt = 100, rate = 40, cmt = "depot", addl = 2, ii = 2) |> et(.obs)
    .bol <- et(.b, time = 1, amt = 100, cmt = "depot", addl = 2, ii = 2) |> et(.obs)
    for (.e in list(.dur, .rate, .bol)) {
      expect_lt(.err(.e, 2, .pl, extra = .lag), 1e-6)
      expect_lt(.err(.e, 2, .pl, extra = .lag, ctl = list(doseAtRecord = TRUE)), 1e-6)
    }
  })

  test_that("a dose into a compartment that is off", {
    .e <- et(.ev(amt = 50), time = 0.5, cmt = "-depot", evid = 2)
    expect_lt(.err(.e, 2, .pl, extra = .lag), 1e-6)
  })

  test_that("a steady-state fixed duration leaves no first-order sensitivity forcing", {
    # the pushed stop removes the forcing the start added
    .m <- rxode2(
      "f(depot) <- 1 + b*(central + depot)/100
       alag(depot) <- tl
       d/dt(depot) <- -0.8*depot
       d/dt(central) <- 0.8*depot - central/10",
      calcSens = c("b", "tl")
    )
    .e <- et(amt = 100, dur = 3, ii = 12, ss = 1, cmt = "depot") |> et(c(2, 240))
    # no lag, a lag within ii, one the infusion runs over ii with, and ii
    for (.tl in c(0, 1, 10, 12)) {
      .s <- rxSolve(.m, c(b = 0.1, tl = .tl), .e, atol = 1e-12, rtol = 1e-12)
      expect_gt(max(abs(.s$rx__sens_depot_BY_tl__)), 0.1)
      expect_lt(abs(.s$rx__sens_depot_BY_tl__[2]), 1e-8)
      expect_lt(abs(.s$rx__sens_depot_BY_b__[2]), 1e-8)
    }
  })

  test_that("third order of a dose whose f() reads a state", {
    # directions of distinct parameters
    .txt <- "f(depot) <- 1 + b*(central + depot)/100\nalag(depot) <- exp(tl)
      d/dt(depot) <- -exp(tka)*depot\nd/dt(central) <- exp(tka)*depot - central/10"
    .m <- rxode2(.txt, calcSens = names(.pl), calcSens2 = names(.pl), calcSens3 = names(.pl))
    .dur <- et(time = 0, amt = 20, cmt = "central") |>
      et(time = 1, amt = 100, dur = 3, cmt = "depot") |>
      et(time = 3, amt = 50, dur = 3, cmt = "depot") |>
      et(.obs)
    .rate <- et(time = 0, amt = 20, cmt = "central") |>
      et(time = 1, amt = 100, rate = 40, cmt = "depot") |>
      et(time = 3, amt = 50, rate = 20, cmt = "depot") |>
      et(.obs)
    h <- 3e-5
    for (.e in list(.ev(amt = 50), .ev(amt = 50, evid = 5), .ev(amt = 2, evid = 6), .dur, .rate)) {
      .sv <- function(pp) {
        .s <- as.data.frame(rxSolve(.m, pp, .e, atol = 1e-12, rtol = 1e-12, atolSens = 1e-12, rtolSens = 1e-12))
        .s[.s$time %in% .obs, ]
      }
      .n2 <- .nm("depot", "tka", "b")
      .fd <- (.sv(.pl + c(0, 0, h))[[.n2]] - .sv(.pl - c(0, 0, h))[[.n2]]) / (2 * h)
      .a <- .sv(.pl)[[.nm("depot", "tka", "b", "tl")]]
      expect_lt(max(abs(.a - .fd)) / max(1, abs(.fd)), 1e-6)
    }
  })
})
