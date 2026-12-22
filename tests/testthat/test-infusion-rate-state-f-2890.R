rxTest({
  # f() of an infusion with its rate in the data scales the duration; when it
  # reads a state, it is read at the infusion's start, as for a modeled rate()
  # (rxode2#2890).
  .f <- function(t) 1 / (1 + t / 5)
  .m <- rxode2(
    "d/dt(depot) <- 0\nd/dt(center) <- 1\nf(depot) <- 1/(1 + center/5)\n"
  )

  .pk <- "
    ka <- 0.8
    f(depot) <- 1/(1 + 0.01*central)
    LAG
    d/dt(depot) <- -ka*depot
    d/dt(central) <- ka*depot - central/10
  "
  .models <- function(lag = "") {
    .mod <- sub("LAG", lag, .pk)
    list(
      data = rxode2(.mod),
      modeled = rxode2(paste0(.mod, "\nrate(depot) <- infRate\n"))
    )
  }

  test_that("the infusion stops F*duration after its start", {
    .ev <- et(time = 3, amt = 100, rate = 40, cmt = "depot") |>
      et(c(3.5, 4, 4.5, 5, 6, 10))
    .dur <- 2.5 * .f(3)
    .s <- rxSolve(.m, .ev)
    expect_equal(
      .s$depot,
      40 * pmin(c(0.5, 1, 1.5, 2, 3, 7), .dur),
      tolerance = 1e-6
    )
  })

  test_that("overlapping and repeated infusions each read f() at their own start", {
    .ev <- et(time = 1, amt = 100, rate = 40, cmt = "depot") |>
      et(time = 2, amt = 100, rate = 40, cmt = "depot") |>
      et(time = 6, amt = 60, rate = 10, ii = 8, addl = 2, cmt = "depot") |>
      et(c(5, 13, 40))
    .s <- rxSolve(.m, .ev)
    .cum <- cumsum(c(100, 100, 60, 60, 60) * .f(c(1, 2, 6, 14, 22)))
    expect_equal(.s$depot, .cum[c(2, 3, 5)], tolerance = 1e-6)
  })

  test_that("repeated doses match a modeled rate() in every method", {
    .mods <- .models()
    .t <- 721 + c(0, 5, 12, 23, 240)
    for (.rate in c(10, 3)) {
      .ev <- function(rate) {
        et(time = 1, amt = 100, rate = rate, cmt = "depot", addl = 30, ii = 24) |>
          et(.t)
      }
      for (.meth in c("liblsoda", "lsoda", "dop853", "ros4", "rk4s", "cvode")) {
        .s <- rxSolve(.mods$data, .ev(.rate), method = .meth)
        .r <- rxSolve(
          .mods$modeled,
          .ev(-1),
          params = c(infRate = .rate),
          method = .meth
        )
        .info <- paste(.meth, .rate)
        expect_equal(.s$depot, .r$depot, tolerance = 1e-4, info = .info)
        expect_equal(.s$central, .r$central, tolerance = 1e-4, info = .info)
      }
    }
  })

  test_that("a lagged infusion reads f() when it arrives", {
    .mods <- .models("alag(depot) <- 2")
    .ev <- function(rate) {
      et(time = 1, amt = 100, rate = rate, cmt = "depot", addl = 10, ii = 24) |>
        et(seq(0, 300, by = 7))
    }
    .s <- rxSolve(.mods$data, .ev(10))
    .r <- rxSolve(.mods$modeled, .ev(-1), params = c(infRate = 10))
    expect_equal(.s$depot, .r$depot, tolerance = 1e-5)
    expect_equal(.s$central, .r$central, tolerance = 1e-5)
  })

  test_that("an f() without a value before the first dose is read at the start", {
    # Inf, NaN and negative at the initial state
    for (.fun in c("1/center", "center/center", "center - 2")) {
      .mod <- rxode2(paste0(
        "d/dt(depot) <- 0\nd/dt(center) <- 1\nf(depot) <- ",
        .fun
      ))
      .s <- rxSolve(
        .mod,
        et(time = 4, amt = 10, rate = 10, cmt = "depot") |> et(c(0, 4, 20))
      )
      .want <- 10 * switch(.fun, "1/center" = 0.25, "center - 2" = 2, 1)
      expect_equal(.s$depot, c(0, 0, .want), tolerance = 1e-6, info = .fun)
    }
  })

  test_that("the dose records give the time the infusion stopped", {
    .ev <- et(time = 3, amt = 100, rate = 40, cmt = "depot") |>
      et(c(3.5, 5, 10))
    .s <- as.data.frame(rxSolve(.m, .ev, addDosing = TRUE, subsetNonmem = FALSE))
    expect_equal(.s$time[.s$evid == -10], 3 + 2.5 * .f(3), tolerance = 1e-6)
    expect_equal(.s$amt[.s$evid == 1], 100 * .f(3), tolerance = 1e-6)
    expect_false(is.unsorted(.s$time))
  })

  test_that("a stop whose record has a shorter lag is not placed before its start", {
    .mod <- rxode2(
      "d/dt(depot) <- 0\nd/dt(center) <- 0\nalag(depot) <- LAGCOV\nf(depot) <- center/(5 + center)"
    )
    .ev <- data.frame(
      time = c(0, 10, 14, 20, 40),
      evid = c(1, 1, 0, 0, 0),
      amt = c(5, 50, 0, 0, 0),
      rate = c(0, 10, 0, 0, 0),
      cmt = c("center", "depot", "depot", "depot", "depot"),
      LAGCOV = c(3, 3, 1, 1, 1)
    )
    expect_equal(rxSolve(.mod, .ev)$depot, c(10, 25, 25), tolerance = 1e-6)
  })

  test_that("rxModelVars() marks an f() that reads a state", {
    .bit <- function(f) {
      bitwAnd(rxModelVars(paste0("d/dt(depot) <- -depot\nd/dt(center) <- depot\n", f))$needSort, 64L)
    }
    expect_identical(.bit("f(depot) <- 1/(1 + center)"), 64L)
    expect_identical(.bit("x <- center\nf(depot) <- ifelse(x > 1, 1, 0.5)"), 64L)
    expect_identical(.bit("f(depot) <- 0.8*WT"), 0L)
    expect_identical(.bit("cp <- center\nf(depot) <- dosenum()"), 0L)
    expect_identical(.bit("alag(depot) <- center"), 0L)
    # the compartments of linCmt() are states too
    .lin <- function(f) {
      bitwAnd(rxModelVars(paste0("ka <- 0.8\ncl <- 1\nv <- 10\n", f, "\ncc <- linCmt(ka, cl, v)\n"))$needSort, 64L)
    }
    expect_identical(.lin("f(depot) <- 1/(1 + 0.01*central)"), 64L)
    expect_identical(.lin("x <- central\nf(depot) <- exp(-x)"), 64L)
    expect_identical(.lin("f(depot) <- 0.8*WT"), 0L)
  })

  test_that("an f() that reads a linCmt() compartment agrees with the ODE model", {
    .par <- "ka <- 0.8\ncl <- 1\nv <- 10\nf(depot) <- 1/(1 + 0.01*central)\n"
    .lin <- rxode2(paste0(.par, "cc <- linCmt(ka, cl, v)\n"))
    .ode <- rxode2(paste0(
      .par,
      "d/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - cl/v*central\ncc <- central/v\n"
    ))
    .ev <- et(amt = 100, rate = 20, cmt = "depot", ii = 12, addl = 3) |> et(seq(0, 60, by = 1.5))
    expect_equal(rxSolve(.lin, .ev)$cc, rxSolve(.ode, .ev, atol = 1e-10, rtol = 1e-10)$cc, tolerance = 1e-5)
  })

  test_that("an f() negative only at the initial state does not lose the infusion", {
    .mod <- rxode2("d/dt(depot) <- 0\nd/dt(center) <- 0\nf(depot) <- 3*(center > 1) - 1")
    .ev <- et(time = 1, amt = 4, cmt = "center") |>
      et(time = 24, amt = 100, rate = 10, cmt = "depot") |>
      et(c(20, 34, 60))
    expect_equal(rxSolve(.mod, .ev)$depot, c(0, 100, 200), tolerance = 1e-6)
  })

  test_that("a negative f() that reads no state still takes its amount away", {
    .s <- as.data.frame(rxSolve(
      rxode2("d/dt(depot) <- 0\nf(depot) <- -0.5"),
      et(time = 10, amt = 50, rate = 10, cmt = "depot") |> et(c(5, 8.5, 12)),
      addDosing = NA
    ))
    expect_equal(.s$depot[.s$evid == 0], c(0, -10, -25), tolerance = 1e-6)
    expect_equal(.s$time[.s$evid != 0], c(7.5, 10))
  })

  test_that("a steady-state dose with a data rate and an f() that reads a state fails the solve", {
    # its cycles would keep the duration from before them
    .txt <- "d/dt(central) <- -exp(lk)*central\nf(central) <- exp(lf)/(1 + central/150)"
    .p <- c(lk = -1.4, lf = -0.25)
    .ss <- et(amt = 80, rate = 30, ii = 8, ss = 1, cmt = "central")
    .ss2 <- et(amt = 80, cmt = "central") |> et(amt = 80, rate = 30, ii = 8, ss = 2, time = 1, cmt = "central")
    .push <- paste0(.txt, "\nif (t == 1.5) {\n evid_(2, 1, 80, 1, 30, 8, 0, 1)\n}")
    for (.sens in list(NULL, names(.p))) {
      .mod <- function(t) rxode2(t, calcSens = .sens, eventSens = "jump")
      for (.ev in list(.ss, .ss2)) {
        expect_error(rxSolve(.mod(.txt), .p, et(.ev, c(2.2, 6.7))), "amt\\(central\\)' calculation and maybe")
      }
      # also with a lag, where the pushed dose's cycles kept a wrong duration silently
      for (.lag in c("", "\nalag(central) <- exp(-0.6)")) {
        expect_error(
          rxSolve(.mod(paste0(.push, .lag)), .p, et(amt = 80, cmt = "central") |> et(c(1.5, 2.2, 6.7))),
          "amt\\(central\\)' calculation and maybe"
        )
      }
    }
  })

  test_that("an f() without a value at the start fails the solve", {
    .mod <- rxode2("d/dt(depot) <- 0\nd/dt(center) <- 0\nd/dt(periph) <- 0\nf(depot) <- acos(center + 2)")
    .ev <- et(time = 0, amt = 100, rate = 10, cmt = "depot") |> et(c(5, 20))
    for (.meth in c("liblsoda", "rk4")) {
      expect_error(rxSolve(.mod, .ev, method = .meth), "produce NA", info = .meth)
    }
  })

  test_that("pushed doses do not mix up the stops of data and pushed infusions", {
    for (.fun in c("0.8", "1/(1 + center/5)")) {
      .fv <- if (.fun == "0.8") function(t) rep(0.8, length(t)) else .f
      .mod <- rxode2(paste0(
        "d/dt(depot) <- 0\nd/dt(center) <- 1\nd/dt(other) <- 0\nf(depot) <- ",
        .fun,
        "\nif (t >= 1 && t < 1.1) {\n infuse(20, 10, 1, 0, 0, 0)\n}",
        "\nif (t >= 7 && t < 7.1) {\n infuse(20, 10, 1, 0, 0, 0)\n}"
      ))
      .obs <- c(1, 7, seq(0.25, 19.75, 1), 80)
      for (.data in list(9, c(2, 3), c(5, 8, 9))) {
        .ev <- et(.obs)
        for (.t in .data) {
          .ev <- .ev |> et(amt = 50, rate = 10, time = .t, cmt = "depot") |> et(amt = 1, time = .t + 3.3, cmt = "other")
        }
        .s <- as.data.frame(rxSolve(.mod, .ev))
        .t0 <- c(1, 7, .data)
        .amt <- c(20, 20, rep(50, length(.data)))
        .want <- vapply(.s$time, function(t) sum(pmin(pmax(t - .t0, 0) * 10, .amt * .fv(.t0))), 0)
        expect_equal(.s$depot, .want, tolerance = 1e-5, info = paste(.fun, toString(.data)))
      }
    }
  })

  test_that("an f() without a value at the start fails the solve", {
    .mod <- rxode2("d/dt(depot) <- 0\nd/dt(center) <- 0\nd/dt(periph) <- 0\nf(depot) <- acos(center + 2)")
    .ev <- et(time = 0, amt = 100, rate = 10, cmt = "depot") |> et(c(5, 20))
    for (.meth in c("liblsoda", "rk4")) {
      expect_error(rxSolve(.mod, .ev, method = .meth), "produce NA", info = .meth)
    }
  })

  test_that("a pushed fixed-rate infusion's f() that is NA and reads no state keeps the duration", {
    .mod <- rxode2({
      d/dt(depot) <- 0
      f(depot) <- 1 - 0.1*exp(-tlast(center))
      d/dt(center) <- 0
      if (t >= 3 && t < 3.5) {
        infuse(100, 40, 1, 0, 0, 0)
      }
    })
    expect_equal(rxSolve(.mod, et(c(3, 4, 8)))$depot, c(0, 40, 100), tolerance = 1e-6)
  })

  test_that("a pushed fixed-rate infusion's f() sees its dose in dosenum()", {
    .mod <- rxode2({
      d/dt(depot) <- 0
      f(depot) <- 1 + 0.5*dosenum()
      if (t >= 3 && t < 3.5) {
        infuse(100, 20, 1, 0, 0, 0)
      }
    })
    expect_equal(rxSolve(.mod, et(c(3, 4, 8, 10.5, 12)))$depot, c(0, 20, 100, 150, 150), tolerance = 1e-6)
  })
})
