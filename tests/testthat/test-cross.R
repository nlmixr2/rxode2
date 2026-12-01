rxTest({
  # one-compartment IV bolus: cp = dose/v * exp(-k t) falls through cThr at
  # log(dose / (v * cThr)) / k
  .bolus <- function() {
    ini({
      cl <- 1
      v <- 10
      cThr <- 2
    })
    model({
      d/dt(center) <- -cl / v * center
      cp <- center / v
      tc <- crossTime(cp - cThr, direction = "down")
      rv <- crossValue(cp - cThr, direction = "down")
    })
  }
  .tcBolus <- function(dose = 100, cl = 1, v = 10, cThr = 2) log(dose / (v * cThr)) / (cl / v)

  test_that("crossTime() matches the closed-form crossing for every solver family", {
    .e <- et(amt = 100) |> et(c(1, 5, 10, 20, 30))
    for (.m in c("liblsoda", "lsoda", "dop853", "rk4", "ck54", "ros4", "lsode", "cvode")) {
      .s <- as.data.frame(rxSolve(.bolus(), .e, method = .m, atol = 1e-10, rtol = 1e-10))
      .after <- .s$time >= .tcBolus()
      expect_equal(.s$tc[.after], rep(.tcBolus(), sum(.after)), tolerance = 1e-6, info = .m)
      expect_true(all(is.na(.s$tc[!.after])), info = .m)
      expect_equal(.s$rv[.after], rep(0, sum(.after)), info = .m)
      expect_equal(.s$rv[!.after], .s$cp[!.after] - 2, info = .m)
    }
  })

  test_that("the mini-language direction codes and the default direction", {
    .m <- rxode2({
      d/dt(center) <- -cl / v * center
      cp <- center / v
      tDown <- crossTime(cp - 2, -1)
      tUp <- crossTime(cp - 2, 1)
      tAny <- crossTime(cp - 2)
    })
    expect_equal(rxModelVars(.m)$flags[["nCross"]], 3L)
    .s <- as.data.frame(rxSolve(.m, c(cl = 1, v = 10), et(amt = 100) |> et(c(1, 30))))
    expect_equal(.s$tDown[2], .tcBolus(), tolerance = 1e-5)
    # the dose at time 0 moves cp from 0 to 10: a rising crossing there
    expect_equal(.s$tUp, c(0, 0))
    expect_equal(.s$tAny, c(0, 0))
  })

  test_that("a subject that never crosses gives NA and the distance to the threshold", {
    .e <- et(amt = 100) |> et(c(1, 5, 10))
    .s <- as.data.frame(rxSolve(.bolus(), .e))
    expect_true(all(is.na(.s$tc)))
    expect_equal(.s$rv, .s$cp - 2)
  })

  test_that("a rising crossing during an infusion and per-subject parameters", {
    f <- function() {
      ini({
        cl <- 1
        v <- 10
      })
      model({
        d/dt(center) <- -cl / v * center
        cp <- center / v
        tc <- crossTime(cp - 5, direction = "up")
      })
    }
    # cp = r / cl * (1 - exp(-k t)) reaches 5 at -log(1 - 5 cl / r) / k
    .p <- data.frame(id = 1:4, cl = c(1, 1.2, 0.8, 1.5), v = c(10, 12, 8, 9))
    .e <- et(amt = 1000, rate = 10, cmt = "center") |> et(c(0, 50, 100)) |> et(id = 1:4)
    .s <- as.data.frame(rxSolve(f(), .p, .e, cores = 2, atol = 1e-10, rtol = 1e-10))
    .ref <- with(.p, -log(1 - 5 * cl / 10) / (cl / v))
    .last <- .s[.s$time == 100, ]
    expect_equal(.last$tc, .ref, tolerance = 1e-6)
  })

  test_that("a dose that moves the expression across crosses at the dose time", {
    f <- function() {
      ini({
        cl <- 1
        v <- 10
      })
      model({
        d/dt(center) <- -cl / v * center
        cp <- center / v
        tc <- crossTime(cp - 5, direction = "up")
      })
    }
    .e <- et(amt = 10) |> et(time = 4, amt = 100) |> et(c(1, 8))
    .s <- as.data.frame(rxSolve(f(), .e))
    expect_equal(.s$tc[.s$time == 8], 4)
  })

  test_that("being on the crossed side at the first record is not a crossing", {
    f <- function() {
      ini({
        cl <- 1
        v <- 10
      })
      model({
        d/dt(center) <- -cl / v * center
        cp <- center / v
        tc <- crossTime(cp - 1, direction = "down")
      })
    }
    # cp = 0 <= 1 before the dose at time 2; it falls through 1 at
    # 2 + log(10) / 0.1
    .s <- as.data.frame(rxSolve(f(), et(amt = 100, time = 2) |> et(c(1, 5, 40)), atol = 1e-10, rtol = 1e-10))
    expect_true(all(is.na(.s$tc[.s$time < 30])))
    expect_equal(.s$tc[.s$time == 40], 2 + log(10) / 0.1, tolerance = 1e-6)
  })

  test_that("the up/down filter skips a crossing in the other direction", {
    f <- function() {
      ini({
        ka <- 1
        cl <- 1
        v <- 10
      })
      model({
        d/dt(depot) <- -ka * depot
        d/dt(center) <- ka * depot - cl / v * center
        cp <- center / v
        tUp <- crossTime(cp - 2, direction = "up")
        tDown <- crossTime(cp - 2, direction = "down")
      })
    }
    .s <- as.data.frame(rxSolve(f(), et(amt = 100) |> et(seq(0.25, 48, by = 0.25)), atol = 1e-10, rtol = 1e-10))
    .cp <- function(t) 100 / 10 * 1 / (1 - 0.1) * (exp(-0.1 * t) - exp(-t))
    .up <- uniroot(function(t) .cp(t) - 2, c(0, 2), tol = 1e-12)$root
    .down <- uniroot(function(t) .cp(t) - 2, c(5, 40), tol = 1e-12)$root
    .last <- .s[nrow(.s), ]
    expect_equal(.last$tUp, .up, tolerance = 1e-6)
    expect_equal(.last$tDown, .down, tolerance = 1e-6)
  })

  test_that("a crossing may depend on an earlier one", {
    m <- rxode2({
      d/dt(x) <- 1
      a <- crossTime(x - 1, 1)
      b <- crossTime(x - a - 1, 1)
    })
    .s <- rxSolve(m, et(c(0, 1.5, 3)))
    expect_equal(.s$a[3], 1, tolerance = 1e-6)
    expect_equal(.s$b[3], 2, tolerance = 1e-6)
  })

  test_that("locating a crossing leaves a delay() solution unchanged", {
    .m <- function(cross) {
      rxode2(paste0(
        "d/dt(x) = 1 - 0.5 * delay(x, 1); x(0) = 0;",
        if (cross) " tc = crossTime(x - 0.8, 1);" else ""
      ))
    }
    .e <- et(seq(0, 10, by = 2))
    .a <- rxSolve(.m(FALSE), .e, atol = 1e-10, rtol = 1e-10)
    .b <- rxSolve(.m(TRUE), .e, atol = 1e-10, rtol = 1e-10)
    expect_equal(.b$x, .a$x, tolerance = 1e-7)
    expect_equal(.b$tc[6], 0.8, tolerance = 1e-6)
  })

  test_that("crossTime() is an ordinary prediction of a ui endpoint", {
    f <- function() {
      ini({
        cl <- 1
        v <- 10
        tc.sd <- 0.1
      })
      model({
        d/dt(center) <- -cl / v * center
        cp <- center / v
        tc <- crossTime(cp - 2, direction = "down")
        tc ~ add(tc.sd)
      })
    }
    .s <- as.data.frame(rxSolve(f(), et(amt = 100) |> et(30)))
    expect_equal(.s$tc, .tcBolus(), tolerance = 1e-5)
    expect_true(is.finite(.s$sim))
  })

  test_that("crossTime()/crossValue() argument errors", {
    expect_error(crossTime(1), "inside an rxode2 model")
    expect_error(crossValue(1), "inside an rxode2 model")
    f <- function() {
      model({
        d/dt(x) <- -x
        tc <- crossTime(x - 1, direction = "sideways")
      })
    }
    expect_error(f(), "direction")
    expect_error(suppressMessages(rxode2("d/dt(x) = -x; tc = crossTime(x, 1, 2)")), "syntax")
    expect_error(
      rxSolve(.bolus(), et(amt = 100) |> et(c(1, 30)), method = "rk4s"),
      "adjoint"
    )
    expect_error(
      rxSolve(rxode2("cp = 10 * exp(-0.1 * t); tc = crossTime(cp - 2)"), et(c(1, 30))),
      "ODE"
    )
  })
})
