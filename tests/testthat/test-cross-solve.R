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

  test_that("chained crossings are located in time order within an interval", {
    m <- rxode2({
      d/dt(x) <- 1
      a <- crossValue(x - 1, 1)
      b <- crossTime(x - 2 - a, 1)
      c <- crossTime(x - 3, 1)
      d <- crossTime(x - c - 1, 1)
      e <- crossTime(log(x) - log(2), 1)
    })
    .s <- rxSolve(m, et(c(0, 5)), atol = 1e-10, rtol = 1e-10)
    expect_equal(c(.s$b[2], .s$c[2], .s$d[2], .s$e[2]), c(2, 3, 4, 2), tolerance = 1e-6)
  })

  test_that("a crossing that moves another one across 0 crosses it at once", {
    m <- rxode2({
      d/dt(x) <- 1
      a <- crossTime(x - 1, 1)
      g <- -1
      if (!is.na(a)) g <- 1
      b <- crossTime(g, 1)
    })
    .s <- rxSolve(m, et(c(0, 5)))
    expect_equal(.s$b[2], 1, tolerance = 1e-6)
  })

  test_that("a crossing at a dose starts a chained one", {
    m <- rxode2({
      d/dt(center) <- -cl / v * center
      cp <- center / v
      a <- crossTime(cp - 5, 1)
      b <- crossTime(t - a - 1, 1)
    })
    .e <- et(amt = 10) |> et(time = 4, amt = 100) |> et(c(1, 8))
    .s <- rxSolve(m, c(cl = 1, v = 10), .e)
    expect_equal(.s$b[.s$time == 8], 5, tolerance = 1e-6)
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

  test_that("crossings between two records are found for every solver family", {
    m <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
      tUp <- crossTime(cp - 2, 1)
      tDown <- crossTime(cp - 2, -1)
    })
    .cp <- function(t) 100 / 10 / 0.9 * (exp(-0.1 * t) - exp(-t))
    .up <- uniroot(function(t) .cp(t) - 2, c(0, 2), tol = 1e-12)$root
    .down <- uniroot(function(t) .cp(t) - 2, c(5, 40), tol = 1e-12)$root
    # only a dose at 0 and an observation at 48: cp rises through 2 and falls
    # back between them
    for (.m in c("liblsoda", "lsoda", "dop853", "rk4", "ros4", "cvode")) {
      .s <- rxSolve(m, c(ka = 1, cl = 1, v = 10), et(amt = 100) |> et(48), method = .m, atol = 1e-10, rtol = 1e-10)
      expect_equal(.s$tUp, .up, tolerance = 1e-6, info = .m)
      expect_equal(.s$tDown, .down, tolerance = 1e-6, info = .m)
    }
  })

  test_that("a crossing seen inside an interval counts when g is missing at its end", {
    # g is NaN from x < 0.5 on (t > log(4)); it crosses at log(8/3)
    m <- rxode2("d/dt(x) = -x; x(0) = 2; tc = crossTime(sqrt(x - 0.5) - 0.5, -1)")
    .s <- suppressWarnings(rxSolve(m, et(c(0, 3)), atol = 1e-10, rtol = 1e-10))
    expect_equal(.s$tc[2], log(8 / 3), tolerance = 1e-6)
  })
})
