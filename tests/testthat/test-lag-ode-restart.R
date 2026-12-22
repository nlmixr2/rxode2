rxTest({
  # A d/dt() reading lag() of an lhs holds the previous record's value, so it
  # steps at every record: every solver must stop and restart there (#2792)
  .m <- function() {
    rxode2("
      v <- 10
      c0 <- central / v
      d/dt(central) <- -k * central
      d/dt(eff) <- 0.2 * (lag(c0) - eff)
    ")
  }
  .et <- et(amt = 100) |> et(seq(0, 5, by = 1))

  # piecewise-exact eff: on (t_i, t_i + 1) lag(c0) is c0(t_i)
  .exact <- function(k) {
    tt <- 0:5
    c0 <- 10 * exp(-k * tt)
    eff <- numeric(6)
    for (i in 2:6) {
      eff[i] <- c0[i - 1] + (eff[i - 1] - c0[i - 1]) * exp(-0.2)
    }
    eff
  }

  .meths <- c("dop853", "liblsoda", "lsoda", "lsode", "bdf", "rk4s", "cvode")

  test_that("flags['histRec'] is set only when d/dt() reads lag()/diff()/...", {
    .f <- function(x) unname(rxModelVars(x)$flags["histRec"])
    expect_equal(.f(.m()), 1L)
    expect_equal(.f("c0 = central\nx = diff(c0)\nd/dt(central) = -k*central\nd/dt(e) = x - e"), 1L)
    expect_equal(.f("d/dt(central) = -k*central*lag(WT)"), 1L)
    expect_equal(.f("d/dt(central) = -k*central*lag(t)"), 1L)
    expect_equal(.f("c0 = central\nif (t > 2) {x = lag(c0)} else {x = 0}\nd/dt(central) = -k*central\nd/dt(e) = x"), 1L)
    # lag() only in an output: the right-hand side does not step
    expect_equal(.f("c0 = central/10\nd/dt(central) = -k*central\ne2 = lag(c0)"), 0L)
    expect_equal(.f("d/dt(central) = -k*central"), 0L)
  })

  test_that("every solver restarts at each record when d/dt() reads lag() of an lhs", {
    m <- .m()
    ex <- .exact(0.3)
    for (meth in .meths) {
      r <- rxSolve(m, c(k = 0.3), .et, atol = 1e-12, rtol = 1e-12, method = meth)
      expect_equal(r$eff, ex, tolerance = 1e-6, info = meth)
    }
    for (meth in c("dop853", "liblsoda", "cvode")) {
      r <- rxSolve(m, c(k = 0.3), .et, atol = 1e-12, rtol = 1e-12, method = meth, dense = TRUE)
      expect_equal(r$eff, ex, tolerance = 1e-6, info = paste(meth, "dense"))
    }
  })

  test_that("the solve is smooth in the parameters when d/dt() reads lag()", {
    m <- .m()
    h <- 1e-5
    # d eff / dk of the piecewise-exact solution
    fd0 <- (.exact(0.3 + h) - .exact(0.3 - h)) / (2 * h)
    for (meth in c("liblsoda", "lsoda", "cvode")) {
      .f <- function(k) {
        rxSolve(m, c(k = k), .et, atol = 1e-12, rtol = 1e-12, method = meth)$eff
      }
      fd <- (.f(0.3 + h) - .f(0.3 - h)) / (2 * h)
      expect_equal(fd, fd0, tolerance = 1e-3, info = meth)
    }
  })

  test_that("a lagged covariate in d/dt() steps at every record for every solver", {
    m <- rxode2("d/dt(eff) <- 0.2 * (lag(WT) - eff)")
    d <- data.frame(id = 1, time = 0:5, evid = 0, WT = c(1, 3, 3, 3, 3, 3))
    ref <- rxSolve(m, d, atol = 1e-12, rtol = 1e-12, method = "dop853")$eff
    for (meth in .meths[-1]) {
      r <- rxSolve(m, d, atol = 1e-12, rtol = 1e-12, method = meth)
      expect_equal(r$eff, ref, tolerance = 1e-6, info = meth)
    }
    # diff(WT) is 0 on (1, 2) and steps at 2, where WT changes too
    m2 <- rxode2("d/dt(eff) <- 0.2 * (diff(WT) - eff)")
    d2 <- data.frame(id = 1, time = 0:5, evid = 0, WT = c(1, 1, 10, 10, 10, 10))
    ref2 <- rxSolve(m2, d2, atol = 1e-12, rtol = 1e-12, method = "dop853")$eff
    for (meth in c("liblsoda", "cvode")) {
      r <- rxSolve(m2, d2, atol = 1e-12, rtol = 1e-12, method = meth, dense = TRUE)
      expect_equal(r$eff, ref2, tolerance = 1e-6, info = paste(meth, "dense"))
    }
  })
  test_that("a dense solve advances a self-referencing lag() once per record", {
    # s reads its own previous value, so a second calc_lhs() at a record would
    # move it on twice
    m <- rxode2("
      v <- 10
      c0 <- central / v
      s <- lag0(s) + c0
      dd <- diff0(c0)
      d/dt(central) <- -k * central
      d/dt(eff) <- 0.2 * (s - eff)
      d/dt(eff2) <- 0.2 * (lag0(dd) - eff2)
    ")
    ref <- rxSolve(m, c(k = 0.3), .et, atol = 1e-12, rtol = 1e-12, method = "dop853")
    for (meth in c("dop853", "liblsoda", "cvode", "dop5", "bs", "ros4")) {
      r <- suppressWarnings(rxSolve(m, c(k = 0.3), .et, atol = 1e-10, rtol = 1e-10, method = meth, dense = TRUE))
      expect_equal(r$eff, ref$eff, tolerance = 1e-5, info = meth)
      expect_equal(r$eff2, ref$eff2, tolerance = 1e-5, info = meth)
    }
  })

  test_that("a delay() model whose d/dt() reads lag() agrees across dense solvers", {
    # delay() sends every method through the dense driver
    m <- rxode2("
      v <- 10
      c0 <- central / v
      s <- lag0(s) + c0
      d/dt(central) <- -k * delay(central, 0.5)
      d/dt(eff) <- 0.2 * (s - eff)
    ")
    .f <- function(meth) {
      suppressWarnings(rxSolve(m, c(k = 0.3), .et, atol = 1e-10, rtol = 1e-10, method = meth)$eff)
    }
    ref <- .f("dop853")
    for (meth in c("liblsoda", "cvode", "dop5", "bs", "ros4")) {
      expect_equal(.f(meth), ref, tolerance = 1e-4, info = meth)
    }
  })

  test_that("a dense delay() solve records the history up to a reset when d/dt() reads lag()", {
    # central does not depend on eff, so it must match the model without lag()
    .mk <- function(rhs) {
      rxode2(paste0(
        "c0 <- central / 10\n",
        "d/dt(central) <- -k * delay(central, 6)\n",
        "d/dt(eff) <- 0.2 * (", rhs, " - eff)"
      ))
    }
    ev <- et(amt = 100) |>
      et(seq(0, 12, by = 1)) |>
      et(time = 24, evid = 3) |>
      et(amt = 100, time = 24) |>
      et(25:36)
    .f <- function(m, meth) {
      suppressWarnings(rxSolve(m, c(k = 0.1), ev, atol = 1e-10, rtol = 1e-10, method = meth)$central)
    }
    mLag <- .mk("lag0(c0)")
    mNo <- .mk("c0")
    expect_equal(rxModelVars(mLag)$flags[["histRec"]], 1L)
    expect_equal(rxModelVars(mNo)$flags[["histRec"]], 0L)
    for (meth in c("dop853", "ros4")) {
      expect_equal(.f(mLag, meth), .f(mNo, meth), tolerance = 1e-6, info = meth)
    }
  })

  test_that("the history before a reset does not depend on observations before it", {
    # no observation before the reset: the reset's segment learns the delay
    m <- rxode2("
      c0 <- central / 10
      d/dt(central) <- -k * delay(central, 0.5)
      d/dt(eff) <- 0.2 * (lag0(c0) - eff)
    ")
    .ev <- function(obs) {
      et(amt = 100) |>
        et(obs) |>
        et(time = 24, evid = 3) |>
        et(amt = 100, time = 24) |>
        et(seq(24.5, 30, by = 0.5))
    }
    .f <- function(ev) {
      r <- rxSolve(m, c(k = 0.3), ev, atol = 1e-10, rtol = 1e-10, method = "dop853")
      r$central[r$time > 24]
    }
    expect_equal(.f(.ev(numeric(0))), .f(.ev(1:23)), tolerance = 1e-6)
  })

  # what a model object parsed before the flag existed looks like
  .dropHistRec <- function(m) {
    mv <- m$rxDll$modVars
    mv$flags <- mv$flags[names(mv$flags) != "histRec"]
    m$rxDll$modVars <- mv
    m
  }

  test_that("a model parsed before the histRec flag restarts at each record too (#2819)", {
    m <- .dropHistRec(.m())
    expect_false("histRec" %in% names(rxModelVars(m)$flags))
    ex <- .exact(0.3)
    for (meth in c("liblsoda", "lsoda", "cvode")) {
      r <- rxSolve(m, c(k = 0.3), .et, atol = 1e-12, rtol = 1e-12, method = meth)
      expect_equal(r$eff, ex, tolerance = 1e-6, info = meth)
    }
  })

  test_that("the flag of an old model is read from its model text", {
    .f <- function(x) .rxHistRecOld(rxModelVars(x))
    expect_equal(.f(.m()), 1L)
    expect_equal(.f("d/dt(central) = -k*central*lag(WT)"), 1L)
    # lag() only in an output, and lag times, do not step the right-hand side
    expect_equal(.f("c0 = central/10\nd/dt(central) = -k*central\ne2 = lag(c0)"), 0L)
    expect_equal(.f("d/dt(central) = -k*central\nlag(central) = tl"), 0L)
    # text that cannot be reparsed restarts at each record
    mv <- rxModelVars(.m())
    mv$model[["normModel"]] <- "d/dt(central) = -k*lag(central) +* ;"
    mv$md5[["parsed_md5"]] <- "test-2819-unparsable"
    expect_equal(suppressWarnings(.rxHistRecOld(mv)), 1L)
  })
})
