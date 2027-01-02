# which covariates change the solve between records (flags attribute "solveVars")
rxTest({
  meth <- c("liblsoda", "lsoda", "bdf", "dop853", "liblsodaadj")

  test_that("only covariates the solve reads stop the solver", {
    vars <- function(m) attr(rxModelVars(m)$flags, "solveVars")
    used <- vars(rxode2("
      cl2 <- cl * (1 + x)
      if (flag > 0) k <- cl2 else k <- 1
      d/dt(a) <- -k * a
      rate(a) <- r
      f(a) <- fa
      y <- a * out
    "))
    expect_true(all(c("cl", "x", "flag", "r", "fa") %in% used))
    expect_false("out" %in% used)
    # an output-only covariate changes neither the steps nor the states
    out <- rxode2("d/dt(central) <- -0.1 * central; y <- central * wt")
    d <- data.frame(time = c(0, 1, 2.5, 7, 24), evid = c(1, 0, 0, 0, 0), amt = c(100, 0, 0, 0, 0), wt = 1:5)
    for (m in meth) {
      s <- rxSolve(out, NULL, d, method = m, covsInterpolation = "locf", returnType = "data.frame")
      d$wt <- 1
      ref <- rxSolve(out, NULL, d, method = m, covsInterpolation = "locf", returnType = "data.frame")
      d$wt <- 1:5
      expect_identical(s$central, ref$central, info = m)
    }
  })

  test_that("a covariate that only a random draw of the output reads does not stop the solver", {
    vars <- function(m) attr(rxModelVars(rxode2(m))$flags, "solveVars")
    ode <- "d/dt(central) <- -0.1 * central; cp <- central / 5;\n"
    draws <- c(
      "p <- expit(x); y <- rxord(p)",
      "y <- rxnorm(x)",
      "y <- cp + x * rxnorm()",
      "y <- 0; if (x > 2) { y <- rxpois(cp) }",
      "y <- rinorm(x); z <- y + 1",
      "y <- 0; if (rxnorm(x) > 0) { y <- 1 }"
    )
    for (i in draws) {
      expect_false("x" %in% vars(paste0(ode, i)), info = i)
    }
    # the draw reaches a state or the amount of a dose
    expect_true("x" %in% vars(paste0(ode, "y <- rxnorm(x); d/dt(b) <- y - b")))
    expect_true("x" %in% vars(paste0(ode, "d/dt(b) <- rxnorm(x) - b")))
    expect_true("x" %in% vars(paste0(ode, "y <- rxnorm(x); f(central) <- y")))
    expect_true("x" %in% vars(paste0(ode, "y <- 0; if (x > 2) { y <- rxnorm() }; d/dt(b) <- y - b")))
    expect_true("x" %in% vars(paste0(ode, "y <- 0; if (rxnorm(x) > 0) { y <- 1 }; d/dt(b) <- y - b")))

    m <- rxode2(paste0(ode, draws[1]))
    d <- data.frame(time = c(0, 1, 2.5, 7, 24), evid = c(1, 0, 0, 0, 0), amt = c(100, 0, 0, 0, 0), x = 1:5)
    const <- d
    const$x <- 1
    for (mt in meth) {
      one <- function(data) {
        rxSolve(m, NULL, data, method = mt, covsInterpolation = "locf", returnType = "data.frame")$central
      }
      expect_identical(one(d), one(const), info = mt)
    }
  })

  test_that("rxImpureFun() keeps a draw with other side effects", {
    vars <- function() {
      attr(rxModelVars(rxode2("d/dt(central) <- -0.1 * central; y <- rxpois(x)"))$flags, "solveVars")
    }
    expect_false("x" %in% vars())
    rxImpureFun("rxpois")
    on.exit(rxRmImpureFun("rxpois"), add = TRUE)
    expect_true("x" %in% vars())
  })

  test_that("rxImpureFun() keeps a draw whose generated C name is not the model's", {
    draws <- c(
      rxnorm = "rxnorm(x)",
      rnorm = "rnorm(x)",
      rinorm = "rinorm(x)",
      rxord = "rxord(x)",
      rxt = "rxt(x)",
      rbinom = "rbinom(5, x)"
    )
    for (i in names(draws)) {
      vars <- function() {
        attr(rxModelVars(rxode2(paste0("d/dt(central) <- -0.1 * central; y <- ", draws[[i]])))$flags, "solveVars")
      }
      expect_false("x" %in% vars(), info = i)
      rxImpureFun(i)
      kept <- tryCatch(vars(), finally = rxRmImpureFun(i))
      expect_true("x" %in% kept, info = i)
    }
    expect_identical(
      .rxDrawIsUser(c("rxt_", "rxnorm1", "_rxord"), c("rt1", "rnorm_", "rxnorm11", "ord")),
      c(FALSE, FALSE, FALSE)
    )
  })

  test_that("a registration with rxImpureFun() gives another model without the optimizations too", {
    withr::local_options(list(rxode2.fullOpt = "none", rxode2.subjConst = FALSE))
    vars <- function() {
      attr(rxModelVars(rxode2("d/dt(central) <- -0.1 * central; y2 <- rxpois(x)"))$flags, "solveVars")
    }
    expect_false("x" %in% vars())
    rxImpureFun("rxpois")
    on.exit(rxRmImpureFun("rxpois"), add = TRUE)
    expect_true("x" %in% vars())
  })

  test_that("THETA[n], ETA[n] and CMT columns stop the solver", {
    d <- data.frame(time = c(0, 6, 6.25, 12), evid = 0, x = c(0, 200, 0, 0))
    exact <- 2000 * (1 - exp(-0.025))
    for (n in c("THETA[1]", "ETA[1]")) {
      m <- rxode2(paste0("d/dt(a) <- ", n, " - 0.1 * a"))
      s <- rxSolve(m, NULL, setNames(d, c("time", "evid", n)), covsInterpolation = "locf", returnType = "data.frame")
      expect_equal(s$a[3], exact, tolerance = 1e-5, info = n)
    }
    m <- rxode2("
      k <- 0
      if (CMT == 2) k <- 200
      d/dt(a) <- k - 0.1 * a
      d/dt(b) <- 0
    ")
    s <- rxSolve(
      m,
      NULL,
      data.frame(time = d$time, evid = 0, CMT = c(1, 2, 1, 1)),
      covsInterpolation = "locf",
      returnType = "data.frame"
    )
    expect_equal(s$a[3], exact, tolerance = 1e-5)
  })

  test_that("past() reads a covariate at the time of the history", {
    m <- rxode2("
      d/dt(b) <- -0.5 * b
      d/dt(a) <- delay(b, 8)
      b(0) <- 1
      past(b, 8) <- cl
    ")
    d <- data.frame(time = 0:6, evid = 0, cl = 1:7)
    s <- rxSolve(m, NULL, d, covsInterpolation = "locf", returnType = "data.frame")
    expect_equal(s$a, 0:6, tolerance = 1e-5)
  })
})
