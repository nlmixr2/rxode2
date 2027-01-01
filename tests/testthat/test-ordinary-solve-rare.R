rxTest({
  test_that("two lagged doses at one time keep the covariate of the later row (#3220)", {
    m1 <- rxode2("alag(a) <- 1\nd/dt(a) <- 0\nd/dt(c) <- wt")
    m2 <- rxode2("d/dt(a) <- 0\nd/dt(c) <- wt")
    d <- data.frame(
      time = c(0, 1, 1, 1.5, 3),
      evid = c(0, 1, 1, 0, 0),
      amt = c(0, 10, 20, 0, 0),
      wt = c(10, 20, 30, 40, 50)
    )
    for (i in c("locf", "nocb", "linear", "midpoint")) {
      s <- function(m, data) rxSolve(m, NULL, data, addlKeepsCov = FALSE, covsInterpolation = i)$c
      expect_equal(s(m1, d), s(m2, d), tolerance = 1e-5, info = i)
      # translated, written out as a data.frame and translated again
      tr <- as.data.frame(etTrans(d, m1, addlKeepsCov = FALSE))
      expect_equal(s(m1, tr), s(m2, d), tolerance = 1e-5, info = i)
    }
  })

  test_that("a table translated for another model keeps its constant covariates (#3204)", {
    a <- rxode2("d/dt(x) = -WT/100*x")
    b <- rxode2("d/dt(x) = -WT/100*x\ny = 2*x")
    d <- data.frame(
      id = rep(c(5, 9), each = 3),
      time = rep(0:2, 2),
      amt = rep(c(100, 0, 0), 2),
      evid = rep(c(1, 0, 0), 2),
      WT = rep(c(50, 70), each = 3)
    )
    s <- function(...) rxSolve(b, ..., returnType = "data.frame")$x
    expect_equal(s(etTrans(d, a)), s(d), tolerance = 1e-5)
    expect_equal(s(c(WT = 0), etTrans(d, a)), s(d), tolerance = 1e-5)
  })

  test_that("iCov replaces a constant covariate of a table translated for another model", {
    a <- rxode2("d/dt(x) = -WT/100*x")
    b <- rxode2("d/dt(x) = -WT/100*x\ny = 2*x")
    d <- data.frame(
      id = rep(c(5, 9), each = 3),
      time = rep(0:2, 2),
      amt = rep(c(100, 0, 0), 2),
      evid = rep(c(1, 0, 0), 2)
    )
    ic <- data.frame(id = c(5, 9), WT = c(10, 20))
    tr <- etTrans(cbind(d, WT = rep(c(50, 70), each = 3)), a)
    s <- function(data) rxSolve(b, data, iCov = ic, returnType = "data.frame")$x
    expect_equal(s(tr), s(d), tolerance = 1e-5)
  })

  test_that("a table translated for another model keeps the levels of its string covariates", {
    a <- rxode2("k = 0.1\nif (SEX == \"M\") k = 0.5\nif (ST == \"F\") k = k + 1\nd/dt(x) = -k*x")
    b <- rxode2(
      "k = 0.1\nif (SEX == \"F\") k = 0.9\nif (SEX == \"M\") k = 0.5\nif (ST == \"M\") k = k + 1\nd/dt(x) = -k*x"
    )
    d <- data.frame(
      id = rep(1:2, each = 3),
      time = rep(0:2, 2),
      amt = rep(c(100, 0, 0), 2),
      evid = rep(c(1, 0, 0), 2),
      SEX = rep(c("M", "F"), each = 3),
      ST = rep(c("M", "F", "M"), 2)
    )
    s <- function(data) rxSolve(b, data, returnType = "data.frame")$x
    for (f in c(identity, factor)) {
      d$SEX <- f(d$SEX)
      tr <- etTrans(d, a)
      expect_no_warning(x <- s(tr))
      expect_equal(x, s(d), tolerance = 1e-5)
    }
  })

  test_that("method bs with dense output sees a switch between the observations (#3256)", {
    e <- et(amt = 100) |> et(c(1, 2, 4, 8))
    exact <- 100 * exp(-0.5 * pmin(c(1, 2, 4, 8), 1.1) - 0.7 * pmax(c(1, 2, 4, 8) - 1.1, 0))
    for (x in c("tad()", "t")) {
      m <- rxode2(paste0("k <- 0.5\nif (", x, " > 1.1) k <- 0.7\nd/dt(cent) <- -k*cent"))
      s <- rxSolve(m, NULL, e, method = "bs", dense = TRUE, atol = 1e-9, rtol = 1e-9)
      expect_equal(s$cent, exact, tolerance = 1e-6, info = x)
    }
  })

  test_that("method bs with dense output follows a covariate that changes at each observation", {
    m <- rxode2("d/dt(cent) <- -0.1*wt/70*cent")
    d <- data.frame(
      time = c(0, 1, 3, 4, 8, 12),
      evid = c(1, 0, 0, 0, 0, 0),
      amt = c(100, 0, 0, 0, 0, 0),
      wt = c(70, 110, 40, 90, 50, 100)
    )
    for (i in c("locf", "nocb", "linear")) {
      s <- function(...) rxSolve(m, NULL, d, covsInterpolation = i, atol = 1e-10, rtol = 1e-10, ...)$cent
      expect_equal(s(method = "bs", dense = TRUE), s(method = "dop853"), tolerance = 1e-6, info = i)
    }
  })

  test_that("rxNorm() keeps the cmt() lines that number the compartments (#3264)", {
    for (first in c("splitBolus(depot,depot,central)", "f(central) = 1", "f(depot) = 1")) {
      m <- rxode2(paste0(first, "
        cmt(depot)
        cmt(central)
        cmt(p1)
        d/dt(depot) = -depot
        d/dt(central) = depot - 0.2*central + 0.1*p1
        d/dt(p1) = 0.1*central - 0.1*p1"))
      expect_identical(rxModelVars(rxNorm(m))$state, m$state, info = first)
    }
  })
})
