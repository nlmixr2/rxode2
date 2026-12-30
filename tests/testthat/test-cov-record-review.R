rxTest({
  test_that("a dose written out beside another dose at its time is still split", {
    m <- rxode2("
      d/dt(a) <- 0
      d/dt(b) <- 0
      d/dt(z) <- 0
      splitBolus(a, a, b)
    ")
    d <- data.frame(
      time = c(0, 2, 2, 2, 2, 3),
      evid = c(101, 301, 301, 301, 201, 0),
      amt = c(100, 1, 1, 1, 7, 0),
      addl = c(1, 0, 0, 0, 0, 0),
      ii = c(2, 0, 0, 0, 0, 0)
    )
    d2 <- d
    d2$addl <- 0
    d2$ii <- 0
    d2 <- rbind(d2[1, ], data.frame(time = 2, evid = 101, amt = 100, addl = 0, ii = 0), d2[-1, ])
    expect_equal(rxSolve(m, NULL, d, addlKeepsCov = FALSE)$b, 207)
    expect_equal(rxSolve(m, NULL, d2, addlKeepsCov = FALSE)$b, 207)
  })

  test_that("two evid = 2 rows at one time advance a calculated variable's history twice", {
    m <- rxode2("
      n <- lag0(n) + 1
      d/dt(a) <- lag0(n)
    ")
    d <- data.frame(time = c(0, 1, 1, 2), evid = c(1, 2, 2, 0), amt = c(10, 0, 0, 0), cmt = 1)
    d0 <- d
    d0$evid <- c(1, 0, 0, 0)
    expect_equal(
      rxSolve(m, NULL, d, method = "rk4", tieOrder = "data")$a,
      rxSolve(m, NULL, d0, method = "rk4", tieOrder = "data")$a
    )
  })

  test_that("two lagged doses at one time keep a record each at their data time", {
    m <- rxode2("
      alag(a) <- 1
      prevwt <- lag(wt)
      d/dt(a) <- -0.1*a
    ")
    d <- data.frame(
      time = c(0, 1, 1, 1.5, 3),
      evid = c(0, 1, 1, 0, 0),
      amt = c(0, 10, 20, 0, 0),
      wt = c(10, 20, 30, 40, 50)
    )
    expect_equal(rxSolve(m, NULL, d, addlKeepsCov = FALSE, tieOrder = "data")$prevwt, c(NA, 30, 40))
    # and a translated table is not given more records
    x <- etTrans(d, m, addlKeepsCov = FALSE)
    expect_equal(nrow(etTrans(as.data.frame(x), m, addlKeepsCov = FALSE)), nrow(x))
  })

  test_that("a linear covariate is interpolated at an infusion stop in the outputs too", {
    m <- rxode2("
      w <- wt
      prev <- lag0(w)
      d/dt(a) <- -0.1*a
    ")
    d <- data.frame(time = c(0, 4), evid = c(1, 0), amt = c(10, 0), rate = c(5, 0), wt = c(10, 50))
    for (keeps in c(FALSE, TRUE)) {
      expect_equal(rxSolve(m, NULL, d, covsInterpolation = "linear", addlKeepsCov = keeps)$prev, 30)
    }
  })

  test_that("a steady-state restart reads f() at a state that does not move with the lag", {
    m <- rxode2("
      a(0) <- 50
      alag(a) <- tl
      f(a) <- 1 + b*a/100
      d/dt(a) <- -0.1*a
    ", calcSens = c("tl", "b"))
    e <- et(et(time = 4, amt = 100, cmt = "a", ss = 1, ii = 12), 8)
    s <- function(tl) {
      rxSolve(
        m,
        e,
        c(tl = tl, b = 1),
        minSS = 1,
        maxSS = 1,
        ssReset = TRUE,
        ssAtDoseTime = FALSE,
        atol = 1e-12,
        rtol = 1e-12
      )
    }
    x <- s(1)
    expect_equal(x[[grep("sens_a_BY_tl", names(x))[1]]], (s(1.0001)$a - s(0.9999)$a) / 2e-4, tolerance = 1e-5)
  })
})
