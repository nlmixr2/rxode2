rxTest({
  test_that("rxJacobianEval() returns the analytic Jacobian of a linear model", {
    two <- function() {
      ini({
        cl <- 2
        v <- 10
        q <- 3
        vp <- 20
      })
      model({
        d/dt(central) <- -cl / v * central - q / v * central + q / vp * periph
        d/dt(periph) <- q / v * central - q / vp * periph
      })
    }
    j <- rxJacobianEval(two)
    expect_equal(
      j,
      matrix(
        c(-0.5, 0.3, 0.15, -0.15),
        2,
        2,
        dimnames = list(c("central", "periph"), c("central", "periph"))
      )
    )
    expect_equal(rxJacobianEval(two, params = c(q = 0))[1, 2], 0)
    expect_equal(
      rxJacobianEval(two, params = matrix(0, dimnames = list(NULL, "q")))[1, 2],
      0
    )
    expect_equal(rxJacobianEval(two, params = data.frame(q = 0))[1, 2], 0)
    expect_error(rxJacobianEval(two, params = data.frame(q = c(0, 1))))
    u <- two()
    rxForcedPars(u) <- c(q = 0)
    expect_equal(rxJacobianEval(u, params = c(q = 3))[1, 2], 0)
  })

  test_that("rxJacobianEval() evaluates at the given state and time", {
    m <- rxode2({
      d/dt(x) <- -k * x^2 + y * t
      d/dt(y) <- -y
    })
    j <- rxJacobianEval(m, params = c(k = 2), inits = c(x = 3, y = 5), time = 4)
    expect_equal(j["x", "x"], -12)
    expect_equal(j["x", "y"], 4)
    expect_equal(j["y", "x"], 0)
    expect_equal(j["y", "y"], -1)
    expect_error(rxJacobianEval(m, params = c(k = 2), inits = c(z = 1)))
    fa <- rxode2({
      d/dt(a) <- -k * a
      f(a) <- fa
      alag(a) <- la
    })
    expect_equal(rxJacobianEval(fa, params = c(k = 2))[1, 1], -2)
    tv <- rxode2({
      kel <- kel0 * exp(-0.1 * t)
      d/dt(x) <- -kel * x
    })
    expect_equal(
      rxJacobianEval(tv, params = c(kel0 = 2), inits = c(x = 1), time = 3)[1, 1],
      -2 * exp(-0.3)
    )
    d <- rxode2({
      k <- 1
      d/dt(x) <- -k * x
    })
    expect_equal(rxJacobianEval(d)[1, 1], -1)
    expect_equal(rxJacobianEval(d, params = c(k = 2))[1, 1], -2)
    cv <- rxode2({
      k <- 1
      kk <- k * (SEX == "male") + 2 * k * (SEX != "male")
      d/dt(x) <- -kk * x
    })
    expect_equal(
      suppressWarnings(rxJacobianEval(cv, params = data.frame(SEX = "female")))[1, 1],
      -2
    )
  })

  test_that("rxJacobianEval() gives a message without a Jacobian", {
    m <- rxode2({
      a <- b + c
    })
    expect_message(j <- rxJacobianEval(m, params = c(b = 1, c = 2)), "no Jacobian available")
    expect_null(j)
    dde <- rxode2({
      d/dt(x) <- -k * x * delay(x, 1)
    })
    expect_message(j <- rxJacobianEval(dde, params = c(k = 1)), "delayed states")
    expect_null(j)
    tr <- rxode2({
      d/dt(depot) <- -ka * depot * tad(depot)
      d/dt(cen) <- ka * depot - k * cen
    })
    expect_message(
      j <- rxJacobianEval(tr, params = c(ka = 1, k = 0.1)),
      "dosing history"
    )
    expect_null(j)
  })
})
