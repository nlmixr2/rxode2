rxTest({
  ev <- et(amt = 100) |> et(seq(0, 24, by = 2))

  test_that("rxStiffness() gives the eigenvalues of a linear two-compartment model", {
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
    s <- rxStiffness(two, events = ev)
    expect_s3_class(s, "rxStiffness")
    expect_true(is.complex(s$eigen))
    a <- matrix(c(-0.5, 0.3, 0.15, -0.15), 2, 2)
    lam <- sort(abs(eigen(a)$values))
    expect_equal(nrow(s$eigen), 13L)
    expect_equal(sort(abs(Re(s$eigen[5, ]))), lam)
    expect_equal(s$ratio, lam[2] / lam[1])
    expect_equal(s$fastest, 1 / lam[2])
    expect_equal(s$classification, "non-stiff")
    expect_true(all(c("slvr", "dadt", "jac") %in% names(s$counts)))
    expect_output(print(s), "non-stiff")
    expect_output(print(summary(s)), "Recommendation")
    u <- two()
    rxForcedPars(u) <- c(q = 0)
    d <- as.data.frame(ev)
    d$q <- 3
    s <- rxStiffness(u, events = d)
    expect_equal(sort(abs(Re(s$eigen[5, ]))), c(0, 0.2))
  })

  test_that("rxStiffness() classifies stiff and non-stiff models", {
    stiff <- rxode2({
      d/dt(fast) <- -kf * fast
      d/dt(slow) <- kf * fast - ks * slow
    })
    s <- rxStiffness(stiff, events = ev, params = c(kf = 1000, ks = 0.1))
    expect_equal(s$ratio, 1e4)
    expect_equal(s$classification, "stiff")
    s <- rxStiffness(stiff, events = ev, params = c(kf = 1e8, ks = 1))
    expect_equal(s$ratio, 1e8)
    s <- rxStiffness(stiff, events = ev, params = c(kf = 1, ks = 0.1))
    expect_equal(s$classification, "non-stiff")
    s <- rxStiffness(stiff, events = ev, params = c(kf = 30, ks = 0.1))
    expect_equal(s$classification, "moderately stiff")

    s <- rxStiffness(stiff, events = ev, params = c(kf = 1000, ks = 1), zeroTol = 1e-3)
    expect_equal(s$ratio, 1000)
    expect_equal(s$classification, "stiff")
    s <- rxStiffness(
      stiff,
      events = ev,
      params = data.frame(kf = 1000, ks = 0.1),
      returnType = "data.frame"
    )
    expect_equal(s$ratio, 1e4)
    expect_false(is.null(s$counts))
    s <- rxStiffness(
      stiff,
      events = et(amt = 100, id = 1:2) |> et(seq(0, 24, by = 2)),
      params = c(kf = 1000, ks = 0.1)
    )
    expect_equal(sort(unique(as.integer(s$stiffness$id))), 1:2)

    one <- rxode2({
      d/dt(central) <- -cl / v * central
    })
    s <- rxStiffness(one, events = ev, params = c(cl = 2, v = 10))
    expect_equal(s$ratio, 1)
    expect_equal(s$classification, "non-stiff")
  })

  test_that("rxStiffness() follows a time-varying rate", {
    tv <- rxode2({
      kel <- kel0 * exp(-0.1 * t)
      d/dt(x) <- -kel * x
    })
    s <- rxStiffness(tv, events = ev, params = c(kel0 = 2))
    expect_equal(s$stiffness$maxRe, 2 * exp(-0.1 * s$stiffness$time))
  })

  test_that("a non-finite Jacobian gives NA stiffness measures", {
    r <- .rxStiffnessOne(matrix(c(-1, NA, 0, -2), 2, 2), sqrt(.Machine$double.eps))
    expect_true(is.na(r$ratio))
    expect_length(r$ev, 2L)
    r <- .rxStiffnessOne(matrix(c(-2, 0, 0, 0), 2, 2), 0)
    expect_equal(r$ratio, 1)
    expect_true(is.complex(r$ev))
  })

  test_that("rxStiffness() gives a message without a Jacobian", {
    m <- rxode2({
      a <- b + c
    })
    expect_message(
      s <- rxStiffness(m, events = et(0:2), params = c(b = 1, c = 2)),
      "no Jacobian available"
    )
    expect_null(s)
  })
})
