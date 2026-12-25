# A ui with a subject eta and an occasion eta, and the same model without
# etas, for population solves of a nested omega
.pzIovUi <- function() {
  ini({
    tka <- 0.45
    tcl <- 1
    tv <- 3.45
    add.sd <- 0.7
    eta.v ~ 0.1
    iov.cl ~ 0.1 | occ
  })
  model({
    ka <- exp(tka)
    cl <- exp(tcl + iov.cl)
    v <- exp(tv + eta.v)
    d / dt(depot) <- -ka * depot
    d / dt(center) <- ka * depot - cl / v * center
    cp <- center / v
    cp ~ add(add.sd)
  })
}

.pzNoEtaUi <- function() {
  ini({
    tka <- 0.45
    tcl <- 1
    tv <- 3.45
    add.sd <- 0.7
  })
  model({
    ka <- exp(tka)
    cl <- exp(tcl)
    v <- exp(tv)
    d / dt(depot) <- -ka * depot
    d / dt(center) <- ka * depot - cl / v * center
    cp <- center / v
    cp ~ add(add.sd)
  })
}

rxTest({
  test_that("ordinal simulation", {
    # large simulation model #1
    ord <- function() {
      ini({
        b1 <- 7.86
        slope <- log(0.045)
        b2 <- c(-Inf, -1.73, 0)
        b3 <- c(-Inf, -1.95, 0)
        b4 <- c(-Inf, -1.55, 0)
        b5 <- c(-Inf, -1.54, 0)
        b6 <- c(-Inf, -1.51, 0)
        b7 <- c(-Inf, -1.49, 0)
        b8 <- c(-Inf, -1.80, 0)
        b9 <- c(-Inf, -2.22, 0)
        b10 <- c(-Inf, -2.09, 0)
        eta ~ 11.1
        eta.slope ~ 0.09
      })
      model({
        slp <- exp(slope + eta.slope) # modified to be mu-referenced
        drg <- dose * slp # drug-effect
        lge1 <- b1 + eta - drg
        lge2 <- b2 + lge1
        lge3 <- b3 + lge2
        lge4 <- b4 + lge3
        lge5 <- b5 + lge4
        lge6 <- b6 + lge5
        lge7 <- b7 + lge6
        lge8 <- b8 + lge7
        lge9 <- b9 + lge8
        lge10 <- b10 + lge9

        # Probabilities y >= X
        pge1 <- exp(lge1)/(1 + exp(lge1))
        pge2 <- exp(lge2)/(1 + exp(lge2))
        pge3 <- exp(lge3)/(1 + exp(lge3))
        pge4 <- exp(lge4)/(1 + exp(lge4))
        pge5 <- exp(lge5)/(1 + exp(lge5))
        pge6 <- exp(lge6)/(1 + exp(lge6))
        pge7 <- exp(lge7)/(1 + exp(lge7))
        pge8 <- exp(lge8)/(1 + exp(lge8))
        pge9 <- exp(lge9)/(1 + exp(lge9))
        pge10 <- exp(lge10)/(1 + exp(lge10))

        # Probabilities of y == X
        p0 <- (1    - pge1)
        p1 <- (pge1 - pge2)
        p2 <- (pge2 - pge3)
        p3 <- (pge3 - pge4)
        p4 <- (pge4 - pge5)
        p5 <- (pge5 - pge6)
        p6 <- (pge6 - pge7)
        p7 <- (pge7 - pge8)
        p8 <- (pge8 - pge9)
        p9 <- (pge9 - pge10)
        p10 <- pge10

        sp <- p0 + p1 + p2 + p3 + p4 + p5 + p6 + p7 + p8 + p9 + p10
        y ~ c(p0=0, p1=1, p2=2, p3=3, p4=4, p5=5, p6=6, p7=7, p8=8, p9=9, 10)
      })
    }

    tmp <- ord()
    expect_error(tmp$simulationModel, NA)

    ord <- function() {
      ini({
        b1 <- 7.86
        slope <- log(0.045)
        b2 <- c(-Inf, -1.73, 0)
        b3 <- c(-Inf, -1.95, 0)
        b4 <- c(-Inf, -1.55, 0)
        b5 <- c(-Inf, -1.54, 0)
        b6 <- c(-Inf, -1.51, 0)
        b7 <- c(-Inf, -1.49, 0)
        b8 <- c(-Inf, -1.80, 0)
        b9 <- c(-Inf, -2.22, 0)
        b10 <- c(-Inf, -2.09, 0)
        eta ~ 11.1
        eta.slope ~ 0.09
      })
      model({
        slp <- exp(slope + eta.slope) # modified to be mu-referenced
        drg <- dose * slp # drug-effect
        lge1 <- b1 + eta - drg
        lge2 <- b2 + lge1
        lge3 <- b3 + lge2
        lge4 <- b4 + lge3
        lge5 <- b5 + lge4
        lge6 <- b6 + lge5
        lge7 <- b7 + lge6
        lge8 <- b8 + lge7
        lge9 <- b9 + lge8
        lge10 <- b10 + lge9

        # Probabilities y >= X
        pge1 <- exp(lge1)/(1 + exp(lge1))
        pge2 <- exp(lge2)/(1 + exp(lge2))
        pge3 <- exp(lge3)/(1 + exp(lge3))
        pge4 <- exp(lge4)/(1 + exp(lge4))
        pge5 <- exp(lge5)/(1 + exp(lge5))
        pge6 <- exp(lge6)/(1 + exp(lge6))
        pge7 <- exp(lge7)/(1 + exp(lge7))
        pge8 <- exp(lge8)/(1 + exp(lge8))
        pge9 <- exp(lge9)/(1 + exp(lge9))
        pge10 <- exp(lge10)/(1 + exp(lge10))

        # Probabilities of y == X
        p0 <- (1    - pge1)
        p1 <- (pge1 - pge2)
        p2 <- (pge2 - pge3)
        p3 <- (pge3 - pge4)
        p4 <- (pge4 - pge5)
        p5 <- (pge5 - pge6)
        p6 <- (pge6 - pge7)
        p7 <- (pge7 - pge8)
        p8 <- (pge8 - pge9)
        p9 <- (pge9 - pge10)
        p10 <- pge10

        sp <- p0 + p1 + p2 + p3 + p4 + p5 + p6 + p7 + p8 + p9 + p10
        y ~ c(p0, p1, p2, p3, p4, p5, p6, p7, p8, p9)
      })
    }

    tmp <- ord()
    expect_error(tmp$simulationModel, NA)

    f <- function() {
      ini({
        tkel <- 0.1
        tp0 <- -1
        eta.p ~ 0.02
        add.sd <- 0.2
      })
      model({
        kel <- tkel
        d/dt(kpd) <- -kel * kpd
        p1 <- expit(tp0 + eta.p)
        kpd ~ add(add.sd)
        cac ~ c(p1)
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)
    expect_error(tmp$simulationIniModel, NA)

    tmp1 <- tmp$simulationModel

    tmp2 <- tmp$simulationIniModel

    expect_true(inherits(as.function(tmp1), "function"))
    expect_true(inherits(as.function(tmp2), "function"))

    expect_true(inherits(as.rxUi(tmp1), "rxUi"))
    expect_true(inherits(as.rxUi(tmp2), "rxUi"))

    ev <- et(amt = 0.7, ii = 24, until = 7 * 24, cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 2) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithSeed(42, {
      s <- rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE)

      s <- s |> dplyr::filter(CMT == 2)
      expect_equal(length(as.numeric(table(s$sim))), 2)

      expect_equal(sort(unique(s$sim)), c(1, 2))
    })

    rxWithSeed(42, {
      s <- rxSolve(tmp1, ev, returnType = "tibble", addCov = TRUE)

      s <- s |> dplyr::filter(CMT == 2)
      expect_equal(length(as.numeric(table(s$sim))), 2)

      expect_equal(sort(unique(s$sim)), c(1, 2))
    })

    rxWithSeed(42, {
      s <- rxSolve(tmp2, ev, returnType = "tibble", addCov = TRUE)

      s <- s |> dplyr::filter(CMT == 2)
      expect_equal(length(as.numeric(table(s$sim))), 2)

      expect_equal(sort(unique(s$sim)), c(1, 2))
    })

    f <- function() {
      ini({
        tkel <- 0.1
        tp0 <- -0.01
        eta.p ~ 0.02
        add.sd <- 0.2
      })
      model({
        kel <- tkel
        d/dt(kpd) <- -kel * kpd
        p1 <- expit(tp0 + eta.p)
        kpd ~ add(add.sd)
        cac ~ c(p1=0, 0.5)
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    ev <- et(amt = 0.7, ii = 24, until = 7 * 24, cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 2) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithSeed(42, {
      s <- rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE)

      s <- s |> dplyr::filter(CMT == 2)
      expect_equal(length(as.numeric(table(s$sim))), 2)

      expect_equal(sort(unique(s$sim)), c(0, 0.5))
    })
  })

  test_that("logLik simulations", {
    f <- function() {
      ini({
        tkel <- 0.1
        tp0 <- -3
        eta.p ~ 0.02
        add.sd <- 0.2
      })
      model({
        kel <- tkel
        d/dt(kpd) <- -kel * kpd
        p1 <- expit(tp0 + eta.p)
        kpd ~ add(add.sd)
        p2 <- -2 * log(p1)
        ll(lik) ~ p2
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    ev <-
      et(amt = 0.7, ii = 24, until = 7 * 24, cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 2) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("normal simulations with dnorm()", {
    f <- function() {
      ini({
        tcl <- log(0.008)
        tv <-  log(0.6)
        eta.cl + eta.v ~ c(1,
                           0.01, 1)
        add.err <- 0.1
        lambda <- 0.5
      })
      model({
        cl <- exp(tcl + eta.cl) # individual value of clearance
        v <- exp(tv + eta.v)    # individual value of volume
        ke <- cl / v            # elimination rate constant
        d/dt(A1) = - ke * A1    # model differential equation
        cp = A1 / v             # concentration in plasma
        cp ~ add(add.err) + boxCox(lambda) + dnorm() # define error model
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    ev <-
      et(amt = 0.7, ii = 24, until = 7 * 24, cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 2) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("normal simulations", {
    f <- function() {
      ini({
        tcl <- log(0.008)
        tv <-  log(0.6)
        eta.cl + eta.v ~ c(1,
                           0.01, 1)
        add.err <- 0.1
        lambda <- 0.5
      })
      model({
        cl <- exp(tcl + eta.cl) # individual value of clearance
        v <- exp(tv + eta.v)    # individual value of volume
        ke <- cl / v            # elimination rate constant
        d/dt(A1) = - ke * A1    # model differential equation
        cp = A1 / v             # concentration in plasma
        cp ~ add(add.err) + boxCox(lambda)# define error model
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    ev <-
      et(amt = 0.7, ii = 24, until = 7 * 24, cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 2) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("t simulations", {
    f <- function() {
      ini({
        tcl <- log(0.008)
        tv <-  log(0.6)
        eta.cl + eta.v ~ c(1,
                           0.01, 1)
        add.err <- 0.1
        lambda <- 0.5
        nu <- 3
      })
      model({
        cl <- exp(tcl + eta.cl) # individual value of clearance
        v <- exp(tv + eta.v)    # individual value of volume
        ke <- cl / v            # elimination rate constant
        d/dt(A1) = - ke * A1    # model differential equation
        cp = A1 / v             # concentration in plasma
        cp ~ prop(add.err) + boxCox(lambda) + dt(nu)# define error model
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    expect_true(regexpr("rxt[(]nu[)]", rxNorm(tmp$simulationModel)) != -1)

    ev <-
      et(amt = 0.7, ii = 24, until = 7 * 24, cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 2) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("pois simulations", {
    f <- function() {
      ini({
        tlambda <- 0.5
        eta.lambda ~ 0.01
      })
      model({
        lambda <- exp(tlambda + eta.lambda)
        err ~ pois(lambda)
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    expect_true(regexpr("rpois[(]", rxNorm(tmp$simulationModel)) != -1)

    ev <- et(seq(0.1, 24 * 8, by = 12)) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("binom simulations", {
    f <- function() {
      ini({
        tn <- 0.5
        eta.n ~ 0.01
        prob <- logit(0.45)
      })
      model({
        n <- exp(tn + eta.n)
        p <- expit(prob)
        err ~ dbinom(n, p) | tmp
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    expect_true(regexpr("rxbinom[(]", rxNorm(tmp$simulationModel)) != -1)

    ev <- et(seq(0.1, 24 * 8, by = 12)) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("beta simulations", {
    f <- function() {
      ini({
        talpha <- 0.5
        eta.alpha ~ 0.01
        tbeta <- 3
        eta.beta ~ 0.01
      })
      model({
        alpha <- exp(talpha + eta.alpha)
        beta <- exp(tbeta + eta.beta)
        err ~ beta(alpha, beta)
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    expect_true(regexpr("rbeta[(]", rxNorm(tmp$simulationModel)) != -1)

    ev <- et(seq(0.1, 24 * 8, by = 12)) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("chisq simulations", {
    f <- function() {
      ini({
        tdf <- 0.5
        eta.df ~ 0.01
      })
      model({
        nu <- exp(tdf + eta.df)
        err ~ chisq(nu)
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    expect_true(regexpr("rchisq[(]", rxNorm(tmp$simulationModel)) != -1)

    ev <- et(seq(0.1, 24 * 8, by = 12)) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("dexp simulations", {
    f <- function() {
      ini({
        trate <- 0.5
        eta.rate ~ 0.01
      })
      model({
        r <- exp(trate + eta.rate)
        err ~ dexp(r)
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    expect_true(regexpr("rexp[(]", rxNorm(tmp$simulationModel)) != -1)

    ev <- et(seq(0.1, 24 * 8, by = 12)) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  ## Hyperbolic simulation not supported yet..
  ## test_that("dhyper simulations", {
  ##   f <- function() {
  ##     ini({
  ##       tm <- 0.5
  ##       eta.m ~ 0.01
  ##       tn <- 0.5
  ##       eta.n ~ 0.01
  ##       tk <- 0.7
  ##       eta.k ~ 0.01
  ##     })
  ##     model({
  ##       m <- exp(tm + eta.m)
  ##       n <- exp(tn + eta.n)
  ##       k <- exp(tk + eta.k)
  ##       err ~ dhyper(m, n, k)
  ##     })
  ##   }

  ##   tmp <- rxode2(f)

  ##   expect_error(tmp$simulationModel, NA)

  ##   expect_true(regexpr("rf[(]", rxNorm(tmp$simulationModel)) != -1)

  ##   ev <- et(seq(0.1, 24 * 8, by=12)) |>
  ##     et(id=1:20) |>
  ##     dplyr::as_tibble()

  ##   rxWithPreserveSeed({
  ##     expect_error(rxSolve(tmp, ev,
  ##                          returnType="tibble", addCov=TRUE), NA)
  ##   })

  ## })

  #  "unif"="runif",

  test_that("unif simulations", {
    f <- function() {
      ini({
        ta <- 0.5
        eta.a ~ 0.01
        tb <- 0.5
        eta.b ~ 0.01
      })
      model({
        a <- exp(ta + eta.a)
        b <- exp(tb + eta.b)
        err ~ dunif(a, b)
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    expect_true(regexpr("runif[(]", rxNorm(tmp$simulationModel)) != -1)

    ev <- et(seq(0.1, 24 * 8, by = 12)) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  #  "weibull"="rweibull",
  test_that("rweibull simulations", {
    f <- function() {
      ini({
        ta <- 0.5
        eta.a ~ 0.01
        tb <- 0.5
        eta.b ~ 0.01
      })
      model({
        a <- exp(ta + eta.a)
        b <- exp(tb + eta.b)
        err ~ dweibull(a, b)
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    expect_true(regexpr("rweibull[(]", rxNorm(tmp$simulationModel)) != -1)

    ev <- et(seq(0.1, 24 * 8, by = 12)) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("rcauchy simulations", {
    f <- function() {
      ini({
        tcl <- log(0.008)
        tv <-  log(0.6)
        eta.cl + eta.v ~ c(1,
                           0.01, 1)
        add.err <- 10
        lambda <- 0.5
      })
      model({
        cl <- exp(tcl + eta.cl) # individual value of clearance
        v <- exp(tv + eta.v)    # individual value of volume
        ke <- cl / v            # elimination rate constant
        d/dt(A1) = - ke * A1    # model differential equation
        cp = A1 / v             # concentration in plasma
        cp ~ prop(add.err) + boxCox(lambda) + dcauchy()# define error model
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    expect_true(regexpr("rcauchy[(]", rxNorm(tmp$simulationModel)) != -1)

    ev <- et(seq(0.1, 24 * 8, by = 12)) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("rgamma simulations", {
    f <- function() {
      ini({
        ta <- 0.5
        eta.a ~ 0.01
        tb <- 0.5
        eta.b ~ 0.01
      })
      model({
        a <- exp(ta + eta.a)
        b <- exp(tb + eta.b)
        err ~ dgamma(a, b)
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    expect_true(regexpr("rgamma[(]", rxNorm(tmp$simulationModel)) != -1)

    ev <- et(seq(0.1, 24 * 8, by = 12)) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("rgeom simulations", {
    f <- function() {
      ini({
        ta <- logit(0.5)
        eta.a ~ 0.01
      })
      model({
        a <- expit(ta + eta.a)
        err ~ dgeom(a)
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    expect_true(regexpr("rgeom[(]", rxNorm(tmp$simulationModel)) != -1)

    ev <- et(seq(0.1, 24 * 8, by = 12)) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("omega/sigma=NA simulations", {
    f <- function() {
      ini({
        tcl <- log(0.008)
        tv <-  log(0.6)
        eta.cl + eta.v ~ c(1,
                           0.01, 1)
        add.err <- 0.1
        lambda <- 0.5
        nu <- 3
      })
      model({
        cl <- exp(tcl + eta.cl) # individual value of clearance
        v <- exp(tv + eta.v)    # individual value of volume
        ke <- cl / v            # elimination rate constant
        d/dt(A1) = - ke * A1    # model differential equation
        cp = A1 / v             # concentration in plasma
        cp ~ add(add.err) + boxCox(lambda) + dt(nu)# define error model
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)

    expect_true(regexpr("rxt[(]nu[)]", rxNorm(tmp$simulationModel)) != -1)

    ev <- et(amt = 0.7, ii = 24, until = 7 * 24, cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 1) |>
      et(seq(0.1, 24 * 8, by = 12), cmt = 2) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      .rx1 <- rxSolve(tmp, ev, addCov = TRUE)
      # a large simulated clearance puts both at the back-transform's lower limit: equal there by chance
      expect_gt(mean(.rx1$ipredSim != .rx1$sim), 0.9)
      expect_true(all(.rx1$params$eta.cl != 0))
      expect_true(all(.rx1$params$eta.v != 0))

      suppressWarnings(
        .rx2 <- rxSolve(tmp, ev, omega = NA, addCov = TRUE)
      )
      expect_true(all(.rx2$ipredSim != .rx2$sim))
      expect_true(all(.rx2$params$eta.cl == 0))
      expect_true(all(.rx2$params$eta.v == 0))

      .rx3 <- rxSolve(tmp, ev, omega = NA, sigma = NA, addCov = TRUE)
      expect_true(any(names(.rx3) == "pred"))
      expect_true(all(.rx3$params$eta.cl == 0))
      expect_true(all(.rx3$params$eta.v == 0))
    })
  })

  test_that(".rxParamsZero zeroes the etas of every level of a nested omega", {
    .rxParamsZero <- getFromNamespace(".rxParamsZero", "rxode2")
    .nested <- lotri::lotri(lotri::lotri(eta.v ~ 0.1) | id(nu = 100), lotri::lotri(iov.cl ~ 0.1) | occ(nu = 100))
    expect_identical(.rxParamsZero(c(tcl = 1), .nested), c(tcl = 1, eta.v = 0, iov.cl = 0))
    .df <- .rxParamsZero(data.frame(tcl = c(1, 2)), .nested)
    expect_identical(.df, data.frame(tcl = c(1, 2), eta.v = c(0, 0), iov.cl = c(0, 0)))
    .m <- .rxParamsZero(cbind(tcl = c(1, 2)), .nested)
    expect_identical(colnames(.m), c("tcl", "eta.v", "iov.cl"))
    expect_identical(unname(.m[, "iov.cl"]), c(0, 0))
    # the same as a block-diagonal matrix of those etas
    .mat <- lotri::lotriMat(.nested)
    expect_identical(.rxParamsZero(c(tcl = 1), .nested), .rxParamsZero(c(tcl = 1), .mat))
    # a data frame is not a nested omega: its names are the etas
    expect_identical(.rxParamsZero(c(tcl = 1), as.data.frame(.mat)), c(tcl = 1, eta.v = 0, iov.cl = 0))
  })

  test_that("a population solve of a nested omega sets every eta to zero", {
    .d <- nlmixr2data::theo_sd
    .d$occ <- ifelse(.d$TIME < 6, 1L, 2L)
    .s <- suppressWarnings(suppressMessages(rxSolve(.pzIovUi, .d, omega = NA, sigma = NA)))
    .s0 <- suppressWarnings(suppressMessages(rxSolve(.pzNoEtaUi, .d, omega = NA, sigma = NA)))
    expect_identical(c(unique(.s$params$eta.v), unique(.s$params$iov.cl)), c(0, 0))
    expect_identical(.s$cp, .s0$cp)
  })

  test_that(".rxParamsZero keeps a multi-row params data.frame rectangular", {
    # c() on a data.frame drops the data.frame class and returns a ragged list
    # (per-id columns keep length nid, the appended zeros have length one), which
    # was then read out of bounds while solving.
    .omega <- matrix(0.1, 1, 1, dimnames = list("eta.base", "eta.base"))
    .rxParamsZero <- getFromNamespace(".rxParamsZero", "rxode2")
    .df <- data.frame(id = 1:4, tbase = as.numeric(1:4))

    .out <- .rxParamsZero(.df, .omega)
    expect_s3_class(.out, "data.frame")
    expect_equal(nrow(.out), 4L)
    expect_equal(.out$eta.base, rep(0.0, 4))
    expect_equal(lengths(.out), c(id = 4L, tbase = 4L, eta.base = 4L))

    # a zero row params stays a zero row data.frame
    .out0 <- .rxParamsZero(.df[0, ], .omega)
    expect_s3_class(.out0, "data.frame")
    expect_equal(nrow(.out0), 0L)
    expect_equal(.out0$eta.base, numeric(0))

    # a matrix params keeps its dim -- c() would drop it the same way
    .mat <- cbind(tbase = as.numeric(1:4))
    .outM <- .rxParamsZero(.mat, .omega)
    expect_true(is.matrix(.outM))
    expect_equal(dim(.outM), c(4L, 2L))
    expect_equal(colnames(.outM), c("tbase", "eta.base"))
    expect_equal(.outM[, "eta.base"], rep(0.0, 4))

    # a matrix already carrying the column has it zeroed rather than doubled
    .outM2 <- .rxParamsZero(cbind(tbase = as.numeric(1:4), eta.base = 100), .omega)
    expect_equal(colnames(.outM2), c("tbase", "eta.base"))
    expect_equal(.outM2[, "eta.base"], rep(0.0, 4))

    # a named numeric vector still gets the zeros appended
    expect_equal(.rxParamsZero(c(tbase = 1.0), .omega), c(tbase = 1.0, eta.base = 0.0))

    # a model with no random effects is a no-op rather than rep(0, NA)
    expect_identical(.rxParamsZero(.df, NULL), .df)
  })

  test_that("omega=NA/sigma=NA solve correctly with a multi-row params data.frame", {
    # Trivial on purpose: with omega=NA the etas are zero, so base == tbase
    # exactly, with no solver tolerance involved.
    f <- function() {
      ini({
        tbase <- 1
        eta.base ~ 0.1
        addSd <- 1
      })
      model({
        base <- tbase + eta.base
        base ~ add(addSd)
      })
    }
    tmp <- rxode2(f)

    .n <- 200L
    .expected <- as.numeric(seq_len(.n))
    .pars <- data.frame(id = seq_len(.n), tbase = .expected)
    .ev <- data.frame(id = seq_len(.n), time = 0, evid = 0L, amt = 0)

    # Identical input must give the identical, correct answer every time.  Note
    # the corruption did NOT show up in the returned $params (which reported the
    # etas as zero) -- only in the solved values, so assert on those.
    for (.i in seq_len(20)) {
      .rx <- suppressWarnings(
        rxSolve(tmp, .ev, params = .pars, omega = NA, returnType = "data.frame")
      )
      expect_equal(.rx$base, .expected)
    }

    .rx <- suppressWarnings(
      rxSolve(tmp, .ev, params = .pars, omega = NA, sigma = NA, returnType = "data.frame")
    )
    expect_equal(.rx$base, .expected)

    # sigma=NA on its own used to error outright with a multi-row params.  The
    # etas are still simulated here, so assert on the residual being zero
    # (sim == base) rather than on the value of base.
    .rx <- suppressWarnings(
      rxSolve(tmp, .ev, params = .pars, sigma = NA, returnType = "data.frame")
    )
    expect_equal(.rx$sim, .rx$base)

    # a matrix params is the same shape problem: c() drops its dim, which used
    # to fail with "The following parameter(s) are required for solving"
    .mat <- cbind(tbase = .expected, addSd = 1)
    .rx <- suppressWarnings(
      rxSolve(tmp, .ev, params = .mat, omega = NA, returnType = "data.frame")
    )
    expect_equal(.rx$base, .expected)

    .rx <- suppressWarnings(
      rxSolve(tmp, .ev, params = .mat, omega = NA, sigma = NA, returnType = "data.frame")
    )
    expect_equal(.rx$base, .expected)
  })

  test_that("omega=NA is a no-op for a model with no between subject variability", {
    f <- function() {
      ini({
        tbase <- 1
        addSd <- 1
      })
      model({
        base <- tbase
        base ~ add(addSd)
      })
    }
    tmp <- rxode2(f)
    .pars <- data.frame(id = 1:4, tbase = as.numeric(1:4))
    .ev <- data.frame(id = 1:4, time = 0, evid = 0L, amt = 0)
    # previously raised "invalid 'times' argument" from rep(0, dim(NULL)[1])
    .rx <- suppressWarnings(
      rxSolve(tmp, .ev, params = .pars, omega = NA, returnType = "data.frame")
    )
    expect_equal(.rx$base, as.numeric(1:4))
  })

  test_that("supplying one eta leaves the others simulated", {
    f <- function() {
      ini({
        ta <- 0
        tb <- 0
        eta.a ~ 0.09
        eta.b ~ 0.09
        addSd <- 1
      })
      model({
        a <- ta + eta.a
        b <- tb + eta.b
        base <- a + b
        base ~ add(addSd)
      })
    }
    tmp <- rxode2(f)
    .n <- 8L
    .ev <- data.frame(id = seq_len(.n), time = 0, evid = 0L, amt = 0)

    # eta.a is supplied, so it is dropped from the omega -- but the subset that
    # drops it took a single remaining eta down to a scalar, whose dim is NULL,
    # and all(NULL == c(0L, 0L)) is TRUE, so the whole omega was dropped and
    # eta.b was neither simulated nor supplied ("The following parameter(s) are
    # required for solving: eta.b").  A matrix params reached this only once a
    # matrix's column names became visible to that filter.
    for (.pars in list(
      data.frame(id = seq_len(.n), ta = 0, tb = 0, addSd = 1, eta.a = 0),
      cbind(ta = 0, tb = 0, addSd = 1, eta.a = 0)[rep(1L, .n), , drop = FALSE]
    )) {
      .rx <- suppressWarnings(
        rxSolve(tmp, .ev, params = .pars, returnType = "data.frame")
      )
      # eta.a was taken as given (a == ta == 0) and eta.b still varies
      expect_equal(.rx$a, rep(0.0, .n))
      expect_true(length(unique(.rx$b)) > 1L)
    }
  })

  test_that("sigma=NA is a no-op for a model with no residual error", {
    f <- function() {
      ini({
        tbase <- 1
      })
      model({
        base <- tbase
      })
    }
    tmp <- rxode2(f)
    .pars <- data.frame(id = 1:4, tbase = as.numeric(1:4))
    .ev <- data.frame(id = 1:4, time = 0, evid = 0L, amt = 0)
    # simulationSigma is a 0x0 matrix here, so the old c() appended nothing but
    # still dropped the data.frame class, failing with "The following
    # parameter(s) are required for solving: tbase"
    .rx <- suppressWarnings(
      rxSolve(tmp, .ev, params = .pars, sigma = NA, returnType = "data.frame")
    )
    expect_equal(.rx$base, as.numeric(1:4))
  })

  test_that("negative binomial simulation", {
    f <- function() {
      ini({
        tn <- 0.5
        eta.n ~ 0.01
        prob <- logit(0.45)
      })
      model({
        n <- exp(tn + eta.n)
        p <- expit(prob)
        err ~ dnbinom(n, p)
      })
    }

    tmp <- rxode2(f)
    expect_error(tmp$simulationModel, NA)
    expect_true(regexpr("rxnbinom[(]n[,] *p[)]", rxNorm(tmp$simulationModel)) != -1)

    ev <- et(seq(0.1, 24 * 8, by = 12)) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("negative binomial simulation", {
    f <- function() {
      ini({
        tn <- 0.5
        eta.n ~ 0.01
        prob <- logit(0.45)
      })
      model({
        n <- exp(tn + eta.n)
        p <- expit(prob)
        err ~ dnbinomMu(n, p)
      })
    }

    tmp <- rxode2(f)

    expect_error(tmp$simulationModel, NA)
    expect_true(regexpr("rxnbinomMu[(]n[,] *p[)]", rxNorm(tmp$simulationModel)) != -1)

    ev <- et(seq(0.1, 24 * 8, by = 12)) |>
      et(id = 1:20) |>
      dplyr::as_tibble()

    rxWithPreserveSeed({
      expect_error(rxSolve(tmp, ev, returnType = "tibble", addCov = TRUE), NA)
    })
  })

  test_that("model without params() works", {
    mod <- function() {
      model({
        ## Table 3 from Savic 2007
        cl = 17.2 # (L/hr)
        vc = 45.1 # L
        ka = 0.38 # 1/hr
        mtt = 0.37 # hr
        bio=1
        n = 20.1
        k = cl/vc
        ktr = (n+1)/mtt
        ## note that lgammafn is the same as lgamma in R.
        d/dt(depot) = exp(log(bio*podo(depot))+log(ktr)+n*log(ktr*tad(depot))-
                            ktr*tad(depot)-lgammafn(n+1))-ka*depot
        d/dt(cen) = ka*depot-k*cen
      })
    }

    mod <- mod()

    expect_error(mod$simulationModel, NA)
    expect_error(mod$simulationIniModel, NA)
    expect_error(mod$symengineModelNoPrune, NA)
    expect_error(mod$symengineModelPrune, NA)
  })
})
