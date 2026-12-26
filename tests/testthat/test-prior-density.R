rxTest({
  ## rxPriorLogDensity(): the estimation-time prior kernel (as opposed to
  ## prior-sim.R's simulation-time use of the same priors). Every value is
  ## cross-checked against a central-difference numeric gradient rather
  ## than hand-verified algebra, so a sign or factor error in the analytic
  ## derivative fails loudly.

  .withPrior <- function(ui, name, prior) {
    ui <- rxUiDecompress(ui)
    .ini <- ui$iniDf
    if (!any(names(.ini) == "prior")) {
      .ini$prior <- NA_character_
    }
    .ini$prior[match(name, .ini$name)] <- prior
    assign("iniDf", .ini, envir = ui)
    ui
  }

  .base <- function() {
    rxode2(function() {
      ini({
        tka <- 0.45
        tcl <- 1
        tv <- 3.45
        eta.cl + eta.v ~ c(0.3,
                           0.01, 0.1)
        eta.ka ~ 0.6
        add.sd <- 0.7
      })
      model({
        ka <- exp(tka + eta.ka)
        cl <- exp(tcl + eta.cl)
        v <- exp(tv + eta.v)
        linCmt() ~ add(add.sd)
      })
    })
  }

  .numGrad <- function(f, x, eps = 1e-6) {
    vapply(
      seq_along(x),
      function(i) {
        xp <- x
        xp[i] <- xp[i] + eps
        xm <- x
        xm[i] <- xm[i] - eps
        (f(xp) - f(xm)) / (2 * eps)
      },
      double(1)
    )
  }

  .base3 <- function() {
    rxode2(function() {
      ini({
        tka <- 0.45
        tcl <- 1
        tv <- 3.45
        eta.ka + eta.cl + eta.v ~ c(0.6,
                                    0.02, 0.3,
                                    0.01, 0.01, 0.1)
        add.sd <- 0.7
      })
      model({
        ka <- exp(tka + eta.ka)
        cl <- exp(tcl + eta.cl)
        v <- exp(tv + eta.v)
        linCmt() ~ add(add.sd)
      })
    })
  }

  .dmvnormLog <- function(x, mu, Sigma) {
    k <- length(x)
    d <- x - mu
    -0.5 *
      k *
      log(2 * pi) -
      0.5 * as.numeric(determinant(Sigma, logarithm = TRUE)$modulus) -
      0.5 * as.numeric(t(d) %*% solve(Sigma) %*% d)
  }

  test_that("a model without priors gives a zero density and empty gradient", {
    skipIfOldLotri()
    u <- .base()
    r <- rxPriorLogDensity(u)
    expect_equal(r$value, 0)
    expect_equal(length(r$gradTheta), 0L)
    expect_null(r$gradOmega)
  })

  test_that("a model without priors is a thin no-op through the C API, for every method", {
    skipIfOldLotri()
    ## a caller (nlmixr2est) should be able to call rxPriorBuildSpec() on
    ## every fit unconditionally, whether or not the model carries a prior
    ## or which method it asks for, and get a valid, cheap, zero-effect
    ## spec back rather than needing its own "does this model have a
    ## prior" branch first
    u <- .base()
    theta <- c(tka = 0.45, tcl = 1, tv = 3.45, add.sd = 0.7)
    omega <- u$omega
    for (.m in c("general", "nwpri")) {
      spec <- rxPriorBuildSpec(u, method = .m)
      expect_true(inherits(spec, "externalptr"))
      r <- .Call(`_rxode2_rxPriorLogDensity`, spec, unname(theta), omega)
      expect_equal(r[[1]], 0)
      expect_true(all(r[[2]] == 0))
      expect_true(all(r[[3]] == 0))
    }
  })

  test_that("a model whose iniDf has no prior column at all is also a no-op", {
    ## older 'lotri': the column is absent rather than all NA
    u <- rxUiDecompress(.base())
    .ini <- u$iniDf
    .ini$prior <- NULL
    assign("iniDf", .ini, envir = u)
    expect_false("prior" %in% names(u$iniDf))
    spec <- rxPriorBuildSpec(u)
    r <- .Call(`_rxode2_rxPriorLogDensity`, spec, c(0.45, 1, 3.45, 0.7), u$omega)
    expect_equal(r[[1]], 0)
  })

  test_that("a normal prior matches dnorm() and its numeric gradient", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "dnorm(0, 10)")
    r <- rxPriorLogDensity(u, theta = c(tka = 0.73))
    expect_equal(r$value, dnorm(0.73, 0, 10, log = TRUE))
    g <- .numGrad(function(x) rxPriorLogDensity(u, theta = c(tka = x))$value, 0.73)
    expect_equal(unname(r$gradTheta["tka"]), g, tolerance = 1e-6)
  })

  test_that("std_normal() is a unit normal with no arguments", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "stdNormal()")
    r <- rxPriorLogDensity(u, theta = c(tka = 0.5))
    expect_equal(r$value, dnorm(0.5, 0, 1, log = TRUE))
  })

  test_that("a truncated normal (half-normal) includes the normalizing constant", {
    skipIfOldLotri()
    ## add.sd's own lower bound is 0 -- dnorm(0, 1) truncated to [0, Inf)
    u <- .withPrior(.base(), "add.sd", "dnorm(0, 1)")
    r <- rxPriorLogDensity(u, theta = c(add.sd = 0.4))
    expect_equal(r$value, dnorm(0.4, 0, 1, log = TRUE) - log(1 - pnorm(0, 0, 1)))
    g <- .numGrad(function(x) rxPriorLogDensity(u, theta = c(add.sd = x))$value, 0.4)
    expect_equal(unname(r$gradTheta["add.sd"]), g, tolerance = 1e-6)
  })

  test_that("a half-Cauchy prior truncates and matches its numeric gradient", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "add.sd", "dcauchy(0, 5)")
    r <- rxPriorLogDensity(u, theta = c(add.sd = 0.6))
    expect_equal(r$value, dcauchy(0.6, 0, 5, log = TRUE) - log(1 - pcauchy(0, 0, 5)))
    g <- .numGrad(function(x) rxPriorLogDensity(u, theta = c(add.sd = x))$value, 0.6)
    expect_equal(unname(r$gradTheta["add.sd"]), g, tolerance = 1e-6)
  })

  test_that("a joint multiNormal block spans thetas and its gradient checks out", {
    skipIfOldLotri()
    u <- .withPrior(.base(), c("tcl", "tv"), "multiNormal(c(1, 3.45), lotri(tcl + tv ~ c(0.02, 0.001, 0.03)))")
    x <- c(tcl = 1.3, tv = 3.1)
    r <- rxPriorLogDensity(u, theta = x)
    Sigma <- matrix(c(0.02, 0.001, 0.001, 0.03), 2, 2)
    mu <- c(1, 3.45)
    expect_equal(r$value, .dmvnormLog(x, mu, Sigma))
    g <- .numGrad(
      function(v) {
        rxPriorLogDensity(u, theta = c(tcl = v[["tcl"]], tv = v[["tv"]]))$value
      },
      x
    )
    expect_equal(unname(r$gradTheta[c("tcl", "tv")]), unname(g), tolerance = 1e-6)
  })

  test_that("independent priors on different parameters add", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "dnorm(0.45, 0.1)")
    u <- .withPrior(u, "tcl", "dnorm(1, 0.5)")
    r <- rxPriorLogDensity(u, theta = c(tka = 0.45, tcl = 1))
    expect_equal(r$value, dnorm(0.45, 0.45, 0.1, log = TRUE) + dnorm(1, 1, 0.5, log = TRUE))
  })

  test_that("a joint block spans a theta and an omega diagonal element", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "multiNormal(c(1, 0.6), lotri(tka + om.eta.ka ~ c(0.02, 0.001, 0.03)))")
    om <- u$omega
    om["eta.ka", "eta.ka"] <- 0.55
    r <- rxPriorLogDensity(u, theta = c(tka = 1.2), omega = om)
    expect_equal(
      unname(r$gradOmega["eta.ka", "eta.ka"]),
      .numGrad(
        function(v) {
          om2 <- om
          om2["eta.ka", "eta.ka"] <- v
          rxPriorLogDensity(u, theta = c(tka = 1.2), omega = om2)$value
        },
        0.55
      ),
      tolerance = 1e-6
    )
    expect_equal(
      unname(r$gradTheta["tka"]),
      .numGrad(
        function(v) {
          rxPriorLogDensity(u, theta = c(tka = v), omega = om)$value
        },
        1.2
      ),
      tolerance = 1e-6
    )
  })

  test_that("a standalone (non-joint) normal prior on an omega diagonal element works", {
    skipIfOldLotri()
    ## a NONMEM TNPRI written directly on the omega row, not via multiNormal()
    u <- .withPrior(.base(), "eta.ka", "dnorm(0.6, 0.1)")
    om <- u$omega
    om["eta.ka", "eta.ka"] <- 0.55
    r <- rxPriorLogDensity(u, omega = om)
    expect_equal(r$value, dnorm(0.55, 0.6, 0.1, log = TRUE))
    expect_equal(
      unname(r$gradOmega["eta.ka", "eta.ka"]),
      .numGrad(
        function(v) {
          om2 <- om
          om2["eta.ka", "eta.ka"] <- v
          rxPriorLogDensity(u, omega = om2)$value
        },
        0.55
      ),
      tolerance = 1e-6
    )
  })

  test_that("invWishart on a 2x2 block matches its numeric gradient", {
    skipIfOldLotri()
    u <- .withPrior(.base(), c("eta.cl", "eta.v"), "invWishart(200)")
    om <- u$omega
    om["eta.cl", "eta.cl"] <- 0.35
    om["eta.v", "eta.v"] <- 0.12
    om["eta.cl", "eta.v"] <- om["eta.v", "eta.cl"] <- 0.02
    r <- rxPriorLogDensity(u, omega = om)

    ## symmetric perturbation: moving one *free* off-diagonal parameter
    ## changes both om[i,j] and om[j,i] together, so the numeric check
    ## picks up gOmega[i,j] + gOmega[j,i] == 2*gOmega[i,j] there
    f <- function(cl, v, cv) {
      om2 <- om
      om2["eta.cl", "eta.cl"] <- cl
      om2["eta.v", "eta.v"] <- v
      om2["eta.cl", "eta.v"] <- om2["eta.v", "eta.cl"] <- cv
      rxPriorLogDensity(u, omega = om2)$value
    }
    eps <- 1e-6
    g_cl <- (f(0.35 + eps, 0.12, 0.02) - f(0.35 - eps, 0.12, 0.02)) / (2 * eps)
    g_v <- (f(0.35, 0.12 + eps, 0.02) - f(0.35, 0.12 - eps, 0.02)) / (2 * eps)
    g_cv <- (f(0.35, 0.12, 0.02 + eps) - f(0.35, 0.12, 0.02 - eps)) / (2 * eps)
    expect_equal(unname(r$gradOmega["eta.cl", "eta.cl"]), g_cl, tolerance = 1e-4)
    expect_equal(unname(r$gradOmega["eta.v", "eta.v"]), g_v, tolerance = 1e-4)
    expect_equal(unname(2 * r$gradOmega["eta.cl", "eta.v"]), g_cv, tolerance = 1e-4)
  })

  test_that("a 1x1 invWishart block reduces to an inverse gamma on the variance", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "eta.ka", "invWishart(4)")
    om <- u$omega
    om["eta.ka", "eta.ka"] <- 0.8
    r <- rxPriorLogDensity(u, omega = om)
    ## inv_wishart(nu, s) on a scalar is inv_gamma(nu/2, s/2)
    expected <- (4 / 2) * log(0.6 / 2) - lgamma(4 / 2) - (4 / 2 + 1) * log(0.8) - (0.6 / 2) / 0.8
    expect_equal(r$value, expected, tolerance = 1e-8)
  })

  test_that("independent priors combine: theta + omega diag + invWishart block", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "dnorm(0, 10)")
    u <- .withPrior(u, c("eta.cl", "eta.v"), "invWishart(200)")
    om <- u$omega
    om["eta.cl", "eta.cl"] <- 0.35
    r1 <- rxPriorLogDensity(u, theta = c(tka = 0.5), omega = om)
    r2a <- rxPriorLogDensity(.withPrior(.base(), "tka", "dnorm(0, 10)"), theta = c(tka = 0.5))
    r2b <- rxPriorLogDensity(.withPrior(.base(), c("eta.cl", "eta.v"), "invWishart(200)"), omega = om)
    expect_equal(r1$value, r2a$value + r2b$value)
  })

  test_that("invWishart on a 3x3 block matches its numeric gradient", {
    skipIfOldLotri()
    u <- .withPrior(.base3(), c("eta.ka", "eta.cl", "eta.v"), "invWishart(200)")
    om <- u$omega
    om["eta.ka", "eta.ka"] <- 0.55
    om["eta.cl", "eta.cl"] <- 0.28
    om["eta.v", "eta.v"] <- 0.12
    om["eta.ka", "eta.cl"] <- om["eta.cl", "eta.ka"] <- 0.015
    om["eta.ka", "eta.v"] <- om["eta.v", "eta.ka"] <- 0.008
    om["eta.cl", "eta.v"] <- om["eta.v", "eta.cl"] <- 0.02
    r <- rxPriorLogDensity(u, omega = om)

    nm <- rownames(om)
    eps <- 1e-6
    f <- function(m) rxPriorLogDensity(u, omega = m)$value
    for (i in 1:3) {
      for (j in 1:i) {
        mp <- om
        mm <- om
        mp[i, j] <- mp[i, j] + eps
        if (i != j) {
          mp[j, i] <- mp[j, i] + eps
        }
        mm[i, j] <- mm[i, j] - eps
        if (i != j) {
          mm[j, i] <- mm[j, i] - eps
        }
        gnum <- (f(mp) - f(mm)) / (2 * eps)
        gana <- if (i == j) r$gradOmega[nm[i], nm[j]] else 2 * r$gradOmega[nm[i], nm[j]]
        expect_equal(unname(gana), gnum, tolerance = 1e-4, info = paste0("(", nm[i], ", ", nm[j], ")"))
      }
    }
  })

  test_that("two independent invWishart blocks do not bleed into each other", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "eta.ka", "invWishart(4)")
    u <- .withPrior(u, c("eta.cl", "eta.v"), "invWishart(200)")
    om <- u$omega
    om["eta.ka", "eta.ka"] <- 0.7
    om["eta.cl", "eta.cl"] <- 0.35
    om["eta.v", "eta.v"] <- 0.12
    r <- rxPriorLogDensity(u, omega = om)

    ## same as evaluating each block's own prior alone and summing
    rKa <- rxPriorLogDensity(.withPrior(.base(), "eta.ka", "invWishart(4)"), omega = om)
    rClV <- rxPriorLogDensity(.withPrior(.base(), c("eta.cl", "eta.v"), "invWishart(200)"), omega = om)
    expect_equal(r$value, rKa$value + rClV$value)
    expect_equal(r$gradOmega, rKa$gradOmega + rClV$gradOmega)
    ## neither block's gradient touches the other's entries
    expect_equal(unname(r$gradOmega["eta.cl", "eta.v"]), unname(rClV$gradOmega["eta.cl", "eta.v"]))
    expect_equal(unname(r$gradOmega["eta.ka", "eta.ka"]), unname(rKa$gradOmega["eta.ka", "eta.ka"]))
  })

  test_that("a permuted omega dimname order still routes gradients correctly", {
    skipIfOldLotri()
    u <- .withPrior(.base(), c("eta.cl", "eta.v"), "invWishart(200)")
    om <- u$omega
    om["eta.cl", "eta.cl"] <- 0.35
    om["eta.v", "eta.v"] <- 0.12
    om["eta.cl", "eta.v"] <- om["eta.v", "eta.cl"] <- 0.02
    r1 <- rxPriorLogDensity(u, omega = om)

    ## same matrix, rows/cols reordered
    ord <- c("eta.v", "eta.ka", "eta.cl")
    omPerm <- om[ord, ord]
    r2 <- rxPriorLogDensity(u, omega = omPerm)

    expect_equal(r1$value, r2$value)
    expect_equal(r1$gradOmega["eta.cl", "eta.v"], r2$gradOmega["eta.cl", "eta.v"])
    expect_equal(r1$gradOmega["eta.cl", "eta.cl"], r2$gradOmega["eta.cl", "eta.cl"])
    expect_equal(dimnames(r2$gradOmega), dimnames(omPerm))
  })

  test_that("dnorm(0,1) truncated deep into the tail stays finite (no cancellation)", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "dnorm(0, 1)")
    .ini <- u$iniDf
    .ini$lower[.ini$name == "tka"] <- 10
    assign("iniDf", .ini, envir = u)
    r <- rxPriorLogDensity(u, theta = c(tka = 10.5))
    expect_true(is.finite(r$value))
    expected <- dnorm(10.5, 0, 1, log = TRUE) - pnorm(10, 0, 1, lower.tail = FALSE, log.p = TRUE)
    expect_equal(r$value, expected, tolerance = 1e-8)
    g <- .numGrad(function(x) rxPriorLogDensity(u, theta = c(tka = x))$value, 10.5)
    expect_equal(unname(r$gradTheta["tka"]), g, tolerance = 1e-6)
  })

  test_that("two finite bounds deep in either tail agree by symmetry (log-space branches)", {
    skipIfOldLotri()
    ## dnorm(0, 1) truncated to [10, 20] and its mirror [-20, -10]: the plain
    ## pnorm(upper)-pnorm(lower) underflows to exactly 0 on BOTH windows (so
    ## neither can serve as an independent "expected" value), but by the
    ## symmetry of a standard normal around 0 the two windows carry exactly
    ## the same probability mass, and each exercises a different branch of
    ## .rxPriorLogCdfDiff() (upper <= center vs lower >= center)
    uHi <- .withPrior(.base(), "tka", "dnorm(0, 1)")
    .iniHi <- uHi$iniDf
    .iniHi$lower[.iniHi$name == "tka"] <- 10
    .iniHi$upper[.iniHi$name == "tka"] <- 20
    assign("iniDf", .iniHi, envir = uHi)

    uLo <- .withPrior(.base(), "tka", "dnorm(0, 1)")
    .iniLo <- uLo$iniDf
    .iniLo$lower[.iniLo$name == "tka"] <- -20
    .iniLo$upper[.iniLo$name == "tka"] <- -10
    assign("iniDf", .iniLo, envir = uLo)

    rHi <- rxPriorLogDensity(uHi, theta = c(tka = 15))
    rLo <- rxPriorLogDensity(uLo, theta = c(tka = -15))
    expect_true(is.finite(rHi$value))
    expect_true(is.finite(rLo$value))
    expect_equal(rHi$value, rLo$value, tolerance = 1e-10)
    ## the naive (unstable) formula underflows to 0 - Inf on both, confirming
    ## this really does exercise the catastrophic-cancellation branches
    expect_equal(pnorm(20, 0, 1) - pnorm(10, 0, 1), 0)
    expect_equal(pnorm(-10, 0, 1) - pnorm(-20, 0, 1), 0)

    g <- .numGrad(function(x) rxPriorLogDensity(uHi, theta = c(tka = x))$value, 15)
    expect_equal(unname(rHi$gradTheta["tka"]), g, tolerance = 1e-6)
  })

  test_that("a two-finite-bound window straddling the mean matches the direct formula", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "dnorm(0, 1)")
    .ini <- u$iniDf
    .ini$lower[.ini$name == "tka"] <- -1
    .ini$upper[.ini$name == "tka"] <- 1
    assign("iniDf", .ini, envir = u)
    r <- rxPriorLogDensity(u, theta = c(tka = 0.2))
    expect_equal(r$value, dnorm(0.2, 0, 1, log = TRUE) - log(pnorm(1, 0, 1) - pnorm(-1, 0, 1)), tolerance = 1e-10)
  })

  test_that("a Cauchy prior with two finite bounds exercises both tail branches", {
    skipIfOldLotri()
    ## dcauchy(0, 1) truncated to [10, 20] and its mirror [-20, -10]: same
    ## symmetry argument as the normal-distribution version above, this
    ## time exercising logCauchyCdfDiff()'s zu<=0/zl>=0 branches (the
    ## straddling-the-mean case is already covered by the half-Cauchy tests)
    uHi <- .withPrior(.base(), "tka", "dcauchy(0, 1)")
    .iniHi <- uHi$iniDf
    .iniHi$lower[.iniHi$name == "tka"] <- 10
    .iniHi$upper[.iniHi$name == "tka"] <- 20
    assign("iniDf", .iniHi, envir = uHi)

    uLo <- .withPrior(.base(), "tka", "dcauchy(0, 1)")
    .iniLo <- uLo$iniDf
    .iniLo$lower[.iniLo$name == "tka"] <- -20
    .iniLo$upper[.iniLo$name == "tka"] <- -10
    assign("iniDf", .iniLo, envir = uLo)

    rHi <- rxPriorLogDensity(uHi, theta = c(tka = 15))
    rLo <- rxPriorLogDensity(uLo, theta = c(tka = -15))
    expect_true(is.finite(rHi$value))
    expect_equal(rHi$value, rLo$value, tolerance = 1e-10)
    ## cross-check against the direct (non-log-space) formula, which is
    ## still numerically fine at these bounds for a Cauchy (no cancellation
    ## risk the way the normal case has -- Cauchy's tail decays polynomially)
    expected <- dcauchy(15, 0, 1, log = TRUE) - log(pcauchy(20, 0, 1) - pcauchy(10, 0, 1))
    expect_equal(rHi$value, expected, tolerance = 1e-8)

    g <- .numGrad(function(x) rxPriorLogDensity(uHi, theta = c(tka = x))$value, 15)
    expect_equal(unname(rHi$gradTheta["tka"]), g, tolerance = 1e-6)
  })

  test_that("a non-positive-definite live omega contributes -Inf, not an error or NaN", {
    skipIfOldLotri()
    u <- .withPrior(.base(), c("eta.cl", "eta.v"), "invWishart(200)")
    om <- u$omega
    ## a live covariance that has gone indefinite mid-optimization: valid
    ## variances but a correlation magnitude > 1
    om["eta.cl", "eta.cl"] <- 0.3
    om["eta.v", "eta.v"] <- 0.1
    om["eta.cl", "eta.v"] <- om["eta.v", "eta.cl"] <- 1.0
    for (.m in c("general", "nwpri")) {
      r <- rxPriorLogDensity(u, omega = om, method = .m)
      expect_identical(r$value, -Inf)
    }
  })

  test_that("gapped omega diagonal indices are refused, not silently overrun", {
    skipIfOldLotri()
    ## the C kernel sizes omega positionally from the eta count; a gapped
    ## neta1 (only reachable via a hand-edited iniDf) would read/write past
    ## the end of that array if this were not caught first. Grab a valid
    ## omega BEFORE introducing the gap -- ui$omega itself (via lotri) also
    ## can't build one from a gapped iniDf, so this isolates the check this
    ## test is actually for from that unrelated failure.
    u <- .withPrior(.base(), "eta.ka", "dnorm(0.6, 0.1)")
    om <- u$omega
    .ini <- u$iniDf
    .w <- which(.ini$name == "eta.v" & .ini$neta1 == .ini$neta2)
    .ini$neta1[.w] <- .ini$neta2[.w] <- 5L
    assign("iniDf", .ini, envir = u)
    expect_error(rxPriorLogDensity(u, omega = om), "dense")
  })

  test_that("an invWishart with too few degrees of freedom is refused", {
    skipIfOldLotri()
    ## a 2x2 block needs nu > 1
    u <- .withPrior(.base(), c("eta.cl", "eta.v"), "invWishart(1)")
    om <- u$omega
    expect_error(rxPriorLogDensity(u, omega = om), "degrees of freedom")
  })

  test_that("a population parameter literally named 'om.<x>' is refused, not confused with omega", {
    skipIfOldLotri()
    u <- rxUiDecompress(.base())
    .ini <- u$iniDf
    .ini$name[.ini$name == "tka"] <- "om.tka"
    .ini$prior <- NA_character_
    .ini$prior[.ini$name == "om.tka"] <- "dnorm(0, 1)"
    assign("iniDf", .ini, envir = u)
    expect_error(rxPriorLogDensity(u, theta = c(om.tka = 0.1)), "collides")
  })

  test_that("two different priors on the same key is refused rather than silently resolved", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "dnorm(0, 1)")
    ## hand-corrupt as if a second, different prior were stored under the same
    ## key -- not reachable through real 'ini()' syntax (lotri itself refuses
    ## two priors on one parameter), but a piped 'iniDf' could still do this
    u2 <- .withPrior(.base(), c("tka", "tcl"), "multiNormal(c(0.45, 1), lotri(tka + tcl ~ c(0.02, 0.001, 0.03)))")
    .ini <- u2$iniDf
    .ini$prior[.ini$name == "tka"] <- "dnorm(0, 1)"
    assign("iniDf", .ini, envir = u2)
    expect_error(rxPriorLogDensity(u2, theta = c(tka = 0.5, tcl = 1)), "different priors")
  })

  test_that("a marginal prior on an off-diagonal omega (covariance) element is evaluated, not refused", {
    ## a whole-block distribution (invWishart()/multiNormal()) still applies
    ## to the block's own DIAGONAL lookup, not an off-diagonal row -- only a
    ## marginal normal/Cauchy on the one covariance cell is supported here
    skipIfOldLotri()
    u <- rxUiDecompress(.base())
    .ini <- u$iniDf
    .w <- which(.ini$neta1 == 2L & .ini$neta2 == 1L)
    expect_equal(.ini$name[.w], "(eta.cl,eta.v)")
    .ini$prior[.w] <- "dnorm(0, 1)"
    assign("iniDf", .ini, envir = u)
    ## the block's own covariance element is 0.01 (c(0.3, 0.01, 0.1))
    r <- rxPriorLogDensity(u, omega = u$omega)
    expect_equal(r$value, dnorm(0.01, 0, 1, log = TRUE))
  })

  test_that("real ini()/prior() syntax reaches an off-diagonal covariance element", {
    skipIfOldLotri()
    u <- rxode2(function() {
      ini({
        tka <- 0.45; tcl <- 1; tv <- 3.45
        eta.cl + eta.v ~ c(0.3, 0.05, 0.2)
        add.sd <- 0.7
        prior(eta.cl, eta.v) ~ dnorm(0, 0.1)
      })
      model({
        ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v)
        linCmt() ~ add(add.sd)
      })
    })
    expect_true("(eta.cl,eta.v)" %in% rxUiPriors(u)$name)
    r <- rxPriorLogDensity(u, omega = u$omega)
    expect_equal(r$value, dnorm(0.05, 0, 0.1, log = TRUE))
  })

  test_that("the off-diagonal covariance gradient matches a central difference", {
    ## the direct verification of addGrad()'s off-diagonal branch: writes
    ## ONLY the one cell termValue() read (not both symmetric cells -- an
    ## earlier version of this wrote both and was measured exactly 2x the
    ## correct total against this same check)
    skipIfOldLotri()
    u <- rxUiDecompress(.base())
    .ini <- u$iniDf
    .w <- which(.ini$neta1 == 2L & .ini$neta2 == 1L)
    .ini$prior[.w] <- "dnorm(0, 0.1)"
    assign("iniDf", .ini, envir = u)
    om <- u$omega
    g <- .numGrad(
      function(v) {
        om2 <- om
        om2["eta.cl", "eta.v"] <- v
        om2["eta.v", "eta.cl"] <- v
        rxPriorLogDensity(u, omega = om2)$value
      },
      om["eta.cl", "eta.v"]
    )
    r <- rxPriorLogDensity(u, omega = om)
    ## a caller that moves the symmetric pair TOGETHER sums both cells
    ## (R/priorDensity.R's own documented gradOmega convention)
    expect_equal(unname(r$gradOmega["eta.cl", "eta.v"] + r$gradOmega["eta.v", "eta.cl"]), unname(g), tolerance = 1e-6)
  })

  test_that("a whole-block invWishart() prior is unaffected by the off-diagonal relaxation", {
    skipIfOldLotri()
    u <- .withPrior(.base(), c("eta.cl", "eta.v"), "invWishart(20)")
    r <- rxPriorLogDensity(u, omega = u$omega)
    expect_true(is.finite(r$value))
  })

  test_that("an off-diagonal row referencing a non-existent eta index is refused, not read out of bounds", {
    # .rxPriorKeyIndex() is the one place that can safely error (the C
    # kernel's termValue()/addGrad() cannot -- they run inside an
    # OpenMP-parallel region with no R call of any kind); this is the
    # regression test for that guard. Only reachable via a hand-edited or
    # piped iniDf, same as the "off-diagonal ... refused" test elsewhere in
    # this file.
    skipIfOldLotri()
    u <- rxUiDecompress(.base())
    .ini <- u$iniDf
    .w <- which(.ini$neta1 == 2L & .ini$neta2 == 1L)
    .ini$neta2[.w] <- 99L # no diagonal row has neta1 == 99
    .ini$prior[.w] <- "dnorm(0, 1)"
    assign("iniDf", .ini, envir = u)
    expect_error(rxPriorLogDensity(u, omega = u$omega), "no corresponding diagonal")
  })

  test_that("prior simulation (usePrior=TRUE) refuses an off-diagonal covariance prior with a clear message", {
    skipIfOldLotri()
    u <- rxode2(function() {
      ini({
        tka <- 0.45; tcl <- 1; tv <- 3.45
        eta.cl + eta.v ~ c(0.3, 0.05, 0.2)
        add.sd <- 0.7
        prior(eta.cl, eta.v) ~ dnorm(0, 0.1)
      })
      model({
        ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v)
        linCmt() ~ add(add.sd)
      })
    })
    expect_error(
      rxSolve(u, events = data.frame(id = 1, time = 0, amt = 0, dv = 0), nSub = 2, usePrior = TRUE),
      "off-diagonal"
    )
  })

  test_that("an unsupported distribution is a clear error, not a silent wrong value", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "wiener(1, 0.1, 0.5, 0.2)")
    expect_error(rxPriorLogDensity(u), "not yet evaluated")
  })

  ## lotri's univariate continuous families (nlmixr2/rxode2#1387): each is
  ## checked against an independent R density and a central difference
  .uniCases <- list(
    list("dbeta(2, 3)", 0.3, function(x) dbeta(x, 2, 3, log = TRUE)),
    list("dgamma(2, 1.5)", 0.7, function(x) dgamma(x, 2, 1.5, log = TRUE)),
    list("dlnorm(0.2, 0.8)", 1.3, function(x) dlnorm(x, 0.2, 0.8, log = TRUE)),
    list("dexp(2)", 0.4, function(x) dexp(x, 2, log = TRUE)),
    list("dunif(0, 2)", 0.4, function(x) dunif(x, 0, 2, log = TRUE)),
    list("dweibull(2, 1.3)", 0.9, function(x) dweibull(x, 2, 1.3, log = TRUE)),
    list("dlogis(0.2, 1.1)", 0.9, function(x) dlogis(x, 0.2, 1.1, log = TRUE)),
    list("studentT(3, 0.5, 2)", 1.7, function(x) dt((x - 0.5) / 2, 3, log = TRUE) - log(2)),
    list("dchisq(3)", 1.7, function(x) dchisq(x, 3, log = TRUE)),
    list("invChiSquare(3)", 1.7, function(x) dgamma(1 / x, 1.5, 0.5, log = TRUE) - 2 * log(x)),
    list("scaledInvChiSquare(3, 0.7)", 1.7, function(x) dgamma(1 / x, 1.5, 3 * 0.49 / 2, log = TRUE) - 2 * log(x)),
    list("invGamma(2, 1.2)", 1.7, function(x) dgamma(1 / x, 2, 1.2, log = TRUE) - 2 * log(x)),
    list("frechet(2, 1.2)", 1.7, function(x) log(2 / 1.2) - 3 * log(x / 1.2) - (x / 1.2)^-2),
    list("rayleigh(1.2)", 1.7, function(x) log(x / 1.44) - x^2 / (2 * 1.44)),
    list("pareto(0.5, 2)", 1.7, function(x) log(2 * 0.5^2) - 3 * log(x)),
    list("paretoType2(0.1, 1.5, 2)", 1.7, function(x) log(2 / 1.5) - 3 * log1p((x - 0.1) / 1.5)),
    list("betaProportion(0.3, 5)", 0.4, function(x) dbeta(x, 1.5, 3.5, log = TRUE)),
    list("doubleExponential(0.2, 1.1)", 0.9, function(x) -log(2.2) - abs(x - 0.2) / 1.1),
    list("gumbel(0.2, 1.1)", 0.9, function(x) {
      z <- (x - 0.2) / 1.1
      -log(1.1) - z - exp(-z)
    }),
    list("skewDoubleExponential(0.2, 1.1, 0.3)", 0.9, function(x) log(2 * 0.3 * 0.7 / 1.1) - 2 * 0.3 * (x - 0.2) / 1.1),
    list("skewDoubleExponential(0.2, 1.1, 0.3)", -0.9, function(x) {
      log(2 * 0.3 * 0.7 / 1.1) - 2 * 0.7 * (0.2 - x) / 1.1
    }),
    list("expModNormal(0.2, 1.1, 0.8)", 0.9, function(x) {
      log(0.8) +
        0.8 * (0.2 + 0.5 * 0.8 * 1.21 - x) +
        pnorm((0.2 + 0.8 * 1.21 - x) / 1.1, lower.tail = FALSE, log.p = TRUE)
    }),
    ## deep in the tail, where erfc() itself underflows
    list("expModNormal(0.2, 1.1, 0.8)", -60, function(x) {
      log(0.8) +
        0.8 * (0.2 + 0.5 * 0.8 * 1.21 - x) +
        pnorm((0.2 + 0.8 * 1.21 - x) / 1.1, lower.tail = FALSE, log.p = TRUE)
    }),
    list("skewNormal(0.2, 1.1, 2)", 0.9, function(x) {
      z <- (x - 0.2) / 1.1
      log(2) + dnorm(z, log = TRUE) - log(1.1) + pnorm(2 * z, log.p = TRUE)
    }),
    list("skewNormal(0.2, 1.1, 2)", -8, function(x) {
      z <- (x - 0.2) / 1.1
      log(2) + dnorm(z, log = TRUE) - log(1.1) + pnorm(2 * z, log.p = TRUE)
    }),
    list("vonMises(0.2, 1.1)", 0.9, function(x) 1.1 * cos(x - 0.2) - log(2 * pi * besselI(1.1, 0)))
  )

  for (.case in .uniCases) {
    local({
      .prior <- .case[[1]]
      .x <- .case[[2]]
      .ref <- .case[[3]]
      test_that(paste0(.prior, " at ", .x, " matches its R density and numeric gradient"), {
        skipIfOldLotri()
        u <- .withPrior(.base(), "tka", .prior)
        r <- rxPriorLogDensity(u, theta = c(tka = .x))
        expect_equal(r$value, .ref(.x), tolerance = 1e-10)
        g <- .numGrad(function(x) rxPriorLogDensity(u, theta = c(tka = x))$value, .x)
        expect_equal(unname(r$gradTheta["tka"]), g, tolerance = 1e-6)
      })
    })
  }

  test_that("every univariate family in the issue builds a spec through real ini() syntax", {
    skipIfOldLotri()
    for (.prior in c(
      "dbeta(2, 2)",
      "dgamma(2, 1)",
      "dlnorm(0, 1)",
      "dexp(1)",
      "dunif(0, 1)",
      "dweibull(2, 1)",
      "dlogis(0, 1)",
      "studentT(3, 0, 1)"
    )) {
      f <- eval(str2lang(sprintf(
        "function() { ini({ p1 <- 0.5; prior(p1) ~ %s }); model({ a <- p1 }) }",
        .prior
      )))
      u <- suppressMessages(rxode2(f))
      expect_true(inherits(rxPriorBuildSpec(u), "externalptr"), info = .prior)
      expect_true(is.finite(rxPriorLogDensity(u, theta = c(p1 = 0.5))$value), info = .prior)
    }
  })

  test_that("a univariate family is truncated to the parameter's own bounds", {
    skipIfOldLotri()
    ## add.sd's lower bound 0 is gamma's own support edge: no correction
    u <- .withPrior(.base(), "add.sd", "dgamma(2, 1.5)")
    expect_equal(rxPriorLogDensity(u, theta = c(add.sd = 0.7))$value, dgamma(0.7, 2, 1.5, log = TRUE))
    ## a half-logistic / half-t on a positive parameter
    u <- .withPrior(.base(), "add.sd", "dlogis(0.2, 1.1)")
    expect_equal(
      rxPriorLogDensity(u, theta = c(add.sd = 0.9))$value,
      dlogis(0.9, 0.2, 1.1, log = TRUE) - log(plogis(0, 0.2, 1.1, lower.tail = FALSE))
    )
    u <- .withPrior(.base(), "add.sd", "studentT(3, 0, 2)")
    expect_equal(
      rxPriorLogDensity(u, theta = c(add.sd = 0.9))$value,
      dt(0.45, 3, log = TRUE) - log(2) - log(0.5)
    )
    ## a skew normal has no closed-form CDF; its truncation mass is integrated
    u <- .withPrior(.base(), "add.sd", "skewNormal(0.2, 1.1, 2)")
    .d <- function(x) 2 * dnorm((x - 0.2) / 1.1) / 1.1 * pnorm(2 * (x - 0.2) / 1.1)
    expect_equal(
      rxPriorLogDensity(u, theta = c(add.sd = 0.9))$value,
      log(.d(0.9)) - log(integrate(.d, 0, Inf)$value),
      tolerance = 1e-7
    )
    ## two finite bounds cutting a gamma on both sides
    u <- .withPrior(.base(), "add.sd", "dgamma(2, 1.5)")
    .ini <- u$iniDf
    .ini$lower[.ini$name == "add.sd"] <- 0.2
    .ini$upper[.ini$name == "add.sd"] <- 3
    assign("iniDf", .ini, envir = u)
    r <- rxPriorLogDensity(u, theta = c(add.sd = 0.7))
    expect_equal(r$value, dgamma(0.7, 2, 1.5, log = TRUE) - log(pgamma(3, 2, 1.5) - pgamma(0.2, 2, 1.5)))
    g <- .numGrad(function(x) rxPriorLogDensity(u, theta = c(add.sd = x))$value, 0.7)
    expect_equal(unname(r$gradTheta["add.sd"]), g, tolerance = 1e-6)
  })

  test_that("bounds that leave no mass under a univariate prior are refused", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "add.sd", "dunif(-2, -1)")
    expect_error(rxPriorLogDensity(u, theta = c(add.sd = 0.5)), "no probability mass")
  })

  test_that("outside its support a univariate prior is -Inf with no gradient", {
    skipIfOldLotri()
    for (.prior in c("dgamma(2, 1)", "dlnorm(0, 1)", "dbeta(2, 2)", "dunif(0, 1)", "pareto(0.5, 2)")) {
      u <- .withPrior(.base(), "tka", .prior)
      r <- rxPriorLogDensity(u, theta = c(tka = -0.5))
      expect_equal(r$value, -Inf, info = .prior)
      expect_equal(unname(r$gradTheta["tka"]), 0, info = .prior)
    }
  })

  test_that("a univariate family on an omega diagonal element uses the raw variance", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "eta.ka", "invGamma(2, 1.2)")
    om <- u$omega
    om["eta.ka", "eta.ka"] <- 0.8
    r <- rxPriorLogDensity(u, omega = om)
    expect_equal(r$value, dgamma(1 / 0.8, 2, 1.2, log = TRUE) - 2 * log(0.8))
    g <- .numGrad(
      function(x) {
        om2 <- om
        om2["eta.ka", "eta.ka"] <- x
        rxPriorLogDensity(u, omega = om2)$value
      },
      0.8
    )
    expect_equal(r$gradOmega["eta.ka", "eta.ka"], g, tolerance = 1e-6)
    expect_equal(sum(abs(r$gradOmega)) - abs(r$gradOmega["eta.ka", "eta.ka"]), 0)
  })

  test_that("univariate families combine with normal priors in one spec", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "dgamma(2, 1.5)")
    u <- .withPrior(u, "tcl", "dnorm(0, 10)")
    u <- .withPrior(u, "tv", "studentT(3, 3, 1)")
    r <- rxPriorLogDensity(u, theta = c(tka = 0.7, tcl = 1.1, tv = 3.2))
    expect_equal(
      r$value,
      dgamma(0.7, 2, 1.5, log = TRUE) + dnorm(1.1, 0, 10, log = TRUE) + dt(0.2, 3, log = TRUE)
    )
    expect_equal(names(r$gradTheta), c("tka", "tcl", "tv"))
  })

  test_that("invalid univariate hyperparameters are refused when the spec is built", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "dgamma(-1, 1)")
    expect_error(rxPriorBuildSpec(u), "'shape' must be positive")
    u <- .withPrior(.base(), "tka", "dunif(2, 1)")
    expect_error(rxPriorBuildSpec(u), "'min' must be less than 'max'")
    u <- .withPrior(.base(), "tka", "betaProportion(1.5, 2)")
    expect_error(rxPriorBuildSpec(u), "'mu' must be in")
  })

  test_that("a von Mises prior with one finite bound is refused", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "add.sd", "vonMises(0, 1)")
    expect_error(rxPriorBuildSpec(u), "von Mises")
  })

  test_that("non-normal univariate families are refused under nwpri and tnpri", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "dgamma(2, 1)")
    expect_error(rxPriorBuildSpec(u, method = "nwpri"), "NWPRI")
    expect_error(rxPriorBuildSpec(u, method = "tnpri"), "TNPRI")
  })

  test_that("an explicit invWishart scale is used in place of the block (#2847)", {
    skipIfOldLotri()
    .blk <- c("eta.cl", "eta.v")
    .base <- .base()
    .om <- .base$omega
    .om["eta.ka", "eta.ka"] <- 0.8
    .om[.blk, .blk] <- c(0.35, 0.02, 0.02, 0.12)
    ## the same model after a fit has updated its omega estimates
    .fit <- suppressMessages(ini(.base, eta.cl + eta.v ~ c(0.5, 0.05, 0.2), eta.ka ~ 0.1))

    .same <- function(name, prior, plain, method) {
      .ref <- rxPriorLogDensity(.withPrior(.base, name, plain), omega = .om, method = method)
      expect_equal(rxPriorLogDensity(.withPrior(.base, name, prior), omega = .om, method = method), .ref)
      expect_equal(rxPriorLogDensity(.withPrior(.fit, name, prior), omega = .om, method = method), .ref)
      ## without the scale the prior does follow the estimates
      .moved <- rxPriorLogDensity(.withPrior(.fit, name, plain), omega = .om, method = method)
      expect_false(isTRUE(all.equal(.moved$value, .ref$value)))
    }
    for (.method in c("general", "nwpri")) {
      .same("eta.ka", "invWishart(4, 0.6)", "invWishart(4)", .method)
      .same("eta.ka", "invWishart(4, lotri(eta.ka ~ 0.6))", "invWishart(4)", .method)
      for (.scale in c(
        "matrix(c(0.3, 0.01, 0.01, 0.1), 2)",
        "lotri(eta.cl + eta.v ~ c(0.3, 0.01, 0.1))",
        ## a named scale is matched by name, not by position
        "lotri(eta.v + eta.cl ~ c(0.1, 0.01, 0.3))"
      )) {
        .same("eta.cl", paste0("invWishart(20, ", .scale, ")"), "invWishart(20)", .method)
      }
    }
  })

  test_that("an explicit invWishart scale that does not fit the block is refused", {
    skipIfOldLotri()
    .base <- .base()
    .err <- function(scale, msg) {
      .u <- .withPrior(.base, "eta.cl", paste0("invWishart(20, ", scale, ")"))
      expect_error(rxPriorBuildSpec(.u), msg)
      expect_error(rxPriorBuildSpec(.u, method = "nwpri"), msg)
    }
    .err("0.3", "1x1, but the omega block is 2x2")
    .err("diag(3)", "3x3, but the omega block is 2x2")
    .err("c(0.3, 0.01, 0.1)", "has to be a number, a matrix")
    .err("notDefined", "has to be a number, a matrix")
    .err("matrix(c(1, 2, 2, 1), 2)", "positive definite")
    .err("matrix(c(1, 0.1, 0.2, 1), 2)", "positive definite")
    .err("matrix(c(1, NA, NA, 1), 2)", "positive definite")
    .err("lotri(eta.cl + eta.ka ~ c(0.3, 0.01, 0.1))", "names of the scale matrix")
  })

  test_that("a missing theta value for a prior-carrying parameter is an error", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "dnorm(0, 10)")
    expect_error(rxPriorLogDensity(u), "tka")
  })

  test_that("a missing omega for an omega-carrying prior is an error", {
    skipIfOldLotri()
    u <- .withPrior(.base(), c("eta.cl", "eta.v"), "invWishart(200)")
    expect_error(rxPriorLogDensity(u), "omega")
  })

  test_that("a partial omega covering only the referenced block is refused, not truncated", {
    skipIfOldLotri()
    ## the C kernel addresses omega positionally, by the model's own eta
    ## numbering -- a submatrix missing the other etas cannot be reindexed
    ## into that numbering, so this has to be a clear (loud) error rather
    ## than silently reading the wrong entries
    u <- .withPrior(.base(), c("eta.cl", "eta.v"), "invWishart(200)")
    .om <- u$omega
    .partial <- .om[c("eta.cl", "eta.v"), c("eta.cl", "eta.v")]
    expect_error(rxPriorLogDensity(u, omega = .partial))
  })

  ## method="nwpri": NONMEM7 Technical Guide eq. 1.157/1.159/1.170 (its own
  ## $PRIOR NWPRI omega parameterization), verified against hand-derived
  ## closed forms and central-difference numeric gradients, not just
  ## internal consistency with the "general" method's textbook formula --
  ## the two are genuinely different densities (see rxode2prior.h).

  test_that("nwpri 1x1 omega block matches NONMEM's closed form and its numeric gradient", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "eta.ka", "invWishart(4)")
    om <- u$omega
    om["eta.ka", "eta.ka"] <- 0.8
    r <- rxPriorLogDensity(u, omega = om, method = "nwpri")

    rho <- 4
    Psi <- 0.6
    Omega <- 0.8
    n <- 1
    d_W <- rho + n + 1
    expected <- -0.5 * (rho * (Psi / Omega) + rho * log(Omega) - d_W * log(Psi) - d_W * n * log(rho))
    expect_equal(r$value, expected, tolerance = 1e-10)

    g <- .numGrad(
      function(v) {
        om2 <- om
        om2["eta.ka", "eta.ka"] <- v
        rxPriorLogDensity(u, omega = om2, method = "nwpri")$value
      },
      0.8
    )
    expect_equal(unname(r$gradOmega["eta.ka", "eta.ka"]), g, tolerance = 1e-6)
  })

  test_that("nwpri 2x2 omega block matches its numeric gradient", {
    skipIfOldLotri()
    u <- .withPrior(.base(), c("eta.cl", "eta.v"), "invWishart(200)")
    om <- u$omega
    om["eta.cl", "eta.cl"] <- 0.35
    om["eta.v", "eta.v"] <- 0.12
    om["eta.cl", "eta.v"] <- om["eta.v", "eta.cl"] <- 0.02
    r <- rxPriorLogDensity(u, omega = om, method = "nwpri")

    f <- function(cl, v, cv) {
      m <- om
      m["eta.cl", "eta.cl"] <- cl
      m["eta.v", "eta.v"] <- v
      m["eta.cl", "eta.v"] <- m["eta.v", "eta.cl"] <- cv
      rxPriorLogDensity(u, omega = m, method = "nwpri")$value
    }
    eps <- 1e-6
    g_cl <- (f(0.35 + eps, 0.12, 0.02) - f(0.35 - eps, 0.12, 0.02)) / (2 * eps)
    g_v <- (f(0.35, 0.12 + eps, 0.02) - f(0.35, 0.12 - eps, 0.02)) / (2 * eps)
    g_cv <- (f(0.35, 0.12, 0.02 + eps) - f(0.35, 0.12, 0.02 - eps)) / (2 * eps)
    expect_equal(unname(r$gradOmega["eta.cl", "eta.cl"]), g_cl, tolerance = 1e-4)
    expect_equal(unname(r$gradOmega["eta.v", "eta.v"]), g_v, tolerance = 1e-4)
    expect_equal(unname(2 * r$gradOmega["eta.cl", "eta.v"]), g_cv, tolerance = 1e-4)
  })

  test_that("nwpri and general give genuinely different omega values", {
    skipIfOldLotri()
    ## a real cross-check, not just "the code ran": if these ever matched
    ## exactly, the nwpri path would silently be computing the textbook
    ## formula instead of NONMEM's
    u <- .withPrior(.base(), "eta.ka", "invWishart(4)")
    om <- u$omega
    om["eta.ka", "eta.ka"] <- 0.8
    rGeneral <- rxPriorLogDensity(u, omega = om, method = "general")
    rNwpri <- rxPriorLogDensity(u, omega = om, method = "nwpri")
    expect_false(isTRUE(all.equal(rGeneral$value, rNwpri$value)))
    expect_false(isTRUE(all.equal(
      unname(rGeneral$gradOmega["eta.ka", "eta.ka"]),
      unname(rNwpri$gradOmega["eta.ka", "eta.ka"])
    )))
  })

  test_that("a Cauchy prior is refused under method=\"nwpri\"", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "add.sd", "dcauchy(0, 5)")
    expect_error(rxPriorLogDensity(u, theta = c(add.sd = 0.5), method = "nwpri"), "NWPRI")
    ## the same model still works under the default "general" method
    expect_error(rxPriorLogDensity(u, theta = c(add.sd = 0.5)), NA)
  })

  test_that("nwpri theta prior reuses the same multivariate-normal math as general", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "dnorm(0, 10)")
    rGeneral <- rxPriorLogDensity(u, theta = c(tka = 0.3), method = "general")
    rNwpri <- rxPriorLogDensity(u, theta = c(tka = 0.3), method = "nwpri")
    expect_equal(rGeneral$value, rNwpri$value)
    expect_equal(rGeneral$gradTheta, rNwpri$gradTheta)
  })

  ## method="tnpri": the assumption Monolix's Bayesian estimation makes
  ## (all estimated parameters are jointly normal) and NONMEM's own $SIML
  ## TNPRI recipe applies to omega on the natural (raw) scale -- exactly
  ## like "general" already does for an om.<eta> member. There is no
  ## Cholesky decomposition anywhere in this kernel; chol(Omega^-1) is
  ## FOCEI's own internal affair (op_focei.cholOmegaInv), external to this
  ## kernel entirely. So "tnpri" builds the exact same terms as "general"
  ## for any om.<eta> reference, and differs only in which distributions
  ## it refuses.

  test_that(".rxPriorCovMatFromNames() matches lotri::lotri()'s own fill order for n>=3", {
    ## row-major and column-major lower-triangular fills coincide for n=2
    ## (both give (1,1),(2,1),(2,2)), so a 2x2-only check cannot tell them
    ## apart -- this compares directly against lotri::lotri()'s own output
    ## for n=3, where they diverge (an antigravity review pass found this
    ## fallback used column-major, silently misassembling from n=3 on)
    .rx <- loadNamespace("rxode2")
    .got <- .rx$`.rxPriorCovMatFromNames`(
      c("a", "b", "c"),
      "multiNormal(c(0,0,0), lotri(a + b + c ~ c(1, 2, 3, 4, 5, 6)))"
    )
    .truth <- unname(unclass(lotri::lotri(a + b + c ~ c(1, 2, 3, 4, 5, 6))))
    expect_equal(unname(.got), .truth)
  })

  test_that("tnpri on a single omega diagonal is identical to general (raw omega scale)", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "eta.ka", "dnorm(0.6, 0.1)")
    om <- u$omega
    om["eta.ka", "eta.ka"] <- 0.55
    rGeneral <- rxPriorLogDensity(u, omega = om, method = "general")
    rTnpri <- rxPriorLogDensity(u, omega = om, method = "tnpri")
    expect_identical(rGeneral$value, rTnpri$value)
    expect_identical(rGeneral$gradOmega, rTnpri$gradOmega)
    ## and matches dnorm() directly, on the raw omega value -- confirming
    ## it is NOT evaluated on any Cholesky-transformed quantity
    expect_equal(rTnpri$value, dnorm(0.55, 0.6, 0.1, log = TRUE))
  })

  test_that("tnpri on a joint theta+omega block is identical to general", {
    skipIfOldLotri()
    u <- rxUiDecompress(rxode2(function() {
      ini({
        tka <- 0.45; tcl <- 1; tv <- 3.45
        eta.ka ~ 0.6
        add.sd <- 0.7
        tcl + om.eta.ka ~ c(0.02, 0.005, 0.03)
      })
      model({
        ka <- exp(tka + eta.ka); cl <- exp(tcl); v <- exp(tv)
        linCmt() ~ add(add.sd)
      })
    }))
    om <- u$omega
    om["eta.ka", "eta.ka"] <- 0.55
    rGeneral <- rxPriorLogDensity(u, theta = c(tcl = 1.2), omega = om, method = "general")
    rTnpri <- rxPriorLogDensity(u, theta = c(tcl = 1.2), omega = om, method = "tnpri")
    expect_identical(rGeneral$value, rTnpri$value)
    expect_identical(rGeneral$gradTheta, rTnpri$gradTheta)
    expect_identical(rGeneral$gradOmega, rTnpri$gradOmega)
  })

  test_that("tnpri on a joint multi-om.<eta> block (no theta anchor) is identical to general", {
    skipIfOldLotri()
    u <- rxUiDecompress(rxode2(function() {
      ini({
        tka <- 0.45; tcl <- 1; tv <- 3.45
        eta.cl + eta.v ~ c(0.30, 0.02, 0.10)
        eta.ka ~ 0.6
        add.sd <- 0.7
        om.eta.cl + om.eta.v ~ c(0.9, 0.005, 0.7)
      })
      model({
        ka <- exp(tka + eta.ka); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v)
        linCmt() ~ add(add.sd)
      })
    }))
    om <- u$omega
    om["eta.cl", "eta.cl"] <- 0.35
    om["eta.v", "eta.v"] <- 0.12
    om["eta.cl", "eta.v"] <- om["eta.v", "eta.cl"] <- 0.03
    rGeneral <- rxPriorLogDensity(u, omega = om, method = "general")
    rTnpri <- rxPriorLogDensity(u, omega = om, method = "tnpri")
    expect_identical(rGeneral$value, rTnpri$value)
    expect_identical(rGeneral$gradOmega, rTnpri$gradOmega)
  })

  test_that("tnpri theta-only prior reuses the same multivariate-normal math as general", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "dnorm(0, 10)")
    rGeneral <- rxPriorLogDensity(u, theta = c(tka = 0.3), method = "general")
    rTnpri <- rxPriorLogDensity(u, theta = c(tka = 0.3), method = "tnpri")
    expect_equal(rGeneral$value, rTnpri$value)
    expect_equal(rGeneral$gradTheta, rTnpri$gradTheta)
  })

  test_that("a Cauchy prior is refused under method=\"tnpri\"", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "add.sd", "dcauchy(0, 5)")
    expect_error(rxPriorLogDensity(u, theta = c(add.sd = 0.5), method = "tnpri"), "TNPRI")
  })

  test_that("invWishart() is refused under method=\"tnpri\"", {
    skipIfOldLotri()
    u <- .withPrior(.base(), c("eta.cl", "eta.v"), "invWishart(200)")
    om <- u$omega
    expect_error(rxPriorLogDensity(u, omega = om, method = "tnpri"), "TNPRI method")
  })

  test_that("rxPriorBuildSpec() returns a reusable external pointer", {
    skipIfOldLotri()
    u <- .withPrior(.base(), "tka", "dnorm(0, 10)")
    spec <- rxPriorBuildSpec(u)
    expect_true(inherits(spec, "externalptr"))
    ## the same spec can be reused for a different theta without rebuilding --
    ## exercised indirectly, since rxPriorLogDensity() rebuilds each call;
    ## this just confirms the pointer itself is usable more than once via
    ## the internal .Call it wraps
    r1 <- .Call(`_rxode2_rxPriorLogDensity`, spec, 0.1, matrix(numeric(0), 0, 0))
    r2 <- .Call(`_rxode2_rxPriorLogDensity`, spec, 0.5, matrix(numeric(0), 0, 0))
    expect_false(isTRUE(all.equal(r1[[1]], r2[[1]])))
  })

  ## A spec outliving unloadNamespace("rxode2") must be freeable without the
  ## DLL; only detectable where the DLL really unmaps (not Linux GCC builds).
  test_that("a prior spec can be freed after rxode2 is unloaded", {
    skip_on_cran()
    skipIfOldLotri()
    if (!is.null(asNamespace("rxode2")$.__DEVTOOLS__)) {
      skip("the child process loads the installed rxode2")
    }
    .script <- tempfile(fileext = ".R")
    on.exit(unlink(.script), add = TRUE)
    writeLines(
      c(
        sprintf(".libPaths(%s)", paste(deparse(.libPaths()), collapse = "")),
        "suppressMessages(library(rxode2))",
        "u <- rxUiDecompress(rxode2(function() {",
        "  ini({",
        "    tka <- 0.45",
        "    tcl <- 1",
        "    tv <- 3.45",
        "    eta.cl + eta.v ~ c(0.3, 0.01, 0.1)",
        "    eta.ka ~ 0.6",
        "    add.sd <- 0.7",
        "  })",
        "  model({",
        "    ka <- exp(tka + eta.ka)",
        "    cl <- exp(tcl + eta.cl)",
        "    v <- exp(tv + eta.v)",
        "    linCmt() ~ add(add.sd)",
        "  })",
        "}))",
        ".ini <- u$iniDf",
        ".ini$prior <- NA_character_",
        ".ini$prior[.ini$name == 'tka'] <- 'dnorm(0, 10)'",
        "assign('iniDf', .ini, envir = u)",
        "spec <- rxPriorBuildSpec(u)",
        "invisible(rxPriorLogDensity(u, theta = c(tka = 0.1, add.sd = 0.5)))",
        "unloadNamespace('rxode2')",
        "rm(spec)",
        "invisible(gc())",
        "cat('RXODE2-OK\\n')"
      ),
      .script
    )
    .out <- suppressWarnings(
      system2(
        file.path(R.home("bin"), "Rscript"),
        args = c("--vanilla", shQuote(.script)),
        stdout = TRUE,
        stderr = TRUE
      )
    )
    .status <- attr(.out, "status")
    .info <- paste(utils::tail(.out, 15), collapse = "\n")
    # a finalizer left in the unloaded DLL crashes at gc() or at exit
    expect_true(any(grepl("RXODE2-OK", .out, fixed = TRUE)), info = .info)
    expect_true(is.null(.status) || identical(as.integer(.status), 0L), info = .info)
  })

  ## rxPriorOmegaToCholOmegaInvGrad(): chain-rules a raw-omega-scale
  ## gradient into FOCEI's chol(Omega^-1) parameterization. Cross-checked
  ## against a central-difference numeric gradient of the *whole*
  ## U -> Omega(U) -> loss pipeline, not hand-verified algebra.

  .numGradCholOmegaInv <- function(omega, gradOmega, eps = 1e-6) {
    p <- nrow(omega)
    U <- chol(solve(omega))
    lossFromU <- function(Uu) sum(gradOmega * solve(t(Uu) %*% Uu))
    ret <- matrix(0, p, p)
    for (i in seq_len(p)) {
      for (j in i:p) {
        Up <- U
        Up[i, j] <- Up[i, j] + eps
        Um <- U
        Um[i, j] <- Um[i, j] - eps
        ret[i, j] <- (lossFromU(Up) - lossFromU(Um)) / (2 * eps)
      }
    }
    ret
  }

  test_that("rxPriorOmegaToCholOmegaInvGrad() matches its numeric gradient (2x2)", {
    omega <- lotri::lotri(eta.ka + eta.cl ~ c(0.15, 0.04, 0.2))
    gradOmega <- matrix(c(1.3, 0.2, 0.2, -0.7), 2, 2, dimnames = dimnames(omega))
    ret <- rxPriorOmegaToCholOmegaInvGrad(omega, gradOmega)
    num <- .numGradCholOmegaInv(unclass(omega), gradOmega)
    expect_equal(unname(ret), num, tolerance = 1e-5)
    expect_true(all(ret[lower.tri(ret)] == 0))
    expect_equal(dimnames(ret), dimnames(omega))
  })

  test_that("rxPriorOmegaToCholOmegaInvGrad() matches its numeric gradient (3x3)", {
    withr::with_seed(1099, {
      X <- matrix(rnorm(9), 3, 3)
      omega <- X %*% t(X) + diag(3) * 0.5
      G <- matrix(rnorm(9), 3, 3)
      G <- (G + t(G)) / 2
    })
    ret <- rxPriorOmegaToCholOmegaInvGrad(omega, G)
    num <- .numGradCholOmegaInv(omega, G)
    expect_equal(unname(ret), num, tolerance = 1e-5)
    expect_true(all(ret[lower.tri(ret)] == 0))
  })

  test_that("rxPriorOmegaToCholOmegaInvGrad() matches its numeric gradient (1x1)", {
    omega <- matrix(2)
    gradOmega <- matrix(0.5)
    ret <- rxPriorOmegaToCholOmegaInvGrad(omega, gradOmega)
    num <- .numGradCholOmegaInv(omega, gradOmega)
    expect_equal(unname(ret), num, tolerance = 1e-5)
  })

  test_that("rxPriorOmegaToCholOmegaInvGrad() symmetrizes an asymmetric gradOmega entrywise", {
    ## Omega(U) is symmetric by construction, so only gradOmega's symmetric
    ## part has any effect -- an asymmetric entrywise gradOmega (as
    ## rxPriorLogDensity()'s own gradOmega convention permits in general)
    ## must still match the numeric gradient of the U -> Omega(U) pipeline,
    ## not just the symmetrized-on-entry case already covered above.
    omega <- matrix(c(2, 1, 1, 2), 2, 2)
    gradOmega <- matrix(c(1, 2, 0, 1), 2, 2)
    ret <- rxPriorOmegaToCholOmegaInvGrad(omega, gradOmega)
    num <- .numGradCholOmegaInv(omega, gradOmega)
    expect_equal(unname(ret), num, tolerance = 1e-5)
  })

  test_that("rxPriorOmegaToCholOmegaInvGrad() returns NULL for a non-positive-definite omega", {
    badOmega <- matrix(c(1, 2, 2, 1), 2, 2)
    gradOmega <- matrix(1, 2, 2)
    expect_null(rxPriorOmegaToCholOmegaInvGrad(badOmega, gradOmega))
  })

  test_that("rxPriorOmegaToCholOmegaInvGrad() refuses mismatched dimensions", {
    omega <- diag(2)
    gradOmega <- matrix(1, 3, 3)
    expect_error(rxPriorOmegaToCholOmegaInvGrad(omega, gradOmega))
  })
})
