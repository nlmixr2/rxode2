# Second-order linCmt() sensitivities (rxode2lincmt#17): the derivative table
# turns second derivatives of linCmtB() first-order reads into the Hessian
# reads which1 = -20 (amounts) / -21 (concentration), the parser asks the
# solve to keep them (ndiff bit 128), and the solved values match central
# differences of the model's own first-order sensitivities.
rxTest({
  skip_on_cran()

  .hessCheck <- function(txt, theta, etas, ev, eta0) {
    m <- rxode2(txt)
    expect_true(bitwAnd(rxModelVars(m)$flags[["ndiff"]], 128L) != 0L)
    .solve <- function(eta) {
      as.data.frame(rxSolve(m, c(theta, setNames(eta, etas)), ev, returnType = "data.frame"))
    }
    r0 <- .solve(eta0)
    for (a in seq_along(etas)) {
      for (b in a:length(etas)) {
        d <- 1e-5
        ep <- eta0
        ep[b] <- ep[b] + d
        em <- eta0
        em[b] <- em[b] - d
        g <- sprintf("g%d", a)
        fd <- (.solve(ep)[[g]] - .solve(em)[[g]]) / (2 * d)
        an <- r0[[sprintf("h%d%d", a, b)]]
        expect_false(anyNA(an))
        expect_lt(max(abs(an - fd)) / max(abs(fd)), 1e-6)
      }
    }
  }

  obs <- seq(0.5, 48, by = 1.5)

  test_that("second-order linCmt() sensitivities: 1-cmt IV infusion, multiple doses", {
    pk <- c("cl <- exp(tcl + eta.cl)", "v <- exp(tv + eta.v)")
    txt <- .hessModel(pk, "cp <- linCmt(cl, v)", c("eta.cl", "eta.v"))
    expect_true(grepl(",-20,", txt, fixed = TRUE))
    ev <- et(et(amt = 100, rate = 50, cmt = "central", ii = 12, addl = 2), obs)
    .hessCheck(txt, c(tcl = log(2), tv = log(20)), c("eta.cl", "eta.v"), ev, c(0.1, -0.2))
  })

  test_that("second-order linCmt() sensitivities: 2-cmt oral, steady state", {
    pk <- c(
      "cl <- exp(tcl + eta.cl)",
      "v <- exp(tv + eta.v)",
      "q <- exp(tq)",
      "v2 <- exp(tv2)",
      "ka <- exp(tka + eta.ka)"
    )
    etas <- c("eta.cl", "eta.v", "eta.ka")
    txt <- .hessModel(pk, "cp <- linCmt(cl, v, q, v2, ka)", etas)
    ev <- et(et(amt = 100, cmt = "depot", ii = 12, addl = 2, ss = 1), obs)
    theta <- c(tcl = log(2), tv = log(20), tq = log(4), tv2 = log(40), tka = log(0.8))
    .hessCheck(txt, theta, etas, ev, c(0.1, -0.2, 0.15))
  })

  test_that("the chained rxFromSE() derivative keeps linCmt() curvature", {
    # the path nlmixr2est's exact inner Hessian takes: before, the cross term
    # silently lost its curvature and the diagonal was refused
    base <- rxode2("cl <- exp(THETA[1] + ETA[1])\nv <- exp(THETA[2] + ETA[2])\ncp <- linCmt(cl, v)")
    s <- rxS(base, promoteLinSens = TRUE)
    cp <- get("cp", envir = s)
    for (pr in list(c("ETA_1_", "ETA_1_"), c("ETA_1_", "ETA_2_"), c("ETA_2_", "ETA_2_"))) {
      .chr <- as.character(symengine::D(symengine::D(cp, symengine::S(pr[1])), symengine::S(pr[2])))
      out <- rxFromSE(.chr)
      expect_true(grepl(",-20,", out, fixed = TRUE))
      # no raw sensitivity-column read survives: they come back as states
      expect_false(grepl("linCmtB\\([^)]*,[1-9][0-9]*,-2,", out))
    }
  })

  test_that("second-order linCmt() sensitivities with a modeled bioavailability", {
    # F scales the dose amount, which carries no dependence on the PK
    # parameters, so their curvature is exact with f() in the model (the
    # derivative in F's own random effect is the eta-space carry's jump)
    pk <- c("cl <- exp(tcl + eta.cl)", "v <- exp(tv + eta.v)", "ka <- exp(tka)", "fd <- 0.8")
    txt <- .hessModel(pk, "cp <- linCmt(cl, v, ka)", c("eta.cl", "eta.v"))
    txt <- paste0(txt, "\nf(depot) <- fd")
    ev <- et(et(amt = 100, cmt = "depot", ii = 12, addl = 1), obs)
    .hessCheck(txt, c(tcl = log(2), tv = log(20), tka = log(0.8)), c("eta.cl", "eta.v"), ev, c(0.1, -0.2))
  })

  test_that("Hessian reads are NA once the parameters change between records", {
    # a time-varying covariate moves cl mid-profile: the quadratic carry is an
    # expansion around one parameter vector, so the change is not followed
    pk <- c("cl <- exp(tcl + eta.cl) * (1 + 0.5 * wt)", "v <- exp(tv + eta.v)")
    txt <- .hessModel(pk, "cp <- linCmt(cl, v)", c("eta.cl", "eta.v"))
    m <- rxode2(txt)
    d <- data.frame(
      id = 1,
      time = c(0, 1, 2, 6, 8, 10),
      amt = c(100, 0, 0, 0, 0, 0),
      evid = c(1, 0, 0, 0, 0, 0),
      cmt = "central",
      wt = c(0, 0, 0, 1, 1, 1)
    )
    p <- c(tcl = log(2), tv = log(20), eta.cl = 0, eta.v = 0)
    r <- as.data.frame(rxSolve(m, p, d, covsInterpolation = "locf"))
    expect_false(anyNA(r$h11[r$time < 6]))
    expect_true(all(is.na(r$h11[r$time > 6])))
  })
})
