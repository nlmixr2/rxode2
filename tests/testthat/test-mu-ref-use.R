test_that("muRefUse reports sharing information next to the mu-reference frames", {
  .mk <- function(f) suppressMessages(rxode2::rxode2(f))

  .u <- .mk(function() {
    ini({
      tcl <- 1
      tv <- 3
      wt <- 0.1
      eta.cl ~ 0.1
      eta.v ~ 0.1
      add.sd <- 1
    })
    model({
      cl <- exp(tcl + eta.cl + wt * WT)
      v <- exp(tv + eta.v)
      q <- 2 * tv
      d/dt(c) <- -cl / v * c - q * c
      c ~ add(add.sd)
    })
  })
  .r <- .u$muRefUse
  expect_equal(.r$pairs$theta, c("tcl", "tv"))
  expect_equal(.r$pairs$nEtaOnTheta, c(1L, 1L))
  expect_equal(.r$pairs$thetaUses, c(1L, 2L))
  expect_equal(.r$pairs$etaUses, c(1L, 1L))
  expect_equal(.r$cov$coefFixed, FALSE)
  expect_equal(.r$cov$coefUses, 1L)

  # a fixed coefficient is flagged
  .u <- .mk(function() {
    ini({
      tcl <- 1
      wt <- fix(0.1)
      eta.cl ~ 0.1
      add.sd <- 1
    })
    model({
      cl <- exp(tcl + eta.cl + wt * WT)
      d/dt(c) <- -cl * c
      c ~ add(add.sd)
    })
  })
  expect_true(.u$muRefUse$cov$coefFixed)

  # two etas on one theta are visible in nEtaOnTheta
  .u <- .mk(function() {
    ini({
      tcl <- 1
      eta.cl ~ 0.1
      eta.v ~ 0.1
      add.sd <- 1
    })
    model({
      cl <- exp(tcl + eta.cl)
      v <- exp(tcl + eta.v)
      d/dt(c) <- -cl / v * c
      c ~ add(add.sd)
    })
  })
  expect_equal(.u$muRefUse$pairs$nEtaOnTheta, c(2L, 2L))

  # an eta used in two parameters is not mu-referenced, so no pair
  .u <- .mk(function() {
    ini({
      tcl <- 1
      eta.cl ~ 0.1
      add.sd <- 1
    })
    model({
      cl <- exp(tcl + eta.cl)
      v <- exp(3 + eta.cl)
      d/dt(c) <- -cl / v * c
      c ~ add(add.sd)
    })
  })
  expect_equal(nrow(.u$muRefUse$pairs), 0L)

  # a use in an error line counts; an if/else block counts in full
  .u <- .mk(function() {
    ini({
      tcl <- 1
      tv <- 3
      eta.cl ~ 0.1
      add.sd <- 1
    })
    model({
      cl <- exp(tcl + eta.cl)
      if (WT > 70) {
        v <- tv
      } else {
        v <- 2 * tv
      }
      d/dt(c) <- -cl / v * c
      c ~ add(add.sd) + prop(tcl)
    })
  })
  .r <- .u$muRefUse
  expect_equal(.r$pairs$theta, "tcl")
  expect_equal(.r$pairs$thetaUses, 2L)
  expect_equal(unname(.muRefNameUses(.u$lstExpr, "tv")), 2L)

  # no etas: zero-row frames that still carry the new columns
  .u <- .mk(function() {
    ini({
      tcl <- 1
      add.sd <- 1
    })
    model({
      cl <- exp(tcl)
      d/dt(c) <- -cl * c
      c ~ add(add.sd)
    })
  })
  .r <- .u$muRefUse
  expect_equal(nrow(.r$pairs), 0L)
  expect_true(all(c("nEtaOnTheta", "thetaUses", "etaUses") %in% names(.r$pairs)))
  expect_equal(nrow(.r$cov), 0L)
  expect_true(all(c("coefFixed", "coefUses") %in% names(.r$cov)))

  # unknown model lines count every name as shared (2)
  expect_equal(.muRefNameUses(NULL, c("a", "b")), c(a = 2L, b = 2L))
})
