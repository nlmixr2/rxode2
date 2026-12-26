rxTest({
  # linCmtSensType = "ADm": the same forward-mode differentiation with every
  # requested direction carried through ONE pass instead of one pass per
  # direction.  dualN reproduces the operation order of each stan/math/fwd
  # rule it replaces and drives the identical templated kernels, so the two
  # compute the same expression in the same association.  They are still
  # different template instantiations, and a compiler is free to contract
  # a*b+c into an FMA in one and not the other (gcc does on an FMA-capable
  # -march, clang does by default), so AD vs ADm is held to round-off, with
  # the observed distance reported.  Reverse mode ("ADr", an independent code
  # path) is the outer anchor.
  # largest absolute distance relative to the largest entry of y
  .relScaled <- function(x, y) max(abs(as.numeric(x) - as.numeric(y))) / max(abs(as.numeric(y)))
  # linCmtSensPhi = 0 by default here; the one kernel gives the same answer for any setting.
  .solve <- function(m, ncmt, oral0, ev, phi = 0L, ...) {
    rxSolve(m, params = .linCmtTestPars(ncmt, oral0), events = ev, returnType = "data.frame", linCmtSensPhi = phi, ...)
  }

  test_that("ADm agrees with AD to round-off on every config and direction count", {
    for (cfg in list(c(1L, 0L), c(1L, 1L), c(2L, 0L), c(2L, 1L), c(3L, 0L), c(3L, 1L))) {
      ncmt <- cfg[1]
      oral0 <- cfg[2]
      npars <- 2L * ncmt + oral0
      for (k in seq_len(npars)) {
        dirs <- seq_len(k) - 1L
        m <- .linCmtTestModel(ncmt, oral0, dirs)
        ev <- .linCmtTestEvDoseThenObs()
        ad <- .solve(m, ncmt, oral0, ev, linCmtSensType = "AD")
        invisible(.linCmtTestStats())
        adm <- .solve(m, ncmt, oral0, ev, linCmtSensType = "ADm")
        st <- .linCmtTestStats()
        expect_lt(.linCmtTestRelCols(adm, ad), 1e-10)
        expect_true(st[["dualRows"]] > 0L)
      }
    }
  })

  test_that("ADm matches reverse mode", {
    for (cfg in list(c(1L, 1L), c(2L, 1L), c(3L, 1L))) {
      ncmt <- cfg[1]
      oral0 <- cfg[2]
      m <- .linCmtTestModel(ncmt, oral0, 0:2)
      ev <- .linCmtTestEvDoseThenObs()
      ref <- .solve(m, ncmt, oral0, ev, linCmtSensType = "ADr")
      adm <- .solve(m, ncmt, oral0, ev, linCmtSensType = "ADm")
      expect_true(.linCmtTestRelDiff(adm, ref) < 1e-6)
    }
  })

  test_that("ADm shares the pass on steady-state rows too", {
    m <- .linCmtTestModel(2L, 0L, 0:2)
    ev <- .linCmtTestEvSs()
    ad <- .solve(m, 2L, 0L, ev, linCmtSensType = "AD")
    ref <- .solve(m, 2L, 0L, ev, linCmtSensType = "ADr")
    invisible(.linCmtTestStats())
    adm <- .solve(m, 2L, 0L, ev, linCmtSensType = "ADm")
    st <- .linCmtTestStats()
    expect_lt(.linCmtTestRelCols(adm, ad), 1e-10)
    expect_true(.linCmtTestRelDiff(adm, ref) < 1e-6)
    # the one kernel takes every row, steady-state rows included, with all directions in one pass
    expect_true(st[["dualRows"]] > 0L)
  })

  test_that("ADm agrees with AD under every transition-matrix route", {
    m <- .linCmtTestModel(3L, 1L, 0:6)
    ev <- .linCmtTestEvDoseThenObs()
    off <- .solve(m, 3L, 1L, ev, linCmtSensType = "ADm", phi = 0L)
    ad <- .solve(m, 3L, 1L, ev, linCmtSensType = "AD", phi = 0L)
    expect_lt(.linCmtTestRelCols(off, ad), 1e-10)
    for (phi in c(1L, 2L)) {
      on <- .solve(m, 3L, 1L, ev, linCmtSensType = "ADm", phi = phi)
      adPhi <- .solve(m, 3L, 1L, ev, linCmtSensType = "AD", phi = phi)
      if (phi == 2L) {
        # every row assembles in doubles, so the scalar type never runs
        expect_true(.linCmtTestSameBits(on, adPhi))
      } else {
        # rows without a reusable matrix fall back to the dual/fvar tail
        expect_lt(.linCmtTestRelCols(on, adPhi), 1e-10)
      }
      expect_true(.linCmtTestRelDiff(on, off) < 1e-9)
    }
  })

  test_that("ADm gives the same answer however many threads run it", {
    skip_if_not(rxCores() > 1L)
    m <- .linCmtTestModel(2L, 1L, 0:4)
    ev <- .linCmtTestEvDoseThenObs(nSub = 60L, nObs = 15L)
    s1 <- .solve(m, 2L, 1L, ev, linCmtSensType = "ADm", cores = 1L)
    s2 <- .solve(m, 2L, 1L, ev, linCmtSensType = "ADm", cores = 2L)
    expect_true(.linCmtTestSameBits(s1, s2))
    s1 <- .solve(m, 2L, 1L, ev, linCmtSensType = "ADm", phi = 2L, cores = 1L)
    s2 <- .solve(m, 2L, 1L, ev, linCmtSensType = "ADm", phi = 2L, cores = 2L)
    expect_true(.linCmtTestSameBits(s1, s2))
  })

  # The FULL evaluator, not the row tail: this entry point runs
  # macros2micros and getJacCp as well.  The value is one shared primal.
  test_that("linCmtModelDouble serves ADm and agrees with AD to round-off", {
    for (cfg in list(c(1L, 1L), c(2L, 1L), c(3L, 1L))) {
      ncmt <- cfg[1]
      oral0 <- cfg[2]
      nstate <- ncmt + oral0
      npars <- 2L * ncmt + oral0
      nAlast <- nstate + ncmt * npars + oral0
      alast <- c(100, numeric(nAlast - 1L))
      call1 <- function(sensType) {
        linCmtModelDouble(
          1.0,
          1.0,
          20,
          2.0,
          40,
          0.5,
          60,
          1.1,
          as.double(alast),
          numeric(nstate),
          ncmt,
          oral0,
          1L,
          TRUE,
          0L,
          0,
          0,
          0,
          0L,
          0L,
          as.integer(sensType),
          0.001
        )
      }
      a <- call1(3L)
      b <- call1(32L)
      # the value is one shared primal and holds to rounding
      # FMA on macOS arm64 gives a 1-ulp difference
      expect_equal(as.numeric(a$val), as.numeric(b$val), tolerance = 1e-14)
      # scaled by the largest entry: entries that are exactly zero carry 1e-16 noise
      expect_lt(.relScaled(a$J, b$J), 1e-10)
      expect_lt(.relScaled(a$Jg, b$Jg), 1e-10)
    }
  })

  # a uniform dosing design (every row gap equal): the one kernel takes each row in one
  # pass, AD and ADm agree with each other and with reverse mode, and linCmtSensPhi is
  # accepted without changing the answer
  test_that("ADm and AD agree on a uniform design, whatever linCmtSensPhi says", {
    ev <- .linCmtTestEvUniform()
    for (cfg in list(c(1L, 0L), c(1L, 1L), c(2L, 0L), c(2L, 1L), c(3L, 0L), c(3L, 1L))) {
      ncmt <- cfg[1]
      oral0 <- cfg[2]
      m <- .linCmtTestModel(ncmt, oral0, seq_len(2L * ncmt + oral0) - 1L)
      ref <- .solve(m, ncmt, oral0, ev, linCmtSensType = "ADr")
      off <- .solve(m, ncmt, oral0, ev, linCmtSensType = "AD", phi = 0L)
      for (st in c("AD", "ADm")) {
        invisible(.linCmtTestStats())
        on <- .solve(m, ncmt, oral0, ev, linCmtSensType = st, phi = 1L)
        s <- .linCmtTestStats()
        expect_true(s[["dualRows"]] > 0L)
        expect_true(.linCmtTestRelDiff(on, off) < 1e-9)
        expect_true(.linCmtTestRelDiff(on, ref) < 1e-6)
      }
    }
  })
})
