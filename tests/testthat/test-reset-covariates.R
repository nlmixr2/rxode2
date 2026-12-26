rxTest({
  # NONMEM anchors from ferx-core (FeRx-NLME/ferx-core@872826c6,
  # nonmem_anchor/reset_init_snapshot_*): A_0(1) = 10*WT, CL = 5, V = 50; at an
  # evid=3/4 reset cmt(0) reads the reset record's covariates (rxode2#1587)
  .resetCovMod <- function() {
    ini({
      tcl <- 5
      tv <- 50
      tbase <- 10
      tocc <- 3
    })
    model({
      occf <- 1
      if (OCC == 2) occf <- tocc
      central(0) <- tbase * WT * occf
      d / dt(central) <- -tcl / tv * central
      cp <- central / tv
    })
  }

  .resetCovData <- function(time, evid, wt, amt = 0, occ = 1) {
    data.frame(
      ID = 1,
      TIME = time,
      EVID = evid,
      AMT = amt,
      CMT = 1,
      WT = wt,
      OCC = occ
    )
  }

  .resetCovSolve <- function(d) {
    .r <- rxSolve(.resetCovMod, d, returnType = "data.frame", addDosing = FALSE)
    .r$cp
  }

  .t0 <- c(0, 1, 2, 4, 6)
  .e0 <- c(0, 0, 0, 1, 0)
  .a0 <- c(0, 0, 0, 100, 0)
  .p0 <- c(14, 12.667723840, 11.462230521, 9.3208243882)
  .pA <- c(.p0, 25.335447691, 22.924461062, 18.768961267, 12.581210973)

  # one evid=3 reset at t = 8 after the shared pre-reset design
  .resetCovOne <- function(wt, expected) {
    d <- .resetCovData(
      c(.t0, 8, 9, 10, 12, 16),
      c(.e0, 3, 0, 0, 0, 0),
      wt,
      c(.a0, rep(0, 5))
    )
    expect_equal(.resetCovSolve(d), expected, tolerance = 1e-5)
  }

  test_that("evid=3 reset re-seeds cmt(0) with its record's covariates (A)", {
    .resetCovOne(c(rep(70, 5), rep(140, 5)), .pA)
  })

  test_that("evid=3 reset with flat covariates is unchanged (B)", {
    .resetCovOne(
      70,
      c(.p0, 12.667723846, 11.462230531, 9.3844806337, 6.2906054867)
    )
  })

  test_that("evid=3 reset uses its own record, not the next one (C)", {
    .resetCovOne(c(rep(70, 5), 140, rep(200, 4)), .pA)
  })

  test_that("each evid=3 reset uses its own record's covariates (E)", {
    d <- .resetCovData(
      c(.t0, 8, 9, 10, 12, 13, 14, 16),
      c(.e0, 3, 0, 0, 3, 0, 0, 0),
      c(rep(70, 5), rep(140, 3), rep(200, 4)),
      c(.a0, rep(0, 7))
    )
    expect_equal(
      .resetCovSolve(d),
      c(
        .p0,
        25.335447691,
        22.924461062,
        36.193496708,
        32.749230100,
        26.812801823
      ),
      tolerance = 1e-5
    )
  })

  test_that("evid=3 reset uses its own record, not a co-timed dose's (G)", {
    d <- .resetCovData(
      c(.t0, 8, 8, 9, 10, 12, 16),
      c(.e0, 3, 1, 0, 0, 0, 0),
      c(rep(70, 5), 140, rep(90, 5)),
      c(.a0, 0, 100, rep(0, 4))
    )
    expect_equal(
      .resetCovSolve(d),
      c(.p0, 27.145122526, 24.561922567, 20.109601358, 13.479868900),
      tolerance = 1e-5
    )
  })

  test_that("evid=3 reset uses the occasion on its own record (J)", {
    d <- .resetCovData(
      c(0, 2, 4, 6, 8, 9, 12, 16),
      c(0, 0, 1, 0, 3, 0, 0, 0),
      70,
      c(0, 0, 100, rep(0, 5)),
      c(rep(1, 4), rep(2, 4))
    )
    expect_equal(
      .resetCovSolve(d),
      c(
        14,
        11.462230536,
        9.3208243980,
        38.003171537,
        28.153441913,
        18.871816468
      ),
      tolerance = 1e-5
    )
  })

  test_that("an evid=4 reset re-seeds cmt(0) with its record's covariates (D)", {
    .t <- c(.t0, 8, 9, 10, 12)
    .e <- c(.e0, 4, 0, 0, 0)
    .a <- c(.a0, 100, 0, 0, 0)
    # A_0 = 10*WT of the evid=4 record, plus its dose; the next record's WT differs
    .wt <- c(rep(70, 5), 140, rep(200, 3))
    expect_equal(
      .resetCovSolve(.resetCovData(.t, .e, .wt, .a)),
      c(.p0, (1400 + 100) / 50 * exp(-0.1 * c(1, 2, 4))),
      tolerance = 1e-5
    )
    # the same as a reset and a dose on records of their own
    .two <- .resetCovData(
      c(.t0, 8, 8, 9, 10, 12),
      c(.e0, 3, 1, 0, 0, 0),
      c(rep(70, 5), 140, 140, rep(200, 3)),
      c(.a0, 0, 100, 0, 0, 0)
    )
    for (.interp in c("locf", "nocb", "linear", "midpoint")) {
      .s <- function(d) {
        rxSolve(.resetCovMod, d, returnType = "data.frame", covsInterpolation = .interp)$cp
      }
      expect_equal(.s(.resetCovData(.t, .e, .wt, .a)), .s(.two), tolerance = 1e-6, label = .interp)
    }
  })

  test_that("evid=4 and evid=3 plus a dose read the same cmt(0) covariate (lag, addl, cmt number)", {
    .mod <- rxode2({
      x(0) <- WT
      d/dt(depot) <- -depot
      d/dt(x) <- depot - 0.1 * x
      alag(x) <- lg
    })
    # the last record before the reset has WT = 2, the reset record 2.5
    .four <- data.frame(
      time = c(0, 1, 5, 10, 10, 10.5, 11, 14, 20),
      evid = c(1, 0, 0, 4, 0, 0, 0, 0, 0),
      amt = c(10, 0, 0, 10, 0, 0, 0, 0, 0),
      ii = c(0, 0, 0, 3, 0, 0, 0, 0, 0),
      addl = c(0, 0, 0, 2, 0, 0, 0, 0, 0),
      cmt = 2,
      WT = c(2, 2, 2, 2.5, 2.5, 2.5, 2.5, 2.5, 2.5)
    )
    .three <- .four[c(1:4, 4:9), ]
    .three$evid[4:5] <- c(3, 1)
    .three$amt[4] <- .three$ii[4] <- .three$addl[4] <- 0
    for (.lg in c(0, 0.75)) {
      for (.interp in c("locf", "nocb", "linear", "midpoint")) {
        .s <- function(d) {
          rxSolve(
            .mod,
            d,
            params = c(lg = .lg),
            covsInterpolation = .interp,
            addDosing = FALSE,
            returnType = "data.frame"
          )
        }
        .r4 <- .s(.four)
        expect_equal(.r4[, c("time", "x")], .s(.three)[, c("time", "x")], tolerance = 1e-6, label = .interp)
      }
      # at the reset the amount starts at the WT of its own record, plus the dose without a lag
      expect_equal(.r4$x[.r4$time == 10], 2.5 + if (.lg == 0) 10 else 0, tolerance = 1e-6)
    }
  })
})
