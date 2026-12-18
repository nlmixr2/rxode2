rxTest({
  skip_if_not(.linCmtOneKernel(), "needs the one-kernel rxode2lincmt")
  # The one linCmt kernel solves every record the same way (one forward pass, no per-gap
  # exponential memo): the results must be repeatable bit for bit, agree with reverse mode, and
  # the row counters must show one solve per record whatever the sampling grid.
  .evObs <- function(obsT, doseT = 0, amt = 100, rate = 0) {
    dose <- data.frame(id = 1, time = doseT, amt = amt, evid = 1, cmt = 1, rate = rate, ii = 0, ss = 0)
    obs <- data.frame(id = 1, time = obsT, amt = 0, evid = 0, cmt = 1, rate = 0, ii = 0, ss = 0)
    rbind(dose, obs)
  }
  # force forward mode: this tree's auto rule would pick reverse for
  # many-direction models, and the memo lives on the forward tail path
  .solve <- function(mod, pars, ev) {
    as.data.frame(rxode2::rxSolve(
      mod,
      pars,
      ev,
      cores = 1L,
      addDosing = FALSE,
      linCmtSensType = "AD",
      linCmtSensPhi = FALSE
    ))
  }

  test_that("a mixed dose/obs design is repeatable bit for bit and matches reverse mode", {
    mod <- .linCmtTestModel(2, 1, 0:4)
    pars <- .linCmtTestPars(2, 1)
    # mixed: bolus + infusion doses, uniform AND irregular observation gaps
    ev <- rbind(
      .evObs(c(seq(1, 12, by = 1), 13.7, 15.9, 22.31), doseT = 0),
      data.frame(id = 1, time = 24, amt = 80, evid = 1, cmt = 1, rate = 20, ii = 0, ss = 0),
      data.frame(id = 1, time = c(26, 28, 30, 31.5, 44.123), amt = 0, evid = 0, cmt = 1, rate = 0, ii = 0, ss = 0)
    )
    ev <- ev[order(ev$time), ]
    s1 <- .solve(mod, pars, ev)
    expect_identical(s1, .solve(mod, pars, ev))
    ref <- as.data.frame(rxode2::rxSolve(mod, pars, ev, cores = 1L, addDosing = FALSE, linCmtSensType = "ADr"))
    for (cc in c("cp", paste0("d", 0:4))) {
      expect_equal(s1[[cc]], ref[[cc]], tolerance = 1e-6)
    }
  })

  test_that("every row of a uniform grid is solved once and served from the value memo after", {
    mod <- .linCmtTestModel(2, 1, 0:4)
    pars <- .linCmtTestPars(2, 1)
    ev <- .evObs(seq(0.5, 100, by = 0.5))
    rxode2::linCmtSeqStats(TRUE)
    invisible(.solve(mod, pars, ev))
    st <- rxode2::linCmtSeqStats(TRUE)
    # one solve per record; the model's other reads of the row are memo hits or restores
    expect_true(st[["valueCompute"]] >= 200L)
    expect_true(st[["valueCompute"]] <= 1L + nrow(ev))
    expect_true(st[["dualRows"]] > 0L)
    expect_true(st[["memoHit"]] + st[["valueRestore"]] + st[["valueLite"]] > 0L)
  })

  test_that("a fully non-uniform design costs the same number of row solves", {
    mod <- .linCmtTestModel(2, 1, 0:4)
    pars <- .linCmtTestPars(2, 1)
    ev <- .evObs(cumsum(seq(0.31, 4, length.out = 25)))
    rxode2::linCmtSeqStats(TRUE)
    invisible(.solve(mod, pars, ev))
    st <- rxode2::linCmtSeqStats(TRUE)
    expect_true(st[["valueCompute"]] <= 1L + nrow(ev))
    expect_true(st[["dualRows"]] > 0L)
  })

  test_that("an irregular stretch followed by a regular one agrees with reverse mode", {
    mod <- .linCmtTestModel(3, 1, 0:6)
    pars <- .linCmtTestPars(3, 1)
    irr <- cumsum(seq(0.31, 4, length.out = 15))
    ev <- .evObs(c(irr, max(irr) + seq(0.5, 50, by = 0.5)))
    s1 <- .solve(mod, pars, ev)
    ref <- as.data.frame(rxode2::rxSolve(mod, pars, ev, cores = 1L, addDosing = FALSE, linCmtSensType = "ADr"))
    for (cc in c("cp", paste0("d", 0:6))) {
      expect_equal(s1[[cc]], ref[[cc]], tolerance = 1e-6)
    }
  })

  test_that("threaded solve is bit-identical to single-threaded on a regular grid", {
    mod <- .linCmtTestModel(3, 1, 0:6)
    pars <- .linCmtTestPars(3, 1)
    ev <- do.call(
      rbind,
      lapply(1:8, function(i) {
        d <- .evObs(seq(0.5, 48, by = 0.5), doseT = 0, amt = 100 + i)
        d$id <- i
        d
      })
    )
    s1 <- as.data.frame(rxode2::rxSolve(
      mod,
      pars,
      ev,
      cores = 1L,
      addDosing = FALSE,
      linCmtSensType = "AD",
      linCmtSensPhi = FALSE
    ))
    for (r in 1:5) {
      sN <- as.data.frame(rxode2::rxSolve(
        mod,
        pars,
        ev,
        cores = 2L,
        addDosing = FALSE,
        linCmtSensType = "AD",
        linCmtSensPhi = FALSE
      ))
      expect_identical(s1, sN)
    }
  })
})
