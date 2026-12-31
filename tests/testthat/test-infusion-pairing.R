rxTest({
  # A fixed rate or duration infusion is two records, a start and a stop, and
  # the solver has to know which start each stop belongs to: the stop takes
  # back the rate its own start added.  With elimination switched off the
  # amount left behind says whether it paired them correctly -- every complete
  # infusion must leave exactly its dose, however many of them there are, and a
  # stop matched to the wrong start would take back the wrong rate or take it
  # back at the wrong time.

  .mNoElim <- rxode2({
    d / dt(cent) <- -cl * cent
    d / dt(peri) <- 0
    amount <- cent
  })

  .lastAmount <- function(.data, .cores = 1L, ...) {
    .s <- rxSolve(.mNoElim, c(cl = 0), .data, cores = .cores, ...)
    .s$amount[nrow(.s)]
  }

  .infusions <- function(n, rate = 50, amt = 100, start = 0, by = 2, cmt = "cent") {
    data.frame(
      id = 1L,
      time = seq(start, by = by, length.out = n),
      amt = amt,
      rate = rate,
      evid = 1L,
      cmt = cmt
    )
  }

  .withObs <- function(.dose, .times) {
    .obs <- data.frame(
      id = 1L,
      time = .times,
      amt = NA_real_,
      rate = NA_real_,
      evid = 0L,
      cmt = "cent"
    )
    .d <- rbind(.dose, .obs)
    .d[order(.d$time), ]
  }

  test_that("many infusions each leave their own dose behind", {
    for (.n in c(1L, 2L, 5L, 40L, 200L)) {
      .d <- .withObs(.infusions(.n), c(0.5, 2 * .n + 10))
      expect_equal(.lastAmount(.d), 100 * .n, tolerance = 1e-8)
    }
  })

  test_that("the pairing does not depend on the number of threads", {
    .d <- .withObs(.infusions(120L), c(0.5, 250))
    expect_equal(.lastAmount(.d, .cores = 1L), 12000, tolerance = 1e-8)
    expect_equal(.lastAmount(.d, .cores = 4L), 12000, tolerance = 1e-8)
  })

  test_that("infusions at several different rates each stop at their own time", {
    # the rate is part of what pairs a stop with its start, so a regimen of
    # mixed rates has to pair within each rate
    .d <- do.call(
      rbind,
      lapply(1:30, function(.i) {
        .r <- c(10, 25, 50, 100)[(.i %% 4L) + 1L]
        data.frame(
          id = 1L,
          time = 4 * .i,
          amt = 100,
          rate = .r,
          evid = 1L,
          cmt = "cent"
        )
      })
    )
    expect_equal(.lastAmount(.withObs(.d, c(1, 400))), 3000, tolerance = 1e-8)
  })

  test_that("overlapping infusions at one rate keep the pairing etTrans found", {
    # two infusions of the same rate running at once are the case the start and
    # stop scans cannot tell apart, which etTrans() records (rxode2#1348); the
    # amount must still come out exact
    .d <- data.frame(
      id = 1L,
      time = c(0, 1),
      amt = 100,
      rate = 50,
      evid = 1L,
      cmt = "cent"
    )
    .ev <- .withObs(.d, c(0.5, 1.5, 10))
    expect_true(length(attr(etTrans(.ev, .mNoElim), "rxInfPair")) > 0)
    expect_equal(.lastAmount(.ev), 200, tolerance = 1e-8)
  })

  test_that("infusions into different compartments are paired within their own", {
    .d <- rbind(
      .infusions(25L, cmt = "cent"),
      .infusions(25L, cmt = "peri", start = 1)
    )
    .s <- rxSolve(.mNoElim, c(cl = 0), .withObs(.d, c(0.5, 200)), cores = 1L)
    expect_equal(.s$cent[nrow(.s)], 2500, tolerance = 1e-8)
    expect_equal(.s$peri[nrow(.s)], 2500, tolerance = 1e-8)
  })

  test_that("a duration infusion is paired like a rate infusion", {
    .d <- data.frame(
      id = 1L,
      time = seq(0, by = 4, length.out = 30),
      amt = 100,
      dur = 2,
      evid = 1L,
      cmt = "cent"
    )
    .obs <- data.frame(
      id = 1L,
      time = c(1, 200),
      amt = NA_real_,
      dur = NA_real_,
      evid = 0L,
      cmt = "cent"
    )
    .ev <- rbind(.d, .obs)
    expect_equal(.lastAmount(.ev[order(.ev$time), ]), 3000, tolerance = 1e-8)
  })

  test_that("a reset cancels the infusions running at it", {
    # evid 3 zeroes the rates, so the stops still ahead of it must not take a
    # rate away afterwards.  The series runs from 0 to 40 (20 infusions of 2 h,
    # back to back) and the reset at 50 falls after all of them, so what is left
    # is the second series' own.
    .d <- rbind(
      .infusions(20L),
      data.frame(
        id = 1L,
        time = 50,
        amt = NA_real_,
        rate = NA_real_,
        evid = 3L,
        cmt = "cent"
      ),
      .infusions(20L, start = 60)
    )
    expect_equal(.lastAmount(.withObs(.d, c(0.5, 45, 51, 200))), 2000, tolerance = 1e-8)
    # a reset in the middle of the series takes the infusion running at it away
    # as well: of the 20, the 7 starting at 26 to 38 are left
    .dMid <- rbind(
      .infusions(20L),
      data.frame(
        id = 1L,
        time = 25,
        amt = NA_real_,
        rate = NA_real_,
        evid = 3L,
        cmt = "cent"
      )
    )
    expect_equal(.lastAmount(.withObs(.dMid, c(0.5, 26, 200))), 700, tolerance = 1e-8)
  })

  test_that("a model that pushes its own doses is left to the scans", {
    # evid_() and its wrappers add records while solving, after the pairing is
    # worked out, so a model that can push keeps the start and stop scans and
    # whatever etTrans() recorded.  The amounts still have to come out exact.
    .mp <- rxode2({
      d / dt(cent) <- -cl * cent
      amount <- cent
      if (t < 1e-8) {
        infuse(25, 50, 1, 0, 0, 0)
      }
    })
    .ev <- .withObs(.infusions(20L), c(0.5, 100))
    .s <- rxSolve(.mp, c(cl = 0), .ev, cores = 1L)
    # the 20 infusions of the table, and the 25 the model pushes
    expect_equal(.s$amount[nrow(.s)], 2025, tolerance = 1e-8)
  })

  test_that("many infusions in each of many subjects stay exact", {
    .d <- do.call(
      rbind,
      lapply(1:25, function(.i) {
        .s <- .withObs(.infusions(30L), c(0.5, 100))
        .s$id <- .i
        .s
      })
    )
    .s <- rxSolve(.mNoElim, c(cl = 0), .d, cores = 2L)
    .last <- vapply(split(.s$amount, .s$id), function(.a) .a[length(.a)], numeric(1))
    expect_equal(unname(.last), rep(3000, 25), tolerance = 1e-8)
  })

  test_that("the reported amt and dur of an infusion stop record do not move", {
    # a modeled alag() moves a later bolus past an infusion's stop, which
    # desyncs rxDfWalkNmAmt()'s dose counter from the record walk, so
    # rxDfInfusionStop() is reached with a stop record of its own.  It must
    # keep answering as it does without the pairing table.
    .m <- rxode2({
      d/dt(cent) <- 0
      d/dt(peri) <- 0
      alag(cent) <- 1.6
    })
    .d <- data.frame(
      id = 1L,
      time = c(0, 21.8, 22.9, 45),
      amt = c(NA, 100, 50, NA),
      dur = c(NA, 2, 0, NA),
      evid = c(0L, 1L, 1L, 0L),
      cmt = c(1L, 2L, 1L, 1L)
    )
    .s <- rxSolve(.m, c(), .d, addDosing = TRUE, subsetNonmem = FALSE)
    expect_equal(.s$time, c(0, 21.8, 23.8, 24.5, 45))
    # what main reports since #3064 took a dose row's amount from the record
    # rather than from a running count; an unpaired build reports the same.
    expect_equal(.s$amt, c(NA, 100, NA, 50, NA))
    expect_equal(.s$dur, c(NA, 2, NA, NA, NA))
  })

  test_that("a subject with more than 32 distinct rates still pairs correctly", {
    # past RX_INF_PAIR_KEYS the fill writes nothing and the scans do it all
    .m <- rxode2({
      d/dt(cent) <- -cl * cent
      amount <- cent
    })
    .rate <- seq(10, by = 3, length.out = 40)
    .d <- data.frame(
      id = 1L,
      time = seq(0, by = 5, length.out = 40),
      amt = .rate * 2,
      rate = .rate,
      evid = 1L,
      cmt = "cent"
    )
    .o <- data.frame(
      id = 1L,
      time = c(0.5, 1000),
      amt = NA_real_,
      rate = NA_real_,
      evid = 0L,
      cmt = "cent"
    )
    .ev <- rbind(.d, .o)
    .ev <- .ev[order(.ev$time), ]
    .s <- rxSolve(.m, c(cl = 0), .ev, cores = 1L)
    expect_equal(.s$amount[nrow(.s)], sum(.rate * 2))
  })

  test_that("a pushed infusion reports what it reported before", {
    # a model that pushes doses is left to the scans, so every reported
    # column keeps the value an unpaired build gives it -- this branch
    # deliberately does not change any of them.
    .m <- rxode2({
      d/dt(central) <- 0
      cp <- central
      if (t < 1e-8) {
        infuseDur(25, 0.5, central, 2, 1, 0)
      }
    })
    .ev <- et(amt = 100, dur = 2, time = 1, cmt = "central") |> et(c(0, 6))
    .s <- rxSolve(.m, .ev, addDosing = TRUE, subsetNonmem = FALSE)
    # as above, each row reports its own record's dose since #3064: the pushed
    # 25 where the running count gave the data dose.  An unpaired build reports
    # the same, which is what this guards.
    expect_equal(.s$dur, c(NA, 0.5, NA, 2, 0.5, NA, NA, NA))
    expect_equal(.s$amt, c(NA, 25, NA, 100, 25, NA, NA, NA))
  })
})
