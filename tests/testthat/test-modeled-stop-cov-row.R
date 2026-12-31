rxTest({
  # the stop record of a modeled infusion reads its covariate by time; the
  # states are those of the same infusion given in the data
  dur <- 2.6
  mods <- lapply(
    c(dur = "dur(cen) <- d1", rate = "rate(cen) <- 100 / d1", data = "x1 <- d1"),
    function(h) {
      rxode2(paste(h, "d/dt(cen) <- -0.001 * wt * cen", "w <- wt", "l <- lag0(w)", "s <- cen", sep = "\n"))
    }
  )
  tobs <- c(0.3, 0.9, 2.1, 3.7, 4.9, 6.3, 9.2, 11, 13)
  # one row per dose: time, ss
  mk <- function(kind, doses, wt, addl = 0) {
    d <- rbind(
      data.frame(
        time = doses$time,
        amt = 100,
        rate = c(dur = -2, rate = -1, data = 100 / dur)[[kind]],
        evid = 1,
        ii = if (addl > 0) 5 else 12 * doses$ss,
        addl = addl,
        ss = doses$ss
      ),
      data.frame(time = tobs, amt = 0, rate = 0, evid = 0, ii = 0, addl = 0, ss = 0)
    )
    d <- d[order(d$time, -d$evid), ]
    d$cmt <- 1
    d$wt <- wt(d$time)
    d
  }
  wts <- list(
    step = function(t) ifelse(t >= 2, 110, 60),
    every = function(t) 60 + 6 * t
  )
  doses <- list(
    one = data.frame(time = 0, ss = 0),
    two = data.frame(time = c(0, 6), ss = 0),
    ss = data.frame(time = c(0, 6), ss = c(1, 0))
  )
  solve <- function(kind, ev, ci, ...) {
    rxSolve(mods[[kind]], c(d1 = dur), ev, covsInterpolation = ci, atol = 1e-12, rtol = 1e-12, ...)
  }

  # lag0(w) at the observations: w at the record before, which can be a dose
  # or a stop; at a stop the covariate of the records around it
  lagAt <- function(doseTimes, wt, ci) {
    recs <- sort(unique(c(doseTimes, tobs)))
    at <- function(t) {
      if (t %in% recs) {
        return(wt(t))
      }
      lo <- wt(max(recs[recs < t]))
      hi <- wt(min(recs[recs > t]))
      switch(
        ci,
        locf = lo,
        nocb = hi,
        midpoint = (lo + hi) / 2,
        linear = stats::approx(recs, wt(recs), t)$y
      )
    }
    all <- sort(unique(c(recs, doseTimes + dur)))
    vapply(tobs, function(t) at(max(all[all < t])), numeric(1))
  }

  for (ci in c("locf", "nocb", "linear", "midpoint")) {
    test_that(paste0("a modeled infusion's stop reads a ", ci, " covariate by time"), {
      for (w in names(wts)) {
        for (ds in names(doses)) {
          ref <- solve("data", mk("data", doses[[ds]], wts[[w]]), ci)
          for (kind in c("dur", "rate")) {
            s <- solve(kind, mk(kind, doses[[ds]], wts[[w]]), ci)
            lab <- paste(kind, w, ds)
            expect_equal(s$l, lagAt(doses[[ds]]$time, wts[[w]], ci), tolerance = 1e-10, label = lab)
            expect_equal(s$w, ref$w, tolerance = 1e-10, label = lab)
            expect_equal(s$cen, ref$cen, tolerance = 1e-8, label = lab)
          }
        }
      }
    })
  }

  test_that("the record after the stop reads the covariate at its time", {
    # wt changes at 2.1, the infusion stops at 2.6
    s <- solve("dur", mk("dur", doses$one, wts$step), "locf")
    expect_equal(s$l[s$time == 3.7], 110)
    s <- solve("rate", mk("rate", doses$one, wts$step), "locf")
    expect_equal(s$l[s$time == 3.7], 110)
  })

  test_that("addl repeats and a stop at a data record", {
    for (ci in c("locf", "linear")) {
      for (keep in c(FALSE, TRUE)) {
        ref <- solve("data", mk("data", doses$one, wts$every, addl = 1), ci, addlKeepsCov = keep)
        s <- solve("dur", mk("dur", doses$one, wts$every, addl = 1), ci, addlKeepsCov = keep)
        expect_equal(s$cen, ref$cen, tolerance = 1e-8, label = paste(ci, keep))
        if (ci == "locf") {
          expect_equal(s$l, ref$l, tolerance = 1e-10, label = paste(ci, keep))
        }
      }
      at <- function(kind) {
        rxSolve(mods[[kind]], c(d1 = 3.7), mk(kind, doses$one, wts$every), covsInterpolation = ci)
      }
      s <- at("dur")
      expect_equal(s$w, wts$every(s$time))
      expect_equal(s$l[s$time == 4.9], wts$every(3.7))
    }
  })

  test_that("doseAtRecord = TRUE leaves the modeled infusion as it was", {
    s <- solve("dur", mk("dur", doses$one, wts$every), "locf", doseAtRecord = TRUE)
    ref <- solve("dur", mk("dur", doses$one, wts$every), "locf")
    expect_equal(s$cen, ref$cen, tolerance = 1e-10)
  })
})

rxTest({
  test_that("a modeled stop at a data record reads the interval that ends there", {
    b <- "d/dt(cen) <- -0.002 * wt * cen\nw <- wt\nl <- lag0(w)\n"
    m <- list(dur = rxode2(paste0("dur(cen) <- 2\n", b)), rate = rxode2(paste0("rate(cen) <- 50\n", b)))
    rate <- c(dur = -2, rate = -1)
    # the infusion from 1 stops at 3, with another record inside it
    d <- data.frame(time = 0:5, evid = c(0, 1, 0, 0, 0, 0), amt = c(0, 100, 0, 0, 0, 0), rate = 0, wt = 10 * 1:6)
    want <- list(locf = 30, nocb = 40, linear = 40, midpoint = 35)
    for (k in names(m)) {
      d$rate[2] <- rate[[k]]
      for (ci in names(want)) {
        s <- rxSolve(m[[k]], NULL, d, covsInterpolation = ci, returnType = "data.frame")
        expect_equal(s$l, c(0, 20, want[[ci]], 40, 50), info = paste(k, ci))
      }
    }
    # a second stop at the time the next modeled dose starts: the record of
    # that dose is walked first, and the stop keeps its covariate
    m2 <- rxode2("dur(a) <- 4\ndur(b) <- 3\nd/dt(a) <- -0.1 * a\nd/dt(b) <- -0.1 * b
      w <- wt\nl <- lag0(w)")
    d <- data.frame(
      time = c(0, 2, 4, 5, 7, 9),
      evid = c(0, 1, 0, 1, 0, 0),
      amt = c(0, 100, 0, 100, 0, 0),
      cmt = c(1, 2, 1, 1, 1, 1),
      rate = c(0, -2, 0, -2, 0, 0),
      wt = 10 * 1:6
    )
    for (ci in c("locf", "nocb", "linear", "midpoint")) {
      s <- rxSolve(m2, NULL, d, covsInterpolation = ci, returnType = "data.frame")
      expect_equal(s$l[s$time == 7], 40, info = ci)
    }
  })
})

rxTest({
  stopSolve <- function(m, d, ci, ...) {
    rxSolve(m, NULL, d, covsInterpolation = ci, returnType = "data.frame", ...)
  }

  test_that("a modeled stop reads every covariate by its own rule with alag() or f()", {
    b <- "dur(b) <- 2\nd/dt(a) <- -0.1 * a\nd/dt(b) <- -0.1 * b
      w1 <- wt1\nw2 <- wt2\nl1 <- lag0(w1)\nl2 <- lag0(w2)"
    d <- data.frame(
      time = c(0, 1, 3, 4),
      evid = c(0, 1, 0, 0),
      amt = c(0, 100, 0, 0),
      cmt = c(1, 2, 1, 1),
      rate = c(0, -2, 0, 0),
      wt1 = c(10, 20, 40, 50),
      wt2 = c(100, 200, 400, 500)
    )
    for (dose in c("alag(a) <- 0.5\n", "f(b) <- 0.5\n")) {
      m <- rxode2(paste0(dose, b))
      for (ci in c("locf", "midpoint")) {
        s <- stopSolve(m, d, ci)
        w <- c(locf = 20, midpoint = 30)[[ci]]
        expect_equal(s$l1, c(0, w, 40), info = paste(dose, ci))
        expect_equal(s$l2, c(0, 10 * w, 400), info = paste(dose, ci))
      }
    }
  })

  test_that("a zero duration stop at a subject's first record reads that record", {
    b <- "d/dt(cen) <- -0.002 * wt * cen\nw <- wt\nl <- lag0(w)\n"
    d <- data.frame(time = 0:2, evid = c(1, 0, 0), amt = c(100, 0, 0), rate = c(-2, 0, 0), wt = c(10, 20, 30))
    s <- stopSolve(rxode2(paste0("dur(cen) <- 0\n", b)), d, "nocb")
    expect_equal(s$l, c(10, 20))
    d$rate[1] <- -1
    s <- stopSolve(rxode2(paste0("rate(cen) <- 50\nf(cen) <- 0\n", b)), d, "nocb")
    expect_equal(s$l, c(10, 20))
  })

  test_that("the stop of an addl repeat is not a data record of another stop", {
    m <- rxode2("dur(a) <- 2\ndur(b) <- 2\nd/dt(a) <- -0.1 * a\nd/dt(b) <- -0.1 * b
      w <- wt\nl <- lag0(w)")
    d <- data.frame(
      time = 0:4,
      evid = c(1, 1, 0, 0, 0),
      amt = c(100, 100, 0, 0, 0),
      cmt = c(2, 1, 1, 1, 1),
      rate = c(-2, -2, 0, 0, 0),
      ii = c(1, 0, 0, 0, 0),
      addl = c(1, 0, 0, 0, 0),
      wt = 10 * 1:5
    )
    for (keeps in c(TRUE, FALSE)) {
      expect_equal(stopSolve(m, d, "locf", addlKeepsCov = keeps)$l[2], 30, info = paste(keeps))
      expect_equal(stopSolve(m, d, "midpoint", addlKeepsCov = keeps)$l[2], 35, info = paste(keeps))
    }
  })

  test_that("with addlKeepsCov a repeat is the dose written as a row, its stop with no covariate", {
    # f(), alag() and dur()/rate() of the repeat read its dose's covariate (wtd, kept at
    # the dose: a plain model otherwise reads a modeled rate() again at later records)
    solveKept <- function(m, d, ci) {
      stopSolve(m, d, ci, addlKeepsCov = TRUE, durAtDoseTime = TRUE, rateAtDoseTime = TRUE, atol = 1e-12, rtol = 1e-12)
    }
    for (mod in list(
      list("dur(cen) <- 2\nf(cen) <- wtd/10\n", -2),
      list("dur(cen) <- wtd/5\n", -2),
      list("rate(cen) <- 5*wtd\n", -1),
      list("alag(cen) <- wtd/40\ndur(cen) <- 2\n", -2)
    )) {
      m <- rxode2(paste0(mod[[1]], "d/dt(cen) <- -0.1 * cen\nw <- wt\nl <- lag0(w)"))
      d <- data.frame(
        time = 0:6,
        evid = c(1, rep(0, 6)),
        amt = c(100, rep(0, 6)),
        rate = c(mod[[2]], rep(0, 6)),
        ii = c(3, rep(0, 6)),
        addl = c(1, rep(0, 6)),
        wt = 10 * 1:7,
        wtd = c(10, rep(50, 6))
      )
      # the repeat as a row, with its dose's covariates, before the record at its time
      h <- d[c(1:3, 1, 4:7), ]
      h$time[4] <- 3
      h$ii <- h$addl <- 0
      for (ci in c("locf", "nocb", "linear", "midpoint")) {
        info <- paste(mod[[1]], ci)
        a <- solveKept(m, d, ci)
        b <- solveKept(m, h, ci)
        expect_equal(a$time, b$time, info = info)
        expect_equal(a$cen, b$cen, tolerance = 1e-8, info = info)
        expect_equal(a$l, b$l, info = info)
      }
    }
  })

  test_that("a stop has the value of the data record walked before it, not of a later one", {
    m <- rxode2("dur(a) <- 4\ndur(b) <- 3\nd/dt(a) <- -0.1 * a\nd/dt(b) <- -0.1 * b
      w <- wt\nl <- lag0(w)")
    d <- data.frame(
      time = c(0, 2, 4, 5, 5, 7, 9),
      evid = c(0, 1, 0, 1, 0, 0, 0),
      amt = c(0, 100, 0, 100, 0, 0, 0),
      cmt = c(1, 2, 1, 1, 1, 1, 1),
      rate = c(0, -2, 0, -2, 0, 0, 0),
      wt = c(10, 20, 30, 40, 45, 50, 60)
    )
    for (ci in c("locf", "nocb", "midpoint")) {
      expect_equal(stopSolve(m, d, ci)$l[3], 40, info = ci)
    }
  })

  test_that("a resampled covariate at a stop does not depend on the recipient's missing values", {
    m <- rxode2("dur(a) <- 4\ndur(b) <- 3\nd/dt(a) <- -0.1 * a\nd/dt(b) <- -0.1 * b
      w <- wt\nl <- lag0(w)")
    d <- data.frame(
      id = rep(1:2, each = 6),
      time = c(0, 2, 4, 5, 7, 9),
      evid = c(0, 1, 0, 1, 0, 0),
      amt = c(0, 100, 0, 100, 0, 0),
      cmt = c(1, 2, 1, 1, 1, 1),
      rate = c(0, -2, 0, -2, 0, 0),
      wt = c(10 * 1:6, 10 * 1:6 + 100)
    )
    d$wt[10] <- NA
    for (ci in c("locf", "midpoint")) {
      set.seed(1)
      rxSetSeed(1)
      s <- stopSolve(m, d, ci, resample = "wt")
      # both subjects draw the first one as donor
      expect_equal(s$w[s$id == 2], s$w[s$id == 1], info = ci)
      expect_equal(s$l[s$id == 2], s$l[s$id == 1], info = ci)
      expect_equal(s$l[s$id == 2 & s$time == 7], 40, info = ci)
    }
  })
})

rxTest({
  # which record's covariates lag0() of a calculated variable reads at a record
  # rxode2 adds or a lag moves
  h <- "d/dt(a) <- -0.1*a\nd/dt(b) <- -0.1*b\nw <- wt\nl <- lag0(w)\nd/dt(e) <- l/10"
  ci <- c("locf", "nocb", "linear", "midpoint")
  d <- data.frame(
    time = 0:5,
    evid = c(0, 1, 0, 0, 0, 0),
    amt = c(0, 100, 0, 0, 0, 0),
    rate = c(0, -2, 0, 0, 0, 0),
    cmt = "a",
    wt = c(10, 20, 30, 50, 80, 120)
  )
  # l at t = 3, the record after the infusion's stop (2.5)
  lag3 <- function(m, d, how, ...) {
    r <- rxSolve(m, NULL, d, covsInterpolation = how, returnType = "data.frame", ...)
    r$l[r$time == 3]
  }

  test_that("a modeled infusion's stop reads its record with an alag() in the model", {
    m <- rxode2(paste0("dur(a) <- 1.5\nalag(b) <- 0.5\n", h))
    want <- c(locf = 30, nocb = 50, linear = 40, midpoint = 40)
    for (how in ci) {
      expect_equal(lag3(m, d, how, nonmem = TRUE), want[[how]], info = how)
      expect_equal(lag3(m, d, how, addlKeepsCov = TRUE, doseAtRecord = TRUE), want[[how]], info = how)
    }
  })

  test_that("an infusion's stop or a lagged arrival at a record's time does not read that record", {
    m <- rxode2(paste0("alag(a) <- 0.5\n", h))
    d$time <- 0:5
    d$wt <- c(10, 20, 30, 40, 50, 60)
    # the bolus of time 1 arrives at time 3
    bolus <- d
    bolus$rate <- 0
    m2 <- rxode2(paste0("alag(a) <- 2\n", h))
    d$rate[2] <- 100 / 1.5
    for (how in c("locf", "midpoint")) {
      want <- if (how == "locf") 30 else 35
      expect_equal(lag3(m, d, how), want, info = how)
      expect_equal(lag3(m, d, how, nonmem = TRUE), want, info = how)
      expect_equal(lag3(m2, bolus, how), want, info = how)
    }
  })

  test_that("a nocb covariate at the stop of a hand-encoded modeled infusion is the next record's, not the dose's", {
    .m <- rxode2("dur(cen) <- 2\nd/dt(cen) <- -0.002 * wt * cen\nw <- wt\nl <- lag0(w)")
    for (.own in c(20, NA)) {
      .d <- data.frame(
        time = c(0, 1, 1, 2, 4, 5),
        evid = c(0, 80101, 60101, 0, 0, 0),
        amt = c(0, 100, 100, 0, 0, 0),
        wt = c(10, 20, .own, 30, 40, 50)
      )
      .s <- as.data.frame(rxSolve(.m, NULL, .d, covsInterpolation = "nocb"))
      # (the stop is at 3, between the records at 2 and 4)
      expect_equal(.s$l[.s$time == 4], 40, info = .own)
    }
  })
})
