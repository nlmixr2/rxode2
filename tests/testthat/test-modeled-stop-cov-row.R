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
    m <- list(dur = rxode2(paste0("dur(cen) <- 2\n", b)),
              rate = rxode2(paste0("rate(cen) <- 50\n", b)))
    rate <- c(dur = -2, rate = -1)
    # the infusion from 1 stops at 3, with another record inside it
    d <- data.frame(time = 0:5, evid = c(0, 1, 0, 0, 0, 0),
                    amt = c(0, 100, 0, 0, 0, 0), rate = 0, wt = 10 * 1:6)
    want <- list(locf = 30, nocb = 40, linear = 40, midpoint = 35)
    for (k in names(m)) {
      d$rate[2] <- rate[[k]]
      for (ci in names(want)) {
        s <- rxSolve(m[[k]], NULL, d, covsInterpolation = ci,
                     returnType = "data.frame")
        expect_equal(s$l, c(0, 20, want[[ci]], 40, 50), info = paste(k, ci))
      }
    }
    # a second stop at the time the next modeled dose starts: the record of
    # that dose is walked first, and the stop keeps its covariate
    m2 <- rxode2("dur(a) <- 4\ndur(b) <- 3\nd/dt(a) <- -0.1 * a\nd/dt(b) <- -0.1 * b
      w <- wt\nl <- lag0(w)")
    d <- data.frame(time = c(0, 2, 4, 5, 7, 9), evid = c(0, 1, 0, 1, 0, 0),
                    amt = c(0, 100, 0, 100, 0, 0), cmt = c(1, 2, 1, 1, 1, 1),
                    rate = c(0, -2, 0, -2, 0, 0), wt = 10 * 1:6)
    for (ci in c("locf", "nocb", "linear", "midpoint")) {
      s <- rxSolve(m2, NULL, d, covsInterpolation = ci, returnType = "data.frame")
      expect_equal(s$l[s$time == 7], 40, info = ci)
    }
  })
})
