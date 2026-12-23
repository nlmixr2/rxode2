rxTest({
  # the row of an mtime() record reads its covariate by time, as the
  # right-hand side does
  m <- rxode2("
    mtime(tm) <- p
    mtime(tm2) <- p2
    d/dt(cen) <- -0.001 * wt * cen
    w <- wt
    l <- lag(w)
    fw <- first(wt)
    lw <- last(wt)
  ")
  ev <- data.frame(
    id = 1,
    time = c(2, 4, 6, 8, 10),
    amt = c(100, 0, 0, 0, 0),
    evid = c(1, 0, 0, 0, 0),
    wt = c(11, 22, 33, 44, 55)
  )
  obs <- c(4, 6, 8, 10)

  # covariate at time t from the data records
  wtAt <- function(t, ci) {
    at <- function(...) stats::approx(ev$time, ev$wt, t, rule = 2, ...)$y
    switch(
      ci,
      locf = at(method = "constant"),
      nocb = at(method = "constant", f = 1),
      linear = at(),
      midpoint = ifelse(
        t %in% ev$time | t < 2 | t > 10,
        at(),
        (at(method = "constant") + at(method = "constant", f = 1)) / 2
      )
    )
  }

  # mtime() between records, before the first, after the last, at a record,
  # both at one time
  times <- list(c(4.5, 7.25), c(1, 12), c(4, 8), c(6.5, 6.5), c(1.5, 1.5))

  for (ci in c("locf", "nocb", "linear", "midpoint")) {
    test_that(paste0("mtime() rows read a ", ci, " covariate by time"), {
      for (p in times) {
        s <- rxSolve(m, c(p = p[1], p2 = p[2]), ev, covsInterpolation = ci, addCov = TRUE)
        t <- sort(c(obs, p))
        expect_equal(s$time, t)
        expect_equal(s$w, wtAt(t, ci))
        expect_equal(s$wt, wtAt(t, ci))
        expect_equal(s$l[-1], wtAt(t, ci)[-length(t)])
        expect_equal(s$fw, rep(11, length(t)))
        expect_equal(s$lw, rep(55, length(t)))
      }
    })
  }

  for (ci in c("spline", "pchip")) {
    test_that(paste0("mtime() rows read a ", ci, " covariate by time"), {
      ref <- rxSolve(
        m,
        c(p = 40, p2 = 40),
        rbind(ev, data.frame(id = 1, time = c(4.5, 7.25), amt = 0, evid = 0, wt = NA)),
        covsInterpolation = ci
      )
      s <- rxSolve(m, c(p = 4.5, p2 = 7.25), ev, covsInterpolation = ci)
      expect_equal(s$w[s$time %in% c(4.5, 7.25)], ref$w[ref$time %in% c(4.5, 7.25)])
    })
  }

  test_that("each subject's mtime() rows read its own covariate", {
    ev3 <- do.call(
      rbind,
      lapply(1:3, function(i) {
        d <- ev
        d$id <- i
        d$wt <- d$wt * i
        d
      })
    )
    par <- data.frame(id = 1:3, p = c(3, 5, 9), p2 = c(11, 7, 4))
    for (ci in c("locf", "nocb", "linear")) {
      s <- rxSolve(m, par, ev3, covsInterpolation = ci, addCov = TRUE)
      for (i in 1:3) {
        d <- s[s$id == i, ]
        expect_equal(d$w, wtAt(d$time, ci) * i)
        expect_equal(d$wt, wtAt(d$time, ci) * i)
      }
    }
  })

  test_that("the states do not depend on the mtime() times", {
    # integral of the covariate over (2, 10)
    area <- c(locf = 220, nocb = 308, linear = 264, midpoint = 264)
    for (ci in names(area)) {
      for (p in times[-5]) {
        for (method in c("liblsoda", "dop853")) {
          s <- rxSolve(
            m,
            c(p = p[1], p2 = p[2]),
            ev,
            covsInterpolation = ci,
            method = method,
            atol = 1e-12,
            rtol = 1e-12
          )
          expect_equal(s$cen[s$time == 10], 100 * exp(-0.001 * area[[ci]]), tolerance = 1e-9)
        }
      }
    }
  })

  test_that("a nocb step ending at an mtime() time reads the value inside it", {
    for (method in c("rk4", "liblsoda", "dop853")) {
      s <- rxSolve(
        m,
        c(p = 3.999, p2 = 12),
        ev,
        covsInterpolation = "nocb",
        method = method,
        atol = 1e-12,
        rtol = 1e-12
      )
      expect_equal(s$cen[s$time == 10], 100 * exp(-0.308), tolerance = 1e-9)
    }
  })
})
