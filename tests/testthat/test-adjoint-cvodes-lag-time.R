# cvodesadj: the terms of a dose that alag() moves, against central differences of the solve
rxTest({
  .ft <- "f(cent) <- exp(tF)*(1+0.05*t)"
  .fw <- "f(cent) <- exp(tF*WT)"
  .fc <- "f(cent) <- exp(tF)"
  .lc <- "alag(cent) <- exp(tlag)"
  .lw <- "alag(cent) <- exp(tlag)*WT"
  .mk <- function(...) paste(c("d/dt(cent) <- -exp(tcl)*cent", ...), collapse = "\n")
  .ev <- function(amt = 100, evid = 1, rate = 0, dur = NULL) {
    .d <- data.frame(
      time = c(0, 1, 2, 3, 4.5, 6, 9),
      evid = c(1, evid, 0, 0, 0, 0, 0),
      amt = c(40, amt, 0, 0, 0, 0, 0),
      rate = c(0, rate, 0, 0, 0, 0, 0)
    )
    if (!is.null(dur)) {
      .d$dur <- c(0, dur, 0, 0, 0, 0, 0)
      .d$rate <- NULL
    }
    .d$WT <- round(1 + 0.2 * sin(.d$time), 3)
    .d
  }
  # val: parameter values to change; drop: times left out, where the solution has no derivative (a kink)
  .check <- function(model, ev, extra = NULL, states = "cent", p = c("tcl", "tF", "tlag"), val = NULL, drop = NULL) {
    .p <- c(tcl = -1.2, tF = -0.3, tlag = -0.5, tr = log(30), td = 0.4)
    .p[names(val)] <- val
    .p <- .p[c(p, extra)]
    .m <- rxode2(model)
    .y <- function(q) {
      as.matrix(rxSolve(
        .m,
        q,
        ev,
        method = "dop853",
        atol = 1e-13,
        rtol = 1e-13,
        covsInterpolation = "linear",
        returnType = "data.frame"
      )[, states, drop = FALSE])
    }
    .a <- as.data.frame(rxSolveAdjointRk4(
      model,
      ev,
      params = .p,
      calcSens = names(.p),
      method = "cvodesadj",
      atol = 1e-12,
      rtol = 1e-12,
      maxsteps = 500000L,
      covsInterpolation = "linear"
    ))
    for (.n in names(.p)) {
      .g <- function(d) {
        .q <- .p
        .q[.n] <- .q[.n] + d
        .y(.q)
      }
      .h <- 1e-4
      .fd <- (8 * (.g(.h) - .g(-.h)) - (.g(2 * .h) - .g(-2 * .h))) / (12 * .h)
      .got <- as.matrix(.a[, paste0("rx__sens_", states, "_BY_", .n, "__"), drop = FALSE])
      .keep <- !(.a$time %in% drop)
      expect_equal(unname(.got[.keep, ]), unname(.fd[.keep, ]), tolerance = 1e-6, info = .n)
    }
  }

  test_that("cvodesadj: an f() that reads t moves with the time alag() lands a dose at", {
    .m <- .mk(.ft, .lc)
    .check(.m, .ev())
    .check(.m, .ev(evid = 5))
    .check(.m, .ev(amt = 0.7, evid = 6))
    .check(.m, .ev(dur = 2))
    .check(.mk(.ft, .lc, "rate(cent) <- exp(tr)"), .ev(rate = -1), "tr")
    .check(.mk(.ft, .lc, "dur(cent) <- exp(td)"), .ev(rate = -2), "td")
  })

  test_that("cvodesadj: alag() is differentiated where the solve read it (a covariate)", {
    .m <- .mk(.fc, .lw)
    .check(.m, .ev())
    .check(.m, .ev(evid = 5))
    .check(.m, .ev(amt = 0.7, evid = 6))
    .check(.m, .ev(rate = 40))
    .check(.m, .ev(dur = 2))
    .check(.mk(.fc, .lw, "rate(cent) <- exp(tr)"), .ev(rate = -1), "tr")
    .check(.mk(.fc, .lw, "d/dt(eff) <- delay(cent, 1.3) - eff"), .ev(), states = c("cent", "eff"))
  })

  test_that("cvodesadj: the f() of an infusion with a data rate is read at its data time", {
    .check(.mk(.ft, .lc), .ev(rate = 40))
    .check(.mk(.fw, .lc), .ev(rate = 40))
  })

  test_that("cvodesadj: no term of a dose that a reset cancels, and a reset ends a running infusion", {
    .rst <- function(rate = 0) {
      data.frame(
        time = c(1, 1.2, 2, 3, 5, 6, 9),
        evid = c(1, 3, 0, 0, 1, 0, 0),
        amt = c(100, 0, 0, 0, 30, 0, 0),
        rate = c(rate, 0, 0, 0, 0, 0, 0),
        WT = 1
      )
    }
    .check(.mk(.fc, .lc), .rst())
    .check(.mk(.fc, "dur(cent) <- exp(td)"), .rst(-2)[, c("time", "evid", "amt", "rate")], "td", p = c("tcl", "tF"))
    .check(.mk(.fc, "rate(cent) <- exp(tr)"), .rst(-1)[, c("time", "evid", "amt", "rate")], "tr", p = c("tcl", "tF"))
    # an observation inside the window that the reset cuts
    .in <- data.frame(
      time = c(1, 1.5, 2, 3, 6),
      evid = c(1, 0, 3, 0, 0),
      amt = c(100, 0, 0, 0, 0),
      rate = c(-2, 0, 0, 0, 0)
    )
    .check(.mk(.fc, "dur(cent) <- exp(td)"), .in, "td", p = c("tcl", "tF"))
  })

  # f() is not smooth at a landing time (the WT record at 6) where nothing lands: no reason to refuse
  test_that("cvodesadj: a record that the solve does not apply lands nowhere", {
    .e <- function(evid1, t2, evid2, rate = 0) {
      .d <- data.frame(
        time = c(1, t2, 6, 7, 13, 14),
        evid = c(evid1, evid2, 0, 1, 0, 0),
        amt = c(100, 0, 0, 50, 0, 0),
        rate = c(rate, 0, 0, 0, 0, 0)
      )
      .d$WT <- ifelse(.d$time < 6, 1, 1.5)
      .d
    }
    .late <- function(ev) {
      .p <- c(tcl = -1.2, tF = -0.3, tlag = log(5))
      .m <- .mk(.fw, .lc)
      .sim <- rxode2(.m)
      .y <- function(q) {
        rxSolve(.sim, q, ev, method = "dop853", atol = 1e-13, rtol = 1e-13, returnType = "data.frame")$cent
      }
      .a <- rxSolveAdjointRk4(
        .m,
        ev,
        params = .p,
        calcSens = names(.p),
        method = "cvodesadj",
        atol = 1e-12,
        rtol = 1e-12
      )
      for (.n in names(.p)) {
        .g <- function(d) {
          .q <- .p
          .q[.n] <- .q[.n] + d
          .y(.q)
        }
        expect_equal(
          as.data.frame(.a)[[paste0("rx__sens_cent_BY_", .n, "__")]],
          (8 * (.g(1e-4) - .g(-1e-4)) - (.g(2e-4) - .g(-2e-4))) / 12e-4,
          tolerance = 1e-6,
          label = .n
        )
      }
    }
    .late(.e(1, 3, 3)) # a lagged dose that a reset cancels
    .late(.e(7, 2, 0)) # a phantom record
    .late(.e(7, 3, 3)) # a phantom record and a reset
    # the stop record of a modeled infusion that a reset cut (it would have come at 6)
    .d <- data.frame(
      time = c(1, 3, 6, 7, 8.5, 14),
      evid = c(1, 3, 0, 1, 0, 0),
      amt = c(100, 0, 0, 50, 0, 0),
      rate = c(-2, 0, 0, 0, 0, 0)
    )
    .d$WT <- ifelse(.d$time < 6, 1, 1.5)
    # (1 + alag = 2, before the reset; 2 + dur = 6)
    .check(.mk(.fw, .lc, "dur(cent) <- exp(td)"), .d, "td", val = c(tlag = 0, td = log(4)))
  })

  test_that("cvodesadj: an infusion that reads f() at its data time does not read it where it lands", {
    .d <- data.frame(
      time = c(1, 3, 4, 6, 6.5, 8, 9),
      evid = c(1, 0, 0, 2, 0, 0, 0),
      amt = c(100, 0, 0, 0, 0, 0, 0),
      rate = c(40, 0, 0, 0, 0, 0, 0),
      WT = c(1, 1, 1, 1.5, 1.5, 1.5, 1.5)
    )
    # the infusion starts on the WT record at 6, where f() jumps
    .check(.mk(.fw, .lc), .d, val = c(tlag = log(5)), drop = 6)
  })

  test_that("cvodesadj: the stop of a cancelled infusion does not close a later one", {
    .d <- data.frame(
      time = c(1, 2, 2.5, 6.5, 8),
      evid = c(1, 3, 1, 0, 0),
      amt = c(100, 0, 100, 0, 0),
      rate = c(-2, 0, -2, 0, 0)
    )
    .check(.mk(.fc, .lc, "dur(cent) <- exp(td)"), .d, "td", val = c(tlag = log(3), td = log(2)))
  })

  test_that("cvodesadj: f() = 0 still has its column (a cut dur() window, data rate and duration)", {
    .d <- data.frame(time = c(1, 1.5, 2, 3), evid = c(1, 0, 3, 0), amt = c(100, 0, 0, 0), rate = c(-2, 0, 0, 0))
    .z <- "f(cent) <- tF"
    .check(.mk(.z, "dur(cent) <- exp(td)"), .d, "td", p = c("tcl", "tF"), val = c(tF = 0))
    .check(.mk(.z), .ev(rate = 40), p = c("tcl", "tF"), val = c(tF = 0))
    .check(.mk(.z), .ev(dur = 2), p = c("tcl", "tF"), val = c(tF = 0))
    .check(.mk(.z, .lc), .ev(dur = 2), val = c(tF = 0))
  })

  test_that("cvodesadj: an f() read at the data time moves with the dose times it reads (tafd0())", {
    # two infusions of the kind, so that the first one's landing is what tafd0() counts from
    .two <- function(rate) {
      .d <- .ev(rate = rate)
      .d$rate[1] <- rate
      .d
    }
    .f <- "f(cent) <- exp(tF)*(1+0.05*tafd0(cent))"
    .check(.mk(.f, .lc), .ev(rate = 40))
    .check(.mk(.f, .lc, "rate(cent) <- exp(tr)"), .two(-1), "tr")
    .check(.mk(.f, .lc, "dur(cent) <- exp(td)"), .two(-2), "td")
  })

  test_that("cvodesadj: doses that arrive together through delay() keep their own lag derivative", {
    .d <- data.frame(time = c(1, 2, 5, 7), evid = c(1, 1, 0, 0), amt = c(100, 100, 0, 0), WT = c(1, 0.5, 0.5, 0.5))
    # both land at 3: 1 + 2 * 1 and 2 + 2 * 0.5
    .check(
      .mk("d/dt(eff) <- delay(cent, 1.3) - eff", .lw),
      .d,
      states = c("cent", "eff"),
      p = c("tcl", "tlag"),
      val = c(tlag = log(2))
    )
  })

  # under nocb the stop record reads alag() with another WT than the start: here the stop lands first, which the
  # reversal does not know (it read the window as never stopped)
  test_that("cvodesadj: an infusion whose stop arrives before its start is declined", {
    .d <- data.frame(
      time = c(1.5, 6, 7, 12),
      evid = c(1, 0, 0, 0),
      amt = c(32, 0, 0, 0),
      rate = c(32, 0, 0, 0),
      WT = c(1.3, 0.7, 0.7, 0.7)
    )
    expect_warning(
      .a <- rxSolveAdjointRk4(
        .mk(.fw, .lw),
        .d,
        params = c(tcl = -0.8, tF = -0.35, tlag = 0.8),
        calcSens = c("tcl", "tF", "tlag"),
        method = "cvodesadj",
        covsInterpolation = "nocb"
      ),
      "do not add up"
    )
    expect_true(all(is.nan(.a$rx__sens_cent_BY_tF__)))
  })
})
