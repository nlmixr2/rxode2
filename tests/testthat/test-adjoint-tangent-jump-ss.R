# The jumps of the eta tangents at the dosing records (helper-adjoint-tangent-jump.R): steady state
rxTest({
  test_that("steady state: an eta in each modifier, for every engine", {
    # (one interval of the regimen is a list of the same entries: boluses, starts, stops, and the infusions that run)
    .me <- c(.tjM, "ros4s", "radauiia5s")
    .fd <- function(base, dirs, cs, e, me = .me) {
      .r <- .tjBoth(
        base,
        dirs,
        cs,
        .tjEv(e),
        fd = TRUE,
        fwd2 = FALSE,
        me = me,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 20000L
      )
      expect_equal(as.integer(.r$ok), 1L, info = base)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-6, label = paste(deparse(as.data.frame(e)[1, ]), collapse = ""))
    }
    .fl <- paste0(.tjOne, .tjF, .tjL)
    .ce <- c("tcl", "tF", "tlag", "eta.F", "eta.lag")
    .pre <- et(amt = 50, cmt = "cent")
    for (.s in 1:3) {
      .fd(.fl, c("eta.F", "eta.lag"), .ce, et(.pre, time = 0.6, amt = 30, cmt = "cent", ss = .s, ii = 6))
      # shorter and longer than the interval, and as long as it
      for (.d in c(2, 6, 14)) {
        .fd(.fl, c("eta.F", "eta.lag"), .ce, et(.pre, time = 0.6, amt = 60, dur = .d, cmt = "cent", ss = .s, ii = 6))
      }
      .fd(.fl, c("eta.F", "eta.lag"), .ce, et(.pre, time = 0.6, amt = 60, rate = 25, cmt = "cent", ss = .s, ii = 6))
    }
    .fd(
      paste0(.tjOne, .tjR, .tjL),
      c("eta.r", "eta.lag"),
      c("tcl", "trate", "tlag", "eta.r", "eta.lag"),
      et(amt = 60, rate = -1, cmt = "cent", ss = 1, ii = 6)
    )
    .fd(
      paste0(.tjOne, .tjD, .tjL),
      c("eta.d", "eta.lag"),
      c("tcl", "tdur", "tlag", "eta.d", "eta.lag"),
      et(amt = 60, rate = -2, cmt = "cent", ss = 2, ii = 6)
    )
  })

  test_that("the lag of a steady-state infusion reads a covariate that changes before it lands", {
    # (nothing between the landing, at 1.15, and the stop: the stop's own record would read the other value)
    .t <- c(0.25, 0.9, 4.7, 6.3)
    for (.s in 1:3) {
      .e <- as.data.frame(et(time = 0.6, amt = 60, rate = 25, cmt = "cent", ss = .s, ii = 6) |> et(.t))
      .e$WT <- ifelse(.e$time == 0.9, 60, 80)
      .r <- .tjBoth(
        paste0(.tjOne, "\nalag(cent) <- exp(tlag + eta.lag)*(WT/70)^0.4"),
        c("eta.cl", "eta.lag"),
        c("tcl", "tlag", "eta.cl", "eta.lag"),
        .e,
        tobs = .t,
        fd = TRUE,
        fwd2 = FALSE,
        me = c(.tjM, "ros4s", "radauiia5s"),
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 20000L
      )
      expect_equal(as.integer(.r$ok), 1L, info = .s)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-6, label = .s)
    }
  })

  test_that("an ss = 2 record in classic form, which its lag moves as a whole", {
    # (evid 120, 10120: ss = 2, a bolus and an infusion)
    .ev <- function(...) {
      .d <- rbind(
        data.frame(time = 0, evid = 101, amt = 100, ii = 0),
        ...,
        data.frame(time = .tjObs, evid = 0, amt = 0, ii = 0)
      )
      .d[order(.d$time), ]
    }
    .bol <- data.frame(time = 3, evid = 120, amt = 60, ii = 4)
    .L <- list(
      bolus = .ev(.bol),
      infusion = .ev(data.frame(time = c(3, 4.5), evid = 10120, amt = c(30, -30), ii = 4)),
      `into an infusion` = .ev(data.frame(time = c(2.6, 6), evid = 10101, amt = c(20, -20), ii = 0), .bol)
    )
    for (.n in names(.L)) {
      .r <- .tjBoth(
        paste0(.tjOne, .tjL),
        c("eta.cl", "eta.lag"),
        c("tcl", "tvm", "tlag", "eta.cl", "eta.lag"),
        .L[[.n]],
        fd = TRUE,
        fwd2 = FALSE,
        me = c(.tjM, "ros4s", "radauiia5s"),
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 20000L
      )
      expect_equal(as.integer(.r$ok), 1L, info = .n)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-6, label = .n)
    }
  })

  test_that("a lagged steady-state infusion that lasts ii and whose end moves", {
    .p <- .tjP
    .p["tdur"] <- log(4) + 0.1
    .r <- .tjBoth(
      paste0(.tjOne, .tjD, .tjL),
      c("eta.d", "eta.lag"),
      c("tcl", "tdur", "tlag", "eta.d", "eta.lag"),
      .tjEv(et(time = 0.6, amt = 60, rate = -2, cmt = "cent", ss = 1, ii = 4)),
      p = .p,
      fd = TRUE,
      fwd2 = FALSE,
      me = c("dop853s", "ros4s", "radauiia5s"),
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxSS = 20000L
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-5) # (the differences step over the change from one to two infusions)
  })

  test_that("a constant steady-state infusion with an eta in its lag lands on a covariate that moves", {
    .e <- as.data.frame(.tjEv(et(time = 0.4, amt = 0, rate = 23, cmt = "cent", ss = 1)))
    .e$WT <- 0.7 + 0.09 * .e$time
    .r <- .tjBoth(
      paste0(sub("cl / v * cent", "cl / v * WT * cent", .tjOne, fixed = TRUE), .tjL),
      c("eta.cl", "eta.lag"),
      c("tcl", "tlag", "eta.cl", "eta.lag"),
      .e,
      fd = TRUE,
      fwd2 = FALSE,
      covsInterpolation = "linear",
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxSS = 20000L
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-6)
  })

  test_that("an eta in the lag of a steady-state dose when the equations read the time (rxode2#3104)", {
    .m <- paste0(sub("cl / v * cent", "cl / v * (1 + 0.3 * sin(t)) * cent", .tjOne, fixed = TRUE), .tjL)
    for (.s in 1:2) {
      .r <- .tjBoth(
        .m,
        c("eta.cl", "eta.lag"),
        c("tcl", "tlag", "eta.cl", "eta.lag"),
        .tjEv(et(amt = 50, cmt = "cent") |> et(time = 0.6, amt = 30, cmt = "cent", ss = .s, ii = 6)),
        fd = TRUE,
        fwd2 = FALSE,
        me = c(.tjM, "ros4s", "radauiia5s"),
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 20000L
      )
      expect_equal(as.integer(.r$ok), 1L, info = paste("ss", .s))
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-6, label = paste("ss", .s))
    }
  })

  test_that("a constant steady-state infusion with an eta in its lag", {
    .r <- .tjBoth(
      paste0(.tjOne, .tjL),
      c("eta.cl", "eta.lag"),
      c("tcl", "tvm", "tlag", "eta.cl", "eta.lag"),
      .tjEv(et(amt = 0, rate = 20, cmt = "cent", ss = 1)),
      fd = TRUE,
      fwd2 = FALSE,
      me = c(.tjM, "ros4s", "radauiia5s"),
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxSS = 20000L
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-6)
  })

  test_that("a lag with an eta and a linear covariate, in data whose time starts again", {
    .ev <- data.frame(
      time = c(0, 0.9, 5, 0, 0, 0.4, 0.9, 2.45, 6.3),
      evid = c(1, 0, 0, 3, 1, 0, 0, 0, 0),
      amt = c(100, 0, 0, 0, 60, 0, 0, 0, 0),
      cmt = "cent",
      WT = c(0.7, 0.8, 1.4, 0.9, 0.9, 1, 1.05, 1.3, 1.6)
    )
    .r <- .tjBoth(
      paste0(sub("cl / v * cent", "cl / v * WT * cent", .tjOne, fixed = TRUE), .tjL),
      c("eta.cl", "eta.lag"),
      c("tcl", "tlag", "eta.cl", "eta.lag"),
      .ev,
      tobs = .ev$time[.ev$evid == 0],
      fd = TRUE,
      fwd2 = FALSE,
      me = c(.tjM, "ros4s", "radauiia5s"),
      covsInterpolation = "linear"
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
  })

  test_that("a steady-state bolus whose search stops early, with and without a lag", {
    # (the search starts from a state that holds the first dose)
    for (.x in list(.tjF, paste0(.tjF, "\nalag(cent) <- exp(tlag)"))) {
      .r <- .tjBoth(
        paste0(.tjOne, .x),
        "eta.F",
        c("tcl", "tF", if (grepl("alag", .x)) "tlag", "eta.F"),
        .tjEv(et(amt = 50, cmt = "cent") |> et(amt = 60, time = 0.6, cmt = "cent", ss = 1, ii = 6)),
        fd = TRUE,
        fwd2 = FALSE,
        me = c(.tjM, "ros4s", "radauiia5s"),
        minSS = 2L,
        maxSS = 3L
      )
      expect_equal(as.integer(.r$ok), 1L)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
    }
  })

  test_that("an accumulator next to a lagged steady-state dose with f()", {
    # (it holds every dose of the search, also the first one)
    for (.x in list(et(amt = 60, cmt = "cent", ss = 1, ii = 6), et(amt = 60, cmt = "cent", dur = 2, ss = 1, ii = 6))) {
      .r <- .tjBoth(
        paste0(.tjOne, "\nd/dt(auc) <- cent", .tjF, "\nalag(cent) <- exp(tlag)"),
        "eta.F",
        c("tcl", "tF", "tlag", "eta.F"),
        .tjEv(.x),
        fd = TRUE,
        fwd2 = FALSE,
        me = c(.tjM, "ros4s", "radauiia5s"),
        minSS = 2L,
        maxSS = 5L
      )
      expect_equal(as.integer(.r$ok), 1L)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
    }
  })

  test_that("an eta in a lag of exactly one interval: an infusion starts at the steady-state record itself", {
    .b <- paste0(.tjOne, .tjF, "\nalag(cent) <- 6 * exp(eta.lag - 0.1)")
    .e <- .tjEv(
      et(amt = 50, cmt = "cent") |> et(time = 8, amt = 50, rate = 15, cmt = "cent", ii = 6, ss = 1),
      8 + .tjObs
    )
    .r <- .tjBoth(
      .b,
      c("eta.cl", "eta.lag"),
      c("tcl", "tF", "eta.cl", "eta.lag"),
      .e,
      8 + .tjObs,
      fd = TRUE,
      fwd2 = FALSE
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
  })

  test_that("a lagged dose switches a compartment on whose right-hand side is zero there", {
    # (the jump of the state is zero with th = 0, those of its tangents are not)
    .b <- "k <- 0.3 * exp(eta.cl)
      d/dt(cent) <- th + eta.b - k * cent
      f(cent) <- exp(tF)
      alag(cent) <- exp(tlag + eta.lag)"
    .p <- c(th = 0, tF = -0.1, tlag = -0.6, eta.cl = 0.1, eta.b = 0, eta.lag = 0.1)
    .d <- c("eta.b", "eta.lag", "eta.cl")
    for (.x in list(list(), list(rate = 40), list(dur = 2))) {
      .e <- do.call(et, c(list(time = 1.5, amt = 100, cmt = "cent"), .x)) |>
        et(time = 1, evid = 2, cmt = "-cent")
      .r <- .tjBoth(
        .b,
        .d,
        c("th", "tlag", "tF", .d),
        .tjEv(.e),
        p = .p,
        fd = TRUE,
        me = c(.tjM, "ros4s", "radauiia5s")
      )
      expect_equal(as.integer(.r$ok), 1L)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
      expect_lt(.tjErr(.r$ref, .r$fd), 1e-7)
    }
  })
})
