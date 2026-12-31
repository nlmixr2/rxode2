rxTest({
  # Forward sensitivities of a lagged steady-state dose (ss = 1 and 2) whose alag()
  # reads t: the lag is read once, at the dose record, so the lag jumps of the
  # cycle (each infusion start and stop) and of the records pushed after the
  # record read d(alag)/dp there too (rxode2#2476).  Reference: Richardson
  # differences of the solve; no observation sits on a dose, start or stop.
  .body <- "\nd/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - ke*central"
  .cs <- c("lg", "ka")
  .mod <- function(extra, o) {
    .txt <- paste0("alag(depot) <- exp(lg) * (1 + 0.01*t)", extra, .body)
    if (o == 0) rxode2(.txt) else rxode2(.txt, calcSens = .cs)
  }
  .p <- c(ka = 1.3, ke = 0.2, lg = -0.3)
  .obs <- c(0.31, 1.7, 3.3, 5.2, 8.9, 10.4, 13.1) + 0.01
  .ev <- function(ss, ii, dur, rate = 0, t0 = 24) {
    .n <- length(.obs)
    data.frame(
      id = 1,
      time = c(t0, t0 + .obs),
      evid = c(1, rep(0, .n)),
      amt = c(100, rep(0, .n)),
      ii = c(ii, rep(0, .n)),
      ss = c(ss, rep(0, .n)),
      addl = 0,
      dur = c(dur, rep(0, .n)),
      rate = c(rate, rep(0, .n)),
      cmt = "depot"
    )
  }
  .sv <- function(m, e, p) {
    as.data.frame(rxSolve(
      m,
      p,
      e,
      atol = 1e-12,
      rtol = 1e-12,
      atolSens = 1e-12,
      rtolSens = 1e-12,
      ssAtol = 1e-12,
      ssRtol = 1e-12,
      ssAtolSens = 1e-12,
      ssRtolSens = 1e-12,
      cores = 1
    ))
  }
  # the largest relative error of the first-order columns of central
  .err <- function(e, lg, extra = "") {
    .q <- .p
    .q["lg"] <- lg
    .s <- .sv(.mod(extra, 1), e, .q)
    .m <- .mod(extra, 0)
    max(vapply(
      .cs,
      function(.n) {
        .d <- function(h) {
          .a <- .b <- .q
          .a[.n] <- .a[.n] + h
          .b[.n] <- .b[.n] - h
          (.sv(.m, e, .a)$central - .sv(.m, e, .b)$central) / (2 * h)
        }
        .r <- (4 * .d(5e-4) - .d(1e-3)) / 3
        max(abs(.s[[paste0("rx__sens_central_BY_", .n, "__")]] - .r)) / max(abs(.r))
      },
      numeric(1)
    ))
  }
  # ii, dur; lag below and above ii
  .cases <- list(c(6, 2), c(12, 2), c(6, 8), c(6, 0))
  test_that("a lagged ss infusion (dur < ii, dur > ii) or bolus whose alag() reads t", {
    for (.ss in 1:2) {
      for (.lg in c(-0.3, 2)) {
        for (.c in .cases) {
          expect_lt(
            .err(.ev(.ss, .c[1], .c[2]), .lg),
            1e-7,
            label = paste("ss", .ss, "lg", .lg, paste(.c, collapse = " "))
          )
        }
      }
    }
  })
  test_that("a lagged ss infusion with a modeled rate or duration whose alag() reads t", {
    for (.ss in 1:2) {
      for (.lg in c(-0.3, 2)) {
        expect_lt(.err(.ev(.ss, 6, 0, -1), .lg, "\nrate(depot) <- 50"), 1e-7, label = paste("rate ss", .ss, .lg))
        expect_lt(.err(.ev(.ss, 6, 0, -2), .lg, "\ndur(depot) <- 2"), 1e-7, label = paste("dur ss", .ss, .lg))
      }
    }
  })
  test_that("a modeled rate or duration reads alag() at the ss record, as a data rate or duration does", {
    .q <- .p
    for (.lg in c(-0.3, 2)) {
      .q["lg"] <- .lg
      for (.ss in 1:2) {
        # a window shorter and longer than ii
        for (.rt in c(50, 10)) {
          .d <- .sv(.mod("", 0), .ev(.ss, 6, 0, .rt), .q)$central
          .r <- .sv(.mod(paste0("\nrate(depot) <- ", .rt), 0), .ev(.ss, 6, 0, -1), .q)$central
          .u <- .sv(.mod(paste0("\ndur(depot) <- ", 100 / .rt), 0), .ev(.ss, 6, 0, -2), .q)$central
          .l <- paste("ss", .ss, "lg", .lg, "rate", .rt)
          expect_equal(.r, .d, tolerance = 1e-9, label = .l)
          expect_equal(.u, .d, tolerance = 1e-9, label = .l)
        }
      }
    }
  })

  # The right-hand side reads t: the cycles of the steady state run on the time
  # since the dose, so the lag column is one shift of the state that the record
  # leaves, not a lag jump at each dose of the cycles (rxode2#3104).
  .tight <- list(
    method = "dop853",
    atol = 1e-12,
    rtol = 1e-12,
    ssAtol = 1e-11,
    ssRtol = 1e-11,
    maxSS = 1000L,
    checkModeledRateDur = FALSE
  ) # (ss = 2: the first dose)
  .solve <- function(m, p, e) do.call(rxSolve, c(list(m, p, e), .tight))
  # central difference of the columns of `cols` of model m in p[[v]]
  .fd <- function(m, p, e, v, cols) {
    .f <- function(h) {
      p[v] <- p[v] + h
      as.matrix(as.data.frame(.solve(m, p, e))[, cols, drop = FALSE])
    }
    (8 * (.f(5e-4) - .f(-5e-4)) - (.f(1e-3) - .f(-1e-3))) / 6e-3
  }
  .dose <- function(kind, cmt, ss) {
    .a <- c(
      list(amt = 48, cmt = cmt, time = 5, ii = 4, ss = ss),
      switch(
        kind,
        bolus = list(),
        rate = list(rate = 20),
        dur = list(dur = 2),
        long = list(dur = 6),
        mrate = list(rate = -1),
        mdur = list(rate = -2)
      )
    )
    .e <- if (ss == 2) et(amt = 30, cmt = cmt, time = 0) else et()
    as.data.frame(do.call(et, c(list(.e), .a)) |> et(c(5.2, 6.7, 9, 12, 14.3)))
  }
  .rhs <- "d/dt(central) <- -exp(tcl) * (1 + 0.3 * sin(t)) * central"
  .two <- paste0(
    "d/dt(depot) <- -exp(tcl + 1) * (1 + 0.3 * sin(t)) * depot\n",
    "d/dt(central) <- exp(tcl + 1) * (1 + 0.3 * sin(t)) * depot - ",
    "exp(tcl) * (1 + 0.2 * cos(t)) * central"
  )
  .cases <- list(
    one = list(body = paste0(.rhs, "\nalag(central) <- exp(tlag)"), cmt = "central", p = NULL),
    long = list(body = paste0(.rhs, "\nalag(central) <- exp(tlag + 2.5)"), cmt = "central", p = NULL),
    f = list(
      body = paste0(.rhs, "\nalag(central) <- exp(tlag + 0.5 * eta)\nf(central) <- exp(tf)"),
      cmt = "central",
      p = c(tf = -0.2, eta = 0.3)
    ),
    two = list(body = paste0(.two, "\nalag(depot) <- exp(tlag)"), cmt = "depot", p = NULL)
  )

  test_that("lag column of a steady-state dose when the right-hand side reads t (rxode2#3104)", {
    for (.n in names(.cases)) {
      for (.kind in c("bolus", "rate", "dur", "long", "mrate", "mdur")) {
        .c <- .cases[[.n]]
        .body <- .c$body
        .p <- c(tcl = -1, tlag = -0.7, .c$p)
        if (.kind == "mrate") {
          .body <- paste0(.body, "\nrate(", .c$cmt, ") <- exp(tr)")
          .p <- c(.p, tr = 3)
        }
        if (.kind == "mdur") {
          .body <- paste0(.body, "\ndur(", .c$cmt, ") <- exp(td)")
          .p <- c(.p, td = 0.6)
        }
        .m0 <- rxode2(.body)
        .m1 <- rxode2(.body, calcSens = names(.p))
        for (.ss in 1:2) {
          .e <- .dose(.kind, .c$cmt, .ss)
          .s <- .solve(.m1, .p, .e)
          for (.v in names(.p)) {
            .r <- .fd(.m0, .p, .e, .v, "central")
            expect_lt(
              max(abs(.s[[paste0("rx__sens_central_BY_", .v, "__")]] - .r)) / (max(abs(.r)) + 1e-3),
              1e-6,
              label = paste(.n, .kind, "ss", .ss, .v)
            )
          }
        }
      }
    }
  })

  test_that("lag column of a classic steady-state record that lands as a whole when the equations read t", {
    .p <- c(tcl = -1, tlag = -0.7)
    .body <- paste0(.rhs, "\nalag(central) <- exp(tlag)")
    .m0 <- rxode2(.body)
    .m1 <- rxode2(.body, calcSens = names(.p))
    for (.evid in c(110, 120)) {
      .e <- data.frame(
        time = c(0, 3, 4, 6, 8, 12),
        evid = c(101, .evid, 0, 0, 0, 0),
        amt = c(30, 40, 0, 0, 0, 0),
        ii = c(0, 5, 0, 0, 0, 0),
        cmt = "central"
      )
      .r <- .fd(.m0, .p, .e, "tlag", "central")
      expect_lt(
        max(abs(.solve(.m1, .p, .e)$rx__sens_central_BY_tlag__ - .r)) / max(abs(.r)),
        1e-6,
        label = paste("evid", .evid)
      )
    }
  })

  test_that("second and third order lag columns of a steady-state dose (rxode2#3104)", {
    .p <- c(tcl = -1, tlag = -0.7)
    .cs <- names(.p)
    # the right-hand side reads t: second order (third order is refused); it does not: third order too
    for (.o in 2:3) {
      .body <- if (.o == 2) .rhs else "d/dt(central) <- -exp(tcl) * central"
      .body <- paste0(.body, "\nalag(central) <- exp(tlag)")
      .lo <- if (.o == 2) rxode2(.body, calcSens = .cs) else rxode2(.body, calcSens = .cs, calcSens2 = .cs)
      .hi <- if (.o == 2) {
        rxode2(.body, calcSens = .cs, calcSens2 = .cs)
      } else {
        rxode2(.body, calcSens = .cs, calcSens2 = .cs, calcSens3 = .cs)
      }
      .mid <- if (.o == 2) "tlag" else "tlag_BY_tlag"
      for (.kind in c("bolus", "rate", "dur", "long")) {
        for (.ss in 1:2) {
          .e <- .dose(.kind, "central", .ss)
          .s <- .solve(.hi, .p, .e)
          for (.v in .cs) {
            .col <- paste0("rx__sens_central_BY_", .mid, "__")
            .r <- .fd(.lo, .p, .e, .v, .col)
            .an <- .s[[paste0("rx__sens_central_BY_", .mid, "_BY_", .v, "__")]]
            expect_lt(
              max(abs(.an - .r)) / (max(abs(.r)) + 1e-3),
              1e-6,
              label = paste("order", .o, .kind, "ss", .ss, .v)
            )
          }
        }
      }
    }
  })

  test_that("second order of f(), rate() and dur() of a steady-state dose whose equations read t (rxode2#3135)", {
    .kinds <- list(
      bolus = list(line = "", p = NULL, dose = list()),
      rate = list(line = "", p = NULL, dose = list(rate = 20)),
      long = list(line = "", p = NULL, dose = list(dur = 6)),
      mrate = list(line = "\nrate(central) <- exp(tr)", p = c(tr = 3), dose = list(rate = -1)),
      mdur = list(line = "\ndur(central) <- exp(td)", p = c(td = 0.5), dose = list(rate = -2)),
      longMrate = list(line = "\nrate(central) <- exp(tr)", p = c(tr = 1.9), dose = list(rate = -1)),
      longMdur = list(line = "\ndur(central) <- exp(td)", p = c(td = 1.8), dose = list(rate = -2))
    )
    for (.k in names(.kinds)) {
      .p <- c(tcl = -1, tf = 0.2, .kinds[[.k]]$p)
      .body <- paste0(.rhs, "\nf(central) <- exp(tf)", .kinds[[.k]]$line)
      .lo <- rxode2(.body, calcSens = names(.p))
      .hi <- rxode2(.body, calcSens = names(.p), calcSens2 = names(.p))
      for (.ss in 1:2) {
        .a <- c(list(amt = 48, cmt = "central", time = 5, ii = 4, ss = .ss), .kinds[[.k]]$dose)
        .e <- if (.ss == 2) et(amt = 30, cmt = "central", time = 0) else et()
        .e <- as.data.frame(do.call(et, c(list(.e), .a)) |> et(c(5.2, 6.7, 9, 12)))
        .s <- .solve(.hi, .p, .e)
        for (.b in names(.p)) {
          .first <- paste0("rx__sens_central_BY_", names(.p), "__")
          .r <- .fd(.lo, .p, .e, .b, .first)
          for (.i in seq_along(.p)) {
            .v <- names(.p)[c(.i, match(.b, names(.p)))]
            .an <- .s[[paste0("rx__sens_central_BY_", .v[1], "_BY_", .v[2], "__")]]
            if (is.null(.an)) {
              .an <- .s[[paste0("rx__sens_central_BY_", .v[2], "_BY_", .v[1], "__")]]
            }
            expect_lt(
              max(abs(.an - .r[, .i])) / (max(abs(.r[, .i])) + 1),
              1e-6,
              label = paste(.k, "ss", .ss, .v[1], .v[2])
            )
          }
        }
      }
    }
  })
})
rxTest({
  test_that("second-order terms of a steady-state dose under equations that read the time since it", {
    .one <- function(line, rate) {
      .m <- rxode2(
        paste0("d/dt(A) = -0.1*(1 + 0.1*tad0()^2)*A\n", line),
        calcSens = "p",
        calcSens2 = "p"
      )
      .e <- data.frame(time = c(10, 10.5, 11.5, 13, 15), evid = c(1, 0, 0, 0, 0), amt = c(100, 0, 0, 0, 0))
      .e$rate <- c(rate, 0, 0, 0, 0)
      .e$ii <- c(6, 0, 0, 0, 0)
      .e$ss <- c(1, 0, 0, 0, 0)
      .s <- function(p) {
        as.data.frame(rxSolve(.m, c(p = p), .e, atol = 1e-12, rtol = 1e-12, ssAtol = 1e-12, ssRtol = 1e-12))
      }
      .d <- function(h) (.s(0.1 + h)$rx__sens_A_BY_p__ - .s(0.1 - h)$rx__sens_A_BY_p__) / (2 * h)
      expect_equal(.s(0.1)$rx__sens_A_BY_p_BY_p__, (4 * .d(1e-3) - .d(2e-3)) / 3, tolerance = 1e-6, info = line)
    }
    .one("dur(A) = 2*exp(p)", -2)
    .one("rate(A) = 40*exp(p)", -1)
    .one("dur(A) = 2*exp(p)\nalag(A) = 0.7", -2)
  })

  test_that("a third-order term of a lag whose lower derivatives are 0 at a steady-state dose", {
    .m <- rxode2(
      "d/dt(A) = -0.3*A\nalag(A) = 1 + p^3",
      calcSens = "p",
      calcSens2 = "p",
      calcSens3 = "p"
    )
    .e <- data.frame(time = c(0, 2, 3.5, 5), evid = c(1, 0, 0, 0), amt = c(100, 0, 0, 0))
    .e$ii <- c(6, 0, 0, 0)
    .e$ss <- c(1, 0, 0, 0)
    .s <- as.data.frame(rxSolve(.m, c(p = 0), .e, atol = 1e-12, rtol = 1e-12, ssAtol = 1e-12, ssRtol = 1e-12))
    # A(t - alag): d3 A / dp3 = -6 dA/dt
    expect_equal(.s$rx__sens_A_BY_p_BY_p_BY_p__, 6 * 0.3 * .s$A, tolerance = 1e-6)
  })
})
