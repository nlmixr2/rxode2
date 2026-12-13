rxTest({
  # Forward sensitivities of a steady-state infusion (ss = 1 and 2) with a duration
  # from the data, into a compartment with a modeled alag() and an f() that reads t
  # or a linearly interpolated covariate: f() is read at the lagged start, so the
  # rate moves with the lag and dF/dp is read there (rxode2#2299).  Reference:
  # Richardson differences of the solve; no observation sits on an infusion start or stop.
  .body <- "\nalag(depot) <- lg\nd/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - ke*central"
  .cs <- c("lg", "tf", "ka")
  .mod <- function(f, o) {
    .txt <- paste0("f(depot) <- ", f, .body)
    if (o == 0) {
      rxode2(.txt)
    } else if (o == 1) {
      rxode2(.txt, calcSens = .cs)
    } else {
      rxode2(.txt, calcSens = .cs, calcSens2 = .cs)
    }
  }
  .fs <- c(t = "exp(tf + 0.02*t)", cov = "exp(tf + 0.02*WT)")
  .p <- c(ka = 1.3, ke = 0.2, lg = 0.7, tf = 0.1)
  .obs <- c(0.31, 1.7, 3.3, 5.2, 8.9, 10.4, 13.1) + 0.01
  .ev <- function(ss, ii, dur, t0 = 24) {
    .n <- length(.obs)
    .tm <- c(t0, t0 + .obs)
    data.frame(
      id = 1,
      time = .tm,
      evid = c(1, rep(0, .n)),
      amt = c(100, rep(0, .n)),
      ii = c(ii, rep(0, .n)),
      ss = c(ss, rep(0, .n)),
      addl = 0,
      dur = c(dur, rep(0, .n)),
      cmt = "depot",
      WT = 70 + 1.5 * (.tm - t0)
    )
  }
  .sv <- function(m, e, p, ...) {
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
      covsInterpolation = "linear",
      cores = 1,
      ...
    ))
  }
  # the largest relative error of the first-order columns of central
  .err <- function(f, ss, cc, ...) {
    .e <- .ev(ss, cc[1], cc[2])
    .q <- .p
    .q["lg"] <- cc[3]
    .s <- .sv(.mod(f, 1), .e, .q, ...)
    .m <- .mod(f, 0)
    max(vapply(
      c("lg", "tf", "ka"),
      function(.n) {
        .d <- function(h) {
          .a <- .b <- .q
          .a[.n] <- .a[.n] + h
          .b[.n] <- .b[.n] - h
          (.sv(.m, .e, .a, ...)$central - .sv(.m, .e, .b, ...)$central) / (2 * h)
        }
        .r <- (4 * .d(5e-4) - .d(1e-3)) / 3
        max(abs(.s[[paste0("rx__sens_central_BY_", .n, "__")]] - .r)) / max(abs(.r))
      },
      numeric(1)
    ))
  }
  # dur < ii, dur > ii, lag < ii, lag > ii
  .cases <- list(c(6, 2, 0.7), c(6, 8, 0.7), c(6, 2, 7), c(12, 8, 7), c(6, 8, 13))
  test_that("first order: the lag, f() and ka columns of a lagged ss data-duration infusion, f() reading t", {
    for (.ss in 1:2) {
      for (.c in .cases) {
        expect_lt(.err(.fs[["t"]], .ss, .c), 1e-7, label = paste("ss", .ss, paste(.c, collapse = " ")))
      }
    }
  })
  test_that("first order: f() reading a linearly interpolated covariate", {
    for (.ss in 1:2) {
      for (.c in .cases) {
        expect_lt(.err(.fs[["cov"]], .ss, .c), 1e-7, label = paste("ss", .ss, paste(.c, collapse = " ")))
      }
    }
  })
  test_that("a lag of 0: the lag column carries f()'s time slope from the right (rxode2#2356)", {
    # the arrival sits on the dose record, a kink: the lag moves it into the interval
    # after the record, so the reference is a one-sided (right) Richardson difference
    .m <- list(t = .mod(.fs[["t"]], 0), cov = .mod(.fs[["cov"]], 0))
    .m1 <- list(t = .mod(.fs[["t"]], 1), cov = .mod(.fs[["cov"]], 1))
    .q <- .p
    .q["lg"] <- 0
    # ss = 0: a bolus and a data-duration infusion outside steady state
    .cs <- list(c(0, 0), c(0, 2), c(1, 2), c(1, 8), c(2, 2), c(2, 8))
    for (.f in names(.fs)) {
      for (.c in .cs) {
        .ss <- .c[1]
        .dur <- .c[2]
        .e <- .ev(.ss, 6, .dur)
        .c0 <- .sv(.m[[.f]], .e, .q)$central
        .d <- function(h) {
          .a <- .q
          .a["lg"] <- h
          (.sv(.m[[.f]], .e, .a)$central - .c0) / h
        }
        .r <- 2 * .d(5e-5) - .d(1e-4)
        .s <- .sv(.m1[[.f]], .e, .q)$rx__sens_central_BY_lg__
        expect_lt(max(abs(.s - .r)) / max(abs(.r)), 1e-6, label = paste(.f, "ss", .ss, "dur", .dur))
      }
    }
  })
  test_that("a lag of 0: second order is refused as for a nonzero lag", {
    .q <- .p
    .q["lg"] <- 0
    for (.f in .fs) {
      .m2 <- .mod(.f, 2)
      for (.ss in 1:2) {
        .o <- character()
        .w <- capture_warnings(
          .o <- capture.output(
            expect_error(.sv(.m2, .ev(.ss, 6, 2), .q), "could not solve")
          )
        )
        expect_true(any(grepl("steady-state infusion with a duration from the data", c(.w, .o), fixed = TRUE)))
      }
    }
  })
  test_that("doseAtRecord = TRUE reads f() at the dose record: the lag adds nothing to its time", {
    expect_lt(.err(.fs[["t"]], 1, .cases[[1]], doseAtRecord = TRUE), 1e-7)
    expect_lt(.err(.fs[["t"]], 1, .cases[[4]], doseAtRecord = TRUE), 1e-7)
  })
  test_that("second order: refused with a solve error, never a wrong number", {
    for (.f in .fs) {
      .o <- character()
      .w <- capture_warnings(
        .o <- capture.output(
          expect_error(.sv(.mod(.f, 2), .ev(1, 6, 2), .p), "could not solve")
        )
      )
      expect_true(any(grepl("steady-state infusion with a duration from the data", c(.w, .o), fixed = TRUE)))
    }
  })
  test_that("second order: refused when f() is flat in t only at these parameters", {
    # exp(tf*t) at tf = 0 is 1, but its dF/dtf = t still moves with the lag
    .q <- .p
    .q["tf"] <- 0
    .o <- character()
    .w <- capture_warnings(
      .o <- capture.output(
        expect_error(.sv(.mod("exp(tf*t)", 2), .ev(1, 6, 2), .q), "could not solve")
      )
    )
    expect_true(any(grepl("steady-state infusion with a duration from the data", c(.w, .o), fixed = TRUE)))
  })
  test_that("the states of a lagged ss data-duration infusion read f()'s covariate at the lagged start", {
    # 80 explicit doses, every one reading the covariate where the lagged start of the last one does
    for (.c in .cases) {
      .e <- .ev(1, .c[1], .c[2])
      .q <- .p
      .q["lg"] <- .c[3]
      .a <- .sv(.mod(.fs[["cov"]], 0), .e, .q)
      .w <- 70 + 1.5 * .c[3]
      .x <- rbind(
        data.frame(
          id = 1,
          time = 24 - .c[1] * 0:79,
          evid = 1,
          amt = 100,
          ii = 0,
          ss = 0,
          addl = 0,
          dur = .c[2],
          cmt = "depot",
          WT = 0
        ),
        data.frame(
          id = 1,
          time = .e$time[-1],
          evid = 0,
          amt = 0,
          ii = 0,
          ss = 0,
          addl = 0,
          dur = 0,
          cmt = "depot",
          WT = 0
        )
      )
      .b <- .sv(rxode2(paste0("f(depot) <- exp(tf + 0.02*", .w, ")", .body)), .x[order(.x$time), ], .q)
      .b <- .b[.b$time %in% .e$time[-1], ]
      expect_lt(
        max(abs(.a$central[.a$time %in% .e$time[-1]] / .b$central - 1)),
        1e-8,
        label = paste(.c, collapse = " ")
      )
    }
  })
})
