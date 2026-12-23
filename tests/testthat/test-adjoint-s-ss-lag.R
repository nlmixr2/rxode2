rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # The one-step `s` adjoint methods across a steady-state dose into a compartment with a lag time (#2218): the record's
  # state is the periodic one before the dose, which arrives lag (mod ii) into the period; lag > ii also brings the
  # earlier periods' doses after the record.  Against Richardson-extrapolated central differences of plain dop853.
  .adjFdSolve <- function(m, ev, p) {
    as.data.frame(rxSolve(
      m,
      ev,
      params = p,
      method = "dop853",
      atol = 1e-13,
      rtol = 1e-13,
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxSS = 50000
    ))
  }
  .adjFdStep <- function(m, ev, p, h0) {
    .ret <- list()
    for (.pn in names(p)) {
      .h <- max(abs(p[[.pn]]), 1) * h0
      .pu <- p
      .pd <- p
      .pu[.pn] <- .pu[.pn] + .h
      .pd[.pn] <- .pd[.pn] - .h
      .u <- .adjFdSolve(m, ev, .pu)
      .d <- .adjFdSolve(m, ev, .pd)
      for (.s in rxStateOde(m)) {
        .ret[[paste0("rx__sens_", .s, "_BY_", .pn, "__")]] <- (.u[[.s]] - .d[[.s]]) / (2 * .h)
      }
    }
    .ret
  }
  .adjFd <- function(txt, ev, p) {
    .m <- rxode2(txt)
    .a <- .adjFdStep(.m, ev, p, 1e-4)
    .b <- .adjFdStep(.m, ev, p, 5e-5)
    for (.n in names(.a)) {
      .a[[.n]] <- (4 * .b[[.n]] - .a[[.n]]) / 3
    }
    .a
  }
  .meths <- c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")
  .expectFo <- function(txt, ev, p, meth = .meths, tol = 1e-6) {
    .ref <- .adjFd(txt, ev, p)
    .sc <- max(vapply(.ref, function(x) max(abs(x)), 0))
    for (.m in meth) {
      .a <- rxSolveAdjointRk4(
        txt,
        ev,
        params = p,
        calcSens = names(p),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10,
        ssAtol = 1e-12,
        ssRtol = 1e-12,
        maxSS = 50000,
        hmin = if (.m == "rk4s") 0.001 else 0
      )
      expect_equal(nrow(.a), length(.ref[[1]]), label = .m)
      for (.n in names(.ref)) {
        expect_lt(max(abs(.a[[.n]] - .ref[[.n]])) / .sc, tol, label = paste(.m, .n))
      }
    }
  }
  .ot <- c(0.25, 0.5, 1, 2, 3, 4, 5, 6, 8, 10, 12)
  .ot2 <- c(1, 2, 3, 5, 6, 7, 9, 11, 13, 16)
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(cen) <- ka*depot - k*cen\n"
  .lgT <- paste0(.base, "alag(depot) <- lg")
  .p <- c(ka = 0.9, k = 0.25)

  test_that("a steady-state bolus with a constant lag (lag < ii, lag > ii, lag a multiple of ii)", {
    for (.lg in c("1.5", "5", "4")) {
      .expectFo(
        paste0(.base, "alag(depot) <- ", .lg),
        et(amt = 100, cmt = "depot", ii = 4, ss = 1) |> et(.ot),
        .p
      )
    }
  })

  test_that("a steady-state bolus with a modeled lag and bioavailability", {
    .ev <- et(amt = 100, cmt = "depot", ii = 4, ss = 1) |> et(.ot)
    .expectFo(.lgT, .ev, c(.p, lg = 1.3))
    .expectFo(.lgT, .ev, c(.p, lg = 5.3))
    .expectFo(paste0(.lgT, "\nf(depot) <- fd"), .ev, c(.p, lg = 1.3, fd = 0.7))
    .expectFo(paste0(.lgT, "\nf(depot) <- fd"), .ev, c(.p, lg = 5.3, fd = 0.7))
    .expectFo(
      .lgT,
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, addl = 2) |> et(.ot),
      c(.p, lg = 1.3)
    )
  })

  test_that("a lagged steady-state bolus after earlier doses (ss = 1 and ss = 2)", {
    for (.ss in 1:2) {
      for (.lg in c(1.3, 5.3)) {
        .expectFo(
          .lgT,
          et(amt = 50, cmt = "depot") |>
            et(time = 4, amt = 100, cmt = "depot", ii = 4, ss = .ss) |>
            et(.ot2),
          c(.p, lg = .lg)
        )
      }
    }
  })

  test_that("a lagged steady-state fixed-rate infusion (ss = 1)", {
    .evI <- et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = 50) |> et(.ot)
    .expectFo(paste0(.base, "alag(depot) <- 1.3"), .evI, .p)
    # lag < ii, the infusion wrapping past the period end, and lag > ii
    for (.lg in c(1.3, 3.1, 5.3)) {
      .expectFo(.lgT, .evI, c(.p, lg = .lg))
    }
    .expectFo(
      .lgT,
      et(amt = 50, cmt = "depot") |>
        et(time = 4, amt = 100, cmt = "depot", ii = 4, ss = 1, rate = 50) |>
        et(.ot2),
      c(.p, lg = 1.3)
    )
  })

  test_that("a lagged steady-state fixed-rate infusion stopping at ii (lag + dur == ii, #2575)", {
    # the stop ends the period, so the record's state is the one after it; no observation sits on a start or stop
    .mL <- c(.meths, "liblsodaadj")
    .otS <- c(0.25, 0.5, 1, 3, 5, 7, 9, 11, 13)
    .evI <- et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = 50) |> et(.otS)
    for (.lg in c(2, 6)) {
      .expectFo(.lgT, .evI, c(.p, lg = .lg), meth = .mL)
    }
    for (.lg in c(2, 6)) {
      .expectFo(
        .lgT,
        et(amt = 50, cmt = "depot") |>
          et(time = 4, amt = 100, cmt = "depot", ii = 4, ss = 1, rate = 50) |>
          et(c(1, 3, 5, 7, 9, 11, 13)),
        c(.p, lg = .lg),
        meth = .mL
      )
    }
    # lag + dur is ii only to rounding (0.1 + 0.2 is not 0.3)
    .expectFo(
      .lgT,
      et(amt = 100, cmt = "depot", ii = 0.3, ss = 1, rate = 500) |> et(c(0.05, 0.15, 0.25, 0.35, 0.5, 0.7, 0.9)),
      c(.p, lg = 0.1),
      meth = .mL
    )
    # and just below it (0.7 + 0.1 is under 0.8)
    .expectFo(
      .lgT,
      et(amt = 100, cmt = "depot", ii = 0.8, ss = 1, rate = 1000) |> et(c(0.05, 0.3, 0.75, 0.85, 1.2, 1.7)),
      c(.p, lg = 0.7),
      meth = .mL
    )
  })

  test_that("a lagged steady-state infusion lasting longer than ii (ss = 1)", {
    # n earlier infusions run through the whole period; one starts at lag and one stops at lag + dur (modulo ii)
    .txt <- paste0("d/dt(cen) <- -k*cen - vm*cen/(5 + cen)\nalag(cen) <- exp(tl)")
    for (.lg in c(0.5, 2.7, 5.2)) {
      .p2 <- c(k = 0.25, vm = 0.4, tl = log(.lg))
      # 1.5, 2 (a constant rate) and 2.6 intervals long; by rate and by duration; first in the record and after a dose
      for (.d in c(6, 8, 10.4)) {
        .e <- et(amt = 10 * .d, rate = 10, ii = 4, ss = 1, cmt = "cen") |> et(.ot + 0.03)
        .expectFo(.txt, .e, .p2, c("liblsodaadj", .meths))
      }
      .e <- et(amt = 60, dur = 6, ii = 4, ss = 1, cmt = "cen") |> et(.ot + 0.03)
      .expectFo(.txt, .e, .p2, c("liblsodaadj", .meths))
      .e <- et(amt = 20, cmt = "cen") |>
        et(amt = 60, time = 3.3, rate = 10, ii = 4, ss = 1, cmt = "cen") |>
        et(.ot2 + 0.03)
      .expectFo(.txt, .e, .p2, c("liblsodaadj", .meths))
    }
  })
  test_that("a lagged steady-state infusion with a modeled f(), and one with ss = 2", {
    .expectFo(
      paste0(.lgT, "\nf(depot) <- fd"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = 50) |> et(.ot),
      c(.p, lg = 1.3, fd = 0.7)
    )
    .expectFo(
      .lgT,
      et(amt = 50, cmt = "depot") |>
        et(time = 4, amt = 100, cmt = "depot", ii = 4, ss = 2, rate = 50) |>
        et(c(1, 5, 9)),
      c(.p, lg = 1.3)
    )
  })

  test_that("a modeled rate() / dur() steady-state infusion on every s method, stiff fills included (#2218)", {
    .expectFo(
      paste0(.base, "rate(depot) <- rr"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |> et(.ot),
      c(.p, rr = 60)
    )
    .expectFo(
      paste0(.base, "dur(depot) <- dd"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -2) |> et(.ot),
      c(.p, dd = 1.5)
    )
    .expectFo(
      paste0(.base, "dur(depot) <- dd"),
      et(amt = 50, cmt = "depot", rate = -2) |>
        et(time = 4, amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -2) |>
        et(.ot2),
      c(.p, dd = 1.5)
    )
  })

  test_that("a record that lands later as a whole (ssAtDoseTime = FALSE), its infusion as long as ii and not", {
    .fo <- function(ev, p, base = "d/dt(cen) <- -kel*cen - vm*cen/(5 + cen)\nalag(cen) <- tlag") {
      .m <- rxode2(base)
      .y <- function(p) {
        as.data.frame(rxSolve(
          .m,
          ev,
          params = p,
          ssAtDoseTime = FALSE,
          atol = 1e-12,
          rtol = 1e-12,
          ssAtol = 1e-13,
          ssRtol = 1e-13,
          maxSS = 50000
        ))$cen
      }
      for (.me in c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")) {
        .a <- rxSolveAdjointRk4(
          base,
          ev,
          params = p,
          calcSens = names(p),
          method = .me,
          ssAtDoseTime = FALSE,
          atol = 1e-11,
          rtol = 1e-11,
          ssAtol = 1e-12,
          ssRtol = 1e-12,
          maxSS = 50000
        )
        for (.n in names(p)) {
          .d <- function(h) {
            p[.n] <- p[.n] + h
            p
          }
          .fd <- (8 * (.y(.d(1e-3)) - .y(.d(-1e-3))) - (.y(.d(2e-3)) - .y(.d(-2e-3)))) / 12e-3
          expect_lt(max(abs(.a[[paste0("rx__sens_cen_BY_", .n, "__")]] - .fd)), 1e-5, label = paste(.me, .n))
        }
      }
      .a
    }
    .t <- c(1, 3, 5, 9, 13, 14.5, 17, 25)
    .p <- c(kel = 0.2, tlag = 2, vm = 0.4)
    for (.s in 1:2) {
      for (.r in c(10, 30, 7)) {
        # as long as ii, shorter and longer
        .e <- if (.s == 2) et(amt = 40, cmt = "cen", time = 0.5) else et()
        .fo(.e |> et(amt = 120, rate = .r, ii = 12, ss = .s, cmt = "cen") |> et(.t), .p)
      }
    }
    # a bolus with an f(): its dose is in the steady state, once
    .b <- "d/dt(cen) <- -kel*cen - vm*cen/(5 + cen)\nalag(cen) <- tlag\nf(cen) <- fd"
    for (.s in 1:2) {
      .fo(
        et(amt = 40, cmt = "cen", time = 0.5) |> et(amt = 120, ii = 12, ss = .s, cmt = "cen") |> et(.t),
        c(.p, fd = 0.7),
        .b
      )
    }
    # a constant infusion, which ends at its record
    .fo(et(amt = 0, rate = 20, ss = 1, cmt = "cen") |> et(.t), .p)
    .fo(
      et(amt = 0, rate = -1, ss = 1, cmt = "cen") |> et(.t),
      c(.p, rr = 15),
      "d/dt(cen) <- -kel*cen - vm*cen/(5 + cen)\nalag(cen) <- tlag\nrate(cen) <- rr"
    )
    # the state is constant until the infusion ends: it does not know the lag
    .a <- .fo(
      et(amt = 120, rate = 10, ii = 12, ss = 1, cmt = "cen") |> et(5),
      c(kel = 0.2, tlag = 2),
      "d/dt(cen) <- -kel*cen\nalag(cen) <- tlag"
    )
    expect_lt(abs(.a$rx__sens_cen_BY_tlag__), 1e-6)
  })

  test_that("an observation before a lagged steady-state infusion of its time (tieOrder = \"data\") does not see it", {
    .m <- "d/dt(cen) <- -kel*cen\nalag(cen) <- tlag"
    .p <- c(kel = 0.2, tlag = 12) # (a lag of whole intervals: an infusion starts at the record)
    for (.r in c(10, 30, 7)) {
      .ev <- data.frame(
        time = c(0, 1, 1, 4, 9),
        evid = c(1, 0, 1, 0, 0),
        amt = c(50, 0, 120, 0, 0),
        rate = c(0, 0, .r, 0, 0),
        ii = c(0, 0, 12, 0, 0),
        ss = c(0, 0, 1, 0, 0),
        cmt = "cen"
      )
      .ref <- NULL
      for (.me in c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")) {
        .a <- rxSolveAdjointRk4(
          .m,
          .ev,
          params = .p,
          calcSens = names(.p),
          method = .me,
          tieOrder = "data",
          atol = 1e-11,
          rtol = 1e-11,
          ssAtol = 1e-12,
          ssRtol = 1e-12,
          maxSS = 50000
        )
        # the bolus at 0 lands at 12: nothing is there before the steady state
        expect_equal(.a$rx__sens_cen_BY_tlag__[1], 0, tolerance = 1e-8, label = paste(.me, .r))
        expect_equal(.a$rx__sens_cen_BY_kel__[1], 0, tolerance = 1e-8, label = paste(.me, .r))
      }
    }
    # against differences, in both forms of the record; as long as ii (rate 10) and not; a lag next to a whole interval
    .mr <- rxode2(.m)
    .p <- c(kel = 0.2, tlag = 4.0001)
    for (.r in c(10, 16, 7)) {
      for (.at in c(TRUE, FALSE)) {
        .ev <- data.frame(
          time = c(1, 1, 3, 7, 9),
          evid = c(0, 1, 0, 0, 0),
          amt = c(0, 40, 0, 0, 0),
          rate = c(0, .r, 0, 0, 0),
          ii = c(0, 4, 0, 0, 0),
          ss = c(0, 1, 0, 0, 0),
          cmt = "cen"
        )
        .y <- function(p) {
          as.data.frame(rxSolve(
            .mr,
            .ev,
            params = p,
            tieOrder = "data",
            ssAtDoseTime = .at,
            atol = 1e-13,
            rtol = 1e-13,
            ssAtol = 1e-13,
            ssRtol = 1e-13,
            maxSS = 50000
          ))$cen
        }
        for (.me in c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")) {
          .a <- rxSolveAdjointRk4(
            .m,
            .ev,
            params = .p,
            calcSens = names(.p),
            method = .me,
            tieOrder = "data",
            ssAtDoseTime = .at,
            atol = 1e-11,
            rtol = 1e-11,
            ssAtol = 1e-12,
            ssRtol = 1e-12,
            maxSS = 50000
          )
          for (.n in names(.p)) {
            .d <- function(h) {
              .p[.n] <- .p[.n] + h
              .p
            }
            .fd <- (.y(.d(1e-5)) - .y(.d(-1e-5))) / 2e-5
            expect_lt(max(abs(.a[[paste0("rx__sens_cen_BY_", .n, "__")]] - .fd)), 1e-4, label = paste(.me, .n, .r, .at))
          }
        }
      }
    }
  })

  test_that("a lagged steady-state bolus with nonlinear elimination", {
    .expectFo(
      "d/dt(depot) <- -ka*depot\nd/dt(cen) <- ka*depot - vm*cen/(km + cen)\nalag(depot) <- lg",
      et(amt = 100, cmt = "depot", ii = 6, ss = 1) |> et(.ot),
      c(ka = 0.9, vm = 30, km = 20, lg = 2.1)
    )
  })

  test_that("a reset after a start or stop the steady-state solve pushed keeps its lag terms ", {
    # the reset marks every pushed infusion that started before it as ignored, also the ones already given
    .txt <- paste0("d/dt(depot) <- -k*depot\nd/dt(cen) <- k*depot - k*cen - vm*cen/(5 + cen)\nalag(cen) <- exp(tl)")
    .run <- function(.lg, .d, .reset, .cmt = "cen") {
      .e <- et(amt = 10 * .d, rate = 10, time = 1, ii = 4, ss = 1, cmt = .cmt) |>
        et(time = .reset, evid = 3) |>
        et(amt = 20, time = .reset + 0.2, cmt = "depot") |>
        et(.ot2 + 0.33)
      .expectFo(.txt, .e, c(k = 0.25, vm = 0.4, tl = log(.lg)), c("liblsodaadj", "dop853s"))
    }
    .run(0.5, 10.4, 7) # during
    .run(0.5, 10.4, 20) # after
    .run(2.7, 2, 2) # before the pushed start of a short infusion
    .run(2.7, 2, 7) # after it
    # pushed boluses (lag longer than ii)
    .e <- et(amt = 100, time = 1, ii = 4, ss = 1, cmt = "cen") |>
      et(time = 7, evid = 3) |>
      et(amt = 20, time = 7.2, cmt = "depot") |>
      et(.ot2 + 0.33)
    .expectFo(.txt, .e, c(k = 0.25, vm = 0.4, tl = log(5.3)), c("liblsodaadj", "dop853s"))
  })

  test_that("a lagged ss = 2 infusion longer than ii is exact on liblsodaadj", {
    .e <- et(amt = 20, cmt = "cen") |>
      et(amt = 104, time = 3.3, rate = 10, ii = 4, ss = 2, cmt = "cen") |>
      et(.ot2 + 0.03)
    for (.lg in c(0.5, 5.2)) {
      .expectFo(
        "d/dt(cen) <- -k*cen - vm*cen/(5 + cen)\nalag(cen) <- exp(tl)",
        .e,
        c(k = 0.25, vm = 0.4, tl = log(.lg)),
        "liblsodaadj"
      )
    }
  })

  test_that("a start or stop on the steady-state record itself is exact", {
    .txt <- paste0("d/dt(depot) <- -k*depot\nd/dt(cen) <- k*depot - k*cen - vm*cen/(5 + cen)\nalag(cen) <- exp(tl)")
    .obs <- c(1.11, 2.13, 3.17, 4.63, 5.61, 7.13, 8.77, 10.21, 13.3, 16.4)
    # duration, lag: stop on the record (10/2, 6/2), lag = ii (8, 6 and a short 2 with lag 4)
    for (.x in list(c(10, 2), c(6, 2), c(8, 4), c(6, 4), c(2, 4))) {
      for (.reset in c(0, 10)) {
        .e <- et(amt = 10 * .x[1], rate = 10, time = 1, ii = 4, ss = 1, cmt = "cen")
        if (.reset > 0) {
          .e <- .e |> et(time = .reset, evid = 3) |> et(amt = 20, time = .reset + 0.2, cmt = "depot")
        }
        .expectFo(.txt, .e |> et(.obs), c(k = 0.25, vm = 0.4, tl = log(.x[2])), c("liblsodaadj", .meths))
      }
    }
  })

  test_that("a reset at the lagged start or stop of an infusion is exact", {
    .txt <- paste0("d/dt(depot) <- -k*depot\nd/dt(cen) <- k*depot - k*cen - vm*cen/(5 + cen)\nalag(cen) <- exp(tl)")
    for (.x in list(c(1.5, 1), c(4.5, 0))) {
      .e <- et(amt = 30, rate = 10, time = 1, cmt = "cen", ii = 4 * .x[2], ss = .x[2]) |>
        et(time = .x[1], evid = 3) |>
        et(amt = 20, time = 6, cmt = "depot") |>
        et(c(2.13, 3.17, 7.13, 8.77))
      .expectFo(.txt, .e, c(k = 0.25, vm = 0.4, tl = log(0.5)), c("liblsodaadj", .meths))
    }
  })
})
