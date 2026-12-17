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

  test_that("a lagged steady-state infusion with a modeled rate(), dur() or f() (#2218)", {
    .evR <- et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |> et(.ot)
    .evD <- et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -2) |> et(.ot)
    # lag < ii, the window wrapping past the period end, and lag > ii (the earlier period's dose is pushed)
    for (.lg in c(1.3, 3.3, 5.3)) {
      .expectFo(paste0(.lgT, "\nrate(depot) <- rr"), .evR, c(.p, lg = .lg, rr = 60))
      .expectFo(paste0(.lgT, "\ndur(depot) <- dd"), .evD, c(.p, lg = .lg, dd = 1.5))
      .expectFo(
        paste0(.lgT, "\nf(depot) <- fd"),
        et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = 50) |> et(.ot),
        c(.p, lg = .lg, fd = 0.7)
      )
    }
    .expectFo(
      paste0(.lgT, "\nf(depot) <- fd"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, dur = 1.5) |> et(.ot),
      c(.p, lg = 3.3, fd = 0.7)
    )
    .expectFo(paste0(.lgT, "\nrate(depot) <- rr\nf(depot) <- fd"), .evR, c(.p, lg = 3.3, rr = 60, fd = 0.7))
    .expectFo(paste0(.lgT, "\ndur(depot) <- dd\nf(depot) <- fd"), .evD, c(.p, lg = 5.3, dd = 1.5, fd = 0.7))
  })

  test_that("an interior lagged steady-state infusion with a modeled rate(), dur() or f() (#2218)", {
    .ev <- function(rate) {
      et(amt = 50, cmt = "cen") |>
        et(time = 4, amt = 100, cmt = "depot", ii = 4, ss = 1, rate = rate) |>
        et(.ot2)
    }
    for (.lg in c(1.3, 3.3, 5.3)) {
      .expectFo(paste0(.lgT, "\nrate(depot) <- rr"), .ev(-1), c(.p, lg = .lg, rr = 60))
      .expectFo(paste0(.lgT, "\nf(depot) <- fd"), .ev(50), c(.p, lg = .lg, fd = 0.7))
    }
    .expectFo(paste0(.lgT, "\ndur(depot) <- dd"), .ev(-2), c(.p, lg = 3.3, dd = 1.5))
    # another ss record after the lagged doses have run
    .expectFo(
      paste0(.lgT, "\nrate(depot) <- rr"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |>
        et(time = 5.5, amt = 30, cmt = "cen", ii = 4, ss = 1) |>
        et(c(0.5, 1.5, 2, 3, 3.5, 4, 5, 6, 8)),
      c(.p, lg = 3.3, rr = 60)
    )
    .expectFo(
      paste0(.lgT, "\nf(depot) <- fd"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = 60) |>
        et(time = 8, amt = 80, cmt = "depot", ii = 4, ss = 1, rate = 60) |>
        et(c(1, 2, 3, 5, 6.5, 7, 9, 11, 13)),
      c(.p, lg = 1.3, fd = 0.7)
    )
  })

  test_that("a lagged steady-state infusion's modeled rate() reads a covariate at the ss record (#2218)", {
    .ev <- as.data.frame(et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |> et(.ot))
    .ev$wt <- 1 + 0.1 * .ev$time
    .expectFo(paste0(.lgT, "\nrate(depot) <- rr*wt"), .ev, c(.p, lg = 1.3, rr = 60), meth = c("dop853s", "ros4s"))
  })

  test_that("the lagged steady-state infusions not reversed stop with a named reason", {
    .refused <- function(txt, ev, p) {
      .out <- utils::capture.output(
        expect_error(
          suppressWarnings(rxSolveAdjointRk4(txt, ev, params = p, calcSens = names(p), method = "rk4s")),
          "could not solve"
        )
      )
      expect_true(any(grepl("steady-state dose into a compartment with a lag time", .out)))
    }
    # a modeled window starting at the record (a lag that is a multiple of ii) or ending there (lag + dur == ii)
    .refused(
      paste0(.lgT, "\nrate(depot) <- rr"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |> et(.ot),
      c(.p, lg = 4, rr = 60)
    )
    .refused(
      paste0(.lgT, "\nf(depot) <- fd"),
      et(amt = 50, cmt = "cen") |>
        et(time = 4, amt = 100, cmt = "depot", ii = 4, ss = 1, rate = 50) |>
        et(c(1, 5, 9)),
      c(.p, lg = 8, fd = 0.7)
    )
    .refused(
      paste0(.lgT, "\ndur(depot) <- dd"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -2) |> et(.ot),
      c(.p, lg = 2.5, dd = 1.5)
    )
    # another modeled dose starting with the lagged ss one in its compartment
    .refused(
      paste0(.lgT, "\nrate(depot) <- rr"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |>
        et(time = 0, amt = 40, cmt = "depot", rate = -1) |>
        et(c(1, 2, 3, 6)),
      c(.p, lg = 1.3, rr = 60)
    )
    # another ss record (ss = 1 or 2, any compartment) before the lagged doses after the record have run
    .refused(
      paste0(.lgT, "\nrate(depot) <- rr"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |>
        et(time = 1, amt = 30, cmt = "cen", ii = 4, ss = 1) |>
        et(c(0.5, 2, 4, 6)),
      c(.p, lg = 3.3, rr = 60)
    )
    .refused(
      paste0(.lgT, "\nrate(depot) <- rr"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |>
        et(time = 2, amt = 30, cmt = "cen", ii = 4, ss = 2) |>
        et(c(0.5, 3, 4, 6)),
      c(.p, lg = 1.3, rr = 60)
    )
    .refused(
      paste0(.lgT, "\nrate(depot) <- rr"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |>
        et(time = 3.5, amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |>
        et(c(1, 2, 3, 5, 7, 9)),
      c(.p, lg = 3.3, rr = 60)
    )
    .refused(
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

  test_that("a lagged steady-state bolus with nonlinear elimination", {
    .expectFo(
      "d/dt(depot) <- -ka*depot\nd/dt(cen) <- ka*depot - vm*cen/(km + cen)\nalag(depot) <- lg",
      et(amt = 100, cmt = "depot", ii = 6, ss = 1) |> et(.ot),
      c(ka = 0.9, vm = 30, km = 20, lg = 2.1)
    )
  })
})
