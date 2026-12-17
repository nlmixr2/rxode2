rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # The one-step `s` adjoint methods across a steady-state dose into a compartment with a lag time (#2218): the record's
  # state is the periodic one before the dose, which arrives lag (mod ii) into the period; lag > ii also brings the
  # earlier periods' doses after the record.  Against Richardson-extrapolated central differences of plain dop853.
  .expectFo <- .adjSExpect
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
    .mL <- c(.adjSMethods, "liblsodaadj")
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

  test_that("the lagged steady-state infusions not reversed stop with a named reason", {
    # an infusion lasting longer than ii (#2218): at the start of dosing and after earlier doses
    .adjSRefused(.lgT, et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = 20) |> et(.ot), c(.p, lg = 1.3))
    .adjSRefused(
      .lgT,
      et(amt = 50, cmt = "cen") |>
        et(time = 4, amt = 100, cmt = "depot", ii = 4, ss = 1, rate = 20) |>
        et(c(1, 5, 9)),
      c(.p, lg = 1.3)
    )
    .adjSRefused(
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
