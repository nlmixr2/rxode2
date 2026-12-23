rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # The one-step `s` adjoint methods across a steady-state infusion into a compartment with a lag time whose rate(), dur() or
  # f() is modeled (#2218), against Richardson-extrapolated central differences of plain dop853.
  .expectFo <- .adjSExpect
  .ot <- c(0.25, 0.5, 1, 2, 3, 4, 5, 6, 8, 10, 12)
  .ot2 <- c(1, 2, 3, 5, 6, 7, 9, 11, 13, 16)
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(cen) <- ka*depot - k*cen\n"
  .lgT <- paste0(.base, "alag(depot) <- lg")
  .p <- c(ka = 0.9, k = 0.25)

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

  test_that("the boundary cases of a modeled lagged steady-state infusion (#2218)", {
    # a modeled window starting at the record (a lag that is a multiple of ii) or ending there (lag + dur == ii)
    .expectFo(
      paste0(.lgT, "\nrate(depot) <- rr"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |> et(.ot + 0.07),
      c(.p, lg = 4, rr = 60)
    )
    .expectFo(
      paste0(.lgT, "\nf(depot) <- fd"),
      et(amt = 50, cmt = "cen") |>
        et(time = 4, amt = 100, cmt = "depot", ii = 4, ss = 1, rate = 50) |>
        et(c(1, 5.2, 9.1)),
      c(.p, lg = 8, fd = 0.7)
    )
    .expectFo(
      paste0(.lgT, "\ndur(depot) <- dd"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -2) |> et(.ot + 0.07),
      c(.p, lg = 2.5, dd = 1.5)
    )
    # another modeled dose starting with the lagged ss one in its compartment
    .expectFo(
      paste0(.lgT, "\nrate(depot) <- rr"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |>
        et(time = 0, amt = 40, cmt = "depot", rate = -1) |>
        et(c(1, 2, 3.1, 6.2)),
      c(.p, lg = 1.3, rr = 60)
    )
    # another ss record (ss = 1 or 2, any compartment) before the lagged doses after the record have run
    .expectFo(
      paste0(.lgT, "\nrate(depot) <- rr"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |>
        et(time = 1, amt = 30, cmt = "cen", ii = 4, ss = 1) |>
        et(c(0.5, 2.1, 4.2, 6.1)),
      c(.p, lg = 3.3, rr = 60)
    )
    .expectFo(
      paste0(.lgT, "\nrate(depot) <- rr"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |>
        et(time = 2, amt = 30, cmt = "cen", ii = 4, ss = 2) |>
        et(c(0.5, 3.1, 4.2, 6.1)),
      c(.p, lg = 1.3, rr = 60)
    )
    .expectFo(
      paste0(.lgT, "\nrate(depot) <- rr"),
      et(amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |>
        et(time = 3.5, amt = 100, cmt = "depot", ii = 4, ss = 1, rate = -1) |>
        et(c(1, 2.1, 3.2, 5.1, 7.2, 9.1)),
      c(.p, lg = 3.3, rr = 60)
    )
    # lasting ii or longer (#2565), ss = 1 and 2
    for (.s in 1:2) {
      .e <- function(...) {
        et(amt = 50, cmt = "cen") |> et(time = 3, amt = 100, cmt = "depot", ii = 4, ss = .s, ...) |> et(.ot + 0.07)
      }
      .expectFo(.lgT, .e(rate = 20), c(.p, lg = 1.3))
      .expectFo(paste0(.lgT, "\nrate(depot) <- rr"), .e(rate = -1), c(.p, lg = 1.3, rr = 17))
      .expectFo(paste0(.lgT, "\ndur(depot) <- dd"), .e(rate = -2), c(.p, lg = 5.3, dd = 6.1))
      .expectFo(paste0(.lgT, "\nf(depot) <- fd"), .e(dur = 6.1), c(.p, lg = 1.3, fd = 0.7))
      .expectFo(paste0(.lgT, "\nf(depot) <- fd"), .e(rate = 13), c(.p, lg = 3.3, fd = 0.7))
    }
  })
})
