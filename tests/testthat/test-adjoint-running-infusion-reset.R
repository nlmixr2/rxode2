rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A modeled rate()/dur() infusion still running when a steady-state dose (ss = 1 or 2) arrives is cancelled by it:
  # the solve ignores the infusion's stop.  Its window then ends at that dose and does not move with the parameters;
  # the stop must not add a boundary term.  Observations avoid the stop times (a kink).
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center"
  .p <- c(ka = 1.2, k = 0.2)
  .obs <- c(0.4, 3, 6.4, 9, 10.3, 14, 17.5, 19, 24.6, 30.7, 40.9)
  .run <- function(txt, ev, p) {
    .a <- suppressWarnings(suppressMessages(
      rxSolveAdjointRk4(
        txt,
        ev,
        params = p,
        calcSens = names(p),
        method = "liblsodaadj",
        atol = 1e-10,
        rtol = 1e-10,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 50000
      )
    ))
    .fd <- .adjFd(txt, ev, p)
    max(vapply(names(.fd), function(.n) max(abs(.a[[.n]] - .fd[[.n]])) / max(abs(.fd[[.n]]), 1), 0))
  }
  .ev <- function(rr, ss, dur) {
    et(amt = 60, cmt = "center", rate = rr) |>
      et(amt = 100, time = 5.1, cmt = "depot", ii = 12, ss = ss) |>
      et(.obs)
  }
  test_that("a modeled infusion running at an ss dose: gradient equals finite differences", {
    for (.ss in 1:2) {
      # duration 5.5 (running at the ss dose at 5.1), 2.4 (over before it), 30 (longer than ii)
      for (.d in c(5.5, 2.4, 30)) {
        .e <- .ev(-2, .ss)
        .r <- .run(paste0(.base, "\ndur(center) <- exp(td)"), .e, c(.p, td = log(.d)))
        # (a result declined by the engine is NaN: never a wrong number)
        expect_true(is.nan(.r) || .r < 1e-6, info = paste("dur", .d, "ss", .ss))
      }
      for (.d in c(5.5, 2.4)) {
        .r <- .run(paste0(.base, "\nrate(center) <- exp(tr)"), .ev(-1, .ss), c(.p, tr = log(60 / .d)))
        expect_true(is.nan(.r) || .r < 1e-6, info = paste("rate", .d, "ss", .ss))
      }
    }
  })
  test_that("the running infusion's window is served (not declined) when its stop is cancelled", {
    .r <- .run(paste0(.base, "\ndur(center) <- exp(td)"), .ev(-2, 2), c(.p, td = log(5.5)))
    expect_true(is.finite(.r) && .r < 1e-6)
  })
})
