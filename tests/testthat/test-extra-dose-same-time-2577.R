rxTest({
  # The pushed stop of a steady-state modeled dur() window longer than ii lands
  # at the time of a later modeled dose; that dose re-sorts the pushed doses,
  # which must not apply the stop a second time (rxode2#2577).
  .ev <- function(t2, rate = -2, rate2 = rate) {
    et(time = 1, amt = 100, rate = rate, cmt = "depot", ss = 1, ii = 1) |>
      et(time = t2, amt = 50, rate = rate2, cmt = "depot") |>
      et(c(1.2, 1.49, 1.6, 2.6, 3.5, 4, 8))
  }
  .ode <- "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"

  test_that("a pushed stop at a modeled dose's time is applied once (rxode2#2577)", {
    m0 <- rxode2(paste0("ka <- exp(tka)\n", .ode))
    .th <- c(tka = log(0.5))
    # a modeled dur() (rate = -2) and a modeled rate() (rate = -1) of the same
    # windows: 100 over 1.5 with ii = 1, so the window started at 0 stops at 1.5
    .cases <- list(
      list("dur(depot) <- exp(tka) + 1", -2, 50 / 1.5),
      list("rate(depot) <- 100 / (exp(tka) + 1)", -1, 100 / 1.5)
    )
    for (.c in .cases) {
      m <- rxode2(paste0("ka <- exp(tka)\n", .c[[1]], "\n", .ode))
      for (.method in c("liblsoda", "lsoda", "dop853")) {
        .info <- paste(.c[[1]], .method)
        s <- rxSolve(m, .ev(1.5, .c[[2]]), .th, method = .method)
        s0 <- rxSolve(m0, .ev(1.5, 100 / 1.5, .c[[3]]), .th, method = .method)
        expect_equal(s$depot, s0$depot, tolerance = 1e-5, info = .info)
        expect_equal(s$central, s0$central, tolerance = 1e-5, info = .info)
        # and it is continuous in the later dose's time
        sp <- rxSolve(m, .ev(1.5 + 1e-7, .c[[2]]), .th, method = .method)
        expect_equal(s$depot, sp$depot, tolerance = 1e-5, info = .info)
      }
    }
  })

  test_that("its jump sensitivities match central differences (rxode2#2577)", {
    .p <- c("eta_f", "tka")
    .th <- c(tka = log(0.5), eta_f = 0.2)
    # a difference of two solves: their steady states have to be the same to far below h (at the default ssRtol the
    # two can stop a cycle apart, 6e-4 in the difference)
    .solve <- function(m, th) rxSolve(m, .ev(1.5), th, ssAtol = 1e-12, ssRtol = 1e-12)
    for (.f in c("exp(eta_f)", "exp(eta_f + 0.004*podo0())")) {
      m <- rxode2(
        paste0("ka <- exp(tka)\nf(depot) <- ", .f, "\ndur(depot) <- exp(tka) + 1\n", .ode),
        calcSens = .p
      )
      s <- .solve(m, .th)
      h <- 1e-5
      for (.sp in .p) {
        .up <- .th
        .up[.sp] <- .up[.sp] + h
        .dn <- .th
        .dn[.sp] <- .dn[.sp] - h
        sp <- .solve(m, .up)
        sm <- .solve(m, .dn)
        for (.st in c("depot", "central")) {
          expect_equal(
            s[[paste0("rx__sens_", .st, "_BY_", .sp, "__")]],
            (sp[[.st]] - sm[[.st]]) / (2 * h),
            tolerance = 1e-4,
            info = paste(.f, .st, .sp)
          )
        }
      }
    }
  })
})
