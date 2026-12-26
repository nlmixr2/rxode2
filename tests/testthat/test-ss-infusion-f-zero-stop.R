rxTest({
  # Steady-state infusions around f() = 0 (#2967): which stops an ss = 2 dose
  # cancels, and a duration of ii
  .obs <- data.frame(time = c(0.5, 1, 2, 3, 6, 11, 20), amt = 0, rate = 0, ii = 0, ss = 0, evid = 0, cmt = "cen")
  .dose <- function(time, amt, ss) {
    data.frame(time = time, amt = amt, rate = -2, ii = 12, ss = ss, evid = 1, cmt = "depot")
  }
  .solve <- function(m, e, fp, q) {
    .p <- c(ka = 1.3, k = 0.2, tl = 0.7, fp = fp, q = q)
    as.data.frame(rxSolve(m, .p, e[order(e$time), ], atol = 1e-11, rtol = 1e-11, ssAtol = 1e-11, ssRtol = 1e-11))
  }

  test_that("an ss = 2 dose before a lagged infusion starts keeps that infusion's stop", {
    # nothing runs at the ss = 2 record, so event sensitivities must not cancel a stop there
    .txt <- paste(
      "f(depot) <- fp\ndur(depot) <- q\nalag(depot) <- tl",
      "d/dt(depot) <- -ka*depot\nd/dt(cen) <- ka*depot - k*cen",
      sep = "\n"
    )
    m0 <- rxode2(.txt)
    m <- rxode2(.txt, calcSens = c("fp", "q"), calcSens2 = c("fp", "q"), eventSens = "jump")
    # (equal amounts: co-timed doses of unequal ones are #2738)
    for (time in c(0, 0.3)) {
      for (ss in 1:2) {
        .e <- rbind(.dose(0, 100, ss), .dose(time, 100, 2), .obs)
        .info <- paste("time", time, "ss", ss)
        .one <- .solve(m, .e, 1, 2)
        .zero <- .solve(m, .e, 0, 2)
        expect_equal(.one[c("depot", "cen")], .solve(m0, .e, 1, 2)[c("depot", "cen")], tolerance = 1e-7, info = .info)
        # linear in f(): the states over f() are the derivative, at f() = 0 too
        for (.v in c("depot", "cen")) {
          .s <- paste0("rx__sens_", .v, "_BY_fp__")
          expect_equal(.one[[.s]], .one[[.v]], tolerance = 1e-7, info = .info)
          expect_equal(.zero[[.s]], .one[[.v]], tolerance = 1e-7, info = .info)
        }
      }
    }
  })

  test_that("a duration of ii at f() = 0 reaches the steady state of the other inputs", {
    .base <- "f(depot) <- fp\nd/dt(depot) <- -ka*depot\nd/dt(cen) <- 1 + ka*depot - 0.05*cen"
    .modeled <- rbind(.dose(0, 100, 1), .obs)
    .data <- .modeled
    .data$dur <- ifelse(.data$rate == -2, 12, 0)
    .data$rate <- NULL
    .ref <- rep(20, nrow(.obs))
    expect_equal(.solve(rxode2(paste0(.base, "\ndur(depot) <- q")), .modeled, 0, 12)$cen, .ref, tolerance = 1e-5)
    expect_equal(.solve(rxode2(.base), .data, 0, 12)$cen, .ref, tolerance = 1e-5)
  })
})
