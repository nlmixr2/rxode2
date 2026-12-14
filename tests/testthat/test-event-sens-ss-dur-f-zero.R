rxTest({
  # Forward sensitivities of a steady-state data-duration infusion (ss = 1 and 2,
  # dur < ii and dur > ii) whose f() is 0 at these parameters: the rate F*amt/dur is
  # 0 but d(rate)/dp = (amt/dur)*dF/dp is not (rxode2#2355).  Reference: one-sided
  # Richardson differences of the solve (a negative f() is not a valid dose).
  .body <- "\nd/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - ke*central"
  .mod <- function(f, lag, cs, o = 1) {
    .txt <- paste0("f(depot) <- ", f, if (lag) "\nalag(depot) <- lg" else "", .body)
    if (o == 0) {
      rxode2(.txt)
    } else if (o == 1) {
      rxode2(.txt, calcSens = cs)
    } else {
      rxode2(.txt, calcSens = cs, calcSens2 = cs)
    }
  }
  .obs <- c(0.31, 1.7, 3.3, 5.2, 8.9, 10.4, 13.1) + 0.01
  .ev <- function(ss, ii, dur, t0 = 24) {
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
  # relative error of the central column of parameter n against forward differences
  .err <- function(f, lag, n, ss, cc, p) {
    .e <- .ev(ss, cc[1], cc[2])
    .s <- .sv(.mod(f, lag, n), .e, p)
    .m <- .mod(f, lag, n, 0)
    .c0 <- .sv(.m, .e, p)$central
    .d <- function(h) {
      .q <- p
      .q[n] <- .q[n] + h
      (.sv(.m, .e, .q)$central - .c0) / h
    }
    .r <- 2 * .d(5e-5) - .d(1e-4)
    max(abs(.s[[paste0("rx__sens_central_BY_", n, "__")]] - .r)) / max(abs(.r))
  }
  .p <- c(ka = 1.3, ke = 0.2, fp = 0, lg = 0.7, a0 = 0, b = 0.05)
  # dur < ii, dur > ii
  .cases <- list(c(6, 2), c(6, 8))

  test_that("first order: f() = 0 keeps the dF/dp column, ss = 1 and 2, with and without a lag", {
    for (.ss in 1:2) {
      for (.cc in .cases) {
        for (.lag in c(FALSE, TRUE)) {
          expect_lt(.err("fp", .lag, "fp", .ss, .cc, .p), 1e-6)
        }
      }
    }
  })

  test_that("first order: f() reading t that is 0 at the lagged start", {
    .f <- "a0 + b*(t - 24.7)^2"
    for (.ss in 1:2) {
      for (.cc in .cases) {
        expect_lt(.err(.f, TRUE, "a0", .ss, .cc, .p), 1e-6)
      }
    }
  })

  test_that("f() = 0 keeps the primal solve at 0", {
    .s <- .sv(.mod("fp", TRUE, "fp"), .ev(1, 6, 2), .p)
    expect_equal(max(abs(.s$central)), 0)
  })

  test_that("second order: the f() cross columns at f() = 0 match those at f() > 0", {
    # central is linear in fp, so its fp-by-ka column does not depend on fp
    .m <- .mod("fp", TRUE, c("fp", "ka"), 2)
    for (.ss in 1:2) {
      for (.cc in .cases) {
        .e <- .ev(.ss, .cc[1], .cc[2])
        .a <- .sv(.m, .e, .p)
        .q <- .p
        .q["fp"] <- 0.5
        .b <- .sv(.m, .e, .q)
        .n <- "rx__sens_central_BY_fp_BY_ka__"
        expect_lt(max(abs(.a[[.n]] - .b[[.n]])) / max(abs(.b[[.n]])), 1e-8)
      }
    }
  })

  test_that("second order: an f() = 0 with a nonzero second derivative", {
    # central is linear in F: with F = fp^2 at fp = 0 its fp-by-fp column is twice
    # the first-order column of F = fp at fp = 0; ss = 0 is an ordinary infusion
    .m2 <- .mod("fp^2", TRUE, "fp", 2)
    .m1 <- .mod("fp", TRUE, "fp")
    for (.ss in 0:2) {
      for (.cc in .cases) {
        .e <- .ev(.ss, .cc[1], .cc[2])
        .a <- .sv(.m2, .e, .p)$rx__sens_central_BY_fp_BY_fp__
        .b <- 2 * .sv(.m1, .e, .p)$rx__sens_central_BY_fp__
        expect_lt(max(abs(.a - .b)) / max(abs(.b)), 1e-8)
      }
    }
  })
})
