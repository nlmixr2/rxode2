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
})
