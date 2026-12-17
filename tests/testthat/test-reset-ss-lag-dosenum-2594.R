rxTest({
  # A dose a lagged steady state pushes (alag() > ii) that arrives before an
  # evid = 3 reset counts in the solve's dosenum() whether or not an
  # observation lies between them (rxode2#2594).
  .f <- function() {
    model({
      alag(depot) <- lg
      rate(depot) <- 20
      dur(depot) <- 3
      d/dt(depot) <- -0.1 * depot
      d/dt(cdn) <- dosenum()
    })
  }
  .m <- .f()
  # the right-hand side's dosenum() after the reset, from the slope of cdn
  .rhsDosenum <- function(reset, between, method, ...) {
    .dense <- method == "dense"
    if (.dense) {
      method <- "dop853"
    }
    .e <- et(ss = 1, ii = 12, time = 0, cmt = "depot", amt = 100, ...) |>
      et(time = reset, evid = 3) |>
      et(c(between, reset + 1, reset + 2))
    .s <- suppressWarnings(rxSolve(
      .m,
      .e,
      params = c(lg = 14),
      method = method,
      dense = .dense,
      addDosing = FALSE,
      maxSS = 200
    ))
    .s$cdn[.s$time == reset + 2] - .s$cdn[.s$time == reset + 1]
  }
  .doses <- list(
    bolus = list(),
    dur = list(dur = 3),
    rate = list(rate = 20),
    modeledRate = list(rate = -1),
    modeledDur = list(rate = -2)
  )
  # "dense" is dop853 with dense output, whose reset closes the observation segment first
  for (.method in c("liblsoda", "lsoda", "dop853", "dense")) {
    for (.d in names(.doses)) {
      test_that(paste0("a pushed ", .d, " dose before a reset counts (", .method, ")"), {
        # the pushed dose arrives at 2; the reset is at 5
        .args <- c(list(reset = 5, method = .method), .doses[[.d]])
        .none <- do.call(.rhsDosenum, c(.args, list(between = NULL)))
        .obs <- do.call(.rhsDosenum, c(.args, list(between = 3)))
        expect_equal(.none, .obs, tolerance = 1e-6)
      })
    }
    test_that(paste0("a reset counts a pushed dose arriving with it, not after it (", .method, ")"), {
      .before <- .rhsDosenum(5, NULL, .method)
      expect_equal(.rhsDosenum(2, NULL, .method), .before, tolerance = 1e-6)
      expect_equal(.rhsDosenum(1.5, NULL, .method), .before - 1, tolerance = 1e-6)
    })
  }
})
