rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A modeled steady-state infusion lasting (nearly) a multiple of ii starts at an equilibrium, which liblsodaadj's own
  # steps do not resolve (#2388).  Its values with a small hmax: test-adjoint-ss-modeled-long.R.
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\n"
  .ev <- function(r) {
    et(amt = 100, cmt = "depot", ss = 1, ii = 12, rate = r) |>
      et(c(0.5, 2.2, 5.3, 6.5, 9.2, 11.3, 13.1, 17, 20.1, 26, 33))
  }

  test_that("liblsodaadj declines a modeled ss infusion near a multiple of ii unless hmax resolves it", {
    # it starts at an equilibrium, where lsoda's own steps grow past the transient a parameter change starts
    .solve <- function(.cs, m, ...) {
      suppressWarnings(rxSolveAdjointRk4(
        .cs$txt,
        .ev(.cs$rate),
        params = .cs$p,
        calcSens = names(.cs$p),
        method = m,
        ...
      ))
    }
    .n <- "rx__sens_center_BY_ld__"
    .cs <- list(txt = paste0(.base, "dur(depot) <- exp(ld)"), p = c(ka = 1.2, k = 0.2, ld = log(12)), rate = -2)
    for (.d in c(12, 24, 12 + 1e-6, 12 - 1e-6)) {
      .cs$p["ld"] <- log(.d)
      expect_true(all(is.na(.solve(.cs, "liblsodaadj")[[.n]])), label = paste("declined", .d))
      .ref <- .solve(.cs, "radauiia5s", atol = 1e-11, rtol = 1e-11)[[.n]]
      expect_equal(.solve(.cs, "liblsodaadj", hmax = 0.001)[[.n]], .ref, tolerance = 1e-3)
    }
    # away from a multiple the default step control resolves it
    for (.d in c(12.01, 11.99, 15, 8)) {
      .cs$p["ld"] <- log(.d)
      .ref <- .solve(.cs, "radauiia5s", atol = 1e-11, rtol = 1e-11)[[.n]]
      expect_equal(.solve(.cs, "liblsodaadj")[[.n]], .ref, tolerance = 1e-3)
    }
    .cs <- list(txt = paste0(.base, "rate(depot) <- exp(lr)"), p = c(ka = 1.2, k = 0.2, lr = log(100 / 12)), rate = -1)
    expect_true(all(is.na(.solve(.cs, "liblsodaadj")$rx__sens_center_BY_lr__)))
  })
})
