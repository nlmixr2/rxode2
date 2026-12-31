rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A modeled steady-state infusion lasting (nearly) a multiple of ii starts at an equilibrium (#2388): liblsodaadj solves
  # the subject again with steps that a displaced state controls (#3082).
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\n"
  .ev <- function(r) {
    et(amt = 100, cmt = "depot", ss = 1, ii = 12, rate = r) |>
      et(c(0.5, 2.2, 5.3, 6.5, 9.2, 11.3, 13.1, 17, 20.1, 26, 33))
  }

  test_that("liblsodaadj needs no hmax for a modeled ss infusion near a multiple of ii", {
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
    for (.d in c(12, 24, 12 + 1e-6, 12 - 1e-6, 12.01, 11.99, 15, 8)) {
      .cs$p["ld"] <- log(.d)
      .ref <- .solve(.cs, "radauiia5s", atol = 1e-11, rtol = 1e-11)[[.n]]
      expect_equal(.solve(.cs, "liblsodaadj")[[.n]], .ref, tolerance = 1e-3, label = paste(.d))
    }
    .cs <- list(txt = paste0(.base, "rate(depot) <- exp(lr)"), p = c(ka = 1.2, k = 0.2, lr = log(100 / 12)), rate = -1)
    .n <- "rx__sens_center_BY_lr__"
    .ref <- .solve(.cs, "radauiia5s", atol = 1e-11, rtol = 1e-11)[[.n]]
    expect_equal(.solve(.cs, "liblsodaadj")[[.n]], .ref, tolerance = 1e-3)
  })
})
