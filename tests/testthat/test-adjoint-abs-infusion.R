rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # abs recomputes its RK4 startup stages in the backward with the infusion
  # rates that ran over their call, not those at the end of the solve (#2337)
  test_that("abs sensitivities over a fixed-rate infusion match rk4s", {
    .txt <- "d/dt(a) <- -k*a\nd/dt(b) <- k*a - kb*b"
    .ev <- et(amt = 100, rate = 50, cmt = "a") |>
      et(time = 4, amt = 30, rate = 10, cmt = "a") |>
      et(c(0.3, 0.7, 1.3, 2.2, 3.1, 4.4, 5.5, 6.6, 8.3, 10.1))
    .run <- function(m) {
      rxSolveAdjointRk4(.txt, .ev, params = c(k = 0.5, kb = 0.3), calcSens = c("k", "kb"), method = m, hmin = 0.002)
    }
    .a <- .run("abs")
    .r <- .run("rk4s")
    for (.n in grep("^rx__sens_", names(.r), value = TRUE)) {
      expect_equal(.a[[.n]], .r[[.n]], tolerance = 1e-8, label = .n)
    }
  })
})
