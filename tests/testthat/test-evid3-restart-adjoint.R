rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  .adjSame <- function(txt, p, methods, restart = .evid3Restart, apart = .evid3Apart, tolerance = 1e-6) {
    for (.meth in methods) {
      .r <- lapply(list(restart, apart), function(d) {
        .x <- as.data.frame(rxSolveAdjointRk4(
          txt,
          d,
          params = p,
          calcSens = names(p),
          method = .meth,
          atol = 1e-9,
          rtol = 1e-9,
          hmin = if (.meth %in% c("rk4s", "abs")) 0.01 else 0
        ))
        .x[, grep("^(a|b|rx__sens_.*)$", names(.x))]
      })
      expect_equal(.r[[1]], .r[[2]], tolerance = tolerance, info = .meth)
    }
  }

  test_that("the adjoint sweeps read the time since the reset", {
    .txt <- "a(0) <- 100\nd/dt(a) <- -k * a * (1 + 0.5 * sin(t))\nd/dt(b) <- k * a - kb * b * t / (1 + t)"
    .p <- c(k = 0.2, kb = 0.3)
    .adjSame(.txt, .p, c("rk4s", "dop853s", "ros4s", "radauiia5s", "abs", "cvodesadj", "liblsodaadj"))
    # a steady-state period after the reset runs on its own clock
    .ss <- function(d) cbind(d, ii = ifelse(d$amt == 50, 12, 0), ss = ifelse(d$amt == 50, 1, 0))
    .adjSame(.txt, .p, c("rk4s", "dop853s", "ros4s", "radauiia5s", "liblsodaadj"), .ss(.evid3Restart), .ss(.evid3Apart))
  })

  test_that("the adjoint sweeps of a delay() stop at a reset that restarts time", {
    .adjSame(
      "a(0) <- 100\nd/dt(a) <- -k * a * (1 + 0.2 * t)\nd/dt(b) <- delay(a, 3) - kb * b",
      c(k = 0.2, kb = 0.3),
      c("rk4s", "dop853s", "ros4s", "radauiia5s", "abs", "cvodesadj")
    )
    .adjSame(
      "a(0) <- 100\nd/dt(a) <- -k * a\nd/dt(b) <- 10 * delay(a, tau) / (50 + delay(a, tau)) - kb * b\nalag(a) <- lg",
      c(k = 0.2, kb = 0.3, tau = 3, lg = 0.2),
      c("rk4s", "dop853s", "ros4s", "cvodesadj"),
      tolerance = 1e-5
    )
    # each occasion's pre-history is its own initial state
    .w <- function(d) {
      d$w <- if (max(d$id) == 1) 60 + 10 * cumsum(d$evid == 3) else 50 + 10 * d$id
      d
    }
    .adjSame(
      "a(0) <- 2 * w\nd/dt(a) <- -k * a\nd/dt(b) <- 10 * delay(a, 3) / (50 + delay(a, 3)) - kb * b",
      c(k = 0.2, kb = 0.3),
      c("dop853s", "ros4s", "cvodesadj"),
      .w(.evid3Restart),
      .w(.evid3Apart),
      tolerance = 1e-5
    )
  })
})
