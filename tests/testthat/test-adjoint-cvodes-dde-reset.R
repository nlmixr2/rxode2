rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # In a delay() model the states after an evid = 3 reset read those before it,
  # so the backward sweep of cvodesadj goes on past the reset (#2809).  The last
  # record is just before the reset, so the history has no gap there.
  .p <- c(k = 0.2, kb = 0.5)
  .txt <- "d/dt(a) <- -k*a\nd/dt(b) <- delay(a, 3) - kb*b"
  .tau <- "d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, tau) - kb*b"
  .dose <- et(amt = 100, cmt = "a") |> et(c(0.5, 2, 5, 9, 10 - 1e-7))
  .after <- c(10, 10.5, 12, 13.4, 16)
  .reset <- .dose |> et(time = 10, evid = 3) |> et(.after)
  .evid4 <- .dose |> et(amt = 50, cmt = "a", time = 10, evid = 4) |> et(.after)
  .expectFd <- function(txt, ev, p, tol = 1e-6, info = NULL) {
    .ref <- .adjFd(txt, ev, p)
    .a <- as.data.frame(rxSolveAdjointRk4(
      txt,
      ev,
      params = p,
      calcSens = names(p),
      method = "cvodesadj",
      atol = 1e-10,
      rtol = 1e-10
    ))
    for (.n in names(.ref)) {
      expect_lt(max(abs(.a[[.n]] - .ref[[.n]])) / max(abs(.ref[[.n]]), 1), tol, label = paste(info, .n))
    }
  }

  test_that("cvodesadj carries the delay() dependence on states before a reset", {
    .two <- .dose |>
      et(time = 10, evid = 3) |>
      et(amt = 50, cmt = "a", time = 10.5) |>
      et(c(11, 12 - 1e-7)) |>
      et(time = 12, evid = 3) |>
      et(c(12.5, 14, 15.2, 20))
    .expectFd(.txt, .reset, .p, info = "reset")
    .expectFd(.txt, .evid4, .p, info = "evid4")
    .expectFd(.txt, .two, .p, info = "two resets")
    .expectFd(paste0(.txt, "\nalag(a) <- tl"), .reset, c(.p, tl = 0.8), info = "alag")
    .expectFd(paste0(.txt, "\nb(0) <- b0"), .reset, c(.p, b0 = 2), info = "initial condition")
  })

  test_that("cvodesadj: a parameter-dependent delay carries the jump of a reset", {
    .p3 <- c(.p, tau = 3)
    .expectFd(.tau, .reset, .p3, info = "reset")
    .expectFd(.tau, .evid4, .p3, info = "evid4")
    .expectFd(
      "d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, tau)/(5 + delay(a, tau) + a) - kb*b",
      .evid4,
      .p3,
      info = "nonlinear"
    )
  })

  test_that("cvodesadj: a reset ends the infusions it cancels, with or without delay()", {
    # 13.7: the reference restarts where the second start arrives through the delay
    .inf <- function(rate) {
      et(amt = 60, cmt = "a", rate = rate) |>
        et(c(0.5, 2, 5, 9, 10 - 1e-7)) |>
        et(time = 10, evid = 3) |>
        et(amt = 40, cmt = "a", time = 10.7, rate = rate) |>
        et(c(11, 12, 13.7, 14, 16, 26, 30))
    }
    for (.m in c(.txt, sub("delay(a, 3)", "a", .txt, fixed = TRUE))) {
      .expectFd(paste0(.m, "\ndur(a) <- exp(td)\nf(a) <- fa"), .inf(-2), c(.p, td = log(15), fa = 0.8), info = "dur")
      .expectFd(paste0(.m, "\nrate(a) <- exp(tr)\nf(a) <- fa"), .inf(-1), c(.p, tr = log(4), fa = 0.8), info = "rate")
      .expectFd(paste0(.m, "\nf(a) <- fa"), .inf(4), c(.p, fa = 0.8), info = "fixed rate")
    }
  })
})
