rxTest({
  # ab records a cubic-Hermite delay() history of its steps (capped at the
  # smallest delay, landing on the delay breakpoints with an RK4 restart), so
  # it solves delay() models like the dense methods
  .dd <- rxode2("d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, 1) - kb*b")
  .ot <- c(0.3, 0.7, 1.3, 2.2, 3.1, 4.4, 5.5, 6.6, 8.3, 10.1, 12.3)
  .p <- c(k = 0.5, kb = 0.3)
  .cmp <- function(m, ev, p, tol, ...) {
    .r <- as.data.frame(rxSolve(m, ev, params = p, method = "dop853", atol = 1e-13, rtol = 1e-13))
    .a <- as.data.frame(rxSolve(m, ev, params = p, method = "ab", hmin = 0.002, ...))
    for (.s in rxState(m)) {
      expect_equal(.a[[.s]], .r[[.s]], tolerance = tol, label = .s)
    }
  }

  test_that("ab solves a delay() model with bolus, later dose and infusion", {
    .cmp(.dd, et(amt = 100, cmt = "a") |> et(.ot), .p, 1e-8)
    .cmp(.dd, et(amt = 100, cmt = "a") |> et(time = 2.5, amt = 50, cmt = "a") |> et(.ot), .p, 1e-8)
    .cmp(.dd, et(amt = 100, rate = 50, cmt = "a") |> et(.ot), .p, 1e-8)
    for (.o in c(1L, 3L, 8L)) {
      .cmp(.dd, et(amt = 100, cmt = "a") |> et(.ot), .p, if (.o == 1L) 1e-2 else 1e-6, order = .o)
    }
  })

  test_that("ab solves a self-delayed state and a steady-state dose of a delay() model", {
    .cmp(
      rxode2("d/dt(y) <- r - k*delay(y, 1)"),
      et(amt = 10, cmt = "y") |> et(seq(1, 60, by = 3.7)),
      c(r = 1, k = 0.3),
      1e-7
    )
    .cmp(.dd, et(amt = 100, cmt = "a", ii = 12, ss = 1) |> et(c(0.5, 1.5, 3, 6, 11)), .p, 1e-6)
  })
})
