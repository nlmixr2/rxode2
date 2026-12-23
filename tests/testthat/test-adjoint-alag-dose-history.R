# An alag() that reads the dose history (dose0(), dosenum(), ...) times a dose with the history from before it, and the
# reverse of the lagged dose reads its derivatives there too (the forward sensitivities: #2528)
rxTest({
  .ctl <- list(atol = 1e-12, rtol = 1e-12, maxsteps = 500000L)
  .p <- c(tcl = -1, tv = 1, tlag = -0.7)
  .cs <- c("tcl", "tlag")
  .o <- seq(0.13, 24, 0.71)
  .dose <- function(...) et(amt = 100, time = 1, cmt = "cent", ...)
  .run <- function(x, ev) {
    .txt <- paste0(
      "cl <- exp(tcl); v <- exp(tv)\nd/dt(cent) <- -cl / v * cent - cent / (7 + cent)\nalag(cent) <- exp(tlag + ",
      x,
      ")"
    )
    .ev <- et(ev, .o)
    .ev$id <- 1L
    .g <- do.call(rxSolveAdjointSeeded, c(list(.txt, .ev, .p, .cs, list(list(matrix(1, length(.o), 1)))), .ctl))
    .m <- rxode2(.txt)
    .y <- function(n, d) {
      .q <- .p
      .q[n] <- .q[n] + d
      sum(as.data.frame(do.call(rxSolve, c(list(.m, .q, .ev), .ctl)))$cent)
    }
    .h <- 1e-3
    .fd <- vapply(.cs, function(n) (.y(n, -2 * .h) - 8 * .y(n, -.h) + 8 * .y(n, .h) - .y(n, 2 * .h)) / (12 * .h), 0)
    list(ok = as.integer(.g$ok), err = max(abs(.g$grad[[1]][1, ] - .fd)) / max(abs(.fd)))
  }

  test_that("alag() reads the dose history from before its dose", {
    .x <- list(
      apart = .dose() |> et(amt = 60, time = 7, cmt = "cent") |> et(amt = 50, time = 13, cmt = "cent"),
      `two at one time` = .dose() |> et(amt = 50, time = 1, cmt = "cent") |> et(amt = 60, time = 7, cmt = "cent")
    )
    for (.h in c("0.002 * dose0()", "0.05 * dosenum()")) {
      for (.n in names(.x)) {
        .r <- .run(.h, .x[[.n]])
        expect_equal(.r$ok, 1L, info = paste(.h, .n))
        expect_lt(.r$err, 1e-7, label = paste(.h, .n))
      }
    }
  })

  test_that("the read that timed the dose is the one that counts", {
    # an infusion's stop reads it too; the second dose lands after the first one's record; a steady state's solve
    .x <- list(
      .dose(rate = 40) |> et(amt = 60, time = 10, cmt = "cent", rate = 40),
      .dose() |> et(amt = 60, time = 1.2, cmt = "cent"),
      .dose() |> et(amt = 60, time = 10, cmt = "cent", ss = 1, ii = 12)
    )
    for (.e in .x) {
      for (.h in c("0", "0.002 * dose0()", "0.05 * dosenum()")) {
        .r <- .run(.h, .e)
        expect_equal(.r$ok, 1L, info = .h)
        expect_lt(.r$err, 1e-6, label = .h)
      }
    }
  })
})
