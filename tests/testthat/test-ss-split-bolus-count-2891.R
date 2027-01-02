rxTest({
  # Every splitBolus() target of a steady-state bolus gets minSS = maxSS doses
  # (rxode2#2891)
  .ii <- 24
  .t0 <- 240
  .solve <- function(m, ev, ...) {
    rxSolve(
      m,
      et(ev, .t0 + c(1, 5, 12)),
      atol = 1e-10,
      rtol = 1e-10,
      returnType = "data.frame",
      ...
    )
  }
  .mod <- function(lag, second = "d/dt(gut2) <- -0.02 * gut2") {
    .lag <- if (lag > 0) paste0("alag(", c("depot", "gut2"), ") <- ", lag)
    rxode2(paste(
      c("splitBolus(depot, depot, gut2)", .lag, "d/dt(depot) <- -0.1 * depot", second),
      collapse = "\n"
    ))
  }

  test_that("each splitBolus() target gets the fixed number of doses", {
    for (.lag in c(0, 2)) {
      .m <- .mod(.lag)
      for (.n in c(2, 3)) {
        .r <- et(time = .t0 - .n * .ii, amt = 100, cmt = "depot", addl = .n, ii = .ii)
        .r <- .solve(.m, .r)
        for (.s in 1:3) {
          .e <- et(time = .t0, amt = 100, cmt = "depot", ss = .s, ii = .ii)
          for (.reset in c(FALSE, TRUE)) {
            expect_equal(
              .solve(.m, .e, minSS = .n, maxSS = .n, ssReset = .reset),
              .r,
              tolerance = 1e-7
            )
          }
        }
      }
    }
  })
})
