rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The stop of a data-rate infusion with a modeled F is at t + F amt / rate: it moves with the parameters, so an
  # observation at it is a one-sided derivative and the continuous engine declines once.  A data duration (fixed
  # stop) is exact.
  .txt <- "f(central) = exp(lF)\nd/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*central/exp(lv)"
  .cs <- c("lka", "lcl", "lv", "lF")
  .prm <- c(lka = log(1.2), lcl = log(3), lv = log(30), lF = log(0.8))
  .cases <- list(
    rateAtStop = list(et(amt = 100, cmt = "central", rate = 25) |> et(c(1, 2, 3.2, 5, 8, 12)), 0L),
    rateBeforeStop = list(et(amt = 100, cmt = "central", rate = 25) |> et(c(1, 2, 3.1, 5, 8, 12)), 1L),
    durAtStop = list(et(amt = 100, cmt = "central", dur = 4) |> et(c(1, 2, 4, 5, 8, 12)), 1L),
    overlapAtStop = list(
      et(amt = 100, cmt = "central", rate = 25) |>
        et(amt = 50, cmt = "central", rate = 25, time = 1) |>
        et(c(0.5, 2, 3.2, 4, 5.2, 8, 12)),
      0L
    )
  )
  for (.n in names(.cases)) {
    for (.meth in c("dop853", "liblsoda")) {
      test_that(paste("continuous adjoint: observation at the stop of an infusion with a modeled F,", .n, .meth), {
        .r <- .adjSeededVsFd(.txt, .cs, .prm, .cases[[.n]][[1]], .meth)
        expect_equal(.r$ok, .cases[[.n]][[2]])
        if (.r$ok == 1L) {
          expect_lt(.r$rel, 1e-6)
        } else {
          expect_equal(sum(grepl("continuous adjoint", .r$msgs)), 1L)
        }
      })
    }
  }
})
