rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The forward reads covariates at the dose record during a steady-state period (ssTime); the backward
  # march over the period history must do the same, also when the covariate changes inside the period.
  .txt <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*(WT/70)^wcl/exp(lv)*central"
  .cs <- c("lka", "lcl", "lv", "wcl")
  .prm <- c(lka = log(1.2), lcl = log(3), lv = log(30), wcl = 0.75)
  .obs <- c(1, 2, 4, 6, 8, 11, 13, 16, 24)
  .evs <- list(
    ss0 = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs),
    ss6 = et(amt = 100, cmt = "depot", time = 0) |> et(amt = 100, cmt = "depot", ii = 12, ss = 1, time = 6) |> et(.obs)
  )
  for (.ip in c("locf", "linear")) {
    for (.en in names(.evs)) {
      .ev <- as.data.frame(.evs[[.en]])
      .ev$id <- 1L
      .ev$WT <- 70 * (1 + 0.05 * .ev$time)
      for (.meth in c("dop853", "liblsoda", "rk4", "ros4")) {
        test_that(paste("continuous adjoint: a covariate changing inside an ss period,", .en, .ip, .meth), {
          .r <- .adjSeededVsFd(.txt, .cs, .prm, .ev, .meth, covsInterpolation = .ip)
          expect_equal(.r$ok, 1L)
          expect_lt(.r$rel, if (.meth == "ros4") 1e-5 else 1e-6)
        })
      }
    }
  }
})
