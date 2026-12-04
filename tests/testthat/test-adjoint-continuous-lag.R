rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A modeled alag() moves the dose time: tad() / tlast() read it (d tad / d lag is not in F_p), so the
  # continuous engine declines such a subject once and leaves it to the forward sensitivities.
  .lagModel <- function(cl) {
    paste0(
      "alag(depot) = exp(llag)\nka <- exp(lka); v <- exp(lv)\ncl <- ",
      cl,
      "\nd/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - cl/v*central"
    )
  }
  .cs <- c("lka", "lcl", "lv", "llag")
  .prm <- c(lka = log(1.2), lcl = log(3), lv = log(30), llag = log(0.7))
  .obs <- c(0.5, 1, 2, 4, 6, 8, 11, 13, 16, 24)
  .ev <- et(amt = 100, cmt = "depot") |> et(amt = 60, cmt = "depot", time = 9) |> et(.obs)
  test_that("continuous adjoint: dense = TRUE records through the generic loop", {
    .r <- .adjSeededVsFd(.lagModel("exp(lcl)"), .cs, .prm, .ev, "dop853", dense = TRUE)
    expect_equal(.r$ok, 1L)
    expect_lt(.r$rel, 1e-6)
  })
  for (.meth in c("dop853", "liblsoda", "rk4", "sdirk43")) {
    test_that(paste("continuous adjoint: a modeled lag alone is exact,", .meth), {
      .r <- .adjSeededVsFd(.lagModel("exp(lcl)"), .cs, .prm, .ev, .meth)
      expect_equal(.r$ok, 1L)
      expect_lt(.r$rel, 1e-6)
    })
    for (.cl in c("exp(lcl)*(1+0.05*tad0(depot))", "exp(lcl)*(1+0.01*tlast0(depot))")) {
      test_that(paste("continuous adjoint: tad / tlast with a modeled lag declines once,", .meth, .cl), {
        .r <- .adjSeededVsFd(.lagModel(.cl), .cs, .prm, .ev, .meth, fd = FALSE)
        expect_equal(.r$ok, 0L)
        expect_equal(sum(grepl("continuous adjoint", .r$msgs)), 1L)
      })
    }
  }

  # replace / multiply (evid 5 / 6) into a compartment with a modeled alag(): the plain solver delays them, the
  # jump records carry no moving-time term, so the continuous engine declines once.
  .rmTxt <- "alag(depot) = exp(llag)\nd/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*central/exp(lv)"
  .rmCs <- c("lka", "lcl", "lv", "llag")
  .rmPrm <- c(lka = log(1.2), lcl = log(3), lv = log(30), llag = log(0.7))
  .rmObs <- c(0.5, 1, 2, 4, 5.5, 7, 9, 11, 13, 16, 20, 24)
  .rmEvs <- list(
    replace = et(amt = 100, cmt = "depot") |> et(amt = 20, cmt = "depot", evid = 5, time = 6) |> et(.rmObs),
    multiply = et(amt = 100, cmt = "depot") |> et(amt = 0.5, cmt = "depot", evid = 6, time = 6) |> et(.rmObs)
  )
  for (.n in names(.rmEvs)) {
    for (.meth in c("dop853", "liblsoda", "sdirk43")) {
      test_that(paste("continuous adjoint: evid 5 / 6 into a lagged compartment declines once,", .n, .meth), {
        .r <- .adjSeededVsFd(.rmTxt, .rmCs, .rmPrm, .rmEvs[[.n]], .meth, fd = FALSE)
        expect_equal(.r$ok, 0L)
        expect_equal(sum(grepl("continuous adjoint", .r$msgs)), 1L)
      })
    }
  }
  test_that("continuous adjoint: a lagged bolus next to a replace into another compartment stays exact", {
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 5, cmt = "central", evid = 5, time = 6) |> et(.rmObs)
    .r <- .adjSeededVsFd(.rmTxt, .rmCs, .rmPrm, .ev, "dop853")
    expect_equal(.r$ok, 1L)
    expect_lt(.r$rel, 1e-6)
  })
})
