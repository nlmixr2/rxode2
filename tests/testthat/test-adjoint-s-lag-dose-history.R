rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  .txt <- function(x) {
    paste0("d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*(1 + 0.02*", x, ")*center\nalag(depot) <- exp(tlag)")
  }
  .p <- c(ka = 1.2, k = 0.2, tlag = log(2))
  .ev <- et(amt = 100, cmt = "depot") |> et(c(1.5, 5, 9.3, 14, 21))

  test_that("the one-step adjoint methods refuse a modeled lag with a model that reads the dose history", {
    for (.m in c("dop853s", "ros4s")) {
      for (.x in c("tad0(depot)", "tlast0(depot)", "podo(depot)")) {
        expect_error(
          rxSolveAdjointRk4(.txt(.x), .ev, params = .p, calcSens = names(.p), method = .m),
          "dose history",
          info = paste(.m, .x)
        )
      }
    }
  })

  test_that("a modeled lag without the dose history, or the dose history without a lag, is solved", {
    .noHist <- sub("tad0\\(depot\\)", "1", .txt("tad0(depot)"))
    .a <- rxSolveAdjointRk4(.noHist, .ev, params = .p, calcSens = names(.p), method = "dop853s")
    expect_true(all(is.finite(.a$rx__sens_center_BY_tlag__)))
    .noLag <- sub("\nalag\\(depot\\) <- exp\\(tlag\\)", "", .txt("tad0(depot)"))
    .a <- rxSolveAdjointRk4(.noLag, .ev, params = .p[1:2], calcSens = names(.p)[1:2], method = "dop853s")
    expect_true(all(is.finite(.a$rx__sens_center_BY_k__)))
  })
})
