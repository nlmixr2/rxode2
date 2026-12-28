# As test-adjoint-one-step-moving-stop.R with a modeled rate(): two etas (three blocks) move the stop (#2734).
rxTest({
  test_that("small-block reversal: the moving stop of a modeled-rate infusion equals Richardson differences", {
    skip_on_cran()
    .movingStopExpect(
      "rate(cent) <- exp(trate + etar)",
      c("etaF", "etar"),
      -1,
      c(tke = -1, tF = -0.3, trate = log(40), etaF = 0.2, etar = 0.15),
      list(
        list(methods = "dop853s", companion = FALSE),
        list(methods = "dop853s", companion = TRUE),
        list(methods = c("ros4s", "radauiia5s"), companion = TRUE)
      )
    )
  })
})
