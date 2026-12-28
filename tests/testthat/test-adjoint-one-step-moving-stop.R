# The small-block reversal of an infusion whose stop moves with an eta in f() (#2734): the stop's jump reads the stage-0
# f_x column from the blocks (dense text) or the companion's values (companion-only text).
rxTest({
  test_that("small-block reversal: the moving stop of a fixed-rate infusion equals Richardson differences", {
    skip_on_cran()
    .stiff <- c("ros4s", "radauiia5s")
    .movingStopExpect(
      "",
      "etaF",
      40,
      c(tke = -1, tF = -0.3, etaF = 0.2),
      list(
        list(methods = "dop853s", companion = FALSE),
        list(methods = "dop853s", companion = TRUE),
        list(methods = .stiff, companion = FALSE),
        list(methods = .stiff, companion = TRUE)
      )
    )
  })
})
