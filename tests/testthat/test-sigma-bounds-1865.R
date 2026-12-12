rxTest({
  test_that("simeps() redraws EPS within sigmaLower/sigmaUpper (#1865)", {
    mod <- function() {
      model({
        simeps()
        a1 <- e.a
      })
    }
    .f <- suppressMessages(suppressWarnings(rxSolve(
      mod,
      et(1:5, id = 1:100),
      sigma = lotri(e.a ~ 1),
      sigmaLower = -0.5,
      sigmaUpper = 1,
      seed = 7,
      cores = 1
    )))
    expect_true(all(.f$a1 >= -0.5 & .f$a1 <= 1))
    # an upper bound filled from the lower bound pins every redraw at -0.5
    expect_gt(max(.f$a1), 0.5)
    expect_gt(sd(.f$a1), 0.2)
  })
})
