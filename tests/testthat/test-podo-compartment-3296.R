rxTest({
  # a symbol read before the d/dt() lines (here tad(center)) numbers the
  # symbols differently from the compartments
  e <- et(amt = 100, cmt = "depot") |>
    et(amt = 5, cmt = "center", time = 2) |>
    et(c(1, 3))

  test_that("bare podo() reads the compartment of its d/dt() (#3296)", {
    .s <- rxSolve(
      rxode2("
      a <- tad(center)
      d/dt(depot) <- -0.1 * depot + 0 * podo()
      x <- podo()
      d/dt(center) <- 0.1 * depot - 0.1 * center
      y <- podo()"),
      events = e
    )
    expect_equal(.s$x, c(100, 100))
    expect_equal(.s$y, c(NA, 5))
  })

  test_that("transit() reads the compartment of its d/dt() (#3296)", {
    .a <- rxSolve(
      rxode2("
      a <- tad(center)
      d/dt(depot) <- transit(2, 1) - depot
      d/dt(center) <- depot - 0.1 * center"),
      events = e
    )
    .b <- rxSolve(
      rxode2("
      d/dt(depot) <- transit(2, 1) - depot
      d/dt(center) <- depot - 0.1 * center"),
      events = e
    )
    expect_equal(.a$depot, .b$depot)
    expect_equal(.a$center, .b$center)
  })
})
