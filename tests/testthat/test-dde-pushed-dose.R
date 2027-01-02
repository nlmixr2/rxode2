rxTest({
  test_that("outputs next to a pushed dose are filled by their own segment only (#2403)", {
    # y is drawn once per record: a fill by the wrong segment would keep its draw
    .f <- function() {
      model({
        d / dt(depot) <- -1.2 * depot
        alag(depot) <- 30
        d / dt(central) <- 1.2 * depot - 0.1 * central
        d / dt(R) <- 10 - 0.1 * R - delay(central, 4) / 30
        y <- rxnorm(depot, 1e-6)
      })
    }
    # the dose arrives at t = 6
    .ev <- et(amt = 100, cmt = "depot", ss = 1, ii = 24) |> et(c(1, 6 - 5e-9, 6.5, 7, 12, 24))
    for (.meth in c("dop853", "ros4", "dop5", "bs")) {
      .s <- withr::with_seed(42, rxSolve(.f(), .ev, method = .meth, returnType = "data.frame"))
      expect_lt(.s$depot[2], 1e-3, label = paste(.meth, "just before the dose"))
      expect_equal(.s$depot[3], 100 * exp(-1.2 * 0.5), tolerance = 1e-4, info = .meth)
      expect_equal(.s$y, .s$depot, tolerance = 1e-4, info = .meth)
    }
  })
})
