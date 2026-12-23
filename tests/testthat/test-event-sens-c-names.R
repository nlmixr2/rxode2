rxTest({
  # The event sensitivity lines are pasted into the model's C file, so a function
  # name has to be the C one (abs -> fabs, gamma -> gammafn, ...), as in model lines
  .g <- c(
    abs = "abs(exp(eka)-6)",
    gamma = "gamma(exp(eka)+1.7)",
    factorial = "factorial(exp(eka)+0.7)",
    mod = "((5*exp(eka))%%3)",
    lowergamma = "lowergamma(2,exp(eka))",
    uppergamma = "uppergamma(2,exp(eka))"
  )
  .ev <- data.frame(
    time = c(0, 0, 0, 0, 1, 2, 3, 5),
    evid = c(1, 1, 1, 1, 0, 0, 0, 0),
    amt = c(40, 40, 40, 40, 0, 0, 0, 0),
    cmt = c("a", "b", "c", "d", "a", "a", "a", "a"),
    rate = c(0, 0, -1, -2, 0, 0, 0, 0)
  )
  .solve <- function(m, eka) {
    as.data.frame(rxSolve(m, c(eka = eka), .ev, atol = 1e-12, rtol = 1e-12, atolSens = 1e-12, rtolSens = 1e-12))
  }
  # Richardson extrapolated central difference of column `v` along eka
  .fd <- function(m, v, eka = 0.1, h = 1e-3) {
    .d <- function(h) (.solve(m, eka + h)[[v]] - .solve(m, eka - h)[[v]]) / (2 * h)
    (4 * .d(h) - .d(2 * h)) / 3
  }
  for (.n in names(.g)) {
    test_that(paste0(.n, "() in f(), alag(), rate() and dur() matches differences"), {
      .m <- paste(
        c(
          sprintf("d/dt(%s) = -0.3*%s", c("a", "b", "c", "d"), c("a", "b", "c", "d")),
          sprintf("f(a) = exp(0.05*%s)", .g[[.n]]),
          sprintf("alag(b) = 0.3*exp(0.02*%s)", .g[[.n]]),
          sprintf("f(b) = exp(0.03*%s)", .g[[.n]]), # f() under a lag
          sprintf("rate(c) = 20*exp(0.05*%s)", .g[[.n]]),
          sprintf("dur(d) = 1.5*exp(0.02*%s)", .g[[.n]])
        ),
        collapse = "\n"
      )
      .m1 <- rxode2(.m, calcSens = "eka")
      .m2 <- rxode2(.m, calcSens = "eka", calcSens2 = "eka")
      .s1 <- .solve(.m1, 0.1)
      .s2 <- .solve(.m2, 0.1)
      for (.st in c("a", "b", "c", "d")) {
        .v1 <- paste0("rx__sens_", .st, "_BY_eka__")
        .v2 <- paste0("rx__sens_", .st, "_BY_eka_BY_eka__")
        expect_equal(.s1[[.v1]], .fd(.m1, .st), tolerance = 1e-5, info = .st)
        expect_equal(.s2[[.v2]], .fd(.m1, .v1), tolerance = 1e-5, info = .st)
      }
    })
  }

  test_that("rxFromSE() keeps the operands of a mod together", {
    for (.c in c(TRUE, FALSE)) {
      withr::with_options(list(rxode2.symengineC = .c), {
        expect_equal(rxFromSE("rxMod(x+1,3)"), "((x+1)%%3)")
        expect_equal(rxFromSE("rxMod(5*x,y-1)"), "((5*x)%%(y-1))")
        expect_equal(rxFromSE("rxMod(a,b)"), "(a%%b)")
      })
    }
  })
})
