rxTest({
  # a dose pushed at a time the solver has already stepped past

  test_that("a dose pushed just after a record is solved by every lsoda", {
    .m <- function() {
      ini({
        k <- 0.2
      })
      model({
        d/dt(central) <- -k * central
        cp <- central / 10
        if (t == 6) evid_(t + 0.01, 1, 30, 1)
      })
    }
    .d <- data.frame(time = c(0, 2, 4, 6, 8, 12), evid = c(1, rep(0, 5)), amt = c(100, rep(0, 5)))
    .want <- function(t) 100 * exp(-0.2 * t) + ifelse(t > 6.01, 30 * exp(-0.2 * (t - 6.01)), 0)
    for (.meth in c("liblsoda", "lsoda", "dop853")) {
      .r <- rxSolve(
        rxode2(.m)$simulationModel,
        c(k = 0.2),
        .d,
        method = .meth,
        atol = 1e-10,
        rtol = 1e-10,
        returnType = "data.frame"
      )
      expect_equal(.r$central, .want(.r$time), tolerance = 1e-6, info = .meth)
    }
  })
})
