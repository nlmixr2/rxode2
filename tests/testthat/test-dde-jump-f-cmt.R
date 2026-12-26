# The jump of a delay() sensitivity repeats the dose's f(), which may name a compartment
rxTest({
  test_that("the delay jump repeats an f() that names a compartment", {
    .ode <- "d/dt(depot) <- -ka*depot\nd/dt(central) <- ka*delay(depot, tau) - k*central\n"
    .p <- c(ka = 1, k = 0.1, tau = 1)
    .d <- data.frame(
      time = c(1, 3, 5, 7, 9, 14),
      evid = c(1, 0, 1, 0, 0, 0),
      amt = c(100, 0, 100, 0, 0, 0)
    )
    .solve <- function(m, p) {
      as.data.frame(suppressWarnings(rxSolve(m, p, .d, atol = 1e-10, rtol = 1e-10)))
    }
    for (.f in c("exp(-0.05*tad(depot))", "1/(1 + 0.01*delay(central, 2))", "1/(1 + 0.001*podo0(depot))")) {
      .txt <- paste0(.ode, "f(depot) <- ", .f)
      .m <- rxode2(.txt)
      .s <- .solve(rxode2(.txt, calcSens = c("tau", "ka"), eventSens = "jump"), .p)
      for (.q in c("tau", "ka")) {
        .h <- 1e-4 * (names(.p) == .q)
        .fd <- (.solve(.m, .p + .h)$central - .solve(.m, .p - .h)$central) / 2e-4
        expect_equal(.s[[paste0("rx__sens_central_BY_", .q, "__")]], .fd, tolerance = 1e-3, info = paste(.f, .q))
      }
    }
  })
})
