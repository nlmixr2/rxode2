rxTest({
  # A jump event-sensitivity f() that reads dosenum() compiles and matches
  # finite differences (rxode2#2522).
  .mod <- "
    ka <- exp(tka)
    f(depot) <- exp(eta_f + 0.25 * dosenum())
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - central / 10
  "
  .p <- c("eta_f", "tka")
  .th <- c(tka = log(0.5), eta_f = 0.2)

  test_that("a jump-sensitivity f() reading dosenum() compiles (rxode2#2522)", {
    .mj <- expect_error(rxode2(.mod, calcSens = .p), NA)
    expect_equal(.mj$eventSens, "jump")
  })

  test_that("dosenum() in f() gives jump sensitivities matching finite differences", {
    .mj <- rxode2(.mod, calcSens = .p)
    .mfd <- rxode2(.mod, calcSens = .p, eventSens = "fd")
    .e <- et(time = 1, amt = 100, ii = 6, addl = 2, cmt = "depot") |>
      et(seq(0.13, 24, 0.41))
    sj <- rxSolve(.mj, .e, .th)
    h <- 1e-5
    for (.sp in .p) {
      pp <- .th
      pp[.sp] <- pp[.sp] + h
      pm <- .th
      pm[.sp] <- pm[.sp] - h
      sp <- rxSolve(.mfd, .e, pp)
      sm <- rxSolve(.mfd, .e, pm)
      for (.st in c("depot", "central")) {
        fd <- (sp[[.st]] - sm[[.st]]) / (2 * h)
        expect_equal(sj[[paste0("rx__sens_", .st, "_BY_", .sp, "__")]], fd, tolerance = 1e-4, info = paste(.st, .sp))
      }
    }
  })
})
