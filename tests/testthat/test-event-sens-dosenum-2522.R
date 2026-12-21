rxTest({
  # A jump event-sensitivity f()/rate()/dur() that reads dosenum() compiles and
  # matches finite differences (rxode2#2522).
  .p <- c("eta_f", "tka")
  .th <- c(tka = log(0.5), eta_f = 0.2)
  .modOf <- function(line) {
    paste0(
      "ka <- exp(tka)\n",
      line,
      "\n",
      "d/dt(depot) <- -ka * depot\n",
      "d/dt(central) <- ka * depot - central / 10\n"
    )
  }
  .expectFd <- function(line, rate) {
    .mod <- .modOf(line)
    .mj <- rxode2(.mod, calcSens = .p)
    expect_equal(.mj$eventSens, "jump")
    .mfd <- rxode2(.mod, calcSens = .p, eventSens = "fd")
    .e <- et(time = 1, amt = 100, rate = rate, ii = 6, addl = 2, cmt = "depot") |>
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
        expect_equal(
          sj[[paste0("rx__sens_", .st, "_BY_", .sp, "__")]],
          fd,
          tolerance = 1e-4,
          info = paste(line, .st, .sp)
        )
      }
    }
  }

  test_that("f() reading dosenum() compiles with jump sensitivities (rxode2#2522)", {
    .expectFd("f(depot) <- exp(eta_f + 0.25 * dosenum())", 0)
  })

  test_that("a modeled rate() reading dosenum() matches finite differences", {
    .expectFd("rate(depot) <- 20 * exp(eta_f + 0.25 * dosenum())", -1)
  })

  test_that("a modeled dur() reading dosenum() matches finite differences", {
    .expectFd("dur(depot) <- exp(eta_f + 0.25 * dosenum())", -2)
  })

  test_that("second-order sensitivities of f() reading dosenum() match finite differences", {
    .mod <- .modOf("f(depot) <- exp(eta_f + 0.25 * dosenum())")
    .m2 <- rxode2(.mod, calcSens = .p, calcSens2 = .p)
    .m1 <- rxode2(.mod, calcSens = .p)
    .e <- et(time = 1, amt = 100, ii = 6, addl = 2, cmt = "depot") |>
      et(seq(0.13, 24, 0.41))
    s2 <- rxSolve(.m2, .e, .th)
    h <- 1e-5
    for (.q in .p) {
      pp <- .th
      pp[.q] <- pp[.q] + h
      pm <- .th
      pm[.q] <- pm[.q] - h
      sp <- rxSolve(.m1, .e, pp)
      sm <- rxSolve(.m1, .e, pm)
      for (.sp in .p) {
        for (.st in c("depot", "central")) {
          .c1 <- paste0("rx__sens_", .st, "_BY_", .sp, "__")
          fd <- (sp[[.c1]] - sm[[.c1]]) / (2 * h)
          .c2 <- intersect(
            paste0("rx__sens_", .st, "_BY_", c(paste0(.sp, "_BY_", .q), paste0(.q, "_BY_", .sp)), "__"),
            names(s2)
          )[1]
          expect_equal(s2[[.c2]], fd, tolerance = 1e-4, info = paste(.st, .sp, .q))
        }
      }
    }
  })
})
