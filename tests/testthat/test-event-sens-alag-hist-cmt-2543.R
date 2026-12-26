rxTest({
  # an alag() reading a compartment's dose amounts (podo0(cmt), dose0(cmt)) is
  # not state dependent: the argument names the compartment, not its amount
  .es2543 <- function(hist) {
    paste0(
      "ka <- exp(tka)\n",
      "alag(depot) <- exp(eta_f + 0.002*",
      hist,
      ")\n",
      "d/dt(depot) <- -ka * depot\n",
      "d/dt(central) <- ka * depot - central / 10\n"
    )
  }
  .p2543 <- c("eta_f", "tka")
  .th2543 <- c(tka = log(0.5), eta_f = 0.2)
  .e2543 <- et(time = 1, amt = 100, cmt = "depot") |>
    et(time = 7, amt = 200, cmt = "depot") |>
    et(time = 13, amt = 50, cmt = "depot") |>
    et(seq(0.13, 24, 0.41))

  test_that("an alag() reading podo0(cmt)/dose0(cmt) keeps the jump lag table (#2543)", {
    for (.h in c("podo0(depot)", "dose0(depot)")) {
      .mj <- rxode2(.es2543(.h), calcSens = .p2543)
      expect_false(.rxEventSensStateLag(.mj, .rxEventSensMap(.mj)), label = .h)
      .info <- .rxEventSensInfo(.mj, "jump")
      expect_false(is.null(.info), label = .h)
      expect_true("eta_f" %in% .info$derivs$lag$param, label = .h)
    }
  })

  test_that("an alag() reading podo0(cmt)/dose0(cmt) matches finite differences (#2543)", {
    for (.h in c("podo0(depot)", "dose0(depot)")) {
      .txt <- .es2543(.h)
      .sj <- rxSolve(rxode2(.txt, calcSens = .p2543), .e2543, .th2543)
      .m <- rxode2(.txt)
      .d <- 1e-5
      for (.p in .p2543) {
        .pp <- .pm <- .th2543
        .pp[.p] <- .pp[.p] + .d
        .pm[.p] <- .pm[.p] - .d
        .fd <- (rxSolve(.m, .e2543, .pp)$central - rxSolve(.m, .e2543, .pm)$central) / (2 * .d)
        expect_equal(.sj[[paste0("rx__sens_central_BY_", .p, "__")]], .fd, tolerance = 1e-4, label = paste(.h, .p))
      }
    }
  })

  test_that("podo0(depot) gives the same sensitivities as podo0() (#2543)", {
    .a <- rxSolve(rxode2(.es2543("podo0(depot)"), calcSens = .p2543), .e2543, .th2543)
    .b <- rxSolve(rxode2(.es2543("podo0()"), calcSens = .p2543), .e2543, .th2543)
    for (.p in .p2543) {
      .n <- paste0("rx__sens_central_BY_", .p, "__")
      expect_equal(.a[[.n]], .b[[.n]], tolerance = 1e-10)
    }
  })
})
