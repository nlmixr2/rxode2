rxTest({
  # an alag() reading a compartment's dose history (podo0(cmt), ...) is not
  # state dependent: the argument names the compartment, not its amount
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

  test_that("a dose-history call's compartment argument is not a value (#2543)", {
    .s <- rxS(.es2543("podo0(depot) + tlast(central)*depot"), doConst = FALSE)
    .v <- .rxEventSensValueSyms(.s$rx_lag_depot_)
    expect_true("depot" %in% .v)
    expect_false("central" %in% .v)
    .s <- rxS(.es2543("podo0(depot) + dose0(central)"), doConst = FALSE)
    .v <- .rxEventSensValueSyms(.s$rx_lag_depot_)
    expect_false(any(c("depot", "central") %in% .v))
    expect_true("eta_f" %in% .v)
  })

  test_that("an alag() reading podo0(cmt)/dose0(cmt)/tlast0(cmt) keeps the jump (#2543)", {
    for (.h in c("podo0(depot)", "dose0(depot)", "tlast0(depot)", "tad0(depot)")) {
      .mj <- rxode2(.es2543(.h), calcSens = .p2543)
      expect_false(.rxEventSensStateLag(.mj, .rxEventSensMap(.mj)), label = .h)
      .info <- .rxEventSensInfo(.mj, "jump")
      expect_false(is.null(.info), label = .h)
      expect_identical(.info$derivs$lag$param, "eta_f")
      expect_false(any(grepl("rx__sens_", .info$derivs$lag$expr, fixed = TRUE)), label = .h)
    }
  })

  test_that("podo0(depot) gives the same sensitivities as podo0() (#2543)", {
    .e <- et(time = 1, amt = 100, cmt = "depot") |>
      et(time = 7, amt = 200, cmt = "depot") |>
      et(time = 13, amt = 50, cmt = "depot") |>
      et(seq(0.13, 24, 0.41))
    .a <- rxSolve(rxode2(.es2543("podo0(depot)"), calcSens = .p2543), .e, .th2543)
    .b <- rxSolve(rxode2(.es2543("podo0()"), calcSens = .p2543), .e, .th2543)
    for (.p in .p2543) {
      .n <- paste0("rx__sens_central_BY_", .p, "__")
      expect_equal(.a[[.n]], .b[[.n]], tolerance = 1e-10)
    }
  })

  test_that("an alag() reading another compartment's podo0() matches finite differences (#2543)", {
    .txt <- .es2543("podo0(central)")
    .mj <- rxode2(.txt, calcSens = .p2543)
    .m <- rxode2(.txt)
    .e <- et(time = 0.5, amt = 30, cmt = "central") |>
      et(time = 1, amt = 100, cmt = "depot") |>
      et(time = 6, amt = 80, cmt = "central") |>
      et(time = 7, amt = 200, cmt = "depot") |>
      et(time = 13, amt = 50, cmt = "depot") |>
      et(seq(0.13, 24, 0.41))
    .sj <- rxSolve(.mj, .e, .th2543)
    .h <- 1e-5
    for (.p in .p2543) {
      .pp <- .pm <- .th2543
      .pp[.p] <- .pp[.p] + .h
      .pm[.p] <- .pm[.p] - .h
      .fd <- (rxSolve(.m, .e, .pp)$central - rxSolve(.m, .e, .pm)$central) / (2 * .h)
      expect_equal(.sj[[paste0("rx__sens_central_BY_", .p, "__")]], .fd, tolerance = 1e-4)
    }
  })
})
