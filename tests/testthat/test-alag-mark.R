# an alag() that can change between records is marked (needSortAlagState)
# and read again at each lagged dose's data time (#1965)
rxTest({
  test_that("a lag of the dose history is read at the dose's data time (#1965)", {
    # dosenum() is 0 at the first dose and 1 at the second, so they fire at 1
    # and 4 + 2 = 6, with no record at either data time
    .obs <- c(1, 3, 5, 5.5, 6, 7, 8)
    .ref <- rxSolve(
      rxode2({
        d/dt(depot) <- -depot
        d/dt(central) <- depot - 0.2 * central
      }),
      et(amt = 100, time = 1, cmt = "depot") |> et(amt = 100, time = 6, cmt = "depot") |> et(.obs),
      atol = 1e-10,
      rtol = 1e-10,
      returnType = "data.frame"
    )$central
    .m <- rxode2({
      alag(depot) <- 1 + dosenum()
      d/dt(depot) <- -depot
      d/dt(central) <- depot - 0.2 * central
    })
    expect_true(bitwAnd(rxModelVars(.m)$needSort, 32L) != 0L)
    .ev <- et(amt = 100, time = 0, cmt = "depot") |> et(amt = 100, time = 4, cmt = "depot") |> et(.obs)
    for (.dense in c(FALSE, TRUE)) {
      .s <- rxSolve(
        .m,
        .ev,
        method = "dop853",
        dense = .dense,
        addlKeepsCov = TRUE,
        atol = 1e-10,
        rtol = 1e-10,
        returnType = "data.frame"
      )
      expect_equal(.s$central, .ref, tolerance = 1e-7, label = paste("dense", .dense))
    }
  })

  test_that("dense output reads a lag of what changes between records as the record-by-record solve does (#1965)", {
    .d <- data.frame(
      id = 1,
      time = c(0, 3, 4, 4, 5, 6, 7, 8),
      amt = c(100, 0, 20, 0, 0, 0, 0, 0),
      evid = c(1, 0, 1, 0, 0, 0, 0, 0),
      cmt = 1
    )
    for (.lag in c(
      "1 + 0.01 * podo0()",
      "1 + 0.1 * tlast0()",
      "1 + 0.1 * tad0()",
      "1 + 0.1 * lag0(t)",
      "tt <- t\nalag(depot) <- 1 + 0.1 * lag0(tt)",
      "xx <- 1\nif (t > 3.5) {\nxx <- 2\n}\nalag(depot) <- xx"
    )) {
      .txt <- if (grepl("alag", .lag, fixed = TRUE)) .lag else paste0("alag(depot) <- ", .lag)
      .m <- rxode2(paste0(.txt, "\nd/dt(depot) <- -depot\nd/dt(central) <- depot - 0.2 * central"))
      expect_true(bitwAnd(rxModelVars(.m)$needSort, 32L) != 0L, label = .lag)
      .s <- lapply(c(FALSE, TRUE), function(.dense) {
        rxSolve(
          .m,
          .d,
          method = "dop853",
          dense = .dense,
          addlKeepsCov = TRUE,
          atol = 1e-10,
          rtol = 1e-10,
          returnType = "data.frame"
        )$central
      })
      expect_equal(.s[[2]], .s[[1]], tolerance = 1e-7, label = .lag)
    }
    .m <- rxode2({
      alag(depot) <- 0.05 * amt
      d/dt(depot) <- -depot
    })
    expect_true(bitwAnd(rxModelVars(.m)$needSort, 32L) != 0L)
    for (.lag in c("1 + 0 * t", "lagp", "1 + 0.1 * WT")) {
      .m <- rxode2(paste0("alag(depot) <- ", .lag, "\nd/dt(depot) <- -depot"))
      expect_equal(bitwAnd(rxModelVars(.m)$needSort, 32L), 0L, label = .lag)
    }
  })

  test_that("an alag() of the dose history, another record or transit() is marked (#1965)", {
    .tr <- rxode2({
      tr <- transit(3, 1)
      alag(depot) <- 1 + 0.01 * tr
      d/dt(depot) <- -depot
    })
    expect_true(bitwAnd(rxModelVars(.tr)$needSort, 32L) != 0L)
    for (.lag in c(
      "lag(t)",
      "lead(t)",
      "diff(t)",
      "first(t)",
      "last(t)",
      "lag(WT)",
      "tafd0()",
      "tfirst0()",
      "dose0()",
      "tad0(depot)",
      "podo()"
    )) {
      .m <- rxode2(paste0("alag(depot) <- 1 + 0.01 * ", .lag, "\nd/dt(depot) <- -depot"))
      expect_true(bitwAnd(rxModelVars(.m)$needSort, 32L) != 0L, label = .lag)
    }
  })
})
