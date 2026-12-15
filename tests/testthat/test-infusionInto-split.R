rxTest({
  test_that("splitInfusionBolus() gives an infusionInto() port its own modeled infusion", {
    m <- rxode2({
      splitInfusionBolus(central, central, zo2)
      dur(central) <- 4
      dur(zo2) <- 7
      f(central) <- 0.6
      f(zo2) <- 0.4
      infusionInto(zo2, central)
      d / dt(zo2) <- 0
      d / dt(central) <- -0.2 * central
    })
    ref <- rxode2({
      d / dt(central) <- -0.2 * central
    })
    ev <- et(amt = 100, cmt = "central") |>
      et(amt = 100, cmt = "central", time = 12) |>
      et(seq(0, 36, by = 0.5))
    s <- expect_silent(rxSolve(m, ev))
    evr <- et(amt = 60, cmt = "central", dur = 4) |>
      et(amt = 40, cmt = "central", dur = 7) |>
      et(amt = 60, cmt = "central", dur = 4, time = 12) |>
      et(amt = 40, cmt = "central", dur = 7, time = 12) |>
      et(seq(0, 36, by = 0.5))
    r <- rxSolve(ref, evr)
    expect_equal(s$central, r$central, tolerance = 1e-6)
    expect_true(all(s$zo2 == 0))
    # splitBolusInfusion() promotes the port as well
    m2 <- rxode2({
      splitBolusInfusion(central, zo2, central)
      dur(central) <- 4
      dur(zo2) <- 7
      f(central) <- 0.6
      f(zo2) <- 0.4
      infusionInto(zo2, central)
      d / dt(zo2) <- 0
      d / dt(central) <- -0.2 * central
    })
    expect_equal(rxSolve(m2, ev)$central, r$central, tolerance = 1e-6)
  })

  test_that("a split copy into a port without dur()/rate() is a bolus into the target", {
    m <- rxode2({
      splitInfusionBolus(central, central, zo2)
      dur(central) <- 4
      f(central) <- 0.6
      f(zo2) <- 0.4
      infusionInto(zo2, central)
      d / dt(zo2) <- 0
      d / dt(central) <- -0.2 * central
    })
    ref <- rxode2({
      d / dt(central) <- -0.2 * central
    })
    s <- rxSolve(m, et(amt = 100, cmt = "central") |> et(seq(0, 24, by = 0.5)))
    r <- rxSolve(
      ref,
      et(amt = 60, cmt = "central", dur = 4) |>
        et(amt = 40, cmt = "central") |>
        et(seq(0, 24, by = 0.5))
    )
    expect_equal(s$central, r$central, tolerance = 1e-6)
  })
})
