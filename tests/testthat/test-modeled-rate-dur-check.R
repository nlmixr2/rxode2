rxTest({
  # rxode2#1794: warn when doses do not request a modeled rate()/dur(), or
  # request one the model does not define
  .mDur <- rxode2({
    d / dt(depot) <- -ka * depot
    d / dt(cen) <- ka * depot - cl / v * cen
    dur(depot) <- 2
    cp <- cen / v
  })
  .mRate <- rxode2({
    d / dt(depot) <- -ka * depot
    d / dt(cen) <- ka * depot - cl / v * cen
    rate(cen) <- 5
    cp <- cen / v
  })
  .mNone <- rxode2({
    d / dt(depot) <- -ka * depot
    d / dt(cen) <- ka * depot - cl / v * cen
    cp <- cen / v
  })
  .p <- c(ka = 1, cl = 1, v = 10)
  .obs <- seq(0, 24, by = 2)

  test_that("a modeled dur() with a bolus dose warns", {
    .ev <- et(amt = 100, cmt = "depot") |> et(.obs)
    expect_warning(etTrans(.ev, .mDur), "'depot' \\(dur\\(\\), 1 dose\\)")
    expect_warning(rxSolve(.mDur, .p, .ev), "bolus doses into compartments with a modeled")
    # a dur=0 dose is a bolus too
    .ev <- et(amt = 100, cmt = "depot", dur = 0) |> et(.obs)
    expect_warning(etTrans(.ev, .mDur), "'depot' \\(dur\\(\\), 1 dose\\)")
  })

  test_that("a fixed rate or duration chooses the infusion and is silent", {
    .ev <- et(amt = 100, cmt = "depot", rate = 10, addl = 1, ii = 12) |> et(.obs)
    expect_no_warning(etTrans(.ev, .mDur))
    .ev <- et(amt = 100, cmt = "cen", dur = 3) |> et(.obs)
    expect_no_warning(etTrans(.ev, .mRate))
  })

  test_that("doses requesting the modeled dur() or rate() are silent", {
    .ev <- et(amt = 100, cmt = "depot", rate = -2) |> et(.obs)
    expect_no_warning(etTrans(.ev, .mDur))
    expect_no_warning(rxSolve(.mDur, .p, .ev))
    .ev <- et(amt = 100, cmt = "cen", rate = -1) |> et(.obs)
    expect_no_warning(etTrans(.ev, .mRate))
    # a dose into a compartment without rate()/dur() is not checked
    .ev <- et(amt = 100, cmt = "cen") |> et(.obs)
    expect_no_warning(etTrans(.ev, .mDur))
  })

  test_that("requesting a modeled rate or duration the model lacks warns", {
    .ev <- et(amt = 100, cmt = "depot", rate = -1) |> et(.obs)
    expect_warning(
      etTrans(.ev, .mDur),
      "modeled rate \\('rate=-1'\\) but the model has no 'rate\\(\\)' for: 'depot' \\(1 dose\\)"
    )
    .ev <- et(amt = 100, cmt = "cen", rate = -2) |> et(.obs)
    expect_warning(
      etTrans(.ev, .mRate),
      "modeled duration \\('rate=-2'\\) but the model has no 'dur\\(\\)' for: 'cen' \\(1 dose\\)"
    )
    .ev <- et(amt = 100, cmt = "cen", rate = -1) |> et(.obs)
    expect_warning(etTrans(.ev, .mNone), "no 'rate\\(\\)' for: 'cen'")
  })

  test_that("phantom doses are checked too", {
    .ev <- et(amt = 100, cmt = "cen", rate = -1, evid = 7) |> et(.obs)
    expect_warning(etTrans(.ev, .mNone), "no 'rate\\(\\)' for: 'cen'")
  })

  test_that("a split directive's source is not checked", {
    .mSplit <- rxode2({
      d / dt(depot) <- -ka * depot
      d / dt(cen) <- ka * depot - cl / v * cen
      rate(cen) <- 5
      splitInfusion(depot, cen)
      cp <- cen / v
    })
    .ev <- et(amt = 100, cmt = "depot", rate = -1) |> et(.obs)
    expect_no_warning(etTrans(.ev, .mSplit))
  })

  test_that("an adjoint/tangent copy state (rx_as_*) is not checked, a user state still is", {
    # the tangent copies rxode2 generates declare the source's rate()/dur(); data for the source model drives them
    .mTan <- rxode2({
      d / dt(depot) <- -ka * depot
      d / dt(rx_as_depot_1) <- -ka * rx_as_depot_1
      dur(rx_as_depot_1) <- 2
      cp <- depot / v
    })
    .ev <- et(amt = 100, cmt = "rx_as_depot_1") |> et(.obs)
    expect_no_warning(etTrans(.ev, .mTan))
    .ev <- et(amt = 100, cmt = "rx_as_depot_1", rate = -1) |> et(.obs)
    expect_no_warning(etTrans(.ev, .mTan))
    # the same lines under a user's own state name warn as before
    .mUser <- rxode2({
      d / dt(depot) <- -ka * depot
      d / dt(depot2) <- -ka * depot2
      dur(depot2) <- 2
      cp <- depot / v
    })
    .ev <- et(amt = 100, cmt = "depot2") |> et(.obs)
    expect_warning(etTrans(.ev, .mUser), "'depot2' \\(dur\\(\\), 1 dose\\)")
  })

  test_that("the warning becomes a catchable error with warn=2", {
    .ev <- et(amt = 100, cmt = "depot") |> et(.obs)
    withr::with_options(list(warn = 2), {
      expect_error(etTrans(.ev, .mDur), "modeled 'rate\\(\\)'/'dur\\(\\)'")
    })
  })

  test_that("a model without rate()/dur() and ordinary data is silent", {
    .ev <- et(amt = 100, cmt = "depot") |>
      et(amt = 100, cmt = "cen", rate = 10, time = 12) |>
      et(.obs)
    expect_no_warning(etTrans(.ev, .mNone))
    expect_no_warning(rxSolve(.mNone, .p, .ev))
  })

  test_that("doses are counted per compartment in a single warning", {
    .ev <- et(amt = 100, cmt = "depot", addl = 2, ii = 6) |>
      et(amt = 50, cmt = "depot", time = 20) |>
      et(.obs)
    expect_warning(etTrans(.ev, .mDur), "'depot' \\(dur\\(\\), 2 doses\\)")
    .ev <- data.frame(
      id = c(1, 1, 2, 2),
      time = c(0, 1, 0, 1),
      amt = c(100, 0, 100, 0),
      evid = c(1, 0, 1, 0),
      cmt = c("depot", "cen", "depot", "cen")
    )
    .w <- testthat::capture_warnings(etTrans(.ev, .mDur))
    expect_length(.w, 1L)
    expect_match(.w, "'depot' \\(dur\\(\\), 2 doses\\)")
  })

  test_that("checkModeledRateDur=FALSE turns the check off", {
    .ev <- et(amt = 100, cmt = "depot") |> et(.obs)
    expect_no_warning(etTrans(.ev, .mDur, checkModeledRateDur = FALSE))
    expect_no_warning(rxSolve(.mDur, .p, .ev, checkModeledRateDur = FALSE))
    .ev <- et(amt = 100, cmt = "depot", rate = -1) |> et(.obs)
    expect_no_warning(etTrans(.ev, .mDur, checkModeledRateDur = FALSE))
    expect_error(rxSolve(.mDur, .p, .ev, checkModeledRateDur = "a"))
  })

  test_that("an rxSolve() warns once", {
    .ev <- et(amt = 100, cmt = "depot") |> et(.obs)
    .w <- testthat::capture_warnings(rxSolve(.mDur, .p, .ev))
    expect_length(grep("bolus doses into compartments with a modeled", .w), 1L)
    # sampling times added to a dose-only table are not checked twice
    .ev <- et(amt = 100, cmt = "depot")
    .w <- testthat::capture_warnings(rxSolve(.mDur, .p, .ev))
    expect_length(grep("bolus doses into compartments with a modeled", .w), 1L)
  })

  test_that("linCmt() compartments use their own modeled rate()/dur()", {
    .lc <- rxode2({
      cp <- linCmt(ka, cl, v)
      d / dt(eff) <- -eff
      dur(eff) <- 3
      rate(central) <- 3
    })
    .ev <- et(amt = 1, cmt = "eff") |>
      et(amt = 1, cmt = "depot") |>
      et(amt = 1, cmt = "central") |>
      et(1:2)
    .w <- testthat::capture_warnings(etTrans(.ev, .lc))
    expect_length(.w, 1L)
    expect_match(.w, "'eff' \\(dur\\(\\), 1 dose\\), 'central' \\(rate\\(\\), 1 dose\\)")
    .ev <- et(amt = 1, cmt = "eff", rate = -2) |>
      et(amt = 1, cmt = "depot") |>
      et(amt = 1, cmt = "central", rate = -1) |>
      et(1:2)
    expect_no_warning(etTrans(.ev, .lc))
  })

  test_that("split copies that cannot be the requested infusion warn (#1668)", {
    # dur() on a middle target of splitBolusInfusion() is ignored
    .mid <- rxode2({
      splitBolusInfusion(depot, depot1, inf1, depot3)
      dur(inf1) <- 4
      d / dt(depot) <- 0
      d / dt(depot1) <- -depot1
      d / dt(inf1) <- -0.5 * inf1
      d / dt(depot3) <- -0.2 * depot3
    })
    .ev <- et(amt = 100, cmt = "depot") |> et(c(0, 1, 2, 4))
    .w <- testthat::capture_warnings(etTrans(.ev, .mid))
    expect_length(.w, 2L)
    expect_match(.w, "split bolus copies stay boluses.*'inf1' \\(dur\\(\\), 1 dose\\)", all = FALSE)
    # and the last target, the infusion target, has no dur()
    expect_match(.w, "infusion target .*'depot3' \\(1 dose\\)", all = FALSE)
    expect_no_warning(etTrans(.ev, .mid, checkModeledRateDur = FALSE))
    .last <- rxode2({
      splitBolusInfusion(depot, depot1, inf1, depot3)
      dur(depot3) <- 4
      d / dt(depot) <- 0
      d / dt(depot1) <- -depot1
      d / dt(inf1) <- -0.5 * inf1
      d / dt(depot3) <- -0.2 * depot3
    })
    expect_no_warning(etTrans(.ev, .last))

    # the designated infusion target has no dur()/rate()
    .noInf <- rxode2({
      splitInfusionBolus(depot, central, depot2)
      d / dt(depot) <- 0
      d / dt(depot2) <- -0.1 * depot2
      d / dt(central) <- -0.1 * central
    })
    .ev <- et(amt = 100, cmt = "depot") |> et(c(0, 1, 4))
    expect_warning(
      etTrans(.ev, .noInf),
      "infusion target .* has no 'rate\\(\\)'/'dur\\(\\)'.*'central' \\(1 dose\\)"
    )

    # a source that is its own infusion target just keeps its dose
    .self <- rxode2({
      splitInfusionBolus(depot, depot, depot2)
      d / dt(depot) <- -depot
      d / dt(depot2) <- -0.1 * depot2
    })
    expect_no_warning(etTrans(.ev, .self))

    # a split copy of a rate=-2 record into a target without dur()
    .rate2 <- rxode2({
      splitInfusion(depot, depot, depot2)
      dur(depot) <- 4
      d / dt(depot) <- -depot
      d / dt(depot2) <- -0.1 * depot2
    })
    .ev <- et(amt = 100, rate = -2, cmt = "depot") |> et(c(0, 1, 4))
    .w <- testthat::capture_warnings(etTrans(.ev, .rate2))
    expect_length(.w, 1L)
    expect_match(.w, "no 'dur\\(\\)' for: 'depot2' \\(1 dose\\)")
  })
})
