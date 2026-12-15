rxTest({
  test_that("infusionInto() gives one compartment two modeled durations", {
    m <- rxode2({
      dur(central) <- 4
      dur(zo2) <- 7
      f(central) <- 0.6
      f(zo2) <- 0.4
      infusionInto(zo2, central)
      d / dt(zo2) <- 0
      d / dt(central) <- -0.2 * central
    })
    mv <- rxModelVars(m)
    expect_equal(mv$infusionInto, match(c("zo2", "central"), mv$state))
    ref <- rxode2({
      d / dt(central) <- -0.2 * central
    })
    ev <- et(amt = 100, cmt = "central", rate = -2) |>
      et(amt = 100, cmt = "zo2", rate = -2) |>
      et(seq(0, 24, by = 0.5))
    s <- rxSolve(m, ev)
    evr <- et(amt = 60, cmt = "central", dur = 4) |>
      et(amt = 40, cmt = "central", dur = 7) |>
      et(seq(0, 24, by = 0.5))
    r <- rxSolve(ref, evr)
    expect_equal(s$central, r$central, tolerance = 1e-6)
    expect_true(all(s$zo2 == 0))
  })

  test_that("infusionInto() moves boluses and lagged doses to the target", {
    m <- rxode2({
      alag(zo2) <- 1.5
      f(zo2) <- 0.5
      infusionInto(zo2, central)
      d / dt(zo2) <- 0
      d / dt(central) <- -0.2 * central
    })
    ref <- rxode2({
      d / dt(central) <- -0.2 * central
    })
    s <- rxSolve(m, et(amt = 100, cmt = "zo2") |> et(seq(0, 12, by = 0.25)))
    r <- rxSolve(ref, et(amt = 50, cmt = "central", time = 1.5) |> et(seq(0, 12, by = 0.25)))
    expect_equal(s$central, r$central, tolerance = 1e-6)
    expect_true(all(s$zo2 == 0))
  })

  test_that("replace and multiply records cannot address an infusionInto() port", {
    m <- rxode2({
      infusionInto(zo2, central)
      d / dt(zo2) <- 0
      d / dt(central) <- -0.2 * central
    })
    expect_error(rxSolve(m, et(amt = 5, cmt = "zo2", evid = 5, time = 1) |> et(0:4)), "infusionInto")
    expect_error(rxSolve(m, et(amt = 2, cmt = "zo2", evid = 6, time = 1) |> et(0:4)), "infusionInto")
    expect_no_error(rxSolve(m, et(amt = 5, cmt = "central", evid = 5, time = 1) |> et(0:4)))
  })

  test_that("infusionInto() moves the event sensitivities of a modeled duration", {
    .mod <- "
      cl <- exp(tcl); v <- exp(tv)
      dur(central) <- exp(td1)
      dur(zo2) <- exp(td2 + eta_d)
      infusionInto(zo2, central)
      d/dt(zo2) <- 0
      d/dt(central) <- -cl / v * central
    "
    pars <- c(tcl = 1, tv = 2, td1 = log(2), td2 = log(6), eta_d = 0)
    e <- et(amt = 60, cmt = "central", rate = -2) |>
      et(amt = 40, cmt = "zo2", rate = -2) |>
      et(seq(0.1, 14, 0.37))
    .solve <- function(p) {
      rxSolve(rxode2(.mod, calcSens = "eta_d", eventSens = "jump"), e, p)
    }
    sj <- .solve(pars)
    expect_true(all(sj$rx__sens_zo2_BY_eta_d__ == 0))
    h <- 1e-4
    pp <- pars
    pp["eta_d"] <- h
    pm <- pars
    pm["eta_d"] <- -h
    fd <- (.solve(pp)$central - .solve(pm)$central) / (2 * h)
    expect_equal(sj$rx__sens_central_BY_eta_d__, fd, tolerance = 1e-2)
    expect_gt(max(abs(fd)), 1)
  })

  test_that("infusionInto() moves the lag sensitivity of a bolus into a port", {
    .mod <- "
      cl <- exp(tcl); v <- exp(tv)
      alag(zo2) <- exp(tl + eta_l)
      infusionInto(zo2, central)
      d/dt(zo2) <- 0
      d/dt(central) <- -cl / v * central
    "
    pars <- c(tcl = 1, tv = 2, tl = log(1.5), eta_l = 0)
    e <- et(amt = 40, cmt = "zo2") |>
      et(seq(0.1, 14, 0.37))
    .solve <- function(p) {
      rxSolve(rxode2(.mod, calcSens = "eta_l", eventSens = "jump"), e, p)
    }
    sj <- .solve(pars)
    h <- 1e-4
    pp <- pars
    pp["eta_l"] <- h
    pm <- pars
    pm["eta_l"] <- -h
    fd <- (.solve(pp)$central - .solve(pm)$central) / (2 * h)
    expect_equal(sj$rx__sens_central_BY_eta_l__, fd, tolerance = 1e-3)
    expect_gt(max(abs(fd)), 1)
  })

  test_that("rxS() carries infusionInto() with the d/dt() lines", {
    m <- rxode2({
      dur(zo2) <- 7
      infusionInto(zo2, central)
      d / dt(zo2) <- 0
      d / dt(central) <- -0.2 * central
    })
    expect_true("infusionInto(zo2, central);" %in% rxS(m)$..ddt)
  })

  test_that("infusionInto() is refused where it cannot work", {
    .refused <- function(txt, msg) {
      .err <- NULL
      .out <- utils::capture.output(.err <- tryCatch(rxode2(txt), error = function(e) e))
      expect_s3_class(.err, "error")
      expect_true(any(grepl(msg, c(.out, conditionMessage(.err)), fixed = TRUE)))
    }
    .refused("infusionInto(central, central)\nd/dt(central) <- -central", "two different compartments")
    .refused("infusionInto(zo2, central)\nd/dt(central) <- -central", "needs a d/dt()")
    .refused(
      "infusionInto(zo2, central)\ninfusionInto(zo3, zo2)\nd/dt(zo2) <- 0\nd/dt(zo3) <- 0\nd/dt(central) <- -central",
      "both a source and a target"
    )
  })
})
