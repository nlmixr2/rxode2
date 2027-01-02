rxTest({
  # the model, the solves and the reference: helper-adjoint-pairs.R (its functions read the model from .harness)
  .harness <- .adjPairsHarness()
  list2env(as.list(.harness, all.names = TRUE), environment())

  test_that("a lag time that reads the directions (bolus): the landing time moves", {
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    # into the depot (linear in the dosed state)
    .M <- .mk(sprintf("alag(depot) = %s", .lag))
    expect_true(isTRUE(.M$x$jacComp$h2$depMove))
    .ev <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    .r <- .run(.M, .p3, .ev)
    .expectPairs(.r)
    .r4 <- .run(.M, .p3, .ev, cores = 4L)
    expect_identical(.r4$pair, .r$pair)
    # into the central compartment (its equation is not linear in the dosed state)
    .Mc <- .mk(sprintf("alag(central) = %s", .lag))
    .evc <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "central"))
    .expectPairs(.run(.Mc, .p3, .evc))
    # a lag and a bioavailability, both reading the directions
    .Mb <- .mk(c(
      sprintf("alag(central) = %s", .lag),
      "f(central) = exp(0.5*eka - 0.3*ecl*ecl)",
      "f(depot) = exp(0.2*ecl)"
    ))
    .expectPairs(.run(.Mb, .p3, .evc))
    # at steady state
    .evS <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 4, 8, 12))
    .expectPairs(.run(.M, .p3[1, ], .evS))
    # equations that read time are covered (their time derivatives are rows of the companion)
    .xt <- .rxAdjointExpand(
      rxModelVars(paste0(.zText(sprintf("alag(depot) = %s", .lag)), "\nd/dt(tm) = t*exp(eka)")),
      character(0),
      slots = FALSE,
      jac = FALSE,
      hvp = .eta,
      outputs = c(o1 = "central"),
      hess = TRUE
    )
    expect_true(isTRUE(.xt$jacComp$h2$depMove))
    expect_true(any(.xt$jacComp$h2$dep))
  })

  test_that("a lag time that reads a direction with two boluses into the lagged compartment landing together", {
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .M <- .mk(sprintf("alag(depot) = %s", .lag))
    # they add up and move as one: the rows are those of the forward sensitivities
    .ev <- .ev3(function(t) data.frame(time = t, evid = 1, amt = c(40, 20), cmt = "depot"))
    .expectPairs(.run(.M, .p3, .ev))
    # with a bioavailability that reads a direction as well
    .Mf <- .mk(c(sprintf("alag(depot) = %s", .lag), "f(depot) = exp(0.5*eka - 0.3*ecl*ecl)"))
    .expectPairs(.run(.Mf, .p3, .ev))
    expect_identical(.run(.M, .p3, .ev, cores = 4L)$pair, .run(.M, .p3, .ev)$pair)
  })

  test_that("a lag time that reads a direction with another kind of event landing at the same time", {
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .M <- .mk(sprintf("alag(depot) = %s", .lag))
    # subject 1's lag, so that a record at 4 + lag lands with the lagged bolus: the bolus's moving-time term reads the
    # states right before and after it among the records there
    .l1 <- exp(-0.7 + 0.4 * .p3$eka[1] - 0.2 * .p3$ecl[1] + 0.1 * .p3$eka[1] * .p3$ecl[1])
    .ev0 <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"), at = list(4, 4, 4))
    .ev0$rate <- 0
    .evAt <- function(...) {
      .ev <- rbind(.ev0, data.frame(id = 1, ...))
      .ev[order(.ev$id, .ev$time, -.ev$evid), ]
    }
    .at <- function(M, ...) suppressWarnings(.run(M, .p3, .evAt(...)))
    # a bolus and a replace record into the central compartment
    .expectPairs(.at(.M, time = 4 + .l1, evid = 1, amt = 15, cmt = "central", rate = 0))
    .expectPairs(.at(.M, time = 4 + .l1, evid = 5, amt = 15, cmt = "central", rate = 0))
    # an infusion starting there, and one stopping there
    .expectPairs(.at(.M, time = 4 + .l1, evid = 1, amt = 20, cmt = "central", rate = 10))
    .expectPairs(.at(.M, time = 4 + .l1 - 2, evid = 1, amt = 20, cmt = "central", rate = 10))
    # an infusion into the lagged compartment, recorded at the landing time
    .expectPairs(.at(.M, time = 4 + .l1, evid = 1, amt = 20, cmt = "depot", rate = 10))
    # with a bioavailability that reads a direction as well
    .Mf <- .mk(c(sprintf("alag(depot) = %s", .lag), "f(depot) = exp(0.5*eka - 0.3*ecl*ecl)"))
    .evf <- .evAt(time = 4 + .l1, evid = 1, amt = 15, cmt = "central", rate = 0)
    .rf <- suppressWarnings(.run(.Mf, .p3, .evf))
    .expectPairs(.rf)
    expect_identical(suppressWarnings(.run(.Mf, .p3, .evf, cores = 4L))$pair, .rf$pair)
    # a multiply record on a compartment without a lag time is served under such a lag time as well
    .expectPairs(.at(.M, time = 4 + .l1, evid = 6, amt = 0.5, cmt = "central", rate = 0))
  })

  test_that("a lag time that reads a direction with a reset (EVID 3) record (#2417)", {
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .M <- .mk(sprintf("alag(depot) = %s", .lag))
    .Mf <- .mk(c(sprintf("alag(depot) = %s", .lag), "f(depot) = exp(0.5*eka - 0.3*ecl*ecl)"))
    # boluses at 4 and 8 with a reset at 6 (subject 1: at an observation; subjects 2 and 3: the reset is the next
    # record after the bolus at 4 lands)
    .ev <- .ev3(
      function(t) data.frame(time = c(4, 6, 8), evid = c(1, 3, 1), amt = c(40, 0, 40), cmt = "depot"),
      at = list(0, 0, 0)
    )
    .r <- .run(.M, .p3, .ev)
    .expectPairs(.r)
    expect_identical(.run(.M, .p3, .ev, cores = 4L)$pair, .r$pair)
    .expectPairs(.run(.Mf, .p3, .ev))
    # a bolus and a reset an hour later, at, between and before observations, repeated
    .expectPairs(.run(
      .Mf,
      .p3,
      .ev3(function(t) {
        data.frame(time = t + c(0, 1), evid = c(1, 3), amt = c(40, 0), cmt = "depot")
      })
    ))
    # a reset at the landing time of a lagged bolus: the reset cancels the bolus (resetCancelsPending), so the rows are exact
    .l <- exp(-0.7 + 0.4 * .p3$eka - 0.2 * .p3$ecl + 0.1 * .p3$eka * .p3$ecl)
    .evL <- do.call(
      rbind,
      lapply(1:3, function(.i) {
        .d <- rbind(
          data.frame(time = c(0, 4, 4 + .l[.i], 8), evid = c(1, 1, 3, 1), amt = c(100, 40, 0, 40), cmt = "depot"),
          data.frame(time = c(1, 2, 4, 6, 8, 12, 16), evid = 0, amt = 0, cmt = "central")
        )
        cbind(id = .i, .d[order(.d$time, -.d$evid), ])
      })
    )
    .expectPairs(.run(.Mf, .p3, .evL))
    .expectPairs(.run(.M, .p3, .evL))
    # the bolus lands with the reset
    .expectPairs(.run(.Mf, .p3, .evL, resetCancelsPending = FALSE))
  })

  test_that("a lag time that reads a direction with an EVID 2 record at the dose's time", {
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .M <- .mk(sprintf("alag(depot) = %s", .lag))
    .ev <- .ev3(function(t) data.frame(time = t, evid = c(1, 2), amt = c(40, 0), cmt = c("depot", "central")))
    .r <- .run(.M, .p3, .ev)
    .expectPairs(.r)
    # an EVID 2 record is no event: the rows are those of the data without it
    .ev0 <- .ev[.ev$evid != 2, ]
    expect_equal(.run(.M, .p3, .ev0)$pair, .r$pair, tolerance = 1e-9)
  })
  test_that("a lag time that reads a covariate changing between the dose record and its landing", {
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    # the forward solve reads alag() with the dose record's covariates: so do the lag's rows
    .M <- .mk(sprintf("alag(depot) = %s*(1+0.05*WT)", .lag))
    .ev0 <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    for (.wt in list(
      function(t) ifelse(t < 5, 60, 90),
      function(t) 60 + 3 * t,
      function(t) ifelse(t < 0.2, 60, 90)
    )) {
      .ev <- .ev0
      .ev$WT <- .wt(.ev$time)
      .expectPairs(.run(.M, .p3, .ev))
    }
    .ev <- .ev0
    .ev$WT <- 60 + 3 * .ev$time
    .r <- .run(.M, .p3, .ev)
    expect_identical(.run(.M, .p3, .ev, cores = 4L)$pair, .r$pair)
    # the other piecewise constant interpolation; a covariate that is not piecewise constant is refused (NA rows)
    .expectPairs(.run(.M, .p3, .ev, covsInterpolation = "nocb"))
    .expectPairs(.run(.M, .p3, .ev, covsInterpolation = "midpoint"))
    # an interpolated covariate (linear): the lag's second time derivative gains the right-hand side's time derivative
    .expectPairs(.run(.M, .p3, .ev, covsInterpolation = "linear"))
    # ... and an amount that lands (f() reads it where the lag moves the landing): the amount's rows composed along the lag
    .Mfl <- .mk(c(sprintf("alag(depot) = %s", .lag), "f(depot) = exp(0.5*eka - 0.3*ecl*ecl)*(1+0.05*WT)"))
    .expectPairs(suppressWarnings(.run(.Mfl, .p3, .ev, covsInterpolation = "linear")))
    # (a covariate that is not linear in time, read nonlinearly by f())
    .evq <- .ev
    .evq$WT <- 60 + 3 * .evq$time + 0.2 * .evq$time^2
    .Mfq <- .mk(c(sprintf("alag(depot) = %s", .lag), "f(depot) = exp(0.5*eka - 0.3*ecl*ecl + 0.01*eka*WT)"))
    .expectPairs(suppressWarnings(.run(.Mfq, .p3, .evq, covsInterpolation = "linear")))
    .expectPairs(suppressWarnings(.run(.Mfq, .p3, .evq, covsInterpolation = "spline")), tolerance = 1e-7)
    # a landing right before a breakpoint of the interpolation (here a record 1e-6 later)
    .l1 <- exp(-0.7 + 0.4 * .p3$eka[1] - 0.2 * .p3$ecl[1] + 0.1 * .p3$eka[1] * .p3$ecl[1])
    .evb <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    .evb <- rbind(.evb, data.frame(id = 1, time = 4 + .l1 + 1e-6, evid = 2, amt = 0, cmt = "central"))
    .evb <- .evb[order(.evb$id, .evb$time, -.evb$evid), ]
    .evb$WT <- 60 + 3 * .evb$time
    .rb <- suppressWarnings(.run(.Mfl, .p3, .evb, covsInterpolation = "linear"))
    .expectPairs(.rb, 1e-7)
    # ... unless f() does not read the covariate
    .Mfn <- .mk(c(sprintf("alag(depot) = %s", .lag), "f(depot) = exp(0.5*eka - 0.3*ecl*ecl)", "wt2 = WT"))
    .expectPairs(suppressWarnings(.run(.Mfn, .p3, .evb, covsInterpolation = "linear")))
  })
  test_that("f() that compares a covariate which stands still with its own value, under such a lag time", {
    .ev <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    .ev$sex <- 1
    .lag <- "alag(depot) = exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .M <- .mk(c(.lag, "f(depot) = exp(0.5*eka - 0.3*ecl*ecl)*(1 - 0.2*(sex == 1))"))
    .expectPairs(suppressWarnings(.run(.M, .p3, .ev, covsInterpolation = "linear")))
  })
  test_that("f(), rate() and dur() that read the time under a lag time that reads a direction", {
    # a bolus and an infusion with a data duration read f() where they land, t + lag(p): its rows are composed along the
    # lag; f() of a fixed rate, rate() and dur() are read at the dose's record
    .lag <- "alag(depot) = exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .f <- "f(depot) = exp(0.5*eka - 0.3*ecl*ecl - 0.05*t*exp(0.3*ecl))"
    .ev <- function(rate = 0, what = "rate") {
      .e <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
      .e[[what]] <- ifelse(.e$amt == 40, rate, 0)
      .e
    }
    # (a bioavailability that reads the time only, and one that reads the directions as well)
    .Mt <- .mk(c(.lag, "f(depot) = exp(-0.05*t)"))
    .M <- .mk(c(.lag, .f))
    .expectPairs(.run(.Mt, .p3, .ev()))
    .r <- .run(.M, .p3, .ev())
    .expectPairs(.r)
    expect_identical(.run(.M, .p3, .ev(), cores = 4L)$pair, .r$pair)
    # two boluses landing together
    .expectPairs(.run(.M, .p3, .ev3(function(t) data.frame(time = t, evid = 1, amt = c(40, 20), cmt = "depot"))))
    # infusions: a data duration, a fixed rate, a modeled rate and a modeled duration
    .expectPairs(.run(.M, .p3, .ev(1.5, "dur")))
    .expectPairs(.run(.M, .p3, .ev(20)))
    .Mr <- .mk(c(.lag, .f, "rate(depot) = 20*exp(0.2*eka - 0.03*t)"))
    .expectPairs(.run(.Mr, .p3, .ev(-1), rateAtDoseTime = TRUE))
    .Md <- .mk(c(.lag, .f, "dur(depot) = 1.5*exp(0.2*eka - 0.03*t)"))
    .expectPairs(.run(.Md, .p3, .ev(-2), durAtDoseTime = TRUE))
    # (without these the solve reads them again at each record, which the rows do not follow)
    # (a subject without a record during an infusion is served)
    for (.r in suppressWarnings(list(.run(.Mr, .p3, .ev(-1)), .run(.Md, .p3, .ev(-2))))) {
      .na <- is.na(.r$pair[[1]][, 1])
      expect_true(any(.na))
      expect_lt(max(0, abs(.r$pair[[1]] - .r$ref[[1]])[!.na, ]), 1e-6 * max(abs(.r$ref[[1]])))
    }
  })
  test_that("a replace record under such a lag time with an f() that reads the time", {
    .lag <- "alag(depot) = exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .ev <- .ev3(function(t) data.frame(time = t, evid = 5, amt = 40, cmt = "depot"))
    for (.f in c("exp(-0.05*t)", "exp(0.5*eka - 0.3*ecl*ecl - 0.05*t*exp(0.3*ecl))", "exp(0.2*eka - 0.05*tad0())")) {
      .expectPairs(.run(.mk(c(.lag, paste("f(depot) =", .f))), .p3, .ev))
    }
  })
  test_that("f() under such a lag time where a difference in time would be wrong", {
    .lag <- "alag(depot) = exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .ev <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    .f <- function(x) .mk(c(.lag, paste("f(depot) =", x)))
    # the time after a dose does not change with the landing: the dose times move with it
    .r0 <- .run(.f("exp(0.2*eka - 0.05*tad0())"), .p3, .ev)
    .expectPairs(.r0)
    .expectPairs(.run(.f("exp(0.2*eka - 0.05*tafd0())"), .p3, .ev))
    for (.x in c("tad()", "tlast()", "tfirst()")) {
      .expectPairs(.run(.f(sprintf("exp(0.2*eka - 0.05*%s)", .x)), .p3, .ev))
    }
    # the first dose is one into another compartment, whose lag time is another one (none, or one with directions)
    .evO <- rbind(data.frame(id = 1:3, time = 0.1, evid = 1, amt = 30, cmt = "central"), .ev[.ev$time > 0.1, ])
    .evO <- .evO[order(.evO$id, .evO$time), ]
    for (.o in list(character(0), "alag(central) = exp(-1 - 0.3*eka + 0.2*ecl)")) {
      for (.x in c("tafd()", "tad(central)")) {
        .Mo <- .mk(c(.lag, .o, sprintf("f(depot) = exp(0.2*eka - 0.05*%s*exp(ecl))", .x)))
        .expectPairs(.run(.Mo, .p3, .evO))
        .expectPairs(.run(.Mo, .p3[1, ], .evO[.evO$id == 1, ], method = "dop853s"), 1e-7)
      }
    }
    # a switch in time right after a landing
    .l1 <- exp(-0.7 + 0.4 * .p3$eka[1] - 0.2 * .p3$ecl[1] + 0.1 * .p3$eka[1] * .p3$ecl[1])
    .expectPairs(.run(.f(sprintf("1 - 0.3*(t > %.17g)", 4 + .l1 + 0.003)), .p3, .ev))
    # step functions of the time, a switch inside && and alone, %% and abs()
    for (.x in c(
      "1 - 0.05*floor(t/3) + 0.1*eka",
      "1 - 0.1*(t > 3 && t < 9) - 0.1*(t > 3)",
      "1 + 0.1*eka - 0.02*(t %% 5)",
      "1 + 0.1*eka - 0.02*abs(t - 5)"
    )) {
      .expectPairs(.run(.f(.x), .p3, .ev))
    }
    # read at the dose's record the time stands still, but the dose times move: NA rows for a rate() or dur(), not
    # numbers (the forward sensitivities are not right there)
    .evR <- function(rate) {
      .e <- .ev
      .e$rate <- ifelse(.e$amt == 40, rate, 0)
      .e
    }
    .na <- function(M, ev, ...) expect_true(all(is.na(suppressWarnings(.run(M, .p3, ev, ...))$pair[[1]])))
    .expectPairs(.run(.f("exp(0.2*eka - 0.05*tad0())"), .p3, .evR(20)))
    .na(.mk(c(.lag, "rate(depot) = 20*exp(0.1*ecl - 0.03*tad0())")), .evR(-1))
    .na(.mk(c(.lag, "dur(depot) = 1.5*exp(0.1*ecl - 0.03*tad0())")), .evR(-2))
    # a switch right after a landing, next to an interpolated covariate
    .evC <- .ev
    .evC$WT <- 60 + 3 * .evC$time
    .Ms <- function(at) {
      .mk(c("alag(depot) = exp(-0.7 + 0.4*eka)", sprintf("f(depot) = exp(0.3*eka*WT/70)*(1 - 0.3*(t > %.17g))", at)))
    }
    .l4 <- 4 + exp(-0.7 + 0.4 * .p3$eka[1])
    .expectPairs(suppressWarnings(.run(.Ms(.l4 + 0.003), .p3, .evC, covsInterpolation = "linear")))
    .expectPairs(suppressWarnings(.run(.Ms(.l4 + 0.5), .p3, .evC, covsInterpolation = "linear")))
    # late times
    .evL <- .ev
    .evL$time <- .evL$time + 5000
    .expectPairs(.run(.f("0.7 + 0.3*sin(2*pi*t/24 + eka)"), .p3, .evL))
    # a covariate that jumps at the record a dose lands on: no derivative there, NA rows as the gradient is declined
    .p0 <- .p3
    .p0$eka <- .p0$ecl <- 0
    .evW <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"), at = list(3.5, 3.5, 3.5))
    .evW$WT <- 60 + 3 * .evW$time
    for (.x in c("exp(0.5*eka*WT/70 - 0.1*WT/70)", "exp(0.5*eka*WT/70 - 0.05*t)")) {
      .M <- .mk(c("alag(depot) = 0.5*exp(0.4*eka - 0.2*ecl)", paste("f(depot) =", .x)))
      for (.i in c("locf", "nocb", "midpoint")) {
        expect_true(all(is.na(suppressWarnings(.run(.M, .p0, .evW, covsInterpolation = .i))$pair[[1]])))
      }
    }
  })
  test_that("a lag time with the right-hand side reading a covariate interpolated in time: rows against finite differences", {
    skip_on_cran()
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .fOld <- .harness$.f
    on.exit({
      .harness$.f <- .fOld
      .harness$.ex <- lapply(.fOld, function(.r) parse(text = .r)[[1]])
    })
    # clearance scaled by the covariate: the right-hand side depends on time at a fixed state
    .harness$.f[["central"]] <- "exp(tka+eka)*depot - exp(tcl+ecl-tv)*(1+0.01*WT)*central*(1 + central/(50 + central))"
    .harness$.ex <- lapply(.harness$.f, function(.r) parse(text = .r)[[1]])
    expect_match(.base(), "(1+0.01*WT)", fixed = TRUE) # (the harness reads the model from .harness)
    .ex1 <- sprintf("alag(depot) = %s*(1+0.05*WT)", .lag)
    .M <- .mk(.ex1)
    .fw1 <- rxode2(.base(.ex1), calcSens = .eta)
    .ev <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    .ev$WT <- 60 + 3 * .ev$time
    .r <- .run(.M, .p3, .ev, covsInterpolation = "locf")
    .expectPairs(.r)
    # the forward model's third order refuses a linear covariate in the right-hand side: the reference is the second
    # derivative of the first-order forward model's x and tangents, by central differences in the directions
    .e <- as.data.frame(.ev)
    .nz <- length(.M$zn)
    .obi <- split(.e$evid == 0, .e$id)
    set.seed(7)
    .cv <- list(lapply(.obi, function(.o) {
      cbind(matrix(rnorm(sum(.o) * .nz), sum(.o), .nz), matrix(0, sum(.o), length(rxModelVars(.M$fw)$state) - .nz))
    }))
    .rl <- .rxAdjointSeeded(
      .M$fw,
      .p3,
      .ev,
      NULL,
      0L,
      method = "liblsodaadj",
      atol = 1e-11,
      rtol = 1e-11,
      atolSens = 1e-11,
      rtolSens = 1e-11,
      passes = list(.cv),
      jac = .M$jac,
      pairs = list(
        tan = .M$tan,
        par = seq_along(.eta) - 1L,
        all = TRUE,
        outSeed = list(list(lapply(.obi, function(.o) matrix(0, sum(.o), 1))))
      ),
      allBase = TRUE,
      covsInterpolation = "linear"
    )
    expect_true(all(is.finite(.rl$pairK[[1]][[1]])))
    .h <- 2e-3
    for (.i in 1:3) {
      .ei <- .e[.e$id == .i, ]
      .ot <- .ei$time[.ei$evid == 0]
      .z <- function(da, db) {
        .q <- .p3[.i, , drop = FALSE]
        .q$eka <- .q$eka + da
        .q$ecl <- .q$ecl + db
        .s <- as.data.frame(rxSolve(
          .fw1,
          .q,
          .ei,
          atol = 1e-13,
          rtol = 1e-13,
          atolSens = 1e-13,
          rtolSens = 1e-13,
          covsInterpolation = "linear"
        ))
        as.matrix(.s[match(.ot, .s$time), .M$zn])
      }
      .f0 <- .z(0, 0)
      .d2 <- list(
        (-.z(2 * .h, 0) + 16 * .z(.h, 0) - 30 * .f0 + 16 * .z(-.h, 0) - .z(-2 * .h, 0)) / (12 * .h^2),
        (.z(.h, .h) - .z(.h, -.h) - .z(-.h, .h) + .z(-.h, -.h)) / (4 * .h^2),
        (-.z(0, 2 * .h) + 16 * .z(0, .h) - 30 * .f0 + 16 * .z(0, -.h) - .z(0, -2 * .h)) / (12 * .h^2)
      )
      .cvi <- .cv[[1]][[.i]][, seq_len(.nz), drop = FALSE]
      .ref <- vapply(.d2, function(d) sum(.cvi * d), 0)
      expect_lt(max(abs(.rl$pairK[[1]][[1]][.i, ] - .ref)) / max(abs(.ref)), 1e-4)
    }
  })

  test_that("a lagged steady-state infusion that is longer than its interval", {
    # 6 h (one or two run at a time) and 8 h (always two): the period starts from the infusions that run all through it
    for (.l in c(0, 0.8)) {
      .M <- .mk(paste0("alag(central) = ", .l))
      for (.a in c(60, 80)) {
        .expectPairs(.run(.M, .p3, .mkEv(function(.i) et(amt = .a, rate = 10, ii = 4, ss = 1, cmt = "central"))))
      }
    }
  })

  test_that("equations that read the time, or a covariate interpolated in time, under a lag time that reads a direction", {
    .h <- .adjPairsHarness(c(
      depot = "-exp(tka+eka)*depot*(1 + 0.3*sin(t))",
      central = paste0(
        "exp(tka+eka)*depot*(1 + 0.3*sin(t)) - ",
        "exp(tcl+ecl-tv)*central*(1 + central/(50 + central))*(1 + 0.2*cos(0.5*t)*exp(ecl))"
      )
    ))
    .lag <- "alag(central) = exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .M <- .h$.mk(c(.lag, "f(central) = exp(0.5*eka - 0.3*ecl*ecl)"), third = FALSE)
    for (.rec in list(c(1, 0), c(1, 20), c(5, 0), c(6, 0))) {
      .ev <- .ev3(function(t) {
        data.frame(time = t, evid = .rec[1], amt = if (.rec[1] == 6) 0.6 else 40, cmt = "central")
      })
      .ev$rate <- ifelse(.ev$amt == 40 & .ev$evid == 1, .rec[2], 0)
      .expectPairs(.h$.run(.M, .p3, .ev, fd = TRUE), 1e-7)
    }
    .h <- .adjPairsHarness(c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))*(1 + 0.01*WT*exp(ecl))"
    ))
    .ev <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "central"))
    .ev$WT <- 6 + 3 * .ev$time
    .M <- .h$.mk(.lag, third = FALSE)
    for (.i in c("linear", "locf")) {
      .expectPairs(suppressWarnings(.h$.run(.M, .p3, .ev, covsInterpolation = .i, fd = TRUE)), 1e-7)
    }
  })

  test_that("more sets in one pass than a byte counts", {
    # (a multiply that moves gives the model states' costates more than one term)
    .h <- .adjPairsHarness(c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot*(1 + 0.01*central) - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))"
    ))
    .M <- .h$.mk("alag(central) = exp(-0.7 + 0.4*eka)")
    .e <- et(amt = 100, cmt = "depot") |> et(time = 3, amt = 1.6, evid = 6, cmt = "central") |> et(c(1, 2, 5, 9))
    .e <- as.data.frame(.e)
    .e$cmt <- ifelse(.e$evid == 0, "central", as.character(.e$cmt))
    .expectPairs(.h$.run(.M, .p3[1, ], .e, K = 131L))
  })

  test_that("a right-hand side that counts the doses: each side of a moving dose has its own dose history", {
    .h <- .adjPairsHarness(
      c(
        depot = "-exp(tka+eka)*depot",
        central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*(1 + 0.2*NDOSE)*central"
      ),
      calls = c(NDOSE = "dosenum()")
    )
    .M <- .h$.mk("alag(depot) = 0.5*exp(0.4*eka)", third = FALSE)
    .p <- .p3[1, ]
    .d <- data.frame(time = c(0, 4, 4, 6), evid = c(1, 1, 5, 6), amt = c(100, 60, 30, 0.5), cmt = "depot")
    .d$cmt[3] <- "central"
    for (.i in list(1:2, 1:4)) {
      .e <- rbind(.d[.i, ], data.frame(time = c(1, 2, 5, 7, 9), evid = 0, amt = 0, cmt = "central"))
      .e <- .e[order(.e$time, .e$evid == 0), ]
      for (.m in c("liblsodaadj", "dop853s", "ros4s")) {
        .expectPairs(.h$.run(.M, .p, .e, fd = TRUE, method = .m), 1e-7)
      }
    }
  })

  test_that("an f() or rate() at an extremum in the time since another dose", {
    .lag <- "alag(depot) = 0.5*exp(0.4*eka)"
    .e <- data.frame(time = c(0, 2.5, 1, 3, 4, 8), evid = c(1, 1, 0, 0, 0, 0), amt = c(100, 50, 0, 0, 0, 0))
    .e$cmt <- c("depot", rep("central", 5))
    .e$rate <- 0
    .e <- .e[order(.e$time), ]
    .p <- transform(.p3[1, ], eka = 0) # (tad0(depot) is 2 at the second dose)
    .M <- .mk(c(.lag, "f(central) = 1 + 0.1*(tad0(depot) - 2)^2"), third = FALSE)
    .Mr <- .mk(c(.lag, "rate(central) = 20*(1 + 0.1*(tad0(depot) - 2)^2)"), third = FALSE)
    for (.m in c("liblsodaadj", "dop853s")) {
      .expectPairs(.run(.M, .p, .e, fd = TRUE, method = .m), 1e-6)
      .r <- suppressWarnings(.run(
        .Mr,
        .p,
        transform(.e, rate = ifelse(time == 2.5, -1, 0)),
        fd = TRUE,
        method = .m,
        rateAtDoseTime = TRUE
      ))
      expect_true(all(is.na(.r$pair[[1]])))
      expect_true(all(.r$ok == 1L)) # (the rest of the subject is served)
    }
  })

  test_that("an f() that reads the time of a dose just before it, or the first of two that land together", {
    .p <- transform(.p3[1, ], eka = 0)
    .e <- function(time, cmt) {
      .d <- rbind(
        data.frame(time = time, evid = 1, amt = 60, cmt = cmt),
        data.frame(time = c(0.2, 3, 5, 9), evid = 0, amt = 0, cmt = "central")
      )
      .d[order(.d$time, .d$evid == 0), ]
    }
    # sqrt() has a singularity at 0: the reference is the same f() of a time that is written out
    .lag <- "alag(depot) = 0.5*exp(0.4*eka)"
    .M <- .mk(c(.lag, "f(central) = exp(0.1*sqrt(tad0(depot)))"), third = FALSE)
    .R <- .mk(c(.lag, "f(central) = exp(0.1*sqrt(0.51 - 0.5*exp(0.4*eka)))"))
    .M1 <- .mk(c(.lag, "f(central) = exp(-0.05*tafd())"), third = FALSE)
    for (.m in c("liblsodaadj", "dop853s")) {
      .r <- .run(.M, .p, .e(c(0, 0.51), c("depot", "central")), fd = TRUE, method = .m)
      .r$ref <- .run(.R, .p, .e(c(0, 0.51), c("depot", "central")), method = .m)$ref
      .expectPairs(.r, 1e-4)
      .t <- .e(c(0.5, 1, 4), c("depot", "central", "central"))
      .r <- suppressWarnings(.run(.M1, .p, .t, fd = TRUE, method = .m))
      expect_true(all(is.na(.r$pair[[1]])))
      .t$time[.t$time == 0.5] <- 0.4
      .expectPairs(.run(.M1, .p, .t, fd = TRUE, method = .m), 1e-6)
    }
  })

  test_that("an f() whose value, but not its derivative, stands still with the time since a lagged dose", {
    .M <- .mk(c("alag(depot) = exp(-0.7 + 0.4*eka)", "f(central) = 1 + ecl*tad(depot)"))
    .e <- .doseObs(data.frame(time = c(0, 3), evid = 1, amt = 40, cmt = c("depot", "central")))
    for (.m in c("liblsodaadj", "dop853s")) {
      .expectPairs(.run(.M, transform(.p3[1, ], eka = 0, ecl = 0), .e, method = .m))
    }
  })

  test_that("an f() with an ifelse() whose other branch overflows", {
    .M <- .mk(c(
      "alag(central) = exp(-0.7 + 0.4*eka)",
      "f(central) = ifelse(t > 200, exp(1000*(200 - t)), exp(0.2*ecl))"
    ))
    .expectPairs(.run(
      .M,
      .p3[1, ],
      .doseObs(data.frame(time = c(0, 3), evid = 1, amt = 40, cmt = c("depot", "central")))
    ))
  })

  test_that("an observation where the last dose lands: the solve holds jumps of the tangents back there", {
    .M <- .mk("alag(depot) = 0.5*exp(0.4*eka)")
    .e <- data.frame(time = c(0, 4, 1, 2, 4.5), evid = c(1, 1, 0, 0, 0), amt = c(100, 60, 0, 0, 0))
    .e$cmt <- ifelse(.e$evid == 1, "depot", "central")
    .e <- .e[order(.e$time), ]
    for (.m in c("liblsodaadj", "dop853s")) {
      .expectPairs(.run(.M, transform(.p3[1, ], eka = 0), .e, method = .m))
    }
  })
})

rxTest({
  test_that("the lagged steady-state pair rows are reported to nlmixr2est", {
    expect_true(.rxAdjointDoseFixes()[["sweepLagSs"]])
  })
})
