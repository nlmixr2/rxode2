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
    # at steady state the rows are not formed
    .evS <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 4, 8, 12))
    expect_true(all(is.na(.run(.M, .p3[1, ], .evS)$pair[[1]])))
    # equations that read time: no lag rows (the second time derivative of the state would need f_t)
    .xt <- .rxAdjointExpand(
      rxModelVars(paste0(.zText(sprintf("alag(depot) = %s", .lag)), "\nd/dt(tm) = t*exp(eka)")),
      character(0),
      slots = FALSE,
      jac = FALSE,
      hvp = .eta,
      outputs = c(o1 = "central"),
      hess = TRUE
    )
    expect_false(isTRUE(.xt$jacComp$h2$depMove))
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
    # the bolus lands with the reset: NA rows, not numbers
    expect_true(all(is.na(.run(.Mf, .p3, .evL, resetCancelsPending = FALSE)$pair[[1]])))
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

  test_that("a lag time that reads a direction some state has no tangent along (a pruned layout): rows, not NA", {
    # the depot never reads ecl, so its tangent along (ecl, eka) is structurally zero: a pruned layout drops it
    .lag <- "exp(-0.7 + 0.4*eka)"
    .drop <- function(M) {
      M$tan[1L, match("rx__sens_depot_BY_ecl__", M$zn)] <- -1L
      M
    }
    .M <- .drop(.mk(sprintf("alag(depot) = %s", .lag)))
    expect_equal(sum(.M$tan < 0L), 1L)
    # a bolus whose landing time moves (lagPrep)
    .expectPairs(.run(.M, .p3, .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))))
    # an infusion whose start and stop move (infPrep)
    .evI <- do.call(
      rbind,
      lapply(1:3, function(.i) {
        .o <- data.frame(time = c(0.5, 1, 2, 4, 6.2, 8, 12, 16), evid = 0, amt = 0, cmt = "central", rate = 0)
        .d <- data.frame(time = c(0, 6), evid = 1, amt = c(100, 50), cmt = "depot", rate = 40)
        .d <- rbind(.o, .d)
        cbind(id = .i, .d[order(.d$time, -.d$evid), ])
      })
    )
    .expectPairs(.run(.M, .p3, .evI))
    # a dropped tangent of a state that moves at the landing time: its total derivative there is its rate times the
    # lag's derivative, not 0, so the rows are NA, not numbers
    .Mc <- .mk("alag(central) = exp(-0.7 + 0.3*ecl)")
    .evC <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "central"))
    .expectPairs(.run(.Mc, .p3, .evC))
    .Mc$tan[2L, match("depot", .Mc$zn)] <- -1L
    expect_true(all(is.na(.run(.Mc, .p3, .evC)$pair[[1]])))
  })
})
