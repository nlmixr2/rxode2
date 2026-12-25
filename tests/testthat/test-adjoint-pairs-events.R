rxTest({
  # the model, the solves and the reference: helper-adjoint-pairs.R (its functions read the model from .harness)
  .harness <- .adjPairsHarness()
  list2env(as.list(.harness, all.names = TRUE), environment())

  test_that("pair rows without event records beyond a bolus agree with the forward sensitivities (the harness)", {
    .M <- .mk()
    .ev <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    .r <- .run(.M, .p3, .ev)
    .expectPairs(.r)
  })

  test_that("EVID 2 records (no jump, no solver restart): no pair term", {
    .M <- .mk()
    .ev <- .ev3(function(t) data.frame(time = t + c(0, 0.3), evid = 2, amt = 0, cmt = c("central", "depot")))
    .r <- .run(.M, .p3, .ev)
    .expectPairs(.r)
    # the same rows as the data without those records (they are not solver restarts)
    .ev0 <- .ev[.ev$evid != 2, ]
    .r0 <- .run(.M, .p3, .ev0)
    expect_equal(.r$pair, .r0$pair, tolerance = 1e-9)
  })

  test_that("replace (EVID 5) and multiply (EVID 6) records: the tangents' costates jump with the compartment", {
    .M <- .mk()
    .evM <- .ev3(function(t) data.frame(time = t, evid = 6, amt = 0.6, cmt = "central"))
    .expectPairs(.run(.M, .p3, .evM))
    .evR <- .ev3(function(t) data.frame(time = t, evid = 5, amt = 7, cmt = "central"))
    .expectPairs(.run(.M, .p3, .evR))
    # both, on both compartments, with a dose at the same time
    .evB <- .ev3(function(t) {
      data.frame(
        time = t,
        evid = c(6, 5, 1, 6),
        amt = c(1.5, 20, 30, 0.8),
        cmt = c("depot", "central", "depot", "central")
      )
    })
    .r <- .run(.M, .p3, .evB)
    .expectPairs(.r)
    # 1 and 4 threads: identical
    .r4 <- .run(.M, .p3, .evB, cores = 4L)
    expect_identical(.r4$pair, .r$pair)
    # at the last observation's time (no solver segment opens after it)
    .evL <- .ev3(
      function(t) data.frame(time = t, evid = c(6, 5), amt = c(0.6, 20), cmt = c("central", "depot")),
      at = list(16, 14, 20)
    )
    .expectPairs(.run(.M, .p3, .evL))
  })

  test_that("a bioavailability that reads the directions: the bolus's second-order jump term", {
    .M <- .mk("f(depot) = exp(0.5*eka - 0.3*ecl*ecl + 0.2*eka*ecl)")
    expect_true(isTRUE(.M$x$jacComp$h2$depBolus))
    expect_true(any(.M$x$jacComp$h2$row >= 1048576L + 16L))
    # doses at, between and before observations, repeated; the first at the subject's first record
    .ev <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    .r <- .run(.M, .p3, .ev)
    .expectPairs(.r)
    .r4 <- .run(.M, .p3, .ev, cores = 4L)
    expect_identical(.r4$pair, .r$pair)
    # at the last observation's time
    .evL <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"), at = list(16, 14, 20))
    .expectPairs(.run(.M, .p3, .evL))
    # a replace record sets the compartment to F amt: the same term
    .evP <- .ev3(function(t) data.frame(time = t, evid = 5, amt = 30, cmt = "depot"))
    .expectPairs(.run(.M, .p3, .evP))
    # a multiply record on a compartment whose F and lag read no direction (central) is the costate's scaling: rows
    # formed.  On the depot its factor is the bioavailability's too (multPrep): rows formed
    .evR <- et(amt = 100, cmt = "depot") |> et(time = 2, evid = 6, amt = 0.5, cmt = "central") |> et(c(1, 4, 8, 12))
    .expectPairs(.run(.M, .p3[1, ], .evR))
    .evRD <- et(amt = 100, cmt = "depot") |> et(time = 2, evid = 6, amt = 0.5, cmt = "depot") |> et(c(1, 4, 8, 12))
    .expectPairs(.run(.M, .p3[1, ], .evRD))
    # with declared blocks of the model states (the tangents' jump feeds the model states' vector)
    .Mb <- .M
    .Mb$jac <- c(.Mb$jac, list(blk = cbind(.M$tan[, 1:2], matrix(-1L, 2, ncol(.M$tan) - 2))))
    .expectPairs(.run(.Mb, .p3[1, ], .evRD))
    # three subjects, two records on the depot (one before the dose has gone), and with a dose at the same time
    .evRM <- .ev3(function(t) data.frame(time = t, evid = c(6, 1), amt = c(0.6, 25), cmt = "depot"))
    .rRM <- .run(.M, .p3, .evRM)
    .expectPairs(.rRM)
    expect_identical(.run(.M, .p3, .evRM, cores = 4L)$pair, .rRM$pair)
    .expectPairs(.run(.Mb, .p3, .evRM))
    # a dose before the multiply record at one time
    .evDM <- do.call(
      rbind,
      lapply(1:3, function(.i) {
        cbind(
          id = .i,
          data.frame(
            time = c(0, 0.5, 1, 2, 3, 3, 4, 8, 12, 16),
            evid = c(1, 0, 0, 0, 1, 6, 0, 0, 0, 0),
            amt = c(100, 0, 0, 0, 25, 0.6, 0, 0, 0, 0),
            cmt = c("depot", rep("central", 3), "depot", "depot", rep("central", 4))
          )
        )
      })
    )
    .expectPairs(.run(.M, .p3, .evDM))
    .expectPairs(.run(.Mb, .p3, .evDM))
    .evR2 <- .ev3(
      function(t) data.frame(time = t, evid = 6, amt = 0.6, cmt = "depot"),
      at = list(c(0.4, 4), 1, c(0.5, 7))
    )
    .expectPairs(.run(.M, .p3, .evR2))
    # the multiply at the last observation's time
    .evRL <- .ev3(function(t) data.frame(time = t, evid = 6, amt = 0.6, cmt = "depot"), at = list(16, 14, 20))
    .expectPairs(.run(.M, .p3, .evRL))
    # a bioavailability that reads one direction only, the other a state's tangent only
    .M1 <- .mk("f(depot) = exp(0.4*ecl)")
    .expectPairs(.run(.M1, .p3, .evRM))
    .M2 <- .mk(c("f(depot) = exp(0.3*eka + 0.2*ecl)", "f(central) = exp(-0.4*eka)"))
    .evRB <- .ev3(function(t) data.frame(time = t, evid = 6, amt = c(0.6, 1.4), cmt = c("depot", "central")))
    .expectPairs(.run(.M2, .p3, .evRB))
    .evS <- et(amt = 100, rate = 50, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 4, 8, 12))
    .expectPairs(.run(.M, .p3[1, ], .evS))
    # a steady-state bolus: the period's dose term with the fixed point's costate, then later doses
    .evB <- et(amt = 100, cmt = "depot", ii = 12, ss = 1, addl = 1) |> et(c(0, 1, 4, 8, 12, 13, 20))
    .expectPairs(.run(.M, .p3[2, ], .evB))
    # a duration that reads a direction with equations that read time is covered
    .xl <- .rxAdjointExpand(
      rxModelVars(paste0(.zText("dur(depot) = exp(eka)"), "\nd/dt(tm) = t*exp(eka)")),
      character(0),
      slots = FALSE,
      jac = FALSE,
      hvp = .eta,
      outputs = c(o1 = "central"),
      hess = TRUE
    )
    expect_true(any(.xl$jacComp$h2$dep))
    expect_true(isTRUE(.xl$jacComp$h2$depMove))
  })

  test_that("infusions whose rate, duration, bioavailability or lag time reads the directions", {
    .mod <- "exp(%s + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    # three subjects, an infusion at the first record and a second one later; `rate`, `dur` as in the data
    .evI <- function(cmt, rate = 0, dur = 0, t2 = c(6, 7.5, 9)) {
      .tm <- list(c(0.5, 1, 2, 4, 6.2, 8, 12, 16), c(0, 0.25, 2, 4, 5, 9, 12, 14), c(1, 3, 4, 7, 10, 13, 20))
      do.call(
        rbind,
        lapply(1:3, function(.i) {
          .o <- data.frame(time = .tm[[.i]], evid = 0, amt = 0, cmt = "central", rate = 0, dur = 0)
          .d <- data.frame(time = c(0, t2[.i]), evid = 1, amt = c(100, 50), cmt = cmt, rate = rate, dur = dur)
          .d <- rbind(.o, .d)
          cbind(id = .i, .d[order(.d$time, -.d$evid), ])
        })
      )
    }
    # modeled duration
    .Md <- .mk(sprintf("dur(depot) = %s", sprintf(.mod, "0.5")))
    expect_true(isTRUE(.Md$x$jacComp$h2$depMove))
    expect_identical(unname(.Md$x$jacComp$h2$depKinds), c(FALSE, FALSE, FALSE, TRUE))
    .rd <- .run(.Md, .p3, .evI("depot", rate = -2))
    .expectPairs(.rd)
    expect_identical(.run(.Md, .p3, .evI("depot", rate = -2), cores = 4L)$pair, .rd$pair)
    # modeled rate, into the central compartment
    .Mr <- .mk(sprintf("rate(central) = %s", sprintf(.mod, "3")))
    .expectPairs(.run(.Mr, .p3, .evI("central", rate = -1)))
    # a bioavailability on a fixed rate (the stop moves) and on a fixed duration (the rate scales)
    .Mf <- .mk("f(central) = exp(0.3*eka - 0.2*ecl + 0.1*eka*ecl)")
    .expectPairs(.run(.Mf, .p3, .evI("central", rate = 40)))
    .expectPairs(.run(.Mf, .p3, .evI("central", dur = 2)))
    # a lag time on an infusion (start and stop move)
    .Ml <- .mk(sprintf("alag(central) = %s", sprintf(.mod, "-0.7")))
    .expectPairs(.run(.Ml, .p3, .evI("central", rate = 40)))
    # ... reading a covariate that changes between the record and the landing
    .Mlw <- .mk(sprintf("alag(central) = %s*(1+0.05*WT)", sprintf(.mod, "-0.7")))
    .evw <- .evI("central", rate = 40)
    .evw$WT <- 60 + 3 * .evw$time
    .expectPairs(.run(.Mlw, .p3, .evw))
    # all of them: modeled duration with a bioavailability and a lag time
    .Ma <- .mk(c(
      sprintf("dur(depot) = %s", sprintf(.mod, "0.5")),
      "f(depot) = exp(0.3*eka - 0.2*ecl)",
      sprintf("alag(depot) = %s", sprintf(.mod, "-0.7"))
    ))
    .expectPairs(.run(.Ma, .p3, .evI("depot", rate = -2)))
    # a layout that carries each mixed second-order tangent once
    .Ms <- .mk(
      c(
        sprintf("dur(depot) = %s", sprintf(.mod, "0.5")),
        "f(depot) = exp(0.3*eka - 0.2*ecl)",
        sprintf("alag(depot) = %s", sprintf(.mod, "-0.7"))
      ),
      sym = TRUE
    )
    .expectPairs(.run(.Ms, .p3, .evI("depot", rate = -2)))
    # with a parameter that is a direction of the pairs but has no tangents among the base states
    .h <- .adjPairsHarness(theta = "tv")
    .Mt <- .h$.mk(
      c("dur(depot) = exp(0.5*eka + 0.1*tv)", "f(depot) = exp(0.2*ecl)", "alag(depot) = exp(-1 + 0.3*eka + 0.1*tv)"),
      third = FALSE
    )
    .expectPairs(.h$.run(.Mt, .p3, .evI("depot", rate = -2), fd = TRUE), 1e-7)
    # and boluses under the same model (a bolus into the depot does not read its dur(): rxode2 says so)
    .expectPairs(suppressWarnings(
      .run(.Ma, .p3, .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "central")))
    ))
  })

  test_that("a lagged dose that switches on a compartment with inflow", {
    .M <- .mk("alag(central) = exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)")
    for (.dur in c(0, 2)) {
      .e <- data.frame(
        id = 1,
        time = c(0, 1, 2, 3, 3.2, 4, 6, 9),
        evid = c(1, 0, 2, 1, 0, 0, 0, 0),
        amt = c(80, 0, 0, 50, 0, 0, 0, 0),
        cmt = c("depot", "central", "-central", rep("central", 5)),
        dur = c(0, 0, 0, .dur, 0, 0, 0, 0)
      )
      .expectPairs(.run(.M, .p3[1, ], .e))
      .expectPairs(.run(.M, .p3[1, ], .e, method = "dop853s"), 1e-7)
    }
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
    # lag's derivative
    .Mc <- .mk("alag(central) = exp(-0.7 + 0.3*ecl)")
    .evC <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "central"))
    .expectPairs(.run(.Mc, .p3, .evC))
    .Mc$tan[2L, match("depot", .Mc$zn)] <- -1L
    .expectPairs(.run(.Mc, .p3, .evC))
  })
})
