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
