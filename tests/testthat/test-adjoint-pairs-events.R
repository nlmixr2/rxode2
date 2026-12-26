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
})
