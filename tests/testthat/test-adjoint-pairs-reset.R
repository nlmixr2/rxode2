rxTest({
  # Pair rows of the liblsodaadj reversal for subjects with reset (EVID 3) records when a lag time reads a direction,
  # against the forward third-order sensitivities (the harness of helper-adjoint-pairs.R)
  list2env(as.list(.adjPairsHarness(), all.names = TRUE), environment())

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
    # a reset at the landing time of a lagged bolus: NA rows, not numbers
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
    expect_true(all(is.na(.run(.Mf, .p3, .evL)$pair[[1]])))
  })
})
