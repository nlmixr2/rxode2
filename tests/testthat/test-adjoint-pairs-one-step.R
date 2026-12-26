rxTest({
  # the model, the solves and the reference: helper-adjoint-pairs.R
  .harness <- .adjPairsHarness()
  list2env(as.list(.harness, all.names = TRUE), environment())

  test_that("the one-step methods form the pair rows by the same rule of the dosing records", {
    .M <- .mk(c(
      "alag(central) = exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)",
      "f(central) = exp(0.5*eka - 0.3*ecl*ecl)",
      "f(depot) = exp(0.2*ecl)",
      # (assigned variables of the model: its own lhs)
      "k1 = exp(tka + eka)",
      "k2 = 3 + tcl"
    ))
    .d <- function(time, evid = 1, amt = 40, rate = 0, ii = 0, ss = 0, cmt = "central") {
      data.frame(id = 1, time, evid, amt, rate, ii, ss, cmt)
    }
    .ev <- function(...) {
      .e <- rbind(..., .d(c(1, 2.2, 4, 6.3, 9, 13, 18), 0, 0))
      .e[order(.e$time, .e$evid == 0), ]
    }
    # boluses, an infusion, replace and multiply records, a reset; steady states: a bolus, an infusion, an added one
    .evs <- list(
      .ev(.d(0, amt = 100, cmt = "depot"), .d(3, rate = 20), .d(5, 6, 0.6), .d(8, 5, 25), .d(11)),
      .ev(.d(0), .d(5, 3), .d(5.1, rate = 30)),
      .ev(.d(0, cmt = "depot"), .d(3, ii = 6, ss = 1)),
      .ev(.d(0, rate = 20, ii = 6, ss = 1), .d(8, ii = 7, ss = 2, cmt = "depot"))
    )
    .tol <- c(dop853s = 1e-7, radauiia5s = 1e-6, ros4s = 1e-4)
    for (.m in names(.tol)) {
      for (.e in .evs) {
        .expectPairs(.run(.M, .p3[1, ], .e, tol = if (.m == "ros4s") 1e-9 else 1e-11, method = .m), .tol[[.m]])
      }
    }
    .r <- .run(.M, .p3, .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "central")), method = "dop853s")
    .expectPairs(.r, 1e-7)
    .r4 <- .run(
      .M,
      .p3,
      .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "central")),
      method = "dop853s",
      cores = 4L
    )
    expect_identical(.r4$pair, .r$pair)
  })
})
