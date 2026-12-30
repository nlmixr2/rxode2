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
  test_that("a stiff model: the pair rows of the implicit methods keep their order", {
    .h <- .adjPairsHarness(c(
      depot = "-exp(tka+eka)*depot",
      central = "-3000*central*exp(ecl) + 100*exp(tcl+ecl)*depot*(1+depot/(50+depot)) + 500*exp(2*eka)"
    ))
    .M <- .h$.mk()
    .e <- .doseObs(data.frame(time = 0, evid = 1, amt = 40, cmt = "depot"))
    .expectPairs(.h$.run(.M, .p3[1, ], .e, tol = 1e-8, method = "ros4s"), 1e-6)
    .expectPairs(.h$.run(.M, .p3[1, ], .e, tol = 1e-8, method = "radauiia5s"), 1e-6)
  })

  test_that("an observation before a reset at the first time takes the initial value of the start", {
    .h <- .adjPairsHarness(ini = c(central = "exp(eka)*wt"))
    .M <- .h$.mk(third = FALSE)
    .e <- data.frame(time = c(0, 0, 0.5, 1, 2.7), evid = c(0, 3, 1, 0, 0), amt = c(0, 0, 40, 0, 0))
    .e$cmt <- ifelse(.e$evid == 1, "depot", "central")
    .e$wt <- c(1, 2, 2, 2, 2)
    for (.m in c("liblsodaadj", "dop853s")) {
      .expectPairs(.h$.run(.M, .p3[1, ], .e, fd = TRUE, method = .m, tieOrder = "data"), 1e-6)
    }
  })

  test_that("an output that reads the time since a dose is read with the doses given by then", {
    .M <- .mk(third = FALSE)
    .x <- .rxAdjointExpand(
      rxModelVars(.harness$.zText()),
      character(0),
      slots = FALSE,
      jac = FALSE,
      hvp = c("eka", "ecl"),
      outputs = c(o1 = "central^2*tad0(depot)"),
      hess = TRUE
    )
    .jac <- c(list(model = .rxAdjointVjpModel(.M$fw, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    .t <- c(1, 3, 6, 9)
    .e <- data.frame(time = c(0, 5, .t), evid = c(1, 1, 0, 0, 0, 0), amt = c(40, 40, 0, 0, 0, 0))
    .e$cmt <- ifelse(.e$evid == 1, "depot", "central")
    .e <- .e[order(.e$time), ]
    .s <- as.data.frame(rxSolve(.M$fw, .p3[1, ], .e, method = "liblsoda", atol = 1e-12, rtol = 1e-12))
    .s <- .s[match(3, .s$time), ]
    .a <- .s$rx__sens_central_BY_eka__
    .b <- .s$rx__sens_central_BY_ecl__
    .n <- length(rxModelVars(.M$fw)$state)
    for (.m in c("liblsodaadj", "dop853s", "ros4s")) {
      .r <- .rxAdjointSeeded(
        .M$fw,
        .p3[1, ],
        .e,
        NULL,
        0L,
        method = .m,
        atol = 1e-11,
        rtol = 1e-11,
        atolSens = 1e-11,
        rtolSens = 1e-11,
        passes = list(list(list(matrix(0, 4, .n)))),
        jac = .jac,
        pairs = list(tan = .M$tan, par = 0:1, all = TRUE, outSeed = list(list(list(matrix(c(0, 1, 0, 0), 4, 1))))),
        allBase = TRUE
      )
      # (the dose at 5 is not given yet at 3: d2(3 central^2) of the tangents)
      expect_equal(as.vector(unlist(.r$pairK)), 6 * c(.a^2, .a * .b, .b^2), tolerance = 1e-6, info = .m)
    }
  })

  test_that("a modeled rate that a later record reads again: also where only its derivative changes", {
    .M <- .mk("rate(central) = 10 + ecl*wt", third = FALSE)
    .e <- data.frame(time = c(0, 1, 2.7, 4.1, 7.3), evid = c(1, 0, 0, 0, 0), amt = c(60, 0, 0, 0, 0))
    .e$rate <- c(-1, 0, 0, 0, 0)
    .e$cmt <- "central"
    .e$wt <- c(0, 1, 1, 1, 1)
    .p <- transform(.p3[1, ], ecl = 0)
    for (.m in c("liblsodaadj", "dop853s")) {
      .r <- .run(.M, .p, .e, fd = TRUE, method = .m, rateAtDoseTime = FALSE)
      expect_true(all(is.na(.r$pair[[1]])))
      .expectPairs(.run(.M, .p, .e, fd = TRUE, method = .m, rateAtDoseTime = TRUE), 1e-6)
    }
  })
})
