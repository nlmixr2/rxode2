rxTest({
  # the model, the solves and the reference: helper-adjoint-pairs.R (its functions read the model from .harness)
  .harness <- .adjPairsHarness()
  list2env(as.list(.harness, all.names = TRUE), environment())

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
    # a landing a breakpoint of the interpolation (here a record 1e-6 later) is too close to for the time differences:
    # NA rows for that subject, not numbers
    .l1 <- exp(-0.7 + 0.4 * .p3$eka[1] - 0.2 * .p3$ecl[1] + 0.1 * .p3$eka[1] * .p3$ecl[1])
    .evb <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    .evb <- rbind(.evb, data.frame(id = 1, time = 4 + .l1 + 1e-6, evid = 2, amt = 0, cmt = "central"))
    .evb <- .evb[order(.evb$id, .evb$time, -.evb$evid), ]
    .evb$WT <- 60 + 3 * .evb$time
    .rb <- suppressWarnings(.run(.Mfl, .p3, .evb, covsInterpolation = "linear"))
    expect_true(all(is.na(.rb$pair[[1]][1, ])))
    expect_lt(max(abs(.rb$pair[[1]][-1, ] - .rb$ref[[1]][-1, ]) / abs(.rb$ref[[1]][-1, ])), 1e-7)
    # ... unless f() does not read the covariate
    .Mfn <- .mk(c(sprintf("alag(depot) = %s", .lag), "f(depot) = exp(0.5*eka - 0.3*ecl*ecl)", "wt2 = WT"))
    .expectPairs(suppressWarnings(.run(.Mfn, .p3, .evb, covsInterpolation = "linear")))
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
})
