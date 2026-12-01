rxTest({
  test_that("flag off leaves the model text unchanged", {
    .m0 <- .build(.warf, .warfE, NULL)
    .m1 <- .build(.warf, .warfE, FALSE)
    expect_identical(rxNorm(.m1), rxNorm(.m0))
    expect_length(.sens(.m1), 9L)
  })

  test_that("2-cmt oral, q=3: depot sens to cl and v pruned", {
    .full <- .build(.warf, .warfE, FALSE)
    .pr <- .build(.warf, .warfE, TRUE)
    expect_setequal(setdiff(.sens(.full), .sens(.pr)), .sn("depot", c("eta.cl", "eta.v")))
    .cmp(.full, .pr, .warfP)
  })

  test_that("transit chain + effect compartment: 13 of 24 pruned", {
    .full <- .build(.tr, .trE, FALSE)
    .pr <- .build(.tr, .trE, TRUE)
    .z <- c(
      .sn(rep(c("depot", "t1", "t2", "t3"), 3), rep(c("eta.cl", "eta.v", "eta.ke0"), each = 4)),
      .sn("center", "eta.ke0")
    )
    expect_setequal(setdiff(.sens(.full), .sens(.pr)), .z)
    .cmp(.full, .pr, .trP)
  })

  test_that("second order: zero first- and second-order states pruned", {
    .full <- .build(.warf, .warfE, FALSE, .warfE)
    .pr <- .build(.warf, .warfE, TRUE, .warfE)
    .pairs <- expand.grid(p = .warfE, q = .warfE, stringsAsFactors = FALSE)
    .pairs <- .pairs[!(.pairs$p == "eta.ka" & .pairs$q == "eta.ka"), ]
    expect_setequal(
      setdiff(.sens(.full), .sens(.pr)),
      c(.sn("depot", c("eta.cl", "eta.v")), .sn("depot", .pairs$p, .pairs$q))
    )
    .cmp(.full, .pr, .warfP)
  })

  test_that(".rxSens records the pruned names", {
    .s <- .rxLoadPrune(rxModelVars(rxode2(.warf)), FALSE, pkTime = TRUE)
    .rxJacobian(.s, .warfE)
    .r <- .rxSens(.s, .warfE, prune = TRUE)
    expect_setequal(attr(.r, "sensZero"), .sn("depot", c("eta.cl", "eta.v")))
    expect_setequal(.s$..sensZero, attr(.r, "sensZero"))
    expect_length(.r, 7L)
    ## zeros are bound, so later lines see them as 0
    expect_equal(paste(.s[[.sn("depot", "eta.cl")]]), "0")
  })

  test_that("a grid whose states all prune gives no lines", {
    .txt <- "
    ka <- exp(tka); cl <- exp(tcl); v <- exp(tv)
    d/dt(depot) <- -ka*depot
    d/dt(center) <- ka*depot - cl/v*center
    cp <- center/v*exp(eta.e)"
    .s <- .rxLoadPrune(rxModelVars(rxode2(.txt)), FALSE, pkTime = TRUE)
    .rxJacobian(.s, "eta.e")
    .r <- .rxSens(.s, "eta.e", prune = TRUE)
    expect_length(.r, 0L)
    expect_setequal(attr(.r, "sensZero"), .sn(c("depot", "center"), "eta.e"))
    .r2 <- .rxSens(.s, "eta.e", "eta.e", prune = TRUE)
    expect_length(.r2, 0L)
    .m <- .build(.txt, "eta.e", TRUE)
    expect_length(.sens(.m), 0L)
    .p <- c(tka = 0.4, tcl = -2, tv = 2, eta.e = 0.1)
    expect_equal(rxSolve(.m, .p, .ev)$cp, rxSolve(rxode2(.txt), .p, .ev)$cp)
  })

  test_that("mtime() disables pruning", {
    .txt <- "
    ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv); tsw <- exp(ttsw + eta.sw)
    mtime(tswt) <- tsw
    d/dt(depot) <- -ka*depot
    d/dt(center) <- ka*depot - cl/v*center*(1 + (t >= tswt))
    cp <- center/v"
    .m <- .build(.txt, c("eta.sw", "eta.cl"), TRUE)
    expect_length(.sens(.m), 4L)
  })

  test_that("modeled dose parameters disable pruning", {
    .m <- .build(paste0(.warf, "\n  f(depot) <- 1"), .warfE, TRUE)
    expect_length(.sens(.m), 9L)
  })
})
