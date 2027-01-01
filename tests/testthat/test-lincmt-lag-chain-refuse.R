# The linCmt() lag derivatives (rxS(linCmtLag = TRUE), test-lincmt-lag-chain.R)
# hold for one lag per subject and up to second order: everything else is an
# error, never a silent 0.
rxTest({
  skip_on_cran()
  skip_if_not_installed("symengine")
  skip_if_not_installed("rxode2lincmt")

  test_that("differently lagged depot and central refuse the lag derivative", {
    cpSE <- .lagCp(c(.lagPk, "alag(central) <- exp(tlag2)", "cp <- linCmt(cl, v, ka)"))
    for (v in c("tlag", "tlag2")) {
      d1 <- .lagD(cpSE, v)
      for (d in list(d1, .lagD(d1, "eta.cl"), .lagD(d1, v))) {
        expect_error(
          rxode2(paste(c(.lagPk, "alag(central) <- exp(tlag2)", paste0("gl <- ", .lagTxt(d))), collapse = "\n")),
          "alag"
        )
      }
    }
  })

  test_that("a third order delay derivative is an error, not a zero difference", {
    cpSE <- .lagCp(c(.lagPk, "cp <- linCmt(cl, v, ka)"))
    for (v in list(
      c("tlag", "tlag", "tlag"),
      c("tlag", "tlag", "eta.cl"),
      c("eta.cl", "eta.v", "tlag")
    )) {
      d <- Reduce(.lagD, v, cpSE)
      expect_error(.lagTxt(d), "third order|Derivative")
    }
  })

  test_that("a delay that changes within a subject refuses the lag derivatives", {
    m <- rxode2(.lagModel(c(.lagPk[-4], "alag(depot) <- exp(tlag)*WT/70"), "cp <- linCmt(cl, v, ka)", .lagEtas))
    ev <- as.data.frame(et(et(amt = 100, cmt = "depot", ii = 12, addl = 1), .lagObs))
    ev$id <- 1
    p <- c(.lagTheta, eta.cl = 0.1, eta.v = -0.15)
    ev$WT <- 60
    expect_false(anyNA(rxSolve(m, p, ev, returnType = "data.frame")$cp))
    ev$WT <- ifelse(ev$time > 10, 110, 60)
    expect_error(rxSolve(m, p, ev), "WT.*changes within a subject")
    # the same covariate elsewhere in the model is fine
    ok <- rxode2(.lagModel(c("cl <- exp(tcl + eta.cl)*WT/70", .lagPk[-1]), "cp <- linCmt(cl, v, ka)", .lagEtas))
    r <- rxSolve(ok, p, ev, returnType = "data.frame")
    expect_equal(r$gl, .lagFd(ok, p, ev, "cp"), tolerance = 1e-6)
    # the second-order reads do not follow a parameter that changes between
    # records: NA there, not a wrong value
    d <- r$hll - .lagFd(ok, p, ev, "gl")
    expect_true(anyNA(r$hll))
    expect_lt(max(abs(d), na.rm = TRUE), 1e-6)
    # time, also through another variable
    expect_error(
      rxode2(.lagModel(c(.lagPk[-4], "alag(depot) <- exp(tlag)*(1 + (t > 10))"), "cp <- linCmt(cl, v, ka)", .lagEtas)),
      "changes within a subject"
    )
  })

  test_that("a delay that reads the record or the dose history is refused", {
    for (.v in c("newind", "NEWIND", "podo0()", "dose0()", "dosenum()", "cmt")) {
      expect_error(
        rxode2(.lagModel(
          c(.lagPk[-4], sprintf("alag(depot) <- exp(tlag)*(1+%s/1000)", .v)),
          "cp <- linCmt(cl, v, ka)",
          .lagEtas
        )),
        "changes within a subject",
        info = .v
      )
    }
  })

  test_that("a lag read behind a comparison, in a suppressed line, is found", {
    read <- "(OCC==1)*linCmtB(rx__PTR__,t,2,1,1,-3,-3,1,cl,v,0,0,0,0,ka,exp(tlag)*WT);"
    for (lhs in c("rx_e=", "rx_e~")) {
      expect_length(.rxLinCmtDoseTimeReads(paste0(lhs, read)), 1L)
    }
  })
})
