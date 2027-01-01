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

  test_that("two delays written with the same text are refused", {
    pk <- c(.lagPk[-4], "ld <- exp(tlag)", "alag(depot) <- ld", "ld <- ld*2", "alag(central) <- ld")
    expect_error(rxode2(.lagModel(pk, "cp <- linCmt(cl, v, ka)", .lagEtas)), "differently")
  })

  test_that("a third order derivative of a translated lag read is an error", {
    for (w1 in c("-12", "-13", "-14")) {
      .e <- symengine::S(sprintf("linCmtB(rx__PTR__,t,2,1,1,%s,0,1,tcl,tv,0,0,0,0,tka,tlag)", w1))
      expect_error(.lagTxt(.lagD(.e, "tcl")), "third order", info = w1)
    }
  })

  # a model with the lag read written out, as a caller assembles it
  .readModel <- function(pk, lag) {
    .b <- "linCmtB(rx__PTR__,t,2,1,1,%s,1,cl,v,0,0,0,0,ka%s)"
    paste(
      c(
        "cl <- exp(tcl)",
        "v <- exp(tv)",
        "ka <- exp(tka)",
        pk,
        paste0("cp <- ", sprintf(.b, "-1,-1", "")),
        paste0("gl <- ", sprintf(.b, "-3,-3", paste0(",", lag)), "*", lag)
      ),
      collapse = "\n"
    )
  }

  test_that("one delay of depot and central is not refused for other assignments", {
    .same <- c("alag(depot) <- ld", "alag(central) <- ld")
    ode <- c("ld <- exp(tlag)", .same, "lm <- exp(tlm)", "alag(eff) <- lm", "d/dt(eff) <- -0.1*eff")
    expect_s3_class(rxode2(.readModel(ode, "exp(tlag)")), "rxode2")
    branch <- c("if (FED == 1) {", "ld <- exp(tlag)*2", .same, "} else {", "ld <- exp(tlag)", .same, "}")
    expect_s3_class(rxode2(.readModel(branch, "exp(tlag)*(1 + (FED == 1))")), "rxode2")
  })

  test_that("a delay that changes through a condition is refused", {
    .pk <- function(cond) c(sprintf("if (%s) { fl <- 2 } else { fl <- 1 }", cond), "alag(depot) <- exp(tlag)*fl")
    expect_error(rxode2(.readModel(.pk("t > 10"), "exp(tlag)*fl")), "changes within a subject")
    m <- rxode2(.readModel(.pk("OCC == 2"), "exp(tlag)*fl"))
    ev <- as.data.frame(et(et(amt = 100, cmt = "depot", ii = 12, addl = 1), .lagObs))
    ev$OCC <- 1
    expect_false(anyNA(rxSolve(m, .lagTheta, ev, returnType = "data.frame")$gl))
    ev$OCC <- ifelse(ev$time > 10, 2, 1)
    expect_error(rxSolve(m, .lagTheta, ev), "OCC.*changes within a subject")
  })

  test_that("a sigma variable in the delay is refused", {
    m <- rxode2(.readModel("alag(depot) <- exp(tlag + eps.lag)", "exp(tlag + eps.lag)"))
    ev <- et(et(amt = 100, cmt = "depot"), .lagObs)
    expect_error(rxSolve(m, .lagTheta, ev, sigma = lotri::lotri(eps.lag ~ 0.1)), "eps.lag.*changes within a subject")
  })

  test_that("a lag read behind a comparison, in a suppressed line, is found", {
    read <- "(OCC==1)*linCmtB(rx__PTR__,t,2,1,1,-3,-3,1,cl,v,0,0,0,0,ka,exp(tlag)*WT);"
    for (lhs in c("rx_e=", "rx_e~")) {
      expect_length(.rxLinCmtDoseTimeReads(paste0(lhs, read)), 1L)
    }
  })
})
