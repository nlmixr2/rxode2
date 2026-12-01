rxTest({
  test_that("a pruned branch not taken does not carry its NA into the result (#2002)", {
    .m <- rxode2({
      td <- tad()
      if (dosed == 0) td <- 0
      if (dosed == 0) {
        a <- 0
      } else {
        a <- log(-1)
      }
      b <- ifelse(dosed == 0, 1, Inf * 0)
      if (dosed == 0) {
        cc <- 0
      } else {
        cc <- Inf
      }
      d/dt(depot) <- -depot
    })
    .p <- rxPrune(.m)
    expect_true(grepl("ifelse(", .p, fixed = TRUE))
    expect_false(grepl("+(1-(", .p, fixed = TRUE))
    .pm <- rxode2(.p)
    .ev <- data.frame(
      id = 1,
      time = c(0, 1, 2, 3),
      amt = c(0, 0, 100, 0),
      evid = c(0, 0, 1, 0),
      cmt = 1,
      dosed = c(0, 0, 1, 1)
    )
    .s1 <- suppressWarnings(rxSolve(.m, .ev, returnType = "data.frame"))
    .s2 <- suppressWarnings(rxSolve(.pm, .ev, returnType = "data.frame"))
    expect_equal(.s1$td[.s1$time < 2], c(0, 0))
    expect_equal(.s2$td, .s1$td)
    expect_equal(.s2$a, .s1$a)
    expect_equal(.s2$b, .s1$b)
    expect_equal(.s2$cc, .s1$cc)
    expect_equal(.s2$cc[.s2$time < 2], c(0, 0))
    # the indicator form is still available, and still gives NA
    .pa <- rxPrune(.m, naSafe = FALSE)
    expect_true(grepl("+(1-(", .pa, fixed = TRUE))
    .s3 <- suppressWarnings(rxSolve(rxode2(.pa), .ev, returnType = "data.frame"))
    expect_true(all(is.na(.s3$td[.s3$time < 2])))
  })

  test_that(".rxPrune() keeps the indicator arithmetic unless asked (#2002)", {
    .e <- quote({
      td <- tad()
      if (dosed == 0) td <- 0
    })
    expect_identical(
      .rxPrune(.e, envir = new.env()),
      "td<-tad()\ntd<-(dosed==0)*(0)+(1-((dosed==0)))*(td)"
    )
    expect_identical(
      .rxPrune(.e, envir = new.env(), naSafe = TRUE),
      "td<-tad()\ntd<-ifelse((dosed==0),0,td)"
    )
    # the choice is per call, never left behind in a reused environment
    .env <- new.env()
    expect_identical(
      .rxPrune(.e, envir = .env, naSafe = TRUE),
      "td<-tad()\ntd<-ifelse((dosed==0),0,td)"
    )
    expect_identical(
      .rxPrune(.e, envir = .env),
      "td<-tad()\ntd<-(dosed==0)*(0)+(1-((dosed==0)))*(td)"
    )
    # a non-logical naSafe means FALSE in both walkers
    expect_identical(rxPrune("if (a == 1) x <- 2", naSafe = 1), "x=(a==1)*(2)")
    expect_identical(.rxPruneR("if (a == 1) x <- 2", naSafe = 1), "x=(a==1)*(2)")
    .e1 <- quote({
      if (a == 1) x <- 2
    })
    expect_identical(
      .Call(`_rxode2_rxPruneC`, .e1, list(), FALSE, 1),
      .rxPrune(.e1, envir = new.env(), naSafe = 1)
    )
  })

  test_that("the ifelse() pruned model has the indicator model's derivatives (#2002)", {
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      if (WT > 70) {
        cl <- exp(tcl + eta.cl) * WT / 70
      } else if (SEX == 1) {
        cl <- exp(tcl + eta.cl) * 1.2
      } else {
        cl <- exp(tcl + eta.cl)
      }
      v <- ifelse(SEX == 1, exp(tv + eta.cl), exp(tv))
      f <- cl * ka / v
    })
    .d <- function(naSafe, wrt) {
      .s <- rxS(rxPrune(.m, naSafe = naSafe))
      .b <- eval(parse(text = paste0('assign("rxTmpD", with(.s, D(f, ', wrt, ')), envir=.s)')))
      .t <- rxFromSE(.b)
      # exact, not a finite difference
      expect_false(grepl("e-06", .t, fixed = TRUE))
      .f <- function(WT, SEX, tka, eta.ka, tcl, eta.cl, tv) {
        Rx_pow_di <- function(a, b) a^b
        eval(parse(text = .t))
      }
      c(
        .f(80, 0, 0.1, 0.2, 0.3, 0.4, 1),
        .f(60, 1, 0.1, 0.2, 0.3, 0.4, 1),
        .f(60, 0, 0.1, 0.2, 0.3, 0.4, 1),
        .f(70.05, 1, 0.1, 0.2, 0.3, 0.4, 1)
      )
    }
    expect_equal(.d(TRUE, "eta.cl"), .d(FALSE, "eta.cl"))
    # WT is in a condition, so this also checks the condition's derivative
    .wt <- .d(TRUE, "WT")
    expect_equal(.wt, .d(FALSE, "WT"))
    expect_true(abs(.wt[4]) > 1)
  })
})
