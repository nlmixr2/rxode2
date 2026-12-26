rxTest({
  test_that(".rxSensTangent: states of z + tangent blocks within the paper counts", {
    skip_if_not_installed("symengine")
    .m <- list(
      theo = list(
        eta = c("eta.cl", "eta.v"),
        theta = c("tka", "wtcl"),
        max = 18L,
        txt = "ka <- exp(tka); cl <- exp(tcl + eta.cl) * (WT/70)^wtcl; v <- exp(tv + eta.v)
        d/dt(depot) = -ka*depot; d/dt(center) = ka*depot - cl/v*center; cp = center/v"
      ),
      warf3 = list(
        eta = c("eta.ka", "eta.cl", "eta.v"),
        theta = c("tq", "tvp", "wtq", "wtvp", "wtcl", "wtv"),
        max = 75L,
        txt = "ka <- exp(tka+eta.ka); cl <- exp(tcl+eta.cl)*(WT/70)^wtcl; v <- exp(tv+eta.v)*(WT/70)^wtv
        q <- exp(tq)*(WT/70)^wtq; vp <- exp(tvp)*(WT/70)^wtvp
        d/dt(depot) = -ka*depot
        d/dt(center) = ka*depot - cl/v*center - q/v*center + q/vp*periph
        d/dt(periph) = q/v*center - q/vp*periph; cp = center/v"
      ),
      qs4 = list(
        eta = c("eta.cl", "eta.v", "eta.ka", "eta.q1"),
        theta = c("tktr", "tvp1", "tq2", "tvp2"),
        max = 129L,
        txt = "ka <- exp(tka+eta.ka); ktr <- exp(tktr); cl <- exp(tcl+eta.cl); v <- exp(tv+eta.v)
        q1 <- exp(tq1+eta.q1); vp1 <- exp(tvp1); q2 <- exp(tq2); vp2 <- exp(tvp2)
        d/dt(depot) = -ktr*depot; d/dt(tr) = ktr*depot - ka*tr
        d/dt(center) = ka*tr - cl/v*center - q1/v*center + q1/vp1*p1 - q2/v*center + q2/vp2*p2
        d/dt(p1) = q1/v*center - q1/vp1*p1; d/dt(p2) = q2/v*center - q2/vp2*p2; cp = center/v"
      )
    )
    for (.n in names(.m)) {
      .x <- .m[[.n]]
      .g <- .rxSensTangent(.x$txt, .x$eta, .x$theta)
      .nx <- length(rxStateOde(.x$txt))
      .q <- length(.x$eta)
      .p <- length(.x$theta)
      ## n[C(q+2,2) + P(q+1)]: the dense symmetric count the paper gives
      expect_lte(length(.g$z) + length(.g$tangent), .x$max, label = .n)
      expect_lte(length(.g$z) + length(.g$tangent), .nx * (choose(.q + 2L, 2L) + .p * (.q + 1L)), label = .n)
      expect_lte(length(.g$z), .nx * (.q + 1L))
      ## the z rows are x and S_eta
      .c <- "center"
      expect_true(all(c(.c, paste0("rx__sens_", .c, "_BY_", .x$eta, "__")) %in% .g$z))
    }
  })

  test_that(".rxSensTangent: a mirror rewrite matches whole state names only", {
    skip_on_cran()
    skip_if_not_installed("symengine")
    .txt <- "ka <- exp(tka); cl <- exp(tcl + a); v <- exp(tv + a_)
    f(depot) <- 1/(1 + center/100)
    d/dt(depot) = -ka*depot; d/dt(center) = ka*depot - cl/v*center"
    .g <- .rxSensTangent(.txt, c("a", "a_"), "tka")
    expect_identical(rxode2(.g$model)$eventSens, "jump")
  })

  test_that(".rxSensTangent takes a model function and refuses linCmt()/matExp() models", {
    skip_if_not_installed("symengine")
    .f <- function() {
      ini({
        tka <- 0.45
        tcl <- 1
        tv <- 3.45
        eta.cl ~ 0.1
        eta.v ~ 0.1
      })
      model({
        ka <- exp(tka)
        cl <- exp(tcl + eta.cl)
        v <- exp(tv + eta.v)
        d/dt(depot) <- -ka * depot
        d/dt(center) <- ka * depot - cl / v * center
      })
    }
    expect_true("rx__sens_center_BY_eta.cl_BY_eta.v__" %in% .rxSensTangent(.f, c("eta.cl", "eta.v"), "tka")$tangent)
    ## a direction named twice is built once
    expect_identical(
      .rxSensTangent(.f, c("eta.cl", "eta.v", "eta.cl"), c("eta.v", "tka")),
      .rxSensTangent(.f, c("eta.cl", "eta.v"), "tka")
    )
    .m <- rxode2("cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v)
    cp <- linCmt()
    d/dt(eff) = kin - kout * eff")
    expect_error(.rxSensTangent(.m, c("eta.cl", "eta.v"), "tcl"), "linCmt")
    .m <- rxode2("matExp()
    cmt(depot); cmt(center)
    k_depot_center = exp(tka)
    k_center_output = exp(tcl + eta.cl) / exp(tv + eta.v)")
    expect_error(.rxSensTangent(.m, c("eta.cl", "eta.v"), "tka"), "matExp")
  })

  test_that("options(rxode2.sensSymmetric) stores a third-order build once only over the calcSens2 parameters", {
    skip_if_not_installed("symengine")
    .txt <- "ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v)
    d/dt(depot) = -ka*depot; d/dt(center) = ka*depot - cl/v*center"
    .st <- function(s3) {
      rxGetModel(
        .txt,
        calcSens = c("eta.cl", "eta.v", "tka"),
        calcSens2 = c("eta.cl", "eta.v"),
        calcSens3 = s3,
        collapseModel = FALSE
      )$state
    }
    ## calcSens3 differs from calcSens2: the third order reads the mirrored pairs
    .dense <- .st("eta.cl")
    withr::with_options(list(rxode2.sensSymmetric = TRUE), expect_identical(.st("eta.cl"), .dense))
    ## the same parameters: 2 states x (1 + 3 + 5 pairs + 7 triples)
    withr::with_options(list(rxode2.sensSymmetric = TRUE), expect_length(.st(c("eta.cl", "eta.v")), 32L))
  })

  test_that(".rxSens symmetric over a vars2 subset also drops mirrors with modeled dose parameters", {
    skip_if_not_installed("symengine")
    .n2 <- function(dose, ...) {
      .m <- paste0(
        "ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v)
      d/dt(depot) = -ka*depot; d/dt(center) = ka*depot - cl/v*center; cp = center/v\n",
        dose
      )
      .v <- c("eta.cl", "eta.v", "tka")
      .s <- .rxLoadPrune(rxModelVars(rxode2(.m)), FALSE, pkTime = TRUE)
      .rxJacobian(.s, .v)
      .rxSens(.s, .v)
      length(.rxSens(.s, .v, .v[1:2], ...))
    }
    ## the subset drops the mirrored eta pair, with or without a modeled F
    expect_lt(.n2("", symmetric = TRUE), .n2(""))
    expect_lt(.n2("f(depot) <- 1/(1+exp(-tf))", symmetric = TRUE), .n2("f(depot) <- 1/(1+exp(-tf))"))
    ## the default is unchanged: no option, no symmetric grid
    expect_null(getOption("rxode2.sensSymmetric"))
    expect_equal(.n2(""), .n2("", symmetric = FALSE))
  })
})
