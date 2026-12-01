rxTest({
  .warf <- "
  ka <- exp(tka + eta.ka); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v); q <- exp(tq); vp <- exp(tvp)
  d/dt(depot) <- -ka*depot
  d/dt(center) <- ka*depot - cl/v*center - q/v*center + q/vp*periph
  d/dt(periph) <- q/v*center - q/vp*periph
  cp <- center/v"
  .warfE <- c("eta.ka", "eta.cl", "eta.v")
  .warfP <- c(tka = 0.4, tcl = -2, tv = 2, tq = -1.5, tvp = 2.5, eta.ka = 0.05, eta.cl = 0.05, eta.v = 0.05)
  .tr <- "
  ktr <- 4/exp(tmtt + eta.mtt); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v); ke0 <- exp(tke0 + eta.ke0)
  d/dt(depot) <- -ktr*depot
  d/dt(t1) <- ktr*depot - ktr*t1
  d/dt(t2) <- ktr*t1 - ktr*t2
  d/dt(t3) <- ktr*t2 - ktr*t3
  d/dt(center) <- ktr*t3 - cl/v*center
  d/dt(ce) <- ke0*(center/v - ce)
  cp <- center/v"
  .trE <- c("eta.mtt", "eta.cl", "eta.v", "eta.ke0")
  .trP <- c(tmtt = 0.5, tcl = -2, tv = 2, tke0 = -1, eta.mtt = 0.05, eta.cl = 0.05, eta.v = 0.05, eta.ke0 = 0.05)
  .ev <- et(amt = 100, cmt = "depot", ii = 24, addl = 3) |> et(seq(0.25, 120, length.out = 40))
  .sn <- function(st, ...) paste0("rx__sens_", st, "_BY_", paste(..., sep = "_BY_"), "__")
  .sens <- function(m) grep("^rx__sens_", rxModelVars(m)$state, value = TRUE)

  .build <- function(txt, e, prune, e2 = NULL) {
    withr::with_options(list(rxode2.sensPrune = prune), {
      if (is.null(e2)) rxode2(txt, calcSens = e) else rxode2(txt, calcSens = e, calcSens2 = e2)
    })
  }
  .cmp <- function(full, pr, p) {
    .a <- rxSolve(full, p, .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    .b <- rxSolve(pr, p, .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    .s <- .sens(pr)
    expect_true(all(.s %in% names(.b)))
    for (.c in c("cp", .s)) {
      expect_equal(.b[[.c]], .a[[.c]], tolerance = 1e-8, info = .c)
    }
  }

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

  # replace / multiply / compartment-off events on a pruned layout
  .evJ <- function(st) {
    et(amt = 100, cmt = "depot", ii = 24, addl = 3) |>
      et(time = 6, amt = 2, evid = 5, cmt = "center") |>
      et(time = 30, amt = 0.5, evid = 6, cmt = "center") |>
      et(time = 33, amt = 0.25, evid = 6, cmt = st) |>
      et(time = 50, amt = 3, evid = 5, cmt = st) |>
      et(time = 49.5, cmt = "-depot") |>
      et(seq(0.25, 120, length.out = 60))
  }
  .cmpEv <- function(full, pr, p, ev) {
    .a <- rxSolve(full, p, ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    .b <- rxSolve(pr, p, ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    .s <- .sens(pr)
    for (.c in c("cp", .s)) {
      expect_equal(.b[[.c]], .a[[.c]], tolerance = 1e-12, info = .c)
    }
  }

  test_that("event jumps on a pruned layout: replace, multiply, compartment off", {
    for (.case in list(
      list(.tr, .trE, .trP, "t2", NULL),
      list(.warf, .warfE, .warfP, "periph", NULL),
      list(.warf, .warfE, .warfP, "depot", .warfE)
    )) {
      .full <- .build(.case[[1]], .case[[2]], FALSE, .case[[5]])
      .pr <- .build(.case[[1]], .case[[2]], TRUE, .case[[5]])
      expect_gt(length(.sens(.full)), length(.sens(.pr)))
      expect_null(.full$eventSensInfo$map$pruned)
      .info <- .pr$eventSensInfo
      expect_false(is.null(.info))
      .pm <- .info$map$pruned
      .mv <- rxModelVars(.pr)
      # every kept sensitivity compartment listed once, under its own state
      expect_setequal(.pm$cmt + 1L, unname(.mv$stateOrd[.sens(.pr)]))
      expect_length(.pm$off, length(.mv$normal.state) + 1L)
      for (.k in seq_along(.mv$normal.state)) {
        .c <- .pm$cmt[seq_len(.pm$off[.k + 1L] - .pm$off[.k]) + .pm$off[.k]] + 1L
        expect_true(all(startsWith(names(.mv$stateOrd)[.c], paste0("rx__sens_", .mv$normal.state[.k], "_BY_"))))
      }
      .cmpEv(.full, .pr, .case[[3]], .evJ(.case[[4]]))
    }
  })

  test_that("event jumps on a pruned layout with an implicit method (Jacobian model swap)", {
    .full <- .build(.warf, .warfE, FALSE, .warfE)
    .pr <- .build(.warf, .warfE, TRUE, .warfE)
    .a <- rxSolve(.full, .warfP, .evJ("depot"), method = "ros4", atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
    .b <- rxSolve(.pr, .warfP, .evJ("depot"), method = "ros4", atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
    for (.c in c("cp", .sens(.pr))) {
      expect_equal(.b[[.c]], .a[[.c]], tolerance = 1e-6, info = .c)
    }
  })

  test_that("pruned jump layout is registered and cleared with the shape", {
    .pr <- .build(.warf, .warfE, TRUE)
    .full <- .build(.warf, .warfE, FALSE)
    expect_true(rxEventSensLoadModel(.pr))
    .d <- utils::getFromNamespace(".rxGetEventSensDims", "rxode2")()
    expect_equal(.d[["nState"]], 3L)
    .buf <- utils::getFromNamespace(".rxEventSensShapeSave", "rxode2")()
    expect_true(rxEventSensLoadModel(.full))
    utils::getFromNamespace(".rxEventSensShapeRestore", "rxode2")(.buf)
    expect_equal(utils::getFromNamespace(".rxGetEventSensDims", "rxode2")()[["nState"]], 3L)
    rxEventSensDeactivate()
    expect_equal(utils::getFromNamespace(".rxGetEventSensDims", "rxode2")()[["active"]], 0L)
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

  test_that("pruned layouts are recognized", {
    expect_false(.rxSensLooksPruned(rxModelVars(.build(.warf, .warfE, FALSE))))
    expect_true(.rxSensLooksPruned(rxModelVars(.build(.warf, .warfE, TRUE))))
    ## depot keeps no sensitivity at all; center keeps all of them
    .txt <- "
    ka <- exp(tka + eta.ka); cl <- exp(tcl + eta.cl); v <- exp(tv)
    d/dt(depot) <- -ka*depot
    d/dt(center) <- ka*depot - cl/v*center
    cp <- center/v"
    .pr <- .build(.txt, "eta.cl", TRUE)
    expect_equal(.sens(.pr), .sn("center", "eta.cl"))
    expect_false(.rxSensLooksPruned(rxModelVars(.build(.txt, "eta.cl", FALSE))))
    ## without event-jump sensitivities, evid 5 is refused, also when the
    ## events are the second argument
    .fd <- withr::with_options(list(rxode2.eventSens = "fd"), .build(.txt, c("eta.cl", "eta.ka"), TRUE))
    .d <- data.frame(time = c(0, 2, 4), evid = c(1, 5, 0), cmt = c(1, 2, 2), amt = c(100, 1, 0))
    .p <- c(tka = 0.4, tcl = -2, tv = 2, eta.cl = 0, eta.ka = 0)
    expect_error(rxSolve(.fd, .d, params = .p), "pruned")
    expect_error(rxSolve(.fd, .p, .d), "pruned")
    expect_error(rxSolve(.fd, .d, .p), "pruned")
    .d$evid <- rxEvid(.d$evid)
    expect_error(rxSolve(.fd, .p, .d), "pruned")
    .e <- et(amt = 100, cmt = "depot") |>
      et(time = 2, amt = 1, evid = 5, cmt = "center") |>
      et(c(1, 4))
    expect_error(rxSolve(.fd, .e, .p), "pruned")
  })

  test_that("pruned detector: equal counts but different second-order pairs", {
    .mv <- list(
      state = c(
        "a",
        "b",
        .sn("a", c("e1", "e2")),
        .sn("b", c("e1", "e2")),
        .sn("a", c("e1", "e1", "e2"), c("e1", "e2", "e1")),
        .sn("b", c("e1", "e2", "e2"), c("e2", "e1", "e2"))
      )
    )
    .mv$sens <- grep("^rx__sens_", .mv$state, value = TRUE)
    local_mocked_bindings(.rxLinCmt = function(mv) character(0))
    expect_true(.rxSensLooksPruned(.mv))
    .mv$state <- c(.mv$state, "rx__carry_central__")
    expect_true(.rxSensLooksPruned(.mv))
    .full <- list(state = c("a", "b", "output", .sn(c("a", "b"), "e1"), "rx__carry_central__"))
    expect_false(.rxSensLooksPruned(.full))
  })

  test_that("mixed ODE + linCmt(): a fully pruned ODE state keeps the jump list", {
    .txt <- "
    ka <- exp(tka); cl <- exp(tcl); v <- exp(tv); k1 <- exp(tk1); ke <- exp(tke + eta.ke)
    cp <- linCmt()
    d/dt(a) <- -k1 * a
    d/dt(eff) <- k1 * a + cp - ke * eff"
    .pr <- .build(.txt, "eta.ke", TRUE)
    expect_false(.rxSensLooksPruned(rxModelVars(.build(.txt, "eta.ke", FALSE))))
    expect_false(is.null(.pr$eventSensInfo$map$pruned))
  })

  test_that("a modeled linCmt() dose property disables pruning", {
    .txt <- "
    ka <- exp(tka); cl <- exp(tcl); v <- exp(tv); kout <- exp(tkout + eta.k); kaux <- exp(tkaux)
    f(depot) <- 1
    cp <- linCmt()
    d/dt(eff) <- cp - kout * eff
    d/dt(aux) <- -kaux * aux"
    .m <- .build(.txt, "eta.k", TRUE)
    expect_true(.sn("aux", "eta.k") %in% .sens(.m))
  })

  test_that("the per-state jump list uses compartment numbers", {
    .m <- rxode2("
    d/dt(depot)  <- -ka * depot
    d/dt(center) <-  ka * depot - ke * center
    rx__sens_center_BY_ka__(0) <- 0
    d/dt(rx__sens_depot_BY_ka__)  <- -depot - ka * rx__sens_depot_BY_ka__
    d/dt(rx__sens_center_BY_ka__) <-  depot + ka * rx__sens_depot_BY_ka__ - ke * rx__sens_center_BY_ka__
    ")
    .pm <- .m$eventSensInfo$map$pruned
    expect_false(is.null(.pm))
    .st <- rxModelVars(.m)$state
    expect_equal(.st[.pm$cmt + 1L], c("rx__sens_depot_BY_ka__", "rx__sens_center_BY_ka__"))
  })

  test_that("indLin second order keeps its jump map", {
    .txt <- "ka <- exp(tka + e1); cl <- exp(tcl + e2); v <- exp(tv)
    d/dt(depot) <- -ka * depot
    d/dt(center) <- ka * depot - cl / v * center"
    .m <- rxode2(.txt, calcSens = c("e1", "e2"), calcSens2 = c("e1", "e2"), indLin = TRUE)
    expect_false(is.null(.m$eventSensInfo))
    expect_null(.m$eventSensInfo$map$pruned)
    ## not taken for a pruned model by the rxSolve() guard
    .d <- data.frame(time = c(0, 2, 4), evid = c(1, 5, 0), cmt = c(1, 2, 2), amt = c(100, 10, 0))
    expect_error(rxSolve(.m, c(tka = 0.4, tcl = -2, tv = 2, e1 = 0, e2 = 0), .d), NA)
  })

  test_that("modeled dose parameters disable pruning", {
    .m <- .build(paste0(.warf, "\n  f(depot) <- 1"), .warfE, TRUE)
    expect_length(.sens(.m), 9L)
  })
})
