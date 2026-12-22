rxTest({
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
      # (two layouts, two orders of the Newton solve's arithmetic: equal to the solver's tolerance, not to the bit)
      expect_equal(.b[[.c]], .a[[.c]], tolerance = 1e-10, info = .c)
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
    ## classic (translated) codes and event matrices
    .d$evid <- c(1, 5, 0)
    .tr <- etTrans(.d, .fd)
    expect_error(rxSolve(.fd, .p, .tr), "pruned")
    expect_error(rxSolve(.fd, .p, data.frame(id = 1, time = .tr$TIME, evid = .tr$EVID, amt = .tr$AMT)), "pruned")
    expect_error(rxSolve(.fd, .p, as.matrix(.d)), "pruned")
    expect_equal(.rxSensGuardEvid(c(0, 1, 101, 40201, 50201, 130, 10101, 5)), c(0L, 1L, 1L, 5L, 6L, -2L, 1L, 5L))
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

  test_that("pruned detector: contracted rx_sg_/rx_as_ copies are not compared, a real pruned state still is", {
    local_mocked_bindings(.rxLinCmt = function(mv) character(0))
    ## a Hessian sweep layout: the model states have the full second-order grid, the contracted copy
    ## only the first order
    .first <- c("a", "b", "rx_sg_a", "rx_as_b_e1")
    .sweep <- list(
      state = c(
        "a",
        "b",
        "rx_sg_a",
        "rx_as_b_e1",
        .sn(.first, "t1"),
        .sn(.first, "e1"),
        .sn(c("a", "b"), "t1", "e1"),
        .sn(c("a", "b"), "e1", "e1")
      )
    )
    expect_false(.rxSensLooksPruned(.sweep))
    ## the same layout with one real state missing a row is still a pruned layout
    .bad <- .sweep
    .bad$state <- setdiff(.bad$state, .sn("b", "t1", "e1"))
    expect_true(.rxSensLooksPruned(.bad))
    ## so is one where a copy lacks a first-order row, or only the copies keep a parameter's row
    .bad$state <- setdiff(.sweep$state, .sn("rx_sg_a", "t1"))
    expect_true(.rxSensLooksPruned(.bad))
    .bad$state <- setdiff(
      .sweep$state,
      c(.sn(c("a", "b"), "e1"), .sn(c("a", "b"), "t1", "e1"), .sn(c("a", "b"), "e1", "e1"))
    )
    expect_true(.rxSensLooksPruned(.bad))
    ## or where a copy keeps only part of a second order
    .bad$state <- c(.sweep$state, .sn("rx_sg_a", "t1", "e1"))
    expect_true(.rxSensLooksPruned(.bad))
  })

  test_that("pruned detector: the rx_sg_/rx_as_ prefix alone does not make a state a copy", {
    local_mocked_bindings(.rxLinCmt = function(mv) character(0))
    ## no state "own" here, so these are states of the model and their missing second order counts
    for (.nm in c("rx_sg_own", "rx_as_own_1")) {
      .mv <- list(state = c("a", .nm, .sn(c("a", .nm), "t1"), .sn(c("a", .nm), "e1"), .sn("a", "t1", "e1")))
      expect_true(.rxSensLooksPruned(.mv))
    }
  })

  test_that("a pruned layout without its fingerprint is refused once the model has a modeled f()", {
    .txt <- "
    ka <- exp(tka + eta.ka); cl <- exp(tcl + eta.cl); v <- exp(tv)
    d/dt(depot) <- -ka*depot
    d/dt(center) <- ka*depot - cl/v*center
    f(depot) <- 1/(1 + exp(-tf))
    cp <- center/v"
    .fpCheck <- utils::getFromNamespace(".rxSensEventFpCheck", "rxode2")
    .mv <- rxModelVars(.build(.txt, c("eta.cl", "eta.ka", "tf"), TRUE, c("eta.cl", "eta.ka")))
    expect_true(.rxSensLooksPruned(.mv))
    expect_error(.fpCheck(.mv), NA)
    .l <- strsplit(.mv$model["normModel"], "\n")[[1]]
    expect_true(any(grepl("^rx__sensEvFp__", .l)))
    .mv$model["normModel"] <- paste(grep("^rx__sensEvFp__", .l, value = TRUE, invert = TRUE), collapse = "\n")
    expect_error(.fpCheck(.mv), "built without the modeled")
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
})
