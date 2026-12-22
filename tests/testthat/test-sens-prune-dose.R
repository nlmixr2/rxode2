rxTest({
  ## Pruned symmetric second order for models with a modeled alag/F/rate/dur or
  ## mtime() (#2164): the first order stays dense, the second order drops the
  ## structurally zero rows and keeps every row an event moves.
  .base <- "
  ka <- exp(tka + etaKa); cl <- exp(tcl + etaCl); v <- exp(tv + etaV)
  d/dt(depot) <- -ka*depot
  d/dt(center) <- ka*depot - cl/v*center
  cp <- center/v\n"
  .pp <- c(
    tka = 0.4,
    tcl = -2,
    tv = 2,
    tf = 0.3,
    talag = -1,
    tdr = 0.2,
    trt = 3,
    ttsw = log(4),
    etaKa = 0.05,
    etaCl = 0.05,
    etaV = -0.05,
    etaF = 0.05,
    etaAl = 0.05,
    etaD = 0.05,
    etaR = 0.05,
    etaSw = 0.05
  )
  .obs <- seq(0.7, 30, length.out = 14)
  .dose <- function(rate = 0, ss = FALSE) {
    if (rate == 0) {
      et(amt = 100, cmt = "depot", ii = if (ss) 12 else 0, ss = as.integer(ss))
    } else {
      et(amt = 100, cmt = "depot", rate = rate, ii = if (ss) 12 else 0, ss = as.integer(ss))
    }
  }
  .solve <- function(m, ev) {
    rxSolve(m, .pp, ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
  }
  .s2 <- function(x) grep("^rx__sens_.*_BY_.*_BY_.*__$", x, value = TRUE)
  .s1 <- function(x) setdiff(grep("^rx__sens_.*_BY_.*__$", x, value = TRUE), .s2(x))
  ## the pruned tangent model against the dense second-order grid; every
  ## second-order state pruning dropped (and the symmetric grid did not) is
  ## identically zero in the dense solve
  .expectPruned <- function(m, eta, theta, ev, tol = 1e-8) {
    .g <- .rxSensTangent(m, eta, theta)
    .pr <- rxode2(.g$model)
    .sym <- rxode2(.rxSensTangent(m, eta, theta, prune = FALSE, symmetric = TRUE)$model)
    .full <- withr::with_options(
      list(rxode2.sensPrune = FALSE, rxode2.sensSymmetric = FALSE),
      rxode2(m, calcSens = c(eta, theta), calcSens2 = eta)
    )
    .stP <- rxModelVars(.pr)$state
    .stS <- rxModelVars(.sym)$state
    expect_lt(length(.s2(.stP)), length(.s2(.stS)))
    ## the first order stays dense
    expect_identical(sort(.s1(.stP)), sort(.s1(.stS)))
    .a <- .solve(.full, ev)
    .b <- .solve(.pr, ev)
    for (.n in intersect(names(.b), c(.s1(names(.a)), .s2(names(.a))))) {
      expect_equal(.b[[.n]], .a[[.n]], tolerance = tol, info = .n)
    }
    for (.n in setdiff(.s2(.stS), .stP)) {
      expect_identical(max(abs(.a[[.n]])), 0, info = .n)
    }
    invisible(.pr)
  }
  .eta <- c("etaKa", "etaCl", "etaV")
  .cases <- list(
    list("f(depot) <- 1/(1+exp(-(tf+etaF)))", "etaF", 0),
    list("f(depot) <- 1/(1+exp(-(tf+etaF)))", "etaF", 30),
    list("alag(depot) <- exp(talag+etaAl)", "etaAl", 0),
    list("alag(depot) <- exp(talag+etaAl)", "etaAl", 30),
    list("dur(depot) <- exp(tdr+etaD)", "etaD", -2),
    list("rate(depot) <- exp(trt+etaR)", "etaR", -1)
  )

  test_that("pruned second order with modeled alag/F/rate/dur equals the dense grid", {
    skip_if_not_installed("symengine")
    for (.c in .cases) {
      .m <- paste0(.base, .c[[1]], "\n")
      .pr <- .expectPruned(.m, c(.eta, .c[[2]]), "tv", .dose(.c[[3]]) |> et(.obs))
      ## the jumps address the pruned block through its own map
      .i <- .pr$eventSensInfo
      expect_true(is.list(.rxEventSensSymLayout(.i$map, .i$map$states, .i$map$sensParams)), info = .c[[1]])
      ## S^cl_depot is zero, so is S^{cl,dose eta}_depot; S^{ka,dose eta}_depot is not
      .st <- rxModelVars(.pr)$state
      expect_false(paste0("rx__sens_depot_BY_etaCl_BY_", .c[[2]], "__") %in% .st, info = .c[[1]])
      expect_true(paste0("rx__sens_depot_BY_etaKa_BY_", .c[[2]], "__") %in% .st, info = .c[[1]])
    }
  })

  test_that("a pruned first order with modeled alag/F/rate/dur or mtime() keeps the rows a jump seeds", {
    skip_if_not_installed("symengine")
    .build <- function(m, sens, prune) {
      withr::with_options(list(rxode2.sensPrune = prune), rxode2(m, calcSens = sens))
    }
    .mt <- sub(
      "d/dt(depot) <- -ka*depot",
      "mtime(tsw) <- exp(ttsw + etaSw)\n  d/dt(depot) <- -ka*depot*(1 + (t >= tsw))",
      .base,
      fixed = TRUE
    )
    .all <- c(
      lapply(.cases, function(.c) list(paste0(.base, .c[[1]], "\n"), .c[[2]], .dose(.c[[3]]))),
      list(list(.mt, "etaSw", .dose()))
    )
    for (.c in .all) {
      .sens <- c(.eta, .c[[2]])
      .ev <- .c[[3]] |> et(.obs)
      .a <- .solve(.build(.c[[1]], .sens, FALSE), .ev)
      .b <- .solve(.build(.c[[1]], .sens, TRUE), .ev)
      ## the dose parameter's own sensitivity: seeded by the jump, then decays
      .n <- paste0("rx__sens_center_BY_", .c[[2]], "__")
      expect_gt(max(abs(.a[[.n]])), 0, label = .n)
      for (.n in .s1(names(.a))) {
        expect_equal(.b[[.n]], .a[[.n]], tolerance = 1e-8, info = paste(.c[[1]], .n))
      }
    }
  })

  test_that("pruned second order with mtime() equals the dense grid", {
    skip_if_not_installed("symengine")
    .m <- sub(
      "d/dt(depot) <- -ka*depot",
      "mtime(tsw) <- exp(ttsw + etaSw)\n  d/dt(depot) <- -ka*depot*(1 + (t >= tsw))",
      .base,
      fixed = TRUE
    )
    .expectPruned(.m, c(.eta, "etaSw"), "tv", .dose() |> et(.obs))
  })

  test_that("pruned second order with modeled dose parameters: steady state, reset, replace, multiply", {
    skip_if_not_installed("symengine")
    for (.c in .cases[c(2, 4, 5, 6)]) {
      .m <- paste0(.base, .c[[1]], "\n")
      .expectPruned(.m, c(.eta, .c[[2]]), "tv", .dose(.c[[3]], ss = TRUE) |> et(.obs), tol = 1e-6)
    }
    .m <- paste0(.base, .cases[[1]][[1]], "\n")
    .ev <- .dose() |>
      et(amt = 30, cmt = "center", time = 5, evid = 5) |>
      et(amt = 0.5, cmt = "center", time = 9, evid = 6) |>
      et(time = 15, evid = 3) |>
      et(amt = 100, cmt = "depot", time = 15) |>
      et(.obs)
    .expectPruned(.m, c(.eta, "etaF"), "tv", .ev)
    .m <- paste0(.base, .cases[[3]][[1]], "\n")
    .expectPruned(.m, c(.eta, "etaAl"), "tv", .ev)
  })

  test_that("pruned second order with modeled dose parameters: compartment off", {
    skip_if_not_installed("symengine")
    .m <- paste0(.base, .cases[[1]][[1]], "\n")
    .ev <- .dose() |>
      et(cmt = "-depot", time = 3, evid = 2) |>
      et(amt = 100, cmt = "depot", time = 6) |>
      et(.obs)
    .expectPruned(.m, c(.eta, "etaF"), "tv", .ev)
  })

  test_that("a dose parameter no swept parameter moves still keeps the jumps", {
    skip_if_not_installed("symengine")
    .m <- paste0(.base, "f(depot) <- 1/(1+exp(-tf))\n")
    .ev <- .dose() |>
      et(amt = 30, cmt = "center", time = 5, evid = 5) |>
      et(amt = 0.5, cmt = "center", time = 9, evid = 6) |>
      et(.obs)
    .expectPruned(.m, .eta, "tv", .ev)
  })

  test_that("a dose parameter that is a theta only (no eta) keeps its first-order sensitivities", {
    skip_if_not_installed("symengine")
    ## tf, talag, tdr and trt reach the states only through the dose jump: the
    ## right-hand side's structural pattern must not drop their rows (a
    ## regression of #2466: the gradient lost the theta of a modeled dose)
    .th <- list(
      list("f(depot) <- 1/(1+exp(-tf))", "tf", 0),
      list("alag(depot) <- exp(talag)", "talag", 0),
      list("dur(depot) <- exp(tdr)", "tdr", -2),
      list("rate(depot) <- exp(trt)", "trt", -1)
    )
    for (.c in .th) {
      .m <- paste0(.base, .c[[1]], "\n")
      .pr <- .expectPruned(.m, .eta, c("tv", .c[[2]]), .dose(.c[[3]]) |> et(.obs))
      expect_true(paste0("rx__sens_depot_BY_", .c[[2]], "__") %in% rxModelVars(.pr)$state, info = .c[[1]])
    }
  })

  test_that(".rxSensTangent(prune = TRUE) keeps the theta-only f() and alag() rows of the dosed state", {
    skip_if_not_installed("symengine")
    ## tf / talag move depot through the dose jump only: the row must be a tangent state that decays with depot
    for (.c in list(list("f(depot) <- 1/(1+exp(-tf))", "tf"), list("alag(depot) <- exp(talag)", "talag"))) {
      .g <- .rxSensTangent(paste0(.base, .c[[1]], "\n"), .eta, c("tv", .c[[2]]), prune = TRUE)
      .row <- paste0("rx__sens_depot_BY_", .c[[2]], "__")
      expect_true(.row %in% .g$tangent, info = .c[[1]])
      .l <- strsplit(.g$model, "\n", fixed = TRUE)[[1]]
      .rhs <- sub("^[^=]*=", "", .l[startsWith(.l, paste0("d/dt(", .row, ")"))])
      expect_match(.rhs, .row, fixed = TRUE, info = .c[[1]])
    }
  })

  test_that("a dose parameter behind a variable read by lag() keeps its first-order sensitivities", {
    skip_if_not_installed("symengine")
    ## a variable lag() reads stays a symbol (it is not inlined), so f(depot)
    ## sees `bio`, not tf: the pruning has to follow bio, also through another
    ## lagged variable.  With the unit bolus the true S_tf(t) is exp(-t) (tf = 0,
    ## ka = 1): the row d/dt(S) = -ka*S must stay.
    .sens <- function(m, prune) {
      .s <- rxS(m)
      .rxJacobian(.s, c(rxStateOde(.s), "tf"))
      .rxSens(.s, "tf", prune = prune)
      .s$..sens
    }
    .l <- c(
      "bio <- exp(tf)\nprev <- lag(bio, 1)\nf(depot) <- bio",
      "a <- exp(tf)\npa <- lag(a, 1)\nb <- 2*a\npb <- lag(b, 1)\nf(depot) <- 1/(1+b)",
      "bio <- exp(tf)\nprev <- lag(bio, 1)\nalag(depot) <- bio"
    )
    for (.c in .l) {
      .m <- paste0("ka <- exp(eta1)\n", .c, "\nd/dt(depot) <- -ka*depot\ncp <- depot")
      .p <- .sens(.m, TRUE)
      expect_identical(.p, .sens(.m, FALSE), info = .c)
      expect_match(.p, "-exp(eta1)*rx__sens_depot_BY_tf__", fixed = TRUE, info = .c)
    }
    ## a lagged variable that does not read tf still lets the row be pruned (no
    ## modeled dose expression: a model with one keeps its rows dense, see .rxSensHasEvents())
    .m <- paste0(
      "ka <- exp(eta1)\nbio <- exp(eta1)\nprev <- lag(bio, 1)\n",
      "d/dt(depot) <- -ka*depot\ncp <- depot"
    )
    expect_identical(unname(.sens(.m, TRUE)), "rx__sensEvFp__~0")
  })
  test_that("theta-only dose parameters with an infusion, steady state and a covariate: first-order rows equal central differences", {
    skip_if_not_installed("symengine")
    ## F and alag from thetas and a covariate (no eta), combined with an infusion
    ## record, with and without steady state: the first-order sensitivity of the
    ## states to tf, bf and talag must equal a Richardson central difference
    .mc <- paste0(
      .base,
      "f(depot) <- 1/(1+exp(-(tf+bf*(WT-70)/10)))\n",
      "alag(depot) <- exp(talag)\n"
    )
    .th <- c("tf", "bf", "talag")
    .p0 <- c(tka = 0.4, tcl = -2, tv = 2, tf = 0.3, bf = 0.2, talag = -1, etaKa = 0, etaCl = 0, etaV = 0)
    .obs2 <- c(0.7, 1.9, 3.3, 5.1, 9.3, 14.2, 20.5, 29.1)
    .mk <- function(rate, ss) {
      .e <- if (rate == 0) {
        et(amt = 100, cmt = "depot", ii = if (ss) 12 else 0, ss = as.integer(ss))
      } else {
        et(amt = 100, cmt = "depot", rate = rate, ii = if (ss) 12 else 0, ss = as.integer(ss))
      }
      .e |> et(.obs2) |> as.data.frame()
    }
    .sv <- function(m, p, ev) {
      .ev <- ev
      .ev$WT <- 85
      as.data.frame(rxSolve(m, p, .ev, atol = 1e-13, rtol = 1e-13, returnType = "data.frame"))
    }
    .ms <- rxode2(.mc, calcSens = .th)
    for (.r in list(c(0, 0), c(30, 0), c(0, 1), c(30, 1))) {
      .ev <- .mk(.r[1], .r[2] == 1)
      .a <- .sv(.ms, .p0, .ev)
      for (.n in .th) {
        .fd <- function(h) {
          .u <- .p0
          .u[.n] <- .u[.n] + h
          .d <- .p0
          .d[.n] <- .d[.n] - h
          (.sv(rxode2(.mc), .u, .ev)$center - .sv(rxode2(.mc), .d, .ev)$center) / (2 * h)
        }
        .r1 <- .fd(1e-3)
        .r2 <- .fd(5e-4)
        .ref <- (4 * .r2 - .r1) / 3
        expect_equal(
          .a[[paste0("rx__sens_center_BY_", .n, "__")]],
          .ref,
          tolerance = 1e-5,
          info = paste(.n, "rate", .r[1], "ss", .r[2])
        )
      }
    }
  })
  test_that("an ODE alag() of a theta and an eta: forward and adjoint gradients equal central differences", {
    skip_if_not_installed("symengine")
    ## alag(depot) <- exp(tlag + eta.lag): tlag and eta.lag reach the states only through the moving dose.  Main
    ## zeroed their first-order rows (the gradient was off by more than 100 %); both the forward sensitivities and the
    ## backward (adjoint) sweep must equal a Richardson central difference
    .txt <- paste0(
      "ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv)\n",
      "alag(depot) <- exp(tlag + eta.lag)\n",
      "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - cl/v*center"
    )
    .p <- c(tka = 0.4, tcl = -2, tv = 2, tlag = -1, eta.cl = 0.05, eta.lag = 0.05)
    .cs <- c("tlag", "eta.lag", "tka", "eta.cl")
    .ev <- et(amt = 100, cmt = "depot") |> et(c(0.7, 1.9, 3.3, 5.1, 9.3, 14.2, 20.5, 29.1))
    .fd <- .adjFd(.txt, .ev, .p, .cs, method = "liblsoda")
    .fw <- as.data.frame(rxSolve(rxode2(.txt, calcSens = .cs), .p, .ev, atol = 1e-12, rtol = 1e-12))
    .ad <- rxSolveAdjointRk4(.txt, .ev, params = .p, calcSens = .cs, method = "liblsodaadj", atol = 1e-10, rtol = 1e-10)
    .ad <- .ad[.ad$time %in% .fw$time, , drop = FALSE]
    for (.n in names(.fd)) {
      .sc <- max(abs(.fd[[.n]]), 1e-3)
      expect_lt(max(abs(.fw[[.n]] - .fd[[.n]])) / .sc, 1e-5, label = paste("forward", .n))
      expect_lt(max(abs(.ad[[.n]] - .fd[[.n]])) / .sc, 1e-5, label = paste("adjoint", .n))
    }
  })
})
