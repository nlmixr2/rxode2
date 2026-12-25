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
})
