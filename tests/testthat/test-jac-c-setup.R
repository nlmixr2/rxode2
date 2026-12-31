rxTest({
  ## nlmixr2est sets its solves up from C, so rxSolve() never swaps in the
  ## model with its Jacobian; rxSolve_() must do it, or an implicit method
  ## reads the empty calc_jac() stub (a zero Jacobian)
  test_that("an implicit solve set up from C gets the analytic Jacobian", {
    .m <- rxode2({
      d/dt(y1) <- -k1 * y1 + k3 * y2 * y3
      d/dt(y2) <- k1 * y1 - k2 * y2^2 - k3 * y2 * y3
      d/dt(y3) <- k2 * y2^2
      y1(0) <- 1
    })
    expect_equal(rxModelVars(.m)$trans[["jac"]], "fullint")
    .p <- c(k1 = 0.04, k2 = 3e7, k3 = 1e4)
    .ev <- et(c(0.1, 1, 10, 100))
    for (.meth in c("ros4", "dop853+ros4", "ros54p", "t54+ros54p")) {
      .ref <- rxSolve(.m, .p, .ev, method = .meth, atol = 1e-10, rtol = 1e-10)
      .n <- 0L
      .got <- NULL
      .real <- .rxJacSolveModelC
      local({
        ## skip rxSolve()'s own swap, as for a solve set up from C
        local_mocked_bindings(
          rxIsImplicit = function(method) FALSE,
          .rxJacSolveModelC = function(object) {
            .n <<- .n + 1L
            .real(object)
          }
        )
        .got <<- rxSolve(.m, .p, .ev, method = .meth, atol = 1e-10, rtol = 1e-10)
      })
      expect_equal(.n, 1L, label = .meth)
      expect_equal(.got$y2, .ref$y2, tolerance = 1e-12, label = .meth)
    }
  })

  ## est #2647: the Jacobian model is another compiled model, and a table
  ## translated for the given model was translated again, which lost the
  ## constant covariates
  test_that("a translated table is used as it is by the model with its Jacobian", {
    .m <- rxode2({
      cl <- exp(wcl * log(WT / 70)) * AGE / 40
      d / dt(center) <- -cl / 30 * center
      cp <- center
    })
    .d <- data.frame(
      id = rep(1:2, each = 3),
      time = rep(c(0, 1, 12), 2),
      amt = rep(c(100, 0, 0), 2),
      evid = rep(c(1, 0, 0), 2),
      WT = rep(c(50, 100), each = 3),
      AGE = c(20, 30, 40, 60, 60, 60)
    )
    .p <- c(wcl = 0.75)
    .ref <- rxSolve(.m, .p, .d, method = "ros4", atol = 1e-10, rtol = 1e-10)$cp
    .et <- etTrans(.d, .m)
    expect_equal(rxSolve(.m, .p, .et, method = "ros4", atol = 1e-10, rtol = 1e-10)$cp, .ref)
    ## set up as from C
    local({
      local_mocked_bindings(rxIsImplicit = function(method) FALSE)
      expect_equal(rxSolve(.m, .p, .et, method = "ros4", atol = 1e-10, rtol = 1e-10)$cp, .ref)
    })
  })

  test_that("a GPU ros54p solve set up from C falls back to ros54p with the Jacobian", {
    .m <- rxode2({
      d/dt(y1) <- -k1 * y1 + k3 * y2 * y3
      d/dt(y2) <- k1 * y1 - k2 * y2^2 - k3 * y2 * y3
      d/dt(y3) <- k2 * y2^2
      y1(0) <- 1
    })
    .p <- c(k1 = 0.04, k2 = 3e7, k3 = 1e4)
    .ev <- et(c(0.1, 1, 10, 100))
    for (.meth in c("gpuRos54p", "gpuT54+gpuRos54p")) {
      .host <- if (.meth == "gpuRos54p") "ros54p" else "t54+ros54p"
      .ref <- rxSolve(.m, .p, .ev, method = .host, atol = 1e-10, rtol = 1e-10)
      .n <- 0L
      .real <- .rxJacSolveModelC
      .got <- local({
        ## as from C: no GPU model (with its Jacobian) from rxSolve(), and no
        ## GPU setup, so rxSolve_() uses the host counterpart
        local_mocked_bindings(
          .rxGpuSolveModel = function(object, method) object,
          .rxGpuSolveInstall = function(object, ctl, nsolve, ...) ctl,
          .rxGpuSolveInstallC = function(object, ctl, params, events) FALSE,
          .rxJacSolveModelC = function(object) {
            .n <<- .n + 1L
            .real(object)
          }
        )
        suppressMessages(rxSolve(.m, .p, .ev, method = .meth, gpuBackend = "cpu", atol = 1e-10, rtol = 1e-10))
      })
      expect_equal(.n, 1L, label = .meth)
      expect_equal(.got$y2, .ref$y2, tolerance = 1e-12, label = .meth)
    }
  })

  test_that("the C-setup Jacobian model keeps the solved model's layout", {
    .m <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .j <- .rxJacSolveModelC(.m)
    expect_false(is.null(.j))
    expect_equal(rxModelVars(.j)$trans[["jac"]], "fulluser")
    expect_identical(rxModelVars(.j)$params, rxModelVars(.m)$params)
    expect_identical(rxModelVars(.j)$state, rxModelVars(.m)$state)
    expect_identical(rxModelVars(.j)$lhs, rxModelVars(.m)$lhs)
    ## a non-implicit method never asks for it
    .n <- 0L
    local_mocked_bindings(.rxJacSolveModelC = function(object) {
      .n <<- .n + 1L
      NULL
    })
    rxSolve(.m, c(ka = 1, cl = 3, v = 30), et(amt = 300) |> et(1:4), method = "liblsoda")
    expect_equal(.n, 0L)
  })

  test_that("the Jacobian model has a row for every state, rx__sens_* states included", {
    ## nlmixr2est's FOCEi inner model integrates its eta sensitivities as
    ## rx__sens_* states; calcJac skips those, which left their rows zero
    .m <- rxode2({
      d/dt(a) <- -k * a * a
      d/dt(rx__sens_a_BY_ETA_1___) <- -2 * k * a * rx__sens_a_BY_ETA_1___
      d/dt(b) <- -b * a
    })
    .j <- .rxJacStateModel(.m)
    .df <- grep("^df\\(", strsplit(.j$code, "\n")[[1]], value = TRUE)
    .st <- rxModelVars(.m)$state
    for (.r in .st) {
      for (.c in .st) {
        expect_true(any(startsWith(.df, paste0("df(", .r, ")/dy(", .c, ")="))), label = paste(.r, .c))
      }
    }
    expect_true("df(rx__sens_a_BY_ETA_1___)/dy(a)=-2*k*rx__sens_a_BY_ETA_1___;" %in% .df)
    expect_true("df(b)/dy(b)=-a;" %in% .df)
  })

  test_that("calcJac on a model with an rx__sens_* state keeps the states after it", {
    .m <- rxode2("d/dt(a) = -k*a*a; d/dt(rx__sens_a_BY_ETA_1___) = -2*k*a*rx__sens_a_BY_ETA_1___; d/dt(b) = -b*a",
      calcJac = TRUE
    )
    expect_equal(rxState(.m), c("a", "b"))
  })

  test_that("the Jacobian model's temporary sensitivity names avoid the model's own", {
    .m <- rxode2({
      d/dt(a) <- rxJacSensState1
      d/dt(rx__sens_a_BY_ETA_1___) <- -rx__sens_a_BY_ETA_1___
    })
    .j <- .rxJacStateModel(.m, full = TRUE)
    .df <- grep("^df\\(", strsplit(.j$code, "\n")[[1]], value = TRUE)
    expect_true("df(a)/dy(rx__sens_a_BY_ETA_1___)=0;" %in% .df)
    expect_true("df(rx__sens_a_BY_ETA_1___)/dy(rx__sens_a_BY_ETA_1___)=-1;" %in% .df)
  })

  test_that("the Jacobian lines share their subexpressions and give the same solve", {
    ## a user variable with the prefix of the Jacobian's temporaries
    .m <- rxode2({
      rxJacShare <- 0.01
      ke <- exp(lke + eta)
      v <- 10 * exp(eta)
      d/dt(depot) <- -ka * depot * (1 + rxJacShare * depot / (20 + depot))
      d/dt(central) <- ka * depot * (1 + rxJacShare * depot / (20 + depot)) -
        ke * central / (20 + central / v) - exp(lke + eta) * central / v
      d/dt(rx__sens_central_BY_eta) <- -ke * central * exp(rxJacShare * central / v) / (20 + central / v)
    })
    .j <- .rxJacStateModel(.m)
    expect_true(any(grepl("^rx_expr_rxJacShareX_[0-9]+~", strsplit(.j$code, "\n")[[1]])))
    .obj <- rxModelVars(.j$obj)
    for (.n in c("params", "state", "lhs")) {
      expect_identical(.obj[[.n]], rxModelVars(.m)[[.n]], label = .n)
    }
    .p <- c(lke = log(0.5), eta = 0.1, ka = 2)
    .ev <- et(amt = 100) |> et(seq(0.5, 24, by = 0.5))
    .ref <- rxSolve(.m, .p, .ev, method = "dop853", atol = 1e-12, rtol = 1e-12)
    for (.meth in c("ros4", "radauiia5")) {
      .r <- rxSolve(.m, .p, .ev, method = .meth, atol = 1e-10, rtol = 1e-10)
      for (.s in rxModelVars(.m)$state) {
        expect_equal(.r[[.s]], .ref[[.s]], tolerance = 1e-6, label = paste(.meth, .s))
      }
    }
  })

  test_that("a model's own rx_expr_ names are kept in the Jacobian lines", {
    .m <- rxode2("d/dt(x) = -rx_expr_k*x*exp(rx_expr_k)/(1 + x*exp(rx_expr_k)); x(0) = 2")
    .j <- .rxJacStateModel(.m)
    expect_identical(rxModelVars(.j$obj)$params, "rx_expr_k")
    expect_true(any(grepl("^rx_expr_rxJacShare_[0-9]+~", strsplit(.j$code, "\n")[[1]])))
    .f <- function(method) {
      rxSolve(.m, c(rx_expr_k = 0.3), et(0:4), method = method, atol = 1e-10, rtol = 1e-10)$x
    }
    expect_equal(.f("ros4"), .f("dop853"), tolerance = 1e-7)
  })

  test_that("Jacobian lines with delay() or tad() of a state", {
    .f <- function(m, p, ev, ...) as.data.frame(rxSolve(m, p, ev, atol = 1e-10, rtol = 1e-10, ...))
    .m <- rxode2("d/dt(x) = r*x*(1 - delay(x, 1)); x(0) = 0.1")
    expect_no_warning(.r <- .f(.m, c(r = 1), et(0:20), method = "ros4"))
    expect_equal(.r$x, .f(.m, c(r = 1), et(0:20), method = "dop853", stiff2 = 0)$x, tolerance = 1e-6)
    .m <- rxode2("d/dt(depot) = -ka*depot; d/dt(c) = ka*depot - k*c*exp(-a*tad(depot))")
    .p <- c(ka = 1, k = 0.3, a = 0.1)
    .ev <- et(amt = 10) |> et(0:10)
    expect_no_warning(.r <- .f(.m, .p, .ev, method = "ros4"))
    expect_equal(.r$c, .f(.m, .p, .ev, method = "dop853")$c, tolerance = 1e-6)
  })
})
