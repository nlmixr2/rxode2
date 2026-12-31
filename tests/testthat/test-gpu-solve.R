rxTest({
  .gpuMethods <- c("gpuT54", "gpuVern76", "gpuRos54p", "gpuT54+gpuRos54p", "gpuVern76+gpuRos54p")
  .hostOf <- c(
    gpuT54 = "t54",
    gpuVern76 = "vern76",
    gpuRos54p = "ros54p",
    "gpuT54+gpuRos54p" = "t54+ros54p",
    "gpuVern76+gpuRos54p" = "vern76+ros54p"
  )
  ## the backends to check: always the CPU build; OpenCL when a device with
  ## double precision (not Mesa's rusticl) is there
  .backends <- function() {
    .b <- "cpu"
    if (requireNamespace("OpenCL", quietly = TRUE)) {
      .d <- rxGpuInfo()$devices
      if (any(.d$fp64 & !grepl("rusticl", .d$platform))) .b <- c(.b, "opencl")
    }
    .b
  }
  .dev <- function() {
    .d <- rxGpuInfo()$devices
    which(.d$fp64 & !grepl("rusticl", .d$platform))[1]
  }
  .solve <- function(m, ev, method, backend, ...) {
    if (backend == "opencl") {
      suppressMessages(rxSolve(m, ev, method = method, gpuBackend = backend, gpuDevice = .dev(), ...))
    } else {
      suppressMessages(rxSolve(m, ev, method = method, gpuBackend = backend, ...))
    }
  }

  test_that("the GPU methods are named rxSolve() methods", {
    expect_equal(unname(odeMethodToInt("gpuT54")), 110L)
    expect_equal(unname(odeMethodToInt("gpuVern76+gpuRos54p")), 114L)
    expect_equal(unname(odeMethodToInt("ros54p")), 108L)
    expect_false(rxIsAutoSwitch("gpuT54+gpuRos54p"))
    expect_true(rxIsAutoSwitch("t54+ros54p"))
    expect_true(rxIsStiff("gpuRos54p"))
    expect_true(rxIsStiff("ros54p"))
    expect_true(rxIsNonStiff("gpuT54"))
    expect_false(rxIsNonStiff("gpuT54+gpuRos54p"))
    expect_false(rxIsStiff("gpuT54+gpuRos54p"))
    expect_true(rxIsImplicit("ros54p"))
    expect_equal(unname(rxControl(method = "gpuRos54p")$method), 112L)
    expect_equal(rxControl(method = "t54+ros54p")$stiff2, 108L)
    expect_error(rxControl(gpuBackend = "cuda"))
    expect_error(rxControl(gpuBatch = 0))
  })

  .pk <- function() {
    function() {
      ini({
        tka <- 0.45
        tcl <- 1
        tv <- 3.45
        eta.ka ~ 0.6
        eta.cl ~ 0.3
      })
      model({
        ka <- exp(tka + eta.ka)
        cl <- exp(tcl + eta.cl) * (wt / 70)^0.75
        v <- exp(tv)
        d/dt(depot) <- -ka * depot
        d/dt(center) <- ka * depot - cl / v * center
        cp <- center / v
      })
    }
  }

  test_that("GPU methods match their host methods with time-varying covariates", {
    .m <- .pk()
    .ev <- et(amt = 300, ii = 12, addl = 3, id = 1:4) |>
      et(seq(0, 48, by = 2), id = 1:4) |>
      as.data.frame()
    .ev$wt <- 60 + 10 * (.ev$id - 1) + 0.5 * .ev$time
    for (.ci in c("linear", "locf", "nocb", "midpoint")) {
      .ref <- suppressMessages(rxSolve(
        .m,
        .ev,
        method = "dop853",
        atol = 1e-11,
        rtol = 1e-11,
        seed = 3,
        covsInterpolation = .ci
      ))
      for (.be in .backends()) {
        for (.meth in .gpuMethods) {
          .r <- .solve(.m, .ev, .meth, .be, atol = 1e-11, rtol = 1e-11, seed = 3, covsInterpolation = .ci)
          expect_equal(.r$cp, .ref$cp, tolerance = 1e-6, label = paste(.be, .meth, .ci))
        }
      }
    }
  })

  test_that("GPU methods match their host methods with subject-level if/else units (#1901)", {
    .m <- function() {
      ini({
        tka <- 0.45
        tcl <- 1
        tv <- 3.45
        eta.ka ~ 0.6
        eta.cl ~ 0.3
      })
      model({
        ka <- exp(tka + eta.ka)
        cl1 <- exp(tcl + eta.cl)
        if (sex == 1) {
          cl0 <- cl1 * 1.2
        } else {
          cl0 <- cl1
        }
        cl <- cl0 * (wt / 70)^0.75
        v <- exp(tv) * (1 + 0 * ka)
        d/dt(depot) <- -ka * depot
        d/dt(center) <- ka * depot - cl / v * center
        cp <- center / v
      })
    }
    .ev <- et(amt = 300, ii = 12, addl = 3, id = 1:4) |>
      et(seq(0, 48, by = 2), id = 1:4) |>
      as.data.frame()
    .ev$wt <- 60 + 10 * (.ev$id - 1) + 0.5 * .ev$time
    .ev$sex <- as.integer(.ev$id %% 2 == 0 | .ev$time > 24)
    for (.ci in c("linear", "locf", "nocb", "midpoint")) {
      .ref <- suppressMessages(rxSolve(
        .m,
        .ev,
        method = "dop853",
        atol = 1e-11,
        rtol = 1e-11,
        seed = 3,
        covsInterpolation = .ci
      ))
      for (.be in .backends()) {
        for (.meth in c("gpuVern76", "gpuT54+gpuRos54p")) {
          .r <- .solve(.m, .ev, .meth, .be, atol = 1e-11, rtol = 1e-11, seed = 3, covsInterpolation = .ci)
          expect_equal(.r$cp, .ref$cp, tolerance = 1e-6, label = paste(.be, .meth, .ci))
        }
      }
    }
  })

  test_that("options(rxode2.subjConst = FALSE) gives the same GPU results (#1901)", {
    .m <- .pk()
    .ev <- et(amt = 300, ii = 12, addl = 3, id = 1:4) |>
      et(seq(0, 48, by = 2), id = 1:4) |>
      as.data.frame()
    .ev$wt <- 60 + 10 * (.ev$id - 1) + 0.5 * (.ev$time > 24)
    for (.ci in c("linear", "locf")) {
      for (.meth in c("gpuVern76", "gpuT54+gpuRos54p")) {
        .on <- .solve(.m, .ev, .meth, "cpu", seed = 3, covsInterpolation = .ci)
        .off <- withr::with_options(
          list(rxode2.subjConst = FALSE),
          .solve(.m, .ev, .meth, "cpu", seed = 3, covsInterpolation = .ci)
        )
        expect_identical(.on$cp, .off$cp, label = paste(.meth, .ci))
      }
    }
  })

  test_that("GPU methods solve infusions, steady state and lag times", {
    .m <- rxode2({
      ka <- 1.2
      cl <- 2.1
      v <- 30
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      alag(depot) <- 0.5
      cp <- center / v
    })
    .ev <- et(amt = 100, ii = 12, ss = 1) |>
      et(amt = 200, time = 24, rate = 50) |>
      et(amt = 100, time = 36, ii = 6, addl = 2, cmt = "center") |>
      et(seq(0, 60, by = 1.5))
    .ref <- rxSolve(.m, .ev, method = "dop853", atol = 1e-11, rtol = 1e-11)
    for (.be in .backends()) {
      for (.meth in .gpuMethods) {
        .r <- .solve(.m, .ev, .meth, .be, atol = 1e-11, rtol = 1e-11)
        expect_equal(.r$cp, .ref$cp, tolerance = 1e-6, label = paste(.be, .meth))
        .h <- .solve(.m, .ev, .hostOf[[.meth]], .be, atol = 1e-11, rtol = 1e-11)
        expect_equal(.h$cp, .ref$cp, tolerance = 1e-6, label = .hostOf[[.meth]])
      }
    }
  })

  test_that("subjects reuse the batch slots", {
    .m <- .pk()
    .ev <- as.data.frame(et(amt = 300, ii = 24, addl = 2) |> et(seq(0, 72, by = 4)))
    .ev$wt <- 70
    .ref <- suppressMessages(rxSolve(.m, .ev, method = "dop853", nSub = 25, seed = 11, atol = 1e-10, rtol = 1e-10))
    for (.be in .backends()) {
      for (.batch in c(1L, 3L, 4096L)) {
        .r <- .solve(.m, .ev, "gpuVern76", .be, nSub = 25, seed = 11, atol = 1e-10, rtol = 1e-10, gpuBatch = .batch)
        expect_equal(.r$cp, .ref$cp, tolerance = 1e-7, label = paste(.be, .batch))
      }
      ## one and two threads give the same result
      .a <- .solve(.m, .ev, "gpuT54+gpuRos54p", .be, nSub = 25, seed = 11, cores = 1, gpuBatch = 5)
      .b <- .solve(.m, .ev, "gpuT54+gpuRos54p", .be, nSub = 25, seed = 11, cores = 2, gpuBatch = 5)
      expect_equal(.a$cp, .b$cp)
    }
  })

  test_that("GPU methods solve stiff and delay models", {
    .rb <- rxode2({
      d/dt(y1) <- -k1 * y1 + 1e4 * y2 * y3
      d/dt(y2) <- k1 * y1 - 1e4 * y2 * y3 - 3e7 * y2^2
      d/dt(y3) <- 3e7 * y2^2
    })
    .ev <- et(c(0.4, 4, 40, 400))
    .ini <- c(y1 = 1, y2 = 0, y3 = 0)
    .ref <- rxSolve(.rb, .ev, c(k1 = 0.04), inits = .ini, method = "liblsoda", atol = 1e-12, rtol = 1e-11)
    for (.be in .backends()) {
      for (.meth in c("gpuRos54p", "gpuT54+gpuRos54p", "gpuVern76+gpuRos54p")) {
        .r <- .solve(.rb, .ev, .meth, .be, params = c(k1 = 0.04), inits = .ini, atol = 1e-10, rtol = 1e-8)
        expect_equal(.r$y1, .ref$y1, tolerance = 1e-6, label = paste(.be, .meth))
        expect_equal(.r$y3, .ref$y3, tolerance = 1e-6, label = paste(.be, .meth))
      }
    }
    .dde <- rxode2({
      d/dt(x) <- -k * delay(x, tau) + 0.1 * w
      d/dt(w) <- -0.5 * w
    })
    .ev <- et(seq(0, 8, by = 0.5))
    .ini <- c(x = 1, w = 2)
    .ref <- rxSolve(.dde, .ev, c(k = 1.2, tau = 0.7), inits = .ini, method = "dop853", atol = 1e-11, rtol = 1e-11)
    for (.be in .backends()) {
      for (.meth in .gpuMethods) {
        .r <- .solve(.dde, .ev, .meth, .be, params = c(k = 1.2, tau = 0.7), inits = .ini, atol = 1e-10, rtol = 1e-10)
        expect_equal(.r$x, .ref$x, tolerance = 1e-6, label = paste(.be, .meth))
      }
    }
  })

  test_that("a dose at the first time is not the delay() pre-history", {
    .m <- rxode2({
      x(0) <- x0
      d/dt(x) <- -k * delay(x, 6)
      d/dt(w) <- -0.1 * delay(w, 6)
    })
    .ev <- et(amt = 100, cmt = "x") |> et(amt = 50, cmt = "w") |> et(1:10) |> et(id = 1:3)
    .p <- data.frame(k = 0.1, x0 = c(0, 5, 20))
    .ini <- c(w = 2)
    .ref <- rxSolve(.m, .p, .ev, inits = .ini, method = "dop853", atol = 1e-10, rtol = 1e-10)
    ## up to the first delay the slope is set by the initial condition alone
    expect_equal(.ref$w[.ref$time == 5], rep(52 - 0.1 * 2 * 5, 3), tolerance = 1e-6)
    for (.be in .backends()) {
      for (.meth in .gpuMethods) {
        .r <- .solve(.m, .ev, .meth, .be, params = .p, inits = .ini, atol = 1e-10, rtol = 1e-10)
        expect_equal(.r$x, .ref$x, tolerance = 1e-4, label = paste(.be, .meth))
        expect_equal(.r$w, .ref$w, tolerance = 1e-4, label = paste(.be, .meth))
      }
    }
  })

  test_that("models that cannot run as device code use the host methods", {
    .m <- rxode2({
      d/dt(central) <- -0.2 * central * ifelse(newind <= 1, 2, 1)
    })
    expect_false(.rxGpuSafe(.m))
    .ev <- et(amt = 100) |> et(c(1, 2, 4))
    for (.meth in .gpuMethods) {
      expect_message(
        .r <- rxSolve(.m, .ev, method = .meth),
        .hostOf[[.meth]],
        fixed = TRUE
      )
      expect_equal(.r$central, 100 * exp(-0.2 * c(1, 2, 4)), tolerance = 1e-4)
      expect_error(rxSolve(.m, .ev, method = .meth, gpuBackend = "cpu"), "device code")
    }
  })

  test_that("GPU methods refuse what they cannot solve and fall back under auto", {
    ## delay() read by an output: the output step needs the host history
    .m <- rxode2({
      x(0) <- 0
      d/dt(x) <- 1
      lagged <- delay(x, 1)
    })
    .ev <- et(c(0, 1, 2, 3))
    expect_error(rxSolve(.m, .ev, method = "gpuT54", gpuBackend = "cpu"), "delay")
    expect_message(.r <- rxSolve(.m, .ev, method = "gpuT54"), "default method")
    expect_equal(.r$lagged, c(0, 0, 1, 2), tolerance = 1e-6)
    ## steady state with delay(): each interval would restart the history
    .d <- rxode2({
      d/dt(x) <- -x
      d/dt(z) <- delay(x, 2) - z
    })
    .ev <- et(amt = 1, ii = 1, ss = 1, cmt = "x") |> et(c(0.5, 1))
    expect_error(rxSolve(.d, .ev, method = "gpuVern76", gpuBackend = "cpu"), "steady state")
    expect_message(rxSolve(.d, .ev, method = "gpuVern76"), "default method")
    ## ... also as a classic evid (110: steady-state bolus into x)
    .cl <- data.frame(id = 1, time = c(0, 0.5, 1), evid = c(110, 0, 0), amt = c(1, 0, 0), ii = c(1, 0, 0))
    expect_error(rxSolve(.d, .cl, method = "gpuVern76", gpuBackend = "cpu"), "steady state")
    ## resampled covariates may change inside an interval
    .p <- .pk()
    .ev <- as.data.frame(et(amt = 300) |> et(c(1, 4, 8)))
    .ev$wt <- 70
    expect_error(
      suppressMessages(rxSolve(.p, .ev, method = "gpuVern76", gpuBackend = "cpu", resample = TRUE, nSub = 2)),
      "resampled"
    )
  })

  test_that("GPU methods honor safeLog = 2", {
    .m <- rxode2({
      d/dt(x) <- log(k)
    })
    .ev <- et(c(0, 1))
    for (.meth in c("gpuT54", "gpuRos54p")) {
      .r <- rxSolve(.m, .ev, c(k = 0), inits = c(x = 0), method = .meth, gpuBackend = "cpu", safeLog = 2L)
      expect_equal(.r$x[2], log(.Machine$double.eps), tolerance = 1e-8, label = .meth)
    }
  })

  test_that("ros54p keeps its order for models that read time", {
    .m <- rxode2({
      d/dt(x) <- -2 * x + cos(3 * t)
    })
    .ev <- et(seq(0, 5, by = 0.5))
    .ex <- function(t) (2 * cos(3 * t) + 3 * sin(3 * t)) / 13 + (1 - 2 / 13) * exp(-2 * t)
    for (.meth in c("ros54p", "gpuRos54p")) {
      .r <- suppressMessages(rxSolve(
        .m,
        .ev,
        inits = c(x = 1),
        method = .meth,
        gpuBackend = "cpu",
        atol = 1e-10,
        rtol = 1e-10
      ))
      expect_equal(.r$x, .ex(.r$time), tolerance = 1e-8, label = .meth)
    }
  })

  test_that("ind_solve() re-solves subjects of a GPU solve (nlmixr2's per-subject loop)", {
    .m <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - ke * center
    })
    .ev <- et(amt = 100, ii = 12, addl = 2, id = 1:6) |> et(seq(0, 36, by = 3), id = 1:6)
    .drive <- function(method, ...) {
      suppressMessages(rxSolve(
        .m,
        c(ka = 1, ke = 0.2),
        .ev,
        method = method,
        cores = 2L,
        atol = 1e-10,
        rtol = 1e-10,
        ...
      ))
      .Call("_rxode2_rxIndLinDriveTeam", 2L, FALSE, PACKAGE = "rxode2")
    }
    for (.meth in c("gpuVern76", "gpuT54+gpuRos54p")) {
      .d <- .drive(.meth, gpuBackend = "cpu")
      .h <- .drive(.hostOf[[.meth]])
      expect_equal(unname(.d[["nsolve"]]), 6)
      expect_equal(unname(.d[["errN"]]), 0)
      expect_equal(unname(.d[["checksum"]]), unname(.h[["checksum"]]), tolerance = 1e-7, label = .meth)
    }
  })

  test_that("the OpenCL backend matches the CPU build", {
    skip_if(!("opencl" %in% .backends()), "no OpenCL device with double precision")
    .m <- .pk()
    .ev <- as.data.frame(et(amt = 300, ii = 12, addl = 4) |> et(seq(0, 60, by = 1)))
    .ev$wt <- 70
    for (.meth in .gpuMethods) {
      .a <- .solve(.m, .ev, .meth, "cpu", nSub = 40, seed = 2)
      .b <- .solve(.m, .ev, .meth, "opencl", nSub = 40, seed = 2)
      expect_equal(.b$cp, .a$cp, tolerance = 1e-9, label = .meth)
    }
  })

  test_that("a subject's tolFactor loosens its tolerances in the GPU and host methods", {
    .m <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .p <- data.frame(id = 1:2, ka = 1.2, cl = 3, v = 30)
    ## sparse sampling, so the steps follow the tolerances, not the records
    .ev <- et(amt = 300, ii = 12, addl = 3, id = 1:2) |>
      et(seq(0, 48, by = 6), id = 1:2)
    .one <- function(meth, be, tol, ...) {
      .s <- function(...) {
        if (meth %in% .gpuMethods) {
          .solve(.m, ev = .ev, method = meth, backend = be, ...)
        } else {
          suppressMessages(rxSolve(.m, ev = .ev, method = meth, ...))
        }
      }
      .r <- .s(params = .p, atol = 1e-8, rtol = 1e-6, cores = 1, ...)
      .r[.r$id == tol, "cp"]
    }
    for (.be in .backends()) {
      for (.meth in c(.gpuMethods, if (.be == "cpu") unique(.hostOf))) {
        .lab <- paste(.meth, .be)
        .base <- .one(.meth, .be, 2)
        .f <- .one(.meth, .be, 2, tolFactor = c(1, 1e4))
        .s1 <- .one(.meth, .be, 1, tolFactor = c(1, 1e4))
        ## the loosened subject solves as if given atol 1e-4, rtol 1e-2 ...
        .s <- if (.meth %in% .gpuMethods) {
          .solve(.m, .ev, .meth, .be, params = .p, atol = 1e-4, rtol = 1e-2, cores = 1)
        } else {
          suppressMessages(rxSolve(.m, .p, .ev, method = .meth, atol = 1e-4, rtol = 1e-2, cores = 1))
        }
        expect_equal(.f, .s[.s$id == 2, "cp"], tolerance = 1e-12, label = .lab)
        expect_false(isTRUE(all.equal(.f, .base, tolerance = 1e-10)), label = .lab)
        ## ... and the other keeps its own
        expect_equal(.s1, .base, tolerance = 1e-12, label = .lab)
      }
    }
  })

  test_that("timeDep flags models whose d/dt() reads time", {
    .f <- function(m) rxModelVars(m)$flags[["timeDep"]]
    expect_equal(.f(rxode2("d/dt(x) <- -k * x")), 0L)
    expect_equal(.f(rxode2("tv <- 3; d/dt(x) <- -x / tv")), 0L)
    expect_equal(.f(rxode2("d/dt(x) <- t")), 1L)
    expect_equal(.f(rxode2("d/dt(x) <- -k * x + time")), 1L)
    expect_equal(.f(rxode2("d/dt(x) <- -k * x + tad()")), 1L)
    expect_equal(.f(rxode2("d/dt(x) <- -k * x + delay(x, 1)")), 1L)
    # through the variables that d/dt() reads, in the order of the lines
    expect_equal(.f(rxode2("a <- t\nb <- 2 * a\nd/dt(x) <- -b * x")), 1L)
    expect_equal(.f(rxode2("if (t > 3) {\n b <- 2\n} else {\n b <- 1\n}\nd/dt(x) <- -b * x")), 1L)
    expect_equal(.f(rxode2("b <- 1\nif (k > 1) {\n if (t > 3) {\n b <- 2\n }\n}\nd/dt(x) <- -b * x")), 1L)
    expect_equal(.f(rxode2("if (t > 3) {\n b <- 2\n d/dt(x) <- -x\n} else {\n d/dt(x) <- -2 * x\n}")), 1L)
    expect_equal(.f(rxode2("a = t\na = k\nd/dt(x) = -a * x")), 0L)
    # what only an output or a dosing modifier reads does not count
    expect_equal(.f(rxode2("d/dt(x) <- -k * x\ny <- x * t")), 0L)
    expect_equal(.f(rxode2("d/dt(x) <- -k * x\nif (t > 3) {\n y <- x\n} else {\n y <- 0\n}")), 0L)
    expect_equal(.f(rxode2("d/dt(x) <- -k * x\nf(x) <- 1 + 0.1 * tad()")), 0L)
    # the clock: not the history of delay(), nor the amount of a dose
    .c <- function(m) rxModelVars(m)$flags[["clockDep"]]
    expect_equal(.c(rxode2("d/dt(x) <- -k * x + delay(x, 1)")), 0L)
    expect_equal(.c(rxode2("d/dt(x) <- -k * x * dose0(x)")), 0L)
    expect_equal(.c(rxode2("d/dt(x) <- -k * x * tlast0(x)")), 1L)
    expect_equal(.c(rxode2("a <- t\nd/dt(x) <- -k * x * a")), 1L)
    # a linCmt() amount follows its own solution
    .m <- rxode2("cp <- linCmt(cl, v)\nd/dt(x) <- central - k * x")
    expect_equal(c(.f(.m), .c(.m)), c(1L, 1L))
  })

  test_that("ros54p takes df/dt for time and changing covariates only", {
    .tm <- rxode2("d/dt(x) <- t")
    for (.meth in c("ros54p", "gpuRos54p")) {
      .r <- suppressMessages(rxSolve(
        .tm,
        et(0, 10),
        inits = c(x = 0),
        method = .meth,
        gpuBackend = "cpu",
        atol = 1e-10,
        rtol = 1e-10
      ))
      expect_equal(tail(.r$x, 1), 50, tolerance = 1e-8, label = .meth)
    }
    .cm <- rxode2("d/dt(x) <- c1")
    .d <- data.frame(id = 1, time = c(0, 10), c1 = c(0, 10), evid = 0)
    for (.meth in c("ros54p", "gpuRos54p")) {
      .r <- suppressMessages(rxSolve(
        .cm,
        .d,
        inits = c(x = 0),
        method = .meth,
        gpuBackend = "cpu",
        covsInterpolation = "linear",
        atol = 1e-10,
        rtol = 1e-10
      ))
      expect_equal(tail(.r$x, 1), 50, tolerance = 1e-8, label = .meth)
    }
    .am <- rxode2("d/dt(x) <- -k * x")
    .r <- rxSolve(
      .am,
      et(seq(0, 10)),
      params = c(k = 0.3),
      inits = c(x = 1),
      method = "ros54p",
      atol = 1e-10,
      rtol = 1e-10
    )
    expect_equal(.r$x, exp(-0.3 * .r$time), tolerance = 1e-9)
  })

  test_that("a registered dydt forcing hook makes ros54p take df/dt and the GPU methods fall back", {
    .m <- rxode2("d/dt(x) <- 0")
    .ev <- et(amt = 0) |> et(0, 2, by = 1)
    .Call(`_rxode2_rxRegisterTestDydtForce`)
    on.exit(.Call(`_rxode2_rxRemoveTestDydtForce`), add = TRUE)
    .r <- rxSolve(.m, .ev, method = "ros54p", returnType = "data.frame")
    expect_equal(.r$x, c(0, 1, 2), tolerance = 1e-8)
    expect_error(rxSolve(.m, .ev, method = "gpuT54", gpuBackend = "cpu"), "forcing")
    expect_message(.r <- rxSolve(.m, .ev, method = "gpuT54", returnType = "data.frame"), "default method")
    expect_equal(.r$x, c(0, 1, 2), tolerance = 1e-5)
  })

  test_that("a GPU method set up without its GPU setup runs as the host counterpart", {
    ## nlmixr2est's FOCEi sets solves up from C, so R installs nothing for them;
    ## an earlier GPU solve of another model must not be used either
    .a <- rxode2("d/dt(y) <- -k * y")
    .b <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .p <- data.frame(id = 1:3, ka = c(1, 1.5, 2), cl = 3, v = 30)
    .ev <- et(amt = 300) |> et(seq(0, 24, by = 4)) |> et(id = 1:3)
    suppressMessages(rxSolve(.a, c(k = 0.2), et(0:5), inits = c(y = 1), method = "gpuT54", gpuBackend = "cpu"))
    local_mocked_bindings(.rxGpuSolveInstall = function(object, ctl, nsolve) ctl)
    for (.meth in .gpuMethods) {
      .g <- suppressMessages(rxSolve(.b, .p, .ev, method = .meth, gpuBackend = "cpu"))
      .h <- suppressMessages(rxSolve(.b, .p, .ev, method = .hostOf[[.meth]]))
      expect_equal(.g$cp, .h$cp, tolerance = 1e-12, label = .meth)
    }
  })

  test_that("a GPU solve set up from C installs its GPU setup there", {
    .b <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .p <- data.frame(id = 1:3, ka = c(1, 1.5, 2), cl = 3, v = 30)
    .ev <- et(amt = 300) |> et(seq(0, 24, by = 4)) |> et(id = 1:3)
    .refs <- lapply(.gpuMethods, function(.meth) {
      suppressMessages(rxSolve(.b, .p, .ev, method = .meth, gpuBackend = "cpu"))$cp
    })
    ## rxSolve()'s own install is skipped (as for nlmixr2est); rxSolve_()
    ## installs through .rxGpuSolveInstallC()
    .real <- .rxGpuSolveInstall
    .n <- 0L
    local_mocked_bindings(.rxGpuSolveInstall = function(object, ctl, nsolve, ...) {
      .n <<- .n + 1L
      if (.n == 1L) ctl else .real(object, ctl, nsolve, ...)
    })
    for (.i in seq_along(.gpuMethods)) {
      .n <- 0L
      .c <- suppressMessages(rxSolve(.b, .p, .ev, method = .gpuMethods[.i], gpuBackend = "cpu"))
      expect_equal(.n, 2L, label = .gpuMethods[.i])
      expect_equal(.c$cp, .refs[[.i]], tolerance = 1e-12, label = .gpuMethods[.i])
    }
  })

  test_that("a re-solve without a new setup rounds every subject at once, as SAEM's iterations do", {
    .b <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .p <- data.frame(id = 1:40, ka = seq(0.5, 2.5, length.out = 40), cl = 3, v = 30)
    .ev <- et(amt = 300) |> et(seq(0, 24, by = 4)) |> et(id = 1:40)
    invisible(.rxGpuSolveStats())
    suppressMessages(rxSolve(.b, .p, .ev, method = "gpuT54", gpuBackend = "cpu", cores = 2L))
    .first <- .rxGpuSolveStats()
    expect_equal(.first[["solves"]], 1)
    expect_equal(.first[["requests"]] / .first[["rounds"]], 40)
    ## par_solve() again on the same setup (nlmixr2est's SAEM, every iteration)
    utils::capture.output(invisible(.Call("_rxTestParSolveAfterPush", PACKAGE = "rxode2")), type = "message")
    .again <- .rxGpuSolveStats()
    expect_equal(.again[["solves"]], 1)
    expect_equal(.again[["rounds"]], .first[["rounds"]])
    expect_equal(.again[["requests"]] / .again[["rounds"]], 40)
  })

  test_that("a cmt() without d/dt() is not a device state (nlmixr2's endpoint compartment, #1757)", {
    .m <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center * (1 + emax * center / (center + 50))
      cp <- center / v
      cmt(cp)
    })
    expect_equal(rxModelVars(.m)$stateExtra, "cp")
    expect_equal(.rxGpuHostLib(.m)$neq, 2L)
    expect_match(.rxGpuModelSource(.m)$source, "#define RXG_NEQ 2\n", fixed = TRUE)
    .p <- data.frame(id = 1:40, ka = seq(0.5, 2.5, length.out = 40), cl = 3, v = 30, emax = 0.5)
    .ev <- et(amt = 300, ii = 12, addl = 2) |> et(c(0.5, 1, 2, 4, 6, 12, 24, 30, 36)) |> et(id = 1:40)
    for (.be in .backends()) {
      for (.meth in .gpuMethods) {
        .g <- .solve(.m, .ev, .meth, .be, params = .p, cores = 2L)
        .h <- suppressMessages(rxSolve(.m, .p, .ev, method = .hostOf[[.meth]]))
        expect_equal(.g$cp, .h$cp, tolerance = 1e-6, label = paste(.meth, .be))
      }
    }
  })

  test_that("a GPU solve replays from its serialized state", {
    .b <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .p <- data.frame(id = 1:3, ka = c(1, 1.5, 2), cl = 3, v = 30)
    .ev <- et(amt = 300) |> et(seq(0, 24, by = 4)) |> et(id = 1:3)
    .f <- tempfile(fileext = ".rxbin")
    on.exit(unlink(.f), add = TRUE)
    .g <- suppressMessages(rxSolve(.b, .p, .ev, method = "gpuT54", gpuBackend = "cpu"))
    suppressMessages(rxSolve(.b, .p, .ev, method = "gpuT54", gpuBackend = "cpu", serializeFile = .f))
    ## a wider setup of another solve in between must not size the replay's slots
    .ev2 <- et(amt = 300) |> et(seq(0, 24, by = 4)) |> et(id = 1:40)
    suppressMessages(rxSolve(.b, c(ka = 1, cl = 3, v = 30), .ev2, method = "gpuT54", gpuBackend = "cpu", cores = 1L))
    .r <- suppressMessages(rxSolve(.b, .f))
    ## a replay differs from the direct solve within the tolerances, as for
    ## the host methods
    expect_equal(.r$cp, .g$cp, tolerance = 1e-5)
  })

  test_that("a GPU setup armed for one method is not claimed by another", {
    .b <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .p <- data.frame(id = 1:3, ka = c(1, 1.5, 2), cl = 3, v = 30)
    .ev <- et(amt = 300) |> et(seq(0, 24, by = 4)) |> et(id = 1:3)
    .h <- suppressMessages(rxSolve(.b, .p, .ev, method = "vern76"))
    ## arm a gpuT54 setup of this model, then solve with gpuVern76 while no
    ## new setup gets installed: the solve must not run Tsitouras steps
    .ctl <- rxControl(method = "gpuT54", gpuBackend = "cpu")
    .rxGpuSolveInstall(.b, .ctl, 3L)
    local_mocked_bindings(.rxGpuSolveInstall = function(object, ctl, nsolve, ...) ctl)
    .g <- suppressMessages(rxSolve(.b, .p, .ev, method = "gpuVern76", gpuBackend = "cpu"))
    expect_equal(.g$cp, .h$cp, tolerance = 1e-12)
  })
  test_that("a large et() table's subjects size the GPU slots", {
    .ev <- et(amt = 1) |> et(1:3) |> et(id = 1:1500)
    expect_equal(.rxGpuSolveCount(NULL, .ev, rxControl()), 1500L)
    expect_equal(.rxGpuSolveCount(NULL, as.data.frame(.ev), rxControl()), 1500L)
    expect_equal(.rxGpuSolveCount(NULL, .ev, rxControl(nStud = 2000000L)), .Machine$integer.max)
  })

  ## one-compartment-plus-depot PK with saturable elimination, a bolus series,
  ## an infusion and a time-varying covariate: every subject a timeline
  .tlModel <- function() {
    rxode2({
      ka <- exp(tka + eka)
      cl <- exp(tcl + ecl) * (wt / 70)^0.75
      v <- exp(tv)
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * (1 + 0.5 * center / (center + 50)) * center
      cp <- center / v
    })
  }
  .tlData <- function(n) {
    .ev <- et(amt = 300, ii = 12, addl = 3, cmt = "depot") |>
      et(amt = 200, time = 50, rate = 100, cmt = "center") |>
      et(c(0.5, 1, 2, 4, 6, 12, 24, 30, 36, 49, 51, 52, 60, 72)) |>
      et(id = seq_len(n))
    .ev <- as.data.frame(.ev)
    .ev$wt <- 70 + 10 * sin(.ev$time / 10) + .ev$id / 10
    .ev
  }
  .tlParams <- function(n) {
    data.frame(
      id = seq_len(n),
      tka = log(1.2),
      tcl = log(3),
      tv = log(30),
      eka = 0.4 * sin(seq_len(n)),
      ecl = 0.3 * cos(seq_len(n))
    )
  }
  .tlSolve <- function(m, p, ev, method, backend, timeline, ...) {
    .old <- options(rxode2.gpuTimeline = timeline)
    on.exit(options(.old))
    invisible(.rxGpuSolveStats())
    .r <- .solve(m, ev, method, backend, params = p, returnType = "data.frame", ...)
    list(r = .r, st = .rxGpuSolveStats())
  }

  test_that("timelines (a launch per solve) give exactly the rounds' results", {
    .m <- .tlModel()
    .p <- .tlParams(60)
    .ev <- .tlData(60)
    for (.be in .backends()) {
      for (.meth in c("gpuT54", "gpuRos54p", "gpuT54+gpuRos54p")) {
        .a <- .tlSolve(.m, .p, .ev, .meth, .be, FALSE, covsInterpolation = "linear")
        .b <- .tlSolve(.m, .p, .ev, .meth, .be, TRUE, covsInterpolation = "linear")
        .lab <- paste(.be, .meth)
        expect_identical(.b$r, .a$r, label = .lab)
        expect_gt(.a$st[["rounds"]], 10)
        expect_equal(.b$st[["rounds"]], 1, label = .lab)
        expect_equal(.b$st[["requests"]], .a$st[["requests"]], label = .lab)
      }
    }
  })

  test_that("timelines split a solve whose rows do not fit one launch", {
    .m <- .tlModel()
    ## 300 subjects of about 20 records in 20 slots: more rows than 64 a slot
    .a <- .tlSolve(.m, .tlParams(300), .tlData(300), "gpuT54", "cpu", FALSE, gpuBatch = 20L)
    .b <- .tlSolve(.m, .tlParams(300), .tlData(300), "gpuT54", "cpu", TRUE, gpuBatch = 20L)
    expect_identical(.b$r, .a$r)
    expect_gt(.b$st[["rounds"]], 3)
    expect_lt(.b$st[["rounds"]], .a$st[["rounds"]])
  })

  test_that("subjects whose events depend on their states are solved in rounds", {
    .m <- .tlModel()
    .p <- .tlParams(4)
    .evs <- list(
      ss = et(amt = 300, ii = 12, ss = 1, cmt = "depot") |> et(seq(0, 24, by = 2)) |> et(id = 1:4),
      reset = et(amt = 300, cmt = "depot") |>
        et(time = 10, evid = 3) |>
        et(amt = 300, time = 12, cmt = "depot") |>
        et(seq(0, 24, by = 2)) |>
        et(id = 1:4),
      replace = et(amt = 300, cmt = "depot") |>
        et(time = 10, amt = 5, evid = 5, cmt = "center") |>
        et(seq(0, 24, by = 2)) |>
        et(id = 1:4)
    )
    for (.nm in names(.evs)) {
      .ev <- as.data.frame(.evs[[.nm]])
      .ev$wt <- 70
      .a <- .tlSolve(.m, .p, .ev, "gpuT54", "cpu", FALSE)
      .b <- .tlSolve(.m, .p, .ev, "gpuT54", "cpu", TRUE)
      expect_identical(.b$r, .a$r, label = .nm)
      expect_equal(.b$st[["rounds"]], .a$st[["rounds"]], label = .nm)
    }
  })

  test_that("models whose events or lhs values could depend on the states are not timelines", {
    .ok <- function(code) .rxGpuTimelineModelOk(rxode2(code))
    expect_true(.ok("ka = exp(tka); d/dt(a) = -ka*a; cp = a/v"))
    ## an lhs read before it is assigned keeps the previous record's value
    expect_false(.ok("d/dt(a) = -ka*a; ka = exp(tka)"))
    expect_false(.ok("if (t > 1) {ka = 1} else {ka = 2}; d/dt(a) = -ka*a"))
    expect_false(.ok("x = a; y = lag(x); d/dt(a) = -a"))
    expect_false(.ok("d/dt(a) = -k*a; f(a) = 0.5"))
    expect_false(.ok("d/dt(a) = -k*a; alag(a) = 0.5"))
    expect_false(.ok("d/dt(a) = -k*a; rate(a) = 2"))
    ## an ineligible model solves in rounds
    .m <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      alag(depot) <- 0.25
    })
    .p <- data.frame(id = 1:4, ka = 1, cl = 3, v = 30)
    .ev <- et(amt = 300, cmt = "depot") |> et(seq(0, 24, by = 2)) |> et(id = 1:4)
    .a <- .tlSolve(.m, .p, .ev, "gpuT54", "cpu", FALSE)
    .b <- .tlSolve(.m, .p, .ev, "gpuT54", "cpu", TRUE)
    expect_identical(.b$r, .a$r)
    expect_equal(.b$st[["rounds"]], .a$st[["rounds"]])
  })

  test_that("a timeline re-solve without a new setup is one launch, as SAEM's iterations do", {
    .old <- options(rxode2.gpuTimeline = TRUE)
    on.exit(options(.old))
    .b <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .p <- data.frame(id = 1:40, ka = seq(0.5, 2.5, length.out = 40), cl = 3, v = 30)
    .ev <- et(amt = 300) |> et(seq(0, 24, by = 4)) |> et(id = 1:40)
    invisible(.rxGpuSolveStats())
    .r1 <- suppressMessages(rxSolve(.b, .p, .ev, method = "gpuT54", gpuBackend = "cpu", cores = 2L))
    expect_equal(.rxGpuSolveStats()[["rounds"]], 1)
    utils::capture.output(invisible(.Call("_rxTestParSolveAfterPush", PACKAGE = "rxode2")), type = "message")
    .again <- .rxGpuSolveStats()
    expect_equal(.again[["solves"]], 1)
    expect_equal(.again[["rounds"]], 1)
  })

  test_that("single-precision OpenCL solves in rounds", {
    skip_if(!("opencl" %in% .backends()), "no OpenCL device with double precision")
    .old <- options(rxode2.gpuTimeline = TRUE)
    on.exit(options(.old))
    expect_false(.rxGpuTimelineOn(.tlModel(), "opencl", "float"))
    expect_true(.rxGpuTimelineOn(.tlModel(), "opencl", "double"))
  })

  test_that("timelines are opt-in", {
    .old <- options(rxode2.gpuTimeline = NULL)
    on.exit(options(.old))
    expect_false(.rxGpuTimelineOn(.tlModel(), "opencl", "double"))
    expect_false(.rxGpuTimelineOn(.tlModel(), "cpu", "double"))
  })

  test_that("the timeline memory estimate counts nSub's subjects", {
    .m <- .tlModel()
    .ctl <- rxControl(method = "gpuT54", gpuBackend = "cpu", gpuBatch = 100L, cores = 2L)
    .old <- options(rxode2.gpuTimeline = TRUE)
    on.exit(options(.old))
    .a <- rxMemoryEstimate(.tlData(100), model = .m, control = .ctl)
    .one <- .tlData(1)
    .b <- rxMemoryEstimate(
      .one,
      model = .m,
      control = rxControl(method = "gpuT54", gpuBackend = "cpu", gpuBatch = 100L, cores = 2L, nSub = 100L)
    )
    expect_equal(as.numeric(.b$gpuTimeline), as.numeric(.a$gpuTimeline))
    expect_equal(as.numeric(.b$gpuHostWork), as.numeric(.a$gpuHostWork))
  })

  test_that("the memory estimate counts the timeline rows", {
    .m <- .tlModel()
    .ev <- .tlData(200)
    .ctl <- rxControl(method = "gpuT54", gpuBackend = "cpu", gpuBatch = 100L, cores = 2L)
    .off <- local({
      .old <- options(rxode2.gpuTimeline = FALSE)
      on.exit(options(.old))
      rxMemoryEstimate(.ev, model = .m, control = .ctl)
    })
    .on <- local({
      .old <- options(rxode2.gpuTimeline = TRUE)
      on.exit(options(.old))
      rxMemoryEstimate(.ev, model = .m, control = .ctl)
    })
    expect_equal(as.numeric(.off$gpuTimeline), 0)
    expect_gt(as.numeric(.on$gpuTimeline), 0)
    expect_gt(as.numeric(.on$total), as.numeric(.off$total))
  })
})
