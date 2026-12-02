rxTest({
  .methods <- c("rkt54", "vern76", "ros54p")

  ## the first OpenCL device with double precision (Mesa's rusticl fp64 is
  ## not accurate enough to compare with)
  .oclDouble <- function() {
    for (.pl in tryCatch(OpenCL::oclPlatforms(), error = function(e) list())) {
      for (.d in tryCatch(OpenCL::oclDevices(.pl), error = function(e) list())) {
        .i <- OpenCL::oclInfo(.d)
        if (any(grepl("cl_khr_fp64", .i$exts, fixed = TRUE)) && !grepl("radeonsi|rusticl", .i$name)) {
          return(.d)
        }
      }
    }
    NULL
  }

  .lorenz <- function() {
    rxode2({
      d/dt(x) <- s * (y - x)
      d/dt(y) <- x * (r - z) - y
      d/dt(z) <- x * y - b * z
    })
  }

  ## parameters in the model's order
  .par <- function(m, ...) {
    .v <- c(...)
    unname(.v[rxModelVars(m)$params])
  }

  test_that("the device integrators solve exponential decay", {
    .m <- rxode2({
      d/dt(y) <- -k * y
    })
    .lib <- .rxGpuHostLib(.m)
    for (.meth in .methods) {
      .r <- .rxGpuHostIntegrate(.lib, .meth, 0, 10, 1, 0.5, atol = 1e-12, rtol = 1e-12)
      expect_equal(.r$istate, 2L, label = .meth)
      expect_equal(.r$y, exp(-5), tolerance = 1e-10, label = .meth)
      expect_gt(.r$h, 0)
      ## backwards in time
      .r <- .rxGpuHostIntegrate(.lib, .meth, 10, 0, exp(-5), 0.5, atol = 1e-14, rtol = 1e-12)
      expect_equal(.r$y, 1, tolerance = 1e-9, label = .meth)
    }
  })

  test_that("the device integrators converge at their order", {
    ## non-autonomous, so ros54p's df/dt term is exercised: y = exp(sin(t))
    .m <- rxode2({
      d/dt(y) <- cos(t) * y
    })
    .lib <- .rxGpuHostLib(.m)
    .order <- c(rkt54 = 5, vern76 = 7, ros54p = 5)
    for (.meth in .methods) {
      ## fixed steps: hmax caps the step and loose tolerances accept each one
      .err <- vapply(
        c(0.2, 0.1),
        function(.h) {
          .r <- .rxGpuHostIntegrate(.lib, .meth, 0, 2, 1, numeric(0), h = .h, hmax = .h, atol = 1e10, rtol = 1e10)
          abs(.r$y - exp(sin(2)))
        },
        numeric(1)
      )
      .p <- log2(.err[1] / .err[2])
      expect_gt(.p, .order[.meth] - 0.6, label = .meth)
      expect_lt(.p, .order[.meth] + 1.2, label = .meth)
    }
  })

  test_that("the device integrators match dop853 on the Lorenz system", {
    .m <- rxode2({
      d/dt(x) <- s * (y - x)
      d/dt(y) <- x * (r - z) - y
      d/dt(z) <- x * y - b * z
    })
    .p <- c(s = 10, r = 28, b = 8 / 3)
    .ref <- rxSolve(.m, .p, et(c(0, 1)), inits = c(x = 1, y = 0, z = 0), method = "dop853", atol = 1e-13, rtol = 1e-13)
    .ref <- unlist(.ref[2, c("x", "y", "z")])
    .lib <- .rxGpuHostLib(.m)
    for (.meth in .methods) {
      .r <- .rxGpuHostIntegrate(.lib, .meth, 0, 1, c(1, 0, 0), .par(.m, .p), atol = 1e-11, rtol = 1e-11)
      expect_equal(.r$istate, 2L, label = .meth)
      expect_equal(.r$y, unname(.ref), tolerance = 1e-8, label = .meth)
    }
  })

  test_that("ros54p solves the stiff Robertson problem", {
    .m <- rxode2({
      d/dt(y1) <- -0.04 * y1 + 1e4 * y2 * y3
      d/dt(y2) <- 0.04 * y1 - 1e4 * y2 * y3 - 3e7 * y2^2
      d/dt(y3) <- 3e7 * y2^2
    })
    .ref <- rxSolve(
      .m,
      et(c(0, 40, 1e5)),
      inits = c(y1 = 1, y2 = 0, y3 = 0),
      method = "liblsoda",
      atol = 1e-14,
      rtol = 1e-12
    )
    .lib <- .rxGpuHostLib(.m)
    .y <- c(1, 0, 0)
    .h <- 0
    for (.i in 2:3) {
      .r <- .rxGpuHostIntegrate(
        .lib,
        "ros54p",
        .ref$time[.i - 1],
        .ref$time[.i],
        .y,
        numeric(0),
        h = .h,
        atol = 1e-12,
        rtol = 1e-9
      )
      expect_equal(.r$istate, 2L)
      expect_equal(.r$y, unname(unlist(.ref[.i, c("y1", "y2", "y3")])), tolerance = 1e-6)
      .y <- .r$y
      ## the step size carries to the next interval
      .h <- .r$h
    }
    expect_lt(.r$cnt[["step"]], 1000)
    ## an explicit method runs out of steps on it
    .r <- .rxGpuHostIntegrate(.lib, "rkt54", 0, 1e5, c(1, 0, 0), numeric(0), atol = 1e-10, rtol = 1e-8, mxstep = 2000L)
    expect_equal(.r$istate, -1L)
    expect_equal(.r$cnt[["step"]], 2000L)
  })

  test_that("the AutoSwitch composites switch to ros54p only when stiff", {
    .rob <- rxode2({
      d/dt(y1) <- -0.04 * y1 + 1e4 * y2 * y3
      d/dt(y2) <- 0.04 * y1 - 1e4 * y2 * y3 - 3e7 * y2^2
      d/dt(y3) <- 3e7 * y2^2
    })
    .tm <- c(0, 10^seq(-4, 5, by = 0.5))
    .ref <- rxSolve(.rob, et(.tm), inits = c(y1 = 1, y2 = 0, y3 = 0), method = "liblsoda", atol = 1e-14, rtol = 1e-12)
    .ref <- as.matrix(.ref[, c("y1", "y2", "y3")])
    .lib <- .rxGpuHostLib(.rob)
    for (.meth in c("rkt54+ros54p", "vern76+ros54p")) {
      .r <- .rxGpuHostSolve(.lib, .meth, .tm, c(1, 0, 0), numeric(0), atol = 1e-12, rtol = 1e-9)
      expect_equal(.r$istate, 2L, label = .meth)
      expect_equal(.r$y, unname(.ref), tolerance = 1e-6, label = .meth)
      expect_gt(.r$stiffIntervals, 0L)
    }
    ## vern76 reports stiffness early enough to stay on ros54p
    .r <- .rxGpuHostSolve(.lib, "vern76+ros54p", .tm, c(1, 0, 0), numeric(0), atol = 1e-12, rtol = 1e-9)
    expect_gt(.r$stiffEnd, 0L)
    ## starting on the stiff method
    .r <- .rxGpuHostSolve(
      .lib,
      "rkt54+ros54p",
      .tm,
      c(1, 0, 0),
      numeric(0),
      atol = 1e-12,
      rtol = 1e-9,
      autoSwitchStiffFirst = TRUE,
      autoSwitchMaxNonstiff = 100L
    )
    expect_equal(.r$y, unname(.ref), tolerance = 1e-6)
    expect_equal(.r$stiffIntervals, length(.tm) - 1L)
    expect_equal(.r$cnt[["lu"]], .r$cnt[["step"]])
    .m <- .lorenz()
    .p <- .par(.m, c(s = 10, r = 28, b = 8 / 3))
    .tm <- seq(0, 2, by = 0.1)
    .lib <- .rxGpuHostLib(.m)
    .ref <- .rxGpuHostSolve(.lib, "vern76", .tm, c(1, 0, 0), .p, atol = 1e-12, rtol = 1e-12)
    for (.meth in c("rkt54+ros54p", "vern76+ros54p")) {
      .r <- .rxGpuHostSolve(.lib, .meth, .tm, c(1, 0, 0), .p, atol = 1e-12, rtol = 1e-12)
      expect_equal(.r$stiffIntervals, 0L, label = .meth)
      expect_equal(.r$y, .ref$y, tolerance = 1e-8, label = .meth)
    }
  })

  test_that("ros54p uses the model's analytic df()/dy() Jacobian", {
    .ode <- "
      d/dt(y1) = -a*y1 + b*y2*y2
      d/dt(y2) = a*y1 - b*y2*y2 - c*y2
    "
    .gen <- rxode2(.ode)
    .an <- rxode2(paste(.ode, "
      df(y1)/dy(y1) = -a
      df(y1)/dy(y2) = 2*b*y2
      df(y2)/dy(y1) = a
      df(y2)/dy(y2) = -2*b*y2 - c
    "))
    ## without df()/dy() lines the Jacobian is generated symbolically, as
    ## for every Rosenbrock method; never by finite differences
    expect_false(.rxGpuHasJac(.gen))
    expect_true(.rxGpuHasJac(.rxGpuJacModel(.gen)))
    expect_identical(.rxGpuJacModel(.an), .an)
    .lg <- .rxGpuHostLib(.gen)
    .la <- .rxGpuHostLib(.an)
    expect_true(.lg$hasJac)
    expect_true(.la$hasJac)
    .p <- c(a = 50, b = 3, c = 0.5)
    .rg <- .rxGpuHostIntegrate(.lg, "ros54p", 0, 5, c(1, 0), .par(.gen, .p), atol = 1e-12, rtol = 1e-10)
    .ra <- .rxGpuHostIntegrate(.la, "ros54p", 0, 5, c(1, 0), .par(.an, .p), atol = 1e-12, rtol = 1e-10)
    expect_equal(.ra$y, .rg$y, tolerance = 1e-12)
    expect_equal(.ra$cnt, .rg$cnt)
    ## an autonomous model: 8 derivative evaluations a step (no df/dt)
    expect_lt(.rg$cnt[["fev"]], 8 * .rg$cnt[["step"]] + 4)
    ## a model reading time also evaluates df/dt
    .mt <- rxode2({
      d/dt(y1) <- -a * y1 + sin(t)
    })
    .lt <- .rxGpuHostLib(.mt)
    .rt <- .rxGpuHostIntegrate(.lt, "ros54p", 0, 5, 1, .par(.mt, c(a = 3)), atol = 1e-12, rtol = 1e-10)
    expect_gte(.rt$cnt[["fev"]], 9 * .rt$cnt[["step"]])
    .ex <- (exp(-15) * (1 + 1 / 10) + (3 * sin(5) - cos(5)) / 10)
    expect_equal(.rt$y, .ex, tolerance = 1e-8)
  })

  test_that("the device integrators see infusions, off compartments and covariates", {
    .m <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - kel * central + wt
    })
    .lib <- .rxGpuHostLib(.m)
    .p0 <- .par(.m, c(ka = 1, kel = 0.2, wt = 2))
    .p1 <- .par(.m, c(ka = 1, kel = 0.2, wt = 4))
    for (.meth in .methods) {
      ## depot off: no flow out of it
      .r <- .rxGpuHostIntegrate(.lib, .meth, 0, 3, c(5, 0), .p0, on = c(0L, 1L), atol = 1e-12, rtol = 1e-12)
      expect_equal(.r$y[1], 5, label = .meth)
      ## infusion of 1/time into the empty central compartment, wt = 0 via kel only
      .r <- .rxGpuHostIntegrate(
        .lib,
        .meth,
        0,
        3,
        c(0, 0),
        .par(.m, c(ka = 1, kel = 0.2, wt = 0)),
        ir = c(0, 1),
        atol = 1e-12,
        rtol = 1e-12
      )
      expect_equal(.r$y[2], (1 - exp(-0.2 * 3)) / 0.2, tolerance = 1e-9, label = .meth)
      ## a linearly interpolated covariate: d/dt(central) = wt(t) with ka = kel = 0
      .q0 <- .par(.m, c(ka = 0, kel = 0, wt = 2))
      .q1 <- .par(.m, c(ka = 0, kel = 0, wt = 4))
      .r <- .rxGpuHostIntegrate(.lib, .meth, 0, 2, c(0, 0), .q0, .q1, covType = 1L, atol = 1e-12, rtol = 1e-12)
      expect_equal(.r$y[2], 6, tolerance = 1e-10, label = .meth)
    }
  })

  test_that("ros54p solves systems whose iteration matrix pivots", {
    ## W = I/(h gamma) - J pivots in its second column after the first
    ## column's multiplier is stored, the case the LU solve must order right
    .m <- rxode2({
      d/dt(a) <- -a
      d/dt(b) <- -a - b
      d/dt(c) <- -1e5 * b - c
    })
    .tm <- c(0, 0.5, 2)
    .ex <- function(t) {
      .a <- exp(-t)
      .b <- -t * exp(-t)
      c(.a, .b, 1e5 * t^2 / 2 * exp(-t))
    }
    .lib <- .rxGpuHostLib(.m)
    .r <- .rxGpuHostSolve(.lib, "ros54p", .tm, c(1, 0, 0), numeric(0), atol = 1e-10, rtol = 1e-10)
    expect_equal(.r$istate, 2L)
    expect_equal(.r$y, rbind(.ex(0), .ex(0.5), .ex(2)), tolerance = 1e-8)
    ## the LU itself: W = I/hg - J = [[2,0,0],[1,0,1],[0,1,0]] (hg = Inf)
    ## pivots rows 2 and 3 after storing row 2's multiplier
    .lu <- function(J, b) {
      .r <- .C(
        getNativeSymbolInfo("rxg_host_lu", .lib$dll),
        as.double(t(J)),
        Inf,
        b = as.double(b),
        ok = 0L,
        NAOK = TRUE
      )
      .r$b
    }
    .W <- rbind(c(2, 0, 0), c(1, 0, 1), c(0, 1, 0))
    expect_equal(.lu(-.W, c(2, 1, 0)), c(1, 0, 0))
    set.seed(9)
    .J <- matrix(rnorm(9), 3)
    .b <- rnorm(3)
    expect_equal(.lu(.J, .b), solve(-.J, .b))
  })

  test_that("the AutoSwitch composites see stiffness on the last step of an interval", {
    ## one rkt54 step per output interval (a state negligible next to atol is
    ## always accepted), each beyond its stability limit: h * 1e4 = 3.4
    .m <- rxode2({
      d/dt(y) <- -1e4 * y
    })
    .lib <- .rxGpuHostLib(.m)
    .tm <- seq(0, 0.1, by = 3.4e-4)
    ## (one stiff report makes the subject persistently stiff)
    .r <- .rxGpuHostSolve(
      .lib,
      "rkt54+ros54p",
      .tm,
      1e-8,
      numeric(0),
      h = 3.4e-4,
      atol = 1e-4,
      rtol = 1e-4,
      autoSwitchMaxStiff = 1L
    )
    expect_equal(.r$istate, 2L)
    expect_gt(.r$stiffIntervals, 0L)
    ## a composite started on ros54p counts that interval as stiff
    .r <- .rxGpuHostSolve(
      .lib,
      "rkt54+ros54p",
      c(0, 0.1),
      1,
      numeric(0),
      autoSwitchStiffFirst = TRUE,
      autoSwitchMaxNonstiff = 1L,
      autoSwitchSwitchMax = 1L
    )
    expect_equal(.r$stiffEnd, 1L)
  })

  test_that("step size limits and starting steps are honored", {
    .m <- rxode2({
      d/dt(y) <- 1
    })
    .lib <- .rxGpuHostLib(.m)
    ## hmin is a floor, not a failure before the first step
    .r <- .rxGpuHostIntegrate(.lib, "rkt54", 0, 1, 0, numeric(0), hmin = 0.1)
    expect_equal(.r$istate, 2L)
    expect_equal(.r$y, 1)
    ## the composites start from the given step
    for (.meth in c("rkt54+ros54p", "vern76+ros54p")) {
      .r <- .rxGpuHostIntegrate(.lib, .meth, 0, 1, 0, numeric(0), h = 1, mxstep = 1L)
      expect_equal(.r$istate, 2L, label = .meth)
      expect_equal(.r$y, 1, label = .meth)
    }
    ## a step that overflows is never accepted
    .m <- rxode2({
      d/dt(y) <- 1e307
    })
    .lib <- .rxGpuHostLib(.m)
    .r <- .rxGpuHostIntegrate(.lib, "rkt54", 0, 1, 1.7e308, numeric(0), h = 1, mxstep = 50L)
    expect_lt(.r$istate, 0L)
    expect_true(all(is.finite(.r$y)))
  })

  test_that("the device integrators report bad input", {
    .m <- rxode2({
      d/dt(y) <- -k * y
    })
    .lib <- .rxGpuHostLib(.m)
    expect_error(.rxGpuHostIntegrate(.lib, "tsit5", 0, 1, 1, 1))
    ## a minimum step larger than the integrator can take
    .r <- .rxGpuHostIntegrate(.lib, "rkt54", 0, 10, 1, 50, hmin = 1, atol = 1e-12, rtol = 1e-12)
    expect_equal(.r$istate, -2L)
    ## nothing to do
    .r <- .rxGpuHostIntegrate(.lib, "vern76", 1, 1, 3, 1)
    expect_equal(.r$istate, 2L)
    expect_equal(.r$y, 3)
  })

  test_that("the device integrators solve delay differential equations", {
    ## a delayed state, a state delay() does not read, and a second delay
    .m <- rxode2({
      d/dt(x) <- -k * delay(x, tau) + 0.1 * w
      d/dt(w) <- -0.5 * w
      d/dt(v) <- delay(x, 2 * tau) - v
    })
    .p <- c(k = 1.2, tau = 0.7)
    .tm <- seq(0, 8, by = 0.25)
    .ref <- rxSolve(.m, .p, et(.tm), inits = c(x = 1, w = 2, v = 0), method = "dop853", atol = 1e-12, rtol = 1e-12)
    .ref <- unname(as.matrix(.ref[, c("x", "w", "v")]))
    .lib <- .rxGpuHostLib(.m)
    for (.meth in names(.rxGpuMethods)) {
      .r <- .rxGpuHostSolve(.lib, .meth, .tm, c(1, 2, 0), .par(.m, .p), atol = 1e-10, rtol = 1e-10)
      expect_equal(.r$istate, 2L, label = .meth)
      expect_equal(.r$y, .ref, tolerance = 1e-7, label = .meth)
      expect_gt(.r$histN, 0L)
    }
    ## a full history is reported
    .r <- .rxGpuHostSolve(.lib, "rkt54", .tm, c(1, 2, 0), .par(.m, .p), atol = 1e-10, rtol = 1e-10, histCap = 5L)
    expect_equal(.r$istate, -5L)
    expect_equal(.r$histN, 5L)
  })

  test_that("delay() edge cases", {
    ## a delay that shrinks within a step: x' = 1 + x(t - (1 - 0.9 t))
    .m <- rxode2({
      d/dt(x) <- 1 + delay(x, 1 - 0.9 * t)
    })
    .ref <- rxSolve(.m, et(c(0, 1)), inits = c(x = 0), method = "dop853", atol = 1e-12, rtol = 1e-12)
    .lib <- .rxGpuHostLib(.m)
    for (.meth in names(.rxGpuMethods)) {
      .r <- .rxGpuHostIntegrate(.lib, .meth, 0, 1, 0, numeric(0), h = 1, atol = 1e-10, rtol = 1e-10)
      expect_equal(.r$istate, 2L, label = .meth)
      expect_equal(.r$y, .ref$x[2], tolerance = 1e-6, label = .meth)
    }
    ## starting at a negative time: x(-2) = 1, x(0) = -1/2 by the method of steps
    .m <- rxode2({
      d/dt(x) <- -delay(x, 1)
    })
    .lib <- .rxGpuHostLib(.m)
    for (.meth in names(.rxGpuMethods)) {
      .r <- .rxGpuHostIntegrate(.lib, .meth, -2, 0, 1, numeric(0), h = 1, atol = 1e-10, rtol = 1e-10, mxstep = 1000L)
      expect_equal(.r$istate, 2L, label = .meth)
      expect_equal(.r$y, -0.5, tolerance = 1e-9, label = .meth)
    }
    ## standalone evaluation has no history: delay() is the state passed
    expect_equal(.rxGpuHostEval(.lib, 0, 3, numeric(0)), -3)
    ## a composite restarting after a failed probe (out of steps, stiffness
    ## not reported) drops the probe's history
    .m <- rxode2({
      d/dt(x) <- -delay(x, 0.2)
      d/dt(s) <- -1e4 * (s - x)
    })
    .tm <- seq(0, 3, by = 0.5)
    .ref <- rxSolve(.m, et(.tm), inits = c(x = 1, s = 1), method = "dop853", atol = 1e-12, rtol = 1e-12)
    .lib <- .rxGpuHostLib(.m)
    .r <- .rxGpuHostSolve(
      .lib,
      "rkt54+ros54p",
      .tm,
      c(1, 1),
      numeric(0),
      atol = 1e-10,
      rtol = 1e-10,
      mxstep = 200L,
      autoSwitchNonstifftol = 1
    )
    expect_equal(.r$istate, 2L)
    expect_gt(.r$stiffIntervals, 0L)
    expect_lt(.r$histN, .r$cnt[["accept"]])
    expect_equal(.r$y, unname(as.matrix(.ref[, c("x", "s")])), tolerance = 1e-7)
  })

  test_that("the host helpers check their input", {
    .m <- .lorenz()
    .lib <- .rxGpuHostLib(.m)
    .p <- .par(.m, c(s = 10, r = 28, b = 8 / 3))
    expect_error(.rxGpuHostSolve(.lib, "rkt54", c(0, 1), c(1, 0, 0), .p, on = 1L))
    expect_error(.rxGpuHostSolve(.lib, "rkt54", numeric(0), c(1, 0, 0), .p))
  })

  ## kernel integrating one subject per work-item
  ## (delay models get a history buffer of 2000 steps per work-item)
  .kernel <- function(method, delay = FALSE) {
    c(
      ## by name, so the history degree sees the method (rxg_model.h)
      sprintf(
        "#define RXG_METHOD %s",
        c(
          rkt54 = "RXG_RKT54",
          vern76 = "RXG_VERN76",
          ros54p = "RXG_ROS54P",
          "rkt54+ros54p" = "RXG_RKT54_ROS54P",
          "vern76+ros54p" = "RXG_VERN76_ROS54P"
        )[[method]]
      ),
      "#include \"rxode2gpu/rxg_stepper.h\"",
      "__kernel void rxg_int(__global double *out, const unsigned int n,",
      "                      __global const double *y0, __global const double *p, const double t1",
      if (delay) "                      , __global double *hrec" else "",
      "                      ) {",
      "  size_t i = get_global_id(0);",
      "  if (i*RXG_NEQ >= n) return;",
      "  double y[RXG_NEQ1];",
      "  rxg_ctx c;",
      "  rxg_opt o;",
      "  rxg_auto a;",
      "  int cnt[RXG_NCNT] = {0, 0, 0, 0, 0, 0};",
      "  for (int j = 0; j < RXG_NEQ; j++) {",
      "    y[j] = y0[i*RXG_NEQ + j]; c.ir[j] = 0.0; c.on[j] = 1;",
      "    o.atol[j] = 1e-10; o.rtol[j] = 1e-10;",
      "  }",
      "  for (int j = 0; j < RXG_NPAR; j++) { c.p0[j] = c.p1[j] = p[i*RXG_NPAR + j]; }",
      "  for (int j = 0; j < RXG_NLHS1; j++) { c.pl[j] = 0.0; }",
      "  c.t0 = 0.0; c.t1 = t1; c.curShift = 0.0; c.tpk = 0.0; c.covType = 0; c.nonmem = 0;",
      "  c.lambda = 1.0; c.yj = 2.0; c.logitHi = 1.0; c.logitLow = 0.0; rxg_preOff(&c);",
      "  o.hmin = 0.0; o.hmax = 0.0; o.mxstep = 100000;",
      "  o.nonstifftol = 0.9; o.stifftol = 0.9; o.maxStiff = 10; o.maxNonstiff = 3; o.switchMax = 5;",
      "  rxg_autoInit(&a, &o, 0);",
      if (delay) "  rxg_hist hs; rxg_histInit(&hs, hrec + i*2000*RXG_HREC, 2000, 0.0, y); c.hist = &hs;" else "",
      "  double h = 0.0;",
      "  int st = rxg_solve(RXG_METHOD, 0.0, t1, y, &h, &c, &o, &a, cnt);",
      "  for (int j = 0; j < RXG_NEQ; j++) out[i*RXG_NEQ + j] = (st == RXG_SUCCESS) ? y[j] : NAN;",
      "}"
    )
  }

  test_that("the device integrators run on an OpenCL device", {
    skip_on_cran()
    skip_if_not_installed("OpenCL")
    .dev <- .oclDouble()
    skip_if(is.null(.dev), "no OpenCL device with double precision")
    .m <- .lorenz()
    .lib <- .rxGpuHostLib(.m)
    .ctx <- OpenCL::oclContext(.dev, precision = "double")
    set.seed(3)
    .n <- 32
    .y <- as.vector(rbind(runif(.n, -1, 1), runif(.n, -1, 1), runif(.n, 0, 2)))
    .pm <- matrix(rep(.par(.m, c(s = 10, r = 28, b = 8 / 3)), .n), 3)
    .pm[rxModelVars(.m)$params == "r", ] <- runif(.n, 10, 30)
    for (.meth in c(.methods, "vern76+ros54p")) {
      .ker <- OpenCL::oclSimpleKernel(
        .ctx,
        "rxg_int",
        .rxGpuProgramSource(.rxGpuMethodModel(.m, .meth), extra = .kernel(.meth)),
        "double"
      )
      .out <- as.numeric(OpenCL::oclRun(
        .ker,
        .n * 3,
        OpenCL::as.clBuffer(.y, .ctx),
        OpenCL::as.clBuffer(as.vector(.pm), .ctx),
        0.5
      ))
      .host <- unlist(lapply(seq_len(.n), function(.i) {
        .rxGpuHostIntegrate(.lib, .meth, 0, 0.5, .y[(.i - 1) * 3 + 1:3], .pm[, .i], atol = 1e-10, rtol = 1e-10)$y
      }))
      expect_equal(.out, .host, tolerance = 1e-8, label = .meth)
    }
  })

  .dde <- function() {
    rxode2({
      d/dt(x) <- -k * delay(x, tau) + 0.1 * w
      d/dt(w) <- -0.5 * w
      d/dt(v) <- delay(x, 2 * tau) - v
    })
  }

  test_that("delay models run on an OpenCL device", {
    skip_on_cran()
    skip_if_not_installed("OpenCL")
    .dev <- .oclDouble()
    skip_if(is.null(.dev), "no OpenCL device with double precision")
    .m <- .dde()
    .lib <- .rxGpuHostLib(.m)
    .ctx <- OpenCL::oclContext(.dev, precision = "double")
    set.seed(5)
    .n <- 16
    .y <- as.vector(rbind(runif(.n, 0.5, 2), runif(.n, 0, 2), rep(0, .n)))
    .pm <- rbind(runif(.n, 0.5, 2), runif(.n, 0.3, 1))[match(rxModelVars(.m)$params, c("k", "tau")), ]
    for (.meth in c(.methods, "vern76+ros54p")) {
      .src <- .rxGpuProgramSource(.rxGpuMethodModel(.m, .meth), extra = .kernel(.meth, delay = TRUE))
      .ker <- OpenCL::oclSimpleKernel(.ctx, "rxg_int", .src, "double")
      .rec <- OpenCL::clBuffer(.ctx, .n * 2000 * 64, "double")
      .out <- as.numeric(OpenCL::oclRun(
        .ker,
        .n * 3,
        OpenCL::as.clBuffer(.y, .ctx),
        OpenCL::as.clBuffer(as.vector(.pm), .ctx),
        4,
        .rec
      ))
      .host <- unlist(lapply(seq_len(.n), function(.i) {
        .rxGpuHostIntegrate(.lib, .meth, 0, 4, .y[(.i - 1) * 3 + 1:3], .pm[, .i], atol = 1e-10, rtol = 1e-10)$y
      }))
      expect_equal(.out, .host, tolerance = 1e-8, label = .meth)
    }
  })

  test_that("the device integrators are valid OpenCL C", {
    skip_on_cran()
    .clang <- Sys.which("clang")
    skip_if(!nzchar(.clang), "clang is not available")
    .m <- .lorenz()
    .f <- tempfile(fileext = ".cl")
    on.exit(unlink(.f))
    .clang1 <- function(.float) {
      suppressWarnings(system2(
        .clang,
        c(
          "-x",
          "cl",
          "-cl-std=CL1.2",
          "-Xclang",
          "-finclude-default-header",
          if (.float) "-cl-single-precision-constant",
          "-fsyntax-only",
          .f
        ),
        stdout = TRUE,
        stderr = TRUE
      ))
    }
    .md <- .dde()
    for (.meth in c(.methods, "rkt54+ros54p")) {
      for (.float in c(FALSE, TRUE)) {
        writeLines(.rxGpuProgramSource(.rxGpuMethodModel(.m, .meth), float = .float, extra = .kernel(.meth)), .f)
        .out <- .clang1(.float)
        expect_null(attr(.out, "status"), info = paste(c(.meth, .out), collapse = "\n"))
        writeLines(
          .rxGpuProgramSource(.rxGpuMethodModel(.md, .meth), float = .float, extra = .kernel(.meth, delay = TRUE)),
          .f
        )
        .out <- .clang1(.float)
        expect_null(attr(.out, "status"), info = paste(c(.meth, .out), collapse = "\n"))
      }
    }
  })
})
