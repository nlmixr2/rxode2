rxTest({
  ## The on/off battery of #1879 (options(rxode2.hoistPar)), ported to the
  ## subject-level values (#1726): results must be bitwise the same with and
  ## without them, except where gcc fuses multiply-adds across statements
  ## (Linux aarch64)
  .scFma <- Sys.info()[["sysname"]] == "Linux" &&
    grepl("^(aarch64|arm64)", Sys.info()[["machine"]])
  .scBothM <- function(mod) {
    if (is.function(mod)) {
      mod <- deparse(body(mod))
      mod <- paste(mod[-c(1, length(mod))], collapse = "\n")
    }
    list(
      on = withr::with_options(list(rxode2.subjConst = TRUE), rxode2(mod)),
      off = withr::with_options(list(rxode2.subjConst = FALSE), rxode2(mod))
    )
  }
  .scSame <- function(m, ...) {
    set.seed(1)
    .a <- rxSolve(m$on, ..., returnType = "data.frame")
    set.seed(1)
    .b <- rxSolve(m$off, ..., returnType = "data.frame")
    if (.scFma) {
      expect_equal(.a, .b, tolerance = 1e-12)
    } else {
      expect_identical(.a, .b)
    }
  }

  .warf <- function() {
    ka <- exp(tka + eta.ka)
    cl <- exp(tcl + eta.cl) * (WT / 70)^wtcl
    v <- exp(tv) * (WT / 70)
    if (WT > 60) {
      kk <- cl * 2
    } else {
      kk <- cl
    }
    d / dt(depot) <- -ka * depot
    d / dt(center) <- ka * depot - kk / v * center - exp(tq + eta.ka) * center * sqrt(WT)
    cp <- center / v
  }
  .th <- c(tka = 0.4, tcl = -2, tv = 2, tq = -1.5, wtcl = 0.75)
  .ns <- 6
  .ip <- data.frame(
    id = seq_len(.ns),
    eta.ka = seq(-0.3, 0.3, length.out = .ns),
    eta.cl = seq(0.2, -0.2, length.out = .ns)
  )
  .dc <- do.call(
    rbind,
    lapply(seq_len(.ns), function(i) {
      rbind(
        data.frame(id = i, time = 0, amt = 100, evid = 1, cmt = 1, WT = 50 + 4 * i),
        data.frame(id = i, time = c(0.5, 1, 2, 4, 8, 12, 24), amt = 0, evid = 0, cmt = 2, WT = 50 + 4 * i)
      )
    })
  )
  .dv <- .dc
  .dv$WT <- .dv$WT + .dv$time / 3

  test_that("the battery's model caches its subject-level lines (#1726)", {
    .m <- .scBothM(.warf)
    expect_true(any(grepl("_rxScGet", readLines(rxC(.m$on)), fixed = TRUE)))
    expect_false(any(grepl("_rxScGet", readLines(rxC(.m$off)), fixed = TRUE)))
  })

  test_that("constant and time-varying covariates solve bitwise the same (#1726)", {
    .m <- .scBothM(.warf)
    for (.meth in c("liblsoda", "lsoda", "dop853")) {
      .scSame(.m, .th, .dc, iCov = .ip, method = .meth)
      for (.ci in c("linear", "locf", "nocb", "midpoint")) {
        .scSame(.m, .th, .dv, iCov = .ip, method = .meth, covsInterpolation = .ci)
      }
    }
    .scSame(.m, .th, .dv, iCov = .ip, covsInterpolation = "linear", cores = 2)
    .scSame(.m, .th, .dv, iCov = .ip, covsInterpolation = "locf", cores = 2)
  })

  test_that("events, steady state, linCmt() and sensitivities (#1726)", {
    .m <- .scBothM(function() {
      ka <- exp(tka)
      cl <- exp(tcl) * (WT / 70)^0.75
      v <- exp(tv)
      alag(depot) <- exp(tlag)
      f(depot) <- 1 / (1 + exp(-tf))
      d / dt(depot) <- -ka * depot
      d / dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .p <- c(tka = 0.1, tcl = 0.2, tv = 1, tlag = -1, tf = 1)
    .e <- et(amt = 100, cmt = 1, ii = 12, ss = 1) |>
      et(amt = 50, cmt = 2, rate = 10, time = 30) |>
      et(seq(0, 72, by = 3))
    .e$WT <- 65
    .scSame(.m, .p, .e)
    .scSame(.m, .p, .e, method = "dop853")
    .lc <- .scBothM(function() {
      ka <- exp(tka)
      cl <- exp(tcl) * (WT / 70)^0.75
      v <- exp(tv)
      cp <- linCmt()
      d / dt(eff) <- exp(tkin) - exp(tkout) * (1 + cp) * eff
    })
    .scSame(.lc, c(tka = 0.1, tcl = 0.2, tv = 1, tkin = 0, tkout = -1), .dv, covsInterpolation = "locf")
    # written by linCmt() first: the parameter-only rewrite stays after it
    .lw <- .scBothM(function() {
      ka <- exp(tka)
      cl <- exp(tcl)
      v <- exp(tv)
      w <- linCmt()
      w <- exp(tq) * 2
      d / dt(eff) <- -exp(tq) * eff
    })
    .scSame(.lw, c(tka = 0.1, tcl = 0.2, tv = 1, tq = -1), .dc)
    .s <- .scBothM(rxNorm(rxode2(
      {
        ka <- exp(tka)
        cl <- exp(tcl) * (WT / 70)^wtcl
        v <- exp(tv)
        d / dt(depot) <- -ka * depot
        d / dt(center) <- ka * depot - cl / v * center
        cp <- center / v
      },
      calcSens = TRUE
    )))
    .scSame(.s, c(tka = 0.1, tcl = 0.2, tv = 1, wtcl = 0.75), .dv, covsInterpolation = "linear")
    .scSame(.s, c(tka = 0.1, tcl = 0.2, tv = 1, wtcl = 0.75), .dv, covsInterpolation = "locf")
  })

  test_that("the solve options Rx_pow() reads give the same results (#1726)", {
    .m <- .scBothM(function() {
      a <- (b0)^(-pw)
      d / dt(x) <- -exp(-pw) * x
      y <- x + a
    })
    .e <- et(amt = 1, cmt = 1) |> et(0:4)
    for (.sp in c(TRUE, FALSE, TRUE)) {
      .scSame(.m, c(b0 = 0, pw = 0.5), .e, safePow = .sp)
    }
    # signed zeros per subject
    .z <- .scBothM(function() {
      a <- 1 / b0
      d / dt(x) <- -exp(-abs(a)) * x
      y <- a
    })
    .scSame(.z, data.frame(b0 = c(0, -0, 0, -0)), .e)
  })

  test_that("calls that may warn stay in their guarded branch (#1726)", {
    # gamma() -> gammafn() can call Rf_warning (crash from an OpenMP worker);
    # it must run only when the guard holds
    .m <- .scBothM(function() {
      y <- 0
      if (a > 1e-300) {
        y <- gamma(a)
      }
      y2 <- ifelse(a > 1e-300, gamma(a), 0)
      d / dt(depot) <- -exp(tka + eta.ka) * depot
      cp <- depot + y + y2
    })
    .e <- et(amt = 1, cmt = 1) |> et(0:4)
    .p <- data.frame(a = 1e-310, tka = 0.1, eta.ka = seq(-0.2, 0.2, length.out = 200))
    expect_warning(.scSame(.m, .p, .e, cores = 1), NA)
    expect_warning(.scSame(.m, .p, .e, cores = 2), NA)
  })

  test_that("models that rewrite parameters mid-body keep every line per call (#1726)", {
    .m <- withr::with_options(
      list(rxode2.subjConst = TRUE),
      rxode2({
        ka <- exp(tka + eta.ka)
        d / dt(depot) <- -ka * depot
        simeta()
        cp <- depot
      })
    )
    expect_false(any(grepl("_rxScGet", readLines(rxC(.m)), fixed = TRUE)))
  })
})
