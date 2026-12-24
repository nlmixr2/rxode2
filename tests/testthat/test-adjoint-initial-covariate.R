rxTest({
  # The initial values' rows of the adjoint read the covariates of the record the forward solve evaluated the
  # initial conditions at: the subject's first record, and at a reset (evid = 3 / 4) the reset's own record.
  .rec <- function(time, evid = 0, amt = 0) data.frame(time = time, evid = evid, amt = amt, cmt = "depot")
  .wt <- c(1, 1.5, 2, 2.5, 3, 3.5, 4, 4.5, 5)
  .dat <- function(..., id = 1L, scale = 1) {
    .d <- rbind(...)
    data.frame(id = id, .d, WT = scale * .wt[seq_len(nrow(.d))])
  }

  test_that("first order: every adjoint method reads the initial condition's covariate at its own record", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .txt <- paste0(
      "d/dt(depot) <- -ka*depot\n",
      "d/dt(central) <- ka*depot - k*central*(1 + central/(50 + central))\n",
      "central(0) <- exp(tb)*WT"
    )
    .p <- c(ka = 1.2, k = 0.2, tb = 0.3)
    .scen <- list(
      late = .dat(.rec(3, 1, 20), .rec(c(4, 6, 8))),
      negative = .dat(.rec(-3, 1, 20), .rec(c(-1, 2, 4))),
      # an observation before the dose, at the same time
      tie = .dat(.rec(0), .rec(0, 1, 20), .rec(c(2, 4, 8))),
      # two resets, one with an observation at its own time
      reset = .dat(.rec(0, 1, 20), .rec(c(1, 3)), .rec(4, 3), .rec(c(4, 5)), .rec(6, 3), .rec(7)),
      evid4 = .dat(.rec(0, 1, 20), .rec(c(1, 3)), .rec(4, 4, 20), .rec(c(5, 8)))
    )
    for (.i in c("locf", "nocb", "linear", "midpoint", "spline", "pchip")) {
      for (.nm in names(.scen)) {
        .ref <- .adjFd(.txt, .scen[[.nm]], .p, covsInterpolation = .i)
        for (.m in c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s", "cvodesadj", "liblsodaadj", "abs")) {
          .a <- rxSolveAdjointRk4(
            .txt,
            .scen[[.nm]],
            params = .p,
            calcSens = names(.p),
            method = .m,
            covsInterpolation = .i,
            atol = 1e-10,
            rtol = 1e-10,
            hmin = if (.m == "rk4s") 0.001 else 0
          )
          for (.cn in names(.ref)) {
            expect_equal(.a[[.cn]], .ref[[.cn]], tolerance = 1e-5, label = paste(.i, .nm, .m, .cn))
          }
        }
      }
    }
  })

  test_that("second order: the pair rows of an initial condition that reads a covariate, 1 and 4 threads", {
    .harness <- .adjPairsHarness()
    list2env(as.list(.harness, all.names = TRUE), environment())
    .M <- .mk("central(0) = WT*exp(0.3 + ecl)", zIni = "rx_as_central_ecl(0) = WT*exp(0.3 + ecl)")
    .ev <- rbind(
      .dat(.rec(0, 1, 40), .rec(c(1, 2, 4, 8))),
      # a reset; one with an observation at its own time and one after the last step
      .dat(.rec(0, 1, 40), .rec(c(1, 3)), .rec(4, 3), .rec(c(5, 8)), id = 2L, scale = 0.7),
      .dat(.rec(1), .rec(1, 1, 30), .rec(3), .rec(4, 4, 25), .rec(c(4, 6)), .rec(7, 3), .rec(9), id = 3L)
    )
    .r <- .run(.M, .p3, .ev)
    .expectPairs(.r)
    expect_identical(.run(.M, .p3, .ev, cores = 4L)$pair, .r$pair)
  })

  # rxSolve() reads cmt(0)'s covariates at time 0, at the start and at a steady-state dose, when no record is
  # there; the adjoint follows the solve and leaves it as it is.
  test_that("the adjoint differentiates the covariates the solve read, also from a negative first time", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    # a lag moves the first dose behind the first observation
    .txt <- paste0(
      "d/dt(depot) <- -ka*depot\nalag(depot) <- lg\nd/dt(central) <- ka*depot - k*central\n",
      "central(0) <- exp(tb)*WT"
    )
    .p <- c(ka = 1.2, k = 0.2, tb = 0.3, lg = 0.5)
    .d <- .dat(.rec(-3, 1, 20), .rec(-3 + c(0.25, 1, 4, 7)))
    for (.i in c("locf", "nocb", "linear", "spline")) {
      .ref <- .adjFd(.txt, .d, .p, covsInterpolation = .i)
      for (.m in c("dop853s", "ros4s", "cvodesadj", "liblsodaadj", "abs")) {
        .a <- rxSolveAdjointRk4(
          .txt,
          .d,
          params = .p,
          calcSens = names(.p),
          method = .m,
          covsInterpolation = .i,
          atol = 1e-10,
          rtol = 1e-10
        )
        .cn <- "rx__sens_central_BY_tb__"
        expect_equal(.a[[.cn]], .ref[[.cn]], tolerance = 1e-5, label = paste(.i, .m))
      }
    }
  })

  test_that("an adjoint method does not change which covariates a steady-state dose's cmt(0) reads", {
    # b keeps its initial value; the search of the dose at t0 + 3 adds (ss = 2) or restores it (ss = 1) with the
    # covariate at time 0: that of the first record (t0 = 0) or of the dose (t0 = -3)
    .m <- rxode2("d/dt(d) <- -d\nd/dt(b) <- 0\nb(0) <- WT")
    for (.t0 in c(0, -3)) {
      for (.ss in 1:2) {
        .d <- .dat(.rec(.t0, 1, 10), .rec(.t0 + 1), .rec(.t0 + 3, 1, 20), .rec(.t0 + c(3.5, 5)))
        .d$cmt <- "d"
        .d$ii <- ifelse(.d$time == .t0 + 3, 12, 0)
        .d$ss <- ifelse(.d$time == .t0 + 3, .ss, 0)
        .at0 <- if (.t0 == 0) 1 else 2
        .v <- if (.ss == 1) .at0 else 1 + .at0
        for (.i in c("locf", "nocb", "linear")) {
          .b <- rxSolve(.m, .d, covsInterpolation = .i)$b
          expect_equal(.b, c(1, .v, .v), tolerance = 1e-8, label = paste(.t0, .ss, .i))
          for (.meth in c("liblsodaadj", "dop853s", "ros4s")) {
            .a <- rxSolveAdjointRk4(
              "d/dt(d) <- -d\nd/dt(b) <- 0\nb(0) <- WT*exp(tb)",
              .d,
              params = c(tb = 0),
              calcSens = "tb",
              method = .meth,
              covsInterpolation = .i
            )
            expect_equal(.a$b, .b, tolerance = 1e-8, label = paste(.t0, .ss, .i, .meth))
          }
        }
      }
    }
  })

  test_that("a steady-state dose whose covariate differs from the start's", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .txt <- "d/dt(central) <- -k*central*(1 + central/(50 + central))\nd/dt(base) <- 0\nbase(0) <- exp(tb)*WT"
    .p <- c(k = 0.2, tb = 0.3)
    for (.t0 in c(0, -3)) {
      for (.ss in 1:2) {
        .d <- .dat(.rec(.t0), .rec(.t0 + 10, 1, 20), .rec(.t0 + c(11, 14)))
        .d$cmt <- "central"
        .d$ii <- ifelse(.d$evid == 1, 12, 0)
        .d$ss <- ifelse(.d$evid == 1, .ss, 0)
        .ref <- .adjFd(.txt, .d, .p)
        for (.m in c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")) {
          .a <- rxSolveAdjointRk4(
            .txt,
            .d,
            params = .p,
            calcSens = names(.p),
            method = .m,
            atol = 1e-10,
            rtol = 1e-10,
            ssAtol = 1e-11,
            ssRtol = 1e-11
          )
          for (.cn in names(.ref)) {
            expect_equal(.a[[.cn]], .ref[[.cn]], tolerance = 1e-5, label = paste(.t0, .ss, .m, .cn))
          }
        }
      }
    }
  })

  test_that("a constant state whose initial value reads a covariate, through a later steady-state dose", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    # the search starts from x(0) with the first record's covariate, also after a reset (which has its own)
    .txt <- paste0(
      "d/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot*base - k*central*(1 + central/(50 + central))\n",
      "d/dt(base) <- 0\nbase(0) <- exp(tb)*WT"
    )
    .p <- c(ka = 1.2, k = 0.2, tb = 0.3)
    for (.t0 in c(0, -3)) {
      for (.reset in c(FALSE, TRUE)) {
        for (.ss in 1:2) {
          .d <- .dat(
            .rec(.t0, 1, 20),
            .rec(.t0 + 2),
            if (.reset) .rec(.t0 + 5, 3),
            .rec(.t0 + 6),
            .rec(.t0 + 12, 1, 30),
            .rec(.t0 + c(13, 16, 20))
          )
          .d$ii <- ifelse(.d$time == .t0 + 12, 12, 0)
          .d$ss <- ifelse(.d$time == .t0 + 12, .ss, 0)
          .ref <- .adjFd(.txt, .d, .p)
          for (.m in c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")) {
            .a <- rxSolveAdjointRk4(
              .txt,
              .d,
              params = .p,
              calcSens = names(.p),
              method = .m,
              atol = 1e-10,
              rtol = 1e-10,
              ssAtol = 1e-11,
              ssRtol = 1e-11,
              maxSS = 5000
            )
            for (.cn in grep("central", names(.ref), value = TRUE)) {
              expect_equal(.a[[.cn]], .ref[[.cn]], tolerance = 1e-5, label = paste(.t0, .reset, .ss, .m, .cn))
            }
          }
        }
      }
    }
  })
})
