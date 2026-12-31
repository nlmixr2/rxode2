rxTest({
  # The adjoint methods (code >= 200) read a locf/nocb covariate at a step end
  # with the value inside the interval, in the solve and in the backward sweep,
  # so their rx__sens_* columns stay the exact derivatives of the computed
  # solution.
  withr::local_options(rxode2.useLinCmt = FALSE)
  .mText <- "d/dt(depot)=-ka*depot\nd/dt(center)=ka*depot-(cl*wt/v)*center\nwt0=wt"
  .cs <- c("ka", "cl", "v")
  .p <- c(ka = 1.2, cl = 3.5, v = 25)
  .ex <- .rxAdjointExpand(.mText, .cs)
  .madj <- rxode2(.ex$text)

  # largest gap between the rx__sens_* columns of `solve(.p)` and central
  # differences of its depot/center
  .sensFdErr <- function(solve) {
    .sd <- solve(.p)
    .err <- 0
    for (.pn in .cs) {
      .h <- .p[[.pn]] * 1e-5
      .pp <- .p
      .pm <- .p
      .pp[.pn] <- .pp[.pn] + .h
      .pm[.pn] <- .pm[.pn] - .h
      .fd <- (as.matrix(solve(.pp)[, .ex$st]) - as.matrix(solve(.pm)[, .ex$st])) / (2 * .h)
      for (.k in seq_along(.ex$st)) {
        .err <- max(.err, abs(.sd[[sprintf("rx__sens_%s_BY_%s__", .ex$st[.k], .pn)]] - .fd[, .k]))
      }
    }
    .err
  }

  test_that("an adjoint method's sensitivities stay exact across a step", {
    .d <- data.frame(
      id = 1,
      time = c(0, 1, 2, 4, 8, 12, 24),
      evid = c(1, rep(0, 6)),
      amt = c(100, rep(0, 6)),
      cmt = "depot",
      wt = c(1, 1, 2, 2, 0.5, 3, 3)
    )
    for (.interp in c("locf", "nocb")) {
      .err <- .sensFdErr(function(pp) {
        as.data.frame(rxSolve(.madj, .d, params = pp, method = "rk4s", cores = 1, covsInterpolation = .interp))
      })
      expect_lt(.err, 1e-7, label = .interp)
    }
  })

  test_that("an adjoint method's sensitivities stay exact with a resampled step covariate", {
    # the donor's data times (1, 2.5) fall inside the recipient's interval [0, 4]
    .d <- rbind(
      data.frame(id = 1, time = c(0, 4, 8, 12), evid = c(1, 0, 0, 0), amt = c(100, 0, 0, 0), cmt = "depot", wt = 1),
      data.frame(
        id = 2,
        time = c(0, 1, 2.5, 4, 8, 12),
        evid = c(1, 0, 0, 0, 0, 0),
        amt = c(100, 0, 0, 0, 0, 0),
        cmt = "depot",
        wt = c(1, 3, 0.5, 2, 2, 2)
      )
    )
    for (.interp in c("locf", "nocb")) {
      .solve <- function(pp) {
        rxWithSeed(
          1,
          as.data.frame(rxSolve(
            .madj,
            .d,
            params = pp,
            method = "rk4s",
            cores = 1,
            covsInterpolation = .interp,
            resample = TRUE
          ))
        )
      }
      # subject 1 takes subject 2's wt
      .s <- .solve(.p)
      expect_equal(.s$wt0[.s$id == 1], c(2, 2, 2), label = .interp)
      expect_lt(.sensFdErr(.solve), 1e-7, label = .interp)
    }
  })

  test_that("an adjoint method integrates a step covariate as its base method does", {
    # an expanded model solved with rk4 runs rk4s; at a record where the
    # covariate steps it must give rk4's trajectory
    .mText <- "d/dt(a) <- -ka*a*(1+w)\nd/dt(b) <- ka*a - k*b"
    .p <- c(ka = 1, k = 0.3)
    .mbase <- rxode2(.mText)
    .madj <- rxode2(.rxAdjointExpand(.mText, c("ka", "k"))$text)
    .d <- data.frame(
      id = 1,
      time = c(0, 1, 1.5, 2, 3),
      evid = c(1, 0, 0, 0, 0),
      amt = c(100, 0, 0, 0, 0),
      cmt = "a",
      w = c(0, 0, 2, 2, 0.5)
    )
    for (.interp in c("locf", "nocb")) {
      .s <- lapply(list(.mbase, .madj), function(m) {
        as.data.frame(rxSolve(m, .d, params = .p, method = "rk4", covsInterpolation = .interp))
      })
      expect_equal(.s[[2]]$a, .s[[1]]$a, tolerance = 1e-12, label = .interp)
      expect_equal(.s[[2]]$b, .s[[1]]$b, tolerance = 1e-12, label = .interp)
    }
  })

  test_that("the sweep reads a covariate by time when an infusion stop is the last record", {
    .txt <- "d/dt(a) <- -tcl * wt / 70 / v * a"
    .p <- c(tcl = 1, v = 10)
    .d <- data.frame(
      time = c(0, 1, 2, 4, 8),
      evid = c(1, 0, 0, 0, 0),
      amt = c(100, 0, 0, 0, 0),
      rate = c(10, 0, 0, 0, 0),
      wt = c(70, 70, 80, 90, 120)
    )
    .n <- c("rx__sens_a_BY_tcl__", "rx__sens_a_BY_v__")
    for (.i in c("locf", "nocb", "linear", "midpoint")) {
      .s <- lapply(c(FALSE, TRUE), function(k) {
        rxSolveAdjointRk4(.txt, .d, .p, names(.p), addlKeepsCov = k, covsInterpolation = .i, atol = 1e-9, rtol = 1e-9)
      })
      # one dose without a lag: addlKeepsCov changes nothing
      expect_equal(.s[[2]][, .n], .s[[1]][, .n], tolerance = 1e-6)
    }
  })
})
