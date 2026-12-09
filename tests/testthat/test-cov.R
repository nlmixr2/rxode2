rxTest({
  test_that("sync covariates", {
    # fmt: skip
    dat <- structure(list(ID = c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L,
                                 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L,
                                 1L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L,
                                 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 3L, 3L, 3L, 3L,
                                 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L,
                                 3L, 3L, 3L, 3L, 3L, 3L, 3L),
                          TIME = c(0, 0, 0, 0.5, 0.5, 1, 1,
                                   1.5, 1.5, 2, 2, 2.5, 2.5, 3, 3, 3.5, 3.5, 4, 4, 4.5, 4.5, 5,
                                   5, 5.5, 5.5, 6, 6, 0, 0, 0, 0.5, 0.5, 1, 1, 1.5, 1.5, 2, 2, 2.5,
                                   2.5, 3, 3, 3.5, 3.5, 4, 4, 4.5, 4.5, 5, 5, 5.5, 5.5, 6, 6, 0,
                                   0, 0, 0.5, 0.5, 1, 1, 1.5, 1.5, 2, 2, 2.5, 2.5, 3, 3, 3.5, 3.5,
                                   4, 4, 4.5, 4.5, 5, 5, 5.5, 5.5, 6, 6),
                          EVID = c(80101L, 60101L,
                                   0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L,
                                   0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 80101L, 60101L, 0L, 0L, 0L,
                                   0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L,
                                   0L, 0L, 0L, 0L, 0L, 0L, 80101L, 60101L, 0L, 0L, 0L, 0L, 0L, 0L,
                                   0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L,
                                   0L, 0L, 0L),
                          AMT = c(10, 10, NA, NA, NA, NA, NA, NA, NA, NA,
                                  NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
                                  NA, 10, 10, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
                                  NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, 10, 10, NA, NA,
                                  NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
                                  NA, NA, NA, NA, NA, NA, NA),
                          II = c(0, 0, 0, 0, 0, 0, 0, 0, 0,
                                 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                                 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                                 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                                 0, 0, 0, 0, 0, 0, 0, 0, 0),
                          DV = c(NA, NA, 0, 3.8, 0.9, 5.8,
                                 2.5, 3.2, 3.2, 1.8, 2.9, 1, 2.2, 0.5, 1.6, 0.3, 1.1, 0.2, 0.8,
                                 0.1, 0.5, 0, 0.3, 0, 0.2, 0, 0.1, NA, NA, 0, 3.4, 0.7, 7.3, 2.4,
                                 2.8, 2.5, 1.3, 2.7, 1, 1.6, 0.6, 1.1, 0.3, 0.8, 0.2, 0.8, 0.1,
                                 0.5, 0, 0.3, 0, 0.2, 0, 0.2, NA, NA, 0, 2.8, 1.1, 6.7, 2.7, 3.9,
                                 3.6, 1.5, 3.1, 0.7, 2.4, 0.5, 1.5, 0.3, 1.2, 0.1, 0.5, 0.1, 0.6,
                                 0.1, 0.4, 0, 0.2, 0, 0.2),
                          CMT = c(1L, 1L, 4L, 3L, 4L, 3L, 4L,
                                  3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L,
                                  3L, 4L, 3L, 4L, 1L, 1L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L,
                                  4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 1L,
                                  1L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L,
                                  3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L, 3L, 4L),
                          nlmixrRowNums =
                            c(1,
                              NA, 14, 2, 15, 3, 16, 4, 17, 5, 18, 6, 19, 7, 20, 8, 21, 9, 22,
                              10, 23, 11, 24, 12, 25, 13, 26, 27, NA, 40, 28, 41, 29, 42, 30,
                              43, 31, 44, 32, 45, 33, 46, 34, 47, 35, 48, 36, 49, 37, 50, 38,
                              51, 39, 52, 53, NA, 66, 54, 67, 55, 68, 56, 69, 57, 70, 58, 71,
                              59, 72, 60, 73, 61, 74, 62, 75, 63, 76, 64, 77, 65, 78)),
                     class = "data.frame", row.names = c(NA, -81L))

    par <- structure(
      c(
        0,
        0,
        0,
        0.693147180559945,
        0.693147180559945,
        0.693147180559945,
        2.30258509299405,
        2.30258509299405,
        2.30258509299405,
        2.30258509299405,
        2.30258509299405,
        2.30258509299405,
        0,
        0,
        0,
        1,
        1,
        1,
        1,
        1,
        1,
        -1.86782087447842,
        0,
        0,
        -2.44813462994314,
        0,
        0,
        0.0831313226164289,
        0,
        0,
        -2.28843604434224,
        0,
        0,
        1.97816823869187e-05,
        0,
        0
      ),
      dim = c(3L, 12L),
      dimnames = list(
        NULL,
        c(
          "THETA[1]",
          "THETA[2]",
          "THETA[3]",
          "THETA[4]",
          "THETA[5]",
          "THETA[6]",
          "THETA[7]",
          "ETA[1]",
          "ETA[2]",
          "ETA[3]",
          "ETA[4]",
          "ETA[5]"
        )
      )
    )

    rx <- rxode2({
      param(THETA[1], THETA[2], THETA[3], THETA[4], THETA[5], THETA[6],
            THETA[7], ETA[1], ETA[2], ETA[3], ETA[4], ETA[5])
      cmt(center)
      cmt(meta)
      rx_expr_5 ~ ETA[3] + THETA[1]
      rx_expr_6 ~ ETA[1] + THETA[2]
      rx_expr_7 ~ ETA[2] + THETA[4]
      rx_expr_10 ~ exp(rx_expr_5)
      d/dt(center) = -rx_expr_10 * center - exp(rx_expr_6 - (rx_expr_7)) *
        center
      rx_expr_8 ~ ETA[5] + THETA[5]
      rx_expr_11 ~ exp(rx_expr_8)
      dur(center) = rx_expr_11
      rx_expr_9 ~ ETA[4] + THETA[3]
      d/dt(meta) = rx_expr_10 * center - exp(rx_expr_9 - (rx_expr_7)) *
        meta
      center(0) = 0
      meta(0) = 0
      rx_expr_0 ~ CMT == 4
      rx_expr_1 ~ CMT == 3
      rx_expr_2 ~ 1 - (rx_expr_0)
      rx_yj_ ~ 2 * (rx_expr_2) * (rx_expr_1) + 2 * (rx_expr_0)
      rx_expr_3 ~ (rx_expr_0)
      rx_expr_4 ~ (rx_expr_2)
      rx_expr_12 ~ rx_expr_4 * (rx_expr_1)
      rx_lambda_ ~ rx_expr_12 + rx_expr_3
      rx_hi_ ~ rx_expr_12 + rx_expr_3
      rx_low_ ~ 0
      rx_expr_13 ~ exp(-(rx_expr_7))
      rx_expr_14 ~ rx_expr_13 * meta
      rx_expr_15 ~ rx_expr_13 * center
      rx_expr_17 ~ rx_expr_14 * (rx_expr_0)
      rx_expr_18 ~ rx_expr_15 * (rx_expr_2)
      rx_expr_19 ~ rx_expr_18 * (rx_expr_1)
      rx_pred_ = (rx_expr_0) * (rx_expr_17 + rx_expr_19) + rx_expr_18 *
        Rx_pow_di((rx_expr_1), 2)
      rx_r_ = (rx_expr_0) * Rx_pow_di(((rx_expr_17 + rx_expr_19) *
                                         THETA[7]), 2) + (rx_expr_2) * Rx_pow_di((rx_expr_15 *
                                                                                    THETA[6] * (rx_expr_1)), 2) * (rx_expr_1)
      tkm = THETA[1]
      tcl = THETA[2]
      tclm = THETA[3]
      tv = THETA[4]
      tdur0 = THETA[5]
      prop.err = THETA[6]
      prop.err2 = THETA[7]
      eta.cl = ETA[1]
      eta.v = ETA[2]
      eta.km = ETA[3]
      eta.clm = ETA[4]
      eta.dur0 = ETA[5]
      km = rx_expr_10
      cl = exp(rx_expr_6)
      clm = exp(rx_expr_9)
      v = exp(rx_expr_7)
      dur0 = rx_expr_11
      cp = rx_expr_15
      cm = rx_expr_14
      tad = tad()
      dosenum = dosenum()
      cmt(cp)
      cmt(cm)
      dvid(3, 4)
    })

    s <- rxSolve(
      rx,
      dat,
      par,
      returnType = "data.frame",
      keep = c("nlmixrRowNums", "DV"),
      subsetNonmem = TRUE,
      addCov = TRUE
    )

    expect_equal(sort(unique(as.integer(s[s$time == 0.5, "CMT"]))), 3:4)
  })

  skip_if_not_installed("units")

  for (.homogenous in c(TRUE, FALSE)) {
    withr::with_options(list(rxode2.homogenous = .homogenous), {
      for (meth in .methodsCov) {
        # context(sprintf("Simple test for time-varying covariates (%s)", meth))

        ode <- rxode2({
          b <- -1
          d/dt(X) <- a * X + Y * Z
          d/dt(Y) <- b * (Y - Z)
          d/dt(Z) <- -X * Y + c * Y - Z
          printf("%.16f,%.16f\n", t, c)
        })

        odeLin <- rxode2({
          linear(c)
          b <- -1
          d/dt(X) <- a * X + Y * Z
          d/dt(Y) <- b * (Y - Z)
          d/dt(Z) <- -X * Y + c * Y - Z
          printf("%.16f,%.16f\n", t, c)
        })

        odeLocf <- rxode2({
          locf(c)
          b <- -1
          d/dt(X) <- a * X + Y * Z
          d/dt(Y) <- b * (Y - Z)
          d/dt(Z) <- -X * Y + c * Y - Z
          printf("%.16f,%.16f\n", t, c)
        })

        odeNocb <- rxode2({
          nocb(c)
          b <- -1
          d/dt(X) <- a * X + Y * Z
          d/dt(Y) <- b * (Y - Z)
          d/dt(Z) <- -X * Y + c * Y - Z
          printf("%.16f,%.16f\n", t, c)
        })

        odeMidpoint <- rxode2({
          midpoint(c)
          b <- -1
          d/dt(X) <- a * X + Y * Z
          d/dt(Y) <- b * (Y - Z)
          d/dt(Z) <- -X * Y + c * Y - Z
          printf("%.16f,%.16f\n", t, c)
        })

        et <- eventTable(time.units = "hr") # default time units
        et$add.sampling(seq(from = 0, to = 10, by = 0.5))

        cov <- data.frame(c = as.numeric(et$get.EventTable()$time) + 1)

        et0 <- et

        et <- cbind(et, cov)

        ## rxode2 uses isSameTime(a,b): |a-b| <= 2*eps*max(|a|,|b|) for
        ## covariate lookup.  When an integrator evaluates the RHS at a
        ## time within that tolerance of an observation knot, rxode2's
        ## fast path returns the knot value directly.  The approxfun
        ## comparison must match that behavior.  The snap is applied
        ## ONLY when the actual printed c value already equals the
        ## approxfun value at the snapped time (confirming the fast
        ## path fired); if actual differs from the snapped expected,
        ## the slow path was used and approxfun at the original t
        ## already agrees -- so no snap is needed.
        .obs_times <- as.numeric(et$time)
        .snap_to_obs <- function(.t) {
          ## Vectorized: find nearest obs knot using findInterval
          .ni <- findInterval(.t, .obs_times, all.inside = TRUE)
          .nt_l <- .obs_times[pmax(.ni, 1L)]
          .nt_r <- .obs_times[pmin(.ni + 1L, length(.obs_times))]
          .nt <- ifelse(abs(.t - .nt_l) <= abs(.t - .nt_r), .nt_l, .nt_r)
          .tol <- 2 * .Machine$double.eps * pmax(abs(.t), abs(.nt), .Machine$double.xmin)
          ifelse(abs(.t - .nt) <= .tol, .nt, .t)
        }
        ## Conditional approxfun: snap t to nearest obs only when
        ## the actual value already matches the snapped expected.
        .cov_approx <- function(.t, .c, .fun) {
          .st <- .snap_to_obs(.t)
          .c_s <- .fun(.st)
          ifelse(.st != .t & .c == .c_s, .c_s, .fun(.t))
        }
        ## While the solver integrates toward a record, a step covariate at an
        ## end of the interval takes the value it has inside it.  So at a knot
        ## the right-hand side can see a locf covariate's previous value (the
        ## integration toward the record there) and a nocb covariate's next
        ## value (the integration from it), besides the knot's own value.
        .cov_approx_step <- function(.t, .c, .fun, .side) {
          .k <- match(.snap_to_obs(.t), .obs_times)
          .nb <- .fun(.obs_times[pmin(pmax(.k + .side, 1L), length(.obs_times))])
          ifelse(!is.na(.k) & .c == .nb, .c, .cov_approx(.t, .c, .fun))
        }
        ## A midpoint covariate at an end of the interval being integrated
        ## takes the interval's value: the mean of the knot and its neighbor.
        .cov_approx_mid <- function(.t, .c, .fun) {
          .k <- match(.snap_to_obs(.t), .obs_times)
          .n <- length(.obs_times)
          .own <- .fun(.obs_times[pmax(.k, 1L)])
          .lo <- (.own + .fun(.obs_times[pmax(.k - 1L, 1L)])) / 2
          .hi <- (.own + .fun(.obs_times[pmin(.k + 1L, .n)])) / 2
          ifelse(
            !is.na(.k) & (abs(.c - .lo) < 1e-12 | abs(.c - .hi) < 1e-12),
            .c,
            .cov_approx(.t, .c, .fun)
          )
        }

        cov.lin <- approxfun(et$time, et$c, yleft = et$c[1], yright = et$c[length(cov$c)])

        t <- tempfile("temp", fileext = ".csv")
        suppressWarnings(.rxWithSink(t, {
          cat("t,c\n")
          out <- rxSolve(
            ode,
            params = c(a = -8 / 3, b = -10),
            events = et,
            inits = c(X = 1, Y = 1, Z = 1),
            addCov = TRUE,
            covsInterpolation = "linear",
            method = meth
          )
        }))

        lin.interp <- read.csv(t)
        unlink(t)

        lin.interp$c2 <- .cov_approx(lin.interp$t, lin.interp$c, cov.lin)

        test_that(paste0("time varying covariates output covariate in data frame (", meth, ";", .homogenous, ")"), {
          expect_equal(cov$c, out$c)
        })

        test_that(paste0("Linear Approximation matches approxfun (", meth, ";", .homogenous, ")"), {
          expect_equal(lin.interp$c, lin.interp$c2)
        })

        t <- tempfile("temp", fileext = ".csv")
        suppressWarnings(.rxWithSink(t, {
          cat("t,c\n")
          out <- rxSolve(
            odeLin,
            params = c(a = -8 / 3, b = -10),
            events = et,
            inits = c(X = 1, Y = 1, Z = 1),
            addCov = TRUE,
            covsInterpolation = "nocb",
            method = meth
          )
        }))

        lin.interp <- read.csv(t)
        unlink(t)

        lin.interp$c2 <- .cov_approx(lin.interp$t, lin.interp$c, cov.lin)

        test_that(paste0("Linear Approximation matches approxfun and overrides covsInterpolation (", meth, ")"), {
          expect_equal(lin.interp$c, lin.interp$c2)
        })

        ## NONMEM interpolation
        suppressWarnings(.rxWithSink(t, {
          cat("t,c\n")
          out <- rxSolve(
            ode,
            params = c(a = -8 / 3, b = -10),
            events = et,
            inits = c(X = 1, Y = 1, Z = 1),
            covsInterpolation = "nocb",
            addCov = TRUE,
            method = meth
          )
        }))

        lin.interp <- read.csv(t)
        unlink(t)

        cov.lin <- approxfun(
          out$time,
          out$c,
          yleft = cov$c[1],
          yright = cov$c[length(cov$c)],
          method = "constant",
          f = 1
        )
        lin.interp$c2 <- .cov_approx_step(lin.interp$t, lin.interp$c, cov.lin, 1L)

        test_that(paste0("NOCB Approximation similar to approxfun (", meth, ";", .homogenous, ")"), {
          expect_equal(lin.interp$c, lin.interp$c2)
        })

        suppressWarnings(.rxWithSink(t, {
          cat("t,c\n")
          out <- rxSolve(
            odeNocb,
            params = c(a = -8 / 3, b = -10),
            events = et,
            inits = c(X = 1, Y = 1, Z = 1),
            covsInterpolation = "locf",
            addCov = TRUE,
            method = meth
          )
        }))

        lin.interp <- read.csv(t)
        unlink(t)

        cov.lin <- approxfun(
          out$time,
          out$c,
          yleft = cov$c[1],
          yright = cov$c[length(cov$c)],
          method = "constant",
          f = 1
        )
        lin.interp$c2 <- .cov_approx_step(lin.interp$t, lin.interp$c, cov.lin, 1L)

        test_that(paste0("NOCB Approximation similar to approxfun and overrides locf when in ode (", meth, ")"), {
          expect_equal(lin.interp$c, lin.interp$c2)
        })

        ## midpoint interpolation
        suppressWarnings(.rxWithSink(t, {
          cat("t,c\n")
          out <- rxSolve(
            ode,
            params = c(a = -8 / 3, b = -10),
            events = et,
            inits = c(X = 1, Y = 1, Z = 1),
            covsInterpolation = "midpoint",
            addCov = TRUE,
            method = meth
          )
        }))
        lin.interp <- read.csv(t)
        unlink(t)

        cov.lin <- approxfun(
          out$time,
          out$c,
          yleft = cov$c[1],
          yright = cov$c[length(cov$c)],
          method = "constant",
          f = 0.5
        )

        lin.interp$c2 <- .cov_approx_mid(lin.interp$t, lin.interp$c, cov.lin)

        test_that(paste0("midpoint Approximation similar to approxfun (", meth, ";", .homogenous, ")"), {
          expect_equal(lin.interp$c, lin.interp$c2)
        })

        ## midpoint interpolation
        suppressWarnings(.rxWithSink(t, {
          cat("t,c\n")
          out <- rxSolve(
            odeMidpoint,
            params = c(a = -8 / 3, b = -10),
            events = et,
            inits = c(X = 1, Y = 1, Z = 1),
            covsInterpolation = "locf",
            addCov = TRUE,
            method = meth
          )
        }))
        lin.interp <- read.csv(t)
        unlink(t)

        cov.lin <- approxfun(
          out$time,
          out$c,
          yleft = cov$c[1],
          yright = cov$c[length(cov$c)],
          method = "constant",
          f = 0.5
        )

        lin.interp$c2 <- .cov_approx_mid(lin.interp$t, lin.interp$c, cov.lin)

        test_that(
          paste0(
            "midpoint Approximation similar to approxfun and overrides covsInterpolation method (",
            meth,
            ";",
            .homogenous,
            ")"
          ),
          {
            expect_equal(lin.interp$c, lin.interp$c2)
          }
        )

        ## covs_interpolation
        suppressWarnings(.rxWithSink(t, {
          cat("t,c\n")
          out <- rxSolve(
            ode,
            params = c(a = -8 / 3, b = -10),
            events = et,
            inits = c(X = 1, Y = 1, Z = 1),
            covsInterpolation = "locf",
            addCov = TRUE,
            method = meth
          )
        }))

        lin.interp <- read.csv(t)
        unlink(t)

        cov.lin <- approxfun(out$time, out$c, yleft = cov$c[1], yright = cov$c[length(cov$c)], method = "constant")

        lin.interp$c2 <- .cov_approx_step(lin.interp$t, lin.interp$c, cov.lin, -1L)

        test_that(paste0("Constant Approximation similar to approxfun (", meth, ";", .homogenous, ")"), {
          expect_equal(lin.interp$c, lin.interp$c2)
        })

        ## covs_interpolation
        suppressWarnings(.rxWithSink(t, {
          cat("t,c\n")
          out <- rxSolve(
            odeLocf,
            params = c(a = -8 / 3, b = -10),
            events = et,
            inits = c(X = 1, Y = 1, Z = 1),
            covsInterpolation = "nocb",
            addCov = TRUE,
            method = meth
          )
        }))

        lin.interp <- read.csv(t)
        unlink(t)

        cov.lin <- approxfun(out$time, out$c, yleft = cov$c[1], yright = cov$c[length(cov$c)], method = "constant")

        lin.interp$c2 <- .cov_approx_step(lin.interp$t, lin.interp$c, cov.lin, -1L)

        test_that(paste0("Constant Approximation similar to approxfun and overrides covsInterpolation: ", meth), {
          expect_equal(lin.interp$c, lin.interp$c2)
        })

        out <- as.data.frame(out)
        out <- out[, names(out) != "c"]

        suppressWarnings(.rxWithSink(t, {
          out1 <-
            rxSolve(
              ode,
              params = c(a = -8 / 3, b = -10, c = 0),
              events = et,
              inits = c(X = 1, Y = 1, Z = 1),
              addCov = TRUE,
              method = meth
            )
        }))
        unlink(t)

        out1 <- as.data.frame(out1)

        test_that(paste0("time varying covariates produce different outputs: ", meth), {
          expect_false(isTRUE(all.equal(out, out1)))
        })

        .t0 <- as.numeric(et0$get.EventTable()$time)
        cov <- data.frame(c = .t0 + 1, a = -.t0 / 100)

        et <- cbind(et0, cov)

        suppressWarnings(.rxWithSink(t, {
          out <- rxSolve(
            ode,
            params = c(a = -8 / 3, b = -10),
            events = et,
            inits = c(X = 1, Y = 1, Z = 1),
            addCov = TRUE,
            method = meth
          )

          out3 <- rxSolve(
            ode,
            params = c(a = -8 / 3, b = -10),
            events = et,
            inits = c(X = 1, Y = 1, Z = 1),
            addCov = TRUE,
            method = meth
          )
        }))
        unlink(t)

        test_that(paste0("time varying covariates output covariate in data frame: ", meth), {
          expect_equal(cov$c[et0$get.obs.rec()], out$c)
          expect_equal(cov$a[et0$get.obs.rec()], out$a)
        })

        cov <- data.frame(c = as.numeric(et0$get.EventTable()$time) + 1)
        et <- cbind(et0, cov)

        suppressWarnings(.rxWithSink(t, {
          out2 <- rxSolve(
            ode,
            params = c(a = -8 / 3, b = -10),
            events = et,
            inits = c(X = 1, Y = 1, Z = 1),
            addCov = TRUE,
            method = meth
          )
        }))
        unlink(t)

        test_that(paste0("Before assinging the time varying to -8/3, out and out2 should be different: ", meth), {
          expect_false(isTRUE(all.equal(out, out2)))
        })

        # context(sprintf("Test First Assignment (%s)", meth))

        ## Assign a time-varying to a simple parameter
        suppressWarnings(.rxWithSink(t, {
          out$a <- -8 / 3
        }))
        unlink(t)

        test_that(paste0("The out$a=-8/3 works: ", meth), {
          expect_equal(as.data.frame(out), as.data.frame(out2))
        })

        # context(sprintf("Test Second Assignment (%s)", meth))

        suppressWarnings(.rxWithSink(t, {
          out$a <- out3$a
        }))
        unlink(t)

        test_that(paste0("the out$a = time varying covariate works: ", meth), {
          expect_equal(as.data.frame(out), as.data.frame(out3))
        })

        # context(sprintf("Covariate solve with data frame event table (%s)", meth))

        ## Covariate solve for data frame
        d3 <- data.frame(
          TIME = c(0, 0, 2.99270072992701, 192, 336, 456),
          AMT = c(137L, 0L, -137L, 0L, 0L, 0L),
          V2I = c(909L, 909L, 909L, 909L, 909L, 909L),
          V1I = c(545L, 545L, 545L, 545L, 545L, 545L),
          CLI = c(471L, 471L, 471L, 471L, 471L, 471L),
          EVID = c(10101L, 0L, 10101L, 0L, 0L, 0L)
        )

        mod1 <- rxode2({
          d/dt(A_centr) <- -A_centr * (CLI / V1I + 204 / V1I) + 204 * A_periph / V2I
          d/dt(A_periph) <- 204 * A_centr / V1I - 204 * A_periph / V2I
          d/dt(A_circ) <- -4 * A_circ * exp(-ETA[2] - THETA[2]) + 4 * A_tr3 * exp(-ETA[2] - THETA[2])
          A_circ(0) <- exp(ETA[1] + THETA[1])
          d/dt(A_prol) <- 4 * A_prol * Rx_pow(exp(ETA[1] + THETA[1]) / A_circ, exp(THETA[4])) * (-A_centr * exp(ETA[3] + THETA[3]) / V1I + 1) * exp(-ETA[2] - THETA[2]) - 4 * A_prol * exp(-ETA[2] - THETA[2])
          A_prol(0) <- exp(ETA[1] + THETA[1])
          d/dt(A_tr1) <- 4 * A_prol * exp(-ETA[2] - THETA[2]) - 4 * A_tr1 * exp(-ETA[2] - THETA[2])
          A_tr1(0) <- exp(ETA[1] + THETA[1])
          d/dt(A_tr2) <- 4 * A_tr1 * exp(-ETA[2] - THETA[2]) - 4 * A_tr2 * exp(-ETA[2] - THETA[2])
          A_tr2(0) <- exp(ETA[1] + THETA[1])
          d/dt(A_tr3) <- 4 * A_tr2 * exp(-ETA[2] - THETA[2]) - 4 * A_tr3 * exp(-ETA[2] - THETA[2])
          A_tr3(0) <- exp(ETA[1] + THETA[1])
        })

        tmp <-
          rxSolve(
            mod1,
            d3,
            setNames(
              c(2.02103, 4.839305, 3.518676, -1.391113, 0.108127023, -0.064170725, 0.087765769),
              c(sprintf("THETA[%d]", 1:4), sprintf("ETA[%d]", 1:3))
            ),
            addCov = TRUE,
            method = meth
          )

        test_that(paste0("Data Frame single subject solve: ", meth), {
          expect_equal(
            tmp |>
              dplyr::select(CLI, V1I, V2I) |>
              as.data.frame(),
            d3 |> dplyr::filter(EVID == 0) |> dplyr::select(CLI, V1I, V2I) |> as.data.frame()
          )
          expect_equal(names(tmp$params), mod1$params[-(1:3)])
        })

        d3 <- data.frame(
          ID = c(1L, 1L, 1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L),
          TIME = c(0, 0, 2.99270072992701, 192, 336, 456, 0, 0, 3.07272727272727, 432),
          AMT = c(137L, 0L, -137L, 0L, 0L, 0L, 110L, 0L, -110L, 0L),
          V2I = c(909L, 909L, 909L, 909L, 909L, 909L, 942L, 942L, 942L, 942L),
          V1I = c(545L, 545L, 545L, 545L, 545L, 545L, 306L, 306L, 306L, 306L),
          CLI = c(471L, 471L, 471L, 471L, 471L, 471L, 405L, 405L, 405L, 405L),
          EVID = c(10101L, 0L, 10101L, 0L, 0L, 0L, 10101L, 0L, 10101L, 0L)
        )

        par2 <-
          matrix(
            c(
              2.02103,
              4.839305,
              3.518676,
              -1.391113,
              0.108127023,
              -0.064170725,
              0.087765769,
              2.02103,
              4.839305,
              3.518676,
              -1.391113,
              -0.064170725,
              0.087765769,
              0.108127023
            ),
            nrow = 2,
            byrow = T,
            dimnames = list(NULL, c(sprintf("THETA[%d]", 1:4), sprintf("ETA[%d]", 1:3)))
          )

        tmp <- rxSolve(mod1, d3, par2, addCov = TRUE, cores = 2, method = meth)

        test_that(paste0("Data Frame multi subject solve", meth), {
          expect_equal(
            tmp |>
              dplyr::select(CLI, V1I, V2I) |>
              as.data.frame(),
            d3 |>
              dplyr::filter(EVID == 0) |>
              dplyr::select(CLI, V1I, V2I) |>
              as.data.frame()
          )
          expect_equal(names(tmp$params)[-1], mod1$params[-(1:3)])
        })

        ## Now check missing covariate values.

        d3na <-
          data.frame(
            ID = c(1L, 1L, 1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L),
            TIME = c(0, 0, 2.99270072992701, 192, 336, 456, 0, 0, 3.07272727272727, 432),
            AMT = c(137L, 0L, -137L, 0L, 0L, 0L, 110L, 0L, -110L, 0L),
            V2I = c(909L, NA_integer_, 909L, 909L, 909L, 909L, 942L, 942L, 942L, 942L),
            V1I = c(545L, 545L, 545L, 545L, 545L, 545L, 306L, 306L, 306L, NA_integer_),
            CLI = c(471L, 471L, 471L, 471L, NA_integer_, 471L, 405L, 405L, 405L, 405L),
            EVID = c(10101L, 0L, 10101L, 0L, 0L, 0L, 10101L, 0L, 10101L, 0L)
          )

        expect_warning(
          tmp <- rxSolve(mod1, d3na, par2, addCov = TRUE, cores = 2, method = meth),
          NA
        )

        tmp2 <- rxSolve(mod1, d3, par2, addCov = TRUE, cores = 2, method = meth)

        # context(sprintf("Test NA extrapolation for %s solving", meth))
        test_that(paste0("NA solve is the same", meth), {
          for (i in c("id", "time", "A_centr", "A_periph", "A_circ", "A_prol", "A_tr1", "A_tr2", "A_tr3")) {
            expect_equal(tmp[[i]], tmp2[[i]])
          }
        })

        d3na <- data.frame(
          ID = c(1L, 1L, 1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L),
          TIME = c(0, 0, 2.99270072992701, 192, 336, 456, 0, 0, 3.07272727272727, 432),
          AMT = c(137L, 0L, -137L, 0L, 0L, 0L, 110L, 0L, -110L, 0L),
          V2I = c(909L, NA_integer_, 909L, 909L, 909L, 909L, 942L, 942L, 942L, 942L),
          V1I = c(545L, 545L, 545L, 545L, 545L, 545L, NA_integer_, NA_integer_, NA_integer_, NA_integer_),
          CLI = c(471L, 471L, 471L, 471L, NA_integer_, 471L, 405L, 405L, 405L, 405L),
          EVID = c(10101L, 0L, 10101L, 0L, 0L, 0L, 10101L, 0L, 10101L, 0L)
        )

        test_that(paste0("All covariates are NA give a warning", meth), {
          suppressWarnings(expect_warning(
            rxSolve(mod1, d3na, par2, addCov = TRUE, cores = 2, method = meth),
            "column 'V1I' has only 'NA' values for id '2'"
          ))
        })
      }
    }) ## withr::with_options
  } ## for (.homogenous in ...)

  # time-varying covariates work with ODEs

  test_that("time varying covariates lhs", {
    # fmt: skip
    dfadvan <- data.frame(
      ID = c(
        1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L,
        1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L,
        2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L,
        2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L
      ),
      TIME = c(
        0L, 1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L, 11L, 12L, 12L, 13L, 14L, 15L,
        16L, 17L, 18L, 19L, 20L, 21L, 22L, 23L, 24L, 0L, 1L, 2L, 3L,
        4L, 5L, 6L, 7L, 8L, 9L, 10L, 11L, 12L, 12L, 13L, 14L, 15L, 16L,
        17L, 18L, 19L, 20L, 21L, 22L, 23L, 24L
      ), AMT = c(
        100L, 0L, 0L,
        0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 100L, 0L, 0L, 0L, 0L,
        0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 100L, 0L, 0L, 0L, 0L, 0L, 0L,
        0L, 0L, 0L, 0L, 0L, 0L, 100L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L,
        0L, 0L, 0L, 0L
      ), MDV = c(
        1L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L,
        0L, 0L, 0L, 0L, 1L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L,
        0L, 1L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 1L, 0L,
        0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L
      ), CLCR = c(
        120L, 120L,
        120L, 120L, 120L, 120L, 120L, 120L, 120L, 120L, 120L, 120L, 120L,
        120L, 120L, 120L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L,
        30L, 30L, 30L, 30L, 30L, 30L, 120L, 120L, 120L, 120L, 120L, 120L,
        120L, 120L, 120L, 120L, 120L, 120L, 120L, 120L, 120L, 120L, 120L,
        120L, 120L, 120L, 120L
      )
    )

    mod <- rxode2({
      CLpop <- 2 # clearance
      Vpop <- 10 # central volume of distribution
      CL <- CLpop * (CLCR / 100)
      V <- Vpop
    })

    mod2 <- rxode2({
      CLpop <- 2 # clearance
      Vpop <- 10 # central volume of distribution
      CL <- CLpop * (CLCR / 100)
      V <- Vpop
      d / dt(matt) <- 0
    })

    x1 <- rxSolve(mod, dfadvan, keep = "CL")
    x2 <- rxSolve(mod2, dfadvan, keep = "CL")
    expect_equal(x1$CL, x2$CL)
  })

  test_that("covariate columns behave the same in every storage mode (#1325)", {
    .covFlagData <- function(nRow, type) {
      flag <- rep(c(0, 1), length.out = nRow)
      data.frame(
        ID = rep(seq_len(nRow / 50), each = 50),
        TIME = rep(seq_len(50), times = nRow / 50),
        x = seq(-100, 0, length.out = nRow),
        flag = switch(type, double = as.double(flag), integer = as.integer(flag), logical = as.logical(flag)),
        EVID = 0,
        AMT = 0
      )
    }

    mod <- rxode2({
      slope <- slopeA * (1 - flag) + slopeB * flag
      eff <- slope * x
    })
    .pars <- c(slopeA = -0.9, slopeB = -1.29)
    .solve <- function(d) {
      rxSolve(mod, params = .pars, events = d, returnType = "data.frame")
    }

    # etTrans() carries every covariate as a double, whatever the column's
    # storage mode in the input data
    .trDouble <- rxode2::etTrans(.covFlagData(200, "double"), mod)
    expect_equal(typeof(.trDouble$flag), "double")
    for (.ty in c("integer", "logical")) {
      .tr <- rxode2::etTrans(.covFlagData(200, .ty), mod)
      expect_equal(typeof(.tr$flag), "double")
      expect_equal(.tr$flag, .trDouble$flag)
    }

    # ...and the model therefore sees identical values
    .refSolve <- .solve(.covFlagData(1000, "double"))
    for (.ty in c("integer", "logical")) {
      .cur <- .solve(.covFlagData(1000, .ty))
      expect_equal(.cur$slope, .refSolve$slope)
      expect_equal(.cur$eff, .refSolve$eff)
    }

    # the NA carry-forward/carry-back that fills a subject's first covariate
    # value reads the same coerced column, so an NA in an integer or logical
    # column resolves the same way an NA in a double column does
    .naData <- function(type) {
      d <- .covFlagData(200, type)
      d$flag[c(1, 2, 51)] <- NA
      d
    }
    .refNa <- .solve(.naData("double"))
    for (.ty in c("integer", "logical")) {
      expect_equal(.solve(.naData(.ty))$eff, .refNa$eff)
    }
  })

  test_that("non-double covariate columns stay linear in row count (#1325)", {
    skip_on_cran()
    skip_on_ci()
    # etTrans() used to coerce a covariate column to double once per output
    # row.  For an integer or logical column that is a whole-column allocation
    # and copy per row, which made rxSolve() quadratic in rows -- 20000 rows
    # cost ~14x a double column and 160000 rows ~90x.  A double column was
    # never copied, so it is the reference the other modes are held to.
    #
    # The threshold is deliberately loose (timing on a shared CI runner is
    # noisy) but the defect it guards against is an order of magnitude past
    # it; taking the minimum of a few repeats keeps a stray GC pause from
    # failing the check.  Each repeat times a batch of solves, since a single
    # double solve can read 0 elapsed on the Windows timer.
    .covFlagData <- function(nRow, type) {
      flag <- rep(c(0, 1), length.out = nRow)
      data.frame(
        ID = rep(seq_len(nRow / 50), each = 50),
        TIME = rep(seq_len(50), times = nRow / 50),
        x = seq(-100, 0, length.out = nRow),
        flag = switch(type, double = as.double(flag), integer = as.integer(flag), logical = as.logical(flag)),
        EVID = 0,
        AMT = 0
      )
    }

    mod <- rxode2({
      slope <- slopeA * (1 - flag) + slopeB * flag
      eff <- slope * x
    })
    .pars <- c(slopeA = -0.9, slopeB = -1.29)
    .solve <- function(d) {
      rxSolve(mod, params = .pars, events = d, returnType = "data.frame")
    }
    .minElapsed <- function(d, batches = 3L, reps = 10L) {
      min(vapply(
        seq_len(batches),
        function(i) {
          system.time(
            for (r in seq_len(reps)) {
              .solve(d)
            }
          )[["elapsed"]]
        },
        numeric(1)
      ))
    }

    invisible(.solve(.covFlagData(1000, "double"))) # compile the model first

    .nRow <- 20000
    .tDouble <- .minElapsed(.covFlagData(.nRow, "double"))
    expect_lt(.minElapsed(.covFlagData(.nRow, "integer")), 4 * .tDouble)
    expect_lt(.minElapsed(.covFlagData(.nRow, "logical")), 4 * .tDouble)
  })

  test_that("a CMT covariate stays linear in subject count (#1325)", {
    skip_on_cran()
    skip_on_ci()
    # CMT is the one covariate rxSolve() receives as an integer column, and the
    # per-subject copy into the solving buffer used to coerce the whole column
    # to double for each subject.  Hold it to an otherwise identical double
    # covariate: the two now run the same code, so the threshold only has to
    # absorb timing noise, and the defect it guards against was 3x or more.
    .cmtData <- function(nSub, nPer) {
      n <- nSub * nPer
      data.frame(
        ID = rep(seq_len(nSub), each = nPer),
        TIME = rep(seq_len(nPer), times = nSub),
        x = seq(-100, 0, length.out = n),
        zz = 1.0,
        CMT = 1L,
        EVID = 0,
        AMT = 0
      )
    }
    modCmt <- rxode2({
      eff <- slopeA * x + CMT
    })
    modDbl <- rxode2({
      eff <- slopeA * x + zz
    })
    .solve <- function(m, d) {
      rxSolve(m, params = c(slopeA = -0.9), events = d, returnType = "data.frame")
    }
    .minElapsed <- function(m, d, batches = 3L, reps = 5L) {
      min(vapply(
        seq_len(batches),
        function(i) {
          system.time(
            for (r in seq_len(reps)) {
              .solve(m, d)
            }
          )[["elapsed"]]
        },
        numeric(1)
      ))
    }

    # CMT reaches the model as the compartment number it holds
    .small <- .cmtData(4, 3)
    expect_equal(.solve(modCmt, .small)$eff, -0.9 * .small$x + 1)

    invisible(.solve(modDbl, .cmtData(4, 3))) # compile both models first

    .d <- .cmtData(20000, 3)
    expect_lt(.minElapsed(modCmt, .d), 2 * .minElapsed(modDbl, .d))
  })

  test_that("an NA covariate resolves from anywhere in the subject", {
    # A subject's invariant covariate value is filled by scanning that
    # subject's rows for a non-NA one.  The scan starts at the subject's LAST
    # row and walks backwards, so it has to reach a value that sits at the
    # subject's FIRST rows -- id 3 below is the case that pins that down.
    mod <- rxode2({
      eff <- 10 * flag
    })
    d <- data.frame(
      ID = rep(1:3, each = 4),
      TIME = rep(1:4, times = 3),
      flag = c(
        NA,
        NA,
        NA,
        NA, # nothing to find -> NA, with a warning
        NA,
        NA,
        7,
        7, # value at the last rows  -> found immediately
        5,
        5,
        NA,
        NA # value at the FIRST rows -> found by walking back
      ),
      EVID = 0,
      AMT = 0
    )

    expect_warning(
      .r <- rxSolve(mod, events = d, returnType = "data.frame"),
      "column 'flag' has only 'NA' values for id '1'"
    )
    expect_equal(.r$eff[.r$id == 1], rep(0, 4)) # warned about, then solved as 0
    expect_equal(.r$eff[.r$id == 2], rep(70, 4))
    expect_equal(.r$eff[.r$id == 3], rep(50, 4))

    # the per-id covariate table keeps the unresolvable value as NA
    expect_warning(
      .tr <- rxode2::etTrans(d, mod),
      "column 'flag' has only 'NA' values for id '1'"
    )
    expect_equal(attr(class(.tr), ".rxode2.lst")$cov1$flag, c(NA, 7, 5))
  })
})
