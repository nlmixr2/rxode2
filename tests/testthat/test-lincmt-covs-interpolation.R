## linCmt() advances each interval between records with that interval's
## covariates, as an ODE solver integrating through it does: locf the start
## record's, nocb the end record's, midpoint their mean.  The equivalent ODE
## model is the reference.

# The linCmt() model and its ODE twin, ncmt compartments, with a depot when
# oral; cl and v carry time-varying covariates
.lccModels <- function(ncmt, oral) {
  .pars <- c("cl <- 3 * exp(0.5 * cv)", "v <- 30 * exp(0.2 * cv2)")
  if (ncmt >= 2) {
    .pars <- c(.pars, "q <- 4", "v2 <- 50")
  }
  if (ncmt >= 3) {
    .pars <- c(.pars, "q2 <- 2", "v3 <- 80")
  }
  if (oral) {
    .pars <- c(.pars, "ka <- 1.5")
  }
  .central <- paste0(
    "d/dt(central) <- ",
    if (oral) "ka * depot " else "",
    "- cl / v * central",
    if (ncmt >= 2) " - q / v * central + q / v2 * peripheral1" else "",
    if (ncmt >= 3) " - q2 / v * central + q2 / v3 * peripheral2" else ""
  )
  .ode <- c(
    if (oral) "d/dt(depot) <- -ka * depot",
    .central,
    if (ncmt >= 2) "d/dt(peripheral1) <- q / v * central - q / v2 * peripheral1",
    if (ncmt >= 3) "d/dt(peripheral2) <- q2 / v * central - q2 / v3 * peripheral2",
    "cp <- central / v"
  )
  list(
    lin = rxode2(paste(c(.pars, "cp <- linCmt()"), collapse = "\n")),
    ode = rxode2(paste(c(.pars, .ode), collapse = "\n"))
  )
}

# Two subjects, a dose at 0 and 12 h, hourly observations; each covariate
# steps more than once, at different times per subject
.lccEvents <- function(oral) {
  .t <- 0:36
  .one <- data.frame(
    id = 1,
    time = c(0, .t, 12),
    evid = c(1, rep(0, length(.t)), 1),
    amt = c(100, rep(0, length(.t)), 50)
  )
  .one <- .one[order(.one$time, -.one$evid), ]
  .two <- .one
  .two$id <- 2
  .one$cv <- ifelse(.one$time < 6, 0, ifelse(.one$time < 20, 1, -0.5))
  .one$cv2 <- ifelse(.one$time < 10, 0, 1)
  .two$cv <- ifelse(.two$time < 3, 0.5, ifelse(.two$time < 15, -1, 0))
  .two$cv2 <- ifelse(.two$time < 25, 1, 0)
  .ev <- rbind(.one, .two)
  .ev$cmt <- ifelse(.ev$evid == 1, if (oral) "depot" else "central", NA)
  .ev
}

# The largest relative difference between the linCmt() and ODE solves
.lccDiff <- function(models, events, interpolation) {
  .l <- as.data.frame(rxSolve(models$lin, events, covsInterpolation = interpolation, atol = 1e-12, rtol = 1e-12))
  .o <- as.data.frame(rxSolve(models$ode, events, covsInterpolation = interpolation, atol = 1e-12, rtol = 1e-12))
  .w <- .o$cp > 1e-8
  max(abs(.l$cp[.w] - .o$cp[.w]) / .o$cp[.w])
}

# A linCmtB() model with cl stepping by a covariate, plus a constant dcl to
# take finite differences in, giving cp and d(cp)/d(cl)
.lccSensModel <- function(ncmt, oral0) {
  .args <- sprintf("rx__PTR__, t, 1, %d, %d, %%d, %%d, 1, cl, v, q, vp, q2, vp2, ka", ncmt, oral0)
  suppressWarnings(rxode2(paste(
    c(
      "cl <- 2.1 * exp(0.5 * cv) + dcl",
      sprintf("cp=linCmtB(%s)", sprintf(.args, -1L, -1L)),
      sprintf("d0=linCmtB(%s)", sprintf(.args, -2L, 0L))
    ),
    collapse = "\n"
  )))
}

rxTest({
  test_that("linCmt() solves a time-varying covariate as the ODE does, for every model", {
    for (.ncmt in 1:3) {
      for (.oral in c(FALSE, TRUE)) {
        .m <- .lccModels(.ncmt, .oral)
        .ev <- .lccEvents(.oral)
        for (.ci in c("locf", "nocb", "midpoint")) {
          .lab <- paste(.ncmt, "cmt", if (.oral) "oral" else "iv", .ci)
          expect_lt(.lccDiff(.m, .ev, .ci), 1e-8, label = .lab)
        }
      }
    }
  })

  test_that("a model with linCmt() and ODEs solves the covariate as the ODE model does", {
    # the ODE solver integrates the ODEs, and the linear compartments are
    # advanced over each interval in one call afterwards
    .mix <- rxode2({
      ka <- 1.5
      v <- 30
      cl <- 3 * exp(0.5 * cv)
      cp <- linCmt()
      d / dt(eff) <- 0.1 * cp - 0.2 * eff
    })
    .ode <- rxode2({
      ka <- 1.5
      v <- 30
      cl <- 3 * exp(0.5 * cv)
      d / dt(depot) <- -ka * depot
      d / dt(central) <- ka * depot - cl / v * central
      cp <- central / v
      d / dt(eff) <- 0.1 * cp - 0.2 * eff
    })
    .ev <- .lccEvents(TRUE)
    .ev$cmt[.ev$evid == 1] <- "depot"
    for (.ci in c("locf", "nocb", "midpoint")) {
      .a <- as.data.frame(rxSolve(.mix, .ev, covsInterpolation = .ci, atol = 1e-12, rtol = 1e-12))
      .b <- as.data.frame(rxSolve(.ode, .ev, covsInterpolation = .ci, atol = 1e-12, rtol = 1e-12))
      .w <- .b$cp > 1e-8
      expect_lt(max(abs(.a$cp[.w] - .b$cp[.w]) / .b$cp[.w]), 1e-8, label = .ci)
      expect_lt(max(abs(.a$eff[.w] - .b$eff[.w]) / .b$eff[.w]), 1e-8, label = .ci)
    }
  })

  test_that("midpoint is the interval's mean when a record without a covariate is at its middle (#3096)", {
    # A lagged infusion's stop, and an addl repeat, have no wt and keep their
    # data time, here the middle of an interval linCmt() advances over
    .txt <- "cl <- 0.4 * wt\nv <- 2\nalag(central) <- 13\n"
    .ode <- rxode2(paste0(.txt, "d/dt(central) <- -cl / v * central\ncp <- central / v"))
    .lin <- list(
      linCmt = rxode2(paste0(.txt, "cp <- linCmt()")),
      mixed = rxode2(paste0(.txt, "cp <- linCmt()\nd/dt(eff) <- 0.1 * cp - 0.2 * eff"))
    )
    .solve <- function(m, ev, interp) {
      rxSolve(m, ev, covsInterpolation = interp, returnType = "data.frame", atol = 1e-12, rtol = 1e-12)$cp
    }
    .ss <- data.frame(
      time = c(2.5, 6, 22),
      evid = c(1, 1, 0),
      amt = c(100, 100, 0),
      rate = c(25, 0, 0),
      ss = c(0, 1, 0),
      ii = c(0, 12, 0),
      addl = 0,
      cmt = "central",
      wt = c(0.71, 0.78, 1.34)
    )
    .ev <- list(
      # the ss = 1 dose cancels the infusion, whose stop is at 6.5 in (6, 7)
      cancelled = .ss,
      # an infusion that is given, its stop at 16.5 in (16, 17)
      given = data.frame(
        time = c(0, 12.5, 16, 17, 32),
        evid = c(1, 1, 0, 0, 0),
        amt = c(50, 100, 0, 0, 0),
        rate = c(0, 25, 0, 0, 0),
        ss = 0,
        ii = 0,
        addl = 0,
        cmt = "central",
        wt = c(0.6, 0.71, 0.78, 3, 1.34)
      ),
      # an addl repeat at 16 in (15, 17)
      addl = data.frame(
        time = c(0, 11, 15, 17, 40),
        evid = c(1, 1, 0, 0, 0),
        amt = c(50, 100, 0, 0, 0),
        rate = 0,
        ss = 0,
        ii = c(0, 5, 0, 0, 0),
        addl = c(0, 1, 0, 0, 0),
        cmt = "central",
        wt = c(0.6, 0.71, 0.78, 3, 1.34)
      )
    )
    for (.e in names(.ev)) {
      for (.ci in c("locf", "nocb", "midpoint")) {
        .ref <- .solve(.ode, .ev[[.e]], .ci)
        for (.m in names(.lin)) {
          expect_equal(.solve(.lin[[.m]], .ev[[.e]], .ci), .ref, tolerance = 1e-8, label = paste(.e, .ci, .m))
        }
      }
    }
    expect_equal(.solve(.lin$linCmt, .ss, "midpoint"), .solve(.lin$linCmt, .ss[-1, ], "midpoint"), tolerance = 1e-10)
  })

  test_that("linCmt() refuses linear interpolation of a time-varying covariate (#1669)", {
    # a closed form keeps a parameter constant over an interval and cannot
    # follow the covariate's ramp, so "linear" would silently be "midpoint"
    .m <- .lccModels(1L, FALSE)
    .ev <- .lccEvents(FALSE)
    expect_error(
      rxSolve(.m$lin, .ev, covsInterpolation = "linear"),
      "'linear' interpolation of time-varying covariate"
    )
    expect_error(rxSolve(.m$ode, .ev, covsInterpolation = "linear"), NA)
    .lin <- rxode2({
      cl <- 1 * (wt / 70)^3
      v <- 10
      cp <- linCmt()
    })
    .ev2 <- data.frame(
      id = 1,
      time = c(0, 24),
      evid = c(1, 0),
      amt = c(100, 0),
      cmt = 1,
      wt = c(40, 120)
    )
    expect_error(rxSolve(.lin, .ev2, covsInterpolation = "linear"), "'wt'")
    # a declared linear() is refused under any covsInterpolation
    .linD <- rxode2({
      linear(wt)
      cl <- 1 * (wt / 70)^3
      v <- 10
      cp <- linCmt()
    })
    expect_error(rxSolve(.linD, .ev2), "'wt'")
    # a declared locf() overrides covsInterpolation = "linear"
    .linL <- rxode2({
      locf(wt)
      cl <- 1 * (wt / 70)^3
      v <- 10
      cp <- linCmt()
    })
    expect_error(rxSolve(.linL, .ev2, covsInterpolation = "linear"), NA)
    # a covariate that reaches the linCmt() parameters through other lines is
    # refused too
    .linI <- rxode2({
      k <- (wt / 70)^3
      if (k > 0) {
        cl <- 1 * k
      } else {
        cl <- 1
      }
      v <- 10
      cp <- linCmt()
    })
    expect_error(rxSolve(.linI, .ev2, covsInterpolation = "linear"), "'wt'")
    .linW <- rxode2({
      cl <- 1
      v <- 10
      i <- 0
      while (i < 1) {
        cl <- (wt / 70)^3
        i <- i + 1
      }
      cp <- linCmt()
    })
    expect_error(rxSolve(.linW, .ev2, covsInterpolation = "linear"), "'wt'")
    # ... or decides through a break which assignment reaches them
    .linB <- rxode2({
      v <- 10
      cl <- v / 10
      i <- 0
      while (i < 1) {
        if (wt > 70) {
          break
        }
        cl <- v / 5
        i <- i + 1
      }
      cp <- linCmt()
    })
    expect_error(rxSolve(.linB, .ev2, covsInterpolation = "linear"), "'wt'")
    # a linCmt() call in an if() condition
    .linC <- rxode2({
      cl <- 1 * (wt / 70)^3
      v <- 10
      if (linCmt() > 1) {
        y <- 1
      } else {
        y <- 0
      }
    })
    expect_error(rxSolve(.linC, .ev2, covsInterpolation = "linear"), "'wt'")
    # a covariate only in an ODE or an output line is solved, as the ODE
    # solver follows its ramp
    .mix <- rxode2({
      cl <- 1
      v <- 10
      cp <- linCmt()
      d/dt(eff) <- 0.1 * cp * wt / 70 - 0.2 * eff
      out <- cp * wt
    })
    .mixOde <- rxode2({
      cl <- 1
      v <- 10
      d/dt(central) <- -cl / v * central
      cp <- central / v
      d/dt(eff) <- 0.1 * cp * wt / 70 - 0.2 * eff
      out <- cp * wt
    })
    .ev4 <- data.frame(
      id = 1,
      time = c(0, 0:24),
      evid = c(1, rep(0, 25)),
      amt = c(100, rep(0, 25)),
      cmt = 1
    )
    .ev4$wt <- 40 + 80 * .ev4$time / 24
    .ev4$wt[.ev4$time > 0 & .ev4$time < 24] <- NA
    .a <- rxSolve(.mix, .ev4, covsInterpolation = "linear", atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    .b <- rxSolve(.mixOde, .ev4, covsInterpolation = "linear", atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    expect_equal(.a$eff, .b$eff, tolerance = 1e-6)
    expect_equal(.a$out, .b$out, tolerance = 1e-6)
    # a covariate constant within each subject is still accepted
    # (an NA record does not count as a change)
    .ev3 <- data.frame(
      id = c(1, 1, 1, 2, 2),
      time = c(0, 12, 24, 0, 24),
      evid = c(1, 0, 0, 1, 0),
      amt = c(100, 0, 0, 100, 0),
      cmt = 1,
      wt = c(40, NA, 40, 90, 90)
    )
    expect_error(
      .s <- rxSolve(.lin, .ev3, covsInterpolation = "linear", returnType = "data.frame"),
      NA
    )
    expect_equal(
      .s$cp,
      rxSolve(.lin, .ev3, covsInterpolation = "midpoint", returnType = "data.frame")$cp
    )
  })

  test_that("linCmt()'s sensitivities follow the interval's covariate", {
    .ev <- data.frame(id = 1, time = c(0, 0:30), evid = c(1, rep(0, 31)), amt = c(100, rep(0, 31)), cmt = 1)
    .ev$cv <- ifelse(.ev$time < 6, 0, ifelse(.ev$time < 15, 1, -0.5))
    .h <- 1e-5
    for (.cfg in list(c(1L, 0L), c(2L, 1L))) {
      .m <- .lccSensModel(.cfg[1], .cfg[2])
      .p <- c(
        v = 21,
        q = if (.cfg[1] >= 2) 3.3 else 0,
        vp = if (.cfg[1] >= 2) 43 else 0,
        q2 = 0,
        vp2 = 0,
        ka = if (.cfg[2] == 1L) 1.3 else 0
      )
      for (.ci in c("locf", "nocb")) {
        .lab <- paste(.cfg[1], "cmt oral", .cfg[2], .ci)
        .s0 <- rxSolve(.m, c(.p, dcl = 0), .ev, covsInterpolation = .ci, returnType = "data.frame")
        .sp <- rxSolve(.m, c(.p, dcl = .h), .ev, covsInterpolation = .ci, returnType = "data.frame")
        .sm <- rxSolve(.m, c(.p, dcl = -.h), .ev, covsInterpolation = .ci, returnType = "data.frame")
        .fd <- (.sp$cp - .sm$cp) / (2 * .h)
        .w <- abs(.fd) > 1e-6
        expect_lt(max(abs(.s0$d0[.w] - .fd[.w]) / abs(.fd[.w])), 1e-6, label = .lab)
      }
    }
  })
})
