# A steady-state dose's f(), rate() and dur(), and their derivatives, are read
# with its own record, whatever another record holds at its time or after it
rxTest({
  .data <- function(rate, ii, amt = 80, tie = TRUE) {
    .d <- data.frame(
      time = c(0, 5, 5, 6, 8, 11),
      evid = c(0, 0, 1, 0, 0, 0),
      amt = c(0, 0, amt, 0, 0, 0),
      rate = c(0, 0, rate, 0, 0, 0),
      ii = c(0, 0, ii, 0, 0, 0),
      ss = c(0, 0, 1, 0, 0, 0),
      wt = c(45, 70, 50, 60, 40, 65)
    )
    if (tie) .d else .d[-2, ]
  }
  .solve <- function(m, p, d, ...) {
    as.data.frame(suppressWarnings(rxSolve(
      m,
      p,
      d,
      method = "dop853",
      atol = 1e-11,
      rtol = 1e-11,
      atolSens = 1e-11,
      rtolSens = 1e-11,
      ssAtol = 1e-11,
      ssRtol = 1e-11,
      maxSS = 2000,
      ...
    )))
  }
  .check <- function(txt, q, d, ...) {
    .m <- rxode2(txt)
    .s <- rxode2(txt, calcSens = q, eventSens = "jump")
    .p <- c(lk = -1.5, lf = -0.2, lr = 0.1)
    .h <- .p
    .l <- .p
    .h[q] <- .h[q] + 1e-4
    .l[q] <- .l[q] - 1e-4
    .fd <- (.solve(.m, .h, d, ...)$a - .solve(.m, .l, d, ...)$a) / 2e-4
    .r <- .solve(.s, .p, d, ...)
    .k <- .r$time > 5
    expect_equal(.r[[paste0("rx__sens_a_BY_", q, "__")]][.k], .fd[.k], tolerance = 1e-5)
  }

  test_that("d/dp of a lagged steady-state infusion's f() reads the dose's record", {
    .f <- "alag(a) <- 0.5\nf(a) <- exp(lf)*wt/50\nd/dt(a) <- -exp(lk)*a"
    .check(.f, "lf", .data(30, 7))
    .check(paste0("dur(a) <- 2.4*exp(lr)*wt/50\n", .f), "lf", .data(-2, 7), durAtDoseTime = TRUE)
  })

  test_that("the f() of a lagged steady-state modeled infusion reads the dose's record", {
    for (.in in list(list("dur(a) <- 2\n", -2), list("rate(a) <- 40\n", -1))) {
      .m <- rxode2(paste0("alag(a) <- 0.5\nf(a) <- wt/50\n", .in[[1]], "d/dt(a) <- -0.2*a"))
      expect_equal(
        .solve(.m, NULL, .data(.in[[2]], 8, 100))$a,
        .solve(.m, NULL, .data(.in[[2]], 8, 100), doseAtRecord = TRUE)$a
      )
      expect_equal(
        .solve(.m, NULL, .data(.in[[2]], 8, 100))$a[4:6],
        .solve(.m, NULL, .data(.in[[2]], 8, 100, tie = FALSE))$a[3:5]
      )
    }
  })

  test_that("the stop of a steady-state modeled rate() removes what its start added", {
    .r <- "f(a) <- exp(lf)\nrate(a) <- 25*exp(lr)*wt/50\nd/dt(a) <- -exp(lk)*a"
    for (.tie in c(TRUE, FALSE)) {
      .check(.r, "lr", .data(-1, 7, tie = .tie), covsInterpolation = "nocb", rateAtDoseTime = TRUE)
      .check(
        sub("rate\\(a\\) <- 25", "dur(a) <- 2", .r),
        "lr",
        .data(-2, 7, tie = .tie),
        covsInterpolation = "nocb",
        durAtDoseTime = TRUE
      )
    }
  })

  test_that("the end of a lagged steady-state modeled rate() moves with the f() of the dose's record", {
    .f <- "alag(a) <- 0.5\nf(a) <- exp(lf)*wt/50\nrate(a) <- 25*exp(lr)\nd/dt(a) <- -exp(lk)*a"
    for (.ii in c(7, 2)) {
      .check(.f, "lr", .data(-1, .ii), rateAtDoseTime = TRUE)
    }
  })

  test_that("the state a lagged steady-state infusion's f() reads moves by the right-hand side at the dose's record", {
    .txt <- "alag(a) <- 0.5*exp(ll)\ndur(a) <- 2\nf(a) <- exp(lf)/(1+0.01*a)\nd/dt(a) <- -exp(lk)*wt/50*a"
    .m <- rxode2(.txt)
    .s <- rxode2(.txt, calcSens = "ll", eventSens = "jump")
    .p <- function(h) c(lk = -1.5, lf = -0.2, ll = 0.1 + h)
    # the record at the dose's time sorts after it
    .d <- .data(-2, 7)[c(1, 3, 2, 4:6), ]
    .fd <- (.solve(.m, .p(1e-4), .d)$a - .solve(.m, .p(-1e-4), .d)$a) / 2e-4
    expect_equal(.solve(.s, .p(0), .d)$rx__sens_a_BY_ll__, .fd, tolerance = 1e-5)
  })

  test_that("the lag of a classic steady-state bolus moves it by the right-hand side at its arrival", {
    .txt <- "alag(a) <- 0.9*exp(ll)\nd/dt(a) <- -0.2*(wt/70)*a/(1 + 0.02*a)"
    .m <- rxode2(.txt)
    .s <- rxode2(.txt, calcSens = "ll", eventSens = "jump")
    for (.evid in c(110, 120)) {
      # wt changes between the record and the arrival
      .d <- data.frame(
        time = c(0, 6, 6.1, 8, 12),
        evid = c(101, .evid, 0, 0, 0),
        amt = c(100, 50, 0, 0, 0),
        ii = c(0, 12, 0, 0, 0),
        wt = c(70, 70, 90, 90, 90)
      )
      .f <- function(h) .solve(.m, c(ll = h), .d, covsInterpolation = "locf")$a
      .r <- .solve(.s, c(ll = 0), .d, covsInterpolation = "locf")
      expect_equal(.r$rx__sens_a_BY_ll__, (.f(1e-4) - .f(-1e-4)) / 2e-4, tolerance = 1e-5)
    }
  })

  test_that("an adjoint method's steady state has the f() of the dose's record", {
    .txt <- "f(a) <- exp(tf + b * wt)\nd/dt(a) <- -exp(tcl) * a / (1 + a / 50)"
    .p <- c(tf = -0.7, b = 0.01, tcl = log(0.3))
    .d <- data.frame(
      time = c(0, 0, 4, 9),
      evid = c(1, 0, 0, 0),
      amt = c(100, 0, 0, 0),
      ii = c(12, 0, 0, 0),
      ss = c(1, 0, 0, 0),
      wt = c(70, 90, 90, 90)
    )
    for (.dur in c(2, 18)) {
      for (.modeled in c(FALSE, TRUE)) {
        .e <- .d
        .e[[if (.modeled) "rate" else "dur"]] <- c(if (.modeled) -2 else .dur, 0, 0, 0)
        .t <- if (.modeled) paste0(.txt, "\ndur(a) <- ", .dur) else .txt
        .m <- rxode2(.t)
        .f <- function(q, h) {
          .q <- .p
          .q[q] <- .q[q] + h
          rxSolve(.m, .q, .e, atol = 1e-11, rtol = 1e-11, ssAtol = 1e-11, ssRtol = 1e-11, returnType = "data.frame")$a
        }
        .a <- rxSolveAdjointRk4(.t, .e, .p, names(.p), atol = 1e-9, rtol = 1e-9, ssAtol = 1e-10, ssRtol = 1e-10)
        for (.q in names(.p)) {
          .fd <- (.f(.q, 1e-4) - .f(.q, -1e-4)) / 2e-4
          # the f() of the dose's own window, after the steady state, is #2502
          .i <- if (.q == "tcl") 1:3 else 1L
          expect_equal(.a[[paste0("rx__sens_a_BY_", .q, "__")]][.i], .fd[.i], tolerance = 1e-3)
        }
      }
    }
  })
})
