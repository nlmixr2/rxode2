rxTest({
  # A modeled lag time that reads a covariate which changes between the dose record and the dose's landing: the forward
  # solve reads alag() at the dose's own record (its covariates), so the derivative of the landing time must read the
  # same values.  The seeded liblsodaadj gradient against fourth-order central differences of the plain model.
  .base <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl-lv)*central"
  .p0 <- c(lka = log(1.2), lcl = log(3), lv = log(30))
  .obs <- c(0.5, 1, 2, 4, 6, 8, 12, 16, 23)
  .mkS <- function(extra, cs, p) {
    .txt <- paste0(.base, extra)
    .x <- .rxAdjointExpand(.txt, cs, slots = FALSE)
    .m <- rxode2(.x$text)
    .jm <- .rxAdjointVjpModel(.m, .x$jacComp$text)
    list(
      txt = .txt,
      cs = cs,
      p = p,
      x = .x,
      m = .m,
      plain = rxode2(.txt),
      jl = list(model = .jm, row = .x$jacComp$row, col = .x$jacComp$col, val = .x$jacComp$val)
    )
  }
  .evFun <- function(wt, nsub = 1L, rate = NULL) {
    do.call(
      rbind,
      lapply(seq_len(nsub), function(i) {
        .d <- as.data.frame(
          et(amt = 320 * (1 + 0.05 * i), cmt = "depot") |> et(time = 8, amt = 160, cmt = "depot") |> et(.obs)
        )
        if (!is.null(rate)) {
          .d$rate <- ifelse(.d$evid == 0, 0, rate)
        }
        .d$WT <- wt(.d$time)
        .d$id <- i
        .d
      })
    )
  }
  .cover <- function(n, nsub = 1L) {
    set.seed(2)
    lapply(seq_len(nsub), function(i) matrix(rnorm(n * 2), n, 2))
  }
  .seeded <- function(S, ev, cv, ..., method = "liblsodaadj") {
    .rxAdjointSeeded(
      S$m,
      S$p,
      ev,
      NULL,
      S$x$np,
      method = method,
      atol = 1e-10,
      rtol = 1e-10,
      ssAtol = 1e-10,
      ssRtol = 1e-10,
      maxSS = 100000L,
      passes = list(list(cv)),
      jac = S$jl,
      ...
    )
  }
  # the gradient of sum(cover * (depot, central)) over the observations by central differences (Richardson, 4th order)
  .fd <- function(S, ev, cv, ...) {
    .f <- function(p) {
      .s <- as.data.frame(rxSolve(S$plain, p, ev, atol = 1e-13, rtol = 1e-13, ...))
      .s <- .s[.s$time %in% .obs, ]
      sum(cv * as.matrix(.s[, c("depot", "central")]))
    }
    vapply(
      S$cs,
      function(n) {
        .h <- 1e-4 * max(1, abs(S$p[[n]]))
        .d <- function(h) {
          .a <- S$p
          .b <- S$p
          .a[n] <- .a[n] + h
          .b[n] <- .b[n] - h
          (.f(.a) - .f(.b)) / (2 * h)
        }
        (4 * .d(.h / 2) - .d(.h)) / 3
      },
      numeric(1)
    )
  }
  .expectGrad <- function(S, wt, ..., rate = NULL) {
    .ev <- .evFun(wt, rate = rate)
    .cv <- .cover(length(.obs))
    .r <- .seeded(S, .ev, .cv, ...)
    expect_identical(as.integer(.r$ok), 1L)
    .g <- as.numeric(.r$grad[[1]][[1]])
    .ref <- .fd(S, .ev, .cv[[1]], ...)
    expect_lt(max(abs(.g - .ref) / pmax(abs(.ref), 1e-8 * max(abs(.ref)))), 1e-5)
  }
  .SW <- .mkS("\nalag(depot) = exp(tlag)*(1+0.05*WT)", c(names(.p0), "tlag"), c(.p0, tlag = log(0.7)))

  test_that("a modeled lag time reading a covariate that changes before the dose lands", {
    skip_on_cran()
    for (.ip in c("locf", "nocb", "linear", "midpoint")) {
      # the dose at 0 lands near 3.6, after the covariate changes at 1; the second dose lands after t = 10
      .expectGrad(.SW, function(t) ifelse(t < 1, 60, 90), covsInterpolation = .ip)
      .expectGrad(.SW, function(t) 60 + 0 * t, covsInterpolation = .ip)
    }
    # the change before the record, and at every record
    .expectGrad(.SW, function(t) ifelse(t < 0.2, 60, 90))
    .expectGrad(.SW, function(t) 60 + 3 * t)
  })

  test_that("a fixed-rate infusion whose lag time reads a covariate that changes before it starts", {
    skip_on_cran()
    .expectGrad(.SW, function(t) ifelse(t < 1, 60, 90), rate = 160)
  })

  test_that("the one-step adjoints read a changing lag covariate at each dose's record", {
    skip_on_cran()
    .wt <- function(t) 1 + t / 12
    .S <- .mkS("\nalag(depot) = exp(tlag)*WT", c(names(.p0), "tlag"), c(.p0, tlag = log(0.37)))
    .bolus <- as.data.frame(et(amt = 320, cmt = "depot") |> et(time = 12, amt = 160, cmt = "depot") |> et(.obs))
    .inf <- .bolus
    .inf$rate <- ifelse(.inf$evid == 0, 0, 160)
    .cv <- .cover(length(.obs))
    # with doseAtRecord an infusion's stop reads alag() at its start's record, otherwise at its own
    for (.case in list(list(.bolus, FALSE), list(.inf, FALSE), list(.inf, TRUE))) {
      .ev <- .case[[1]]
      .ev$WT <- .wt(.ev$time)
      .ref <- .fd(.S, .ev, .cv[[1]], doseAtRecord = .case[[2]])
      for (.m in c("liblsodaadj", "dop853s", "rk4s", "ros4s", "ros6s", "ros43s", "radauiia5s", "sdirk43s", "gauss6s")) {
        .r <- .seeded(.S, .ev, .cv, method = .m, doseAtRecord = .case[[2]])
        expect_identical(as.integer(.r$ok), 1L)
        .g <- as.numeric(.r$grad[[1]][[1]])
        .rel <- abs(.g - .ref) / pmax(abs(.ref), 1e-8 * max(abs(.ref)))
        # the lag column, the one read at the dose's record
        expect_lt(.rel[4], 1e-5, label = .m)
        # ros4s and ros43s take fixed steps here: their own flow is off by up to 1e-3 in the other columns
        expect_lt(max(.rel), if (.m %in% c("ros4s", "ros43s")) 2e-3 else 1e-4, label = .m)
      }
    }
  })

  test_that("a modeled lag time reading a covariate, with a bioavailability that reads one too", {
    skip_on_cran()
    .S <- .mkS(
      "\nf(depot) = exp(tf)*(1+0.05*WT)\nalag(depot) = exp(tlag)*(1+0.05*WT)",
      c(names(.p0), "tf", "tlag"),
      c(.p0, tf = -0.3, tlag = log(0.7))
    )
    .expectGrad(.S, function(t) ifelse(t < 1, 60, 90))
    # the landing time moves with the lag: f() is read where the dose lands, so an interpolated covariate's slope there
    # adds to the derivative of the amount that lands
    for (.ip in c("locf", "nocb", "linear", "midpoint")) {
      .expectGrad(.S, function(t) 60 + 3 * t, covsInterpolation = .ip)
    }
  })

  test_that("f() reading a covariate that changes at a record just after a lagged dose lands", {
    skip_on_cran()
    .S <- .mkS(
      "\nf(depot) = exp(tf)*(1+0.05*WT)\nalag(depot) = exp(tlag)*(1+0.05*WT)",
      c(names(.p0), "tf", "tlag"),
      c(.p0, tf = -0.3, tlag = log(0.7))
    )
    # the dose at 0 lands at 0.7*(1 + 0.05*60) = 2.8; WT steps at a record 1e-3 later (row 4, weight 0), inside the
    # time-difference stencil of the landing: a step covariate adds nothing there, a linear one its own interval's slope
    .ev <- as.data.frame(et(amt = 320, cmt = "depot") |> et(time = 8, amt = 160, cmt = "depot") |> et(c(.obs, 2.801)))
    .ev$WT <- ifelse(.ev$time < 2.801, 60, 90)
    .cv <- .cover(length(.obs))[[1]]
    .cv2 <- rbind(.cv[1:3, ], 0, .cv[4:nrow(.cv), ])
    for (.ip in c("locf", "nocb", "linear", "midpoint")) {
      .r <- .seeded(.S, .ev, list(.cv2), covsInterpolation = .ip)
      expect_identical(as.integer(.r$ok), 1L)
      .g <- as.numeric(.r$grad[[1]][[1]])
      .ref <- .fd(.S, .ev, .cv, covsInterpolation = .ip)
      expect_lt(max(abs(.g - .ref) / pmax(abs(.ref), 1e-8 * max(abs(.ref)))), 1e-5)
    }
  })

  test_that("the gradient with a changing lag covariate is the same on 1 and 4 threads", {
    skip_on_cran()
    .ev <- .evFun(function(t) ifelse(t < 1, 60, 90), 4L)
    .cv <- .cover(length(.obs), 4L)
    .g1 <- .seeded(.SW, .ev, .cv, cores = 1L)
    .g4 <- .seeded(.SW, .ev, .cv, cores = 4L)
    expect_identical(.g4$grad, .g1$grad)
    expect_identical(.g4$ok, .g1$ok)
  })

  test_that("a modeled rate or duration reading a changing covariate is refused, not computed", {
    skip_on_cran()
    .S <- .mkS("\ndur(depot) = exp(tdur)*(1+0.05*WT)", c(names(.p0), "tdur"), c(.p0, tdur = log(0.6)))
    .ev <- .evFun(function(t) ifelse(t < 1, 60, 90))
    .ev$rate <- ifelse(.ev$evid == 0, 0, -2)
    expect_error(.seeded(.S, .ev, .cover(length(.obs))), "modeled dur\\(\\) that can change during an infusion")
  })

  test_that("a fixed-rate infusion stop takes the lag its start moves it with", {
    skip_on_cran()
    .wt <- function(t) 1 + t / 12
    .p <- c(.p0, tlag = log(0.37))
    .cv <- .cover(length(.obs))
    .inf <- function(t0, amt, rate) data.frame(time = t0, amt = amt, rate = rate, evid = 1L, cmt = "depot")
    .make <- function(...) {
      .ev <- rbind(..., data.frame(time = .obs, amt = 0, rate = 0, evid = 0L, cmt = "depot"))
      .ev <- .ev[order(.ev$time, -.ev$evid), ]
      .ev$WT <- .wt(.ev$time)
      .ev
    }
    .one <- .make(.inf(0, 320, 160))
    .two <- .make(.inf(0, 320, 160), .inf(12, 160, 160))
    .over <- .make(.inf(0, 320, 160), .inf(1, 160, 80))
    # with f() the stop is set again from the start's lagged time; a lag reading t is read at the start's time
    .cases <- list(
      list("\nf(depot) = 1\nalag(depot) = exp(tlag)*WT", list(.one, .two, .over)),
      list("\nalag(depot) = exp(tlag)*(1+t/12)", list(.one, .two, .over))
    )
    for (.case in .cases) {
      .S <- .mkS(.case[[1]], names(.p), .p)
      for (.ev in .case[[2]]) {
        .ref <- .fd(.S, .ev, .cv[[1]])
        for (.m in c("dop853s", "rk4s", "ros4s", "radauiia5s")) {
          .r <- .seeded(.S, .ev, .cv, method = .m)
          expect_identical(as.integer(.r$ok), 1L)
          .g <- as.numeric(.r$grad[[1]][[1]])
          .rel <- abs(.g - .ref) / pmax(abs(.ref), 1e-8 * max(abs(.ref)))
          expect_lt(.rel[4], 1e-5, label = .m)
          # ros4s takes fixed steps here: judged against the largest column, since one column is near zero (the error falls
          # five-fold with a five-fold smaller hmin)
          .err <- if (.m == "ros4s") abs(.g - .ref) / max(abs(.ref)) else .rel
          expect_lt(max(.err), if (.m == "ros4s") 1e-3 else 1e-4, label = .m)
        }
      }
    }
  })

  test_that("a fixed-duration infusion with a lag reading time or a covariate", {
    skip_on_cran()
    .p <- c(.p0, tlag = log(0.37))
    .cv <- .cover(length(.obs))
    .ev <- as.data.frame(
      et(amt = 320, dur = 2, cmt = "depot") |> et(time = 12, amt = 160, dur = 2, cmt = "depot") |> et(.obs)
    )
    .ev$WT <- 1 + .ev$time / 12
    # without doseAtRecord the solve reads the stop's alag() at the stop's own record
    for (.lag in c("exp(tlag)*(1+t/12)", "exp(tlag)*WT")) {
      .S <- .mkS(paste0("\nalag(depot) = ", .lag), names(.p), .p)
      for (.dar in c(FALSE, TRUE)) {
        .ref <- .fd(.S, .ev, .cv[[1]], doseAtRecord = .dar)
        for (.m in c("dop853s", "rk4s", "ros4s", "radauiia5s")) {
          .r <- .seeded(.S, .ev, .cv, method = .m, doseAtRecord = .dar)
          expect_identical(as.integer(.r$ok), 1L)
          .g <- as.numeric(.r$grad[[1]][[1]])
          .rel <- abs(.g - .ref) / pmax(abs(.ref), 1e-8 * max(abs(.ref)))
          expect_lt(.rel[4], 1e-5, label = paste(.m, .lag, .dar))
          expect_lt(max(.rel), if (.m == "ros4s") 2e-3 else 1e-4, label = paste(.m, .lag, .dar))
        }
      }
    }
  })

  test_that("a lag of exactly 0: nocb / midpoint have no derivative when f()'s covariate changes after the record", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .txt <- "d/dt(depot) <- -ka*depot\nalag(depot) <- lg\nf(depot) <- exp(tf)*cov\nd/dt(central) <- ka*depot - k*central\n"
    .p <- c(ka = 1, k = 0.2, tf = 0, lg = 0)
    .d <- data.frame(
      time = c(0, 5, 7, 9),
      evid = c(0, 1, 0, 0),
      amt = c(0, 100, 0, 0),
      cov = c(1, 1, 2, 2),
      cmt = "depot"
    )
    for (.m in c("dop853s", "liblsodaadj")) {
      .lg <- function(i) {
        suppressWarnings(
          rxSolveAdjointRk4(.txt, .d, .p, names(.p), .m, atol = 1e-10, rtol = 1e-10, covsInterpolation = i)
        )$rx__sens_central_BY_lg__
      }
      expect_true(all(is.nan(.lg("nocb"))), label = .m)
      expect_true(all(is.nan(.lg("midpoint"))), label = .m)
      expect_true(all(is.finite(.lg("locf"))), label = .m)
    }
  })
})
