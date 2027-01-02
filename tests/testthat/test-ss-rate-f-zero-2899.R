rxTest({
  # f() scales the duration of an infusion given by its rate, so f() = 0 leaves an
  # infusion that lasts no time and gives nothing; at steady state its rate
  # accumulated (rxode2#2899)
  .obs <- c(0.5, 1, 10, 30, 61, 160)
  .ode <- "\nd/dt(depot) <- 2 - 0.1*depot\ndepot(0) <- 3\nn <- dosenum()\ntl <- tlast()"
  .mod <- function(lag = NULL, type = "") {
    rxode2(paste0("f(depot) <- 0", type, if (!is.null(lag)) paste0("\nalag(depot) <- ", lag), .ode))
  }
  .ev <- function(..., ss = 1) {
    et(time = 0, amt = 100, cmt = "depot", ss = ss, ii = 24, addl = 1, ...) |>
      et(.obs)
  }
  .solve <- function(m, e, ...) {
    rxSolve(m, e, returnType = "data.frame", atol = 1e-10, rtol = 1e-10, ...)
  }

  test_that("a data rate with f() = 0 solves as a data duration with f() = 0", {
    for (.lag in list(NULL, 0, 5, 24, 30)) {
      .m <- .mod(.lag)
      for (.ss in 1:3) {
        expect_no_warning(.r <- .solve(.m, .ev(rate = 10, ss = .ss)))
        expect_equal(.r, .solve(.m, .ev(dur = 10, ss = .ss)), tolerance = 1e-6)
      }
    }
  })

  test_that("a modeled rate() with f() = 0 gives nothing", {
    for (.lag in list(NULL, 5, 30)) {
      expect_no_warning(.r <- .solve(.mod(.lag, "\nrate(depot) <- 10"), .ev(rate = -1)))
      expect_equal(.r$depot, rep(20, length(.obs)), tolerance = 1e-5)
    }
  })

  test_that("f() = 0 gives nothing in every kind of solver and with a fixed dose count", {
    .m <- .mod()
    .e <- .ev(rate = 10)
    for (.method in c("liblsoda", "lsoda", "dop853", "rk4", "ros4", "cvode")) {
      expect_equal(.solve(.m, .e, method = .method)$depot, rep(20, 6), tolerance = 1e-5, label = .method)
    }
    .z <- rxode2("f(depot) <- 0\nd/dt(depot) <- -0.1*depot")
    expect_equal(.solve(.z, .e, minSS = 5, maxSS = 5)$depot, rep(0, 6))
    expect_equal(.solve(.z, .e, ssReset = TRUE)$depot, rep(0, 6))
    expect_equal(.solve(.z, .e, method = "indLin")$depot, rep(0, 6))
  })

  test_that("an ss = 2 rate with f() = 0 leaves the running regimen alone", {
    .m <- rxode2("f(depot) <- (t < 2)\nd/dt(depot) <- -0.1*depot")
    .t <- c(1, 3, 10, 30)
    .e <- et(time = 0, amt = 50, cmt = "depot") |>
      et(time = 2, amt = 100, rate = 10, cmt = "depot", ss = 2, ii = 24) |>
      et(.t)
    expect_equal(.solve(.m, .e)$depot, 50 * exp(-0.1 * .t), tolerance = 1e-6)
  })

  test_that("a record at the time of the dose cancels the stop of an f() = 0 rate", {
    .m <- rxode2("f(d) <- 0\nf(td) <- 0\nd/dt(d) <- -1.2*d\nd/dt(td) <- -1.2*td")
    .one <- et(amt = 100, rate = 20, ii = 12, ss = 1, cmt = "d", time = 0)
    .two <- et(amt = 100, rate = 20, ii = 12, ss = 2, cmt = "d", time = 0)
    .cases <- list(
      off = .one |> et(time = 0, evid = 2, cmt = "-d"),
      bolus = .one |> et(amt = 100, ii = 12, ss = 2, cmt = "td", time = 0),
      rate = .one |> et(amt = 100, rate = 20, ii = 12, ss = 2, cmt = "td", time = 0),
      ss2 = .two |> et(amt = 100, rate = 20, ii = 12, ss = 2, cmt = "td", time = 0)
    )
    for (.n in names(.cases)) {
      for (.method in c("liblsoda", "lsoda", "dop853", "ros4", "rk4", "cvode")) {
        .s <- .solve(.m, .cases[[.n]] |> et(c(1, 4, 20)), method = .method)
        expect_equal(c(.s$d, .s$td), rep(0, 6), label = paste(.n, .method))
      }
    }
  })

  test_that("linCmt() gives nothing with f() = 0", {
    for (.lag in c(0, 5, 30)) {
      .m <- rxode2(paste0("cl <- 1\nvc <- 10\nf(central) <- 0\nalag(central) <- ", .lag, "\ncp <- linCmt(cl, vc)"))
      .e <- et(time = 0, amt = 100, rate = 10, cmt = "central", ss = 1, ii = 24) |> et(.obs)
      expect_equal(.solve(.m, .e)$cp, rep(0, 6))
      expect_equal(.solve(.m, .e, minSS = 5, maxSS = 5)$cp, rep(0, 6))
    }
  })

  test_that("linCmt() with drug on board and f() = 0 solves as a data duration", {
    for (.cl in c(0.05, 1)) {
      .txt <- paste0("cl <- ", .cl, "\nvc <- 10\nka <- 1\nf(central) <- 0")
      .m <- rxode2(paste0(.txt, "\ncp <- linCmt(cl, vc, ka)"))
      .mr <- rxode2(paste0(.txt, "\nrate(central) <- 10\ncp <- linCmt(cl, vc, ka)"))
      for (.ss in 1:3) {
        .e <- function(...) {
          et(time = 0, amt = 100, cmt = "depot") |>
            et(time = 3, amt = 100, ii = 24, ss = .ss, cmt = "central", ...) |>
            et(c(1, 2, 4, 10))
        }
        .ref <- .solve(.m, .e(dur = 10))$cp
        expect_equal(.solve(.m, .e(rate = 10))$cp, .ref, tolerance = 1e-6)
        expect_equal(.solve(.mr, .e(rate = -1))$cp, .ref, tolerance = 1e-6)
      }
    }
  })

  test_that("the f() sensitivities at f() = 0 match those at f() > 0", {
    .p <- c(ka = 1.3, ke = 0.2, fp = 0, lg = 0.7)
    .body <- "\nd/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - ke*central"
    for (.lag in c("", "\nalag(depot) <- lg", "\nalag(depot) <- lg + 6")) {
      .m <- rxode2(paste0("f(depot) <- fp", .lag, .body), calcSens = c("fp", "ke"), calcSens2 = c("fp", "ke"))
      for (.ss in 1:2) {
        .e <- et(time = 0, amt = 100, rate = 50, ii = 6, ss = .ss, cmt = "depot") |>
          et(c(0.32, 1.71, 3.31, 5.21, 8.91))
        .sens <- function(fp) {
          .p["fp"] <- fp
          .s <- .solve(.m, .e, params = .p, ssAtol = 1e-11, ssRtol = 1e-11)
          as.matrix(.s[, grep("^rx__sens_central", names(.s))])
        }
        .s0 <- .sens(0)
        .s1 <- .sens(1e-6)
        expect_gt(max(abs(.s1)), 1)
        expect_lt(max(abs(.s0 - .s1)) / max(abs(.s1)), 1e-4)
      }
    }
  })

  test_that("adjoint sensitivities of the other parameters are right at f() = 0", {
    .body <- "\nd/dt(depot) <- 2 - ka*depot\nd/dt(center) <- ka*depot - k*center"
    .e <- et(amt = 100, rate = 20, ii = 12, ss = 1, cmt = "depot") |> et(c(1, 8, 20))
    for (.lag in c("", "\nalag(depot) <- 0", "\nalag(depot) <- 3", "\nalag(depot) <- 15")) {
      for (.method in c("ros4s", "dop853s", "liblsodaadj")) {
        .a <- rxSolveAdjointRk4(
          paste0("f(depot) <- 0", .lag, .body),
          .e,
          params = c(ka = 1.2, k = 0.2),
          calcSens = c("ka", "k"),
          method = .method
        )
        # center = 2/k at steady state
        expect_equal(.a$rx__sens_center_BY_k__, rep(-50, 3), tolerance = 1e-3, label = paste(.method, .lag))
        expect_equal(.a$rx__sens_center_BY_ka__, rep(0, 3), tolerance = 1e-3, label = paste(.method, .lag))
      }
    }
  })

  test_that("the one-step adjoints keep dF/dp of a modeled rate() at f() = 0", {
    .t <- paste0(
      "f(depot) <- fp\nrate(depot) <- 20\nd/dt(depot) <- -ka*depot",
      "\nd/dt(center) <- ka*depot - k*center"
    )
    .p <- c(ka = 1.2, k = 0.2, fp = 0)
    for (.ss in 1:2) {
      .e <- et(amt = 100, rate = -1, ii = 12, ss = .ss, cmt = "depot") |> et(c(1, 4, 9, 11.9))
      .f <- .solve(rxode2(.t, calcSens = "fp"), .e, params = .p)$rx__sens_center_BY_fp__
      for (.method in c("ros4s", "dop853s")) {
        # this solve warns for any steady-state dose with an f() parameter
        .a <- withCallingHandlers(
          rxSolveAdjointRk4(.t, .e, params = .p, calcSens = "fp", method = .method),
          warning = function(w) {
            if (grepl("steady state did not converge", conditionMessage(w))) {
              invokeRestart("muffleWarning")
            }
          }
        )
        expect_equal(.a$rx__sens_center_BY_fp__, .f, tolerance = 1e-3, label = paste(.method, .ss))
      }
    }
  })
})
