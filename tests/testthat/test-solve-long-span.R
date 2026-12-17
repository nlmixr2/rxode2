rxTest({
  # depot(0) <- 5 decays over an empty span before the first dose at t0, and
  # both states sink through the subnormal range on the way.  A solve over that
  # span either matches the closed form or fails the subject with its reason;
  # it never returns NaN as a solution.
  .lsModel <- rxode2({
    depot(0) <- 5
    d/dt(depot) <- -ka * depot
    d/dt(center) <- ka * depot - k * center
  })
  .lsPar <- c(ka = 1.2, k = 0.2)

  # closed form: 5 in depot at time 0, then 100 at t0 and amt2 at t0 + 3
  .lsExact <- function(time, t0, amt2 = 50) {
    .ka <- .lsPar[["ka"]]
    .k <- .lsPar[["k"]]
    .depot <- 0 * time
    .center <- 0 * time
    for (.dose in list(c(0, 5), c(t0, 100), c(t0 + 3, amt2))) {
      .on <- time >= .dose[1]
      .dt <- pmax(time - .dose[1], 0)
      .depot <- .depot + .on * .dose[2] * exp(-.ka * .dt)
      .center <- .center +
        .on * .dose[2] * .ka / (.ka - .k) * (exp(-.k * .dt) - exp(-.ka * .dt))
    }
    list(depot = .depot, center = .center)
  }

  # the solve (or its error message), its warnings and the reason lines it
  # printed; tolerances tight enough to compare with the closed form at 1e-7
  .lsSolve <- function(method, t0, maxsteps, hmax = NA_real_) {
    .ev <- data.frame(
      id = 1L,
      time = t0 + c(0, 1, 3, 4, 6),
      amt = c(100, 0, 50, 0, 0),
      evid = c(1L, 0L, 1L, 0L, 0L),
      cmt = "depot"
    )
    .w <- capture_warnings(
      .o <- capture.output(
        .s <- tryCatch(
          rxSolve(
            .lsModel,
            .ev,
            params = .lsPar,
            method = method,
            atol = 1e-10,
            rtol = 1e-10,
            maxsteps = maxsteps,
            hmax = hmax,
            returnType = "data.frame"
          ),
          error = conditionMessage
        )
      )
    )
    list(s = .s, w = .w, reason = grep("^\\[", .o, value = TRUE))
  }

  .lsMatch <- function(method, t0, maxsteps = 70000L, hmax = NA_real_) {
    .lab <- paste(method, "t0 =", t0, "maxsteps =", maxsteps, "hmax =", deparse(hmax))
    .r <- .lsSolve(method, t0, maxsteps, hmax)
    expect_true(is.data.frame(.r$s), label = .lab)
    if (!is.data.frame(.r$s)) {
      return(invisible())
    }
    expect_identical(.r$s$time, t0 + c(1, 4, 6), label = .lab)
    .exact <- .lsExact(.r$s$time, t0)
    expect_equal(.r$s$depot, .exact$depot, tolerance = 1e-7, label = .lab)
    expect_equal(.r$s$center, .exact$center, tolerance = 1e-7, label = .lab)
    expect_identical(.r$w, character(0), label = .lab)
    expect_identical(.r$reason, character(0), label = .lab)
  }

  .lsFail <- function(method, t0, reasons, maxsteps = 70000L, hmax = NA_real_) {
    .lab <- paste(method, "t0 =", t0, "maxsteps =", maxsteps)
    .r <- .lsSolve(method, t0, maxsteps, hmax)
    expect_identical(.r$s, "could not solve the system", label = .lab)
    expect_identical(.r$w, character(0), label = .lab)
    expect_identical(
      .r$reason,
      paste0("[", reasons, "]: 1 warning(s) for subject(s): 1"),
      label = .lab
    )
  }

  test_that("liblsoda solves a span whose states decay through the subnormal range", {
    .lsMatch("liblsoda", 3000)
    .lsMatch("liblsoda", 1e4)
    # a computed hmax (NA or NULL) is floored so the 1e5 gap fits maxsteps
    # (#2494); an explicit hmax = 1 is not, so 1e5 needs more than maxsteps
    .lsMatch("liblsoda", 1e5)
    .lsMatch("liblsoda", 1e5, hmax = NULL)
    .lsFail(
      "liblsoda",
      1e5,
      c(
        "IDID=-1, excess work done on this call (perhaps wrong jt).",
        "[lsoda] 70000 steps taken before reaching tout"
      ),
      hmax = 1
    )
    .lsMatch("liblsoda", 1e5, maxsteps = 200000L)
  })

  test_that("lsoda solves a span whose states decay through the subnormal range", {
    .lsMatch("lsoda", 3000)
    .lsMatch("lsoda", 1e4)
    .lsMatch("lsoda", 1e5)
    .lsMatch("lsoda", 1e5, hmax = NULL)
    .lsFail("lsoda", 1e5, "IDID=-1, excess work done on this call (perhaps wrong jt).", hmax = 1)
    .lsMatch("lsoda", 1e5, maxsteps = 200000L)
  })

  test_that("dop853 solves a span whose states decay through the subnormal range", {
    .lsMatch("dop853", 3000)
    .lsMatch("dop853", 1e4)
    # the floored hmax fits 1e5 into 70000 steps; an explicit hmax = 1 does not
    .lsMatch("dop853", 1e5)
    .lsMatch("dop853", 1e5, hmax = NULL)
    .r <- .lsSolve("dop853", 1e5, 70000L, hmax = 1)
    expect_identical(.r$s, "could not solve the system")
    expect_identical(.r$w, character(0))
    expect_identical(length(.r$reason), 1L)
    # the x it stopped at depends on the steps taken before hmax caps them
    expect_match(
      .r$reason,
      "^\\[exit of dop853 at x = [0-9.e+]+, more than nmax = 70000 are needed\\]: 1 warning\\(s\\) for subject\\(s\\): 1$"
    )
    .lsMatch("dop853", 1e5, maxsteps = 200000L)
  })

  test_that("bdf and cvode solve a span whose states decay through the subnormal range", {
    # their RMS error norm reaches zero (and the f = 0 increment) before a
    # finite-difference increment can leave the normal range
    for (.method in c("bdf", "cvode")) {
      .lsMatch(.method, 3000)
      .lsMatch(.method, 1e4)
    }
  })

  test_that("abs fails the subject when its fixed step is outside AB8's stability interval", {
    # the step is the span over maxsteps; ka * step must stay under about 0.024
    .t0 <- c(3000, 1e4, 1e5)
    .nonFinite <- c("center", "depot, center", "depot, center")
    for (.i in seq_along(.t0)) {
      .lsFail(
        "abs",
        .t0[.i],
        c(
          paste0("solve error: non-finite state values after the failed step: ", .nonFinite[.i]),
          "solve error: the ODE solver failed (an exception, or a step it could not take)"
        )
      )
    }
    .lsMatch("abs", 3000, maxsteps = 200000L)
  })

  test_that("the span solves at the default tolerances with hmin = 0.001", {
    # 100 at t0 and again at t0 + 3; center is 62.104 and 115.04 at t0 + 1
    # and t0 + 4 for every t0
    for (.method in c("liblsoda", "lsoda", "dop853", "lsode")) {
      for (.t0 in c(1000, 3000, 1e4)) {
        .lab <- paste(.method, "t0 =", .t0)
        .ev <- et(amt = 100, time = .t0) |> et(amt = 100, time = .t0 + 3) |> et(.t0 + c(1, 4))
        .w <- capture_warnings(
          .o <- capture.output(
            .s <- as.data.frame(rxSolve(.lsModel, .lsPar, .ev, method = .method, hmin = 0.001))
          )
        )
        expect_identical(.w, character(0), label = .lab)
        expect_identical(.o, character(0), label = .lab)
        expect_identical(.s$time, .t0 + c(1, 4), label = .lab)
        expect_equal(.s$center, .lsExact(.s$time, .t0, amt2 = 100)$center, tolerance = 1e-5, label = .lab)
      }
    }
  })

  # the solve, which must give no warning and print no reason line
  .lsGrid <- function(model, events, method, ...) {
    .w <- capture_warnings(
      .o <- capture.output(
        .s <- rxSolve(model, events, method = method, returnType = "data.frame", ...)
      )
    )
    expect_identical(.w, character(0), label = method)
    expect_identical(.o, character(0), label = method)
    .s
  }

  test_that("an observed washout solves while its states decay through the subnormal range", {
    # depot = exp(-2 t) is subnormal from t = 355 and zero from t = 373, and
    # central = 2 (exp(-t) - exp(-2 t)) from t = 710 and t = 746
    .m <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - k * central
    })
    .t <- seq(0, 1500, by = 1)
    .ev <- et(amt = 1, cmt = "depot") |> et(.t)
    .central <- 2 * (exp(-.t) - exp(-2 * .t))
    for (.method in c("liblsoda", "lsoda", "dop853", "lsode", "bdf", "cvode")) {
      .s <- .lsGrid(.m, .ev, .method, params = c(ka = 2, k = 1))
      expect_identical(.s$time, .t, label = .method)
      # within a few times the default rtol = 1e-6 near the peak and atol = 1e-8
      # in the tail
      expect_lt(max(abs(.s$depot - exp(-2 * .t))), 3e-6, label = .method)
      expect_lt(max(abs(.s$central - .central)), 3e-6, label = .method)
      expect_lt(max(abs(.s$central - .central)[.t >= 30]), 3e-8, label = .method)
    }
  })

  test_that("a one-state decay observed hourly to t = 800 solves", {
    .m <- rxode2({
      d/dt(x) <- -x
    })
    .t <- seq(0, 800, by = 1)
    for (.method in c("liblsoda", "lsoda", "dop853", "lsode", "bdf", "cvode")) {
      .s <- .lsGrid(.m, et(.t), .method, inits = c(x = 1))
      expect_identical(.s$time, .t, label = .method)
      expect_lt(max(abs(.s$x - exp(-.t))), 3e-6, label = .method)
      expect_lt(max(abs(.s$x - exp(-.t))[.t >= 30]), 3e-8, label = .method)
    }
  })
})
