rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The implicit and Rosenbrock drivers of the discrete adjoint evaluate each
  # stage at its own time (t + c_i h), and the Rosenbrock ones add the df/dt
  # term of a right-hand side that changes with time, as rxode2's ros4 does;
  # the transpose differentiates the same stages.  A locf, midpoint (read at a
  # step end as inside the interval) and linearly interpolated covariate, a
  # curved one under spline / pchip interpolation (smooth across records, so
  # every interval is non-autonomous) and a model reading t, per column against
  # Richardson finite differences.
  .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), wcl = 0.75)
  .obs <- c(1, 2, 4, 6, 8, 11, 13, 16, 24)
  # (two data doses: at an addl dose time a linearly interpolated covariate reads the previous
  # record's value, which also moves the plain solvers; that is a separate issue)
  .ev <- as.data.frame(et(amt = 100, cmt = "depot") |> et(amt = 100, cmt = "depot", time = 12) |> et(.obs))
  .ev$id <- 1L
  .ev$WT <- 70 * (1 + 0.05 * .ev$time)
  .cases <- list(
    covariate = "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*(WT/70)^wcl/exp(lv)*central",
    time = "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*(1 + 0.05*t)^wcl/exp(lv)*central"
  )
  for (.cn in names(.cases)) {
    for (.ip in c("locf", "midpoint", "linear", "spline", "pchip")) {
      if (.cn == "time" && .ip != "linear") {
        next
      }
      test_that(paste("discrete adjoint: stiff stages read their own time,", .cn, .ip), {
        skip_on_cran()
        .txt <- .cases[[.cn]]
        .ev <- .ev
        if (.ip %in% c("spline", "pchip")) {
          .ev$WT <- 70 * (1 + 0.3 * sin(.ev$time / 4))
        }
        .ref <- .adjFd(.txt, .ev, .p, covsInterpolation = .ip)
        .sc <- max(abs(unlist(.ref)))
        for (.m in c(
          "ros4s",
          "ros43s",
          "ros6s",
          "radauiia5s",
          "sdirk43s",
          "gauss6s",
          "iiic6s",
          "geng5s",
          "dop853s+ros4s"
        )) {
          .a <- rxSolveAdjointRk4(
            .txt,
            .ev,
            params = .p,
            calcSens = names(.p),
            method = .m,
            atol = 1e-10,
            rtol = 1e-10,
            covsInterpolation = .ip
          )
          for (.s in names(.ref)) {
            expect_lt(
              max(abs(.a[[.s]] - .ref[[.s]])) / max(abs(.ref[[.s]]), 1e-3 * .sc),
              1e-6,
              label = paste(.m, .s)
            )
          }
        }
      })
    }
  }

  # A fast absorption (ka = 30) makes compositeStiff() pick ros4 for the longer
  # intervals, so the composite's Rosenbrock steps carry the df/dt term (central
  # only: depot empties to ~0, where the reference is finite-difference noise)
  test_that("discrete adjoint: dop853s+ros4s takes the df/dt term on its ros4 steps", {
    skip_on_cran()
    .ps <- .p
    .ps["lka"] <- log(30)
    for (.cn in names(.cases)) {
      .txt <- .cases[[.cn]]
      .ref <- .adjFd(.txt, .ev, .ps, covsInterpolation = "linear")
      .sc <- max(abs(unlist(.ref)))
      .a <- rxSolveAdjointRk4(
        .txt,
        .ev,
        params = .ps,
        calcSens = names(.ps),
        method = "dop853s+ros4s",
        atol = 1e-10,
        rtol = 1e-10,
        covsInterpolation = "linear"
      )
      for (.s in grep("^rx__sens_central_", names(.ref), value = TRUE)) {
        expect_lt(
          max(abs(.a[[.s]] - .ref[[.s]])) / max(abs(.ref[[.s]]), 1e-3 * .sc),
          1e-6,
          label = paste(.cn, .s)
        )
      }
    }
  })

  for (.sw in c("(t > 12)", "(t >= 12)")) {
    test_that(paste("discrete adjoint: the steps at a switch of the right-hand side read their own side,", .sw), {
      skip_on_cran()
      .txt <- paste0(
        "d/dt(depot) = -(exp(lka) + ",
        .sw,
        ")*depot\n",
        "d/dt(central) = (exp(lka) + ",
        .sw,
        ")*depot - exp(lcl)/exp(lv)*central"
      )
      .p3 <- .p[c("lka", "lcl", "lv")]
      # dop853 sizes its steps to the switch, which is on a data record
      .ref <- .adjFd(.txt, .ev, .p3, method = "dop853")
      .sc <- max(abs(unlist(.ref)))
      for (.m in c("ros4s", "ros43s", "radauiia5s")) {
        .a <- rxSolveAdjointRk4(.txt, .ev, params = .p3, calcSens = names(.p3), method = .m, atol = 1e-10, rtol = 1e-10)
        for (.s in names(.ref)) {
          expect_lt(max(abs(.a[[.s]] - .ref[[.s]])) / .sc, 1e-6, label = paste(.m, .s))
        }
      }
    })
  }
})

rxTest({
  test_that("dop853s reads the nodes dop853 evaluates at: a switch at a model event time", {
    skip_on_cran()
    .txt <- "d/dt(cent) = -exp(lke)*cent\nmtime(m1) = 1.7\nd/dt(ce) = (t > m1)*cent - 0.3*ce"
    .ev <- et(amt = 100, cmt = "cent") |> et(c(0.93, 2.44, 4.71, 9.1))
    .r <- rxSolveAdjointRk4(
      .txt,
      .ev,
      params = c(lke = -1),
      calcSens = "lke",
      method = "dop853s",
      atol = 1e-10,
      rtol = 1e-10
    )
    # ce(t) = int_m1^t exp(-0.3 (t - u)) 100 exp(-k u) du
    .ce <- function(k, t) {
      ifelse(t > 1.7, 100 * exp(-0.3 * t) * (exp((0.3 - k) * t) - exp((0.3 - k) * 1.7)) / (0.3 - k), 0)
    }
    .fd <- (.ce(exp(-1 + 1e-5), .r$time) - .ce(exp(-1 - 1e-5), .r$time)) / 2e-5
    expect_lt(max(abs(.r$rx__sens_ce_BY_lke__ - .fd)) / max(abs(.fd)), 1e-6)
  })
})

# the largest number of steps the solve takes between two records: the smallest maxsteps that solves
.minSteps <- function(solve) {
  .ok <- function(n) !inherits(try(suppressWarnings(suppressMessages(solve(n))), silent = TRUE), "try-error")
  .lo <- 1L
  .hi <- 100000L
  while (.lo < .hi) {
    .mid <- (.lo + .hi) %/% 2L
    if (.ok(.mid)) .hi <- .mid else .lo <- .mid + 1L
  }
  .lo
}
rxTest({
  test_that("ros4s takes ros4's own steps: a stiff lagged bolus, and time that starts at 1000", {
    skip_on_cran()
    .grad <- function(txt, ev, p, cs) {
      rxSolveAdjointRk4(txt, ev, params = p, calcSens = cs, method = "ros4s", atol = 1e-10, rtol = 1e-10)
    }
    # fixed steps of 0.01 are long against the fast rate (1.2e4): they gave 2028 for 4.60
    .txt <- paste0(
      "d/dt(a) <- -1e4*exp(tka)*a + 1e2*b\n",
      "d/dt(b) <- 1e4*exp(tka)*a - 1e2*b - exp(tcl)*b/(1 + b/40)\n",
      "f(a) <- exp(tF)\nalag(a) <- exp(tlag)\n"
    )
    .r <- .grad(
      .txt,
      et(amt = 100, cmt = "a") |> et(c(0.93, 1.37, 2.44)),
      c(tka = 0.2, tcl = -1, tF = -0.3, tlag = -0.7),
      "tlag"
    )
    expect_equal(.r$rx__sens_b_BY_tlag__, c(4.598524, 4.497215, 4.227669), tolerance = 1e-5)
    # the solve starts at time 0: about 1e5 fixed steps before the dose
    .run <- function(t0) {
      .grad(
        "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*central",
        et(amt = 100, time = t0, cmt = "depot") |> et(t0 + c(0.5, 2, 8)),
        c(lka = 0.3, lcl = -2),
        c("lka", "lcl")
      )
    }
    .late <- .run(1000)
    .ref <- .run(0)
    for (.n in c("rx__sens_central_BY_lka__", "rx__sens_central_BY_lcl__")) {
      expect_equal(.late[[.n]], .ref[[.n]], tolerance = 1e-7, label = .n)
    }
    # ros4's steps, not fixed ones: about as many as the plain ros4 solve takes at these tolerances
    .txt <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*central"
    .e <- et(amt = 100, cmt = "depot") |> et(c(0.5, 2, 8))
    .p <- c(lka = 0.3, lcl = -2)
    .m <- rxode2(.txt)
    .ros4 <- .minSteps(function(n) rxSolve(.m, .p, .e, method = "ros4", atol = 1e-10, rtol = 1e-10, maxsteps = n))
    .ros4s <- .minSteps(function(n) {
      rxSolveAdjointRk4(.txt, .e, .p, names(.p), method = "ros4s", atol = 1e-10, rtol = 1e-10, maxsteps = n)
    })
    expect_equal(.ros4s / .ros4, 1, tolerance = 0.1)
  })
})
