rxTest({
  # A modeled alag() (or rate()/dur()) that reads what the doses before it left:
  # the states, the dose history, or covariates that move with a lagged dose.
  # The reference is central differences of a tight dop853 solve, at times clear
  # of every landing time.
  .solve <- function(m, p, ev, ...) {
    rxSolve(m, p, ev, method = "dop853", atol = 1e-12, rtol = 1e-12, returnType = "data.frame", ...)
  }
  .fd <- function(m, p, ev, q, col, ...) {
    .h <- 1e-5
    .a <- p
    .a[q] <- .a[q] + .h
    .b <- p
    .b[q] <- .b[q] - .h
    (.solve(m, .a, ev, ...)[[col]] - .solve(m, .b, ev, ...)[[col]]) / (2 * .h)
  }
  .check <- function(txt, p, ev, st, order = 1L, ...) {
    .m <- rxode2(txt, calcSens = names(p), calcSens2 = if (order == 2L) names(p), eventSens = "jump")
    .a <- .solve(.m, p, ev, ...)
    for (.q in names(p)) {
      .one <- paste0("rx__sens_", st, "_BY_", .q, "__")
      expect_equal(.a[[.one]], .fd(.m, p, ev, .q, st, ...), tolerance = 1e-6, info = .q)
      if (order == 2L) {
        for (.r in names(p)) {
          .two <- paste0("rx__sens_", st, "_BY_", .q, "_BY_", .r, "__")
          expect_equal(.a[[.two]], .fd(.m, p, ev, .r, .one, ...), tolerance = 1e-5, info = paste(.q, .r))
        }
      }
    }
  }
  .obs <- c(1.3, 3.1, 5.2, 7.4, 8.3, 10.2, 13.1, 14.6, 16.9)
  .three <- et(amt = 100, cmt = "a") |>
    et(amt = 100, cmt = "a", time = 6) |>
    et(amt = 100, cmt = "a", time = 11.7) |>
    et(.obs)

  test_that("an alag() that reads its state has its jump sensitivities", {
    .txt <- "d/dt(a) <- -exp(lk)*a\nalag(a) <- 0.2 + k*a/(a+100)\n"
    .p <- c(k = 1.5, lk = -1.2)
    .check(.txt, .p, .three, "a", order = 2L)
    .check(.txt, .p, et(amt = 100, cmt = "a", ii = 4, addl = 3) |> et(.obs), "a")
    .check(.txt, .p, et(amt = 100, rate = 50, cmt = "a", ii = 5, addl = 2) |> et(.obs), "a", order = 2L)
    .check(.txt, .p, et(amt = 100, cmt = "a", ss = 1, ii = 6) |> et(amt = 100, cmt = "a", time = 6) |> et(.obs), "a")
    .check(paste0(.txt, "f(a) <- exp(lk)\n"), .p, .three, "a")
    .check(
      "d/dt(dep) <- -exp(lk)*dep\nd/dt(a) <- exp(lk)*dep - 0.3*a\nalag(dep) <- 0.2 + k*a/(a+50)\n",
      .p,
      et(amt = 100, ii = 4, addl = 3) |> et(.obs),
      "a"
    )
  })

  test_that("a rate(), dur() or f() reading tlast0() beside a modeled alag()", {
    .p <- c(lk = -1.5, ll = -0.1)
    .b <- "d/dt(a) <- -exp(lk)*a\n"
    .ev <- et(amt = 100, rate = -1, cmt = "a") |>
      et(amt = 100, rate = -1, cmt = "a", time = 6) |>
      et(.obs)
    .check(paste0(.b, "rate(a) <- 30*(1+0.1*tlast0())\nalag(a) <- exp(ll)\n"), .p, .ev, "a", order = 2L)
    .ev$rate[.ev$amt %in% 100] <- -2
    .check(paste0(.b, "dur(a) <- 2*(1+0.1*tlast0())\nalag(a) <- exp(ll)\n"), .p, .ev, "a")
    .check(paste0(.b, "alag(a) <- exp(ll)+0.05*tlast0()\nf(a) <- 1+0.05*tlast0()\n"), .p, .three, "a", order = 2L)
    .check(paste0(.b, "alag(a) <- exp(ll)+0.05*tad0()\nf(a) <- 1+0.05*tad0()\n"), .p, .three, "a")
  })

  test_that("with addlKeepsCov the covariate step that moves with a lagged dose has its jump", {
    .txt <- "d/dt(a) <- -exp(lk)*(wt/70)*a/(1+a/200)\nalag(a) <- exp(ll)\n"
    .p <- c(lk = -1.5, ll = -0.1)
    .plain <- data.frame(
      time = c(0, 0.5, 1.3, 2, 3.1, 4, 4.5, 5.2, 6, 7.4, 8.3, 9, 10.2),
      evid = c(1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0),
      amt = c(100, 0, 0, 0, 0, 100, 0, 0, 0, 0, 0, 0, 0),
      wt = c(50, 90, 70, 100, 60, 80, 65, 50, 90, 70, 100, 60, 80)
    )
    .addl <- .plain[-6, ]
    .addl$addl <- c(2, rep(0, 11))
    .addl$ii <- c(4, rep(0, 11))
    .inf <- .plain
    .inf$rate <- ifelse(.inf$evid == 1, 40, 0)
    for (.cv in c("locf", "nocb", "midpoint")) {
      for (.ev in list(.plain, .addl, .inf)) {
        .check(.txt, .p, .ev, "a", addlKeepsCov = TRUE, covsInterpolation = .cv)
      }
    }
    .m <- rxode2(.txt, calcSens = names(.p), eventSens = "jump")
    expect_error(
      suppressWarnings(.solve(.m, .p, .plain, addlKeepsCov = TRUE, covsInterpolation = "linear"))
    )
    # a dose that restarts a smooth dose clock where the covariate steps, with and without a switch in the model
    .rest <- .plain[c(1, 3, 4, 5, 8), ]
    .rest$time <- c(0, 1.33, 1.6, 2.7, 3.1)
    .rest$evid <- c(1, 0, 1, 0, 0)
    .rest$amt <- c(100, 0, 20, 0, 0)
    .rest$wt <- c(60, 80, 60, 80, 50)
    .rest$cmt <- c("a", "a", "b", "a", "a")
    for (.sw in c("", "+0.5*(tad(a)>1.5)")) {
      .two <- paste0(
        "d/dt(a) <- -exp(lk)*(wt/70)*a*(1+0.1*exp(-tad0())",
        .sw,
        ")\nd/dt(b) <- -0.1*b\nalag(a) <- exp(ll)\nalag(b) <- exp(ll)\n"
      )
      for (.cv in c("locf", "nocb", "midpoint")) {
        .check(.two, c(lk = -1.2, ll = -0.7), .rest, "a", 2L, addlKeepsCov = TRUE, covsInterpolation = .cv)
      }
    }
    # a covariate that only alag() reads has no such switch
    .check(
      "d/dt(a) <- -exp(lk)*a\nalag(a) <- exp(ll)*(wt/70)\n",
      .p,
      .plain,
      "a",
      addlKeepsCov = TRUE,
      covsInterpolation = "linear"
    )
    # nor does a right-hand side that reads t
    .check(
      "d/dt(a) <- t - exp(lk)*a\nalag(a) <- exp(ll)*(wt/70)\n",
      .p,
      .plain,
      "a",
      addlKeepsCov = TRUE,
      covsInterpolation = "linear"
    )
    # an adjoint does not carry that jump
    expect_error(suppressWarnings(rxSolveAdjointRk4(
      .txt,
      .plain,
      params = .p,
      calcSens = names(.p),
      method = "dop853s",
      addlKeepsCov = TRUE
    )))
  })
})

test_that("a covariate step or slope next to a lagged dose, in closed form", {
  .ev <- data.frame(time = c(0, 1, 3), evid = c(0, 1, 0), amt = c(0, 1, 0), wt = c(1, 3, 3))
  .at <- function(lag, ev, how) {
    .m <- rxode2(paste0("alag(a) = ", lag, "\nd/dt(a) = wt\n"), calcSens = "p", calcSens2 = "p")
    .s <- rxSolve(.m, c(p = 0), ev, addlKeepsCov = TRUE, covsInterpolation = how, returnType = "data.frame")
    c(.s$rx__sens_a_BY_p__[2], .s$rx__sens_a_BY_p_BY_p__[2])
  }
  # a(3) = 7 - 2 p^2: the lag is stationary at p = 0, its second derivative is not
  expect_equal(.at("0.5 + p^2", .ev, "locf"), c(0, -4), tolerance = 1e-6)
  # a(3) = 5.5 - p: only the slope after the dose changes with the lag
  .ev$wt <- c(1, 1, 3)
  expect_error(suppressWarnings(.at("0.5 + p", .ev, "linear")), "could not solve")
  # constant next to the dose
  .ev$wt <- 2
  expect_equal(.at("0.5 + p", .ev, "linear"), c(0, 0), tolerance = 1e-6)
})

test_that("an adjoint declines an f() reading tlast0() beside an estimated alag()", {
  .m <- "d/dt(a) <- -exp(lk)*a\nalag(a) <- exp(ll)\nf(a) <- 1+0.001*tlast0()\n"
  .e <- et(amt = 100) |>
    et(amt = 100, time = 6) |>
    et(c(1, 3, 8, 10))
  expect_error(
    rxSolveAdjointRk4(.m, .e, params = c(lk = -1.5, ll = -0.1), calcSens = c("lk", "ll"), method = "dop853s"),
    "tlast0"
  )
})

rxTest({
  .ev <- data.frame(time = c(0, 1, 3), evid = c(0, 1, 0), amt = c(0, 1, 0), wt = c(1, 3, 3))
  .slv <- function(txt, p, ev, how = "locf", three = FALSE, st = "a", ...) {
    .m <- rxode2(txt, calcSens = "p", calcSens2 = "p", calcSens3 = if (three) "p")
    .s <- rxSolve(
      .m,
      c(p = p),
      ev,
      addlKeepsCov = TRUE,
      covsInterpolation = how,
      atol = 1e-12,
      rtol = 1e-12,
      returnType = "data.frame",
      ...
    )
    list(
      a = .s[[st]],
      s1 = .s[[paste0("rx__sens_", st, "_BY_p__")]],
      s2 = .s[[paste0("rx__sens_", st, "_BY_p_BY_p__")]]
    )
  }

  test_that("the covariate step of a lagged dose is no other jump", {
    skip_on_cran()
    # a switch at a fixed time where the dose lands
    .s <- .slv("alag(a) = p\nd/dt(a) = (t > 1)", 1, et(amt = 1) |> et(c(0.5, 2)))
    expect_equal(c(.s$a[2], .s$s1[2], .s$s2[2]), c(2, 0, 0), tolerance = 1e-6)
    # a(3) = 2.125 - p^2/2: the right-hand side is the same on both sides of the step, its time derivative is not
    .ev$wt <- c(0, 1, 1)
    .s <- .slv("alag(a) = 0.5 + p\nd/dt(a) = wt*(t - 1.5)", 0, .ev)
    expect_equal(c(.s$a[2], .s$s1[2], .s$s2[2]), c(2.125, 0, -1), tolerance = 1e-6)
  })

  test_that("a covariate step beside an interpolated covariate that changes elsewhere", {
    skip_on_cran()
    .e <- data.frame(time = c(0, 1, 3, 4, 5), evid = c(0, 1, 0, 0, 0), amt = c(0, 1, 0, 0, 0))
    .e$wt <- c(1, 3, 3, 3, 3)
    .e$z <- c(2, 2, 2, 2, 7)
    .s <- .slv("param(wt, z, p)\nlocf(wt)\nlinear(z)\nalag(a) = 0.5 + p\nd/dt(a) = wt + z", 0, .e)
    expect_equal(c(.s$s1[2], .s$s2[2]), c(-2, 0), tolerance = 1e-6)
  })

  test_that("a covariate step with a right-hand side that reads the time", {
    skip_on_cran()
    .e <- data.frame(time = c(0, 1, 1.9, 3, 4), evid = c(0, 1, 0, 0, 0), amt = c(0, 1, 0, 0, 0), wt = c(1, 3, 2, 2, 5))
    .h <- 1e-5
    for (.how in c("locf", "nocb", "midpoint")) {
      for (.r in c("t", "tad0()")) {
        .f <- function(p) .slv(paste0("alag(a) = 0.5 + p\nd/dt(a) = -a*wt*(1 + 0.1*", .r, ")"), p, .e, .how)
        .s <- .f(0.1)
        .u <- .f(0.1 + .h)
        .d <- .f(0.1 - .h)
        expect_equal(.s$s1, (.u$a - .d$a) / (2 * .h), tolerance = 1e-6, info = paste(.how, .r))
        expect_equal(.s$s2, (.u$s1 - .d$s1) / (2 * .h), tolerance = 1e-6, info = paste(.how, .r))
      }
    }
  })

  test_that("an output at the arrival has the sensitivities from before the covariate step", {
    skip_on_cran()
    .e <- data.frame(time = c(0, 1, 1.5, 3), evid = c(0, 1, 0, 0), amt = c(0, 1, 0, 0), wt = c(1, 3, 3, 3), cmt = "a")
    .s <- .slv("alag(a) = 0.5 + p\nd/dt(a) = 0\nd/dt(b) = wt", 0, .e, st = "b")
    expect_equal(.s$s1, c(0, 0, -2), tolerance = 1e-6)
  })

  test_that("what the covariate step does not support fails the solve", {
    skip_on_cran()
    # the slope after the dose matters, but not at a = 2
    .ev$wt <- c(0, 0, 2)
    expect_error(
      suppressWarnings(.slv("alag(a) = 0.5 + p\nd/dt(a) = (a - 2)*wt", 0, .ev, "linear")),
      "could not solve"
    )
    # third order, also when only the third derivative of the lag is not 0
    .ev$wt <- c(1, 3, 3)
    for (.lag in c("0.5 + p", "0.5 + p^3")) {
      .txt <- paste0("alag(a) = ", .lag, "\nd/dt(a) = wt")
      expect_error(suppressWarnings(.slv(.txt, 0, .ev, three = TRUE)), "could not solve")
    }
    .ev$wt <- 2
    expect_equal(.slv("alag(a) = 0.5 + p\nd/dt(a) = wt", 0, .ev, three = TRUE)$s1[2], 0, tolerance = 1e-6)
  })

  test_that("third order of a rate() or dur() that reads another dose's moving tlast0()", {
    skip_on_cran()
    .e <- et(amt = 1, cmt = "a") |> et(amt = 100, rate = -1, time = 5, cmt = "b") |> et(c(6, 8.1, 20))
    .h <- 1e-4
    for (.k in c("rate", "dur")) {
      .e$rate[.e$rate %in% c(-1, -2)] <- if (.k == "rate") -1 else -2
      .m <- rxode2(
        paste0("alag(a) = exp(p)\n", .k, "(b) = 10 + tlast0(a)\nd/dt(a) = 0\nd/dt(b) = -0.1*b"),
        calcSens = "p",
        calcSens2 = "p",
        calcSens3 = "p"
      )
      .f <- function(p) rxSolve(.m, c(p = p), .e, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
      expect_equal(
        .f(0)$rx__sens_b_BY_p_BY_p_BY_p__,
        (.f(.h)$rx__sens_b_BY_p_BY_p__ - .f(-.h)$rx__sens_b_BY_p_BY_p__) / (2 * .h),
        tolerance = 1e-6,
        info = .k
      )
    }
  })

  test_that("an f() reading tafd0() beside an alag() that reads the dose history stops", {
    skip_on_cran()
    expect_error(
      rxode2("alag(a) = 0.5 + p*tlast0()\nf(a) = 1 + tafd0()\nd/dt(a) = 0", calcSens = "p"),
      "not supported for an alag() that reads the dose history",
      fixed = TRUE
    )
  })

  test_that("the states an alag() was read with are in the memory estimate", {
    skip_on_cran()
    .e <- et(amt = 1, ii = 1, addl = 9, cmt = "a") |> et(1:3)
    .txt <- "d/dt(a) = -k*a\nalag(a) = 0.1 + 0.1*a/(1 + a)"
    expect_gt(as.numeric(rxMemoryEstimate(as.data.frame(.e), model = rxode2(.txt, calcSens = "k"))$lagState), 0)
    expect_null(rxMemoryEstimate(as.data.frame(.e), model = rxode2(.txt))$lagState)
  })
})
