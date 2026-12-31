# A companion-only expansion (no dense derivative lhs): its memory estimate, the stiffSp arguments, and the
# lag-only and steady-state cases from the Codex review of #2690.
test_that("the memory estimate counts a companion-only expansion's stand-in lhs, cubic in the states for dJ/dy", {
  skip_on_cran()
  .n <- 20L
  .txt <- paste0("d/dt(x", seq_len(.n), ") = -k*x", seq_len(.n), " + x", c(.n, seq_len(.n - 1L)), "^2", collapse = "\n")
  .x <- .rxAdjointExpand(.txt, "k", slots = FALSE, jac = FALSE, stiff = TRUE, stiffSp = TRUE)
  .mv <- rxModelVars(rxode2(.x$text))
  .co <- rxMemoryAdjCompanion_(.mv, 0L)
  expect_identical(unname(.co[1:2]), c(as.numeric(.n), 1))
  expect_gte(.co[3], .n^3)
  .a <- rxMemoryAdjointComponents_(.n, .n, 1L, 4L, 20, .co[3])
  expect_equal(unname(.a["adjointSweep"]), 4 * .co[3] * 8)
  expect_gt(unname(.a["adjointSweep"]), 4 * .n^3 * 8)
})

test_that("the memory estimate counts a companion-only expansion with time rows", {
  skip_on_cran()
  .n <- function(x) {
    .x <- .rxAdjointExpand(paste0("d/dt(x) = -k*x\nalag(x) = L\n", x), c("k", "L"), slots = FALSE, jac = FALSE)
    rxMemoryAdjCompanion_(rxModelVars(rxode2(.x$text)), 0L)
  }
  .t <- .n("f(x) = 1 + 0.1*WT\n")
  .p <- .n("")
  expect_identical(.t[1:2], c(1, 2))
  expect_gt(.t[3], .p[3])
})

test_that("stiffSp refuses hvp (its companion has no pair block for those outputs)", {
  expect_error(
    .rxAdjointExpand("d/dt(x) = -k*x", "k", slots = FALSE, jac = FALSE, stiff = TRUE, stiffSp = TRUE, hvp = "k"),
    "does not take `hvp`"
  )
})

# Codex review of #2690: a lag-only companion keeps the time-dependent bioavailability, a companion-only text meets the
# fixed-count steady-state guard
rxTest({
  test_that("a lag-only companion keeps the time-dependent bioavailability of the landed dose", {
    skip_on_cran()
    .txt <- "d/dt(x) = -k*x\nalag(x) = L\nf(x) = 1 + 0.1*WT\n"
    .ev <- as.data.frame(et(amt = 100, time = 0, cmt = "x") |> et(c(1, 2)))
    .ev$WT <- .ev$time
    .ev$id <- 1L
    .p <- c(k = 0.2, L = 0.5)
    .x <- .rxAdjointExpand(.txt, names(.p), slots = FALSE, jac = FALSE)
    .m <- rxode2(.x$text)
    .jc <- .x$jacComp
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .jc$text)), .jc[c("row", "col", "val", "h2")])
    .r <- .rxAdjointSeeded(
      .m,
      .p,
      .ev,
      NULL,
      .x$np,
      method = "dop853s",
      atol = 1e-10,
      rtol = 1e-10,
      passes = list(list(matrix(c(0, 1), 2, 1))),
      jac = .jac,
      covsInterpolation = "linear"
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_equal(.r$grad[[1]][[1]][1, 2], 31 * exp(-0.3), tolerance = 1e-6)
  })

  test_that("a companion-only text meets the fixed-count steady-state guard", {
    skip_on_cran()
    .txt <- "d/dt(x) = -0.1*x\nf(x) = p\n"
    .ev <- as.data.frame(et(amt = 1, time = 0, cmt = "x", ss = 1, ii = 1) |> et(0.5))
    .ev$id <- 1L
    .p <- c(p = 1)
    .x <- .rxAdjointExpand(.txt, "p", slots = FALSE, jac = FALSE)
    .m <- rxode2(.x$text)
    .jc <- .x$jacComp
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .jc$text)), .jc[c("row", "col", "val", "h2")])
    expect_error(
      .rxAdjointSeeded(
        .m,
        .p,
        .ev,
        NULL,
        .x$np,
        method = "dop853s",
        minSS = 3L,
        maxSS = 3L,
        passes = list(list(matrix(1, 1, 1))),
        jac = .jac
      ),
      "fixed number of doses"
    )
  })

  # the gradient of sum(W * states) on the companion-only expansion, one row per method
  .coGrad <- function(txt, p, ev, W, ...) {
    .one <- function(m) {
      .st <- m %in% c("ros4s", "radauiia5s")
      .x <- .rxAdjointExpand(txt, names(p), slots = FALSE, jac = FALSE, stiff = .st, stiffSp = .st)
      .m <- rxode2(.x$text)
      .jc <- .x$jacComp
      .jac <- c(list(model = .rxAdjointVjpModel(.m, .jc$text)), .jc[c("row", "col", "val", "h2")])
      .r <- .rxAdjointSeeded(
        .m,
        p,
        ev,
        NULL,
        .x$np,
        method = m,
        atol = 1e-11,
        rtol = 1e-11,
        passes = list(list(W)),
        jac = .jac,
        ...
      )
      expect_equal(as.integer(.r$ok), 1L, label = m)
      .r$grad[[1]][[1]][1, ]
    }
    lapply(c(dop853s = "dop853s", ros4s = "ros4s", radauiia5s = "radauiia5s"), .one)
  }

  test_that("the modifiers of an addl dose read the covariates of its record", {
    skip_on_cran()
    .txt <- "d/dt(x) = -k*x\nf(x) = exp(tf*WT)\nalag(x) = L\n"
    .p <- c(k = 0.2, tf = -0.3, L = 0.45)
    .obs <- c(0.9, 2.4, 3.2, 4.7, 6.3)
    .ev <- as.data.frame(et(amt = 86, rate = 24, time = 1.36, ii = 2.48, addl = 1, cmt = "x") |> et(.obs))
    .ev$WT <- 0.7 + 0.09 * .ev$time + 0.05 * sin(.ev$time)
    .ev$id <- 1L
    .W <- matrix(c(1, -0.5, 0.7, 1.2, -0.8), ncol = 1)
    .m <- rxode2(.txt)
    .y <- function(n, d) {
      .p[n] <- .p[n] + d
      sum(.W * rxSolve(.m, .p, .ev, atol = 1e-12, rtol = 1e-12, covsInterpolation = "linear")$x)
    }
    .fd <- vapply(names(.p), function(n) (.y(n, -2e-3) - 8 * .y(n, -1e-3) + 8 * .y(n, 1e-3) - .y(n, 2e-3)) / 0.012, 0)
    for (.g in .coGrad(.txt, .p, .ev, .W, covsInterpolation = "linear")) {
      expect_equal(unname(.g), unname(.fd), tolerance = 1e-6)
    }
  })

  test_that("a replace moves the eta tangents of a model without a dosing modifier", {
    skip_on_cran()
    .txt <- "d/dt(x) = -k*exp(e)*x\nd/dt(rx_as_x_e) = -k*exp(e)*rx_as_x_e - k*exp(e)*x\n"
    .p <- c(k = 0.3, e = 0.1)
    .ev <- as.data.frame(et(amt = 100, cmt = "x") |> et(amt = 10, time = 3, evid = 5, cmt = "x") |> et(c(4, 5.5)))
    .ev$id <- 1L
    # x = 10 exp(-K s) and its tangent -K s x, K = k exp(e), s the time since the replace
    .s <- c(1, 2.5)
    .K <- 0.3 * exp(0.1)
    .x <- 10 * exp(-.K * .s)
    .dK <- sum(-.s * .x) + sum(2 * (-.s + .K * .s^2) * .x)
    for (.g in .coGrad(.txt, .p, .ev, cbind(c(1, 1), c(2, 2)))) {
      expect_equal(unname(.g), .dK * c(exp(0.1), .K), tolerance = 1e-7)
    }
  })

  test_that("an f() that reads the dose history, next to a parameter in alag(), on the companion-only expansion", {
    skip_on_cran()
    .ev <- as.data.frame(et(amt = 10, cmt = "x") |> et(amt = 10, time = 4, cmt = "x") |> et(c(2, 6)))
    .ev$id <- 1L
    .p <- c(k = 0.2, tf = -0.3, L = 0.5)
    # both doses move with L, so tafd0() is 0 at the first and 4 at the second
    .c <- c(1, 1, 1.4)
    .dt <- c(2, 6, 2) - .p[["L"]]
    .x <- 10 * exp(.p[["tf"]] * .c - .p[["k"]] * .dt)
    .ref <- c(-sum(.dt * .x), sum(.c * .x), .p[["k"]] * sum(.x))
    for (.g in .coGrad(
      "d/dt(x) = -k*x\nf(x) = exp(tf*(1 + 0.1*tafd0()))\nalag(x) = L\n",
      .p,
      .ev,
      matrix(1, 2, 1)
    )) {
      expect_equal(unname(.g), .ref, tolerance = 1e-7)
    }
    # equations that read it have no such term
    expect_error(
      .coGrad("d/dt(x) = -k*x*(1 + 0.1*tad0())\nalag(x) = L*exp(tf)\n", .p, .ev, matrix(1, 2, 1)),
      "reads the dose history"
    )
  })
})

test_that("dop853s rejects a trial step with a NaN instead of taking it", {
  skip_on_cran()
  # the trial that crosses t = 1.03 overflows: x' = -lam*S'(t)*x^5
  .s <- rxSolveAdjointRk4(
    "d/dt(x) = -lam*(0.001 + 1e6*(t > 1.03))*x*x*x*x*x\nx(0) = 1",
    et(c(0, 40)),
    params = c(lam = 1),
    calcSens = "lam",
    method = "dop853s",
    atol = 1e-6,
    rtol = 1e-6
  )
  .a <- 0.001 * 40 + 1e6 * (40 - 1.03)
  expect_equal(.s$x[2] / (1 + 4 * .a)^(-1 / 4), 1, tolerance = 1e-5)
  expect_equal(.s$rx__sens_x_BY_lam__[2] / (-.a * (1 + 4 * .a)^(-5 / 4)), 1, tolerance = 1e-5)
})
