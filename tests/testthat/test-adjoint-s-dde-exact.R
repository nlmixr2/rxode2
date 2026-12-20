rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # The one-step `s` methods' discrete adjoint of a delay() model: each stage's
  # delayed Jacobian sends its costate back through the cubic-Hermite history of
  # the step it read, and the steps land on the delay breakpoints.  abs does the
  # same for its RK4 stages and each Adams-Bashforth history point.
  .meths <- c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s", "abs")
  .dd <- "d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, 1) - kb*b"
  .ot <- c(0.3, 0.7, 1.3, 2.2, 3.1, 4.4, 5.5, 6.6, 8.3, 10.1, 12.3)

  # Richardson-extrapolated central differences of the plain dop853 solve
  .fdSens <- function(txt, ev, p) {
    .m <- rxode2(txt)
    .one <- function(h0) {
      .r <- list()
      for (.pn in names(p)) {
        .h <- max(abs(p[[.pn]]), 1) * h0
        .pu <- p
        .pd <- p
        .pu[.pn] <- .pu[.pn] + .h
        .pd[.pn] <- .pd[.pn] - .h
        .u <- as.data.frame(rxSolve(.m, ev, params = .pu, method = "dop853", atol = 1e-13, rtol = 1e-13))
        .d <- as.data.frame(rxSolve(.m, ev, params = .pd, method = "dop853", atol = 1e-13, rtol = 1e-13))
        for (.s in rxStateOde(.m)) {
          .r[[paste0("rx__sens_", .s, "_BY_", .pn, "__")]] <- (.u[[.s]] - .d[[.s]]) / (2 * .h)
        }
      }
      .r
    }
    .a <- .one(1e-4)
    .b <- .one(5e-5)
    for (.n in names(.a)) {
      .a[[.n]] <- (4 * .b[[.n]] - .a[[.n]]) / 3
    }
    .a
  }
  .adj <- function(txt, ev, p, m) {
    rxSolveAdjointRk4(
      txt,
      ev,
      params = p,
      calcSens = names(p),
      method = m,
      atol = 1e-10,
      rtol = 1e-10,
      hmin = if (m %in% c("rk4s", "abs")) 0.002 else 0
    )
  }
  .expectFd <- function(txt, ev, p, tol = 1e-7, meths = .meths) {
    .ref <- .fdSens(txt, ev, p)
    .sc <- max(vapply(.ref, function(x) max(abs(x)), 0))
    for (.m in meths) {
      .a <- .adj(txt, ev, p, .m)
      for (.n in names(.ref)) {
        expect_lt(max(abs(.a[[.n]] - .ref[[.n]])) / .sc, tol, label = paste(.m, .n))
      }
    }
  }

  test_that("a delay model matches its closed form on every s method", {
    .k <- 0.5
    .kb <- 0.3
    .bf <- function(t, k, kb) {
      ifelse(t < 1, 0, 100 * k / (kb - k) * (exp(-k * (t - 1)) - exp(-kb * (t - 1))))
    }
    # the closed form's derivatives: exact in a, a central difference of the closed form in b
    .h <- 1e-6
    .t <- c(0.25, 0.5, 1, 2, 3, 4, 5, 6, 8, 10, 12)
    .ev <- et(amt = 100, cmt = "a") |> et(.t)
    .ex <- list(
      rx__sens_a_BY_k__ = -.t * 100 * exp(-.k * .t),
      rx__sens_b_BY_k__ = (.bf(.t, .k + .h, .kb) - .bf(.t, .k - .h, .kb)) / (2 * .h),
      rx__sens_b_BY_kb__ = (.bf(.t, .k, .kb + .h) - .bf(.t, .k, .kb - .h)) / (2 * .h)
    )
    for (.m in .meths) {
      .a <- .adj(.dd, .ev, c(k = .k, kb = .kb), .m)
      expect_lt(max(abs(.a$b - .bf(.t, .k, .kb))), 1e-7, label = paste(.m, "b"))
      for (.n in names(.ex)) {
        expect_lt(max(abs(.a[[.n]] - .ex[[.n]])), 1e-6, label = paste(.m, .n))
      }
    }
  })

  test_that("delay models with later doses, infusions, a parameter delay and off records", {
    .p <- c(k = 0.5, kb = 0.3)
    .expectFd(.dd, et(amt = 100, cmt = "a") |> et(time = 2.5, amt = 50, cmt = "a") |> et(.ot), .p)
    .expectFd(.dd, et(amt = 100, rate = 50, cmt = "a") |> et(.ot), .p)
    .expectFd(
      "d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, tau) - kb*b",
      et(amt = 100, cmt = "a") |> et(.ot),
      c(.p, tau = 1.2)
    )
    .expectFd(
      .dd,
      et(amt = 100, cmt = "a") |>
        et(time = 3, amt = 0, evid = 2, cmt = "-b") |>
        et(time = 6, amt = 0, evid = 2, cmt = "b") |>
        et(.ot),
      .p
    )
  })


  test_that("a Jacobian that reads the history: the frozen-W step of ros4s (#2385)", {
    .ev <- et(amt = 10, cmt = "y") |> et(c(0.7, 1.8, 2.9, 4, 5.1, 6.2, 7.3, 8.4))
    .expectFd("d/dt(y) <- -ka*y\nd/dt(z) <- y*delay(y, 1.3) - k*z", .ev, c(ka = 0.8, k = 0.3))
    # radauiia5s reads the delayed dose arrival at its first stage (#2370)
    .expectFd(
      "d/dt(y) <- -ka*y\nd/dt(z) <- y*delay(y, tau) - k*z",
      .ev,
      c(ka = 0.8, k = 0.3, tau = 1.3),
      meths = setdiff(.meths, "radauiia5s")
    )
  })

  test_that("a dose arriving through a parameter delay into a state-dependent F_Xd (#2370)", {
    # the arrival lands on a step start: Radau has no stage there, so the jump is read at y_n
    .txt <- "d/dt(y) <- -ka*y\nd/dt(z) <- y*delay(y, tau) - k*z"
    .p <- c(ka = 0.8, k = 0.3, tau = 1.3)
    .t <- c(0.7, 1.8, 2.9, 4, 5.1, 6.2, 7.3, 8.4)
    .m <- setdiff(.meths, "ros4s") # ros4s drifts on any f nonlinear in the current state (#2385)
    .expectFd(.txt, et(amt = 10, cmt = "y") |> et(.t), .p, meths = .m)
    .expectFd(
      .txt,
      et(amt = 10, time = 1, cmt = "y") |> et(amt = 5, time = 4, cmt = "y") |> et(.t),
      .p,
      meths = .m
    )
  })

  test_that("a self-delayed state over many delays (each history read feeds older ones once)", {
    .expectFd(
      "d/dt(y) <- r - k*delay(y, 1)",
      et(amt = 10, cmt = "y") |> et(seq(1, 60, by = 3.7)),
      c(r = 1, k = 0.3),
      tol = 1e-5
    )
  })

  test_that("liblsodaadj refuses a delay model; two delays of one state in one equation are refused", {
    .ev <- et(amt = 100, cmt = "a") |> et(.ot)
    expect_error(
      .adj(.dd, .ev, c(k = 0.5, kb = 0.3), "liblsodaadj"),
      "does not support delay"
    )
    expect_error(
      .adj(
        "d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, 1) + 0.3*k*delay(a, 2.5) - kb*b",
        .ev,
        c(k = 0.5, kb = 0.3),
        "rk4s"
      ),
      "two delay"
    )
  })

  test_that("a steady-state dose into a delay() model is refused on every adjoint method (#2386)", {
    .txt <- "d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, tau) - kb*b"
    .p <- c(k = 0.5, kb = 0.3, tau = 1.2)
    .msg <- "steady-state \\(ss\\) dose into a delay\\(\\) model"
    for (.ss in 1:2) {
      .ev <- et(amt = 10, cmt = "a", ss = .ss, ii = 4) |> et(.ot)
      for (.m in c(.meths, "cvodesadj", "liblsodaadj")) {
        expect_error(.adj(.txt, .ev, .p, .m), .msg, label = paste0(.m, ", ss = ", .ss))
      }
    }
    # an event data frame holding the parameters, given as params, with an
    # upper-case SS column
    .b <- .rxAdjointModel(.txt, names(.p), stiff = FALSE)
    .df <- as.data.frame(et(amt = 10, cmt = "a", ss = 1, ii = 4) |> et(.ot))
    names(.df)[names(.df) == "ss"] <- "SS"
    for (.pn in names(.p)) {
      .df[[.pn]] <- .p[[.pn]]
    }
    expect_error(rxSolve(.b$model, .df, method = "rk4s"), .msg)
    # the event table first and the parameters second, or as an event matrix
    .df <- .df[, setdiff(names(.df), names(.p))]
    expect_error(rxSolve(.b$model, .df, .p, method = "rk4s"), .msg)
    .df$cmt <- 1L
    expect_error(rxSolve(.b$model, as.matrix(.df), .p, method = "rk4s"), .msg)
  })
})
