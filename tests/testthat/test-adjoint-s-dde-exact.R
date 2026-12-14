rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # The one-step `s` methods' discrete adjoint of a delay() model: each stage's
  # delayed Jacobian sends its costate back through the cubic-Hermite history of
  # the step it read, and the steps land on the delay breakpoints.
  .meths <- c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")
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
      hmin = if (m == "rk4s") 0.002 else 0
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

  test_that("a self-delayed state over many delays (each history read feeds older ones once)", {
    .expectFd(
      "d/dt(y) <- r - k*delay(y, 1)",
      et(amt = 10, cmt = "y") |> et(seq(1, 60, by = 3.7)),
      c(r = 1, k = 0.3),
      tol = 1e-5
    )
  })

  test_that("one equation reading a state at two delays (#2332)", {
    .ev <- et(amt = 100, cmt = "a") |> et(time = 2.5, amt = 50, cmt = "a") |> et(.ot)
    .expectFd(
      "d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, 1) + 0.3*k*delay(a, 2.5) - kb*b",
      .ev,
      c(k = 0.5, kb = 0.3)
    )
    # parameter delays: each layer's dose jump and breakpoint correction
    .expectFd(
      "d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, tau1) - 0.2*k*delay(a, tau2) - kb*b",
      .ev,
      c(k = 0.5, kb = 0.3, tau1 = 0.8, tau2 = 1.7),
      meths = c(.meths, "cvodesadj")
    )
    # a pair with two delays next to one with one, and a self-delay at two lags
    .expectFd(
      "d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, 1) + 0.5*k*delay(a, 2) - kb*b + 0.1*delay(b, 1)\nd/dt(c) <- kb*delay(b, 1.5) - 0.1*delay(c, 0.5) - 0.05*delay(c, 1.2)",
      .ev,
      c(k = 0.5, kb = 0.3),
      tol = 1e-6
    )
  })

  test_that("liblsodaadj and abs refuse a delay model", {
    .ev <- et(amt = 100, cmt = "a") |> et(.ot)
    for (.m in c("liblsodaadj", "abs")) {
      expect_error(
        .adj(.dd, .ev, c(k = 0.5, kb = 0.3), .m),
        "do not support delay",
        label = .m
      )
    }
  })
})
