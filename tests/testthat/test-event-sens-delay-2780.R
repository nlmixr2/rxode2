rxTest({
  # y2 starts empty and is only dosed, so its sensitivities come from the dose modifiers
  .base <- "y(0)<-10\nd/dt(y) <- -k*y\nd/dt(y2) <- -0.1*y2\n"
  .pars <- c(k = 0.2, p = 0.5, l = 0.7, tau = 2)
  .solve <- function(.m, .p, .ev, .method = "dop853") {
    # a value-only solve re-reads rate()/dur() at data records unless asked not to
    as.data.frame(rxSolve(
      .m,
      .p,
      .ev,
      method = .method,
      atol = 1e-12,
      rtol = 1e-12,
      cores = 1L,
      rateAtDoseTime = TRUE,
      durAtDoseTime = TRUE
    ))
  }
  .cd <- function(.f, .p, .nm, .h = 1e-5) {
    .up <- .dn <- .p
    .up[.nm] <- .up[.nm] + .h
    .dn[.nm] <- .dn[.nm] - .h
    (.f(.up) - .f(.dn)) / (2 * .h)
  }
  .expectFirst <- function(.mod, .ev, .method = "dop853") {
    .nm <- intersect(names(.pars), rxModelVars(.mod)$params)
    .p <- .pars[.nm]
    expect_no_warning(.m <- rxode2(.mod, calcSens = .nm, calcJac = TRUE))
    expect_equal(.m$eventSens, "jump")
    .m0 <- rxode2(.mod)
    .s <- .solve(.m, .p, .ev, .method)
    for (.q in .nm) {
      .fd <- .cd(function(.x) .solve(.m0, .x, .ev, .method)$y2, .p, .q)
      expect_gt(max(abs(.fd)), 1e-3)
      expect_equal(.s[[paste0("rx__sens_y2_BY_", .q, "__")]], .fd, tolerance = 1e-6, info = .q)
    }
  }
  .bolus <- et(amt = 3, time = 5, cmt = "y2") |> et(c(4, 5.5, 6, 8, 12))
  .inf <- function(.rate) et(amt = 3, time = 5, cmt = "y2", rate = .rate) |> et(c(4, 5.2, 6, 8, 12))

  test_that("f() carries the delayed state's sensitivity and the delay time's (#2780)", {
    .mod <- "y(0)<-10\nd/dt(y) <- -k*y\nd/dt(y2) <- 0\nf(y2) <- p*delay(y, 2)"
    .m <- rxode2(.mod, calcSens = c("p", "k"), calcJac = TRUE)
    .s <- .solve(.m, .pars[c("k", "p")], .bolus)
    # f = p * 10 * exp(-k * 3)
    expect_equal(
      .s$rx__sens_y2_BY_k__,
      c(0, rep(3 * 0.5 * 10 * -3 * exp(-0.2 * 3), 4)),
      tolerance = 1e-8
    )
    .expectFirst(paste0(.base, "f(y2) <- p*delay(y, tau)"), .bolus)
    # nonlinear, several delays, a nested delay and a delay time reading a state
    .expectFirst(
      paste0(.base, "f(y2) <- p*sqrt(delay(y, tau*k*5)) + 0.1*delay(y, 1+0.1*delay(y, tau))*delay(y, 1+0.1*y)"),
      .bolus
    )
  })

  test_that("delay() terms of dotted and reserved state names (#2780)", {
    .txt <- "E(0)<-10\nd/dt(E) <- -k.el*E\nd/dt(c.2) <- 0\nf(c.2) <- p*delay(E, t.d)"
    .m <- rxode2(.txt, calcSens = c("k.el", "t.d"), calcJac = TRUE)
    .s <- .solve(.m, c(k.el = 0.2, p = 0.5, t.d = 2), et(amt = 3, time = 5, cmt = "c.2") |> et(8))
    .v <- 3 * 0.5 * 10 * exp(-0.2 * 3)
    expect_equal(.s$rx__sens_c.2_BY_k.el__, -3 * .v, tolerance = 1e-8)
    expect_equal(.s$rx__sens_c.2_BY_t.d__, 0.2 * .v, tolerance = 1e-8)
  })

  test_that("f() reads delay() at the arrival a modeled alag() moves (#2780)", {
    .mod <- paste0(.base, "f(y2) <- p*delay(y, tau+0.05*t)\nalag(y2) <- l")
    .expectFirst(.mod, .bolus)
    .expectFirst(.mod, et(amt = 3, time = 5, cmt = "y2", ii = 3, addl = 2) |> et(c(4, 6, 9.5, 14)))
    .expectFirst(.mod, .inf(2))
    .expectFirst(.mod, .bolus, "ros4")
  })

  test_that("alag() reads delay() at the dose record (#2780)", {
    .expectFirst(paste0(.base, "f(y2) <- p*delay(y, tau)\nalag(y2) <- l*delay(y, tau+0.02*t)/10"), .bolus)
    # a state read outside the history still needs its value at the dose record
    .m <- rxode2(paste0(.base, "alag(y2) <- l*delay(y, tau+0.1*y)/10"), calcSens = "k", calcJac = TRUE)
    expect_equal(.m$eventSens, "fd")
  })

  test_that("f() reading the time keeps a delayed alag() at the dose record (#2780)", {
    # closed forms: y(t) = 10*exp(-k*t), arrival a = 5 + l*y(5 - tau)/10
    .p <- c(k = 0.2, p = 0.5, l = 0.7, tau = 2)
    .a <- quote(5 + l * exp(-k * (5 - tau)))
    .f <- list(
      "p*(1+0.1*t)" = bquote(p * (1 + 0.1 * .(.a))),
      "p*delay(y, 1+0.1*delay(y, tau)+0.02*t)" = bquote(
        10 * p * exp(-k * (.(.a) - 1 - exp(-k * (.(.a) - tau)) - 0.02 * .(.a)))
      )
    )
    for (.n in names(.f)) {
      .m <- rxode2(
        paste0("y(0)<-10\nd/dt(y) <- -k*y\nd/dt(y2) <- -0.1*y2\nalag(y2) <- l*delay(y, tau)/10\nf(y2) <- ", .n),
        calcSens = names(.p),
        calcJac = TRUE
      )
      expect_equal(.m$eventSens, "jump")
      .s <- .solve(.m, .p, et(amt = 3, time = 5, cmt = "y2") |> et(8))
      .y2 <- bquote(3 * .(.f[[.n]]) * exp(-0.1 * (8 - .(.a))))
      expect_equal(.s$y2, eval(.y2, as.list(.p)), tolerance = 1e-7)
      for (.q in names(.p)) {
        expect_equal(
          .s[[paste0("rx__sens_y2_BY_", .q, "__")]],
          eval(stats::D(.y2, .q), as.list(.p)),
          tolerance = 1e-6,
          info = paste(.n, .q)
        )
      }
    }
  })

  test_that("the arrival a modeled alag() moves reaches a lone rxDelayD() in f() (#2780)", {
    .p <- c(k = 0.2, l = 0.7, tau = 2)
    .m <- rxode2(
      "y(0)<-10\nd/dt(y) <- -k*y\nd/dt(y2) <- -0.1*y2\nalag(y2) <- l\nf(y2) <- 1-0.5*rxDelayD(y, tau)",
      calcSens = names(.p),
      calcJac = TRUE
    )
    .s <- .solve(.m, .p, et(amt = 3, time = 5, cmt = "y2") |> et(8))
    .y2 <- quote(3 * (1 + 5 * k * exp(-k * (5 + l - tau))) * exp(-0.1 * (3 - l)))
    expect_equal(.s$y2, eval(.y2, as.list(.p)), tolerance = 1e-7)
    for (.q in names(.p)) {
      expect_equal(
        .s[[paste0("rx__sens_y2_BY_", .q, "__")]],
        eval(stats::D(.y2, .q), as.list(.p)),
        tolerance = 1e-6,
        info = .q
      )
    }
  })

  test_that("f() branching on delay() compiles under a modeled alag() (#2780)", {
    .p <- c(k = 0.2, l = 0.7, tau = 2)
    .nm <- names(.p)
    # delay(y, tau) is about 5 at the arrival
    .txt <- "y(0)<-10\nd/dt(y) <- -k*y\nd/dt(y2) <- -0.1*y2\nalag(y2) <- l\n"
    .f <- c(
      "if (delay(y, tau)>3) {f(y2)<-l} else {f(y2)<-k}" = quote(l),
      "if (delay(y, tau)>3 && delay(y, tau)<6+l) {f(y2)<-l*delay(y, tau)} else {f(y2)<-k}" = quote(
        10 * l * exp(-k * (5 + l - tau))
      )
    )
    for (.n in names(.f)) {
      .m <- rxode2(paste0(.txt, .n), calcSens = .nm, calcSens2 = .nm, calcJac = TRUE)
      .s <- .solve(.m, .p, et(amt = 3, time = 5, cmt = "y2") |> et(8))
      .y2 <- bquote(3 * .(.f[[.n]]) * exp(-0.1 * (3 - l)))
      expect_equal(.s$y2, eval(.y2, as.list(.p)), tolerance = 1e-7)
      for (.q in .nm) {
        .d1 <- stats::D(.y2, .q)
        expect_equal(.s[[paste0("rx__sens_y2_BY_", .q, "__")]], eval(.d1, as.list(.p)), tolerance = 1e-6, info = .q)
        for (.r in .nm) {
          expect_equal(
            .s[[paste0("rx__sens_y2_BY_", .q, "_BY_", .r, "__")]],
            eval(stats::D(.d1, .r), as.list(.p)),
            tolerance = 1e-6,
            info = paste(.q, .r)
          )
        }
      }
    }
  })

  test_that("alag() reading delay() uses fd at an order the jump refuses (#2780)", {
    .lag <- "d/dt(y2) <- -0.1*y2\nalag(y2) <- l*delay(y, 2)/10"
    .nm <- c("k", "l")
    .rhs <- paste0("y(0)<-10\nd/dt(y) <- -k*delay(y, 1)\n", .lag)
    expect_equal(rxode2(.rhs, calcSens = .nm, calcJac = TRUE)$eventSens, "jump")
    expect_equal(rxode2(.rhs, calcSens = .nm, calcSens2 = .nm, calcJac = TRUE)$eventSens, "fd")
    .deriv <- sub(
      "-0.1*y2",
      "-0.1*y2*(1+0.3*rxDelayD(y, 1))",
      paste0("y(0)<-10\nd/dt(y) <- -k*y\n", .lag),
      fixed = TRUE
    )
    expect_equal(rxode2(.deriv, calcSens = .nm, calcSens2 = .nm, calcJac = TRUE)$eventSens, "fd")
    .time <- paste0("y(0)<-10\nd/dt(y) <- -k*y*t\n", .lag)
    expect_equal(rxode2(.time, calcSens = "l", calcSens2 = "l", calcJac = TRUE)$eventSens, "jump")
    expect_equal(rxode2(.time, calcSens = "l", calcSens2 = "l", calcSens3 = "l", calcJac = TRUE)$eventSens, "fd")
  })

  test_that("parameters named like functions compile in the delay() terms (#2780)", {
    .txt <- "y(0)<-10\nd/dt(y) <- -0.2*y\nd/dt(y2) <- 0\nf(y2) <- delay(y, gamma)\nalag(y2) <- beta*delay(y, 2)/10"
    .m <- rxode2(.txt, calcSens = c("gamma", "beta"), calcJac = TRUE)
    .s <- .solve(.m, c(gamma = 2, beta = 0.7), et(amt = 3, time = 5, cmt = "y2") |> et(8))
    .l <- exp(-0.2 * 3) # d(alag)/d(beta)
    .v <- 3 * 10 * exp(-0.2 * (5 + 0.7 * .l - 2))
    expect_equal(.s$rx__sens_y2_BY_gamma__, 0.2 * .v, tolerance = 1e-8)
    expect_equal(.s$rx__sens_y2_BY_beta__, -0.2 * .l * .v, tolerance = 1e-8)
  })

  test_that("a derivative past rxDelayD3() is refused (#2780)", {
    expect_error(
      rxode2(paste0(.base, "f(y2) <- p*rxDelayD3(y, tau)"), calcSens = "tau", calcJac = TRUE),
      "beyond the third"
    )
  })

  test_that("rate() and dur() carry the delay() terms (#2780)", {
    .expectFirst(paste0(.base, "rate(y2) <- p*delay(y, tau)\nalag(y2) <- l"), .inf(-1))
    .expectFirst(paste0(.base, "f(y2) <- delay(y, 1)\ndur(y2) <- p*delay(y, tau)\nalag(y2) <- l"), .inf(-2))
  })

  test_that("a state that delays only itself in f() keeps its history (#2780)", {
    .mod <- "d/dt(y2) <- -k*y2\nf(y2) <- p + 0.1*delay(y2, tau)"
    .expectFirst(.mod, et(amt = 3, time = 0, cmt = "y2", ii = 3, addl = 3) |> et(c(1, 4, 8, 11)))
  })

  test_that("second and third order carry the delay() terms (#2780)", {
    .mod <- paste0(.base, "f(y2) <- 0.5*delay(y, tau)\nalag(y2) <- l*k")
    .nm <- c("k", "tau")
    .p <- .pars[c("k", "l", "tau")]
    .m <- rxode2(.mod, calcSens = .nm, calcSens2 = .nm, calcSens3 = .nm, calcJac = TRUE)
    .s <- .solve(.m, .p, .bolus)
    .sens <- function(...) paste0("rx__sens_y2_BY_", paste(c(...), collapse = "_BY_"), "__")
    for (.a in .nm) {
      for (.b in .nm) {
        .fd <- .cd(function(.x) .solve(.m, .x, .bolus)[[.sens(.a)]], .p, .b)
        expect_equal(.s[[.sens(.a, .b)]], .fd, tolerance = 1e-6, info = paste(.a, .b))
        for (.c in .nm) {
          .fd <- .cd(function(.x) .solve(.m, .x, .bolus)[[.sens(.a, .b)]], .p, .c)
          expect_equal(.s[[.sens(.a, .b, .c)]], .fd, tolerance = 1e-6, info = paste(.a, .b, .c))
        }
      }
    }
  })

  test_that("only the delayed sensitivity states are added to the history (#2780)", {
    .m <- rxode2(paste0(.base, "f(y2) <- p*delay(y, 2)"), calcSens = "k", calcJac = TRUE)
    .prop <- rxModelVars(.m)$stateProp
    expect_setequal(names(.prop)[bitwAnd(.prop, 262144L) != 0L], c("y", "rx__sens_y_BY_k__"))
  })
})
