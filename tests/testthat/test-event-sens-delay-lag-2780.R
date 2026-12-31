rxTest({
  test_that("f() reads delay() at the arrival a modeled alag() moves (#2780)", {
    .mod <- paste0(.esDlBase, "f(y2) <- p*delay(y, tau+0.05*t)\nalag(y2) <- l")
    .esDlExpectFirst(.mod, .esDlBolus())
    .esDlExpectFirst(.mod, et(amt = 3, time = 5, cmt = "y2", ii = 3, addl = 2) |> et(c(4, 6, 9.5, 14)))
    .esDlExpectFirst(.mod, .esDlInf(2))
    .esDlExpectFirst(.mod, .esDlBolus(), "ros4")
  })

  test_that("alag() reads delay() at the dose record (#2780)", {
    .esDlExpectFirst(paste0(.esDlBase, "f(y2) <- p*delay(y, tau)\nalag(y2) <- l*delay(y, tau+0.02*t)/10"), .esDlBolus())
    # a state read outside the history still needs its value at the dose record
    .m <- rxode2(paste0(.esDlBase, "alag(y2) <- l*delay(y, tau+0.1*y)/10"), calcSens = "k", calcJac = TRUE)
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
      .s <- .esDlSolve(.m, .p, et(amt = 3, time = 5, cmt = "y2") |> et(8))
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
    .s <- .esDlSolve(.m, .p, et(amt = 3, time = 5, cmt = "y2") |> et(8))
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
      .s <- .esDlSolve(.m, .p, et(amt = 3, time = 5, cmt = "y2") |> et(8))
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
    expect_equal(rxode2(.time, calcSens = "l", calcSens2 = "l", calcSens3 = "l", calcJac = TRUE)$eventSens, "jump")
  })

  test_that("parameters named like functions compile in the delay() terms (#2780)", {
    .txt <- "y(0)<-10\nd/dt(y) <- -0.2*y\nd/dt(y2) <- 0\nf(y2) <- delay(y, gamma)\nalag(y2) <- beta*delay(y, 2)/10"
    .m <- rxode2(.txt, calcSens = c("gamma", "beta"), calcJac = TRUE)
    .s <- .esDlSolve(.m, c(gamma = 2, beta = 0.7), et(amt = 3, time = 5, cmt = "y2") |> et(8))
    .l <- exp(-0.2 * 3) # d(alag)/d(beta)
    .v <- 3 * 10 * exp(-0.2 * (5 + 0.7 * .l - 2))
    expect_equal(.s$rx__sens_y2_BY_gamma__, 0.2 * .v, tolerance = 1e-8)
    expect_equal(.s$rx__sens_y2_BY_beta__, -0.2 * .l * .v, tolerance = 1e-8)
  })
})
