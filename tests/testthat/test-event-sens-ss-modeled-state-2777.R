rxTest({
  # The windows a steady state pushes for a modeled rate()/dur() use the rate its last
  # start read, so their event sensitivities read the state (and its sensitivities) that
  # start read; read at each window's own state, the stop removed a different forcing and
  # the dosed compartment's sensitivity never came back to 0 (rxode2#2777).
  .p <- c(tka = log(0.8), b = 0.1, tl = log(2))
  .t0 <- 720
  .obs <- c(1, 2.5, 5, 9, 12, 15, 30, 48, 240)

  .nm <- function(...) {
    .a <- c(...)
    paste0("rx__sens_", .a[1], "_BY_", paste(.a[-1], collapse = "_BY_"), "__")
  }

  .mod <- function(line, lag = NULL, par = c("tka", "b"), third = FALSE) {
    .txt <- paste0(
      "ka <- exp(tka)\n",
      line,
      "\n",
      if (!is.null(lag)) paste0("alag(depot) <- ", lag, "\n"),
      "d/dt(depot) <- -ka * depot\n",
      "d/dt(central) <- ka * depot - central / 10\n"
    )
    .args <- list(.txt, calcSens = par, calcSens2 = par)
    if (third) {
      .args$calcSens3 <- par
    }
    do.call(rxode2, .args)
  }

  # `dose`: rate = -1/-2 or dur; `pre`: the regimen was given long enough to be at its
  # steady state already, so the duration read before the cycles is not stale (#2638)
  .ev <- function(dose, ii = 24, ss = 1, pre = TRUE) {
    .d <- c(list(amt = 100, cmt = "depot", ii = ii), dose)
    .e <- et()
    if (pre) {
      .e <- do.call(et, c(list(.e, time = 0, addl = .t0 / ii - 1), .d))
    }
    do.call(et, c(list(.e, time = .t0, ss = ss), .d)) |> et(.t0 + .obs)
  }

  .solve <- function(m, p, ev) {
    .s <- as.data.frame(rxSolve(
      m,
      p,
      ev,
      atol = 1e-12,
      rtol = 1e-12,
      atolSens = 1e-12,
      rtolSens = 1e-12,
      # a rate()/dur() reading the state changes inside the periodic regimen, which the
      # sensitivities cannot follow: keep the dose's rate
      rateAtDoseTime = TRUE,
      durAtDoseTime = TRUE,
      ssAtol = 1e-11,
      ssRtol = 1e-11,
      ssAtolSens = 1e-11,
      ssRtolSens = 1e-11,
      maxSS = 5000L
    ))
    .s[.s$time %in% (.t0 + .obs), ]
  }

  .expectDecay <- function(s, label) {
    .last <- s[s$time == .t0 + 240, ]
    for (.c in grep("^(depot$|rx__sens_depot_BY_)", names(s), value = TRUE)) {
      expect_lt(abs(.last[[.c]]), 1e-6, label = paste(label, .c))
    }
  }

  .expectFd <- function(m, ev, par, label) {
    .pp <- if ("tl" %in% par) .p else .p[c("tka", "b")]
    .s <- .solve(m, .pp, ev)
    .h <- 3e-5
    for (.q in par) {
      .a <- .pp
      .a[.q] <- .a[.q] + .h
      .b <- .pp
      .b[.q] <- .b[.q] - .h
      .u <- .solve(m, .a, ev)
      .l <- .solve(m, .b, ev)
      for (.st in c("depot", "central")) {
        .fd <- (.u[[.st]] - .l[[.st]]) / (2 * .h)
        expect_equal(.s[[.nm(.st, .q)]], .fd, tolerance = 1e-5, info = paste(label, .st, .q))
        for (.r in par) {
          .fd2 <- (.u[[.nm(.st, .r)]] - .l[[.nm(.st, .r)]]) / (2 * .h)
          expect_equal(.s[[.nm(.st, .r, .q)]], .fd2, tolerance = 1e-5, info = paste(label, .st, .r, .q))
        }
      }
    }
    .expectDecay(.s, label)
  }

  .cases <- list(
    list(line = "rate(depot) <- 10 + b*ka*central", dose = list(rate = -1)),
    list(line = "dur(depot) <- 2 + b*ka*central/10", dose = list(rate = -2)),
    list(line = "rate(depot) <- 10 + b*ka\nf(depot) <- 1 + b*central/100", dose = list(rate = -1)),
    list(line = "dur(depot) <- 2 + b*ka\nf(depot) <- 1 + b*central/100", dose = list(rate = -2)),
    # a fixed duration's pushed stop closes its second-order window at the same state
    list(line = "f(depot) <- 1 + b*ka*central/100", dose = list(dur = 3))
  )

  for (.c in .cases) {
    test_that(paste("steady-state event sensitivities reading a state match differences:", .c$line), {
      .m <- .mod(.c$line)
      .expectFd(.m, .ev(.c$dose), c("tka", "b"), .c$line)
    })
  }

  test_that("steady-state modeled event sensitivities: ss = 2 and a duration longer than ii", {
    .m <- .mod("rate(depot) <- 10 + b*ka*central")
    .expectFd(.m, .ev(list(rate = -1), ss = 2), c("tka", "b"), "ss = 2")
    .m <- .mod("dur(depot) <- 9 + b*ka*central/10")
    .expectFd(.m, .ev(list(rate = -2), ii = 6), c("tka", "b"), "dur > ii")
  })

  test_that("steady-state modeled event sensitivities under a parameter-dependent alag()", {
    # the lag within the interval, and a window the dose record splits
    for (.lag in c("exp(tl)", "11.25*exp(tl)")) {
      .m <- .mod("dur(depot) <- 2 + b*ka\nf(depot) <- 1 + b*central/100", .lag, c("tka", "tl"))
      .expectFd(.m, .ev(list(rate = -2)), c("tka", "tl"), .lag)
    }
  })

  test_that("the sensitivities of the pushed steady-state windows decay after the infusion", {
    # each way the lag places the pushed windows: none, dur + lag within ii, the window
    # split by the dose record, and a lag longer than ii
    for (.c in .cases[1:2]) {
      for (.lag in list(NULL, "2", "22.5", "30")) {
        .m <- .mod(.c$line, .lag, third = TRUE)
        .s <- .solve(.m, .p[c("tka", "b")], .ev(.c$dose, pre = FALSE))
        expect_length(grep("^rx__sens_depot_BY_", names(.s)), 2 + 4 + 8)
        .expectDecay(.s, paste(.c$line, "lag", format(.lag)))
      }
    }
  })
})
