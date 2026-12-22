rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  test_that("the states after a reset that restarts time match the closed form", {
    .m <- rxode2("a(0) <- 100\nd/dt(a) <- -0.2 * a")
    .d <- data.frame(id = 1, time = c(0, 1, 24, 0, 1, 2), evid = c(0, 0, 0, 3, 0, 0), amt = 0)
    for (.meth in c("liblsoda", "dop853")) {
      .r <- rxSolve(.m, .d, method = .meth, atol = 1e-10, rtol = 1e-10)
      expect_equal(.r$time, c(0, 1, 24, 1, 2))
      expect_equal(.r$a, 100 * exp(-0.2 * .r$time), tolerance = 1e-7)
    }
  })

  test_that("every kind of method restarts at the reset", {
    .m <- rxode2(
      "a(0) <- 100\nc(0) <- 5\nd/dt(a) <- -0.2 * a + 0.1 * sin(t)\nd/dt(b) <- 0.2 * a * w / 70 - 0.1 * b\nd/dt(c) <- 1 - 0.3 * c\ntm <- t"
    )
    for (.meth in c("liblsoda", "lsoda", "dop853", "dop853+ros4", "cvode", "bdf", "ab", "rk4s", "ros4", "gauss6")) {
      .evid3ExpectSame(.m, c("a", "b", "c", "tm"), method = .meth, info = .meth)
    }
    .evid3ExpectSame(.m, c("a", "b", "c", "tm"), method = "dop853", dense = TRUE, info = "dense")
  })

  test_that("indLin and the GPU methods restart at the reset", {
    skip_on_cran()
    .m <- rxode2("a(0) <- 100\nd/dt(a) <- 1 - 0.2 * a\nd/dt(b) <- 0.2 * a - 0.1 * b")
    .evid3ExpectSame(.m, c("a", "b"), method = "indLin")
    .evid3ExpectSame(.m, c("a", "b"), method = "gpuT54", gpuBackend = "cpu")
  })

  test_that("linCmt() mixed with ODEs is advanced over the time since the reset", {
    .m <- rxode2(
      "cl <- w / 60\nv <- 10\nka <- 0.5\nb(0) <- 3\nd/dt(b) <- 1 - 0.1 * b + 0.01 * central\ncp <- linCmt()"
    )
    for (.meth in c("liblsoda", "dop853", "cvode")) {
      for (.ci in c("locf", "nocb", "midpoint")) {
        .evid3ExpectSame(.m, c("b", "cp"), method = .meth, covsInterpolation = .ci, info = paste(.meth, .ci))
      }
    }
  })

  test_that("forward and adjoint sensitivities restart at the reset", {
    .txt <- "a(0) <- a0\nd/dt(a) <- -k * a\nd/dt(b) <- k * a - kb * b"
    .p <- c(k = 0.2, kb = 0.1, a0 = 100)
    .sens <- paste0("rx__sens_", rep(c("a", "b"), 3), "_BY_", rep(names(.p), each = 2), "__")
    .ref <- as.data.frame(
      rxSolve(rxode2(.txt, calcSens = names(.p)), .evid3Apart, .p, atol = 1e-10, rtol = 1e-10)
    )[, .sens]
    .fwd <- as.data.frame(
      rxSolve(rxode2(.txt, calcSens = names(.p)), .evid3Restart, .p, atol = 1e-10, rtol = 1e-10)
    )[, .sens]
    expect_equal(.fwd, .ref, tolerance = 1e-6)
    for (.meth in c("rk4s", "dop853s", "ros4s", "abs", "cvodesadj", "liblsodaadj")) {
      .r <- as.data.frame(rxSolveAdjointRk4(
        .txt,
        .evid3Restart,
        params = .p,
        calcSens = names(.p),
        method = .meth,
        atol = 1e-9,
        rtol = 1e-9,
        hmin = if (.meth %in% c("rk4s", "abs")) 0.01 else 0
      ))
      expect_equal(.r[, .sens], .ref, tolerance = 1e-5, info = .meth)
    }
  })

  .adjSame <- function(txt, p, methods, restart = .restart, apart = .apart, tolerance = 1e-6) {
    for (.meth in methods) {
      .r <- lapply(list(restart, apart), function(d) {
        .x <- as.data.frame(rxSolveAdjointRk4(
          txt,
          d,
          params = p,
          calcSens = names(p),
          method = .meth,
          atol = 1e-9,
          rtol = 1e-9,
          hmin = if (.meth %in% c("rk4s", "abs")) 0.01 else 0
        ))
        .x[, grep("^(a|b|rx__sens_.*)$", names(.x))]
      })
      expect_equal(.r[[1]], .r[[2]], tolerance = tolerance, info = .meth)
    }
  }

  test_that("the adjoint sweeps read the time since the reset", {
    .txt <- "a(0) <- 100\nd/dt(a) <- -k * a * (1 + 0.5 * sin(t))\nd/dt(b) <- k * a - kb * b * t / (1 + t)"
    .p <- c(k = 0.2, kb = 0.3)
    .adjSame(.txt, .p, c("rk4s", "dop853s", "ros4s", "radauiia5s", "abs", "cvodesadj", "liblsodaadj"))
    # a steady-state period after the reset runs on its own clock
    .ss <- function(d) cbind(d, ii = ifelse(d$amt == 50, 12, 0), ss = ifelse(d$amt == 50, 1, 0))
    .adjSame(.txt, .p, c("rk4s", "dop853s", "ros4s", "radauiia5s", "liblsodaadj"), .ss(.restart), .ss(.apart))
  })

  test_that("the adjoint sweeps of a delay() stop at a reset that restarts time", {
    .adjSame(
      "a(0) <- 100\nd/dt(a) <- -k * a * (1 + 0.2 * t)\nd/dt(b) <- delay(a, 3) - kb * b",
      c(k = 0.2, kb = 0.3),
      c("rk4s", "dop853s", "ros4s", "radauiia5s", "abs", "cvodesadj")
    )
    .adjSame(
      "a(0) <- 100\nd/dt(a) <- -k * a\nd/dt(b) <- 10 * delay(a, tau) / (50 + delay(a, tau)) - kb * b\nalag(a) <- lg",
      c(k = 0.2, kb = 0.3, tau = 3, lg = 0.2),
      c("rk4s", "dop853s", "ros4s", "cvodesadj"),
      tolerance = 1e-5
    )
    # each occasion's pre-history is its own initial state
    .w <- function(d) {
      d$w <- if (max(d$id) == 1) 60 + 10 * cumsum(d$evid == 3) else 50 + 10 * d$id
      d
    }
    .adjSame(
      "a(0) <- 2 * w\nd/dt(a) <- -k * a\nd/dt(b) <- 10 * delay(a, 3) / (50 + delay(a, 3)) - kb * b",
      c(k = 0.2, kb = 0.3),
      c("dop853s", "ros4s", "cvodesadj"),
      .w(.restart),
      .w(.apart),
      tolerance = 1e-5
    )
  })

  .ode <- "a(0) <- 100\nd/dt(a) <- -0.2 * a\nd/dt(b) <- 0.2 * a - 0.1 * b\ntm <- t\n"

  test_that("alag(), f(), dur() and rate() read the time since the reset", {
    for (.mod in c(
      "alag(a) <- 0.1 * t",
      "alag(a) <- 0.01 * b + 0.05 * t",
      "f(a) <- 1 + 0.1 * t",
      "f(a) <- 1 + 0.1 * t\nalag(a) <- 0.1 * w / 60 * t"
    )) {
      .m <- rxode2(paste0(.ode, .mod))
      for (.meth in c("liblsoda", "dop853")) {
        .evid3ExpectSame(.m, c("a", "b", "tm"), method = .meth, info = paste(.meth, .mod))
      }
    }
    # a fixed-rate infusion's stop, and modeled durations and rates
    for (.x in list(
      list(20, "f(a) <- 1 + 0.1 * t"),
      list(-2, "dur(a) <- 1 + 0.2 * t"),
      list(-1, "rate(a) <- 5 + 2 * t")
    )) {
      .rate <- function(d) cbind(d, rate = ifelse(d$evid == 1, .x[[1]], 0))
      .m <- rxode2(paste0(.ode, .x[[2]]))
      .r <- lapply(list(.evid3Restart, .evid3Apart), function(d) {
        as.data.frame(rxSolve(.m, .rate(d), atol = 1e-9, rtol = 1e-9))[, c("time", "a", "b")]
      })
      expect_equal(.r[[1]], .r[[2]], tolerance = 1e-5, info = .x[[2]])
    }
  })

  test_that("a linCmt() alag() reads the time since the reset", {
    .evid3ExpectSame(rxode2("cl <- 1\nv <- 10\nka <- 0.5\nalag(depot) <- 0.1 * t\ncp <- linCmt()"), "cp")
  })

  test_that("events pushed after a reset land at the model's time", {
    for (.push in c(
      "evid_(t, 1, 40, 1, 0, 0, 0, 0)",
      "evid_(t + 1.5, 1, 40, 1, 10, 6, 2, 0)",
      # past the end of the first occasion: the reset drops it there
      "evid_(t + 25, 1, 40, 1, 0, 0, 0, 0)",
      # a pushed reset does not restart time
      "evid_(t + 1, 3, 0, 1, 0, 0, 0, 0)",
      "evid_(t + 0.7, 4, 50, 1, 0, 0, 0, 0)"
    )) {
      .m <- rxode2(paste0(.ode, "if (t > 0.9 && t < 1.1) {\n", .push, "\n}\n"))
      for (.meth in c("liblsoda", "dop853", "cvode")) {
        .evid3ExpectSame(.m, c("a", "b", "tm"), method = .meth, info = paste(.meth, .push))
      }
    }
  })

  test_that("a steady state after a reset that restarts time is solved on its own clock", {
    .occ <- list(
      data.frame(time = c(0, 1, 3, 24), evid = c(1, 0, 1, 0), amt = c(10, 0, 20, 0), rate = 0, ii = 0, ss = 0),
      data.frame(
        time = c(1, 2, 4, 20),
        evid = c(1, 0, 0, 0),
        amt = c(50, 0, 0, 0),
        rate = 0,
        ii = c(12, 0, 0, 0),
        ss = c(1, 0, 0, 0)
      )
    )
    .m <- rxode2("a(0) <- 100\nd/dt(a) <- -0.2 * a * (1 + 0.5 * sin(t))\nalag(a) <- lg")
    .reset <- data.frame(time = 0, evid = 3, amt = 0, rate = 0, ii = 0, ss = 0)
    for (.x in list(
      c(0, 12, 50, 0),
      c(0, 12, 50, 0.5),
      c(10, 12, 50, 0),
      c(10, 12, 50, 0.5),
      c(2, 12, 50, 0),
      c(10, 0, 0, 0)
    )) {
      .o <- .occ
      .o[[2]][1, c("rate", "ii", "amt")] <- .x[1:3]
      .a <- cbind(id = 1, cmt = 1, rbind(.o[[1]], .reset, .o[[2]]))
      .b <- cbind(id = rep(1:2, each = 4), cmt = 1, rbind(.o[[1]], .o[[2]]))
      for (.meth in c("dop853", "liblsoda")) {
        .r <- lapply(list(.a, .b), function(d) {
          as.data.frame(rxSolve(.m, c(lg = .x[4]), d, method = .meth, atol = 1e-10, rtol = 1e-10))$a
        })
        expect_equal(.r[[1]], .r[[2]], tolerance = 1e-6, info = paste(.meth, paste(.x, collapse = " ")))
      }
    }
  })

  test_that("the sensitivities of a steady state after a reset that restarts time are on its own clock", {
    .p <- c(tcl = -1, tlag = -0.7, tf = -0.2)
    .m <- rxode2(
      paste0(
        "d/dt(a) <- -exp(tcl) * (1 + 0.3 * sin(t)) * a\n",
        "alag(a) <- exp(tlag) * (1 + 0.1 * t)\nf(a) <- exp(tf)"
      ),
      calcSens = names(.p),
      calcSens2 = names(.p)
    )
    .rec <- function(time, evid, amt, rate = 0, ii = 0, ss = 0) data.frame(time, evid, amt, rate, ii, ss)
    .one <- .rec(c(0, 1, 23), c(1, 0, 0), c(10, 0, 0))
    # a bolus, and infusions shorter and longer than ii
    for (.rate in c(0, 20, 8)) {
      .two <- .rec(
        c(1, 2.1, 3.7, 9),
        c(1, 0, 0, 0),
        c(48, 0, 0, 0),
        c(.rate, 0, 0, 0),
        c(4, 0, 0, 0),
        c(1, 0, 0, 0)
      )
      .r <- lapply(
        list(
          cbind(id = 1, cmt = 1, rbind(.one, .rec(0, 3, 0), .two)),
          cbind(id = rep(1:2, c(3, 4)), cmt = 1, rbind(.one, .two))
        ),
        function(d) {
          .s <- as.data.frame(rxSolve(.m, .p, d, method = "dop853", atol = 1e-11, rtol = 1e-11))
          .s[, grep("^(a|rx__sens_a_.*)$", names(.s))]
        }
      )
      expect_equal(ncol(.r[[1]]), 13L)
      expect_equal(.r[[1]], .r[[2]], tolerance = 1e-6, info = paste("rate", .rate))
    }
  })
})
