rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # An evid = 3 record that restarts time starts a new occasion: it solves as the
  # same records do in a subject of their own (rxode2#2821)
  .occ <- list(
    data.frame(
      time = c(0, 0, 1, 3, 24),
      evid = c(1, 0, 0, 1, 0),
      amt = c(10, 0, 0, 20, 0),
      w = c(60, 60, 63, 65, 70)
    ),
    data.frame(
      time = c(0.5, 1, 1.5, 2, 5, 30),
      evid = c(1, 0, 1, 0, 0, 0),
      amt = c(50, 0, 20, 0, 0, 0),
      w = c(60, 63, 65, 66, 75, 80)
    ),
    data.frame(time = c(1, 2, 40), evid = c(1, 0, 0), amt = c(10, 0, 0), w = c(60, 66, 90))
  )
  .reset <- data.frame(time = 0, evid = 3, amt = 0, w = 60)
  .restart <- cbind(id = 1, cmt = 1, rbind(.occ[[1]], .reset, .occ[[2]], .reset, .occ[[3]]))
  .apart <- cbind(id = rep(1:3, vapply(.occ, nrow, 1L)), cmt = 1, do.call(rbind, .occ))

  .expectSame <- function(m, cols, tolerance = 1e-5, ..., info = NULL) {
    .solve <- function(d) {
      as.data.frame(rxSolve(m, d, ..., atol = 1e-9, rtol = 1e-9))[, c("time", cols)]
    }
    expect_equal(.solve(.restart), .solve(.apart), tolerance = tolerance, info = info)
  }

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
      .expectSame(.m, c("a", "b", "c", "tm"), method = .meth, info = .meth)
    }
    .expectSame(.m, c("a", "b", "c", "tm"), method = "dop853", dense = TRUE, info = "dense")
  })

  test_that("indLin and the GPU methods restart at the reset", {
    skip_on_cran()
    .m <- rxode2("a(0) <- 100\nd/dt(a) <- 1 - 0.2 * a\nd/dt(b) <- 0.2 * a - 0.1 * b")
    .expectSame(.m, c("a", "b"), method = "indLin")
    .expectSame(.m, c("a", "b"), method = "gpuT54", gpuBackend = "cpu")
  })

  test_that("linCmt() mixed with ODEs is advanced over the time since the reset", {
    .m <- rxode2(
      "cl <- w / 60\nv <- 10\nka <- 0.5\nb(0) <- 3\nd/dt(b) <- 1 - 0.1 * b + 0.01 * central\ncp <- linCmt()"
    )
    for (.meth in c("liblsoda", "dop853", "cvode")) {
      for (.ci in c("locf", "nocb", "midpoint")) {
        .expectSame(.m, c("b", "cp"), method = .meth, covsInterpolation = .ci, info = paste(.meth, .ci))
      }
    }
  })

  test_that("forward and adjoint sensitivities restart at the reset", {
    .txt <- "a(0) <- a0\nd/dt(a) <- -k * a\nd/dt(b) <- k * a - kb * b"
    .p <- c(k = 0.2, kb = 0.1, a0 = 100)
    .sens <- paste0("rx__sens_", rep(c("a", "b"), 3), "_BY_", rep(names(.p), each = 2), "__")
    .ref <- as.data.frame(
      rxSolve(rxode2(.txt, calcSens = names(.p)), .apart, .p, atol = 1e-10, rtol = 1e-10)
    )[, .sens]
    .fwd <- as.data.frame(
      rxSolve(rxode2(.txt, calcSens = names(.p)), .restart, .p, atol = 1e-10, rtol = 1e-10)
    )[, .sens]
    expect_equal(.fwd, .ref, tolerance = 1e-6)
    for (.meth in c("rk4s", "dop853s", "ros4s", "abs", "cvodesadj", "liblsodaadj")) {
      .r <- as.data.frame(rxSolveAdjointRk4(
        .txt,
        .restart,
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
        .expectSame(.m, c("a", "b", "tm"), method = .meth, info = paste(.meth, .mod))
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
      .r <- lapply(list(.restart, .apart), function(d) {
        as.data.frame(rxSolve(.m, .rate(d), atol = 1e-9, rtol = 1e-9))[, c("time", "a", "b")]
      })
      expect_equal(.r[[1]], .r[[2]], tolerance = 1e-5, info = .x[[2]])
    }
  })

  test_that("a linCmt() alag() reads the time since the reset", {
    .expectSame(rxode2("cl <- 1\nv <- 10\nka <- 0.5\nalag(depot) <- 0.1 * t\ncp <- linCmt()"), "cp")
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
        .expectSame(.m, c("a", "b", "tm"), method = .meth, info = paste(.meth, .push))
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

  .dde <- "a(0) <- 100\nd/dt(a) <- -0.2 * a\nd/dt(b) <- delay(a, 3) - 0.5 * b\n"

  test_that("a delay() reaching before a reset that restarts time reads the pre-history", {
    for (.x in list(
      list("", c("a", "b")),
      list("past(a, 3) <- 100 + 5 * t", c("a", "b")),
      list("la <- delay(a, 2)", c("a", "b", "la")),
      list("d/dt(c) <- delay(a, 1 + 0.1 * t) - c", c("a", "b", "c"))
    )) {
      .m <- rxode2(paste0(.dde, .x[[1]]))
      for (.meth in c("dop853", "dop853+ros4", "liblsoda", "cvode", "ros4", "ab", "dop853s")) {
        .expectSame(.m, .x[[2]], method = .meth, tolerance = 1e-4, info = paste(.meth, .x[[1]]))
      }
    }
  })

  test_that("the pre-history of a delay() is the initial state of its own occasion", {
    .m <- rxode2("a(0) <- 2 * w\nd/dt(a) <- -0.2 * a\nd/dt(b) <- delay(a, 3) - 0.5 * b\nla <- delay(a, 2)")
    .w <- lapply(list(.restart, .apart), function(d) {
      d$w <- if (max(d$id) == 1) 60 + 10 * cumsum(d$evid == 3) else 50 + 10 * d$id
      d
    })
    for (.meth in c("dop853", "liblsoda", "cvode")) {
      .r <- lapply(.w, function(d) {
        as.data.frame(rxSolve(.m, d, method = .meth, atol = 1e-9, rtol = 1e-9))[, c("time", "a", "b", "la")]
      })
      expect_equal(.r[[1]], .r[[2]], tolerance = 1e-4, info = .meth)
    }
  })

  test_that("a steady state after a reset that restarts time keeps its delay() history", {
    .ss <- function(d) {
      .w <- d$evid == 1 & d$amt %in% c(50, 10)
      cbind(d, ii = ifelse(.w, 12, 0), ss = ifelse(.w, 1, 0))
    }
    .m <- rxode2(.dde)
    for (.meth in c("dop853", "liblsoda", "cvode")) {
      .r <- lapply(list(.restart, .apart), function(d) {
        as.data.frame(rxSolve(.m, .ss(d), method = .meth, atol = 1e-9, rtol = 1e-9))[, c("time", "a", "b")]
      })
      expect_equal(.r[[1]], .r[[2]], tolerance = 1e-4, info = .meth)
    }
    # an output delay() of that occasion, with another reset after it
    .m <- rxode2(paste0(.dde, "la <- delay(a, 4)"))
    .second <- function(d) {
      d <- cbind(d, ii = ifelse(d$amt == 50, 12, 0), ss = ifelse(d$amt == 50, 1, 0))
      as.data.frame(rxSolve(.m, d, method = "dop853", atol = 1e-9, rtol = 1e-9))[4:7, c("time", "a", "b", "la")]
    }
    expect_equal(.second(.restart), .second(.apart), tolerance = 1e-4)
  })

  # subject 1 has resets that do not restart time; subject 2 has one that does,
  # which shifts the records of both.  An observation at each reset runs the
  # history up to it.
  .e <- function(time, evid = 0, amt = 0) data.frame(time = time, evid = evid, amt = amt)
  .goesOn <- cbind(
    id = 1,
    cmt = 1,
    rbind(
      .e(0, 1, 50),
      .e(c(1, 5, 10 - 1e-7)),
      .e(10, 3),
      .e(10.5),
      .e(11, 1, 30),
      .e(c(12, 12.7 - 1e-7)),
      .e(12.7, 3),
      .e(c(13, 14, 16, 30))
    )
  )
  .both <- rbind(.goesOn, cbind(id = 2, cmt = 1, rbind(.e(0, 1, 50), .e(c(1, 24)), .e(0, 3), .e(c(1, 2, 5)))))

  test_that("a delay() reaches before a reset that does not restart time", {
    for (.x in c("", "past(a, 3) <- 100 + 5 * t", "d/dt(c) <- delay(a, 11.5) - c")) {
      .m <- rxode2(paste0(.dde, .x))
      for (.meth in c("dop853", "liblsoda", "cvode")) {
        .one <- as.data.frame(rxSolve(.m, .goesOn, method = .meth, atol = 1e-9, rtol = 1e-9))
        .two <- as.data.frame(rxSolve(.m, .both, method = .meth, atol = 1e-9, rtol = 1e-9))
        .two <- .two[.two$id == 1, ]
        .cols <- intersect(c("time", "a", "b", "c"), names(.one))
        expect_equal(.two[, .cols], .one[, .cols], tolerance = 1e-4, ignore_attr = TRUE, info = paste(.meth, .x))
      }
    }
  })

  test_that("the GPU methods restart the delay() history", {
    skip_on_cran()
    .m <- rxode2(.dde)
    .expectSame(.m, c("a", "b"), method = "gpuT54", gpuBackend = "cpu", tolerance = 1e-4)
    # the device history cannot hold both kinds of reset
    expect_error(rxSolve(.m, .both, method = "gpuT54", gpuBackend = "cpu"), "restart time")
    expect_false(.rxGpuDelayMixedReset(.m, .restart))
    expect_false(.rxGpuDelayMixedReset(.m, .goesOn))
    expect_false(.rxGpuDelayMixedReset(rxode2("d/dt(a) <- -a"), .both))
  })
})
