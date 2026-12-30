# Where a state sits at an equilibrium the error test of the states sees nothing, while the state's sensitivities move:
# the one-step methods with an error test (ros4s, dop853s, ...) always have a sensitivity in it (rxAdjComp.h).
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
  withr::local_options(rxode2.useLinCmt = FALSE)
  .solve <- function(txt, ev, p, tol, method, ...) {
    rxSolveAdjointRk4(txt, ev, params = p, calcSens = names(p), method = method, atol = tol, rtol = tol, ...)
  }
  .methods <- c("ros4s", "dop853s", "dop5s", "dop853s+ros4s")
  .turn <- "d/dt(r) <- exp(lkin) - exp(lkout)*r\nr(0) <- 50"
  .pT <- c(lkin = log(10), lkout = log(0.2))

  test_that("a turnover state at its baseline: the error follows the tolerance, also with few observations", {
    .t <- c(12, 48)
    .ref <- 50 * (1 - exp(-0.2 * .t))
    for (.m in .methods) {
      for (.tol in c(1e-6, 1e-9)) {
        .a <- .solve(.turn, et(.t), .pT, .tol, .m)
        expect_equal(.a$r, c(50, 50), tolerance = 1e-12)
        expect_lt(max(abs(.a$rx__sens_r_BY_lkin__ / .ref - 1)), 10 * .tol, label = paste(.m, .tol))
        expect_lt(max(abs(.a$rx__sens_r_BY_lkout__ / .ref + 1)), 10 * .tol, label = paste(.m, .tol))
      }
    }
  })

  test_that("the rate is zero at the records: a window between two model times, a diurnal rate", {
    .rate <- function(w) paste0("d/dt(r) <- (exp(lkin) - exp(lkout)*r)*", w, "\nr(0) <- 50")
    .win <- paste0("mtime(a1) <- 5\nmtime(a2) <- 8\n", .rate("(t > a1)*(t < a2)"))
    .day <- .rate("(1 - cos(2*3.14159265358979*t/24))")
    for (.m in .methods) {
      for (.tol in c(1e-6, 1e-9)) {
        .a <- .solve(.win, et(c(4, 24)), .pT, .tol, .m)
        expect_equal(tail(.a$rx__sens_r_BY_lkin__, 1), 50 * (1 - exp(-0.6)), tolerance = 10 * .tol, label = .m)
        .a <- .solve(.day, et(24), .pT, .tol, .m)
        expect_equal(.a$rx__sens_r_BY_lkin__, 50 * (1 - exp(-4.8)), tolerance = 10 * .tol, label = .m)
      }
    }
  })

  test_that("a start slightly off the baseline is as good as one on it", {
    for (.m in .methods) {
      for (.r0 in c(50.00005, 50.0005, 50.05)) {
        .a <- .solve(sub("<- 50", paste("<-", .r0), .turn), et(24), .pT, 1e-6, .m)
        expect_equal(.a$rx__sens_r_BY_lkin__, 50 * (1 - exp(-4.8)), tolerance = 1e-5, label = paste(.m, .r0))
      }
    }
  })

  test_that("back-to-back infusions hold the state, not its derivative to f()", {
    .e <- et(amt = 120, rate = 10, ii = 12, addl = 30, cmt = "c") |> et(361)
    # by differences: c(361) after 31 infusions of 12 h at f = 1 +- h (the last stop moves with f)
    .m0 <- rxode2("d/dt(c) <- -0.1*c\nf(c) <- exp(lf)")
    .c <- function(lf) rxSolve(.m0, c(lf = lf), .e, method = "dop853", atol = 1e-13, rtol = 1e-13, hmax = 0.1)$c
    .fd <- (.c(1e-4) - .c(-1e-4)) / 2e-4
    for (.m in .methods) {
      .a <- .solve("d/dt(c) <- -exp(lk)*c\nf(c) <- exp(lf)", .e, c(lk = log(0.1), lf = 0), 1e-9, .m)
      expect_equal(.a$rx__sens_c_BY_lf__, .fd, tolerance = 1e-6, label = .m)
    }
  })

  test_that("the derivative to f() at f() = 0, with and without a steady state", {
    .txt <- "d/dt(cent) <- -exp(tcl)*cent\nf(cent) <- tF"
    .t <- c(1, 2.5, 6)
    .k <- exp(-1)
    for (.m in .methods) {
      .a <- .solve(.txt, et(amt = 100, cmt = "cent") |> et(.t), c(tcl = -1, tF = 0), 1e-8, .m)
      expect_equal(.a$rx__sens_cent_BY_tF__, 100 * exp(-.k * .t), tolerance = 1e-6, label = .m)
      .a <- .solve(.txt, et(amt = 100, cmt = "cent", ss = 1, ii = 12) |> et(.t), c(tcl = -1, tF = 0), 1e-8, .m)
      expect_equal(
        .a$rx__sens_cent_BY_tF__,
        100 * exp(-.k * .t) / (1 - exp(-12 * .k)),
        tolerance = 1e-6,
        label = paste(.m, "ss")
      )
    }
  })

  test_that("the derivative to f() at f() = 0 into a compartment that is nearly empty, not empty", {
    .t <- c(24, 36)
    .txt <- "d/dt(c) <- -0.3*c*(1 + cos(2*3.14159265358979*t/24))\nc(0) <- y0\nf(c) <- tF"
    .H <- function(t) 0.3 * (t + 12 / pi * sin(2 * pi * t / 24))
    for (.m in .methods) {
      for (.y0 in c(0, 1e-14, 1e-9, 1e-6, 1e-3)) {
        .a <- rxSolveAdjointRk4(
          .txt,
          et(amt = 100, cmt = "c", time = 12) |> et(.t),
          params = c(tF = 0, y0 = .y0),
          calcSens = "tF",
          method = .m,
          atol = 1e-6,
          rtol = 1e-6
        )
        expect_equal(.a$rx__sens_c_BY_tF__, 100 * exp(.H(12) - .H(.t)), tolerance = 2e-5, label = paste(.m, .y0))
      }
    }
  })

  test_that("a model in other units takes the same steps", {
    # target-mediated disposition; s = 1e-9 is mol/L for nmol/L
    .p <- c(lka = -1, lkel = -2, lkoff = -1)
    .one <- function(s, method, maxsteps = 70000L) {
      .txt <- sprintf(
        paste(
          "d/dt(a) <- -exp(lka)*a",
          "d/dt(d) <- exp(lka)*a/3 - exp(lkel)*d - d*r/%1$g + exp(lkoff)*rc",
          "d/dt(r) <- 0.1*%1$g - 0.1*r - d*r/%1$g + exp(lkoff)*rc",
          "d/dt(rc) <- d*r/%1$g - (exp(lkoff) + 0.1)*rc",
          "r(0) <- %1$g",
          sep = "\n"
        ),
        s
      )
      .a <- rxSolveAdjointRk4(
        .txt,
        et(amt = 10 * s, cmt = "a") |> et(c(0.5, 2, 6, 12, 24)),
        params = .p,
        calcSens = names(.p),
        method = method,
        atol = 1e-8 * s,
        rtol = 1e-8,
        maxsteps = maxsteps
      )
      as.matrix(as.data.frame(.a)[, c("d", "r", "rx__sens_d_BY_lkel__", "rx__sens_r_BY_lkoff__")]) / s
    }
    for (.m in .methods) {
      .r <- .one(1, .m)
      # (1e-10: far below the error of the steps themselves)
      for (.s in c(1e-9, 1e-4, 1e6)) {
        expect_equal(.one(.s, .m), .r, tolerance = 1e-10, label = paste(.m, .s))
      }
      .n <- .minSteps(function(n) .one(1, .m, n))
      expect_identical(.minSteps(function(n) .one(1e-9, .m, n)), .n, label = paste(.m, "steps"))
    }
  })

  test_that("a state at the edge of what its equation is defined for", {
    .txt <- "d/dt(d) <- -exp(lk)*d\nd/dt(x) <- exp(ls)*sqrt(1 - x)*(d + 1)*0.1 - 0.1*x\nx(0) <- 0.9999999"
    .p <- c(lk = -1, ls = -2)
    .e <- et(amt = 1, cmt = "d") |> et(c(0.5, 2, 6, 12))
    .m0 <- rxode2(.txt)
    .x <- function(ls) rxSolve(.m0, c(lk = -1, ls = ls), .e, method = "dop853", atol = 1e-13, rtol = 1e-13)$x
    .fd <- (.x(-2 + 1e-4) - .x(-2 - 1e-4)) / 2e-4
    for (.m in .methods) {
      expect_equal(.solve(.txt, .e, .p, 1e-8, .m)$rx__sens_x_BY_ls__, .fd, tolerance = 1e-6, label = .m)
    }
  })

  test_that("t54s has the error estimate of its method: a tight tolerance is no matter of tiny steps", {
    .a <- .solve("d/dt(c) <- -exp(lk)*c\nc(0) <- 100", et(c(1, 12)), c(lk = -1), 1e-12, "t54s", maxsteps = 5000)
    .k <- exp(-1)
    expect_equal(.a$c, 100 * exp(-.k * c(1, 12)), tolerance = 1e-10)
    expect_equal(.a$rx__sens_c_BY_lk__, -100 * .k * c(1, 12) * exp(-.k * c(1, 12)), tolerance = 1e-10)
  })

  test_that("resting and moving subjects of one data set, 1 and 2 threads", {
    .e <- rbind(
      data.frame(id = 1, time = c(0, 12, 48), amt = 0, evid = c(1, 0, 0), cmt = "c"),
      data.frame(id = 2, time = c(0, 12, 48), amt = c(100, 0, 0), evid = c(1, 0, 0), cmt = "c")
    )
    .txt <- paste0("d/dt(c) <- -exp(lk)*c\n", sub("*r", "*r*(1 + c/(5 + c))", .turn, fixed = TRUE))
    .r <- lapply(1:2, function(.n) as.data.frame(.solve(.txt, .e, c(lk = -1, .pT), 1e-8, "ros4s", cores = .n)))
    expect_identical(.r[[1]], .r[[2]])
    .one <- .solve(.txt, .e[.e$id == 2, -1], c(lk = -1, .pT), 1e-8, "ros4s")
    expect_identical(.r[[1]]$rx__sens_r_BY_lkin__[.r[[1]]$id == 2], .one$rx__sens_r_BY_lkin__)
  })

  test_that("a model time switches the right-hand side inside a steady state too", {
    .txt <- paste(
      "d/dt(d) <- -exp(lka)*d",
      "mtime(m1) <- 1.7",
      "d/dt(c) <- exp(lka)*d*(1 + (t > m1)) - exp(lcl)*c",
      sep = "\n"
    )
    .e <- et(amt = 100, cmt = "d", ss = 1, ii = 12) |> et(c(1, 5, 11))
    .p <- c(lka = log(1.35), lcl = log(0.135))
    .s <- as.data.frame(rxSolve(
      rxode2(.txt, calcSens = names(.p)),
      .p,
      .e,
      method = "dop853",
      atol = 1e-11,
      rtol = 1e-11
    ))
    for (.m in c("dop853s", "ros4s", "liblsodaadj")) {
      .a <- .solve(.txt, .e, .p, 1e-9, .m)
      expect_equal(.a$c, .s$c, tolerance = 1e-7, label = .m)
      expect_equal(.a$rx__sens_c_BY_lcl__, .s$rx__sens_c_BY_lcl__, tolerance = 1e-6, label = .m)
    }
  })

  test_that("a model time reads variables that are assigned more than once", {
    .p <- c(lka = 0.3, lcl = -2)
    .ode <- "mtime(m1) <- tl\nd/dt(d) <- -exp(lka)*d\nd/dt(c) <- exp(lka)*d*(1 + (t > m1)) - exp(lcl)*c"
    for (.ss in 0:1) {
      .e <- data.frame(
        time = c(0, 1, 3, 5, 11),
        amt = c(100, 0, 0, 0, 0),
        evid = c(1, 0, 0, 0, 0),
        cmt = c("d", "c", "c", "c", "c"),
        ii = c(12 * .ss, 0, 0, 0, 0),
        ss = c(.ss, 0, 0, 0, 0),
        wt = 140
      )
      for (.tl in c(
        "tl <- 2\ntl <- tl*wt/70",
        "tl <- 1.1\nif (wt > 30) {\n  tl <- tl*2\n}",
        "tl <- wt/70",
        "if (wt > 30) {\n  tl <- 2\n} else {\n  tl <- 5\n}"
      )) {
        .txt <- paste(.tl, .ode, sep = "\n")
        .s <- as.data.frame(rxSolve(
          rxode2(.txt, calcSens = names(.p)),
          .p,
          .e,
          method = "dop853",
          atol = 1e-11,
          rtol = 1e-11
        ))
        for (.m in c("dop853s", "ros4s", "liblsodaadj")) {
          .a <- .solve(.txt, .e, .p, 1e-9, .m)
          expect_equal(.a$c, .s$c, tolerance = 1e-7, label = paste(.m, .tl))
          expect_equal(.a$rx__sens_c_BY_lcl__, .s$rx__sens_c_BY_lcl__, tolerance = 1e-6, label = paste(.m, .tl))
        }
      }
      # below the equations, which then read the value of the previous record, as in a plain solve
      .txt <- "d/dt(d) <- -exp(lka)*d\nd/dt(c) <- exp(lka)*d*(1 + (t > m1)) - exp(lcl)*c\nmtime(m1) <- 1.7"
      .s <- rxSolve(rxode2(.txt), .p, .e, method = "dop853", atol = 1e-11, rtol = 1e-11)
      expect_equal(.solve(.txt, .e, .p, 1e-9, "ros4s")$c, .s$c, tolerance = 1e-7)
    }
  })

  test_that("radauiia5 reads a switch at the end of an interval from the interval's side", {
    .m <- rxode2("d/dt(d) <- -1.35*d\nmtime(m1) <- 1.7\nd/dt(c) <- 1.35*d*(1 + (t > m1)) - 0.135*c")
    # (0.500001: the steps do not add up to 1.7 exactly)
    .e <- et(amt = 100, cmt = "d") |> et(c(0.5, 0.500001, 1.7))
    .c <- function(method) rxSolve(.m, .e, method = method, atol = 1e-12, rtol = 1e-12)$c
    expect_equal(.c("radauiia5"), .c("dop853"), tolerance = 1e-9)
  })
})
