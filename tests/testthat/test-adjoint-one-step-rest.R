# Where a state sits at an equilibrium the error test of the forward solve sees nothing, while the state's sensitivities
# move: the methods with an error test (ros4s: ros4's own; dop853s, ...: theirs) solve such a subject with a displaced
# companion that has a say in the steps (rxAdjRest.h, as liblsodaadj, #3082).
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

  test_that("radauiia5 reads a switch at the end of an interval from the interval's side", {
    .m <- rxode2("d/dt(d) <- -1.35*d\nmtime(m1) <- 1.7\nd/dt(c) <- 1.35*d*(1 + (t > m1)) - 0.135*c")
    # (0.500001: the steps do not add up to 1.7 exactly)
    .e <- et(amt = 100, cmt = "d") |> et(c(0.5, 0.500001, 1.7))
    .c <- function(method) rxSolve(.m, .e, method = method, atol = 1e-12, rtol = 1e-12)$c
    expect_equal(.c("radauiia5"), .c("dop853"), tolerance = 1e-9)
  })
})
