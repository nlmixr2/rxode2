## A midpoint covariate inside an interval is the mean of its two records, also
## at the data time of a record that has no value of its own (#3096)

rxTest({
  test_that("midpoint is the interval's mean when a record without a covariate is at its middle (#3096)", {
    # A lagged infusion's stop, and an addl repeat, have no wt and keep their
    # data time, here the middle of an interval linCmt() advances over
    .txt <- "cl <- 0.4 * wt\nv <- 2\nalag(central) <- 13\n"
    .ode <- rxode2(paste0(.txt, "d/dt(central) <- -cl / v * central\ncp <- central / v"))
    .lin <- list(
      linCmt = rxode2(paste0(.txt, "cp <- linCmt()")),
      mixed = rxode2(paste0(.txt, "cp <- linCmt()\nd/dt(eff) <- 0.1 * cp - 0.2 * eff"))
    )
    .solve <- function(m, ev, interp) {
      rxSolve(m, ev, covsInterpolation = interp, returnType = "data.frame", atol = 1e-12, rtol = 1e-12)$cp
    }
    .ss <- data.frame(
      time = c(2.5, 6, 22),
      evid = c(1, 1, 0),
      amt = c(100, 100, 0),
      rate = c(25, 0, 0),
      ss = c(0, 1, 0),
      ii = c(0, 12, 0),
      addl = 0,
      cmt = "central",
      wt = c(0.71, 0.78, 1.34)
    )
    .ev <- list(
      # the ss = 1 dose cancels the infusion, whose stop is at 6.5 in (6, 7)
      cancelled = .ss,
      # an infusion that is given, its stop at 16.5 in (16, 17)
      given = data.frame(
        time = c(0, 12.5, 16, 17, 32),
        evid = c(1, 1, 0, 0, 0),
        amt = c(50, 100, 0, 0, 0),
        rate = c(0, 25, 0, 0, 0),
        ss = 0,
        ii = 0,
        addl = 0,
        cmt = "central",
        wt = c(0.6, 0.71, 0.78, 3, 1.34)
      ),
      # an addl repeat at 16 in (15, 17)
      addl = data.frame(
        time = c(0, 11, 15, 17, 40),
        evid = c(1, 1, 0, 0, 0),
        amt = c(50, 100, 0, 0, 0),
        rate = 0,
        ss = 0,
        ii = c(0, 5, 0, 0, 0),
        addl = c(0, 1, 0, 0, 0),
        cmt = "central",
        wt = c(0.6, 0.71, 0.78, 3, 1.34)
      )
    )
    for (.e in names(.ev)) {
      for (.ci in c("locf", "nocb", "midpoint")) {
        .ref <- .solve(.ode, .ev[[.e]], .ci)
        for (.m in names(.lin)) {
          expect_equal(.solve(.lin[[.m]], .ev[[.e]], .ci), .ref, tolerance = 1e-8, label = paste(.e, .ci, .m))
        }
      }
    }
    expect_equal(.solve(.lin$linCmt, .ss, "midpoint"), .solve(.lin$linCmt, .ss[-1, ], "midpoint"), tolerance = 1e-10)
  })

  test_that("a midpoint covariate keeps the interval's mean at a record without a value of its own (#3096)", {
    # The lagged infusion's stop has no wt and keeps its data time, 6.5: the
    # middle of (6, 7), where a fixed-step solver evaluates a stage.
    .txt <- "d/dt(cc) = k * wt\nd/dt(inf) = 0\nalag(inf) = 13"
    .m <- rxode2(.txt)
    .d <- data.frame(
      id = 1L,
      time = c(0, 2.5, 6, 7, 22),
      evid = c(0, 1, 0, 0, 0),
      amt = c(0, 100, 0, 0, 0),
      rate = c(0, 25, 0, 0, 0),
      cmt = c("cc", "inf", "cc", "cc", "cc"),
      wt = c(10, 14, 18, 30, 22)
    )
    .exact <- c(0, cumsum(diff(.d$time) * (.d$wt[-1] + .d$wt[-5]) / 2))[-2]
    for (.method in c("rk4", "midpoint", "ros4", "dop853", "liblsoda")) {
      .s <- rxSolve(
        .m,
        .d,
        params = c(k = 1),
        method = .method,
        covsInterpolation = "midpoint",
        atol = 1e-12,
        rtol = 1e-12
      )
      expect_equal(.s$cc, .exact, tolerance = 1e-9, label = .method)
    }
    for (.method in c("rk4s", "ros4s", "dop853s")) {
      .s <- rxSolveAdjointRk4(
        .txt,
        .d,
        params = c(k = 1),
        calcSens = "k",
        method = .method,
        covsInterpolation = "midpoint",
        atol = 1e-12,
        rtol = 1e-12
      )
      expect_equal(.s$cc, .exact, tolerance = 1e-9, label = .method)
      expect_equal(.s$rx__sens_cc_BY_k__, .exact, tolerance = 1e-9, label = .method)
    }
  })

  test_that("an R error inside a linCmt() interval does not change the next solve's steady state (#3096)", {
    # fails at the mean of the first interval's wt, read only inside it
    rxT3096 <- function(x) {
      if (isTRUE(all.equal(x, 2))) {
        stop("boom")
      }
      x
    }
    .lin <- rxode2("cl <- rxT3096(wt)\nv <- 2\ncp <- linCmt()")
    .ode <- rxode2("d/dt(central) <- -0.2 * wt * central")
    .solve <- function(m, ev) {
      rxSolve(m, ev, covsInterpolation = "midpoint", returnType = "data.frame", cores = 1L)
    }
    .err <- data.frame(time = 0:2, evid = c(1, 0, 0), amt = c(100, 0, 0), wt = c(1, 3, 5))
    .ss <- data.frame(
      time = 0:2,
      evid = c(0, 1, 0),
      amt = c(0, 100, 0),
      ii = c(0, 12, 0),
      ss = c(0, 1, 0),
      wt = c(1, NA, 3)
    )
    .ref <- .solve(.ode, .ss)
    expect_error(suppressMessages(suppressWarnings(.solve(.lin, .err))))
    expect_equal(.solve(.ode, .ss), .ref)
  })
})
