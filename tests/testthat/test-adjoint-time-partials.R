# A dose whose alag() a parameter moves reads f() where it lands: the generated time derivatives (.rxTimePartials()) of
# f() enter the reverse sweep of every seeded engine, against central differences of the solve.
rxTest({
  .ctl <- list(atol = 1e-12, rtol = 1e-12, maxsteps = 500000L)
  .obs <- seq(0.13, 24, 0.71)
  .par <- c(tcl = -1, tv = 1, tlag = -0.7, tf = -0.3)
  .cs <- c("tcl", "tlag", "tf")
  .land <- 7 + exp(-0.7) # where the second dose lands
  .engines <- c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")
  .lsoda <- "liblsodaadj"
  .mod <- function(f, rhs = "") {
    paste0(
      "cl <- exp(tcl); v <- exp(tv)\nalag(cent) <- exp(tlag)\nf(cent) <- exp(tf",
      f,
      ")\nd/dt(cent) <- -cl/v*cent - cent/(7+cent)",
      rhs
    )
  }
  .doses <- et(amt = 100, time = 1, cmt = "cent") |>
    et(amt = 60, time = 7, cmt = "cent") |>
    et(amt = 50, time = 13, cmt = "cent")
  .ev <- function(e, wt = NULL) {
    .e <- as.data.frame(e)
    .e$id <- 1L
    if (!is.null(wt)) {
      .e$WT <- wt(.e$time)
    }
    .e
  }
  .adj <- function(txt, ev, method, p = .par, cs = .cs, ...) {
    .sw <- matrix(0, sum(ev$evid == 0), length(rxModelVars(txt)$state))
    .sw[, match("cent", rxModelVars(txt)$state)] <- 1
    .g <- suppressWarnings(do.call(
      rxSolveAdjointSeeded,
      c(list(txt, ev, p, cs, list(list(.sw)), method = method), .ctl, list(...))
    ))
    list(ok = as.integer(.g$ok), grad = .g$grad[[1]][1, ])
  }
  .right <- function(lab, txt, ev, p = .par, cs = .cs, methods = .engines, ...) {
    .m <- rxode2(txt)
    .y <- function(n, d) {
      p[n] <- p[n] + d
      .s <- as.data.frame(do.call(rxSolve, c(list(.m, p, ev), .ctl, list(...))))
      sum(.s$cent[.s$time %in% ev$time[ev$evid == 0]])
    }
    .h <- 1e-3
    .fd <- vapply(cs, function(n) (.y(n, -2 * .h) - 8 * .y(n, -.h) + 8 * .y(n, .h) - .y(n, 2 * .h)) / (12 * .h), 0)
    for (.me in methods) {
      .g <- .adj(txt, ev, .me, p, cs, ...)
      expect_equal(.g$ok, 1L, info = paste(lab, .me))
      expect_lt(max(abs(.g$grad - .fd)) / max(abs(.fd)), 1e-6, label = paste(lab, .me))
    }
  }
  .declined <- function(lab, txt, ev, p = .par, cs = .cs, methods = .engines, ...) {
    for (.me in methods) {
      .g <- .adj(txt, ev, .me, p, cs, ...)
      expect_equal(.g$ok, 0L, info = paste(lab, .me))
      expect_true(all(is.na(.g$grad)), info = paste(lab, .me))
    }
  }
  .step <- function(t) 1 + 0.1 * floor(t / 3)
  .smooth <- function(t) 0.7 + 0.09 * t + 0.05 * sin(t)
  .plain <- .doses |> et(.obs)

  test_that("f() that reads the time or the dose history of a lagged dose", {
    .right("time", .mod(" - 0.03*t"), .ev(.plain))
    .right("tafd0()", .mod(" - 0.03*tafd0()"), .ev(.plain))
    # (the one-step methods do not run a model that reads these)
    for (.f in c("tad0()", "tad()", "tlast()")) {
      .right(.f, .mod(paste0(" - 0.03*", .f)), .ev(.plain), methods = .lsoda)
    }
    .right("switch after the landing", .mod(sprintf(" - 0.2*(t > %.16g)*(t - 7)", .land + 1e-2)), .ev(.plain))
    .sh <- .ev(.plain)
    .sh$time <- .sh$time + 1e4
    .right("large time", .mod(" - 0.03*(t - 10000)"), .sh)
    .right(
      "replace and multiply",
      .mod(" - 0.03*t"),
      .ev(
        .doses |>
          et(amt = 30, time = 16, cmt = "cent", evid = 5) |>
          et(amt = 0.8, time = 19, cmt = "cent", evid = 6) |>
          et(.obs)
      )
    )
    .right(
      "multiply, history",
      .mod(" - 0.1*tad() - 0.03*tlast()"),
      .ev(.doses |> et(amt = 0.8, time = 19, cmt = "cent", evid = 6) |> et(.obs)),
      methods = .lsoda
    )
    .right("ODE", .mod("", " - 0.02*cent*exp(-0.3*tad0())*(1 + 0.1*sin(t))"), .ev(.plain), methods = .lsoda)
  })

  test_that("f() that reads a covariate interpolated in time", {
    for (.ip in c("locf", "nocb", "midpoint", "linear", "spline", "pchip")) {
      .wt <- if (.ip %in% c("locf", "nocb", "midpoint")) .step else .smooth
      .right(paste(.ip, "WT"), .mod(" - 0.1*WT*WT"), .ev(.plain, .wt), covsInterpolation = .ip)
      .right(
        paste(.ip, "WT, tad0()"),
        .mod(" - 0.1*WT - 0.03*tad0()"),
        .ev(.plain, .wt),
        methods = .lsoda,
        covsInterpolation = .ip
      )
    }
    .right(
      "switch and WT",
      .mod(sprintf(" - 0.2*(t > %.16g)*(t - 7) - 0.1*WT", .land + 1e-2)),
      .ev(.plain, .smooth),
      covsInterpolation = "linear"
    )
  })

  test_that("f() of an infusion: read at the landing time (a duration) or at the data time (a rate)", {
    .e <- list(
      rate = et(amt = 100, time = 1, cmt = "cent", rate = 40) |> et(amt = 60, time = 7, cmt = "cent", rate = 20),
      dur = et(amt = 100, time = 1, cmt = "cent", dur = 2.2) |> et(amt = 60, time = 7, cmt = "cent", dur = 3)
    )
    for (.k in names(.e)) {
      .v <- .ev(.e[[.k]] |> et(.obs), .smooth)
      for (.f in c("0.03*t + 0.1*WT", "0.2*tad()", "0.2*tad0()", "0.03*tlast()", "0.03*tafd0()", "0.03*t*tad0()")) {
        for (.at in c(FALSE, TRUE)) {
          .right(
            paste(.k, .f, .at),
            .mod(paste0(" - ", .f)),
            .v,
            methods = .lsoda,
            covsInterpolation = "linear",
            doseAtRecord = .at
          )
        }
      }
    }
    # a modeled one reads it at the data time too
    .pm <- c(.par, trate = log(40), tdur = 0.6)
    .mr <- .ev(
      et(amt = 100, time = 1, cmt = "cent", rate = -1) |> et(amt = 60, time = 7, cmt = "cent", rate = -1) |> et(.obs)
    )
    .rt <- function(f, r = "") paste0(.mod(f), "\nrate(cent) <- exp(trate", r, ")")
    for (.f in c("0.03*t", "0.2*tad0()", "0.03*tafd0()")) {
      .right(paste("modeled rate", .f), .rt(paste0(" - ", .f)), .mr, .pm, c(.cs, "trate"), methods = .lsoda)
    }
    expect_error(.adj(.rt("", " - 0.1*tad0()"), .mr, .lsoda, .pm, .cs), "reads the dose history")
    # the one-step methods have no such term for an infusion
    .os <- setdiff(.engines, .lsoda)
    .declined("dur, time", .mod(" - 0.03*t"), .ev(.e$dur |> et(.obs)), methods = .os)
    .right("rate, time", .mod(" - 0.03*t"), .ev(.e$rate |> et(.obs)), methods = .os)
    .declined("rate, tafd0()", .mod(" - 0.03*tafd0()"), .ev(.e$rate |> et(.obs)), methods = .os)
  })

  test_that("the dose reads its covariates at the landing time or at its record", {
    .txt <- .mod(" - 0.03*t - 0.1*WT")
    .right("doseAtRecord", .txt, .ev(.plain, .smooth), covsInterpolation = "linear", doseAtRecord = TRUE)
    .right("addlKeepsCov", .txt, .ev(.plain, .smooth), covsInterpolation = "linear", addlKeepsCov = TRUE)
  })

  test_that("a landing where f() is not smooth is declined, not a number", {
    .declined("switch", .mod(sprintf(" - 0.2*(t > %.16g)*(t - 7)", .land)), .ev(.plain))
    .declined("floor()", .mod(sprintf(" - 0.03*t*floor(1 + (t - %.16g)/9)", .land)), .ev(.plain))
    .right("floor() elsewhere", .mod(" - 0.03*t*floor(1.2 + t/9)"), .ev(.plain))
    .right("%% and abs()", .mod(" - 0.02*(t %% 5) - 0.01*abs(t - 9)"), .ev(.plain))
    .declined("no known derivative", .mod(" - 0.1*atan2(t, 3)"), .ev(.plain))
    # a covariate's record where the dose lands, without an observation
    .rec <- .plain |> et(.land, evid = 2)
    .up <- function(t) 1 + 0.1 * (t > 7.4) + 0.1 * (t > 7.6)
    for (.ip in c("locf", "nocb", "midpoint", "linear")) {
      .declined(.ip, .mod(" - 0.1*WT"), .ev(.rec, .up), covsInterpolation = .ip)
      # nothing changes there: right
      .right(.ip, .mod(" - 0.1*WT"), .ev(.rec, function(t) 1 + 0.2 * (t > 10)), covsInterpolation = .ip)
    }
  })

  test_that("two compartments, each with its own lag", {
    .two <- function(f) {
      paste0(
        "ka <- exp(tka); cl <- exp(tcl); v <- exp(tv)\nalag(depot) <- exp(tlag)\nf(depot) <- exp(tf",
        f,
        ")\nalag(cent) <- exp(tl2)\nf(cent) <- exp(tf - 0.02*t)
        d/dt(depot) <- -ka*depot\nd/dt(cent) <- ka*depot - cl/v*cent - cent/(7+cent)"
      )
    }
    .p <- c(.par, tka = 0.2, tl2 = -1.2)
    .c <- c(.cs, "tka", "tl2")
    .e <- et(amt = 100, time = 1, cmt = "depot") |>
      et(amt = 60, time = 7, cmt = "cent") |>
      et(amt = 50, time = 13, cmt = "depot") |>
      et(.obs)
    .right("two lags", .two(" - 0.03*t - 0.1*WT"), .ev(.e, .smooth), .p, .c, covsInterpolation = "linear")
    # the last dose is the dose itself; the first one may move with another lag
    .right("tlast()", .two(" - 0.03*tlast()"), .ev(.e), .p, .c, methods = .lsoda)
    expect_error(.adj(.two(" - 0.03*tlast(cent)"), .ev(.e), .lsoda, .p, .c), "depends on a state")
    .declined("tfirst()", .two(" - 0.03*tfirst()"), .ev(.e), .p, .c, methods = .lsoda)
  })

  test_that("a model that does not read the time gets no time rows", {
    .txt <- function(m, ...) .rxAdjointExpand(rxode2(m), c("tcl", "tf"), slots = FALSE, ...)$text
    expect_false(grepl("rx__adjT[im]", .txt(.mod(""))))
    expect_false(grepl("rx__adjT[im]", .txt(.mod(" - 0.1*WT"), timeCovs = character(0))))
    expect_false(grepl("rx__adjT[im]", .txt(sub("alag[^\n]*\n", "", .mod(" - 0.03*t")))))
    expect_true(grepl("rx__adjTime_", .txt(.mod(" - 0.03*t"))))
    expect_true(grepl("rxCovSlope(WT,11)", .txt(.mod(" - 0.1*WT")), fixed = TRUE))
  })
})
