# A switch of the right-hand side at a fixed time after a dose (tad() > 1) moves with the dose's modeled alag() and
# with the parameters of its threshold: the forward sensitivities jump there (#3251).
rxTest({
  .slv <- function(m, p, ev, ...) {
    as.data.frame(rxSolve(
      m,
      p,
      ev,
      returnType = "data.frame",
      atol = 1e-12,
      rtol = 1e-12,
      ssAtol = 1e-12,
      ssRtol = 1e-12,
      maxsteps = 500000L,
      ...
    ))
  }
  .diff <- function(f, p, v, h = 1e-4) {
    .d <- base::replace(0 * p, v, h)
    (8 * (f(p + .d) - f(p - .d)) - (f(p + 2 * .d) - f(p - 2 * .d))) / (12 * h)
  }
  # first- and second-order sensitivities of cent against central differences (of the states, and of the first order)
  .check <- function(txt, ev, p, info = txt, ..., tol = 1e-5) {
    .v <- names(p)
    .m <- rxode2(txt)
    expect_no_warning(.m1 <- rxode2(txt, calcSens = .v))
    expect_no_warning(.m2 <- rxode2(txt, calcSens = .v, calcSens2 = .v))
    .s <- .slv(.m2, p, ev, ...)
    expect_equal(.s$cent, .slv(.m, p, ev, ...)$cent, tolerance = 1e-8, info = info)
    for (.p in .v) {
      .n <- paste0("rx__sens_cent_BY_", .p, "__")
      .fd <- .diff(function(q) .slv(.m, q, ev, ...)$cent, p, .p)
      expect_equal(.s[[.n]], .fd, tolerance = tol, info = info)
      for (.q in .v) {
        .fd <- .diff(function(q) .slv(.m1, q, ev, ...)[[.n]], p, .q)
        expect_equal(.s[[paste0("rx__sens_cent_BY_", .p, "_BY_", .q, "__")]], .fd, tolerance = 10 * tol, info = info)
      }
    }
  }
  .mod <- function(cond, lag = "alag(cent) <- exp(tl)") {
    paste0("k <- 0.5\nif (", cond, ") k <- 0.7\n", lag, "\nd/dt(cent) <- -k*cent*(1 + 0.001*cent)")
  }
  .p <- c(tl = log(0.5), tp = 0.1)
  .obs <- c(0.9, 2.23, 3.71, 5.93, 8.31, 10.74)

  test_that("a switch at a fixed time after a lagged dose matches the closed form (#3251)", {
    skip_on_cran()
    .f <- function(p, t) {
      .u <- t - exp(p[["tl"]])
      .c <- exp(p[["tp"]])
      ifelse(.u < 0, 0, 100 * exp(-0.5 * pmin(.u, .c) - 0.7 * pmax(.u - .c, 0)))
    }
    .txt <- "k <- 0.5\nif (tad() > exp(tp)) k <- 0.7\nalag(cent) <- exp(tl)\nd/dt(cent) <- -k*cent"
    .t <- c(1, 2, 4, 8)
    .m <- rxode2(.txt, calcSens = c("tl", "tp"), calcSens2 = c("tl", "tp"))
    for (.method in c("liblsoda", "dop853", "ros4", "cvode")) {
      .s <- .slv(.m, .p, et(amt = 100) |> et(.t), method = .method)
      expect_equal(.s$cent, .f(.p, .t), tolerance = 1e-7, info = .method)
      for (.v in c("tl", "tp")) {
        .d1 <- function(q) .diff(function(r) .f(r, .t), q, .v)
        expect_equal(.s[[paste0("rx__sens_cent_BY_", .v, "__")]], .d1(.p), tolerance = 1e-6, info = .method)
        for (.w in c("tl", "tp")) {
          expect_equal(
            .s[[paste0("rx__sens_cent_BY_", .v, "_BY_", .w, "__")]],
            .diff(.d1, .p, .w),
            tolerance = 1e-5,
            info = .method
          )
        }
      }
    }
  })

  test_that("every way to write the threshold has its jump", {
    skip_on_cran()
    .ev <- et(amt = 100) |> et(amt = 60, time = 5) |> et(.obs)
    for (.c in c(
      "tad() > 1",
      "tad() < exp(tp)",
      "tad(cent) >= exp(tp)",
      "tad0() > exp(tp)",
      "t > tlast() + exp(tp)",
      "exp(tp) < t - tlast(cent)",
      "2*tad() - 3*exp(tp) > 0",
      "tafd() > 2 + exp(tp)",
      "tad() > 0.8 && tad() < 2.1"
    )) {
      .check(.mod(.c), .ev, .p[c("tl", if (grepl("tp", .c)) "tp")])
    }
    # a parameter in the threshold, no modeled lag
    .check(.mod("tad() > exp(tp)", ""), .ev, .p["tp"])
  })

  test_that("every dose of a regimen has its own switch", {
    skip_on_cran()
    .txt <- .mod("tad() > exp(tp)")
    for (.ev in list(
      addl = et(amt = 40, ii = 2.5, addl = 3) |> et(.obs),
      # the switch always comes after the next dose, but for the last one
      overtaken = et(amt = 40, ii = 1, addl = 3) |> et(.obs),
      dur = et(amt = 60, dur = 1.3, ii = 4, addl = 1) |> et(.obs),
      rate = et(amt = 60, rate = 80, ii = 4, addl = 1) |> et(.obs),
      reset = et(amt = 60) |> et(amt = 50, time = 4, evid = 4) |> et(.obs),
      ss1 = et(amt = 40, ii = 4, ss = 1, addl = 1) |> et(.obs),
      ss1inf = et(amt = 40, ii = 4, ss = 1, dur = 1.6) |> et(.obs),
      ss2 = et(amt = 60) |> et(amt = 40, time = 2, ii = 4, ss = 2) |> et(.obs)
    )) {
      .check(.txt, .ev, .p, info = paste(format(as.data.frame(.ev)[1, ]), collapse = " "), tol = 1e-4)
    }
  })

  test_that("a dose at the time of the switch comes first", {
    skip_on_cran()
    # tad() > 2 with doses 2 apart switches after the last one only
    .check(.mod("tad() > 2"), et(amt = 40, ii = 2, addl = 2) |> et(.obs), .p["tl"])
  })

  test_that("two compartments with their own lag, one threshold in two equations", {
    skip_on_cran()
    .txt <- paste(
      "ka <- 0.5",
      "if (tad(depot) > exp(tp)) ka <- 0.8",
      "alag(depot) <- exp(tl)",
      "alag(cent) <- 0.6*exp(tl)",
      "d/dt(depot) <- -ka*depot",
      "d/dt(cent) <- ka*depot - 0.2*cent*(1 + 0.5*(tad(cent) > 1.2))",
      sep = "\n"
    )
    .check(.txt, et(amt = 100, cmt = "depot") |> et(amt = 60, time = 3, cmt = "cent") |> et(.obs, cmt = "cent"), .p)
  })

  test_that("thresholds that coincide jump once when they move together, else the solve fails", {
    skip_on_cran()
    .two <- function(a, b) {
      paste0(
        "alag(cent) <- exp(tl)\nd/dt(cent) <- -cent*(0.5 + 0.2*(",
        a,
        ") + 0.1*(",
        b,
        "))"
      )
    }
    .ev <- et(amt = 100) |> et(.obs)
    .check(.two("tad() > 1", "tad(cent) > 1"), .ev, .p["tl"])
    .m <- rxode2(.two("tad() > 1.5", "tad() > exp(tp)"), calcSens = c("tl", "tp"))
    .out <- capture.output(
      expect_error(suppressWarnings(.slv(.m, c(tl = log(0.5), tp = log(1.5)), .ev)), "could not solve")
    )
    expect_true(any(grepl("falls at the same time and does not move with it", .out)))
  })

  test_that("what has no jump warns", {
    skip_on_cran()
    expect_warning(rxode2(.mod("tad()^2 > 4"), calcSens = "tl"), "has no jump")
    expect_warning(rxode2(.mod("tad() > 0.1*cent"), calcSens = "tl"), "has no jump")
    expect_warning(
      rxode2(.mod("tad() > exp(tp)", ""), calcSens = "tp", calcSens2 = "tp", calcSens3 = "tp"),
      "has no jump"
    )
    # nothing moves, or the dose itself does
    expect_no_warning(rxode2(.mod("tad() > 0"), calcSens = "tl"))
    expect_no_warning(rxode2("k <- exp(lk)\nif (tad() > 1) k <- 0.7\nd/dt(cent) <- -k*cent", calcSens = "lk"))
  })
})
