rxTest({
  # A right-hand side switching at a modeled time (mtime()) that moves with a
  # sensitivity parameter: the sensitivities jump at the switch.
  .mtModel <- function(sw) {
    paste0(
      "ka <- exp(lka); cl <- exp(lcl); v <- exp(lv)\n",
      "mtime(tsw) <- exp(ltsw + 0.2 * lka)\n",
      sw,
      "\n",
      "d/dt(depot) <- -ka * depot\n",
      "d/dt(center) <- ka * depot - (cl / v + kx) * center\n"
    )
  }
  .th <- c(lka = 0.45, lcl = 1, lv = 3.45, ltsw = log(2))
  .obs <- c(0.5, 1, 1.9, 2.5, 4, 8, 12)
  .ev <- et(amt = 320, cmt = "depot") |> et(.obs)
  .ps <- c("lka", "lcl", "ltsw")
  .rich <- function(f, nm, h = 1e-3) {
    .g <- function(h) {
      .a <- .th
      .b <- .th
      .a[nm] <- .a[nm] + h
      .b[nm] <- .b[nm] - h
      (f(.a) - f(.b)) / (2 * h)
    }
    (4 * .g(h / 2) - .g(h)) / 3
  }
  .rel <- function(a, f) max(abs(a - f) / pmax(abs(f), 1e-6))

  for (.sw in c(
    "kx <- 0.3 * (t >= tsw)",
    "if (t >= tsw) {kx <- 0.3 + 0.01 * cl} else {kx <- 0.05 * exp(-0.1 * t)}"
  )) {
    .code <- .mtModel(.sw)
    .m0 <- rxode2(.code)
    .m1 <- rxode2(.code, calcSens = .ps)
    .m2 <- rxode2(.code, calcSens = .ps, calcSens2 = .ps)
    for (.meth in c("liblsoda", "dop853")) {
      test_that(paste("moving mtime() sensitivities are exact:", .meth, .sw), {
        .slv <- function(m, p) {
          # the mtime() record's own row sits at the moving time
          .d <- as.data.frame(rxSolve(m, p, .ev, method = .meth, atol = 1e-12, rtol = 1e-12))
          .d[.d$time %in% .obs, ]
        }
        .s1 <- .slv(.m1, .th)
        .s2 <- .slv(.m2, .th)
        # the sensitivity models keep the modeled time
        expect_equal(.s1$center, .slv(.m0, .th)$center, tolerance = 1e-10)
        for (.p in .ps) {
          .f <- .rich(function(x) .slv(.m0, x)$center, .p)
          .col <- paste0("rx__sens_center_BY_", .p, "__")
          expect_lt(.rel(.s1[[.col]], .f), 1e-6)
          expect_lt(.rel(.s2[[.col]], .f), 1e-6)
        }
        for (.p in .ps) {
          for (.q in .ps) {
            .col <- paste0("rx__sens_center_BY_", .p, "_BY_", .q, "__")
            if (!.col %in% names(.s2)) {
              next
            }
            .f <- .rich(function(x) .slv(.m1, x)[[paste0("rx__sens_center_BY_", .p, "__")]], .q)
            expect_lt(.rel(.s2[[.col]], .f), 1e-5)
          }
        }
      })
    }
  }

  test_that("moving mtime() sensitivities are exact with dense output and with delay()", {
    # a dense driver interpolated over the mtime() record and lost the jump; a
    # delay() model always solves densely
    .code0 <- .mtModel("kx <- 0.3 * (t >= tsw)")
    .codeD <- sub(
      "* center\n",
      "* center + 0.05 * delay(center, 0.5)\n",
      .code0,
      fixed = TRUE
    )
    .obsD <- c(.obs, 2.3, 2.6, 3)
    .evD <- et(amt = 320, cmt = "depot") |> et(.obsD)
    for (.cs in list(
      list(.code0, "dop853", TRUE, .ev, .obs),
      list(.code0, "dop5", TRUE, .ev, .obs),
      list(.codeD, "dop853", TRUE, .evD, .obsD),
      list(.codeD, "liblsoda", FALSE, .evD, .obsD)
    )) {
      .m0 <- rxode2(.cs[[1]])
      .m1 <- rxode2(.cs[[1]], calcSens = .ps)
      .slv <- function(m, p) {
        .d <- suppressWarnings(as.data.frame(rxSolve(
          m,
          p,
          .cs[[4]],
          method = .cs[[2]],
          dense = .cs[[3]],
          atol = 1e-12,
          rtol = 1e-12
        )))
        .d <- .d[.d$time %in% .cs[[5]], ]
        .d[!duplicated(.d$time), ]
      }
      .s1 <- .slv(.m1, .th)
      for (.p in .ps) {
        # relative to the largest value: the sensitivities cross zero, and
        # the finite difference of an adaptive dense solve is noisy at h < 1e-2
        .f <- .rich(function(x) .slv(.m0, x)$center, .p, h = 1e-2)
        expect_lt(
          max(abs(.s1[[paste0("rx__sens_center_BY_", .p, "__")]] - .f)) / max(abs(.f)),
          1e-6,
          label = paste(.cs[[2]], .cs[[3]], grepl("delay", .cs[[1]]), .p)
        )
      }
    }
  })

  test_that("third order at a moving mtime() warns and keeps the smoothed step", {
    .code <- .mtModel("kx <- 0.3 * (t >= tsw)")
    expect_warning(
      .m3 <- rxode2(.code, calcSens = .ps, calcSens2 = .ps, calcSens3 = .ps),
      "third order sensitivities: no exact switch time for mtime\\(tsw\\).*smoothed step"
    )
    .s3 <- as.data.frame(rxSolve(.m3, .th, .ev, atol = 1e-12, rtol = 1e-12))
    expect_true(all(is.finite(.s3[[paste0("rx__sens_center_BY_ltsw__")]])))
    # no warning when the mtime() does not move with a sensitivity parameter
    expect_warning(
      rxode2(.code, calcSens = c("lcl", "lv"), calcSens2 = c("lcl", "lv"), calcSens3 = c("lcl", "lv")),
      NA
    )
    # first and second order stay exact
    expect_warning(rxode2(.code, calcSens = .ps, calcSens2 = .ps), NA)
  })

  test_that("a switch at an expression of a moving mtime() is refused", {
    expect_error(
      rxode2(.mtModel("kx <- 0.3 * (t >= tsw + 1)"), calcSens = .ps),
      "compares time with an expression of an mtime"
    )
    # a reserved symengine name (e) as the mtime() variable
    expect_error(
      rxode2(gsub("\\btsw\\b", "e", .mtModel("kx <- 0.3 * (t >= tsw + 1)"), perl = TRUE), calcSens = .ps),
      "compares time with an expression of an mtime"
    )
  })

  test_that("a re-declared or reserved-name moving mtime() keeps exact sensitivities", {
    .base <- .mtModel("kx <- 0.3 * (t >= tsw)")
    for (.code in c(
      sub("mtime(tsw)", "mtime(tsw) <- 1\nmtime(tsw)", .base, fixed = TRUE),
      gsub("\\btsw\\b", "e", .base, perl = TRUE)
    )) {
      .m0 <- rxode2(.code)
      .m1 <- rxode2(.code, calcSens = .ps)
      .slv <- function(m, p) {
        .d <- as.data.frame(rxSolve(m, p, .ev, atol = 1e-12, rtol = 1e-12))
        .d <- .d[.d$time %in% .obs, ]
        .d[!duplicated(.d$time), ]
      }
      .s1 <- .slv(.m1, .th)
      for (.p in .ps) {
        .f <- .rich(function(x) .slv(.m0, x)$center, .p)
        expect_lt(.rel(.s1[[paste0("rx__sens_center_BY_", .p, "__")]], .f), 1e-6)
      }
    }
  })

  test_that("a fractional-power moving mtime() compiles at second order and is exact", {
    # d2(tau) of sqrt(u) carries u^1.5: the generated C needs Rx_pow(), not `^`
    .code <- sub(
      "mtime(tsw) <- exp(ltsw + 0.2 * lka)",
      "mtime(tsw) <- sqrt(exp(2 * ltsw + 0.4 * lka))",
      .mtModel("kx <- 0.3 * (t >= tsw)"),
      fixed = TRUE
    )
    .m0 <- rxode2(.code)
    .m1 <- rxode2(.code, calcSens = .ps)
    .m2 <- rxode2(.code, calcSens = .ps, calcSens2 = .ps)
    .slv <- function(m, p) {
      .d <- as.data.frame(rxSolve(m, p, .ev, atol = 1e-12, rtol = 1e-12))
      .d <- .d[.d$time %in% .obs, ]
      .d[!duplicated(.d$time), ]
    }
    .s2 <- .slv(.m2, .th)
    for (.p in .ps) {
      .f <- .rich(function(x) .slv(.m0, x)$center, .p)
      expect_lt(.rel(.s2[[paste0("rx__sens_center_BY_", .p, "__")]], .f), 1e-6)
      for (.q in .ps) {
        .col <- paste0("rx__sens_center_BY_", .p, "_BY_", .q, "__")
        if (!.col %in% names(.s2)) {
          next
        }
        .f2 <- .rich(function(x) .slv(.m1, x)[[paste0("rx__sens_center_BY_", .p, "__")]], .q)
        expect_lt(.rel(.s2[[.col]], .f2), 1e-5)
      }
    }
  })

  test_that("a moving mtime() jumps at second order when tau_p or the switch size is zero", {
    # tau = 2 + a^2 at a = 0: tau_a = 0, tau_aa = 2; y = max(0, t - 2 - a^2)
    .ev0 <- et(c(1, 3, 5))
    .m <- rxode2("mtime(tsw) <- 2 + a * a\nd/dt(y) <- (t >= tsw)", calcSens = "a", calcSens2 = "a")
    .s <- as.data.frame(rxSolve(.m, c(a = 0), .ev0, atol = 1e-12, rtol = 1e-12))
    .s <- .s[.s$time %in% c(1, 3, 5), ]
    expect_equal(.s$rx__sens_y_BY_a__, c(0, 0, 0), tolerance = 1e-8)
    expect_equal(.s$rx__sens_y_BY_a_BY_a__, c(0, -2, -2), tolerance = 1e-8)
    # f is continuous at a = 0 (D = 0); y = a * (t - 2 - a) after the switch
    .m <- rxode2("mtime(tsw) <- 2 + a\nd/dt(y) <- a * (t >= tsw)", calcSens = "a", calcSens2 = "a")
    .s <- as.data.frame(rxSolve(.m, c(a = 0), .ev0, atol = 1e-12, rtol = 1e-12))
    .s <- .s[.s$time %in% c(1, 3, 5), ]
    expect_equal(.s$rx__sens_y_BY_a__, c(0, 1, 3), tolerance = 1e-8)
    expect_equal(.s$rx__sens_y_BY_a_BY_a__, c(0, -2, -2), tolerance = 1e-8)
  })

  test_that("second order at a moving mtime() reads covariates on either side of the switch", {
    .at <- function(d, tt, col) vapply(tt, function(x) d[[col]][which(d$time == x)[1]], numeric(1))
    .code <- "mtime(tsw) <- ts\nd/dt(x) <- -(k + cov * t * (t >= tsw)) * x\nx(0) <- 1"
    .m1 <- rxode2(.code, calcSens = "ts")
    .m2 <- rxode2(.code, calcSens = "ts", calcSens2 = "ts")
    .evc <- data.frame(id = 1, time = c(0, 1, 3, 4), amt = 0, evid = 0, cov = c(1, 2, 3, 3.5))
    .thc <- c(ts = 2, k = 0.2)
    .col <- "rx__sens_x_BY_ts__"
    for (.ci in c("locf", "nocb", "midpoint")) {
      .s <- as.data.frame(rxSolve(.m2, .thc, .evc, covsInterpolation = .ci, atol = 1e-12, rtol = 1e-12))
      .g <- function(h) {
        .a <- .thc
        .b <- .thc
        .a["ts"] <- .a["ts"] + h
        .b["ts"] <- .b["ts"] - h
        .f <- function(p) {
          .at(as.data.frame(rxSolve(.m1, p, .evc, covsInterpolation = .ci, atol = 1e-12, rtol = 1e-12)), 3, .col)
        }
        (.f(.a) - .f(.b)) / (2 * h)
      }
      .fd <- (4 * .g(5e-4) - .g(1e-3)) / 3
      expect_equal(.at(.s, 3, "rx__sens_x_BY_ts_BY_ts__"), .fd, tolerance = 1e-6)
    }
    # covariates that change between records are refused at second order,
    # also when the covariate is itself a sensitivity parameter
    for (.ci in c("linear", "spline", "pchip")) {
      expect_error(rxSolve(.m2, .thc, .evc, covsInterpolation = .ci), "could not solve")
    }
    .m2c <- rxode2(.code, calcSens = c("ts", "cov"), calcSens2 = "ts")
    expect_error(rxSolve(.m2c, .thc, .evc, covsInterpolation = "linear"), "could not solve")
  })

  test_that("a moving mtime() named e keeps its order after a 1e-10 literal", {
    .at <- function(d, tt, col) vapply(tt, function(x) d[[col]][which(d$time == x)[1]], numeric(1))
    .code <- paste0(
      "mtime(t0) <- 1e-10\nmtime(t1) <- p1\nmtime(e) <- p2\n",
      "d/dt(x) <- -(k + (t >= t0) + 0.3 * (t >= t1) + 0.7 * (t >= e)) * x\nx(0) <- 1"
    )
    .m0 <- rxode2(.code)
    .m1 <- rxode2(.code, calcSens = c("p1", "p2"))
    .the <- c(p1 = 2, p2 = 3, k = 0.2)
    .eve <- et(c(1, 2.5, 4))
    .s <- as.data.frame(rxSolve(.m1, .the, .eve, atol = 1e-12, rtol = 1e-12))
    for (.p in c("p1", "p2")) {
      .a <- .the
      .b <- .the
      .a[.p] <- .a[.p] + 1e-4
      .b[.p] <- .b[.p] - 1e-4
      .f <- function(th) .at(as.data.frame(rxSolve(.m0, th, .eve, atol = 1e-12, rtol = 1e-12)), 4, "x")
      expect_equal(.at(.s, 4, paste0("rx__sens_x_BY_", .p, "__")), (.f(.a) - .f(.b)) / 2e-4, tolerance = 1e-5)
    }
  })

  test_that("a moving mtime() reads covariates beside the switch, not the record's", {
    .at <- function(d, tt, col) vapply(tt, function(x) d[[col]][which(d$time == x)[1]], numeric(1))
    .chk <- function(code, th, ev, second = FALSE, ...) {
      .m0 <- rxode2(code)
      .m1 <- rxode2(code, calcSens = "p")
      .g <- function(m, col, h) {
        .a <- th
        .b <- th
        .a["p"] <- .a["p"] + h
        .b["p"] <- .b["p"] - h
        .f <- function(x) .at(as.data.frame(rxSolve(m, x, ev, atol = 1e-12, rtol = 1e-12, ...)), 4, col)
        (.f(.a) - .f(.b)) / (2 * h)
      }
      .fd <- function(m, col) (4 * .g(m, col, 5e-4) - .g(m, col, 1e-3)) / 3
      .s <- as.data.frame(rxSolve(.m1, th, ev, atol = 1e-12, rtol = 1e-12, ...))
      expect_equal(.at(.s, 4, "rx__sens_x_BY_p__"), .fd(.m0, "x"), tolerance = 1e-6)
      if (second) {
        .m2 <- rxode2(code, calcSens = "p", calcSens2 = "p")
        .s2 <- as.data.frame(rxSolve(.m2, th, ev, atol = 1e-12, rtol = 1e-12, ...))
        expect_equal(.at(.s2, 4, "rx__sens_x_BY_p_BY_p__"), .fd(.m1, "rx__sens_x_BY_p__"), tolerance = 1e-6)
      }
    }
    .evw <- data.frame(id = 1, time = c(0, 1, 4), evid = c(1, 0, 0), amt = c(10, 0, 0), w = c(1, 5, 5))
    # dop853's same-time tolerance used to put tau -/+ on the record
    for (.ci in c("linear", "nocb", "midpoint")) {
      .chk(
        "mtime(tsw) <- p\nd/dt(x) <- -0.1 * w * (t >= tsw) * x",
        c(p = 2),
        .evw,
        method = "dop853",
        covsInterpolation = .ci
      )
    }
    .chk(
      "mtime(tsw) <- p\nd/dt(x) <- -0.1 * w * t * (t >= tsw) * x",
      c(p = 2),
      .evw,
      second = TRUE,
      method = "dop853",
      covsInterpolation = "locf"
    )
    # a covariate constant within the subject may set the modeled time
    .evc <- .evw
    .evc$w <- 2
    .chk("mtime(tsw) <- p * w\nd/dt(x) <- -(1 + (t >= tsw)) * x", c(p = 1.1), .evc, second = TRUE)
    # one that changes before the switch moves it away from its record: refused
    .mw <- rxode2("mtime(tsw) <- 2 + (p - 1) * w\nd/dt(x) <- -(1 + (t >= tsw)) * x", calcSens = "p")
    expect_error(rxSolve(.mw, c(p = 1.1), .evw), "could not solve")
    # a dotted name in the right-hand side at second order
    .chk(
      "mtime(tsw) <- p\nd/dt(x) <- -k.el * (1 + 0.1 * t) * (t >= tsw) * x",
      c(p = 2, k.el = 0.3),
      et(amt = 10) |> et(c(1, 4)),
      second = TRUE
    )
  })

  test_that("a moving mtime() is refused where its jump is not tau_p times the switch", {
    .at <- function(d, tt, col) vapply(tt, function(x) d[[col]][which(d$time == x)[1]], numeric(1))
    # a modeled time that moves with t
    expect_error(
      rxode2("mtime(tsw) <- p - 0.5 * t * (t - 2)\nd/dt(x) <- ifelse(t >= tsw, 2, 1)", calcSens = "p"),
      "depends on time"
    )
    # a covariate in the modeled time that changes within the subject (any interpolation)
    .mw <- rxode2("mtime(tsw) <- p * w\nd/dt(x) <- ifelse(t >= tsw, 2, 1)", calcSens = "p")
    .evl <- data.frame(id = 1, time = c(0, 1, 3), evid = 0, amt = 0, w = c(1, 2, 0))
    expect_error(rxSolve(.mw, c(p = 2), .evl, covsInterpolation = "linear"), "could not solve")
    # a right-hand-side covariate stepping exactly at tau; a step elsewhere is fine
    .ms <- rxode2("mtime(tsw) <- p\nd/dt(x) <- w + (t >= tsw)", calcSens = "p")
    .evs <- data.frame(id = 1, time = c(0, 2, 4), evid = 0, amt = 0, w = c(1, 10, 10))
    expect_error(rxSolve(.ms, c(p = 2), .evs), "could not solve")
    expect_equal(.at(as.data.frame(rxSolve(.ms, c(p = 2.5), .evs)), 4, "rx__sens_x_BY_p__"), -1, tolerance = 1e-8)
    # a refusal at the subject's last record (tau after the last observation)
    .m2 <- rxode2("mtime(tsw) <- p\nd/dt(x) <- -0.1 * w * t * (t >= tsw) * x", calcSens = "p", calcSens2 = "p")
    .ev2 <- data.frame(id = 1, time = c(0, 1, 2), evid = c(1, 0, 0), amt = c(10, 0, 0), w = c(1, 5, 5))
    expect_error(rxSolve(.m2, c(p = 6), .ev2, covsInterpolation = "linear"), "could not solve")
  })
})
