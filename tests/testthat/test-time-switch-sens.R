rxTest({
  # A right-hand side switching at a time that moves with a sensitivity
  # parameter, written without mtime() (`t >= exp(ltsw)`): the sensitivity
  # model declares the switch time mtime(), so the sensitivities get the exact
  # jump there instead of a smoothed step derivative.
  .tswModel <- function(sw) {
    paste0(
      "ka <- exp(lka); cl <- exp(lcl); v <- exp(lv)\n",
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
    "kx <- 0.3 * (t >= exp(ltsw + 0.2 * lka))",
    "tsw <- exp(ltsw + 0.2 * lka)\nif (t > tsw) {kx <- 0.3 + 0.01 * cl} else {kx <- 0.05 * exp(-0.1 * t)}",
    "tb <- exp(ltsw); dr <- exp(lka)\nkx <- 0.3 * (t >= tb) * (t < tb + dr) + 0.1 * (exp(ltsw) < time) * ka",
    "mtime(tsw) <- exp(ltsw)\nkx <- 0.3 * (t >= tsw + 0.3)",
    "kx <- 0.3 * ((t) >= exp(ltsw + 0.2 * lka))",
    "mtime(tsw) <- exp(ltsw)\nkx <- 0.3 * ((t) >= (tsw))"
  )) {
    .code <- .tswModel(.sw)
    .m0 <- rxode2(.code)
    .m1 <- rxode2(.code, calcSens = .ps)
    .m2 <- rxode2(.code, calcSens = .ps, calcSens2 = .ps)
    for (.meth in c("liblsoda", "dop853")) {
      test_that(paste("time switch sensitivities are exact:", .meth, .sw), {
        .slv <- function(m, p) {
          # the switch's own mtime() record row sits at the moving time
          .d <- as.data.frame(rxSolve(m, p, .ev, method = .meth, atol = 1e-12, rtol = 1e-12))
          .d[.d$time %in% .obs, ]
        }
        .s1 <- .slv(.m1, .th)
        .s2 <- .slv(.m2, .th)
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

  test_that("a time switch is exact with dense output", {
    .code <- .tswModel("kx <- 0.3 * (t >= exp(ltsw + 0.2 * lka))")
    .m0 <- rxode2(.code)
    .m1 <- rxode2(.code, calcSens = .ps)
    for (.meth in c("dop853", "dop5")) {
      .slv <- function(m, p) {
        .d <- as.data.frame(rxSolve(m, p, .ev, method = .meth, dense = TRUE, atol = 1e-12, rtol = 1e-12))
        .d <- .d[.d$time %in% .obs, ]
        .d[!duplicated(.d$time), ]
      }
      .s1 <- .slv(.m1, .th)
      for (.p in .ps) {
        .f <- .rich(function(x) .slv(.m0, x)$center, .p, h = 1e-2)
        expect_lt(
          max(abs(.s1[[paste0("rx__sens_center_BY_", .p, "__")]] - .f)) / max(abs(.f)),
          1e-6,
          label = paste(.meth, .p)
        )
      }
    }
  })

  # Two switches at the same moving time, not equal as written: the jump of
  # the whole right-hand side is taken once
  .slvM <- function(m, p, meth) {
    .d <- as.data.frame(rxSolve(m, p, .ev, method = meth, atol = 1e-12, rtol = 1e-12))
    .d[.d$time %in% .obs, ]
  }
  for (.sw in c(
    "kx <- 0.2 * (t >= exp(ltsw + 0.2 * lka)) + 0.1 * (t >= sqrt(exp(2 * ltsw + 0.4 * lka)))",
    "mtime(tsw) <- exp(ltsw + 0.2 * lka)\nkx <- 0.2 * (t >= tsw) + 0.1 * (t >= sqrt(exp(2 * ltsw + 0.4 * lka)))"
  )) {
    .code <- .tswModel(.sw)
    .m0 <- rxode2(.code)
    .m1 <- rxode2(.code, calcSens = .ps)
    .m2 <- rxode2(.code, calcSens = .ps, calcSens2 = .ps)
    for (.meth in c("liblsoda", "dop853")) {
      test_that(paste("coincident switches jump once:", .meth, .sw), {
        expect_equal(rxModelVars(.m1)$nMtime, 2L)
        .s1 <- .slvM(.m1, .th, .meth)
        .s2 <- .slvM(.m2, .th, .meth)
        for (.p in .ps) {
          .f <- .rich(function(x) .slvM(.m0, x, .meth)$center, .p)
          .col <- paste0("rx__sens_center_BY_", .p, "__")
          expect_lt(.rel(.s1[[.col]], .f), 1e-6)
          expect_lt(.rel(.s2[[.col]], .f), 1e-6)
          # second order: Richardson differences of the first-order sensitivities
          for (.q in .ps) {
            .col2 <- paste0("rx__sens_center_BY_", .p, "_BY_", .q, "__")
            if (!.col2 %in% names(.s2)) {
              next
            }
            .f2 <- .rich(function(x) .slvM(.m1, x, .meth)[[.col]], .q)
            expect_lt(.rel(.s2[[.col2]], .f2), 1e-5, label = paste(.p, .q))
          }
        }
      })
    }
  }

  test_that("a switch at the moving time that does not move with it fails the solve", {
    # .th has ltsw = log(2): each second switch falls on exp(ltsw) = 2
    for (.sw in c(
      "kx <- 0.2 * (t >= exp(ltsw)) + 0.1 * (t >= 2)",
      "kx <- 0.2 * (t >= exp(ltsw)) + 0.1 * (t >= exp(2 * ltsw - log(2)))",
      "kx <- 0.2 * (t >= exp(ltsw)) + 0.1 * (t - 2 >= 0)",
      "kx <- 0.2 * (t >= exp(ltsw)) + 0.1 * (4 <= 2 * t)",
      "mtime(tsw) <- exp(ltsw)\nmtime(tsx) <- 2\nkx <- 0.2 * (t >= tsw) + 0.1 * (t >= tsx)"
    )) {
      for (.o in 1:2) {
        .m <- if (.o == 1L) {
          rxode2(.tswModel(.sw), calcSens = .ps)
        } else {
          rxode2(.tswModel(.sw), calcSens = .ps, calcSens2 = .ps)
        }
        # subject 1 at the coincidence fails; subject 2 (ltsw = log(2.1)) has the
        # jumps apart
        .p <- data.frame(lka = .th[["lka"]], lcl = .th[["lcl"]], lv = .th[["lv"]], ltsw = c(log(2), log(2.1)))
        .d <- as.data.frame(.ev)
        .d <- rbind(cbind(id = 1L, .d), cbind(id = 2L, .d))
        # the reason is printed with the subject; the warning is rxSolve()'s NA one
        .out <- capture.output(
          expect_warning(.s <- as.data.frame(rxSolve(.m, .p, .d, method = "dop853")), "could not solve")
        )
        expect_true(
          any(grepl("falls at the same time and does not move with it.*subject\\(s\\): 1$", .out)),
          label = .sw
        )
        expect_true(all(is.na(.s$rx__sens_center_BY_ltsw__[.s$id == 1])), label = .sw)
        expect_false(anyNA(.s$rx__sens_center_BY_ltsw__[.s$id == 2]), label = .sw)
      }
    }
  })

  test_that("switches chained within the window jump once as one group", {
    # each record is within the window of the next but not of the first
    .u <- 2^-51
    .code <- .tswModel(sprintf(
      "mtime(t1) <- exp(ltsw)\nmtime(t2) <- exp(ltsw) + %.17g\nmtime(t3) <- exp(ltsw) + %.17g\nkx <- 0.1 * (t >= t1) + 0.1 * (t >= t2) + 0.1 * (t >= t3)",
      96 * .u,
      192 * .u
    ))
    .m0 <- rxode2(.code)
    .m1 <- rxode2(.code, calcSens = .ps)
    .s1 <- .slvM(.m1, .th, "dop853")
    for (.p in .ps) {
      .f <- .rich(function(x) .slvM(.m0, x, "dop853")$center, .p)
      expect_lt(.rel(.s1[[paste0("rx__sens_center_BY_", .p, "__")]], .f), 1e-6, label = .p)
    }
  })

  test_that("a coinciding switch at the subject's last record fails the subject", {
    .m <- rxode2(.tswModel("kx <- 0.2 * (t >= exp(ltsw)) + 0.1 * (t >= 2)"), calcSens = .ps)
    # every observation is before the switch: its record is the last one
    .d <- as.data.frame(et(amt = 320, cmt = "depot") |> et(c(0.5, 1, 1.9)))
    .d <- rbind(cbind(id = 1L, .d), cbind(id = 2L, .d))
    .p <- data.frame(lka = .th[["lka"]], lcl = .th[["lcl"]], lv = .th[["lv"]], ltsw = c(log(2), log(2.1)))
    .out <- capture.output(
      expect_warning(.s <- as.data.frame(rxSolve(.m, .p, .d, method = "dop853")), "could not solve")
    )
    expect_true(any(grepl("falls at the same time and does not move with it.*subject\\(s\\): 1$", .out)))
    expect_true(all(is.na(.s$rx__sens_center_BY_ltsw__[.s$id == 1])))
    expect_false(anyNA(.s$rx__sens_center_BY_ltsw__[.s$id == 2]))
  })

  test_that("a covariate step at the moving time is refused, not added to the jump", {
    # the covariate is read beside the switch: a locf step there fails the
    # subject; nocb reads the same value on both sides
    .code <- .tswModel("kx <- 0.2 * (t >= exp(ltsw)) + 0.01 * wt")
    .m0 <- rxode2(.code)
    .m <- rxode2(.code, calcSens = .ps)
    .d <- data.frame(
      id = 1,
      time = c(0, .obs[.obs < 2], 2, .obs[.obs > 2]),
      evid = c(1, rep(0, length(.obs) + 1)),
      amt = c(320, rep(0, length(.obs) + 1)),
      cmt = "depot"
    )
    .d$wt <- ifelse(.d$time < 2, 70, 80)
    .slv <- function(m, p, int) {
      .r <- as.data.frame(rxSolve(m, p, .d, method = "dop853", atol = 1e-12, rtol = 1e-12, covsInterpolation = int))
      .r[.r$time %in% .obs, ]
    }
    expect_error(suppressWarnings(.slv(.m, .th, "locf")), "could not solve")
    for (.int in "nocb") {
      .s <- .slv(.m, .th, .int)
      for (.p in .ps) {
        .f <- .rich(function(x) .slv(.m0, x, .int)$center, .p)
        expect_lt(.rel(.s[[paste0("rx__sens_center_BY_", .p, "__")]], .f), 1e-6, label = paste(.int, .p))
      }
    }
  })

  test_that("the plain model is not rewritten; a fixed switch stays a plain value", {
    .code <- .tswModel("kx <- 0.3 * (t >= exp(ltsw))")
    expect_false(grepl("rx_tsw_", rxNorm(rxode2(.code))))
    expect_equal(rxModelVars(rxode2(.code))$nMtime, 0L)
    .m <- rxode2(.code, calcSens = "ltsw")
    expect_equal(rxModelVars(.m)$nMtime, 1L)
    expect_match(rxNorm(.m), "mtime(rx_tsw_1_)~exp(ltsw)", fixed = TRUE)
    # the switch does not move with lka: no stop, the same comparison
    .m <- rxode2(.code, calcSens = "lka")
    expect_equal(rxModelVars(.m)$nMtime, 0L)
    expect_match(rxNorm(.m), "rx_tsw_1_~exp(ltsw)", fixed = TRUE)
  })

  test_that("a switch time with no exact jump keeps the smoothed step and warns", {
    expect_warning(
      .m <- rxode2(.tswModel("kx <- 0.3 * (t - exp(ltsw) >= 0)"), calcSens = .ps),
      "'t - exp(ltsw) >= 0'; its sensitivity uses the smoothed step and is approximate",
      fixed = TRUE
    )
    expect_equal(rxModelVars(.m)$nMtime, 0L)
    .s <- rxSolve(.m, .th, .ev, returnType = "data.frame")
    expect_true(all(is.finite(.s[["rx__sens_center_BY_ltsw__"]])))
    # several: one warning naming each
    .w <- character(0)
    withCallingHandlers(
      rxode2(
        .tswModel("kx <- 0.3 * (t >= exp(ltsw) * 0.01 * center) + 0.1 * (sin(t - exp(ltsw)) > 0)"),
        calcSens = .ps
      ),
      warning = function(w) {
        .w <<- c(.w, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    expect_length(.w, 1L)
    expect_match(.w, "'t >= exp(ltsw) * 0.01 * center', 'sin(t - exp(ltsw)) > 0'", fixed = TRUE)
    # third order has no exact jump: the smoothed step, one warning naming the switch
    expect_warning(
      .m3 <- rxode2(.tswModel("kx <- 0.3 * (t >= exp(ltsw))"), calcSens = .ps, calcSens2 = .ps, calcSens3 = .ps),
      "'t >= exp(ltsw)'; its sensitivity uses the smoothed step and is approximate",
      fixed = TRUE
    )
    expect_equal(rxModelVars(.m3)$nMtime, 0L)
    expect_true(all(is.finite(rxSolve(.m3, .th, .ev, returnType = "data.frame")[["rx__sens_center_BY_ltsw__"]])))
    # first and second order stay exact (no warning)
    expect_warning(
      rxode2(.tswModel("kx <- 0.3 * (t >= exp(ltsw))"), calcSens = .ps, calcSens2 = .ps),
      NA
    )
    # time in another shape that does not move with a sensitivity parameter is
    # left as it was, silently
    expect_warning(rxode2(.tswModel("kx <- 0.3 * (t - exp(ltsw) >= 0)"), calcSens = "lka"), NA)
  })
})
