rxTest({
  # Switches at the same moving time: the jump of the whole right-hand side
  # is taken once for switches that move together, and the solve fails for
  # one that does not move with it.
  list2env(.tswSetup(), environment())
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
          # (the limit is the finite-difference reference's own error: 1.1e-6 for dop853 on one platform)
          expect_lt(.rel(.s1[[.col]], .f), 3e-6)
          expect_lt(.rel(.s2[[.col]], .f), 3e-6)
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
})
