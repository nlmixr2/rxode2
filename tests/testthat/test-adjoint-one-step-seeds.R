rxTest({
  # The one-step discrete adjoint engines (dop853s, ros4s, radauiia5s) on a companion expansion form the covers and explicit
  # terms of OUTPUT seeds from the Jacobian companion's output gradients, as liblsodaadj does: K sets, no pair rows.
  .txt <- paste(
    "param(tka, tcl, tv, tf)",
    "d/dt(depot) = -exp(tka)*depot",
    "d/dt(central) = exp(tka)*depot - exp(tcl - tv)*central*(1 + central/(50 + central))",
    "f(depot) = 1/(1 + exp(-tf))",
    sep = "\n"
  )
  .cs <- c("tka", "tcl", "tv", "tf")
  .p <- c(tka = 0.3, tcl = 1, tv = 3, tf = 0.4)
  .ev <- et(amt = 100, cmt = "depot", ii = 12, addl = 1) |>
    et(amt = 50, cmt = "depot", time = 30, rate = 10) |>
    et(c(0.5, 1, 2, 4, 8, 12.5, 16, 24, 31, 36, 40))
  .outs <- c("central/exp(tv)", "log(1 + central^2)", "depot*tka")
  .grad <- function(method, stiff = FALSE, sp = FALSE) {
    .x <- .rxAdjointExpand(
      .txt,
      .cs,
      slots = FALSE,
      jac = stiff && !sp,
      stiff = stiff,
      stiffSp = sp,
      outputs1 = .outs
    )
    .m <- rxode2(.x$text)
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    set.seed(5)
    .zero <- lapply(1:3, function(k) matrix(0, 11, 2))
    .os <- lapply(1:3, function(k) matrix(rnorm(11 * 3), 11, 3))
    .r <- .rxAdjointSeeded(
      .m,
      .p,
      .ev,
      NULL,
      .x$np,
      method = method,
      atol = 1e-11,
      rtol = 1e-11,
      passes = list(.zero),
      pairs = list(all = TRUE, seedCover = TRUE, tan = integer(0), par = integer(0), outSeed = list(.os)),
      jac = .jac
    )
    do.call(rbind, .r$grad[[1]])
  }

  test_that("dop853s: three output-seed sets through one pass equal liblsodaadj's", {
    skip_on_cran()
    .g0 <- .grad("liblsodaadj")
    .g1 <- .grad("dop853s")
    expect_true(all(is.finite(.g1)))
    expect_true(all(colSums(abs(.g1)) > 0))
    expect_equal(.g1, .g0, tolerance = 1e-6)
  })

  test_that("the stiff one-step engines run the output seeds, on the expansion with its dense lhs and on the companion rows", {
    skip_on_cran()
    .g0 <- .grad("liblsodaadj")
    for (.m in c("ros4s", "radauiia5s")) {
      .g1 <- .grad(.m, stiff = TRUE)
      expect_true(all(is.finite(.g1)))
      expect_equal(.g1, .g0, tolerance = 1e-4)
      # dJ/dy and dJ/dtheta as rows of the companion (stiffSp): the same numbers as the dense lhs
      expect_equal(.grad(.m, stiff = TRUE, sp = TRUE), .g1, tolerance = 1e-10)
    }
  })

  test_that("a modeled lag alone reaches the one-step engines' gradient on a companion expansion", {
    skip_on_cran()
    .txtL <- paste(
      "param(tka, tcl, tv, tlag)",
      "d/dt(depot) = -exp(tka)*depot",
      "d/dt(central) = exp(tka)*depot - exp(tcl - tv)*central",
      "alag(depot) = exp(tlag)",
      sep = "\n"
    )
    .csL <- c("tka", "tcl", "tv", "tlag")
    .pL <- c(tka = 0.3, tcl = 1, tv = 3, tlag = -1)
    .evL <- et(amt = 100, cmt = "depot") |>
      et(amt = 50, cmt = "depot", time = 6) |>
      et(c(0.5, 1, 2, 4, 8, 12.5, 16, 24))
    .gL <- function(method, sp = FALSE) {
      .x <- .rxAdjointExpand(.txtL, .csL, slots = FALSE, jac = FALSE, stiff = sp, stiffSp = sp, outputs1 = .outs[1:2])
      .m <- rxode2(.x$text)
      .jac <- c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
      set.seed(5)
      .os <- lapply(1:2, function(k) matrix(rnorm(8 * 2), 8, 2))
      .r <- .rxAdjointSeeded(
        .m,
        .pL,
        .evL,
        NULL,
        .x$np,
        method = method,
        atol = 1e-11,
        rtol = 1e-11,
        passes = list(lapply(1:2, function(k) matrix(0, 8, 2))),
        pairs = list(all = TRUE, seedCover = TRUE, tan = integer(0), par = integer(0), outSeed = list(.os)),
        jac = .jac
      )
      do.call(rbind, .r$grad[[1]])
    }
    .g0 <- .gL("liblsodaadj")
    expect_gt(max(abs(.g0[, 4])), 1e-3)
    expect_equal(.gL("dop853s"), .g0, tolerance = 1e-6)
    expect_equal(.gL("ros4s", sp = TRUE), .g0, tolerance = 1e-3)
  })

  test_that("an eta in alag() or f() of an infusion, alone or next to one in the rate or duration: the one-step engines equal Richardson differences of a tight liblsoda solve", {
    skip_on_cran()
    withr::local_options(rxode2.useLinCmt = FALSE)
    .old <- .rxOneStepCtl(NULL)
    withr::defer(.rxOneStepCtl(.old))
    .lin <- "cl <- exp(tcl); v <- exp(tv)\n d/dt(cent) <- -cl / v * cent\n"
    .nl <- "d/dt(cent) <- -exp(tvm) * cent / (exp(tkm) + cent)\n"
    .p0 <- c(
      tcl = -1,
      tv = 1,
      tvm = log(5),
      tkm = log(30),
      tF = -0.3,
      tlag = log(0.7),
      trate = log(40),
      tdur = 0.9,
      eta.lag = 0.1,
      eta.F = 0.2,
      eta.r = 0.15,
      eta.d = -0.1
    )
    .tt <- c(0.5, 1, 2, 2.9, 4, 6.5, 7, 8.3, 12, 14.5, 17, 24)
    .mk <- function(e, amt, time = 0, ..., dose) {
      if (identical(dose, "dur")) {
        e |> et(amt = amt, time = time, cmt = "cent", dur = 2.5, ...)
      } else {
        e |>
          et(
            amt = amt,
            time = time,
            cmt = "cent",
            rate = if (identical(dose, "rate")) 40 else -1 - (dose == "mdur"),
            ...
          )
      }
    }
    # name = list(model lines, directions, dose kind, parameters, elimination, doses)
    .cases <- list(
      lagRateNl = list("alag(cent) <- exp(tlag + eta.lag)", "eta.lag", "rate", c("tlag", "eta.lag"), .nl, "addl"),
      lagDurLin = list("alag(cent) <- exp(tlag + eta.lag)", "eta.lag", "dur", c("tlag", "eta.lag"), .lin, "rep"),
      fixedFNl = list("f(cent) <- exp(tF + eta.F)", "eta.F", "rate", c("tF", "eta.F"), .nl, "rep"),
      rateFNl = list(
        "f(cent) <- exp(tF + eta.F)\n rate(cent) <- exp(trate + eta.r)",
        c("eta.F", "eta.r"),
        "mrate",
        c("tF", "trate", "eta.F", "eta.r"),
        .nl,
        "addl"
      ),
      rateFSameLin = list(
        "f(cent) <- exp(tF + eta.r)\n rate(cent) <- exp(trate + eta.r)",
        "eta.r",
        "mrate",
        c("tF", "trate", "eta.r"),
        .lin,
        "single"
      ),
      durFNl = list(
        "f(cent) <- exp(tF + eta.F)\n dur(cent) <- exp(tdur + eta.d)",
        c("eta.F", "eta.d"),
        "mdur",
        c("tF", "tdur", "eta.F", "eta.d"),
        .nl,
        "rep"
      )
    )
    for (.m in c("dop853s", "ros4s", "radauiia5s")) {
      .rxOneStepCtl(if (.m == "radauiia5s") 3L else 1L)
      for (.n in names(.cases)) {
        .c <- .cases[[.n]]
        .ev <- (if (.c[[6]] == "single") {
          .mk(et(), 100, dose = .c[[3]])
        } else if (.c[[6]] == "rep") {
          .mk(et(), 100, dose = .c[[3]]) |> .mk(60, 6, dose = .c[[3]])
        } else {
          .mk(et(), 100, dose = .c[[3]]) |> .mk(60, 6, addl = 1, ii = 8, dose = .c[[3]])
        }) |>
          et(.tt)
        .base <- paste0(.c[[5]], " ", .c[[1]], "\n")
        .cs <- c(if (identical(.c[[5]], .lin)) c("tcl", "tv") else c("tvm", "tkm"), .c[[4]])
        .mj <- rxode2(.base, calcSens = .c[[2]])
        .l <- strsplit(rxNorm(.mj), "\n", fixed = TRUE)[[1]]
        .l <- gsub("rx__sens_(.+?)_BY_(.+?)__", "rx_as_\\1_\\2", .l[startsWith(.l, "d/dt(rx__sens_")], perl = TRUE)
        .h <- .rxAdjointDoseTangents(.base, .c[[2]], function(j, k) paste0("rx_as_", j, "_", k), "infusion")
        expect_null(.h$why)
        .txt <- paste(c(.h$lines, .base, .l), collapse = "\n")
        .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE)
        .mm <- rxode2(.x$text)
        .st <- rxModelVars(.mm)$state[seq_along(rxModelVars(rxode2(.txt))$state)]
        set.seed(11)
        .cov <- matrix(rnorm(length(.tt) * length(.st)), length(.tt), length(.st))
        .Y <- function(q) {
          # (the tangent copy of an eta that is not in the rate or duration has no rate() or dur(): by design)
          .s <- as.data.frame(rxSolve(
            .mm,
            q,
            .ev,
            method = "liblsoda",
            atol = 1e-13,
            rtol = 1e-13,
            maxSS = 100000L,
            checkModeledRateDur = FALSE
          ))
          as.matrix(.s[.s$time %in% .tt, .st])
        }
        .fd <- vapply(
          .cs,
          function(.k) {
            .w <- function(d) {
              .q <- .p0
              .q[.k] <- .q[.k] + d
              sum(.cov * .Y(.q))
            }
            (-.w(2e-3) + 8 * .w(1e-3) - 8 * .w(-1e-3) + .w(-2e-3)) / (12e-3)
          },
          numeric(1)
        )
        .ev$id <- 1L
        .errs <- vapply(
          c(1e-6, 1e-8, 1e-10),
          function(.tol) {
            .r <- rxSolveAdjointSeeded(
              .txt,
              .ev,
              .p0,
              .cs,
              list(list(.cov)),
              method = .m,
              atol = .tol,
              rtol = .tol,
              maxSS = 100000L,
              checkModeledRateDur = FALSE
            )
            expect_equal(as.integer(.r$ok), 1L)
            max(abs(.r$grad[[1]][1, ] - .fd)) / max(abs(.fd))
          },
          numeric(1)
        )
        expect_lt(.errs[[1]], 2e-6, label = paste(.m, .n))
        expect_lt(.errs[[2]], 2e-8, label = paste(.m, .n))
        expect_lt(.errs[[3]], 2e-9, label = paste(.m, .n))
      }
    }
  })
})

# output seeds on the one-step engines' companion: a target index outside the states and parameters, a zero seed
# next to a non-finite derivative, and the dose history at each observation (Codex review of #2690)
rxTest({
  .oseed <- function(txt, p, ev, outs, seeds, nObs, method = "dop853s", edit = NULL, nBase = 1L, stiff = FALSE) {
    .x <- .rxAdjointExpand(txt, names(p), slots = FALSE, jac = FALSE, stiff = stiff, stiffSp = stiff, outputs1 = outs)
    .m <- rxode2(.x$text)
    .jc <- .x$jacComp
    if (!is.null(edit)) {
      .jc <- edit(.jc)
    }
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .jc$text)), .jc[c("row", "col", "val", "h2")])
    .r <- .rxAdjointSeeded(
      .m,
      p,
      ev,
      NULL,
      .x$np,
      method = method,
      atol = 1e-11,
      rtol = 1e-11,
      passes = list(list(matrix(0, nObs, nBase))),
      pairs = list(all = TRUE, seedCover = TRUE, tan = integer(0), par = integer(0), outSeed = list(list(seeds))),
      jac = .jac
    )
    .r$grad[[1]][[1]]
  }

  test_that("a zero output seed does not turn a finite derivative into NaN", {
    skip_on_cran()
    .g <- .oseed(
      "d/dt(x) = -k*x",
      c(k = 0),
      et(amt = 1, cmt = "x") |> et(1),
      c("x", "exp(709*x)"),
      matrix(c(1, 0), 1, 2),
      1
    )
    expect_equal(as.numeric(.g), -1, tolerance = 1e-6)
  })

  test_that("an output's explicit terms read the dose history of its own observation", {
    skip_on_cran()
    .g <- .oseed(
      "d/dt(x) = -k*x",
      c(k = 0.5),
      et(amt = 1, cmt = "x") |> et(amt = 1, cmt = "x", time = 4) |> et(c(1, 5)),
      "k*tad(x)",
      matrix(c(1, 0), 2, 1),
      2
    )
    # d(k*tad)/dk at time 1 (tad = 1); the final dose (time 4) would give tad = -3
    expect_equal(as.numeric(.g), 1, tolerance = 1e-8)
  })

  test_that("an output gradient with a target outside the states and parameters is refused or ignored, never written", {
    skip_on_cran()
    .bad <- function(jc) {
      .o <- jc$h2$row >= max(jc$h2$row)
      jc$h2$u[.o] <- 2L
      jc$h2$r[.o] <- 2L
      jc
    }
    expect_no_error(suppressWarnings(
      .oseed("d/dt(x) = -k*x", c(k = 0.5), et(amt = 1, cmt = "x") |> et(1), "x", matrix(1, 1, 1), 1, edit = .bad)
    ))
  })

  test_that("a constant Jacobian runs the stiff sparse sweep", {
    skip_on_cran()
    .ctl0 <- .rxOneStepCtl(TRUE)
    withr::defer(.rxOneStepCtl(.ctl0))
    .g <- .oseed(
      "d/dt(x) = eta - x\nd/dt(y) = -y",
      c(eta = 0.3),
      et(amt = 1, cmt = "y") |> et(1),
      "x + y",
      matrix(1, 1, 1),
      1,
      method = "ros4s",
      nBase = 2L,
      stiff = TRUE
    )
    expect_true(all(is.finite(.g)))
  })
})

test_that("the memory estimate counts a companion-only expansion's stand-in lhs, cubic in the states for dJ/dy", {
  skip_on_cran()
  .n <- 20L
  .txt <- paste0("d/dt(x", seq_len(.n), ") = -k*x", seq_len(.n), " + x", c(.n, seq_len(.n - 1L)), "^2", collapse = "\n")
  .x <- .rxAdjointExpand(.txt, "k", slots = FALSE, jac = FALSE, stiff = TRUE, stiffSp = TRUE)
  .mv <- rxModelVars(rxode2(.x$text))
  .co <- rxMemoryAdjCompanion_(.mv, 0L)
  expect_identical(unname(.co[1:2]), c(as.numeric(.n), 1))
  expect_gte(.co[3], .n^3)
  .a <- rxMemoryAdjointComponents_(.n, .n, 1L, 4L, 20, .co[3])
  expect_equal(unname(.a["adjointSweep"]), 4 * .co[3] * 8)
  expect_gt(unname(.a["adjointSweep"]), 4 * .n^3 * 8)
})

# Codex review of #2690: the small-block reversal keeps the moving infusion-stop term, a lag-only companion keeps the
# time-dependent bioavailability, a companion-only text meets the fixed-count steady-state guard
rxTest({
  test_that("block reversal: an infusion whose stop moves with f() equals Richardson differences (3 independent states)", {
    skip_on_cran()
    withr::local_options(rxode2.useLinCmt = FALSE)
    .old <- .rxOneStepCtl(NULL)
    withr::defer(.rxOneStepCtl(.old))
    .base <- paste(
      "d/dt(cent) <- -exp(tcl) * cent",
      "d/dt(a2) <- -0.3 * a2 + 0.1 * cent",
      "d/dt(a3) <- -0.1 * a3 + 0.05 * a2",
      "f(cent) <- exp(tF + eta.F)",
      "",
      sep = "\n"
    )
    .p0 <- c(tcl = -1, tF = -0.3, eta.F = 0.2)
    .tt <- c(0.5, 1, 2, 3.5, 5, 8)
    .ev <- et(amt = 100, time = 0, cmt = "cent", rate = 40) |> et(.tt)
    .cs <- names(.p0)
    .mj <- rxode2(.base, calcSens = "eta.F")
    .l <- strsplit(rxNorm(.mj), "\n", fixed = TRUE)[[1]]
    .l <- gsub("rx__sens_(.+?)_BY_(.+?)__", "rx_as_\\1_\\2", .l[startsWith(.l, "d/dt(rx__sens_")], perl = TRUE)
    .h <- .rxAdjointDoseTangents(.base, "eta.F", function(j, k) paste0("rx_as_", j, "_", k), "infusion")
    expect_null(.h$why)
    .txt <- paste(c(.h$lines, .base, .l), collapse = "\n")
    .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE)
    .mm <- rxode2(.x$text)
    .st <- rxModelVars(.mm)$state[seq_along(rxModelVars(rxode2(.txt))$state)]
    set.seed(3)
    .cov <- matrix(rnorm(length(.tt) * length(.st)), length(.tt), length(.st))
    .Y <- function(q) {
      .s <- as.data.frame(rxSolve(.mm, q, .ev, method = "liblsoda", atol = 1e-13, rtol = 1e-13))
      as.matrix(.s[.s$time %in% .tt, .st])
    }
    .fd <- vapply(
      .cs,
      function(.k) {
        .w <- function(d) {
          .q <- .p0
          .q[.k] <- .q[.k] + d
          sum(.cov * .Y(.q))
        }
        (-.w(2e-3) + 8 * .w(1e-3) - 8 * .w(-1e-3) + .w(-2e-3)) / (12e-3)
      },
      numeric(1)
    )
    .ev$id <- 1L
    for (.ctl in c(0L, 1L)) {
      .rxOneStepCtl(.ctl)
      .r <- rxSolveAdjointSeeded(.txt, .ev, .p0, .cs, list(list(.cov)), method = "dop853s", atol = 1e-10, rtol = 1e-10)
      expect_equal(as.integer(.r$ok), 1L)
      expect_lt(max(abs(.r$grad[[1]][1, ] - .fd)) / max(abs(.fd)), 2e-7, label = paste("ctl", .ctl))
    }
  })

  test_that("a lag-only companion keeps the time-dependent bioavailability of the landed dose", {
    skip_on_cran()
    .txt <- "d/dt(x) = -k*x\nalag(x) = L\nf(x) = 1 + 0.1*WT\n"
    .ev <- as.data.frame(et(amt = 100, time = 0, cmt = "x") |> et(c(1, 2)))
    .ev$WT <- .ev$time
    .ev$id <- 1L
    .p <- c(k = 0.2, L = 0.5)
    .x <- .rxAdjointExpand(.txt, names(.p), slots = FALSE, jac = FALSE)
    .m <- rxode2(.x$text)
    .jc <- .x$jacComp
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .jc$text)), .jc[c("row", "col", "val", "h2")])
    .r <- .rxAdjointSeeded(
      .m,
      .p,
      .ev,
      NULL,
      .x$np,
      method = "dop853s",
      atol = 1e-10,
      rtol = 1e-10,
      passes = list(list(matrix(c(0, 1), 2, 1))),
      jac = .jac,
      covsInterpolation = "linear"
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_equal(.r$grad[[1]][[1]][1, 2], 31 * exp(-0.3), tolerance = 1e-6)
  })

  test_that("a companion-only text meets the fixed-count steady-state guard", {
    skip_on_cran()
    .txt <- "d/dt(x) = -0.1*x\nf(x) = p\n"
    .ev <- as.data.frame(et(amt = 1, time = 0, cmt = "x", ss = 1, ii = 1) |> et(0.5))
    .ev$id <- 1L
    .p <- c(p = 1)
    .x <- .rxAdjointExpand(.txt, "p", slots = FALSE, jac = FALSE)
    .m <- rxode2(.x$text)
    .jc <- .x$jacComp
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .jc$text)), .jc[c("row", "col", "val", "h2")])
    expect_error(
      .rxAdjointSeeded(
        .m,
        .p,
        .ev,
        NULL,
        .x$np,
        method = "dop853s",
        minSS = 3L,
        maxSS = 3L,
        passes = list(list(matrix(1, 1, 1))),
        jac = .jac
      ),
      "fixed number of doses"
    )
  })
})

test_that("stiffSp refuses hvp (its companion has no pair block for those outputs)", {
  expect_error(
    .rxAdjointExpand("d/dt(x) = -k*x", "k", slots = FALSE, jac = FALSE, stiff = TRUE, stiffSp = TRUE, hvp = "k"),
    "does not take `hvp`"
  )
})

rxTest({
  test_that("output seeds survive a later jac$blk registration (dop853s)", {
    skip_on_cran()
    .x <- .rxAdjointExpand(
      "d/dt(x) = -exp(k)*x\nd/dt(y) = exp(k)*x - y",
      "k",
      slots = FALSE,
      jac = FALSE,
      outputs1 = c("y", "x*k")
    )
    .m <- rxode2(.x$text)
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    .ev <- et(amt = 10, cmt = "x") |> et(c(1, 2, 4))
    .os <- list(matrix(c(0.3, -1.2, 0.8, 1.5, 0.4, -0.7), 3, 2))
    .g <- function(blk) {
      if (blk) {
        .jac$blk <- matrix(c(0L, 1L), 1, 2)
      }
      .r <- .rxAdjointSeeded(
        .m,
        c(k = 0.2),
        .ev,
        NULL,
        .x$np,
        method = "dop853s",
        atol = 1e-10,
        rtol = 1e-10,
        passes = list(list(matrix(0, 3, 2))),
        pairs = list(all = TRUE, seedCover = TRUE, tan = integer(0), par = integer(0), outSeed = list(list(.os))),
        jac = .jac
      )
      unlist(.r$grad[[1]])
    }
    .g0 <- .g(FALSE)
    expect_true(abs(.g0) > 0)
    expect_equal(.g(TRUE), .g0)
  })
})
