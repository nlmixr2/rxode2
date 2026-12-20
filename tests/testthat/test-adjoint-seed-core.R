rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The shared core of the seeded adjoint: the seed callback registry, the adjoint
  # layout of an expansion without output slots, and the per-thread state.  No engine
  # is involved: a test engine (_rxode2_rxAdjProbe / _rxode2_rxAdjTlsDrive) asks the
  # callback for the covers and writes out[cSub * np + p] = (p + 1) sum_o cover_o . z_o,
  # z_o the plain solve's base states, as an engine writes its gradient.
  .txt <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl - lv)*central"
  .cs <- c("lka", "lcl", "lv")
  .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE)
  .m <- rxode2(.x$text)
  .prm <- c(lka = log(1.2), lcl = log(3), lv = log(30))
  .tObs <- c(0.5, 1, 2, 4, 8, 12, 24)
  .nsub <- 8L
  .ev1 <- function(i) {
    .d <- as.data.frame(et(amt = 100 + 40 * i, cmt = "depot") |> et(.tObs))
    .d$id <- i
    .d
  }
  .ev <- do.call(rbind, lapply(seq_len(.nsub), .ev1))
  .opts <- list(atol = 1e-10, rtol = 1e-10)
  .mc <- c(dop853s = 200L, ck54s = 207L, rk4s = 206L, liblsodaadj = 202L, abs = 208L, cvodesadj = 221L)
  # the layout of the method on a model: list(rc, lay, why)
  .layOf <- function(mod, meth) .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(mod), .mc[[meth]], PACKAGE = "rxode2")
  .lay <- function(meth) .layOf(.m, meth)$lay
  # every drive solves the plain model (no expansion) and the engine sees a layout
  .mp <- rxode2(.txt)
  .setup <- function() {
    do.call(rxSolve, c(list(.mp, .prm, .ev, method = "liblsoda", cores = 4L, .setupOnly = 1L), .opts))
  }
  # states of the plain solve at the observations, per subject
  .z <- function(i) {
    .s <- do.call(rxSolve, c(list(.mp, .prm, .ev1(i), method = "liblsoda"), .opts))
    as.matrix(as.data.frame(.s)[, c("depot", "central")])
  }
  set.seed(7)
  .cov <- lapply(seq_len(.nsub), function(i) matrix(rnorm(length(.tObs) * .x$ns), length(.tObs), .x$ns))
  # what the test engine returns for subject i
  .want <- function(i, cover = .cov[[i]]) sum(cover * .z(i)) * seq_len(.x$np)

  test_that("an expansion without output slots has the adjoint layout of its method", {
    expect_false(any(startsWith(rxModelVars(.m)$state, "rx__sens_")))
    .xs <- .rxAdjointExpand(.txt, .cs)
    .ms <- rxode2(.xs$text)
    expect_true(any(startsWith(rxModelVars(.ms)$state, "rx__sens_")))
    for (.meth in c("dop853s", "ck54s", "rk4s", "cvodesadj")) {
      .l <- .layOf(.m, .meth)
      expect_equal(.l$rc, 0L)
      # adjoint on, nBase, np, F_X and F_p lhs offsets, sensOff, method
      expect_equal(.l$lay[1:5], c(1L, .x$ns, .x$np, 0L, .x$ns * .x$ns))
      expect_equal(.l$lay[c(14, 15)], c(.x$ns, .mc[[.meth]]))
      # with output slots: the same layout
      expect_equal(.layOf(.ms, .meth)$lay, .l$lay)
    }
    # a plain model has none (forward only); a method without a seeded sweep (abs) refuses
    # the expansion without slots, and a plain model on a stiff adjoint method
    expect_equal(.layOf(.mp, "dop853s")$rc, 1L)
    expect_equal(.layOf(.m, "liblsodaadj")$rc, 0L)
    expect_equal(.layOf(.m, "abs")$rc, 2L)
    expect_equal(.layOf(.m, "abs")$why, 3L)
    # a stiff adjoint method cannot solve it forward only: refused, as a plain model is
    expect_error(
      do.call(rxSolve, c(list(.m, .prm, .ev1(1), method = "ros4s"), .opts)),
      "cannot solve a model without the adjoint expansion"
    )
    # no engine reverses it yet: a solve is forward only and the options carry no layout
    .s <- do.call(rxSolve, c(list(.m, .prm, .ev1(1), method = "dop853s"), .opts))
    expect_equal(.Call(`_rxode2_rxAdjOpLay`, PACKAGE = "rxode2")[1], 0L)
    expect_equal(as.matrix(as.data.frame(.s)[, c("depot", "central")]), .z(1), tolerance = 1e-8)
    # a stiff adjoint cannot solve it forward only: refused, as a plain model is
    expect_error(
      do.call(rxSolve, c(list(.m, .prm, .ev1(1), method = "ros4s"), .opts)),
      "cannot solve a model without the adjoint expansion"
    )
    # a model with output slots still sets the layout on the discrete method
    do.call(rxSolve, c(list(.ms, .prm, .ev1(1), method = "dop853s"), .opts))
    expect_equal(.Call(`_rxode2_rxAdjOpLay`, PACKAGE = "rxode2")[1:3], c(1L, .x$ns, .x$np))
  })

  test_that("the seed callback gets the subject's covers and the engine's result comes back", {
    .l <- .lay("dop853s")
    .setup()
    .cv <- .cov[seq_len(.nsub)]
    .flat <- as.double(unlist(lapply(.cv, function(m) as.vector(t(m)))))
    .off <- as.integer(cumsum(c(0L, rep(length(.tObs) * .x$ns, .nsub - 1L))))
    .run <- function(off = .off, np = .x$np) {
      .Call(`_rxode2_rxAdjSeedFixedSet`, .flat, off, as.integer(np), PACKAGE = "rxode2")
      .Call(`_rxode2_rxAdjProbe`, .l, PACKAGE = "rxode2")
      .Call(`_rxode2_rxAdjSeedFixedGet`, PACKAGE = "rxode2")
    }
    .r <- .run()
    expect_equal(.r$ok, rep(1L, .nsub))
    expect_equal(.r$nObs, rep(length(.tObs), .nsub))
    for (i in seq_len(.nsub)) {
      expect_equal(.r$grad[, i], .want(i), tolerance = 1e-9)
    }
    .setup() # (.want() re-solved)
    # a callback refuses a subject whose cover block has the wrong size or np
    .bad <- .off
    .bad[3] <- .bad[3] - 2L
    .r2 <- .run(.bad)
    expect_equal(.r2$ok[c(2, 3)], c(0L, 0L))
    expect_equal(.r2$ok[-c(2, 3)], rep(1L, .nsub - 2L))
    expect_equal(.run(np = .x$np + 1L)$ok, rep(0L, .nsub))
    # the mode is off after the get: no engine, no callback
    expect_null(.Call(`_rxode2_rxAdjSeedFixedGet`, PACKAGE = "rxode2"))
  })

  test_that(".rxAdjointSeeded refuses every subject when no engine is active", {
    # (a dense Jacobian expansion on a base method runs the discrete engine of its `s` variant;
    # one with the VJP companion only has no engine unless the continuous one is on)
    .mv <- rxode2(.rxAdjointExpand(.txt, .cs, slots = FALSE, vjp = TRUE, jac = FALSE)$text)
    .r <- do.call(.rxAdjointSeeded, c(list(.mv, .prm, .ev1(1), .cov[[1]], .x$np, method = "dop853"), .opts))
    expect_equal(.r$ok, 0L)
    expect_equal(.r$nObs, -1L)
    expect_true(all(.r$grad == 0))
    expect_error(
      do.call(
        .rxAdjointSeeded,
        c(list(.m, .prm, .ev1(1), .cov[[1]][, 1, drop = FALSE], .x$np, method = "dop853"), .opts)
      ),
      "one column per base state"
    )
    # nSub replicates the subject: one cover per solved subject
    expect_error(
      do.call(.rxAdjointSeeded, c(list(.m, .prm, .ev1(1), .cov[[1]], .x$np, method = "dop853", nSub = 2L), .opts)),
      "one matrix per subject"
    )
  })

  test_that("per-thread seeded state: serial, parallel and global agree bitwise", {
    .lays <- lapply(c(ck54s = "ck54s", rk4s = "rk4s", dop853s = "dop853s"), .lay)
    .meth <- c("dop853s", "ck54s", "dop853s", "rk4s", "ck54s", "dop853s", "ck54s", "dop853s")
    .setup()
    # subject 8 keeps the global state (no per-thread layout: its callback sees no layout
    # and refuses)
    .spec <- lapply(seq_len(.nsub), function(i) {
      list(cover = as.vector(t(.cov[[i]])), np = .x$np, lay = if (i < .nsub) .lays[[.meth[i]]])
    })
    .drive <- function(nt, inherit = 1L) .Call(`_rxode2_rxAdjTlsDrive`, .spec, nt, inherit, PACKAGE = "rxode2")
    .par <- .drive(4L)
    .ser <- .drive(1L)
    .par2 <- .drive(4L)
    .noTid <- function(r) lapply(r, function(e) e[names(e) != "tid"])
    expect_identical(.noTid(.par), .noTid(.ser))
    expect_identical(.noTid(.par), .noTid(.par2))
    expect_true(all(vapply(.ser, function(e) e$tid, 1L) == 0L))
    # (a build without OpenMP, or a one-thread limit, runs the drive serially)
    if (getRxThreads() > 1L) {
      expect_gt(length(unique(vapply(.par, function(e) e$tid, 1L))), 1L)
    }
    for (i in seq_len(.nsub - 1L)) {
      expect_equal(.par[[i]]$ok, 1L)
      expect_equal(.par[[i]]$nObs, length(.tObs))
      expect_equal(.par[[i]]$grad, .want(i), tolerance = 1e-9)
      # the engine saw the thread's own layout: adjoint on, nBase, np
      expect_equal(.par[[i]]$seen, c(1L, .x$ns, .x$np))
    }
    # no per-thread layout: the callback has no nBase and refuses
    expect_equal(.par[[.nsub]]$ok, 0L)
    expect_equal(.par[[.nsub]]$nObs, -1L)
    # the global state is untouched by the drives: no seed setting, the layout of the solve
    expect_identical(.Call(`_rxode2_rxAdjSeedFixedGet`, PACKAGE = "rxode2"), NULL)
    expect_equal(.Call(`_rxode2_rxAdjOpLay`, PACKAGE = "rxode2")[1], 0L)
  })

  test_that("a thread copy inherits the global seed setting only when asked", {
    .l <- .lay("dop853s")
    .setup()
    .flat <- as.double(unlist(lapply(.cov, function(m) as.vector(t(m)))))
    .off <- as.integer(cumsum(c(0L, rep(length(.tObs) * .x$ns, .nsub - 1L))))
    .spec <- lapply(seq_len(.nsub), function(i) list(cover = as.vector(t(.cov[[i]])), np = .x$np, lay = .l))
    # the drive's own callback replaces the inherited one either way
    .Call(`_rxode2_rxAdjSeedFixedSet`, .flat, .off, as.integer(.x$np), PACKAGE = "rxode2")
    .a <- .Call(`_rxode2_rxAdjTlsDrive`, .spec, 4L, 1L, PACKAGE = "rxode2")
    .b <- .Call(`_rxode2_rxAdjTlsDrive`, .spec, 4L, 0L, PACKAGE = "rxode2")
    .g <- .Call(`_rxode2_rxAdjSeedFixedGet`, PACKAGE = "rxode2")
    expect_identical(lapply(.a, function(e) e[names(e) != "tid"]), lapply(.b, function(e) e[names(e) != "tid"]))
    # the global fixed seed was never called by a thread
    expect_equal(.g$ok, rep(0L, .nsub))
    expect_equal(.g$nObs, rep(-1L, .nsub))
  })

  test_that("slot 121 is rxode2lincmt's accessor, the seed setter is appended (slot 134), the per-thread entries are 122-125", {
    .n <- names(.rxode2ptrs())
    expect_gte(length(.n), 135L)
    # rxode2lincmt (host.c LC_RXODE2_PTR_IND_LIN_CMT_INI) calls slot 121 as double *f(ind): a seed setter there
    # was written to with an ind pointer and left a heap address in the seed callback of every later solve
    expect_identical(.n[122], "rxode2IndLinCmtIni")
    expect_identical(.n[123:126], c("rxode2AdjLayout", "rxode2AdjLayoutSwap", "rxode2AdjTlsBegin", "rxode2AdjTlsEnd"))
    expect_identical(.n[135], "rxode2AdjSeedSet")
  })

  test_that("the seeded sweep's memory component is reported and off by default", {
    .a <- rxMemoryAdjointComponents_(2L, 2L, 3L, 4L, 20)
    expect_true("adjointSweep" %in% names(.a))
    expect_equal(unname(.a["adjointSweep"]), 0)
  })
})
