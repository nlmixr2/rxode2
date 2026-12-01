rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Per-thread adjoint state (rxode2AdjTlsBegin / End): the subjects of a set-up solve
  # re-solved in an OpenMP team, each on its thread's own seed callback, cover and
  # layout, give bitwise the same gradients one thread at a time, and the same as the
  # global route (.rxAdjointSeeded) subject by subject.
  test_that("per-thread seeded solves match serial and global solves bitwise", {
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
    set.seed(7)
    .cov <- lapply(seq_len(.nsub), function(i) matrix(rnorm(length(.tObs) * .x$ns), length(.tObs), .x$ns))
    # subject 8 keeps the global (forward-only) layout
    .meth <- c("dop853s", "ck54s", "dop853s", "rk4s", "ck54s", "dop853s", "ck54s", "dop853s")
    .opts <- list(atol = 1e-10, rtol = 1e-10)
    # the global route, one subject at a time
    .glob <- function(i) {
      do.call(.rxAdjointSeeded, c(list(.m, .prm, .ev1(i), .cov[[i]], .x$np, method = .meth[i]), .opts))
    }
    .ref <- lapply(seq_len(.nsub - 1L), .glob)
    # each method's layout from a set-up solve
    .lay <- function(meth) {
      do.call(rxSolve, c(list(.m, .prm, .ev, method = meth, cores = 4L, .setupOnly = 1L), .opts))
      .Call(`_rxode2_rxAdjOpLay`, PACKAGE = "rxode2")
    }
    .lays <- lapply(c(ck54s = "ck54s", rk4s = "rk4s", dop853s = "dop853s"), .lay)
    # the drives run on the last (dop853s) set-up solve
    expect_equal(.lays$dop853s[1], 1L)
    expect_equal(.lays$dop853s[3], .x$np)
    .gLay <- .lays$dop853s
    .gLay[1] <- 0L # global op: forward only
    .spec <- lapply(seq_len(.nsub), function(i) {
      list(cover = as.vector(t(.cov[[i]])), lay = if (i < .nsub) .lays[[.meth[i]]])
    })
    .drive <- function(nt) .Call(`_rxode2_rxAdjTlsDrive`, .spec, nt, 1L, .gLay, PACKAGE = "rxode2")
    .par <- .drive(4L)
    .ser <- .drive(1L)
    .par2 <- .drive(4L)
    .noTid <- function(r) r[names(r) != "tid"]
    expect_identical(.noTid(.par), .noTid(.ser))
    expect_identical(.noTid(.par), .noTid(.par2))
    expect_true(all(.ser$tid == 0L))
    expect_gt(length(unique(.par$tid)), 1L)
    # the global layout is forward only: no callback, no gradient
    expect_equal(.par$ok[.nsub], 0L)
    expect_equal(.par$nObs[.nsub], -1L)
    for (i in seq_len(.nsub - 1L)) {
      expect_equal(.par$ok[i], 1L)
      expect_equal(.par$nObs[i], length(.tObs))
      expect_identical(.par$grad[i, ], as.vector(.ref[[i]]$grad))
    }
    # the per-thread layout reached the solve: subject 2 on the global method differs
    .g2 <- do.call(.rxAdjointSeeded, c(list(.m, .prm, .ev1(2), .cov[[2]], .x$np, method = "dop853s"), .opts))
    expect_false(identical(.par$grad[2, ], as.vector(.g2$grad)))
    expect_equal(.par$grad[2, ], as.vector(.g2$grad), tolerance = 1e-6)
    # the global route is untouched by the drives
    expect_identical(.glob(1), .ref[[1]])
    expect_identical(.glob(2), .ref[[2]])
  })

  test_that("rxode2AdjTlsBegin / End are pointer-table slots 121-122", {
    .n <- names(.rxode2ptrs())
    expect_gte(length(.n), 123L)
    expect_identical(.n[122:123], c("rxode2AdjTlsBegin", "rxode2AdjTlsEnd"))
  })
})
