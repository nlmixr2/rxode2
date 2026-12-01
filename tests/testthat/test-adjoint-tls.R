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

  # The same with K-set covers and pair quadratures per subject: each thread its own
  # callback, pair configuration and layout
  test_that("per-thread K-set and pair solves match serial and global solves bitwise", {
    skip_if_not_installed("symengine")
    .txt <- paste(
      c(
        "param(tka, tcl, tv, etacl, etav)",
        "d/dt(depot) = -exp(tka)*depot",
        "d/dt(center) = exp(tka)*depot - exp(tcl+etacl-tv-etav)*center",
        "d/dt(s_depot_1) = -exp(tka)*s_depot_1",
        "d/dt(s_depot_2) = -exp(tka)*s_depot_2",
        "d/dt(s_center_1) = exp(tka)*s_depot_1 - exp(tcl+etacl-tv-etav)*(center + s_center_1)",
        "d/dt(s_center_2) = exp(tka)*s_depot_2 + exp(tcl+etacl-tv-etav)*(center - s_center_2)"
      ),
      collapse = "\n"
    )
    .x <- .rxAdjointExpand(
      .txt,
      c("etacl", "etav", "tka"),
      slots = FALSE,
      vjp = TRUE,
      jac = FALSE,
      hvp = c("etacl", "etav"),
      hess = 2L
    )
    .m <- rxode2(.x$text)
    .vh <- .rxAdjointVjpModel(.m, .x$vjpText)
    .vx <- .rxAdjointVjpModel(.m, .x$pairXText)
    .st <- .x$st
    .ns <- .x$ns
    .nh <- .x$nh
    .tan <- matrix(-1L, 2L, .ns)
    for (l in 1:2) {
      for (c in 1:2) {
        .tan[l, c] <- match(sprintf("s_%s_%d", .st[c], l), .st) - 1L
      }
    }
    .prm <- c(tka = 0.3, tcl = 1, tv = 3, etacl = 0.1, etav = -0.05)
    .tObs <- c(0.5, 1, 2, 4, 8, 12, 24)
    .nsub <- 8L
    .no <- length(.tObs)
    .ev1 <- function(i) {
      .d <- as.data.frame(et(amt = 100 + 40 * i, cmt = "depot") |> et(.tObs))
      .d$id <- i
      .d
    }
    .ev <- do.call(rbind, lapply(seq_len(.nsub), .ev1))
    set.seed(7)
    .cov <- lapply(seq_len(.nsub), function(i) {
      .c <- matrix(0, .no, .ns)
      .c[, 1:2] <- rnorm(2 * .no)
      list(.c, matrix(rnorm(.no * .ns), .no, .ns), matrix(rnorm(.no * .ns), .no, .ns))
    })
    # per subject: pair configuration (1 Hessian pairs, 2 HVP pairs, 3 directions
    # reversed, 0 none) and method; subject 8 keeps the global (forward-only) layout
    .pcfg <- c(1L, 2L, 3L, 0L, 1L, 2L, 3L, 1L)
    .meth <- c("dop853s", "dop853s", "ck54s", "dop853s", "ck54s", "dop853s", "dop853s", "dop853s")
    .pairOf <- function(cfg) {
      switch(
        cfg + 1L,
        NULL,
        list(tan = .tan, par = 0:1, hess = TRUE),
        list(tan = .tan, par = 0:1, hess = FALSE),
        list(tan = .tan[2:1, ], par = 1:0, hess = TRUE)
      )
    }
    .opts <- list(atol = 1e-10, rtol = 1e-10)
    .glob <- function(i, cfg = .pcfg[i]) {
      .p <- .pairOf(cfg)
      .ps <- list(list(.cov[[i]][[1]], .cov[[i]][[2]]), list(.cov[[i]][[3]]))
      do.call(
        .rxAdjointSeeded,
        c(
          list(
            .m,
            .prm,
            .ev1(i),
            NULL,
            .x$np,
            method = .meth[i],
            vjp = .vh,
            vjpPairX = .vx,
            pairs = if (!is.null(.p)) c(.p, list(set = c(0L, 0L))),
            passes = .ps
          ),
          .opts
        )
      )
    }
    .ref <- lapply(seq_len(.nsub - 1L), .glob)
    .lay <- function(meth) {
      do.call(rxSolve, c(list(.m, .prm, .ev, method = meth, cores = 4L, .setupOnly = 1L), .opts))
      .Call(`_rxode2_rxAdjOpLay`, PACKAGE = "rxode2")
    }
    .layCk <- .lay("ck54s")
    .layDp <- .lay("dop853s")
    .gLay <- .layDp
    .gLay[1] <- 0L
    .spec <- lapply(seq_len(.nsub), function(i) {
      .p <- .pairOf(.pcfg[i])
      list(
        cover = as.double(unlist(lapply(.cov[[i]], function(m) as.vector(t(m))))),
        k = c(2L, 1L),
        pairSet = c(if (is.null(.p)) -1L else 0L, -1L),
        seed = NULL,
        nBase = as.integer(.ns),
        pair = if (!is.null(.p)) {
          list(
            tan = as.integer(t(.p$tan)),
            par = as.integer(.p$par),
            dim = as.integer(c(.ns, .nh, 0L, .p$hess))
          )
        },
        lay = if (i < .nsub) {
          if (.meth[i] == "ck54s") .layCk else .layDp
        }
      )
    })
    .Call(`_rxode2_rxAdjVjpSetModel`, rxModelVars(.vh)$trans, length(rxModelVars(.vh)$state), PACKAGE = "rxode2")
    .pxs <- rxModelVars(.vx)$state
    .Call(
      `_rxode2_rxAdjVjpPairXSetModel`,
      rxModelVars(.vx)$trans,
      length(.pxs),
      sum(startsWith(.pxs, "rx__vjpL_")),
      PACKAGE = "rxode2"
    )
    .drive <- function(nt) .Call(`_rxode2_rxAdjTlsDrive`, .spec, nt, 1L, .gLay, PACKAGE = "rxode2")
    .par <- .drive(4L)
    .ser <- .drive(1L)
    .par2 <- .drive(4L)
    .Call(`_rxode2_rxAdjVjpPairXSetModel`, NULL, 0L, 0L, PACKAGE = "rxode2")
    .Call(`_rxode2_rxAdjVjpSetModel`, NULL, 0L, PACKAGE = "rxode2")
    .noTid <- function(r) r[names(r) != "tid"]
    expect_identical(.noTid(.par), .noTid(.ser))
    expect_identical(.noTid(.par), .noTid(.par2))
    expect_gt(length(unique(.par$tid)), 1L)
    expect_equal(.par$ok[.nsub], 0L)
    for (i in seq_len(.nsub - 1L)) {
      expect_equal(.par$ok[i], 1L)
      .g <- matrix(.par$grad[[i]], ncol = .x$np, byrow = TRUE)
      expect_identical(.g[1, ], as.vector(.ref[[i]]$grad[[1]][[1]]))
      expect_identical(.g[2, ], as.vector(.ref[[i]]$grad[[1]][[2]]))
      expect_identical(.g[3, ], as.vector(.ref[[i]]$grad[[2]][[1]]))
      if (.pcfg[i] > 0L) {
        expect_true(all(is.finite(.par$pair[[i]])))
        expect_identical(.par$pair[[i]], as.vector(.ref[[i]]$pair))
      } else {
        expect_length(.par$pair[[i]], 0L)
      }
    }
    # reversed directions: the same pairs, permuted
    expect_equal(.par$pair[[3]], as.vector(.glob(3, 1L)$pair)[c(3, 2, 1)], tolerance = 1e-12)
    expect_identical(.glob(1), .ref[[1]])
  })

  test_that("rxode2AdjTlsBegin / End are pointer-table slots 121-122", {
    .n <- names(.rxode2ptrs())
    expect_gte(length(.n), 123L)
    expect_identical(.n[122:123], c("rxode2AdjTlsBegin", "rxode2AdjTlsEnd"))
  })

  # S-jump subjects (eta in f(), alag() and rate(): moving boluses and infusion windows):
  # each thread keeps its own S-jump records, so 1 and 4 threads give identical results,
  # also identical to the global route subject by subject
  test_that("per-thread S-jump solves: 1 vs 4 threads identical, equal to the global route", {
    skip_if_not_installed("symengine")
    .dirs <- c("eF", "eL", "eQ", "ecl")
    .th <- c("tka", "tcl", "km", "tlag", "tf", "tq")
    list2env(.adjSj(.dirs, .th), environment())
    .txtQ <- paste(c(.txt, "rate(depot) = exp(tq+eQ+0.2*eL)"), collapse = "\n")
    .prm <- c(
      tka = 0.3,
      tcl = 1.5,
      km = 20,
      tlag = -0.4,
      tf = 0.2,
      tq = log(60),
      eF = 0.15,
      eL = 0.1,
      eQ = 0.12,
      ecl = 0.05
    )
    .tObs <- c(0.5, 1, 2, 4, 6, 8, 12, 12.2, 14, 24)
    .nsub <- 8L
    .ev1 <- function(i) {
      # subjects alternate modeled-rate infusions (rate = -1) and boluses; two doses at 12
      .e <- if (i %% 2L == 0L) {
        et(amt = 100 + 10 * i, rate = -1, cmt = "depot") |> et(amt = 50, rate = -1, cmt = "depot", time = 6)
      } else {
        et(amt = 100 + 10 * i, cmt = "depot") |> et(amt = 50, cmt = "depot", time = 6)
      }
      .d <- as.data.frame(
        .e |> et(amt = 30 + i, cmt = "depot", time = 12) |> et(amt = 20, cmt = "depot", time = 12) |> et(.tObs)
      )
      if (is.null(.d$rate)) {
        .d$rate <- 0
      }
      .d$id <- i
      .d[, c("id", "time", "amt", "rate", "cmt", "evid")]
    }
    .ev <- do.call(rbind, lapply(seq_len(.nsub), .ev1))
    set.seed(7)
    .nb <- length(.base)
    .covs <- lapply(seq_len(.nsub), function(i) matrix(rnorm(length(.tObs) * .nb), length(.tObs), .nb))
    .B <- .adjSjBuild(environment(), .dirs, length(.tObs), .txtQ)
    .x <- .B$.x
    .m <- .B$.m
    .vh <- .B$.v
    .opts <- list(atol = 1e-10, rtol = 1e-10)
    .pk <- list(tan = .B$.tan, par = seq_len(.B$.nd) - 1L, hess = FALSE, nRec = .nb, kind = integer(.B$.nd))
    .glob <- function(i) {
      suppressWarnings(do.call(
        .rxAdjointSeeded,
        c(
          list(
            .m,
            .prm,
            .ev1(i),
            NULL,
            .x$np,
            method = "dop853s",
            vjp = .vh,
            pairs = c(.pk, list(set = c(0L, 0L))),
            passes = list(list(.covs[[i]]))
          ),
          .opts
        )
      ))
    }
    .ref <- lapply(seq_len(.nsub), .glob)
    suppressWarnings(do.call(rxSolve, c(list(.m, .prm, .ev, method = "dop853s", cores = 4L, .setupOnly = 1L), .opts)))
    .lay <- .Call(`_rxode2_rxAdjOpLay`, PACKAGE = "rxode2")
    .spec <- lapply(seq_len(.nsub), function(i) {
      list(
        cover = as.double(as.vector(t(.covs[[i]]))),
        k = 1L,
        pairSet = 0L,
        seed = NULL,
        nBase = as.integer(.nb),
        pair = list(
          tan = as.integer(t(.B$.tan)),
          par = as.integer(seq_len(.B$.nd) - 1L),
          dim = as.integer(c(.nb, .x$nh, 0L, 0L))
        ),
        lay = .lay
      )
    })
    .Call(`_rxode2_rxAdjVjpSetModel`, rxModelVars(.vh)$trans, length(rxModelVars(.vh)$state), PACKAGE = "rxode2")
    .drive <- function(nt) .Call(`_rxode2_rxAdjTlsDrive`, .spec, nt, 1L, c(0L, .lay[-1L]), PACKAGE = "rxode2")
    .par <- .drive(4L)
    .ser <- .drive(1L)
    .par2 <- .drive(4L)
    .Call(`_rxode2_rxAdjVjpSetModel`, NULL, 0L, PACKAGE = "rxode2")
    .noTid <- function(r) r[names(r) != "tid"]
    expect_identical(.noTid(.par), .noTid(.ser))
    expect_identical(.noTid(.par), .noTid(.par2))
    expect_gt(length(unique(.par$tid)), 1L)
    for (i in seq_len(.nsub)) {
      expect_equal(.par$ok[i], 1L)
      .g <- matrix(.par$grad[[i]], ncol = .x$np, byrow = TRUE)
      expect_identical(.g[1, ], as.vector(.ref[[i]]$grad[[1]][[1]]))
      expect_true(all(is.finite(.par$pair[[i]])))
      expect_identical(.par$pair[[i]], as.vector(.ref[[i]]$pair))
    }
  })
})
