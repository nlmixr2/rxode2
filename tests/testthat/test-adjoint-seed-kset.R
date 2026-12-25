rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The K-set driver, the VJP companion and the sweep driver of the seeded adjoint,
  # without a step transpose of an engine: a test engine (_rxode2_rxAdjEulerDrive) is the
  # exact discrete adjoint of explicit Euler built on the shared core only (forward Euler
  # on a fixed grid, one VJP-companion call per step), so its gradients are those of the
  # Euler objective and are checked against central finite differences of it.
  .txt <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl - lv)*central"
  .cs <- c("lka", "lcl", "lv")
  .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE, vjp = TRUE, jac = FALSE)
  .m <- rxode2(.x$text)
  .vjp <- .rxAdjointVjpModel(.m, .x$vjpText)
  .prm <- c(lka = log(1.2), lcl = log(3), lv = log(30))
  .tObs <- c(0.5, 1, 2, 4, 8)
  .no <- length(.tObs)
  .nsub <- 8L
  .m0 <- 10L
  .ev1 <- function(i) {
    .d <- as.data.frame(et(amt = 100 + 40 * i, cmt = "depot") |> et(.tObs))
    .d$id <- i
    .d
  }
  .ev <- do.call(rbind, lapply(seq_len(.nsub), .ev1))
  .z0 <- function(i) c(100 + 40 * i, 0)
  # forward Euler objective sum_o cover_o . z(t_o) for parameters p
  .obj <- function(p, cover, z0, t0 = 0, m = .m0) {
    .ka <- exp(p[[1]])
    .cl <- exp(p[[2]] - p[[3]])
    .z <- z0
    .t <- t0
    .s <- 0
    for (o in seq_len(.no)) {
      .h <- (.tObs[o] - .t) / m
      for (j in seq_len(m)) {
        .z <- .z + .h * c(-.ka * .z[1], .ka * .z[1] - .cl * .z[2])
      }
      .t <- .tObs[o]
      .s <- .s + sum(cover[o, ] * .z)
    }
    .s
  }
  .fd <- function(cover, z0, ...) {
    vapply(
      seq_along(.prm),
      function(k) {
        .e <- 1e-5
        .p1 <- .prm
        .p1[k] <- .p1[k] + .e
        .p2 <- .prm
        .p2[k] <- .p2[k] - .e
        (.obj(.p1, cover, z0, ...) - .obj(.p2, cover, z0, ...)) / (2 * .e)
      },
      0
    )
  }
  set.seed(11)
  .rc <- function() matrix(rnorm(.no * 2), .no, 2)
  # per subject: three cover sets (pass 0: two sets, pass 1: one set)
  .cov <- lapply(seq_len(.nsub), function(i) list(.rc(), .rc(), .rc()))
  .flatSets <- function(l) as.double(unlist(lapply(l, function(m) as.vector(t(m)))))
  .setup <- function() {
    rxSolve(.m, .prm, .ev, method = "dop853", cores = 4L, atol = 1e-10, rtol = 1e-10, .setupOnly = 1L)
  }
  .reg <- function() {
    .Call(`_rxode2_rxAdjVjpSetModel`, rxModelVars(.vjp)$trans, length(rxModelVars(.vjp)$state), PACKAGE = "rxode2")
  }
  .unreg <- function() .Call(`_rxode2_rxAdjVjpSetModel`, NULL, 0L, PACKAGE = "rxode2")
  .spec <- function(i, pair = NULL, scalar = FALSE) {
    list(
      cover = .flatSets(if (scalar) .cov[[i]][1] else .cov[[i]]),
      k = if (scalar) 1L else c(2L, 1L),
      pairSet = if (scalar) 0L else c(1L, -1L),
      np = 3L,
      nBase = 2L,
      z0 = .z0(i),
      t0 = 0,
      m = .m0,
      pair = pair,
      scalar = scalar
    )
  }
  .drive <- function(nt, ...) {
    .setup()
    .reg()
    on.exit(.unreg())
    .Call(`_rxode2_rxAdjEulerDrive`, lapply(seq_len(.nsub), .spec, ...), nt, PACKAGE = "rxode2")
  }
  .gradSet <- function(r, k) matrix(r$grad, 3L)[, k]

  test_that("a jac = FALSE expansion carries the VJP marker and no dense Jacobian lhs", {
    expect_false(.x$jac)
    expect_equal(.x$fxOff, -1L)
    expect_equal(.x$nlhsAdj, 1L)
    expect_false(any(grepl("rx__adjFX_", .x$text)))
    expect_true(any(grepl("rx__adjVjp_3__", .x$text, fixed = TRUE)))
    .xd <- .rxAdjointExpand(.txt, .cs, slots = FALSE, vjp = TRUE)
    expect_true(.xd$jac)
    expect_equal(.xd$fxOff, 0L)
    # the layout: np from the marker; dense-only and slot-carrying models refuse it
    .l <- .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.m), 200L, PACKAGE = "rxode2")
    expect_equal(.l$rc, 0L)
    expect_equal(.l$lay[1:3], c(1L, 2L, 3L))
    expect_equal(.l$lay[4:5], c(-1L, -1L))
    expect_equal(.Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.m), 202L, PACKAGE = "rxode2")$why, 3L)
    expect_equal(.Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.m), 213L, PACKAGE = "rxode2")$rc, 2L)
    # without engine a jac = FALSE model solves forward only
    .s <- rxSolve(.m, .prm, .ev1(1), method = "dop853", atol = 1e-10, rtol = 1e-10)
    expect_true(all(is.finite(as.data.frame(.s)$central)))
  })

  test_that("the Euler engine through the K-set driver matches finite differences", {
    .r <- .drive(1L)
    for (i in seq_len(.nsub)) {
      expect_equal(.r[[i]]$ok, 1L)
      expect_equal(.r[[i]]$nObs, .no)
      expect_equal(length(.r[[i]]$grad), 9L)
      for (k in 1:3) {
        expect_equal(.gradSet(.r[[i]], k), .fd(.cov[[i]][[k]], .z0(i)), tolerance = 1e-6)
      }
    }
    # the companion served every subject
    .setup()
    .reg()
    .Call(`_rxode2_rxAdjEulerDrive`, lapply(seq_len(.nsub), .spec), 1L, PACKAGE = "rxode2")
    expect_equal(.unreg(), .nsub)
  })

  test_that("the scalar callback route gives the same gradient as the first K-set set", {
    .rs <- .drive(1L, scalar = TRUE)
    .rk <- .drive(1L)
    for (i in seq_len(.nsub)) {
      expect_equal(.rs[[i]]$ok, 1L)
      expect_equal(.rs[[i]]$grad, .fd(.cov[[i]][[1]], .z0(i)), tolerance = 1e-6)
      expect_identical(.rs[[i]]$grad, .gradSet(.rk[[i]], 1L))
    }
  })

  test_that("pair rows go to the pair set only and come back on the next pass", {
    .tan <- matrix(-1L, 2L, 2L)
    .pr <- list(tan = .tan, par = 0:1)
    .r <- .drive(1L, pair = .pr)
    .plain <- .drive(1L)
    for (i in seq_len(.nsub)) {
      # the gradients are those without pairs; the pair row (2 directions: 3 pairs) holds
      # the engine's total step width (last observation - t0), given to pass 1
      expect_identical(.r[[i]]$grad, .plain[[i]]$grad)
      expect_equal(.r[[i]]$pair, rep(max(.tObs), 3L))
      expect_length(.plain[[i]]$pair, 0L)
    }
  })

  test_that("threads: 1 and 4 threads give identical results on their own state", {
    .a <- .drive(1L)
    .b <- .drive(4L)
    .c <- .drive(4L, pair = list(tan = matrix(-1L, 2L, 2L), par = 0:1))
    .noTid <- function(r) lapply(r, function(e) e[names(e) != "tid"])
    expect_identical(.noTid(.a), .noTid(.b))
    expect_true(all(vapply(.a, function(e) e$tid, 1L) == 0L))
    # (without OpenMP, as in a macOS build, every subject runs on thread 0)
    if (getRxThreads() > 1L) {
      expect_gt(length(unique(vapply(.b, function(e) e$tid, 1L))), 1L)
    }
    # a thread's pair configuration does not leak into the others or the global state
    expect_identical(lapply(.c, function(e) e$grad), lapply(.a, function(e) e$grad))
    expect_identical(.Call(`_rxode2_rxAdjSeedKFixedGet`, PACKAGE = "rxode2")$ok, integer(0))
  })

  test_that("a cover set of the wrong size refuses the subject", {
    .setup()
    .reg()
    on.exit(.unreg())
    .sp <- lapply(seq_len(.nsub), .spec)
    .sp[[3]]$cover <- .sp[[3]]$cover[-1]
    .r <- .Call(`_rxode2_rxAdjEulerDrive`, .sp, 2L, PACKAGE = "rxode2")
    expect_equal(vapply(.r, function(e) e$ok, 1L), c(1L, 1L, 0L, 1L, 1L, 1L, 1L, 1L))
  })

  test_that("a pass with a non-finite gradient leaves the subject not ok", {
    .setup()
    .reg()
    on.exit(.unreg())
    for (.sc in c(FALSE, TRUE)) {
      .sp <- lapply(seq_len(.nsub), .spec, scalar = .sc)
      .sp[[3]]$cover[1] <- Inf
      .r <- .Call(`_rxode2_rxAdjEulerDrive`, .sp, 2L, PACKAGE = "rxode2")
      expect_equal(vapply(.r, function(e) e$ok, 1L), c(1L, 1L, 0L, 1L, 1L, 1L, 1L, 1L), info = .sc)
      expect_false(all(is.finite(.r[[3]]$grad)), info = .sc)
    }
  })

  test_that(".rxAdjointSeeded refuses cover sets whose rows per subject differ from the first set", {
    .a <- list(matrix(1, .no, 2), matrix(1, .no, 2))
    .b <- list(matrix(1, .no + 1L, 2), matrix(1, .no - 1L, 2))
    expect_error(
      .rxAdjointSeeded(.m, .prm, .ev[.ev$id %in% 1:2, ], NULL, 3L, passes = list(list(.a, .b)), method = "dop853"),
      "same subjects and observation rows"
    )
  })

  test_that(".rxAdjointSeeded with passes and no engine refuses and hands over no results", {
    .cv <- lapply(.cov[1:2], function(l) l[1:2])
    .r <- .rxAdjointSeeded(
      .m,
      .prm,
      .ev[.ev$id %in% 1:2, ],
      NULL,
      3L,
      passes = list(.cv, .cv[1]),
      vjp = .vjp,
      method = "dop853"
    )
    expect_equal(.r$ok, c(0L, 0L))
    # no engine called the seed callback (as without passes)
    expect_equal(.r$nObs, c(-1L, -1L))
    expect_true(all(is.na(unlist(.r$grad))))
    expect_equal(.r$vjpUsed, 0L)
    # the companion registration is undone
    expect_equal(.unreg(), 0L)
  })

  test_that(".rxAdjointSeeded refuses cover sets whose rows per subject differ from the first set's", {
    .cv <- lapply(.cov[1:2], function(l) l[1:2])
    .bad <- list(.cv[[1]][[1]][-1, , drop = FALSE], rbind(.cv[[1]][[2]], .cv[[1]][[2]][1, ]))
    expect_error(
      .rxAdjointSeeded(
        .m,
        .prm,
        .ev[.ev$id %in% 1:2, ],
        NULL,
        3L,
        passes = list(.cv, list(.bad)),
        vjp = .vjp,
        method = "dop853"
      ),
      "same rows per subject"
    )
    expect_equal(.unreg(), 0L)
  })

  test_that(".rxAdjointSeeded refuses cover sets and output seeds of another shape", {
    .cv <- lapply(.cov[1:2], function(l) lapply(l[1:2], as.matrix))
    # same total rows, but one row moved from subject 1 to subject 2
    .bad <- .cv
    .bad[[2]][[1]] <- .bad[[2]][[1]][-1, , drop = FALSE]
    .bad[[2]][[2]] <- rbind(.bad[[2]][[2]], .bad[[2]][[2]][1, ])
    .ev2 <- .ev[.ev$id %in% 1:2, ]
    expect_error(
      .rxAdjointSeeded(.m, .prm, .ev2, NULL, 3L, passes = list(.bad), method = "dop853"),
      "same rows per subject"
    )
    expect_error(
      .rxAdjointSeeded(
        .m,
        .prm,
        .ev2,
        .cv[[1]],
        3L,
        pairs = list(tan = c(0L, -1L), par = 0L, outSeed = lapply(.cv[[1]], function(m) cbind(m, m))),
        method = "dop853"
      ),
      "outSeed"
    )
  })

  test_that("the companion's output block at the observed states matches finite differences", {
    skip_if_not_installed("symengine")
    .xo <- .rxAdjointExpand(
      .txt,
      .cs,
      slots = FALSE,
      vjp = TRUE,
      jac = FALSE,
      hvp = "lka",
      outputs = c(o1 = "central * exp(lka)")
    )
    .mo <- rxode2(.xo$text)
    .vo <- .rxAdjointVjpModel(.mo, .xo$vjpText)
    .vs <- rxModelVars(.vo)$state
    .nh <- sum(startsWith(.vs, "rx__hvpWp_"))
    .nOut <- sum(startsWith(.vs, "rx__ojvO_"))
    expect_equal(c(.nh, .nOut), c(1L, 1L))
    .wy <- c(0.3, -0.2)
    .wp <- 0.5
    .lay <- .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.mo), 200L, PACKAGE = "rxode2")$lay
    rxSolve(.mo, .prm, .ev1(1), method = "dop853", atol = 1e-10, rtol = 1e-10, .setupOnly = 1L)
    .Call(`_rxode2_rxAdjVjpSetModel`, rxModelVars(.vo)$trans, length(.vs), PACKAGE = "rxode2")
    on.exit(.Call(`_rxode2_rxAdjVjpSetModel`, NULL, 0L, PACKAGE = "rxode2"), add = TRUE)
    # the seed callback is asked once per subject; the stand-in engine declines the sweep
    .Call(
      `_rxode2_rxAdjOutHvpFixed`,
      as.double(c(.wy, .wp, c(0, 0))),
      as.integer(c(2L, 3L, .nh, .nOut)),
      1L,
      PACKAGE = "rxode2"
    )
    .Call(`_rxode2_rxAdjProbe`, .lay, PACKAGE = "rxode2")
    .res <- .Call(`_rxode2_rxAdjOutHvpFixed`, NULL, NULL, 0L, PACKAGE = "rxode2")
    .len <- c(.nOut, .nOut * 2L, .nOut * .nh, 2L, 2L, 2L, .nh)
    .m1 <- matrix(.res[[1]], ncol = sum(.len), byrow = TRUE)
    expect_equal(nrow(.m1), .no)
    .z <- as.data.frame(rxSolve(.mp <- rxode2(.txt), .prm, .ev1(1), method = "liblsoda", atol = 1e-10, rtol = 1e-10))
    # y: the observed base states
    expect_equal(
      .m1[, 1 + 2 + 1 + 1:2, drop = FALSE],
      as.matrix(.z[, c("depot", "central")]),
      tolerance = 1e-9,
      ignore_attr = TRUE
    )
    # ojv: d/de G(y + e wy, lka + e wp) at e = 0 for G = central * exp(lka)
    .G <- function(e) (.z$central + e * .wy[2]) * exp(.prm[["lka"]] + e * .wp)
    .h <- 1e-5
    expect_equal(.m1[, 1], (.G(.h) - .G(-.h)) / (2 * .h), tolerance = 1e-7)
  })

  test_that("hoisted kernels give the compiled companion's gradient and are the ones called", {
    skip_on_cran()
    skip_if_not_installed("symengine")
    kl <- .rxAdjointKernels(.m, list(lean = list(text = .x$vjpText)))$lean
    skip_if(is.null(kl), "no kernel library")
    # parameter-only terms (exp(lka), exp(lcl - lv)) are hoisted
    expect_gt(kl$nh, 0L)
    .a <- .drive(1L)
    .un <- .rxAdjointRegister(kernels = list(lean = kl))
    .b <- .drive(4L)
    for (i in seq_len(.nsub)) {
      expect_equal(.b[[i]]$grad, .a[[i]]$grad, tolerance = 1e-12)
    }
    # the kernel alone is the companion: .rxAdjointKernelTrans() needs no compiled model
    .n <- length(rxModelVars(.vjp)$state)
    .setup()
    .Call(`_rxode2_rxAdjVjpSetModel`, .rxAdjointKernelTrans("lean"), .n, PACKAGE = "rxode2")
    .k <- .Call(`_rxode2_rxAdjEulerDrive`, lapply(seq_len(.nsub), .spec), 1L, PACKAGE = "rxode2")
    .Call(`_rxode2_rxAdjVjpSetModel`, NULL, 0L, PACKAGE = "rxode2")
    for (i in seq_len(.nsub)) {
      expect_equal(.k[[i]]$grad, .a[[i]]$grad, tolerance = 1e-12)
    }
    # unregistered, the kernel-trans companion has no kernel: NaN
    .un()
    .setup()
    .Call(`_rxode2_rxAdjVjpSetModel`, .rxAdjointKernelTrans("lean"), .n, PACKAGE = "rxode2")
    .g <- .Call(`_rxode2_rxAdjEulerDrive`, lapply(seq_len(.nsub), .spec), 1L, PACKAGE = "rxode2")
    .Call(`_rxode2_rxAdjVjpSetModel`, NULL, 0L, PACKAGE = "rxode2")
    expect_false(any(is.finite(.g[[1]]$grad)))
    expect_error(.rxAdjointRegister(kernels = list(bogus = kl)), "unknown kernel role")
  })

  test_that("the K-set, companion and kernel entries are pointer-table slots 126-132", {
    .n <- names(.rxode2ptrs())
    expect_gte(length(.n), 133L)
    expect_identical(
      .n[127:133],
      c(
        "rxode2AdjVjpSetModel",
        "rxode2AdjVjpSet",
        "rxode2AdjSeedKSet",
        "rxode2AdjPairSet",
        "rxode2AdjVjpLeanSet",
        "rxode2AdjVjpPairXSet",
        "rxode2AdjVjpKernelSet"
      )
    )
  })
})
