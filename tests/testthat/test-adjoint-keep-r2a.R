rxTest({
  # Keep / replay store: the replay key covers the subject's data and every solve option
  # the forward reads; commits from thread scratches are race-free; the per-solve cap
  # holds on the fixed-step path; a replayed solve is bitwise a fresh one.
  .kp <- function(what, trans = NULL, n = 0L) .Call(`_rxode2_rxAdjKeepR`, as.integer(what), trans,
    as.integer(n), PACKAGE = "rxode2")
  .kst <- function(reset = TRUE) .Call(`_rxode2_rxAdjKeepStats`, reset, PACKAGE = "rxode2")
  .st <- function(reset = TRUE) {
    .s <- .kst(reset)
    c(kept = .s[1], replayed = .s[2], missed = .s[3], aborted = .s[4])
  }
  .oral <- function() {
    model({
      ka <- exp(lka); cl <- exp(lcl) * (wt / 70); v <- exp(lv)
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central
    })
  }
  .cs <- c("lka", "lcl", "lv")
  .x <- .rxAdjointExpand(rxode2(.oral), .cs, slots = FALSE)
  .m <- rxode2(.x$text)
  .tob <- c(1, 2, 4, 6, 8, 12, 24)
  # oral dose at 0, infusion into central at 3 (amt 2 R, rate R), weight wtLate from t = 6
  .mk <- function(R = 10, wtLate = 70, nsub = 1L) {
    one <- data.frame(time = c(0, 3, .tob), evid = c(1L, 1L, rep(0L, length(.tob))),
      amt = c(100, 2 * R, rep(0, length(.tob))), rate = c(0, R, rep(0, length(.tob))),
      cmt = c("depot", "central", rep("central", length(.tob))),
      wt = c(70, 70, ifelse(.tob >= 6, wtLate, 70)))
    do.call(rbind, lapply(seq_len(nsub), function(i) cbind(id = i, one)))
  }
  .pp <- function(nsub = 1L, sh = 0) data.frame(id = seq_len(nsub), lka = log(1.2) + sh, lcl = log(3) + sh,
    lv = log(30) + 0.01 * seq_len(nsub))
  .nObs <- length(.tob)
  set.seed(3)
  .cover <- lapply(1:3, function(i) matrix(rnorm(.nObs * .x$ns), .nObs, .x$ns))
  .seeded <- function(e, meth, p = .pp(), cores = 1L, cov = .cover[1]) .rxAdjointSeeded(.m, p, e, cov, .x$np,
    method = meth, atol = 1e-8, rtol = 1e-8, cores = cores)
  .plain <- function(e, meth, p = .pp(), cores = 1L, ...) as.data.frame(rxSolve(.m, p, e, method = meth,
    atol = 1e-8, rtol = 1e-8, cores = cores, returnType = "data.frame", addDosing = FALSE, ...))

  for (.meth in c("dop853s")) {
    test_that(paste0("reuse key: other data never replays, the same data does (", .meth, ")"), {
      on.exit(.kp(0L), add = TRUE)
      A <- .mk(10); B <- .mk(20); C <- .mk(10, 100)
      refA <- .seeded(A, .meth); refB <- .seeded(B, .meth); refC <- .seeded(C, .meth)
      pB <- .plain(B, .meth)
      expect_false(isTRUE(all.equal(refA$grad, refB$grad)))
      .kp(1L, rxModelVars(.m)$trans, 1L)
      invisible(.st())
      invisible(.plain(A, .meth))
      expect_equal(.st()[["kept"]], 1)
      .kp(2L)
      # infusion rate doubled: same times, same start states, other f
      gB <- .seeded(B, .meth)
      expect_equal(.st()[c("replayed", "missed")], c(replayed = 0, missed = 1))
      expect_identical(gB$grad, refB$grad)
      # late covariate change
      gC <- .seeded(C, .meth)
      expect_equal(.st()[c("replayed", "missed")], c(replayed = 0, missed = 1))
      expect_identical(gC$grad, refC$grad)
      # plain solves of other data
      expect_identical(.plain(B, .meth), pB)
      expect_equal(.st()[["replayed"]], 0)
      # the same data replays, bitwise
      gA <- .seeded(A, .meth)
      expect_equal(.st()[c("replayed", "missed", "aborted")], c(replayed = 1, missed = 0, aborted = 0))
      expect_identical(gA$grad, refA$grad)
    })
  }

  test_that("reuse key: fixed-step rk4s replays only with the same hmin", {
    on.exit(.kp(0L), add = TRUE)
    A <- .mk(10)
    r5 <- .plain(A, "rk4s", hmin = 0.5)
    .kp(1L, rxModelVars(.m)$trans, 1L)
    invisible(.plain(A, "rk4s", hmin = 0.01))
    .kp(2L); invisible(.st())
    expect_identical(.plain(A, "rk4s", hmin = 0.5), r5)
    expect_equal(.st()[c("replayed", "missed")], c(replayed = 0, missed = 1))
    .kp(3L); invisible(.plain(A, "rk4s", hmin = 0.5)); .kp(2L); invisible(.st())
    expect_identical(.plain(A, "rk4s", hmin = 0.5), r5)
    expect_equal(.st()[["replayed"]], 1)
  })

  test_that("reuse cap: a fixed-step solve past the per-solve cap is not kept and is unchanged", {
    on.exit(.kp(0L), add = TRUE)
    A <- .mk(10)
    r <- .plain(A, "rk4s", hmin = 1e-4)   # 240000 steps x 4 stages x 2 states > 2^20
    .kp(1L, rxModelVars(.m)$trans, 1L); invisible(.st())
    expect_identical(.plain(A, "rk4s", hmin = 1e-4), r)
    expect_equal(.st()[["kept"]], 0)
  })

  # fewer subjects than threads, subjects move between threads from region to region:
  # every kept / replayed result equals the 1-thread fresh one bitwise
  for (.meth in c("dop853s")) {
    test_that(paste0("reuse threads: commits race-free, results bitwise as 1 thread (", .meth, ")"), {
      skip_on_cran()
      on.exit(.kp(0L), add = TRUE)
      nsub <- 3L
      E <- .mk(10, 70, nsub)
      ps <- lapply(0:5, function(k) .pp(nsub, 0.01 * k))
      ref <- lapply(ps, function(p) .seeded(E, .meth, p, 1L, .cover)$grad)
      refP <- lapply(ps, function(p) .plain(E, .meth, p, 1L))
      .kp(1L, rxModelVars(.m)$trans, nsub)
      invisible(.st())
      rep <- 0
      for (it in 1:25) {
        k <- (it %% length(ps)) + 1L; k2 <- ((it * 7) %% length(ps)) + 1L
        .kp(3L)
        invisible(.plain(E, .meth, ps[[k2]], 4L))
        invisible(.plain(E, .meth, ps[[k]], 4L))
        .kp(2L)
        expect_identical(.seeded(E, .meth, ps[[k]], 4L, .cover)$grad, ref[[k]])
        expect_identical(.plain(E, .meth, ps[[k2]], 4L), refP[[k2]])
        rep <- rep + .st()[["replayed"]]
      }
      expect_gt(rep, 0)
      expect_equal(.st()[["aborted"]], 0)
    })
  }

  test_that("the keep store is freed, off and again on", {
    on.exit(.kp(0L), add = TRUE)
    A <- .mk(10)
    .kp(1L, rxModelVars(.m)$trans, 1L)
    invisible(.plain(A, "dop853s"))
    expect_gt(.kst(FALSE)[9], 0)
    .kp(0L)
    expect_equal(.kst(FALSE)[9], 0)
    .kp(1L, rxModelVars(.m)$trans, 1L)
    invisible(.plain(A, "dop853s"))
    expect_gt(.kst(FALSE)[9], 0)
    .kp(0L)
    expect_equal(.kst(FALSE)[9], 0)
  })

  test_that("rxode2AdjKeep is pointer-table slot 123", {
    .n <- names(.rxode2ptrs())
    expect_gte(length(.n), 124L)
    expect_identical(.n[124], "rxode2AdjKeep")
  })
})
