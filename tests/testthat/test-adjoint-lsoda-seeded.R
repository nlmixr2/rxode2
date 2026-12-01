rxTest({
  # liblsodaadj with the polished corrector (default) is the exact discrete adjoint of
  # the computed liblsoda solution: equal to central differences of the computed
  # objective at the frozen step schedule (.rxLsodaAdjOpt(sched = 2)), to the replay's
  # forward sensitivities, and its seeded sweep equals the contracted slot trajectory.
  # sum_o cover[o, ] . d(base state at o)/dp for p in cs, from the rx__sens_ columns of d
  .adjSlot <- function(d, st, cs, cover) vapply(cs, function(p) {
    sum(vapply(seq_along(st), function(j) sum(cover[, j] * d[[paste0("rx__sens_", st[j], "_BY_", p, "__")]]), 0))
  }, 0)
  # Richardson central differences of J along each parameter of cs
  .adjCd <- function(J, p, cs = names(p), h = 5e-4) vapply(cs, function(k) {
    .d <- function(h) {
      .pp <- p; .pp[[k]] <- .pp[[k]] + h; .jp <- J(.pp); .pp[[k]] <- p[[k]] - h
      (.jp - J(.pp)) / (2 * h)
    }
    (4 * .d(h) - .d(2 * h)) / 3
  }, 0)
  # Richardson central differences of the computed objective sum(solve(p)[, st] * cover)
  # on the frozen schedule (sched = 2) against grad; returns the replay counters
  .adjLsCd <- function(solve, st, cover, p, cs, grad, tol, h = 5e-4) {
    invisible(.rxLsodaAdjOpt(sched = 2L))
    .cd <- .adjCd(function(q) sum(as.matrix(solve(q)[, st]) * cover), p, cs, h)
    .r <- .rxLsodaAdjOpt(sched = 0L)
    expect_equal(unname(.r["replayBad"]), 0)
    expect_equal(as.vector(grad), unname(.cd), tolerance = tol)
    .r
  }
  .lsMods <- list(
    oral2 = list(
      f = function() {
        model({
          ka <- exp(lka); cl <- exp(lcl); v <- exp(lv); q <- exp(lq); vp <- exp(lvp)
          d/dt(depot) <- -ka * depot
          d/dt(central) <- ka * depot - cl / v * central - q / v * central + q / vp * periph
          d/dt(periph) <- q / v * central - q / vp * periph
        })
      },
      p = c(lka = log(1.2), lcl = log(3.5), lv = log(25), lq = log(4), lvp = log(60)),
      cs = c("lka", "lcl", "lv"),
      ev = et(amt = 100, cmt = "depot") |>
        et(amt = 100, time = 12, cmt = "depot") |>
        et(c(0.5, 2, 8, 12, 16, 24, 48))
    ),
    infusion = list(
      f = function() {
        model({
          cl <- exp(lcl); v <- exp(lv); q <- exp(lq); vp <- exp(lvp)
          d/dt(central) <- -cl / v * central - q / v * central + q / vp * periph
          d/dt(periph) <- q / v * central - q / vp * periph
        })
      },
      p = c(lcl = log(3.5), lv = log(25), lq = log(4), lvp = log(60)),
      cs = c("lcl", "lv", "lq"),
      ev = et(amt = 100, rate = 50, cmt = "central") |> et(c(0.5, 1, 2, 3, 8, 24))
    ),
    modelF = list(
      f = function() {
        model({
          ka <- exp(lka); cl <- exp(lcl); v <- exp(lv)
          d/dt(depot) <- -ka * depot
          f(depot) <- 1 / (1 + exp(-lf))
          d/dt(central) <- ka * depot - cl / v * central
        })
      },
      p = c(lka = log(1.2), lcl = log(3.5), lv = log(25), lf = 0.4),
      cs = c("lka", "lcl", "lf"),
      ev = et(amt = 100, cmt = "depot") |> et(amt = 100, time = 12, cmt = "depot") |> et(c(1, 4, 12, 14, 24))
    ),
    stiff = list(
      f = function() {
        model({
          ka <- exp(lka); cl <- exp(lcl); v <- exp(lv); kf <- exp(lkf)
          d/dt(depot) <- -ka * depot
          d/dt(central) <- ka * depot - cl / v * central - kf * (central / v - fast) * v
          d/dt(fast) <- kf * (central / v - fast)
        })
      },
      p = c(lka = log(1.2), lcl = log(3.5), lv = log(25), lkf = log(2000)),
      cs = c("lka", "lcl", "lkf"),
      ev = et(amt = 100, cmt = "depot") |> et(c(1, 4, 12, 24, 48, 96))
    ),
    # Michaelis-Menten elimination
    mm = list(
      f = function() {
        model({
          ka <- exp(lka); vm <- exp(lvm); km <- exp(lkm); v <- exp(lv)
          d/dt(depot) <- -ka * depot
          d/dt(central) <- ka * depot - vm * central / (km * v + central)
        })
      },
      p = c(lka = log(1.2), lvm = log(40), lkm = log(2), lv = log(25)),
      cs = c("lka", "lvm", "lkm"),
      ev = et(amt = 300, cmt = "depot") |>
        et(amt = 300, time = 12, cmt = "depot") |>
        et(c(0.5, 2, 8, 12, 16, 24, 48))
    ),
    # forward-sensitivity base (x, S_lka, S_lvm), Michaelis-Menten (S rows couple
    # to x through f_xx S): the block chord matrix (blocks = 2)
    xS = list(
      f = function() {
        model({
          ka <- exp(lka); vm <- exp(lvm); km <- exp(lkm); v <- exp(lv)
          g <- vm * central / (km * v + central)
          gp <- vm * km * v / (km * v + central)^2
          d/dt(depot) <- -ka * depot
          d/dt(central) <- ka * depot - g
          d/dt(s1d) <- -ka * s1d - ka * depot
          d/dt(s1c) <- ka * s1d - gp * s1c + ka * depot
          d/dt(s2d) <- -ka * s2d
          d/dt(s2c) <- ka * s2d - gp * s2c - g
        })
      },
      p = c(lka = log(1.2), lvm = log(40), lkm = log(2), lv = log(25)),
      cs = c("lka", "lvm", "lkm"),
      ev = et(amt = 300, cmt = "depot") |>
        et(amt = 300, time = 12, cmt = "depot") |>
        et(c(0.5, 2, 8, 12, 16, 24, 48))
    )
  )
  .lsCheck <- function(M, stiffCase = FALSE, blocks = -1L) {
    on.exit(.rxLsodaAdjOpt(polish = -1L, sched = 0L, check = 0L, blocks = -1L), add = TRUE)
    invisible(.rxLsodaAdjOpt(blocks = blocks))
    .x <- .rxAdjointExpand(rxode2(M$f), M$cs)
    .m <- rxode2(.x$text)
    .solve <- function(p) as.data.frame(rxSolve(.m, p, M$ev, method = "liblsodaadj", atol = 1e-6, rtol = 1e-6,
      cores = 1, addDosing = FALSE))
    invisible(.rxLsodaAdjOpt(check = 1L, sched = 1L))
    .a <- .solve(M$p)
    .st <- .rxLsodaAdjOpt(check = 0L, sched = 0L)
    expect_equal(unname(.st["polishBad"]), 0)
    expect_lt(.st[["checkPrimal"]], 1e-12) # computed solution == solved corrector map
    expect_lt(.st[["checkSens"]], 1e-10) # adjoint == the replay's forward sensitivities
    if (stiffCase) expect_gt(.st[["methodSwitches"]], 0)
    .g <- .lsSeed(.m, .x, M, .a, 7)
    # central differences of the computed objective at the frozen schedule
    .adjLsCd(.solve, .x$st, .g$cover, M$p, M$cs, .g$grad, 1e-8)
  }
  # seeded gradient == the replay's slots (tol); with k, K sets over one forward solve
  # seeded gradient == the replay's slots (tol)
  .lsSeed <- function(m, x, M, a, seed, tol = 1e-11) {
    set.seed(seed)
    .cover <- matrix(rnorm(nrow(a) * x$ns), nrow(a), x$ns)
    .g <- .rxAdjointSeeded(m, M$p, M$ev, .cover, x$np, method = "liblsodaadj", atol = 1e-6,
      rtol = 1e-6, cores = 1)
    expect_equal(.g$ok, 1L)
    expect_equal(as.vector(.g$grad), unname(.adjSlot(a, x$st, M$cs, .cover)), tolerance = tol)
    list(cover = .cover, grad = .g$grad)
  }
  test_that("liblsodaadj exact: 2-compartment oral, repeated doses", .lsCheck(.lsMods$oral2))
  test_that("liblsodaadj exact: Michaelis-Menten", .lsCheck(.lsMods$mm))
  test_that("liblsodaadj exact: infusion", .lsCheck(.lsMods$infusion))
  test_that("liblsodaadj exact: modeled bioavailability", .lsCheck(.lsMods$modelF))
  test_that("liblsodaadj exact: stiff (Adams -> BDF)", .lsCheck(.lsMods$stiff, stiffCase = TRUE))
  test_that("liblsodaadj exact: stiff, full chord matrix", .lsCheck(.lsMods$stiff, stiffCase = TRUE, blocks = 0L))
  test_that("liblsodaadj exact: (x, S) base, block chord matrix", .lsCheck(.lsMods$xS, blocks = 2L))
  test_that("liblsodaadj exact: (x, S) base, full chord matrix", .lsCheck(.lsMods$xS, blocks = 0L))

  test_that("polished liblsoda: block chord matrix converges to roundoff", {
    on.exit(.rxLsodaAdjOpt(polish = -1L, blocks = -1L), add = TRUE)
    M <- .lsMods$xS
    .m <- rxode2(M$f)
    .s <- function(b) {
      invisible(.rxLsodaAdjOpt(polish = 1L, blocks = b))
      .o <- as.data.frame(rxSolve(.m, M$p, M$ev, method = "liblsoda", atol = 1e-6, rtol = 1e-6, cores = 1,
        addDosing = FALSE))
      list(o = .o, st = .rxLsodaAdjOpt())
    }
    .f <- .s(0L)
    .b <- .s(2L)
    expect_equal(unname(.f$st["polishBad"]), 0)
    expect_equal(unname(.b$st["polishBad"]), 0)
    # both are LSODA solutions at the same tolerance
    expect_equal(.b$o$central, .f$o$central, tolerance = 1e-4)
    expect_equal(.b$o$s2c, .f$o$s2c, tolerance = 1e-4)
  })

  test_that("liblsodaadj seeded gradient agrees with dop853s at tight tolerance", {
    M <- .lsMods$oral2
    .x <- .rxAdjointExpand(rxode2(M$f), M$cs)
    .m <- rxode2(.x$text)
    .n <- sum(M$ev$evid == 0)
    set.seed(3)
    .cover <- matrix(rnorm(.n * .x$ns), .n, .x$ns)
    .l <- .rxAdjointSeeded(.m, M$p, M$ev, .cover, .x$np, method = "liblsodaadj", atol = 1e-11, rtol = 1e-11, cores = 1)
    .d <- .rxAdjointSeeded(.m, M$p, M$ev, .cover, .x$np, method = "dop853s", atol = 1e-11, rtol = 1e-11, cores = 1)
    expect_equal(.l$ok, 1L)
    expect_equal(as.vector(.l$grad), as.vector(.d$grad), tolerance = 1e-6)
  })

  test_that("liblsodaadj refuses istateReset = FALSE", {
    M <- .lsMods$oral2
    .x <- .rxAdjointExpand(rxode2(M$f), M$cs)
    .m <- rxode2(.x$text)
    .a <- suppressWarnings(as.data.frame(rxSolve(.m, M$p, M$ev, method = "liblsodaadj", istateReset = FALSE,
      cores = 1, addDosing = FALSE)))
    expect_true(all(is.nan(.a$rx__sens_central_BY_lcl__)))
  })

  # the seeded gradient of several subjects: 1 and 4 threads are identical, on the three
  # models of the exactness check (two-compartment oral with doses, stiff, Michaelis-Menten)
  .lsThreads <- function(M) {
    on.exit(.rxLsodaAdjOpt(polish = -1L, blocks = -1L), add = TRUE)
    .x <- .rxAdjointExpand(rxode2(M$f), M$cs, slots = FALSE)
    .m <- rxode2(.x$text)
    .nSub <- 4L
    .ev <- do.call(rbind, lapply(seq_len(.nSub), function(i) {
      .e <- as.data.frame(M$ev)
      .e$id <- i
      .e
    }))
    .p <- data.frame(id = seq_len(.nSub), t(vapply(seq_len(.nSub), function(i) M$p * (1 + 0.02 * i * sign(M$p)), M$p)))
    .nObs <- sum(M$ev$evid == 0)
    set.seed(9)
    .cover <- lapply(seq_len(.nSub), function(i) matrix(rnorm(.nObs * .x$ns), .nObs, .x$ns))
    .s <- function(cores) .rxAdjointSeeded(.m, .p, .ev, .cover, .x$np, method = "liblsodaadj",
      atol = 1e-6, rtol = 1e-6, cores = cores)
    .a <- .s(1L)
    .b <- .s(4L)
    expect_equal(.a$ok, rep(1L, .nSub))
    expect_true(all(is.finite(.a$grad)))
    expect_identical(.b$grad, .a$grad)
    expect_identical(.b$ok, .a$ok)
  }
  test_that("liblsodaadj seeded: 1 and 4 threads identical, two-compartment oral with doses", .lsThreads(.lsMods$oral2))
  test_that("liblsodaadj seeded: 1 and 4 threads identical, stiff", .lsThreads(.lsMods$stiff))
  test_that("liblsodaadj seeded: 1 and 4 threads identical, Michaelis-Menten", .lsThreads(.lsMods$mm))
})

rxTest({
  # Keep / replay of liblsodaadj solves, split solves, and the x-only and block backward of a
  # forward-sensitivity base (x, S_1, ..., S_q).
  .kp <- function(what, trans = NULL, n = 0L) .Call(`_rxode2_rxAdjKeepR`, as.integer(what), trans,
    as.integer(n), PACKAGE = "rxode2")
  .kst <- function(reset = TRUE) .Call(`_rxode2_rxAdjKeepStats`, reset, PACKAGE = "rxode2")
  # kept, replayed, missed, aborted, verified equal, verified different of liblsoda's store
  .st <- function(reset = TRUE) {
    .s <- .kst(reset)
    setNames(.s[60:65], c("kept", "replayed", "missed", "aborted", "verEq", "verNe"))
  }
  .oral <- function() {
    model({
      ka <- exp(lka); cl <- exp(lcl); v <- exp(lv); q <- exp(lq); vp <- exp(lvp)
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central - q / v * central + q / vp * periph
      d/dt(periph) <- q / v * central - q / vp * periph
    })
  }
  .oralP <- c(lka = log(1.2), lcl = log(3.5), lv = log(25), lq = log(4), lvp = log(60))
  .oralEv <- et(amt = 100, cmt = "depot") |>
    et(amt = 100, time = 12, cmt = "depot") |>
    et(c(0.5, 2, 8, 12, 16, 24, 48))
  .oralCs <- c("lka", "lcl", "lv")

  # nSub subjects of the oral model (slot-less expansion) and their covers
  .lsReuse <- function(nSub = 2L) {
    .x <- .rxAdjointExpand(rxode2(.oral), .oralCs, slots = FALSE)
    .m <- rxode2(.x$text)
    .e <- as.data.frame(.oralEv)
    .ev <- do.call(rbind, lapply(seq_len(nSub), function(i) cbind(.e, id = i)))
    .pp <- data.frame(id = seq_len(nSub), t(.oralP))
    .pp$lcl <- .pp$lcl + 0.05 * (seq_len(nSub) - 1)
    .nObs <- sum(.ev$id == 1 & is.na(.ev$amt))
    set.seed(3)
    .cover <- lapply(seq_len(nSub), function(i) matrix(rnorm(.nObs * .x$ns), .nObs, .x$ns))
    list(.x = .x, .m = .m, .ev = .ev, .pp = .pp, .cover = .cover)
  }
  .lsSeeded <- function(R, p = R$.pp, cores = 1L) .rxAdjointSeeded(R$.m, p, R$.ev, R$.cover, R$.x$np,
    method = "liblsodaadj", atol = 1e-6, rtol = 1e-6, cores = cores)
  .lsPlain <- function(R, p = R$.pp, e = R$.ev, cores = 1L) as.data.frame(rxSolve(R$.m, p, e,
    method = "liblsodaadj", atol = 1e-6, rtol = 1e-6, cores = cores, addDosing = FALSE))

  test_that("keep / replay: the replayed gradient is the non-replayed gradient, identical", {
    on.exit({ .kp(9L, NULL, 0L); .kp(0L); .rxLsodaAdjOpt(polish = -1L) }, add = TRUE)
    R <- .lsReuse()
    .ref <- .lsSeeded(R)
    expect_equal(.ref$ok, c(1L, 1L))
    .pl <- .lsPlain(R)
    .kp(1L, rxModelVars(R$.m)$trans, 2L)
    invisible(.st())
    .k <- .lsPlain(R)
    expect_identical(.k, .pl)   # keeping changes nothing
    expect_equal(.st()[["kept"]], 2)
    .kp(2L)
    .got <- .lsSeeded(R)
    expect_equal(.st()[c("replayed", "missed", "aborted")], c(replayed = 2, missed = 0, aborted = 0))
    expect_identical(.got$grad, .ref$grad)
    expect_identical(.got$ok, .ref$ok)
    # a replayed plain solve is the fresh one
    expect_identical(.lsPlain(R), .pl)
    # verify mode: the fresh forward equals the kept record
    invisible(.st())
    .kp(9L, NULL, 1L)
    expect_identical(.lsSeeded(R)$grad, .ref$grad)
    expect_equal(.st()[c("replayed", "verEq", "verNe")], c(replayed = 0, verEq = 2, verNe = 0))
    .kp(9L, NULL, 0L)
    # a parameter that differs in the last bit misses and solves as before
    .p2 <- R$.pp
    .p2$lcl[2] <- .p2$lcl[2] * (1 + .Machine$double.eps)
    .kp(3L)
    .ref2 <- .lsSeeded(R, .p2)
    .kp(2L)
    invisible(.st())
    expect_identical(.lsSeeded(R, .p2)$grad, .ref2$grad)
    expect_equal(.st()[c("replayed", "missed")], c(replayed = 1, missed = 1))
    # another tolerance misses
    invisible(.rxAdjointSeeded(R$.m, R$.pp, R$.ev, R$.cover, R$.x$np, method = "liblsodaadj", atol = 1e-7,
      rtol = 1e-6, cores = 1))
    expect_equal(.st()[c("replayed", "missed")], c(replayed = 0, missed = 2))
    # steady-state doses are not kept
    .kp(3L)
    .evS <- et(amt = 100, cmt = "depot", ii = 12, ss = 1, id = 1:2) |> et(c(1, 2, 4, 8), id = 1:2)
    .kp(1L, rxModelVars(R$.m)$trans, 2L)
    invisible(.st())
    invisible(.lsPlain(R, e = .evS))
    expect_equal(.st()[["kept"]], 0)
  })

  test_that("keep / replay: 1 and 4 threads identical, the keep store is freed", {
    on.exit({ .kp(0L); .rxLsodaAdjOpt(polish = -1L) }, add = TRUE)
    R <- .lsReuse(4L)
    .ref <- .lsSeeded(R)
    .ref4 <- .lsSeeded(R, cores = 4L)
    expect_identical(.ref4$grad, .ref$grad)
    for (.cores in c(1L, 4L)) {
      .kp(1L, rxModelVars(R$.m)$trans, 4L)
      invisible(.lsPlain(R, cores = .cores))
      .kp(2L)
      invisible(.st())
      .g <- .lsSeeded(R, cores = .cores)
      expect_equal(.st()[c("replayed", "missed", "aborted")], c(replayed = 4, missed = 0, aborted = 0))
      expect_identical(.g$grad, .ref$grad)
      expect_gt(.kst(FALSE)[9], 0)   # the store holds the records
    }
    # off frees the store
    .kp(0L)
    expect_equal(.kst()[9], 0)
  })

  # forward-sensitivity base: x = (depot, central, periph), S_lka over all of x, S_lq over
  # (central, periph) alone (its depot row is structurally zero)
  .sensF <- function() {
    model({
      ka <- exp(lka); cl <- exp(lcl); v <- exp(lv); q <- exp(lq); vp <- exp(lvp)
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - (cl + q) / v * central + q / vp * periph
      d/dt(periph) <- q / v * central - q / vp * periph
      d/dt(a1d) <- -ka * a1d - ka * depot
      d/dt(a1c) <- ka * a1d + ka * depot - (cl + q) / v * a1c + q / vp * a1p
      d/dt(a1p) <- q / v * a1c - q / vp * a1p
      d/dt(a2c) <- -(cl + q) / v * a2c + q / vp * a2p - q / v * central + q / vp * periph
      d/dt(a2p) <- q / v * a2c - q / vp * a2p + q / v * central - q / vp * periph
    })
  }
  .lsXo <- function(nx = 3L, map = NULL, zeroS = FALSE, seed = 5) {
    on.exit({ .kp(19L, NULL, 1L); .rxLsodaAdjOpt(polish = -1L, blocks = -1L, blockMap = integer(0)) }, add = TRUE)
    .x <- .rxAdjointExpand(rxode2(.sensF), .oralCs, slots = FALSE)
    .m <- rxode2(.x$text)
    .nObs <- sum(.oralEv$evid == 0)
    set.seed(seed)
    .cover <- matrix(rnorm(.nObs * .x$ns), .nObs, .x$ns)
    if (zeroS) .cover[, -seq_len(nx)] <- 0
    invisible(.rxLsodaAdjOpt(blocks = c(nx, 1L), blockMap = if (is.null(map)) integer(0) else map))
    .s <- function() .rxAdjointSeeded(.m, .oralP, .oralEv, .cover, .x$np, method = "liblsodaadj",
      atol = 1e-8, rtol = 1e-8, cores = 1)
    .cnt <- function(nm) .rxLsodaAdjOpt()[[nm]]
    .c <- function() c(.cnt("xOnly"), .cnt("blockSteps"))
    c0 <- .c()
    .kp(19L, NULL, 0L)   # the full backward
    .full <- .s()
    c1 <- .c()
    .kp(19L, NULL, 1L)
    .opt <- .s()
    c2 <- .c()
    list(full = .full, opt = .opt, xOnly = c2[1] - c1[1], block = c2[2] - c1[2], fullCnt = c1 - c0)
  }
  .relErr <- function(a, b) max(abs(a - b)) / max(abs(b))

  test_that("x-only backward equals the full backward (cover zero beyond x)", {
    r <- .lsXo(zeroS = TRUE)
    expect_equal(r$full$ok, 1L)
    expect_equal(r$fullCnt, c(0, 0))   # the full backward takes neither path
    expect_gt(r$xOnly, 0)
    expect_lt(.relErr(r$opt$grad, r$full$grad), 1e-12)
  })

  test_that("block backward equals the full backward ((x, S) base, whole blocks)", {
    # S_lka over all of x; the S_lq block pruned: whole blocks need q = 1 and a tail, so the
    # pruned base below carries the map; here the unpruned two-block base of the xS model
    on.exit({ .kp(19L, NULL, 1L); .rxLsodaAdjOpt(polish = -1L, blocks = -1L) }, add = TRUE)
    f <- function() {
      model({
        ka <- exp(lka); vm <- exp(lvm); km <- exp(lkm); v <- exp(lv)
        g <- vm * central / (km * v + central)
        gp <- vm * km * v / (km * v + central)^2
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - g
        d/dt(s1d) <- -ka * s1d - ka * depot
        d/dt(s1c) <- ka * s1d - gp * s1c + ka * depot
        d/dt(s2d) <- -ka * s2d
        d/dt(s2c) <- ka * s2d - gp * s2c - g
      })
    }
    .p <- c(lka = log(1.2), lvm = log(40), lkm = log(2), lv = log(25))
    .ev <- et(amt = 300, cmt = "depot") |>
      et(amt = 300, time = 12, cmt = "depot") |>
      et(c(0.5, 2, 8, 12, 16, 24, 48))
    .x <- .rxAdjointExpand(rxode2(f), c("lka", "lvm", "lkm"), slots = FALSE)
    .m <- rxode2(.x$text)
    set.seed(11)
    .cover <- matrix(rnorm(7 * .x$ns), 7, .x$ns)
    invisible(.rxLsodaAdjOpt(blocks = 2L))
    .s <- function() .rxAdjointSeeded(.m, .p, .ev, .cover, .x$np, method = "liblsodaadj", atol = 1e-8,
      rtol = 1e-8, cores = 1)
    .kp(19L, NULL, 0L)
    .full <- .s()
    .b0 <- .rxLsodaAdjOpt()[["blockSteps"]]
    .kp(19L, NULL, 1L)
    .opt <- .s()
    expect_equal(.full$ok, 1L)
    expect_gt(.rxLsodaAdjOpt()[["blockSteps"]] - .b0, 0)
    expect_lt(.relErr(.opt$grad, .full$grad), 1e-12)
  })

  test_that("block backward equals the full backward (pruned S_lq block, blockMap)", {
    # base order: x (3), S_lka (3 rows), S_lq (central, periph): block b, x row i = 3 b + i
    .map <- c(0L, 1L, 2L, 3L, 4L, 5L, 7L, 8L)
    r <- .lsXo(map = .map)
    expect_equal(r$full$ok, 1L)
    expect_gt(r$block, 0)
    expect_lt(.relErr(r$opt$grad, r$full$grad), 1e-12)
    # x-only on the same base
    r0 <- .lsXo(map = .map, zeroS = TRUE)
    expect_gt(r0$xOnly, 0)
    expect_lt(.relErr(r0$opt$grad, r0$full$grad), 1e-12)
    # a map that does not describe the base (S_lq rows moved): the layout check fails, the
    # full backward runs and is the same
    r1 <- .lsXo(map = c(0L, 1L, 2L, 3L, 4L, 5L, 8L, 7L))
    expect_equal(r1$block, 0)
    expect_lt(.relErr(r1$opt$grad, r1$full$grad), 1e-12)
  })

  test_that("block and x-only backward: 1 and 4 threads identical", {
    on.exit({ .kp(19L, NULL, 1L); .rxLsodaAdjOpt(polish = -1L, blocks = -1L, blockMap = integer(0)) }, add = TRUE)
    .x <- .rxAdjointExpand(rxode2(.sensF), .oralCs, slots = FALSE)
    .m <- rxode2(.x$text)
    .nSub <- 4L
    .e <- as.data.frame(.oralEv)
    .ev <- do.call(rbind, lapply(seq_len(.nSub), function(i) cbind(.e, id = i)))
    .pp <- data.frame(id = seq_len(.nSub), t(.oralP))
    .pp$lcl <- .pp$lcl + 0.04 * seq_len(.nSub)
    .nObs <- sum(.e$evid == 0)
    set.seed(8)
    .cover <- lapply(seq_len(.nSub), function(i) {
      cv <- matrix(rnorm(.nObs * .x$ns), .nObs, .x$ns)
      if (i %% 2 == 0) cv[, -(1:3)] <- 0
      cv
    })
    invisible(.rxLsodaAdjOpt(blocks = c(3L, 1L), blockMap = c(0L, 1L, 2L, 3L, 4L, 5L, 7L, 8L)))
    .s <- function(cores) .rxAdjointSeeded(.m, .pp, .ev, .cover, .x$np, method = "liblsodaadj", atol = 1e-8,
      rtol = 1e-8, cores = cores)
    .a <- .s(1L)
    .b <- .s(4L)
    expect_equal(.a$ok, rep(1L, .nSub))
    expect_identical(.b$grad, .a$grad)
    .kp(19L, NULL, 0L)
    expect_lt(.relErr(.s(1L)$grad, .a$grad), 1e-12)
  })

  test_that("split solve: LSODA on the leading block, the trailing states slaved, equal to the unsplit solve", {
    on.exit({ .kp(9L, NULL, 0L); .kp(13L, NULL, 0L); .kp(0L); .kp(17L, NULL, 0L); .rxSetErrNeq(0L)
      .rxLsodaAdjOpt(polish = -1L) }, add = TRUE)
    .lead <- "
      ka <- exp(lka); cl <- exp(lcl); v <- exp(lv)
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central
    "
    .nar <- rxode2(.lead)
    .wid <- rxode2(paste0(.lead, "
      d/dt(z1) <- central / v - 0.3 * z1
      d/dt(z2) <- z1 - cl * z2
    "))
    .p <- c(lka = log(1.2), lcl = log(3.5), lv = log(25))
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 100, time = 12, cmt = "depot") |> et(c(0.5, 2, 8, 12, 16, 24, 48))
    .solve <- function(m) as.data.frame(rxSolve(m, .p, .ev, method = "liblsodaadj", atol = 1e-8, rtol = 1e-8,
      cores = 1, addDosing = FALSE))
    invisible(.rxSetErrNeq(2L))
    .un <- .solve(.wid)
    rxLoad(.wid); rxLoad(.nar)
    .kp(17L, rxModelVars(.wid)$trans, 2L)
    .c0 <- .rxLsodaAdjOpt()
    .sp <- .solve(.wid)
    .c1 <- .rxLsodaAdjOpt()
    expect_gt(.c1[["tailF"]] - .c0[["tailF"]], 0)   # the trailing states ran slaved
    expect_equal(.c1[["tailBad"]] - .c0[["tailBad"]], 0)
    expect_equal(.c1[["tailRedo"]] - .c0[["tailRedo"]], 0)
    # the same steps and orders as the unsplit solve, both with correctors at roundoff
    expect_equal(.sp$depot, .un$depot, tolerance = 1e-9)
    expect_equal(.sp$central, .un$central, tolerance = 1e-9)
    expect_equal(.sp$z1, .un$z1, tolerance = 1e-9)
    expect_equal(.sp$z2, .un$z2, tolerance = 1e-9)
    # the leading block is the narrower model's own solve
    expect_identical(.sp[, c("depot", "central")], .solve(.nar)[, c("depot", "central")])
    # extend replay: the kept solve of the narrower model replays into the wide model's split solve,
    # bitwise the fresh split solve (the leading-state forward-map id of the wide model is the
    # narrow model's id)
    .id <- .rxAdjointFwdId(.nar)
    expect_gt(.id, 0)
    .kp(1L, rxModelVars(.nar)$trans, 1L)
    .kp(10L, rxModelVars(.nar)$trans, .id)
    .kp(15L, rxModelVars(.wid)$trans, .id)
    .kp(16L, rxModelVars(.wid)$trans, 2L)
    .kp(17L, rxModelVars(.wid)$trans, 2L)
    invisible(.solve(.nar))
    invisible(.st())
    .kp(2L)
    .kp(13L, NULL, 1L)
    .rep <- .solve(.wid)
    expect_equal(.st()[c("replayed", "missed", "aborted")], c(replayed = 1, missed = 0, aborted = 0))
    expect_identical(.rep, .sp)
    # verify mode solves fresh and compares the replay with it
    .kp(9L, NULL, 1L)
    expect_identical(.solve(.wid), .sp)
    expect_equal(.st()[c("verEq", "verNe")], c(verEq = 1, verNe = 0))
  })
})
