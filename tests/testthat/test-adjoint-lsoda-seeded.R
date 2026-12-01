rxTest({
  # liblsodaadj with the polished corrector (default) is the exact discrete adjoint of
  # the computed liblsoda solution: equal to central differences of the computed
  # objective at the frozen step schedule (.rxLsodaAdjOpt(sched = 2)), to the replay's
  # forward sensitivities, and its seeded sweep equals the contracted slot trajectory.
  # sum_o cover[o, ] . d(base state at o)/dp for p in cs, from the rx__sens_ columns of d
  .adjSlot <- function(d, st, cs, cover) {
    vapply(
      cs,
      function(p) {
        sum(vapply(seq_along(st), function(j) sum(cover[, j] * d[[paste0("rx__sens_", st[j], "_BY_", p, "__")]]), 0))
      },
      0
    )
  }
  # Richardson central differences of J along each parameter of cs
  .adjCd <- function(J, p, cs = names(p), h = 5e-4) {
    vapply(
      cs,
      function(k) {
        .d <- function(h) {
          .pp <- p
          .pp[[k]] <- .pp[[k]] + h
          .jp <- J(.pp)
          .pp[[k]] <- p[[k]] - h
          (.jp - J(.pp)) / (2 * h)
        }
        (4 * .d(h) - .d(2 * h)) / 3
      },
      0
    )
  }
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
      ev = et(amt = 100, cmt = "depot") |> et(amt = 100, time = 12, cmt = "depot") |> et(c(0.5, 2, 8, 12, 16, 24, 48))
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
      ev = et(amt = 300, cmt = "depot") |> et(amt = 300, time = 12, cmt = "depot") |> et(c(0.5, 2, 8, 12, 16, 24, 48))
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
      ev = et(amt = 300, cmt = "depot") |> et(amt = 300, time = 12, cmt = "depot") |> et(c(0.5, 2, 8, 12, 16, 24, 48))
    )
  )
  .lsCheck <- function(M, stiffCase = FALSE, blocks = -1L) {
    on.exit(.rxLsodaAdjOpt(polish = -1L, sched = 0L, check = 0L, blocks = -1L), add = TRUE)
    invisible(.rxLsodaAdjOpt(blocks = blocks))
    .x <- .rxAdjointExpand(rxode2(M$f), M$cs)
    .m <- rxode2(.x$text)
    .solve <- function(p) {
      as.data.frame(rxSolve(
        .m,
        p,
        M$ev,
        method = "liblsodaadj",
        atol = 1e-6,
        rtol = 1e-6,
        cores = 1,
        addDosing = FALSE
      ))
    }
    invisible(.rxLsodaAdjOpt(check = 1L, sched = 1L))
    .a <- .solve(M$p)
    .st <- .rxLsodaAdjOpt(check = 0L, sched = 0L)
    expect_equal(unname(.st["polishBad"]), 0)
    expect_lt(.st[["checkPrimal"]], 1e-12) # computed solution == solved corrector map
    expect_lt(.st[["checkSens"]], 1e-10) # adjoint == the replay's forward sensitivities
    if (stiffCase) {
      expect_gt(.st[["methodSwitches"]], 0)
    }
    .g <- .lsSeed(.m, .x, M, .a, 7)
    # central differences of the computed objective at the frozen schedule
    .adjLsCd(.solve, .x$st, .g$cover, M$p, M$cs, .g$grad, 1e-8)
  }
  # seeded gradient == the replay's slots (tol); with k, K sets over one forward solve
  # seeded gradient == the replay's slots (tol)
  .lsSeed <- function(m, x, M, a, seed, tol = 1e-11) {
    set.seed(seed)
    .cover <- matrix(rnorm(nrow(a) * x$ns), nrow(a), x$ns)
    .g <- .rxAdjointSeeded(m, M$p, M$ev, .cover, x$np, method = "liblsodaadj", atol = 1e-6, rtol = 1e-6, cores = 1)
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
      .o <- as.data.frame(rxSolve(
        .m,
        M$p,
        M$ev,
        method = "liblsoda",
        atol = 1e-6,
        rtol = 1e-6,
        cores = 1,
        addDosing = FALSE
      ))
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
    .a <- suppressWarnings(as.data.frame(rxSolve(
      .m,
      M$p,
      M$ev,
      method = "liblsodaadj",
      istateReset = FALSE,
      cores = 1,
      addDosing = FALSE
    )))
    expect_true(all(is.nan(.a$rx__sens_central_BY_lcl__)))
  })

  # the seeded gradient of several subjects: 1 and 4 threads are identical, on the three
  # models of the exactness check (two-compartment oral with doses, stiff, Michaelis-Menten)
  .lsThreads <- function(M) {
    on.exit(.rxLsodaAdjOpt(polish = -1L, blocks = -1L), add = TRUE)
    .x <- .rxAdjointExpand(rxode2(M$f), M$cs, slots = FALSE)
    .m <- rxode2(.x$text)
    .nSub <- 4L
    .ev <- do.call(
      rbind,
      lapply(seq_len(.nSub), function(i) {
        .e <- as.data.frame(M$ev)
        .e$id <- i
        .e
      })
    )
    .p <- data.frame(id = seq_len(.nSub), t(vapply(seq_len(.nSub), function(i) M$p * (1 + 0.02 * i * sign(M$p)), M$p)))
    .nObs <- sum(M$ev$evid == 0)
    set.seed(9)
    .cover <- lapply(seq_len(.nSub), function(i) matrix(rnorm(.nObs * .x$ns), .nObs, .x$ns))
    .s <- function(cores) {
      .rxAdjointSeeded(.m, .p, .ev, .cover, .x$np, method = "liblsodaadj", atol = 1e-6, rtol = 1e-6, cores = cores)
    }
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
  # Pair mode of the liblsodaadj seeded sweep: per step h w' F''[W_a, W_b] (w the P^-T
  # solution) plus h0 lam2' F''[W_a, W_b] per segment start.  Base z = (x, S_eta), x first,
  # S_a the slice tangent along eta_a.  With a cover C on x, pair (a, b) is the derivative in
  # eta_b of sum_o C_o . S_a(t_o), checked by Richardson central differences of the computed
  # solution on the frozen step schedule (.rxLsodaAdjOpt(sched = 2)).
  .lsPairModel <- function(txt, st, etas, thetas, prm, ev, nObs, hess = FALSE, h = 5e-4) {
    .m0 <- rxode2(txt)
    .s <- rxS(.m0)
    .rxJacobian(.s, c(st, etas))
    .z <- gsub(
      "rx__sens_([A-Za-z0-9]+)_BY_([A-Za-z0-9]+)__",
      "s_\\1_\\2",
      paste(c(txt, .rxSens(.s, etas)), collapse = "\n")
    )
    .x <- .rxAdjointExpand(
      rxModelVars(.z),
      c(etas, thetas),
      slots = FALSE,
      vjp = TRUE,
      hvp = etas,
      hess = if (hess) length(st) else FALSE
    )
    .m <- rxode2(.x$text)
    .ms <- rxModelVars(.m)$state
    .tan <- matrix(-1L, length(etas), .x$ns)
    for (a in seq_along(etas)) {
      for (c in seq_along(st)) {
        .tan[a, c] <- match(paste0("s_", st[c], "_", etas[a]), .ms) - 1L
      }
    }
    set.seed(7)
    .cC <- matrix(0, nObs, .x$ns)
    .cC[, seq_along(st)] <- rnorm(nObs * length(st))
    list(
      x = .x,
      m = .m,
      v = .rxAdjointVjpModel(.m, .x$vjpText),
      ms = .ms,
      tan = .tan,
      st = st,
      etas = etas,
      txt = txt,
      thetas = thetas,
      h = h,
      prm = prm,
      ev = ev,
      cC = .cC,
      cA = matrix(rnorm(nObs * .x$ns), nObs, .x$ns),
      pairs = list(tan = .tan, par = seq_along(etas) - 1L, hess = hess)
    )
  }
  .lsPairSeeded <- function(M, cover, method = "liblsodaadj", tol = 1e-6, ...) {
    .rxAdjointSeeded(
      M$m,
      M$prm,
      M$ev,
      cover,
      M$x$np,
      method = method,
      atol = tol,
      rtol = tol,
      cores = 1,
      vjp = M$v,
      ...
    )
  }
  # Richardson central differences in eta_b of sum_o C_o . S_a(t_o), pairs in the engine's
  # order (a <= b, row-major), on the frozen schedule of the nominal solve; the stats of
  # the nominal solve (polish / method switches) are returned with them
  .lsPairWant <- function(M, tol = 1e-6) {
    on.exit(.rxLsodaAdjOpt(sched = 0L, check = 0L), add = TRUE)
    .solve <- function(p) {
      as.data.frame(rxSolve(M$m, p, M$ev, method = "liblsodaadj", atol = tol, rtol = tol, cores = 1, addDosing = FALSE))
    }
    invisible(.rxLsodaAdjOpt(sched = 1L, check = 1L))
    invisible(.solve(M$prm))
    .st <- .rxLsodaAdjOpt(check = 0L)
    invisible(.rxLsodaAdjOpt(sched = 2L))
    .nD <- length(M$etas)
    .ga <- function(p, a) {
      .d <- .solve(p)
      sum(vapply(seq_along(M$st), function(c) sum(M$cC[, c] * .d[[M$ms[M$tan[a, c] + 1L]]]), 0))
    }
    .fd <- function(a, b, h) {
      .pp <- M$prm
      .pm <- M$prm
      .pp[M$etas[b]] <- .pp[M$etas[b]] + h
      .pm[M$etas[b]] <- .pm[M$etas[b]] - h
      (.ga(.pp, a) - .ga(.pm, a)) / (2 * h)
    }
    .fr <- function(a, b) (4 * .fd(a, b, M$h) - .fd(a, b, 2 * M$h)) / 3
    .w <- unlist(lapply(seq_len(.nD), function(a) vapply(a:.nD, function(b) .fr(a, b), 0)))
    .r <- .rxLsodaAdjOpt(sched = 0L)
    expect_equal(unname(.r["replayBad"]), 0)
    list(want = .w, st = .st)
  }
  .relM <- function(a, b) max(abs(a - b)) / max(abs(b))
  .lsPairCase <- function(M) {
    .w <- .lsPairWant(M)
    expect_equal(unname(.w$st["polishBad"]), 0)
    # x-only cover: the pairs are the derivative of the computed tangent objective
    .r <- .lsPairSeeded(M, M$cC, pairs = M$pairs)
    expect_equal(.r$ok, 1L)
    expect_equal(dim(.r$pair), c(1L, length(.w$want)))
    expect_lt(.relM(as.vector(.r$pair), .w$want), 1e-8)
    message("liblsodaadj pairs vs frozen replay: ", format(.relM(as.vector(.r$pair), .w$want), digits = 3))
    # pairs do not change the gradient
    expect_identical(as.vector(.r$grad), as.vector(.lsPairSeeded(M, M$cC)$grad))
    expect_null(.lsPairSeeded(M, M$cC)$pair)
    # the scalar-Hessian companion: the same pairs
    .Mh <- .lsPairModel(M$txt, M$st, M$etas, M$thetas, M$prm, M$ev, nrow(M$cC), hess = TRUE, h = M$h)
    .rh <- .lsPairSeeded(.Mh, M$cC, pairs = .Mh$pairs)
    expect_lt(.relM(as.vector(.rh$pair), as.vector(.r$pair)), 1e-11)
    # K-set passes over one forward solve: the pair set equals the single-set pairs, the
    # other set its own gradient
    .k <- .lsPairSeeded(M, NULL, passes = list(list(M$cC, M$cA)), pairs = c(M$pairs, list(set = c(0L, 0L))))
    expect_equal(.k$ok, 1L)
    expect_identical(as.vector(.k$pair), as.vector(.r$pair))
    expect_identical(as.vector(.k$grad[[1]][[1]]), as.vector(.r$grad))
    expect_identical(as.vector(.k$grad[[1]][[2]]), as.vector(.lsPairSeeded(M, M$cA)$grad))
    .k2 <- .lsPairSeeded(M, NULL, passes = list(list(M$cA, M$cC)), pairs = c(M$pairs, list(set = c(0L, 1L))))
    expect_identical(as.vector(.k2$pair), as.vector(.r$pair))
    # a cover on every state (pairs of the full objective): finite, and the same with the
    # scalar Hessian
    .ra <- .lsPairSeeded(M, M$cA, pairs = M$pairs)
    expect_true(all(is.finite(.ra$pair)))
    expect_lt(.relM(as.vector(.lsPairSeeded(.Mh, M$cA, pairs = .Mh$pairs)$pair), as.vector(.ra$pair)), 1e-11)
    # the dop853s pairs (another discretization of the same derivative), tight tolerance (the
    # explicit method is the slower to converge on the stiff model)
    .rt <- .lsPairSeeded(M, M$cA, tol = 1e-13, pairs = M$pairs)
    .rd <- .lsPairSeeded(M, M$cA, tol = 1e-13, method = "dop853s", pairs = M$pairs)
    expect_equal(.rt$ok, 1L)
    expect_lt(.relM(as.vector(.rt$pair), as.vector(.rd$pair)), 1e-6)
    expect_lt(.relM(as.vector(.rt$grad), as.vector(.rd$grad)), 1e-6)
    invisible(.r)
  }
  .lsPairThreads <- function(M) {
    .nSub <- 4L
    .ev <- do.call(
      rbind,
      lapply(seq_len(.nSub), function(i) {
        .e <- as.data.frame(M$ev)
        .e$id <- i
        .e
      })
    )
    .p <- data.frame(
      id = seq_len(.nSub),
      t(vapply(seq_len(.nSub), function(i) M$prm * (1 + 0.02 * i * sign(M$prm)), M$prm))
    )
    set.seed(9)
    .cover <- lapply(seq_len(.nSub), function(i) matrix(rnorm(nrow(M$cC) * M$x$ns), nrow(M$cC), M$x$ns))
    .s <- function(cores) {
      .rxAdjointSeeded(
        M$m,
        .p,
        .ev,
        .cover,
        M$x$np,
        method = "liblsodaadj",
        atol = 1e-6,
        rtol = 1e-6,
        cores = cores,
        vjp = M$v,
        pairs = M$pairs
      )
    }
    .a <- .s(1L)
    .b <- .s(4L)
    expect_equal(.a$ok, rep(1L, .nSub))
    expect_true(all(is.finite(.a$pair)))
    expect_equal(dim(.a$pair)[1], .nSub)
    expect_identical(.b$pair, .a$pair)
    expect_identical(.b$grad, .a$grad)
  }
  .mkOral2 <- function() {
    .lsPairModel(
      paste(
        "param(tka, tcl, tv, tq, tvp, etacl, etav)",
        "d/dt(depot) = -exp(tka)*depot",
        "d/dt(central) = exp(tka)*depot - exp(tcl+etacl-tv-etav)*central - exp(tq-tv-etav)*central + exp(tq-tvp)*periph",
        "d/dt(periph) = exp(tq-tv-etav)*central - exp(tq-tvp)*periph",
        sep = "\n"
      ),
      c("depot", "central", "periph"),
      c("etacl", "etav"),
      c("tka", "tcl"),
      c(tka = 0.3, tcl = 1.2, tv = 3.2, tq = 1.4, tvp = 4.1, etacl = 0.1, etav = -0.05),
      et(amt = 320, cmt = "depot") |> et(amt = 200, time = 6, cmt = "depot") |> et(c(0.5, 1, 2, 4, 6, 8, 12, 24)),
      8L
    )
  }
  .mkStiff <- function() {
    .lsPairModel(
      paste(
        "param(tka, tcl, tv, tkf, etacl, etakf)",
        "d/dt(depot) = -exp(tka)*depot",
        "d/dt(central) = exp(tka)*depot - exp(tcl+etacl-tv)*central - exp(tkf)*(central/exp(tv) - fast)*exp(tv)",
        "d/dt(fast) = exp(tkf+etakf)*(central/exp(tv) - fast)",
        sep = "\n"
      ),
      c("depot", "central", "fast"),
      c("etacl", "etakf"),
      c("tka"),
      c(tka = log(1.2), tcl = log(3.5), tv = log(25), tkf = log(2000), etacl = 0.1, etakf = 0.05),
      et(amt = 100, cmt = "depot") |> et(c(1, 4, 12, 24, 48, 96)),
      6L,
      h = 5e-3
    ) # (the stiff replay's differences need a larger step)
  }
  .mkMm <- function() {
    .lsPairModel(
      paste(
        "param(tka, tvm, tkm, tk12, tk21, etavm, etakm)",
        "d/dt(depot) = -exp(tka)*depot",
        "d/dt(center) = exp(tka)*depot - exp(tvm+etavm)*center/(exp(tkm+etakm)+center) - exp(tk12)*center + exp(tk21)*periph",
        "d/dt(periph) = exp(tk12)*center - exp(tk21)*periph",
        sep = "\n"
      ),
      c("depot", "center", "periph"),
      c("etavm", "etakm"),
      c("tka", "tvm"),
      c(tka = 0.3, tvm = 2.5, tkm = 1, tk12 = log(60), tk21 = log(30), etavm = 0.1, etakm = -0.2),
      et(amt = 100, cmt = "depot") |> et(amt = 50, cmt = "depot", time = 6) |> et(c(0.5, 1, 2, 4, 6, 8, 12, 24)),
      8L
    )
  }
  # the three models of the exactness check: two-compartment oral with doses, stiff, Michaelis-Menten
  for (.mod in list(
    list("two-compartment oral with doses", .mkOral2),
    list("stiff", .mkStiff),
    list("Michaelis-Menten", .mkMm)
  )) {
    local({
      .nm <- .mod[[1]]
      .mk <- .mod[[2]]
      test_that(paste("liblsodaadj pairs and K sets:", .nm), {
        skip_if_not_installed("symengine")
        M <- .mk()
        .lsPairCase(M)
      })
      test_that(paste("liblsodaadj pairs: 1 and 4 threads identical,", .nm), {
        skip_if_not_installed("symengine")
        .lsPairThreads(.mk())
      })
    })
  }
})
