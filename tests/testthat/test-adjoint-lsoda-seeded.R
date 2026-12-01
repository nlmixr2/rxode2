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
    .solve <- function(p) {
      as.data.frame(
        rxSolve(.m, p, M$ev, method = "liblsodaadj", atol = 1e-6, rtol = 1e-6, cores = 1, addDosing = FALSE)
      )
    }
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
      .o <- as.data.frame(
        rxSolve(.m, M$p, M$ev, method = "liblsoda", atol = 1e-6, rtol = 1e-6, cores = 1, addDosing = FALSE)
      )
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

  # a locf / nocb covariate stepping at the records, in d/dt, no doses: the forward reads it
  # inside each lsoda call's interval (the adjoint covariate step scope), as plain liblsoda
  # does, and the backward reads it in each recorded step's interval: forward bitwise
  # liblsoda's, gradient exact
  test_that("liblsodaadj with a step covariate in d/dt: forward is liblsoda's, gradient exact", {
    on.exit(.rxLsodaAdjOpt(polish = -1L, sched = 0L), add = TRUE)
    .f <- function() {
      model({
        k <- exp(lk); b <- exp(lb)
        d/dt(x) <- -k * x + b * wt
      })
    }
    .p <- c(lk = log(0.3), lb = 0)
    .d <- data.frame(id = 1, time = 0:6, evid = 0, amt = 0, wt = c(1, 5, 1, 5, 1, 5, 1))
    # the plain model: without the scope the last record read the next interval's value
    .m0 <- rxode2({
      d/dt(x) <- -k * x + wt
    })
    invisible(.rxLsodaAdjOpt(polish = 1L))
    for (.ci in c("locf", "nocb")) {
      .s0 <- function(meth) {
        rxSolve(.m0, c(k = 0.3), .d, method = meth, inits = c(x = 1), cores = 1, covsInterpolation = .ci)$x
      }
      expect_identical(.s0("liblsodaadj"), .s0("liblsoda"))
    }
    invisible(.rxLsodaAdjOpt(polish = -1L))
    .x <- .rxAdjointExpand(rxode2(.f), names(.p))
    .m <- rxode2(.x$text)
    for (.ci in c("locf", "nocb")) {
      .solve <- function(p) {
        as.data.frame(
          rxSolve(.m, p, .d, method = "liblsodaadj", inits = c(x = 1), cores = 1, covsInterpolation = .ci)
        )
      }
      invisible(.rxLsodaAdjOpt(sched = 1L))
      .a <- .solve(.p)
      invisible(.rxLsodaAdjOpt(sched = 0L))
      set.seed(7)
      .cover <- matrix(rnorm(nrow(.a) * .x$ns), nrow(.a), .x$ns)
      .g <- .rxAdjointSeeded(
        .m,
        .p,
        .d,
        .cover,
        .x$np,
        method = "liblsodaadj",
        inits = c(x = 1),
        cores = 1,
        covsInterpolation = .ci
      )
      expect_equal(.g$ok, 1L)
      expect_equal(as.vector(.g$grad), unname(.adjSlot(.a, .x$st, names(.p), .cover)), tolerance = 1e-10)
      .adjLsCd(.solve, .x$st, .cover, .p, names(.p), .g$grad, 1e-8, 5e-4)
    }
  })

  test_that("liblsodaadj refuses istateReset = FALSE", {
    M <- .lsMods$oral2
    .x <- .rxAdjointExpand(rxode2(M$f), M$cs)
    .m <- rxode2(.x$text)
    .a <- suppressWarnings(
      rxSolve(.m, M$p, M$ev, method = "liblsodaadj", istateReset = FALSE, cores = 1, addDosing = FALSE)
    )
    .a <- as.data.frame(.a)
    expect_true(all(is.nan(.a$rx__sens_central_BY_lcl__)))
  })

  # the seeded gradient of several subjects: 1 and 4 threads are identical, on the three
  # models of the exactness check (two-compartment oral with doses, stiff, Michaelis-Menten)
  .lsThreads <- function(M) {
    on.exit(.rxLsodaAdjOpt(polish = -1L, blocks = -1L), add = TRUE)
    .x <- .rxAdjointExpand(rxode2(M$f), M$cs, slots = FALSE)
    .m <- rxode2(.x$text)
    .nSub <- 4L
    .ev <- lapply(seq_len(.nSub), function(i) {
      .e <- as.data.frame(M$ev)
      .e$id <- i
      .e
    })
    .ev <- do.call(rbind, .ev)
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
