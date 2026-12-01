rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The seeded scalar adjoint (.rxAdjointSeeded) returns, per subject,
  #   sum_o sum_j cover[o, j] * d(base_j at obs o)/dp
  # from one backward sweep.  It must equal the full-trajectory discrete
  # adjoint (the rx__sens_* columns of the same method) contracted with the
  # same covectors, and the derivative of the objective it differentiates.
  .contract <- function(d, st, cs, cover) {
    vapply(
      cs,
      function(p) {
        sum(vapply(seq_along(st), function(j) sum(cover[, j] * d[[sprintf("rx__sens_%s_BY_%s__", st[j], p)]]), 0))
      },
      numeric(1)
    )
  }
  # seeded gradient, the contracted full-trajectory gradient and the cover
  .seedPair <- function(txt, params, ev, cs, method, ..., seed = 42) {
    .stiff <- .rxAdjointMethodStiff(method)
    .x <- .rxAdjointExpand(txt, cs, stiff = .stiff)
    # the output slots would change the adaptive steps (.rxSetErrNeq)
    .old <- .rxSetErrNeq(.x$ns)
    on.exit(.rxSetErrNeq(.old))
    .traj <- as.data.frame(rxSolve(
      rxode2(.x$text),
      params,
      ev,
      method = method,
      ...,
      returnType = "data.frame",
      addDosing = FALSE
    ))
    set.seed(seed)
    .cover <- matrix(rnorm(nrow(.traj) * .x$ns), nrow(.traj), .x$ns)
    .xs <- .rxAdjointExpand(txt, cs, stiff = .stiff, slots = FALSE)
    expect_false(any(grepl("rx__sens_", .xs$text, fixed = TRUE)))
    .g <- .rxAdjointSeeded(rxode2(.xs$text), params, ev, .cover, .xs$np, method = method, ...)
    expect_equal(.g$ok, 1L)
    expect_equal(.g$nObs, nrow(.traj))
    list(
      got = as.vector(.g$grad),
      traj = unname(.contract(.traj, .x$st, .x$calcSens, .cover)),
      cover = .cover,
      st = .x$st
    )
  }
  # Richardson-extrapolated central differences of the plain model (dop853,
  # tight tolerances; helper-adjoint-fd.R) contracted with the cover
  .fdWant <- function(txt, params, ev, cs, cover, st) {
    .fd <- .adjFd(txt, ev, params, cs)
    vapply(
      cs,
      function(p) {
        sum(vapply(seq_along(st), function(j) sum(cover[, j] * .fd[[sprintf("rx__sens_%s_BY_%s__", st[j], p)]]), 0))
      },
      numeric(1)
    )
  }
  .rel <- function(a, b) max(abs(a - b)) / max(abs(b))

  .oral <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl - lv)*central"
  .pOral <- c(lka = log(1.2), lcl = log(3), lv = log(30))
  .csOral <- c("lka", "lcl", "lv")
  .evOral <- et(amt = 100, cmt = "depot") |>
    et(amt = 50, time = 6, cmt = "depot") |>
    et(c(0.5, 1, 2, 4, 6, 8, 12, 24))

  .lag <- paste(
    .oral,
    "alag(depot) = exp(llag)",
    "f(depot) = 1/(1 + exp(-lf))",
    sep = "\n"
  )
  .pLag <- c(.pOral, llag = log(0.5), lf = 0.5)
  .csLag <- c(.csOral, "llag", "lf")
  .evLag <- et(amt = 100, cmt = "depot") |>
    et(amt = 100, time = 12, cmt = "depot") |>
    et(c(1, 2, 4, 8, 13, 16, 24))

  .inf <- "d/dt(central) = -exp(lcl - lv)*central\nrate(central) = exp(lrate)"
  .pInf <- c(lcl = log(3), lv = log(30), lrate = log(40))
  .csInf <- c("lcl", "lv", "lrate")
  .evInf <- et(amt = 100, cmt = "central", rate = -1) |>
    et(amt = 60, time = 8, cmt = "central", rate = 20) |>
    et(c(0.5, 1, 2, 3, 6, 9, 12, 24))

  .cases <- list(
    oral = list(.oral, .pOral, .evOral, .csOral),
    lag = list(.lag, .pLag, .evLag, .csLag),
    infusion = list(.inf, .pInf, .evInf, .csInf)
  )

  test_that("seeded = contracted full trajectory, and = Richardson differences (dop853s)", {
    for (.n in names(.cases)) {
      .c <- .cases[[.n]]
      .r <- .seedPair(.c[[1]], .c[[2]], .c[[3]], .c[[4]], "dop853s", atol = 1e-12, rtol = 1e-12)
      expect_lt(.rel(.r$got, .r$traj), 1e-10, label = paste(.n, "vs trajectory"))
      .fd <- .fdWant(.c[[1]], .c[[2]], .c[[3]], .c[[4]], .r$cover, .r$st)
      expect_lt(.rel(.r$got, unname(.fd)), 1e-8, label = paste(.n, "vs Richardson"))
    }
  })

  test_that("seeded = contracted full trajectory: fixed-step, Rosenbrock, Radau and composite fills", {
    for (.n in names(.cases)) {
      .c <- .cases[[.n]]
      for (.m in c("rk4s", "dop5s", "ros4s", "radauiia5s", "dop853s+ros4s")) {
        .so <- if (.m %in% c("rk4s", "ros4s", "radauiia5s")) list(hmin = 0.05) else list(atol = 1e-10, rtol = 1e-10)
        .r <- do.call(.seedPair, c(list(.c[[1]], .c[[2]], .c[[3]], .c[[4]], .m), .so))
        expect_lt(.rel(.r$got, .r$traj), 1e-10, label = paste(.n, .m))
      }
    }
  })

  test_that("implicit-RK stages run at t + c_i h: a time-dependent model solves and differentiates as the method", {
    # every stage at the step start would give an O(h) error here (0.03 at h = 0.05)
    .td <- paste(
      "d/dt(depot) = -exp(lka)*depot",
      "d/dt(central) = exp(lka)*depot - exp(lcl - lv)*(1 + 2*exp(-0.5*t))*central + 3*sin(t)",
      sep = "\n"
    )
    .x <- .rxAdjointExpand(.td, .csOral, stiff = .rxAdjointMethodStiff("radauiia5s"))
    .st <- c("depot", "central")
    .ref <- as.data.frame(rxSolve(
      rxode2(.td),
      .pOral,
      .evOral,
      method = "liblsoda",
      atol = 1e-12,
      rtol = 1e-12,
      returnType = "data.frame",
      addDosing = FALSE
    ))
    for (.m in c("radauiia5s", "sdirk43s")) {
      .old <- .rxSetErrNeq(.x$ns)
      .got <- as.data.frame(rxSolve(
        rxode2(.x$text),
        .pOral,
        .evOral,
        method = .m,
        hmin = 0.05,
        returnType = "data.frame",
        addDosing = FALSE
      ))
      .rxSetErrNeq(.old)
      expect_lt(
        .rel(as.matrix(.got[, .st]), as.matrix(.ref[, .st])),
        if (.m == "radauiia5s") 1e-6 else 1e-4,
        label = .m
      )
      .r <- .seedPair(.td, .pOral, .evOral, .csOral, .m, hmin = 0.05)
      expect_lt(.rel(.r$got, .r$traj), 1e-10, label = paste(.m, "vs trajectory"))
      .fd <- .fdWant(.td, .pOral, .evOral, .csOral, .r$cover, .r$st)
      expect_lt(.rel(.r$got, unname(.fd)), if (.m == "radauiia5s") 1e-5 else 1e-3, label = paste(.m, "vs Richardson"))
    }
  })

  test_that("seeded = forward sensitivities (1-cmt oral)", {
    .s <- rxS(rxode2(.oral))
    .rxJacobian(.s, c("depot", "central", .csOral))
    .fwd <- rxode2(paste(c(.oral, .rxSens(.s, .csOral)), collapse = "\n"))
    .d <- as.data.frame(rxSolve(
      .fwd,
      .pOral,
      .evOral,
      method = "dop853",
      atol = 1e-12,
      rtol = 1e-12,
      returnType = "data.frame",
      addDosing = FALSE
    ))
    .r <- .seedPair(.oral, .pOral, .evOral, .csOral, "dop853s", atol = 1e-12, rtol = 1e-12)
    expect_lt(.rel(.r$got, unname(.contract(.d, .r$st, .csOral, .r$cover))), 1e-7)
  })

  test_that("steady state and delay(): seeded = contracted full trajectory", {
    .ev <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 2, 4, 8, 12))
    .r <- .seedPair(.oral, .pOral, .ev, .csOral, "dop853s", atol = 1e-10, rtol = 1e-10)
    expect_lt(.rel(.r$got, .r$traj), 1e-8, label = "ss = 1")
    .ev2 <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |>
      et(amt = 50, time = 24, cmt = "depot", ii = 12, ss = 2) |>
      et(c(1, 2, 4, 8, 12, 24, 25, 30, 36))
    .r <- .seedPair(.oral, .pOral, .ev2, .csOral, "dop853s", atol = 1e-10, rtol = 1e-10)
    expect_lt(.rel(.r$got, .r$traj), 1e-8, label = "ss = 2")
    # a reset, a replace and observations at an event time
    .ev3 <- et(amt = 100, cmt = "depot") |>
      et(time = 6, evid = 3) |>
      et(amt = 80, time = 6, cmt = "depot") |>
      et(amt = 7, time = 10, cmt = "central", evid = 5) |>
      et(c(1, 2, 6, 8, 10, 12, 24))
    for (.m in c("dop853s", "ros4s")) {
      .so <- if (.m == "ros4s") list(hmin = 0.05) else list(atol = 1e-10, rtol = 1e-10)
      .r <- do.call(.seedPair, c(list(.oral, .pOral, .ev3, .csOral, .m), .so))
      expect_lt(.rel(.r$got, .r$traj), 1e-10, label = paste("reset / replace", .m))
    }
    .dde <- "d/dt(central) <- -k * delay(central, tau)"
    .evd <- et(amt = 10, cmt = "central") |> et(seq(0.7, 15, by = 1.7))
    .r <- .seedPair(.dde, c(k = 0.3, tau = 2), .evd, "k", "dop853s", hmax = 0.1)
    expect_lt(.rel(.r$got, .r$traj), 1e-10, label = "delay()")
  })

  test_that("the ss = 1 window-start series does not depend on the cover's scale", {
    .x <- .rxAdjointExpand(.oral, .csOral, slots = FALSE)
    .m <- rxode2(.x$text)
    .ev <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 2, 4, 8, 12))
    set.seed(5)
    .cover <- matrix(rnorm(10), 5, 2)
    .g <- .rxAdjointSeeded(.m, .pOral, .ev, .cover, .x$np, method = "dop853s")
    for (.sc in c(1e-14, 1e10)) {
      .gs <- .rxAdjointSeeded(.m, .pOral, .ev, .sc * .cover, .x$np, method = "dop853s")
      expect_lt(.rel(.gs$grad / .sc, .g$grad), 1e-10, label = paste("scale", .sc))
    }
  })

  test_that("tmy7adj and tmy7sadj take the seeded sweep", {
    for (.m in c("tmy7adj", "tmy7sadj")) {
      .r <- .seedPair(.oral, .pOral, .evOral, .csOral, .m, atol = 1e-10, rtol = 1e-10)
      expect_lt(.rel(.r$got, .r$traj), 1e-10, label = .m)
    }
  })

  test_that("a stiff method refuses a non-stiff expansion", {
    .x <- .rxAdjointExpand(.oral, .csOral, slots = FALSE)
    .m <- rxode2(.x$text)
    expect_error(
      .rxAdjointSeeded(.m, .pOral, .evOral, matrix(1, 8, 2), .x$np, method = "ros4s"),
      "stiff"
    )
    # the engine refuses it too (a caller that bypasses the R check)
    .Call(`_rxode2_rxAdjSeedFixedSet`, rep(1, 16), 0L, .x$np)
    on.exit(.Call(`_rxode2_rxAdjSeedFixedGet`))
    rxSolve(.m, .pOral, .evOral, method = "ros4s", hmin = 0.05)
    .g <- .Call(`_rxode2_rxAdjSeedFixedGet`)
    expect_equal(.g$ok, 0L)
  })

  test_that("a cover of the wrong shape or count is an error", {
    .x <- .rxAdjointExpand(.oral, .csOral, slots = FALSE)
    .m <- rxode2(.x$text)
    expect_error(
      .rxAdjointSeeded(.m, .pOral, .evOral, matrix(1, 2, 8), .x$np, method = "dop853s"),
      "column"
    )
    .ev1 <- as.data.frame(.evOral)
    .ev <- rbind(cbind(.ev1, id = 1L), cbind(.ev1, id = 2L))
    expect_error(
      .rxAdjointSeeded(.m, .pOral, .ev, matrix(1, 8, 2), .x$np, method = "dop853s"),
      "subject"
    )
  })

  test_that("the seeded ss = 1 series does not stop on a fast component", {
    # depot decays ~1e-11 over ii while central keeps half: a cover weighting
    # central 1e-14 against depot must still sum central's whole series
    .p <- c(lka = log(2), lcl = log(1.5), lv = log(30))
    .ev <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(1)
    .cov <- matrix(c(1, 1e-14), 1, 2)
    .x <- .rxAdjointExpand(.oral, .csOral)
    .old <- .rxSetErrNeq(.x$ns)
    on.exit(.rxSetErrNeq(.old))
    .d <- as.data.frame(rxSolve(rxode2(.x$text), .p, .ev, method = "dop853s", returnType = "data.frame"))
    .xs <- .rxAdjointExpand(.oral, .csOral, slots = FALSE)
    .g <- .rxAdjointSeeded(rxode2(.xs$text), .p, .ev, .cov, .xs$np, method = "dop853s")
    .want <- unname(.contract(.d, .x$st, .x$calcSens, .cov))
    # lcl and lv act only through central, 1e-14 of the cover
    expect_lt(.rel(.g$grad[1, 2:3], .want[2:3]), 1e-8)
  })

  test_that("several subjects; a refused cover leaves ok = 0", {
    .x <- .rxAdjointExpand(.oral, .csOral, slots = FALSE)
    .m <- rxode2(.x$text)
    .ev1 <- as.data.frame(.evOral)
    .ev <- rbind(cbind(.ev1, id = 1L), cbind(.ev1, id = 2L))
    .prm <- data.frame(lka = log(c(1.2, 0.8)), lcl = log(c(3, 4)), lv = log(c(30, 20)))
    set.seed(3)
    .cover <- lapply(1:2, function(i) matrix(rnorm(16), 8, 2))
    .g <- .rxAdjointSeeded(.m, .prm, .ev, .cover, .x$np, method = "dop853s")
    expect_equal(.g$ok, c(1L, 1L))
    expect_equal(dim(.g$grad), c(2L, 3L))
    # the callback runs on the solver threads
    .gc <- .rxAdjointSeeded(.m, .prm, .ev, .cover, .x$np, method = "dop853s", cores = 2L)
    expect_equal(.gc$ok, c(1L, 1L))
    expect_equal(.gc$grad, .g$grad, tolerance = 1e-12)
    for (.i in 1:2) {
      .gi <- .rxAdjointSeeded(.m, unlist(.prm[.i, ]), .evOral, .cover[[.i]], .x$np, method = "dop853s")
      expect_equal(.g$grad[.i, ], .gi$grad[1, ], tolerance = 1e-12)
    }
    # a cover with the wrong number of rows: subject 2 refused, subject 1 kept
    .bad <- list(.cover[[1]], .cover[[2]][1:7, ])
    .gb <- .rxAdjointSeeded(.m, .prm, .ev, .bad, .x$np, method = "dop853s")
    expect_equal(.gb$ok, c(1L, 0L))
    expect_equal(.gb$nObs, c(8L, 8L))
    expect_equal(.gb$grad[1, ], .g$grad[1, ])
    # the wrong np refuses every subject
    .gn <- .rxAdjointSeeded(.m, .prm, .ev, .cover, 2L, method = "dop853s")
    expect_equal(.gn$ok, c(0L, 0L))
  })

  test_that("the seeded adjoint and layout entries are pointer-table slots 118-120", {
    .n <- names(.rxode2ptrs())
    expect_identical(length(.n), 121L)
    expect_identical(.n[119:121], c("rxode2AdjSeedSet", "rxode2AdjLayout", "rxode2AdjLayoutSwap"))
  })

  test_that("liblsodaadj does not take a slot-less expansion", {
    .x <- .rxAdjointExpand(.oral, .csOral, slots = FALSE)
    expect_error(rxSolve(rxode2(.x$text), .pOral, .evOral, method = "liblsodaadj"))
  })

  test_that("solves without a seed are unchanged", {
    .x <- .rxAdjointExpand(.oral, .csOral)
    .m <- rxode2(.x$text)
    .solve <- function(m, method) {
      as.data.frame(rxSolve(m, .pOral, .evOral, method = method, returnType = "data.frame"))
    }
    .a <- .solve(.m, "dop853s")
    .b <- .solve(rxode2(.oral), "dop853s")
    .xs <- .rxAdjointExpand(.oral, .csOral, slots = FALSE)
    .ms <- rxode2(.xs$text)
    .g <- .rxAdjointSeeded(.ms, .pOral, .evOral, matrix(1, 8, 2), .xs$np, method = "dop853s")
    expect_equal(.g$ok, 1L)
    expect_identical(.solve(.m, "dop853s"), .a)
    expect_identical(.solve(rxode2(.oral), "dop853s"), .b)
    # a slot-less expansion without a seed solves forward only (the plain steps)
    .c <- .solve(.ms, "dop853s")
    expect_equal(.c$central, .b$central, tolerance = 1e-12)
    expect_false(any(startsWith(names(.c), "rx__sens_")))
  })
})
