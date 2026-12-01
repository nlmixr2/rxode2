rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Model on z = (x, S): x = (depot, center) and its slice tangents s_<state>_<l> along
  # etacl (l = 1) and etav (l = 2) as base states.  With a cover on x only, the pair
  # quadrature (a, b) is the second derivative sum_o C_o . d2 x(t_o) / deta_a deta_b,
  # i.e. the derivative in eta_b of sum_o C_o . S_a(t_o).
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
  .eta <- c("etacl", "etav")
  .cs <- c(.eta, "tka")
  .prm <- c(tka = 0.3, tcl = 1, tv = 3, etacl = 0.1, etav = -0.05)
  .ev <- et(amt = 320, cmt = "depot") |>
    et(amt = 100, cmt = "depot", time = 6) |>
    et(c(0.5, 1, 2, 4, 6, 8, 12, 24))
  .nObs <- 8L
  .so <- list(method = "dop853s", atol = 1e-12, rtol = 1e-12)
  .x0 <- c("depot", "center")
  # expansion, its companion, the slice directions' tangent indices
  .build <- function(hess = FALSE, jac = FALSE, outputs = character(0), txt = .txt) {
    .x <- .rxAdjointExpand(txt, .cs, slots = FALSE, vjp = TRUE, jac = jac, hvp = .eta, hess = hess, outputs = outputs)
    .m <- rxode2(.x$text)
    .tan <- matrix(-1L, 2L, .x$ns)
    for (l in 1:2) {
      for (c in 1:2) {
        .tan[l, c] <- match(sprintf("s_%s_%d", .x0[c], l), .x$st) - 1L
      }
    }
    list(
      x = .x,
      m = .m,
      v = .rxAdjointVjpModel(.m, .x$vjpText),
      tan = .tan,
      px = if (!is.null(.x$pairXText)) .rxAdjointVjpModel(.m, .x$pairXText)
    )
  }
  set.seed(3)
  .cC <- cbind(matrix(rnorm(2 * .nObs), .nObs, 2), matrix(0, .nObs, 4))
  .cA <- matrix(rnorm(6 * .nObs), .nObs, 6)
  .pairs <- function(B, hess = FALSE) list(tan = B$tan, par = 0:1, hess = hess)
  .seeded <- function(B, cover, ...) {
    do.call(.rxAdjointSeeded, c(list(B$m, .prm, .ev, cover, B$x$np, vjp = B$v, ...), .so))
  }
  .rel <- function(a, b) max(abs(a - b)) / max(abs(b))

  # Richardson central differences (helper-adjoint-fd.R) of the slice tangents
  .fd <- .adjFd(.txt, .ev, .prm, .eta)
  .pairWant <- vapply(
    list(c(1, 1), c(1, 2), c(2, 2)),
    function(ab) {
      sum(vapply(
        1:2,
        function(c) {
          sum(.cC[, c] * .fd[[sprintf("rx__sens_s_%s_%d_BY_%s__", .x0[c], ab[1], .eta[ab[2]])]])
        },
        0
      ))
    },
    0
  )

  test_that("pair quadratures match finite differences of the slice tangents", {
    skip_if_not_installed("symengine")
    B <- .build()
    expect_false(B$x$jac)
    expect_equal(B$x$nh, 2L)
    .r <- .seeded(B, .cC, pairs = .pairs(B))
    expect_equal(.r$ok, 1L)
    expect_gt(.r$vjpUsed, 0L)
    expect_equal(dim(.r$pair), c(1L, 3L))
    expect_lt(.rel(as.vector(.r$pair), .pairWant), 1e-7)
    # the scalar-Hessian companion: one call per stage, the same pairs
    Bh <- .build(hess = TRUE)
    .rh <- .seeded(Bh, .cC, pairs = .pairs(Bh, TRUE))
    expect_lt(.rel(as.vector(.rh$pair), as.vector(.r$pair)), 1e-12)
    # the x-only pair companion (Hessian over the leading 2 states) for the x-only cover
    Bx <- .build(hess = 2L)
    expect_false(is.null(Bx$x$pairXText))
    .rx <- .seeded(Bx, .cC, pairs = .pairs(Bx, TRUE), vjpPairX = Bx$px)
    expect_lt(.rel(as.vector(.rx$pair), as.vector(.r$pair)), 1e-12)
    expect_equal(as.vector(.rx$grad), as.vector(.r$grad), tolerance = 1e-12)
    # a cover on every state: no x-only stages, the full companion's Hessian (finite)
    .ra <- .seeded(Bx, .cA, pairs = .pairs(Bx, TRUE), vjpPairX = Bx$px)
    .rb <- .seeded(Bh, .cA, pairs = .pairs(Bh, TRUE))
    expect_true(all(is.finite(.ra$pair)))
    expect_lt(.rel(as.vector(.ra$pair), as.vector(.rb$pair)), 1e-12)
  })

  test_that("the companion's reverse stages give the dense seeded gradient and its finite differences", {
    skip_if_not_installed("symengine")
    .xd <- .rxAdjointExpand(.txt, .cs, slots = FALSE)
    .gd <- do.call(.rxAdjointSeeded, c(list(rxode2(.xd$text), .prm, .ev, .cA, .xd$np), .so))
    B <- .build()
    .gv <- .seeded(B, .cA)
    expect_equal(.gv$ok, 1L)
    expect_lt(.rel(as.vector(.gv$grad), as.vector(.gd$grad)), 1e-12)
    # with the dense lhs present the companion serves the stages too
    Bj <- .build(jac = TRUE)
    expect_true(Bj$x$jac)
    .gj <- .seeded(Bj, .cA)
    expect_lt(.rel(as.vector(.gj$grad), as.vector(.gd$grad)), 1e-12)
    .fdAll <- .adjFd(.txt, .ev, .prm, .cs)
    .st <- B$x$st
    .want <- vapply(
      .cs,
      function(p) {
        sum(vapply(seq_along(.st), function(j) sum(.cA[, j] * .fdAll[[sprintf("rx__sens_%s_BY_%s__", .st[j], p)]]), 0))
      },
      0
    )
    expect_lt(.rel(as.vector(.gv$grad), unname(.want)), 1e-8)
    # a lag and bioavailability on the dose (not on a direction): the companion path
    # with the event jumps
    .txtL <- paste(.txt, "alag(depot) = exp(tka - 1)", "f(depot) = 1/(1 + exp(-tv))", sep = "\n")
    BL <- .build(txt = .txtL)
    .xL <- .rxAdjointExpand(.txtL, .cs, slots = FALSE)
    .gL <- do.call(.rxAdjointSeeded, c(list(rxode2(.xL$text), .prm, .ev, .cA, .xL$np), .so))
    .gLv <- do.call(.rxAdjointSeeded, c(list(BL$m, .prm, .ev, .cA, BL$x$np, vjp = BL$v), .so))
    expect_lt(.rel(as.vector(.gLv$grad), as.vector(.gL$grad)), 1e-11)
    # without the companion the slot-less, Jacobian-less expansion is refused
    .gn <- do.call(.rxAdjointSeeded, c(list(B$m, .prm, .ev, .cA, B$x$np), .so))
    expect_equal(.gn$ok, 0L)
  })

  test_that("an expansion without the dense lhs runs only on the explicit rk4s fills", {
    skip_if_not_installed("symengine")
    B <- .build()
    for (.m in c("liblsodaadj", "ros4s", "radauiia5s")) {
      expect_error(rxSolve(B$m, .prm, .ev, method = .m), "cannot solve")
    }
    expect_error(rxSolve(B$m, .prm, .ev, method = "dop853s+ros4s"), "cannot solve")
    .p <- as.data.frame(rxSolve(B$m, .prm, .ev, method = "dop853s", atol = 1e-10, rtol = 1e-10))
    .q <- as.data.frame(rxSolve(rxode2(.txt), .prm, .ev, method = "dop853s", atol = 1e-10, rtol = 1e-10))
    expect_equal(.p$center, .q$center, tolerance = 1e-12)
  })

  test_that("K-set passes: one forward solve, the sets equal their own seeded solves", {
    skip_if_not_installed("symengine")
    B <- .build(hess = 2L)
    .ref <- .seeded(B, .cC, pairs = .pairs(B, TRUE), vjpPairX = B$px)
    .refA <- .seeded(B, .cA)
    .k <- .seeded(
      B,
      NULL,
      passes = list(list(.cC, .cA), list(.cA)),
      pairs = c(.pairs(B, TRUE), list(set = c(0L, 0L))),
      vjpPairX = B$px
    )
    expect_equal(.k$ok, 1L)
    expect_length(.k$grad, 2L)
    expect_identical(as.vector(.k$grad[[1]][[1]]), as.vector(.ref$grad))
    expect_identical(as.vector(.k$grad[[1]][[2]]), as.vector(.refA$grad))
    expect_identical(as.vector(.k$grad[[2]][[1]]), as.vector(.refA$grad))
    expect_identical(as.vector(.k$pair), as.vector(.ref$pair))
    # the pairs on the second set of the first pass
    .k2 <- .seeded(
      B,
      NULL,
      passes = list(list(.cA, .cC)),
      pairs = c(.pairs(B, TRUE), list(set = c(0L, 1L))),
      vjpPairX = B$px
    )
    expect_identical(as.vector(.k2$pair), as.vector(.ref$pair))
    # the sets without pairs through the VJP-only companion
    .vl <- .rxAdjointVjpModel(B$m, .rxAdjointExpand(.txt, .cs, slots = FALSE, vjp = TRUE, jac = FALSE)$vjpText)
    .kl <- .seeded(
      B,
      NULL,
      passes = list(list(.cC, .cA)),
      pairs = c(.pairs(B, TRUE), list(set = c(0L, 0L))),
      vjpPairX = B$px,
      vjpLean = .vl
    )
    expect_identical(as.vector(.kl$pair), as.vector(.ref$pair))
    expect_lt(.rel(as.vector(.kl$grad[[1]][[2]]), as.vector(.refA$grad)), 1e-12)
  })

  test_that("output terms: directional derivatives and second derivatives at the observations", {
    skip_if_not_installed("symengine")
    .outs <- c(cp = "center/exp(tv+etav)", lc = "log(center)*exp(etacl)")
    B <- .build(hess = TRUE, outputs = .outs)
    expect_equal(B$x$nOut, 2L)
    set.seed(11)
    .seedO <- matrix(rnorm(2 * .nObs), .nObs, 2)
    .r <- .seeded(B, .cC, pairs = c(.pairs(B, TRUE), list(outSeed = .seedO)))
    expect_equal(dim(.r$pairOut), c(1L, 3L))
    expect_equal(dim(.r$pairJdot[[1]]), c(.nObs, 4L))
    # reference: the outputs as R functions of (center, etacl, etav) at the observed states,
    # along W_a = (S_a, e_a), by central differences
    .d <- as.data.frame(do.call(rxSolve, c(list(B$m, .prm, .ev, returnType = "data.frame", addDosing = FALSE), .so)))
    .G <- list(
      function(ce, e1, e2) ce / exp(.prm[["tv"]] + e2),
      function(ce, e1, e2) log(ce) * exp(e1)
    )
    .w <- function(o, a) c(.d[[sprintf("s_center_%d", a)]][o], a == 1, a == 2)
    .gAt <- function(k, o, v) .G[[k]](.d$center[o] + v[1], .prm[["etacl"]] + v[2], .prm[["etav"]] + v[3])
    .h <- 1e-4
    .jd <- matrix(0, .nObs, 4)
    .po <- c(0, 0, 0)
    .ab <- list(c(1, 1), c(1, 2), c(2, 2))
    for (o in seq_len(.nObs)) {
      for (b in 1:2) {
        for (k in 1:2) {
          .jd[o, (b - 1) * 2 + k] <- (.gAt(k, o, .h * .w(o, b)) - .gAt(k, o, -.h * .w(o, b))) / (2 * .h)
        }
      }
      for (q in 1:3) {
        .wa <- .w(o, .ab[[q]][1])
        .wb <- .w(o, .ab[[q]][2])
        for (k in 1:2) {
          .d2 <- (.gAt(k, o, .h * (.wa + .wb)) -
            .gAt(k, o, .h * (.wa - .wb)) -
            .gAt(k, o, .h * (.wb - .wa)) +
            .gAt(k, o, -.h * (.wa + .wb))) /
            (4 * .h^2)
          .po[q] <- .po[q] + .seedO[o, k] * .d2
        }
      }
    }
    expect_lt(.rel(as.vector(.r$pairJdot[[1]]), as.vector(.jd)), 1e-7)
    expect_lt(.rel(as.vector(.r$pairOut), .po), 1e-6)
    # the companion's output block at a fixed tangent (.rxAdjointOutHvp)
    .oh <- .rxAdjointOutHvp(
      B$m,
      .prm,
      .ev,
      B$v,
      B$x$ns,
      B$x$np,
      wy = c(0, 1, 0, 0, 0, 0),
      wp = c(1, 0),
      method = "dop853s",
      atol = 1e-12,
      rtol = 1e-12
    )[[1]]
    .ojv <- vapply(
      seq_len(.nObs),
      function(o) {
        (.gAt(1, o, .h * c(1, 1, 0)) - .gAt(1, o, -.h * c(1, 1, 0))) / (2 * .h)
      },
      0
    )
    expect_lt(.rel(.oh$ojv[, 1], .ojv), 1e-7)
    expect_equal(.oh$y[, 2], .d$center, tolerance = 1e-14)
    # the K-set route takes its output seeds from the callback: the same terms
    .k <- .seeded(
      B,
      NULL,
      passes = list(list(.cC)),
      pairs = c(.pairs(B, TRUE), list(outSeed = .seedO, set = c(0L, 0L)))
    )
    expect_identical(as.vector(.k$pairOut), as.vector(.r$pairOut))
  })

  test_that("pairs the sweep does not cover are NaN; the gradient is unchanged", {
    skip_if_not_installed("symengine")
    B <- .build(hess = TRUE)
    .g0 <- .seeded(B, .cC)
    # a dosing modifier reading a direction's parameter (event terms)
    .txtF <- paste(.txt, "f(depot) = exp(etav)", sep = "\n")
    BF <- .build(hess = TRUE, txt = .txtF)
    .rF <- .seeded(BF, .cC, pairs = .pairs(BF, TRUE))
    expect_equal(.rF$ok, 1L)
    # (an F reading a direction is covered by the S-jump terms: the pairs are exact there)
    expect_true(all(is.finite(.rF$pair)))
    # steady state
    .evSs <- et(amt = 320, cmt = "depot", ii = 12, ss = 1) |> et(c(0.5, 1, 2, 4, 6, 8, 12, 24))
    .rS <- do.call(.rxAdjointSeeded, c(list(B$m, .prm, .evSs, .cC, B$x$np, vjp = B$v, pairs = .pairs(B, TRUE)), .so))
    expect_equal(.rS$ok, 1L)
    expect_true(all(is.nan(.rS$pair)))
    # with pairs the gradient is the same
    .rp <- .seeded(B, .cC, pairs = .pairs(B, TRUE))
    expect_identical(as.vector(.rp$grad), as.vector(.g0$grad))
    # and afterwards a seeded solve returns no pair
    expect_null(.seeded(B, .cC)$pair)
  })

  test_that("the companion, K-set and pair entries are pointer-table slots 123-128", {
    .n <- names(.rxode2ptrs())
    expect_gte(length(.n), 129L)
    expect_identical(
      .n[124:129],
      c(
        "rxode2AdjVjpSetModel",
        "rxode2AdjVjpSet",
        "rxode2AdjSeedKSet",
        "rxode2AdjPairSet",
        "rxode2AdjVjpLeanSet",
        "rxode2AdjVjpPairXSet"
      )
    )
  })

  # S-jump engine: the seeded sweep with the slice tangents as base states
  # (liblsodaadj carries the gradient through the S-jump; its pair terms are not in this engine)
  .sjEngines <- list(
    list(m = "dop853s", lab = "dop853s", tol = 1e-8, pair = TRUE),
    list(m = "liblsodaadj", lab = "liblsodaadj", tol = 1e-8, pair = FALSE)
  )
  .sjSeed <- function(e, m, ..., mL = m) {
    suppressWarnings(.rxAdjointSeeded(if (e$m == "liblsodaadj") mL else m, ..., method = e$m))
  }
  # liblsodaadj: the schedule of the seeded solve (sched = 1) replayed (sched = 2) in the
  # reference's final solve, so Richardson differences of J are of the map the sweep transposes
  # (the frozen steps cannot follow an event that moves: cs are the parameters that move none)
  .sjRep <- function(seed, J, p, cs) {
    on.exit(.rxLsodaAdjOpt(sched = 0L))
    invisible(.rxLsodaAdjOpt(sched = 1L))
    g <- seed()
    invisible(.rxLsodaAdjOpt(sched = 2L))
    cd <- .adjCd(J, p, cs)
    r <- .rxLsodaAdjOpt(sched = 0L)
    list(g = g, cd = cd, bad = unname(r["replayBad"]), i = match(cs, names(p)))
  }
  .num <- function(e, p) eval(parse(text = as.character(e)), as.list(p))
  # S-jump: base-state tangents S_a = dx/dh_a (slice pair directions) jumped by the
  # engine at F(h)/lag(h) boluses; the seeded gradient of sum_o cover_o . (x, S)(t_o)
  # against Richardson central differences of the same functional, its reference S
  # jumped by hand (amt F_a at tau, (f(x-) - f(x+)) L_a with x(tau-) from a solve)
  test_that("S-jump: base tangents at F(h) and lag(h) boluses (nonlinear f)", {
    skip_if_not_installed("symengine")
    .S <- symengine::S
    .D <- symengine::D
    .dirs <- c("eF", "eL", "ecl")
    list2env(.adjSj(.dirs, c("tka", "tcl", "km", "tlag", "tf")), environment())
    .prm <- c(tka = 0.3, tcl = 1.5, km = 20, tlag = -0.4, tf = 0.2, eF = 0.15, eL = 0.1, ecl = 0.05)
    .obs <- c(0.5, 1, 2, 4, 6, 8, 12, 24)
    .doses <- data.frame(time = c(0, 5), amt = c(100, 50))
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 50, cmt = "depot", time = 5) |> et(.obs)
    list2env(.adjSjBuild(environment(), .dirs, length(.obs)), environment())
    expect_equal(.x$st, .base)
    # reference: x doses at tau without alag(), S jumps as doses at tau
    .mr <- rxode2(paste(c(.par, .ode, sprintf("f(depot) = %s", .Fe)), collapse = "\n"))
    .fx <- function(x, p) vapply(.st, function(i) .num(.rhs[[i]], c(p, x)), 0)
    .solM <- "dop853"
    .sol <- function(p, d, tt, fin = FALSE) {
      d$id <- 1L
      d <- rbind(d, data.frame(time = tt, cmt = "depot", amt = 0, evid = 0L, id = 1L))
      d <- d[order(d$time, -d$evid), ]
      as.data.frame(rxSolve(
        .mr,
        p,
        d,
        method = if (fin) .solM else "dop853",
        atol = 1e-13,
        rtol = 1e-13,
        returnType = "data.frame",
        addDosing = FALSE
      ))
    }
    .J <- function(p) {
      d <- data.frame(time = numeric(0), cmt = character(0), amt = numeric(0), evid = integer(0))
      Fv <- .num(.Fe, p)
      tau <- .num(.Le, p)
      Fa <- vapply(.dirs, function(a) .num(.D(.S(.Fe), .S(a)), p), 0)
      La <- vapply(.dirs, function(a) .num(.D(.S(.Le), .S(a)), p), 0)
      for (k in seq_len(nrow(.doses))) {
        tk <- .doses$time[k] + tau
        A <- .doses$amt[k]
        xm <- if (nrow(d)) unlist(.sol(p, d, tk)[1, .st]) else setNames(c(0, 0), .st)
        xp <- xm
        xp["depot"] <- xp["depot"] + A * Fv
        df <- .fx(xm, p) - .fx(xp, p)
        d <- rbind(d, data.frame(time = tk, cmt = "depot", amt = A, evid = 1L))
        for (a in .dirs) {
          for (i in .st) {
            j <- (if (i == "depot") A * Fa[[a]] else 0) + df[[i]] * La[[a]]
            if (j != 0) d <- rbind(d, data.frame(time = tk, cmt = .sa(i, a), amt = j, evid = 1L))
          }
        }
      }
      s <- .sol(p, d, .obs, TRUE)
      sum(.cov * as.matrix(s[, .base]))
    }
    .fr <- .adjCd(.J, .prm, .cs)
    for (.e in .sjEngines) {
      .g <- .sjSeed(.e, .m, mL = .mL, .prm, .ev, .cov, .x$np, atol = 1e-12, rtol = 1e-12, vjp = .v, pairs = .pk)
      expect_equal(.g$ok, 1L)
      .rel <- max(abs(as.vector(.g$grad) - .fr)) / max(abs(.fr))
      message("S-jump seeded gradient (", .e$lab, ") vs extrapolated central differences: ", format(.rel, digits = 3))
      expect_lt(.rel, .e$tol)
      if (.e$m == "liblsodaadj") {
        .solM <- "liblsodaadj"
        .rp <- .sjRep(
          function() {
            .sjSeed(.e, .m, mL = .mL, .prm, .ev, .cov, .x$np, atol = 1e-12, rtol = 1e-12, vjp = .v, pairs = .pk)
          },
          .J,
          .prm,
          setdiff(.cs, c("tlag", "eL"))
        )
        .solM <- "dop853"
        .relR <- max(abs(as.vector(.rp$g$grad)[.rp$i] - .rp$cd)) / max(abs(.rp$cd))
        message("S-jump seeded gradient (", .e$lab, ") vs frozen replay: ", format(.relR, digits = 3))
        expect_equal(.rp$bad, 0)
        expect_lt(.relR, 1e-8)
      }
    }
    # liblsodaadj agrees with dop853s's S-jump gradient at a tight tolerance
    .sj11 <- function(e) {
      .sjSeed(e, .m, mL = .mL, .prm, .ev, .cov, .x$np, atol = 1e-11, rtol = 1e-11, vjp = .v, pairs = .pk)
    }
    .gl <- .sj11(.sjEngines[[2]])
    .gd <- .sj11(.sjEngines[[1]])
    expect_equal(.gl$ok, 1L)
    expect_equal(.gd$ok, 1L)
    expect_equal(as.vector(.gl$grad), as.vector(.gd$grad), tolerance = 1e-6)
    # four subjects: 1 and 4 threads are identical
    .ns <- 4L
    .evN <- lapply(seq_len(.ns), function(i) {
      .e <- as.data.frame(.ev)
      .e$id <- i
      .e
    })
    .evN <- do.call(rbind, .evN)
    .pN <- data.frame(id = seq_len(.ns), t(vapply(seq_len(.ns), function(i) .prm * (1 + 0.02 * i * sign(.prm)), .prm)))
    .cN <- lapply(seq_len(.ns), function(i) .cov * (1 + 0.1 * i))
    .tN <- function(cores) {
      .sjSeed(
        .sjEngines[[2]],
        .m,
        mL = .mL,
        .pN,
        .evN,
        .cN,
        .x$np,
        atol = 1e-10,
        rtol = 1e-10,
        vjp = .v,
        pairs = .pk,
        cores = cores
      )
    }
    .t1 <- .tN(1L)
    .t4 <- .tN(4L)
    expect_equal(.t1$ok, rep(1L, .ns))
    expect_true(all(is.finite(.t1$grad)))
    expect_identical(.t4$grad, .t1$grad)
    expect_identical(.t4$ok, .t1$ok)
  })

  # S-jump at infusion windows (modeled dur()/rate(), data rate/duration) into a state with
  # F(h), lag(h) and rate/dur(h), and at two boluses in one step: the seeded gradient of
  # sum_o cover_o . (x, S)(t_o) against Richardson central differences of a reference whose
  # S = sc + sum_w R_a,w u_w (u_w' = 1 inside window w) jumps by -R L_a at t1 and R t2_a at t2
  test_that("S-jump: infusion windows and same-step boluses (dur, rate, data rate, data duration)", {
    skip_if_not_installed("symengine")
    .S <- symengine::S
    .D <- symengine::D
    .dirs <- c("eF", "eL", "eQ", "ecl")
    .th <- c("tka", "tcl", "km", "tlag", "tf", "tq")
    list2env(.adjSj(.dirs, .th), environment())
    .scn <- function(i, a) sprintf("sc_%s_%s", i, a)
    .obs <- c(0.5, 1, 2, 3, 4, 6, 8, 12, 12.2, 14, 24)
    .inf <- data.frame(t0 = c(0, 6), A = c(100, 50), r = c(60, 40), d = c(2, 1.5))
    .bol <- data.frame(t0 = c(12, 12), A = c(30, 20))
    .nw <- nrow(.inf)
    .Sx <- function(j, a) {
      if (j != "depot") {
        return(.scn(j, a))
      }
      sprintf("(%s + %s)", .scn(j, a), paste(sprintf("r_%d_%s*u_%d", seq_len(.nw), a, seq_len(.nw)), collapse = " + "))
    }
    .rpar <- as.vector(outer(seq_len(.nw), .dirs, function(w, a) sprintf("r_%d_%s", w, a)))
    .mr <- rxode2(paste(c(sprintf("param(%s)", paste(c(.th, .dirs, .rpar), collapse = ", ")),
      sprintf("d/dt(%s) = %s", .st, unlist(.rhs)), .sens(.scn, .Sx), sprintf("d/dt(u_%d) = 0", seq_len(.nw))),
      collapse = "\n"))
    .dn <- function(e, a, p) .num(.D(.S(e), .S(a)), p)
    .fx <- function(x, p) vapply(.st, function(i) .num(.rhs[[i]], c(p, x)), 0)
    .solM <- "dop853"
    .sol <- function(p, d, tt, fin = FALSE) {
      d$id <- 1L
      d <- rbind(d, data.frame(time = tt, cmt = "depot", amt = 0, rate = 0, evid = 0L, id = 1L))
      d <- d[order(d$time, -d$evid), ]
      as.data.frame(rxSolve(
        .mr,
        p,
        d,
        method = if (fin) .solM else "dop853",
        atol = 1e-13,
        rtol = 1e-13,
        returnType = "data.frame",
        addDosing = FALSE
      ))
    }
    for (kind in c("dur", "rate", "drate", "ddur")) {
      .Qe <- switch(kind, dur = "exp(tq+eQ)*(1+0.3*eF)", rate = "exp(tq+eQ+0.2*eL)", "exp(tq+eQ)")
      .prm <- c(
        tka = 0.3,
        tcl = 1.5,
        km = 20,
        tlag = -0.4,
        tf = 0.2,
        tq = switch(kind, dur = log(1.5), rate = log(60), 0),
        eF = 0.15,
        eL = 0.1,
        eQ = 0.12,
        ecl = 0.05
      )
      .ev <- switch(
        kind,
        dur = et(amt = 100, rate = -2, cmt = "depot") |> et(amt = 50, rate = -2, cmt = "depot", time = 6),
        rate = et(amt = 100, rate = -1, cmt = "depot") |> et(amt = 50, rate = -1, cmt = "depot", time = 6),
        drate = et(amt = 100, rate = 60, cmt = "depot") |> et(amt = 50, rate = 40, cmt = "depot", time = 6),
        ddur = et(amt = 100, dur = 2, cmt = "depot") |> et(amt = 50, dur = 1.5, cmt = "depot", time = 6)
      )
      .ev <- .ev |> et(amt = 30, cmt = "depot", time = 12) |> et(amt = 20, cmt = "depot", time = 12) |> et(.obs)
      .txtK <- paste(
        c(
          .txt,
          if (kind == "dur") sprintf("dur(depot) = %s", .Qe),
          if (kind == "rate") sprintf("rate(depot) = %s", .Qe)
        ),
        collapse = "\n"
      )
      list2env(.adjSjBuild(environment(), .dirs, length(.obs), .txtK), environment())
      expect_equal(.x$st, .base)
      .J <- function(p) {
        Fv <- .num(.Fe, p)
        L <- .num(.Le, p)
        Fa <- vapply(.dirs, function(a) .dn(.Fe, a, p), 0)
        La <- vapply(.dirs, function(a) .dn(.Le, a, p), 0)
        Q <- if (kind %in% c("dur", "rate")) .num(.Qe, p) else 1
        Qa <- if (kind %in% c("dur", "rate")) vapply(.dirs, function(a) .dn(.Qe, a, p), 0) else 0 * Fa
        d <- data.frame(time = numeric(0), cmt = character(0), amt = numeric(0), rate = numeric(0), evid = integer(0))
        rp <- setNames(numeric(length(.rpar)), .rpar)
        for (w in seq_len(.nw)) {
          A <- .inf$A[w]
          t1 <- .inf$t0[w] + L
          if (kind == "dur") {
            R <- Fv * A / Q
            Dl <- Q
            Ra <- A * (Fa / Q - Fv * Qa / Q^2)
            Da <- Qa
          }
          if (kind == "rate") {
            R <- Q
            Dl <- Fv * A / Q
            Ra <- Qa
            Da <- A * (Fa / Q - Fv * Qa / Q^2)
          }
          if (kind == "drate") {
            R <- .inf$r[w]
            Dl <- Fv * A / R
            Ra <- 0 * Fa
            Da <- Fa * A / R
          }
          if (kind == "ddur") {
            Dl <- .inf$d[w]
            R <- Fv * A / Dl
            Ra <- Fa * A / Dl
            Da <- 0 * Fa
          }
          d <- rbind(
            d,
            data.frame(time = t1, cmt = "depot", amt = R * Dl, rate = R, evid = 1L),
            data.frame(time = t1, cmt = sprintf("u_%d", w), amt = Dl, rate = 1, evid = 1L)
          )
          for (a in .dirs) {
            rp[sprintf("r_%d_%s", w, a)] <- Ra[[a]]
            d <- rbind(
              d,
              data.frame(
                time = c(t1, t1 + Dl),
                cmt = .scn("depot", a),
                amt = c(-R * La[[a]], R * (La[[a]] + Da[[a]])),
                rate = 0,
                evid = 1L
              )
            )
          }
        }
        p2 <- c(p, rp)
        xprev <- NULL
        for (k in seq_len(nrow(.bol))) {
          tk <- .bol$t0[k] + L
          A <- .bol$A[k]
          xm <- if (k > 1 && .bol$t0[k] == .bol$t0[k - 1]) xprev else unlist(.sol(p2, d, tk)[1, .st])
          xp <- xm
          xp["depot"] <- xp["depot"] + A * Fv
          df <- .fx(xm, p) - .fx(xp, p)
          d <- rbind(d, data.frame(time = tk, cmt = "depot", amt = A * Fv, rate = 0, evid = 1L))
          for (a in .dirs) {
            for (i in .st) {
              j <- (if (i == "depot") A * Fa[[a]] else 0) + df[[i]] * La[[a]]
              if (j != 0) d <- rbind(d, data.frame(time = tk, cmt = .scn(i, a), amt = j, rate = 0, evid = 1L))
            }
          }
          xprev <- xp
        }
        s <- .sol(p2, d, .obs, TRUE)
        Sm <- as.matrix(s[, .st])
        for (a in .dirs) {
          for (i in .st) {
            v <- s[[.scn(i, a)]]
            if (i == "depot") {
              for (w in seq_len(.nw)) {
                v <- v + rp[[sprintf("r_%d_%s", w, a)]] * s[[sprintf("u_%d", w)]]
              }
            }
            Sm <- cbind(Sm, v)
          }
        }
        if (isTRUE(retS)) {
          return(Sm)
        }
        sum(.cov * Sm)
      }
      retS <- FALSE
      .fr <- .adjCd(.J, .prm, .cs)
      # second-order event terms (pairs): cover on x only, pair_ab = sum_o cov_x . x_ab(t_o)
      # against central differences over h_b of the reference sum_o cov_x . S_a(t_o)
      .covX <- .cov
      .covX[, -seq_along(.st)] <- 0
      .G <- function(p) {
        retS <<- TRUE
        on.exit(retS <<- FALSE)
        Sm <- .J(p)
        vapply(seq_len(.nd), function(a) sum(.cov[, seq_along(.st)] * Sm[, 2 + (a - 1) * 2 + seq_along(.st)]), 0)
      }
      .pf <- function(h) {
        unlist(lapply(seq_len(.nd), function(a) {
          vapply(
            a:.nd,
            function(b) {
              .pp <- .prm
              .pm <- .prm
              .pp[.dirs[b]] <- .pp[.dirs[b]] + h
              .pm[.dirs[b]] <- .pm[.dirs[b]] - h
              (.G(.pp)[a] - .G(.pm)[a]) / (2 * h)
            },
            0
          )
        }))
      }
      .pr <- (4 * .pf(5e-4) - .pf(1e-3)) / 3
      for (.e in .sjEngines) {
        .g <- .sjSeed(.e, .m, mL = .mL, .prm, .ev, .cov, .x$np, atol = 1e-12, rtol = 1e-12, vjp = .v, pairs = .pk)
        .g2 <- .sjSeed(.e, .m, mL = .mL, .prm, .ev, .covX, .x$np, atol = 1e-12, rtol = 1e-12, vjp = .v, pairs = .pk)
        expect_equal(.g$ok, 1L)
        expect_equal(.g2$ok, 1L)
        .rel <- max(abs(as.vector(.g$grad) - .fr)) / max(abs(.fr))
        .relP <- if (.e$pair) max(abs(as.vector(.g2$pair) - .pr)) / max(abs(.pr)) else NA_real_
        message(
          "S-jump windows (",
          kind,
          ", ",
          .e$lab,
          ") gradient / pair terms vs extrapolated central differences: ",
          format(.rel, digits = 3),
          " / ",
          format(.relP, digits = 3)
        )
        expect_lt(.rel, .e$tol)
        if (.e$pair) expect_lt(.relP, .e$tol)
        if (.e$m == "liblsodaadj") {
          .solM <- "liblsodaadj"
          # the parameters that move an event (the frozen steps cannot follow them)
          .mv <- switch(kind, dur = c("tq", "eQ", "eF"), rate = c("tf", "eF", "tq", "eQ"), drate = c("tf", "eF"))
          .rp <- .sjRep(
            function() {
              .sjSeed(.e, .m, mL = .mL, .prm, .ev, .cov, .x$np, atol = 1e-12, rtol = 1e-12, vjp = .v, pairs = .pk)
            },
            .J,
            .prm,
            setdiff(.cs, c("tlag", "eL", .mv))
          )
          .solM <- "dop853"
          .relR <- max(abs(as.vector(.rp$g$grad)[.rp$i] - .rp$cd)) / max(abs(.rp$cd))
          message("S-jump windows (", kind, ", ", .e$lab, ") gradient vs frozen replay: ", format(.relR, digits = 3))
          expect_equal(.rp$bad, 0)
          expect_lt(.relR, 1e-8)
        }
      }
    }
  })

  # S-jump layout with an eta in the initial condition (center(0) = exp(eic)): the tangent
  # along eic starts at dx0/deic (its own initial condition), so the sweep needs the x0_ab
  # pair term at the window start.  Reference: Richardson central differences of the plain
  # solve of the same model (the S states are ordinary states there).
  test_that("S-jump layout: an eta in the initial condition (gradient and pair terms)", {
    skip_if_not_installed("symengine")
    .dirs <- c("eic", "ecl")
    .th <- c("tka", "tcl", "km", "tlag", "tf")
    list2env(.adjSj(.dirs, .th), environment())
    .txtI <- paste(c(.par, .ode, "center(0) = exp(eic)", "s_center_eic(0) = exp(eic)"), collapse = "\n")
    .prm <- c(tka = 0.3, tcl = 1.5, km = 20, tlag = -0.4, tf = 0.2, eic = 0.15, ecl = 0.05)
    .obs <- c(0.5, 1, 2, 4, 6, 8, 12, 24)
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 50, cmt = "depot", time = 5) |> et(.obs)
    list2env(.adjSjBuild(environment(), .dirs, length(.obs), .txtI), environment())
    expect_equal(.x$st, .base)
    .mr <- rxode2(.txtI)
    .solM <- "dop853"
    .Sm <- function(p) {
      s <- as.data.frame(rxSolve(
        .mr,
        p,
        .ev,
        method = .solM,
        atol = 1e-13,
        rtol = 1e-13,
        returnType = "data.frame",
        addDosing = FALSE
      ))
      as.matrix(s[s$time %in% .obs, .base])
    }
    .J <- function(p) sum(.cov * .Sm(p))
    .fr <- .adjCd(.J, .prm, .cs)
    .covX <- .cov
    .covX[, -seq_along(.st)] <- 0
    .G <- function(p) {
      Sm <- .Sm(p)
      vapply(seq_len(.nd), function(a) sum(.cov[, seq_along(.st)] * Sm[, 2 + (a - 1) * 2 + seq_along(.st)]), 0)
    }
    .pf <- function(h) {
      unlist(lapply(seq_len(.nd), function(a) {
        vapply(
          a:.nd,
          function(b) {
            .pp <- .prm
            .pm <- .prm
            .pp[.dirs[b]] <- .pp[.dirs[b]] + h
            .pm[.dirs[b]] <- .pm[.dirs[b]] - h
            (.G(.pp)[a] - .G(.pm)[a]) / (2 * h)
          },
          0
        )
      }))
    }
    .pr <- (4 * .pf(5e-4) - .pf(1e-3)) / 3
    for (.e in .sjEngines) {
      .g <- .sjSeed(.e, .m, mL = .mL, .prm, .ev, .cov, .x$np, atol = 1e-12, rtol = 1e-12, vjp = .v, pairs = .pk)
      .g2 <- .sjSeed(.e, .m, mL = .mL, .prm, .ev, .covX, .x$np, atol = 1e-12, rtol = 1e-12, vjp = .v, pairs = .pk)
      expect_equal(.g$ok, 1L)
      expect_equal(.g2$ok, 1L)
      .rel <- max(abs(as.vector(.g$grad) - .fr)) / max(abs(.fr))
      .relP <- if (.e$pair) max(abs(as.vector(.g2$pair) - .pr)) / max(abs(.pr)) else NA_real_
      message(
        "S-jump IC eta (",
        .e$lab,
        ") gradient / pair terms vs extrapolated central differences: ",
        format(.rel, digits = 3),
        " / ",
        format(.relP, digits = 3)
      )
      expect_lt(.rel, .e$tol)
      if (.e$pair) expect_lt(.relP, .e$tol)
      if (.e$m == "liblsodaadj") {
        .solM <- "liblsodaadj"
        .rp <- .sjRep(
          function() {
            .sjSeed(.e, .m, mL = .mL, .prm, .ev, .cov, .x$np, atol = 1e-12, rtol = 1e-12, vjp = .v, pairs = .pk)
          },
          .J,
          .prm,
          .cs
        )
        .solM <- "dop853"
        .relR <- max(abs(as.vector(.rp$g$grad)[.rp$i] - .rp$cd)) / max(abs(.rp$cd))
        message("S-jump IC eta (", .e$lab, ") gradient vs frozen replay: ", format(.relR, digits = 3))
        expect_equal(.rp$bad, 0)
        expect_lt(.relR, 1e-8)
      }
    }
  })
})
