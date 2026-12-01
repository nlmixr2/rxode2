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
    for (.m in c("liblsodaadj", "radauiia5s")) {
      expect_error(rxSolve(B$m, .prm, .ev, method = .m), "cannot solve")
    }
    # ros4s declines too, with no HVP block registered (its solve fails)
    expect_error(rxSolve(B$m, .prm, .ev, method = "ros4s"))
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
    expect_true(all(is.nan(.rF$pair)))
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
})
