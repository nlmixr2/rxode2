rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Pair quadratures of the continuous seeded adjoint (.rxContAdj): model on z = (x, S) with x = (depot, center)
  # and the slice tangents s_<state>_<l> along etacl (l = 1) and etav (l = 2) as base states.  With a cover on
  # x only, pair (a, b) is sum_o C_o . d2 x(t_o) / deta_a deta_b.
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
  .x0 <- c("depot", "center")
  .build <- function(hess = FALSE, outputs = character(0)) {
    .x <- .rxAdjointExpand(
      .txt,
      .cs,
      slots = FALSE,
      vjp = TRUE,
      jac = FALSE,
      hvp = .eta,
      hess = hess,
      outputs = outputs
    )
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
  .seeded <- function(B, cover, method = "dop853", tol = 1e-11, ...) {
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    .rxAdjointSeeded(B$m, .prm, .ev, cover, B$x$np, vjp = B$v, method = method, atol = tol, rtol = tol, ...)
  }
  .rel <- function(a, b) max(abs(a - b)) / max(abs(b))

  .fd <- .adjFd(.txt, .ev, .prm, .eta)
  .pairWant <- vapply(
    list(c(1, 1), c(1, 2), c(2, 2)),
    function(ab) {
      sum(vapply(
        1:2,
        function(c) sum(.cC[, c] * .fd[[sprintf("rx__sens_s_%s_%d_BY_%s__", .x0[c], ab[1], .eta[ab[2]])]]),
        0
      ))
    },
    0
  )

  for (.meth in c("dop853", "liblsoda", "sdirk43", "radauiia5")) {
    test_that(paste0("continuous pair quadratures on ", .meth, " match finite differences of the slice tangents"), {
      skip_if_not_installed("symengine")
      .tol <- if (.meth == "dop853") 1e-11 else 1e-10
      .lim <- if (.meth == "dop853") 1e-7 else 1e-6
      B <- .build(hess = TRUE)
      .r <- .seeded(B, .cC, .meth, .tol, pairs = .pairs(B, TRUE))
      expect_equal(.r$ok, 1L)
      expect_equal(dim(.r$pair), c(1L, 3L))
      expect_lt(.rel(as.vector(.r$pair), .pairWant), .lim)
      Bh <- B
      # the x-only pair companion and the compiled sandwich
      Bx <- .build(hess = 2L)
      expect_false(is.null(Bx$x$pairXText))
      .rx <- .seeded(Bx, .cC, .meth, .tol, pairs = .pairs(Bx, TRUE), vjpPairX = Bx$px)
      expect_equal(.rx$ok, 1L)
      expect_lt(.rel(as.vector(.rx$pair), as.vector(.r$pair)), 1e-6)
      expect_lt(.rel(as.vector(.rx$grad), as.vector(.r$grad)), 1e-6)
      # a cover on the tangent states too: no pair terms (NaN), the gradient unchanged
      .ra <- .seeded(Bh, .cA, .meth, .tol, pairs = .pairs(Bh, TRUE))
      expect_equal(.ra$ok, 1L)
      expect_true(all(is.nan(.ra$pair)))
      expect_identical(as.vector(.ra$grad), as.vector(.seeded(Bh, .cA, .meth, .tol)$grad))
    })
  }

  # the retrace backward carries the pair rows (full companion, x-only kernel and sandwich) like the generic walk
  for (.meth in c("dop853", "rk4")) {
    test_that(paste0("continuous pair quadratures: retrace equals the generic walk on ", .meth), {
      skip_if_not_installed("symengine")
      .tol <- if (.meth == "dop853") 1e-11 else 1e-8
      .ex <- if (.meth == "rk4") list(hmin = 0.005) else list()
      for (.h in list(TRUE, 2L)) {
        B <- .build(hess = .h)
        .run <- function(bw) {
          .rxContAdj(backward = bw)
          on.exit(.rxContAdj(backward = "retrace"))
          do.call(.seeded, c(list(B, .cC, .meth, .tol, pairs = .pairs(B, TRUE), vjpPairX = B$px), .ex))
        }
        .g <- .run("generic")
        .t <- .run("retrace")
        expect_equal(c(.g$ok, .t$ok), c(1L, 1L))
        expect_false(anyNA(.t$pair))
        expect_lt(.rel(as.vector(.t$pair), as.vector(.g$pair)), 1e-6)
        expect_lt(.rel(as.vector(.t$grad), as.vector(.g$grad)), 1e-6)
      }
    })
  }

  # a stiff liblsoda forward (fast absorption: LSODA runs BDF) with pair rows: the mirror's ROS3P march carries the pair
  # quadratures (every row in its error norm) and matches finite differences of the slice tangents
  test_that("continuous pair quadratures: a stiff liblsoda forward (mirror march) carries the pair rows", {
    skip_if_not_installed("symengine")
    .ps <- .prm
    .ps[["tka"]] <- log(2000) # fast absorption: LSODA runs BDF
    B <- .build(hess = TRUE)
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    .r <- .rxAdjointSeeded(
      B$m,
      .ps,
      .ev,
      .cC,
      B$x$np,
      vjp = B$v,
      method = "liblsoda",
      atol = 1e-10,
      rtol = 1e-10,
      pairs = .pairs(B, TRUE)
    )
    .fs <- .adjFd(.txt, .ev, .ps, .eta, method = "liblsoda")
    .want <- vapply(
      list(c(1, 1), c(1, 2), c(2, 2)),
      function(ab) {
        sum(vapply(
          1:2,
          function(c) sum(.cC[, c] * .fs[[sprintf("rx__sens_s_%s_%d_BY_%s__", .x0[c], ab[1], .eta[ab[2]])]]),
          0
        ))
      },
      0
    )
    expect_equal(.r$ok, 1L)
    expect_false(anyNA(.r$pair))
    expect_lt(.rel(as.vector(.r$pair), .want), 1e-4)
  })

  test_that("continuous pair quadratures: K-set passes equal their own seeded solves", {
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
    expect_identical(as.vector(.k$grad[[1]][[1]]), as.vector(.ref$grad))
    expect_identical(as.vector(.k$pair), as.vector(.ref$pair))
    expect_lt(.rel(as.vector(.k$grad[[1]][[2]]), as.vector(.refA$grad)), 1e-12)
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

  test_that("continuous pair quadratures: output terms match finite differences", {
    skip_if_not_installed("symengine")
    .outs <- c(cp = "center/exp(tv+etav)", lc = "log(center)*exp(etacl)")
    B <- .build(hess = TRUE, outputs = .outs)
    set.seed(11)
    .seedO <- matrix(rnorm(2 * .nObs), .nObs, 2)
    .r <- .seeded(B, .cC, pairs = c(.pairs(B, TRUE), list(outSeed = .seedO)))
    expect_equal(dim(.r$pairOut), c(1L, 3L))
    expect_equal(dim(.r$pairJdot[[1]]), c(.nObs, 4L))
    # the outputs as R functions of (center, etacl, etav) at the observed states along W_a = (S_a, e_a)
    .d <- as.data.frame(rxSolve(
      B$m,
      .prm,
      .ev,
      returnType = "data.frame",
      addDosing = FALSE,
      method = "dop853",
      atol = 1e-12,
      rtol = 1e-12
    ))
    .G <- list(function(ce, e1, e2) ce / exp(.prm[["tv"]] + e2), function(ce, e1, e2) log(ce) * exp(e1))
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
    # the K-set route takes its output seeds from the callback: the same terms
    .k <- .seeded(
      B,
      NULL,
      passes = list(list(.cC)),
      pairs = c(.pairs(B, TRUE), list(outSeed = .seedO, set = c(0L, 0L)))
    )
    expect_identical(as.vector(.k$pairOut), as.vector(.r$pairOut))
  })

  test_that("continuous pair quadratures: 1 and 4 threads give identical rows", {
    skip_if_not_installed("symengine")
    B <- .build(hess = 2L)
    .ev8 <- do.call(
      rbind,
      lapply(1:8, function(i) {
        .d <- as.data.frame(et(amt = 100 * (1 + 0.2 * i), cmt = "depot") |> et(c(0.5, 1, 2, 4, 8, 24)))
        .d$id <- i
        .d
      })
    )
    .cv <- lapply(1:8, function(i) {
      set.seed(i)
      cbind(matrix(rnorm(12), 6, 2), matrix(0, 6, 4))
    })
    .run <- function(cores) {
      .rxContAdj(1)
      on.exit(.rxContAdj(0))
      .rxAdjointSeeded(
        B$m,
        .prm,
        .ev8,
        .cv,
        B$x$np,
        vjp = B$v,
        method = "dop853",
        atol = 1e-10,
        rtol = 1e-10,
        pairs = .pairs(B, TRUE),
        vjpPairX = B$px,
        cores = cores
      )
    }
    .r1 <- .run(1L)
    .r4 <- .run(4L)
    expect_true(all(is.finite(.r1$pair)))
    expect_identical(.r1$pair, .r4$pair)
    expect_identical(.r1$grad, .r4$grad)
  })

  test_that("continuous pair quadratures: an initial condition reading a direction adds its second-order term", {
    skip_if_not_installed("symengine")
    # center(0) = exp(etav): its tangent along etav starts at exp(etav)
    .txtI <- paste(.txt, "center(0) = exp(etav)", "s_center_2(0) = exp(etav)", sep = "\n")
    .x <- .rxAdjointExpand(.txtI, .cs, slots = FALSE, vjp = TRUE, jac = FALSE, hvp = .eta, hess = TRUE)
    .m <- rxode2(.x$text)
    .tan <- matrix(-1L, 2L, .x$ns)
    for (l in 1:2) {
      for (c in 1:2) {
        .tan[l, c] <- match(sprintf("s_%s_%d", .x0[c], l), .x$st) - 1L
      }
    }
    BI <- list(x = .x, m = .m, v = .rxAdjointVjpModel(.m, .x$vjpText), tan = .tan)
    .r <- .seeded(BI, .cC, pairs = .pairs(BI, TRUE))
    expect_equal(.r$ok, 1L)
    .fdI <- .adjFd(.txtI, .ev, .prm, .eta)
    .wantI <- vapply(
      list(c(1, 1), c(1, 2), c(2, 2)),
      function(ab) {
        sum(vapply(
          1:2,
          function(c) sum(.cC[, c] * .fdI[[sprintf("rx__sens_s_%s_%d_BY_%s__", .x0[c], ab[1], .eta[ab[2]])]]),
          0
        ))
      },
      0
    )
    expect_lt(.rel(as.vector(.r$pair), .wantI), 1e-6)
    # the set carrying the pairs integrates them too, so its steps (and rounding) can differ
    expect_equal(as.vector(.r$grad), as.vector(.seeded(BI, .cC)$grad), tolerance = 1e-12)
  })

  test_that("continuous pair quadratures: steady-state doses carry the pair rows", {
    skip_if_not_installed("symengine")
    B <- .build(hess = TRUE)
    # the period's backward quadrature from nu adds the pair terms (the tangent states are in the period history)
    .obsS <- c(0.5, 1, 2, 4, 6, 8, 12, 24)
    .cases <- list(
      ss1 = et(amt = 320, cmt = "depot", ii = 12, ss = 1) |> et(.obsS),
      ss1inf = et(amt = 320, rate = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obsS),
      ss2 = et(amt = 100, cmt = "depot") |> et(amt = 320, cmt = "depot", ii = 12, ss = 2, time = 3) |> et(.obsS + 3),
      ss1cont = et(amt = 0, rate = 20, cmt = "center", ii = 0, ss = 1) |> et(.obsS)
    )
    for (.nm in names(.cases)) {
      .evSs <- .cases[[.nm]]
      .rxContAdj(1)
      .r <- .rxAdjointSeeded(
        B$m,
        .prm,
        .evSs,
        .cC,
        B$x$np,
        vjp = B$v,
        method = "dop853",
        atol = 1e-10,
        rtol = 1e-10,
        pairs = .pairs(B, TRUE)
      )
      .rxContAdj(0)
      expect_equal(.r$ok, 1L, label = paste(.nm, "ok"))
      .fdS <- .adjFd(.txt, .evSs, .prm, .eta)
      .wantS <- vapply(
        list(c(1, 1), c(1, 2), c(2, 2)),
        function(ab) {
          sum(vapply(
            1:2,
            function(c) sum(.cC[, c] * .fdS[[sprintf("rx__sens_s_%s_%d_BY_%s__", .x0[c], ab[1], .eta[ab[2]])]]),
            0
          ))
        },
        0
      )
      expect_lt(.rel(as.vector(.r$pair), .wantS), 1e-5, label = paste(.nm, "pair rows"))
    }
  })

  # a continuous steady-state infusion through the x-only pair companion: its constant-state matrix is built on
  # the lean companion, wider than the x-only mode's state
  test_that("continuous pair quadratures: a continuous ss infusion through the x-only companion", {
    skip_if_not_installed("symengine")
    .evSs <- et(amt = 0, rate = 20, ii = 0, ss = 1, cmt = "center") |>
      et(amt = 100, cmt = "depot", time = 2) |>
      et(c(0.5, 1, 2, 4, 6, 8, 12, 24))
    .run <- function(B, ...) {
      .rxContAdj(1)
      on.exit(.rxContAdj(0))
      suppressWarnings(.rxAdjointSeeded(
        B$m,
        .prm,
        .evSs,
        .cC,
        B$x$np,
        vjp = B$v,
        method = "dop853",
        atol = 1e-11,
        rtol = 1e-11,
        pairs = .pairs(B, TRUE),
        ...
      ))
    }
    B <- .build(hess = TRUE)
    Bx <- .build(hess = 2L)
    .r <- .run(B)
    .rx <- .run(Bx, vjpPairX = Bx$px)
    expect_equal(c(.r$ok, .rx$ok), c(1L, 1L))
    expect_lt(.rel(as.vector(.rx$pair), as.vector(.r$pair)), 1e-6)
    expect_lt(.rel(as.vector(.rx$grad), as.vector(.r$grad)), 1e-6)
  })
})
