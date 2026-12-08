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
  # the result of `expr` and the warnings and messages the solve printed (declines are pushed as solve warnings)
  .loud <- function(expr) {
    .msgs <- character(0)
    .o2 <- capture.output(
      .o1 <- capture.output(
        .r <- withCallingHandlers(expr, warning = function(w) {
          .msgs <<- c(.msgs, conditionMessage(w))
          invokeRestart("muffleWarning")
        }),
        type = "output"
      ),
      type = "message"
    )
    list(r = .r, msgs = c(.msgs, .o1, .o2))
  }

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

  for (.meth in c("dop853", "liblsoda")) {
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
      .l <- .loud(.seeded(Bh, .cA, .meth, .tol, pairs = .pairs(Bh, TRUE)))
      .ra <- .l$r
      expect_equal(sum(grepl("pair rows declined", .l$msgs)), 1L)
      expect_equal(.ra$ok, 1L)
      expect_true(all(is.nan(.ra$pair)))
      expect_identical(as.vector(.ra$grad), as.vector(.seeded(Bh, .cA, .meth, .tol)$grad))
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

  # a pair set over z = (x, S): the tangents of x are the states S, which are themselves differentiated (second-order states).  The
  # engine does not carry that layout: the pair rows are NaN, the gradient stays, and the call says so (no silent NaN)
  test_that("continuous pair quadratures: a layout over z = (x, S) is declined with one message, the gradient stays", {
    skip_if_not_installed("symengine")
    .k <- "exp(tcl+etacl-tv-etav)"
    .s2 <- character(0)
    for (a in 1:2) {
      for (b in 1:2) {
        .ab <- sprintf("%d_%d", a, b)
        .dep <- sprintf("d/dt(s2_depot_%s) = -exp(tka)*s2_depot_%s", .ab, .ab)
        .cen <- sprintf("d/dt(s2_center_%s) = exp(tka)*s2_depot_%s - %s*(s2_center_%s", .ab, .ab, .k, .ab)
        .s2 <- c(.s2, .dep, sprintf("%s + 0.5*s_center_%d + 0.5*s_center_%d)", .cen, a, b))
      }
    }
    .tzt <- paste(c(.txt, .s2), collapse = "\n")
    .xz <- .rxAdjointExpand(.tzt, .cs, slots = FALSE, vjp = TRUE, jac = FALSE, hvp = .eta, hess = 6L)
    .mz <- rxode2(.xz$text)
    .tz <- matrix(-1L, 2L, .xz$ns)
    for (l in 1:2) {
      for (c in .x0) {
        .tz[l, match(c, .xz$st)] <- match(sprintf("s_%s_%d", c, l), .xz$st) - 1L
        for (k in 1:2) {
          .i <- match(sprintf("s_%s_%d", c, k), .xz$st)
          .tz[l, .i] <- match(sprintf("s2_%s_%d_%d", c, k, l), .xz$st) - 1L
        }
      }
    }
    .vz <- .rxAdjointVjpModel(.mz, .xz$vjpText)
    .pxz <- .rxAdjointVjpModel(.mz, .xz$pairXText)
    .cZ <- cbind(.cA, matrix(0, .nObs, .xz$ns - 6))
    .seedZ <- function(meth) {
      .rxAdjointSeeded(
        .mz,
        .prm,
        .ev,
        .cZ,
        .xz$np,
        vjp = .vz,
        vjpPairX = .pxz,
        method = meth,
        atol = 1e-9,
        rtol = 1e-9,
        pairs = list(tan = .tz, par = 0:1, hess = TRUE)
      )
    }
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    for (.meth in c("dop853", "liblsoda")) {
      .l <- .loud(.seedZ(.meth))
      .r <- .l$r
      expect_equal(sum(grepl("pair rows declined: a tangent state is itself differentiated", .l$msgs)), 1L)
      expect_equal(.r$ok, 1L)
      expect_true(all(is.nan(.r$pair)))
      expect_true(all(is.finite(.r$grad)))
    }
  })

  test_that("continuous pair quadratures: an initial condition reading a direction gives NaN pairs, the gradient stays", {
    skip_if_not_installed("symengine")
    .txtI <- paste(.txt, "center(0) = exp(etav)", sep = "\n")
    .x <- .rxAdjointExpand(.txtI, .cs, slots = FALSE, vjp = TRUE, jac = FALSE, hvp = .eta, hess = TRUE)
    .m <- rxode2(.x$text)
    .tan <- matrix(-1L, 2L, .x$ns)
    for (l in 1:2) {
      for (c in 1:2) {
        .tan[l, c] <- match(sprintf("s_%s_%d", .x0[c], l), .x$st) - 1L
      }
    }
    BI <- list(x = .x, m = .m, v = .rxAdjointVjpModel(.m, .x$vjpText), tan = .tan)
    .l <- .loud(.seeded(BI, .cC, pairs = .pairs(BI, TRUE)))
    .r <- .l$r
    expect_equal(sum(grepl("pair rows declined", .l$msgs)), 1L)
    expect_equal(.r$ok, 1L)
    expect_true(all(is.nan(.r$pair)))
    expect_identical(as.vector(.r$grad), as.vector(.seeded(BI, .cC)$grad))
  })

  test_that("continuous pair quadratures: steady state is declined with one message", {
    skip_if_not_installed("symengine")
    B <- .build(hess = TRUE)
    .evSs <- et(amt = 320, cmt = "depot", ii = 12, ss = 1) |> et(c(0.5, 1, 2, 4, 6, 8, 12, 24))
    .msgs <- character(0)
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    .o1 <- capture.output(
      .o2 <- capture.output(
        .r <- withCallingHandlers(
          .rxAdjointSeeded(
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
          ),
          warning = function(w) {
            .msgs <<- c(.msgs, conditionMessage(w))
            invokeRestart("muffleWarning")
          }
        ),
        type = "output"
      ),
      type = "message"
    )
    .msgs <- c(.msgs, .o1, .o2)
    expect_equal(.r$ok, 0L)
    expect_equal(sum(grepl("continuous adjoint", .msgs)), 1L)
  })
})
