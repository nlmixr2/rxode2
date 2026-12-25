rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # nlmixr2est solves the models of one fit (inner, outer, node, Hessian) through ind_solve() with the functions of the
  # model each subject belongs to, while the globals are the model loaded last.  A narrow model solved while a WIDER
  # model was loaded last must give what a fresh session gives, for every solver family that reads a model global.
  # (indLin cannot: it reads the installed model's matrix-exponential functions and linearization descriptor, so a peer
  # solve is declined with an error.)
  .peerSolve <- function(peer, neq) {
    .Call("_rxode2_rxPeerSolveTest", rxModelVars(peer), as.integer(neq), PACKAGE = "rxode2")
  }
  pool <- rxode2({
    param(ka, kel, k12, k21)
    d/dt(depot) <- -ka * depot
    d/dt(center) <- ka * depot - kel * center - k12 * center + k21 * periph
    d/dt(periph) <- k12 * center - k21 * periph
    d/dt(extra) <- 0.5 * periph - 0.1 * extra
    cp <- center / 5
  })
  peer <- rxode2({
    param(ka, kel, k12, k21)
    d/dt(depot) <- -ka * depot
    d/dt(center) <- ka * depot - kel * center * (1 + k12 / k21)
    cp <- center / 5
  })
  rxAssignPtr(peer)
  p <- c(ka = 1, kel = 0.2, k12 = 0.3, k21 = 3)
  .obs <- c(0.5, 1, 2, 4, 8, 12, 24)
  evs <- list(
    bolus = et(amt = 100, cmt = "depot") |> et(.obs) |> et(id = 1:2),
    infusion = et(amt = 100, rate = 20, cmt = "center") |> et(.obs) |> et(id = 1:2),
    ss = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs) |> et(id = 1:2)
  )
  for (.m in c("liblsoda", "lsoda", "dop853", "cvode", "rk4", "ros4")) {
    for (.e in names(evs)) {
      test_that(paste0("a narrow model solved while a wider one was loaded last: ", .m, ", ", .e), {
        .ref <- as.data.frame(rxSolve(peer, p, evs[[.e]], method = .m, atol = 1e-10, rtol = 1e-10))
        invisible(rxSolve(pool, p, evs[[.e]], method = .m, atol = 1e-10, rtol = 1e-10))
        .got <- .peerSolve(peer, 2L)
        .got <- .got[.got[, 2] == 0, , drop = FALSE]
        expect_equal(nrow(.got), nrow(.ref))
        expect_equal(.got[, 3], .ref$depot, tolerance = 1e-6)
        expect_equal(.got[, 4], .ref$center, tolerance = 1e-6)
      })
    }
  }

  test_that("a solve that errors does not leave the previous model's right-hand side installed", {
    .bad <- tryCatch(rxSolve(pool, p[-1], evs$bolus, method = "cvode"), error = function(e) "error")
    .ref <- as.data.frame(rxSolve(peer, p, evs$bolus, method = "cvode", atol = 1e-10, rtol = 1e-10))
    invisible(rxSolve(pool, p, evs$bolus, method = "cvode", atol = 1e-10, rtol = 1e-10))
    .got <- .peerSolve(peer, 2L)
    .got <- .got[.got[, 2] == 0, , drop = FALSE]
    expect_equal(.got[, 4], .ref$center, tolerance = 1e-6)
  })

  test_that("a peer is never solved with the block layout of the model that sized the pool", {
    # pool: 2 states and 2 sensitivity blocks (6 states, block layout);
    # peer: 6 stiff plain states (the same width, no layout).
    # The pool's layout as the peer's Newton matrix would keep its first 2 x 2 block
    # only and the corrector never converges.
    .pl <- rxode2({
      param(p, q)
      d/dt(x1) <- -2 * x1 + 0.5 * x2
      d/dt(x2) <- x1 - 3 * x2
      d/dt(rx__sens_x1_BY_p__) <- -2 * rx__sens_x1_BY_p__ + 0.5 * rx__sens_x2_BY_p__ + x1
      d/dt(rx__sens_x2_BY_p__) <- rx__sens_x1_BY_p__ - 3 * rx__sens_x2_BY_p__
      d/dt(rx__sens_x1_BY_q__) <- -2 * rx__sens_x1_BY_q__ + 0.5 * rx__sens_x2_BY_q__
      d/dt(rx__sens_x2_BY_q__) <- rx__sens_x1_BY_q__ - 3 * rx__sens_x2_BY_q__ + x2
    })
    .pe <- rxode2({
      param(p, q)
      d/dt(y1) <- -1 * y1 + 0.5 * y2
      d/dt(y2) <- 0.3 * y1 - 2 * y2
      d/dt(y3) <- -10000 * y3 + 100 * y4 + 0.1 * y1
      d/dt(y4) <- 50 * y3 - 20000 * y4 + 0.1 * y2
      d/dt(y5) <- -30000 * y5 + 100 * y6 + 0.2 * y3
      d/dt(y6) <- 50 * y5 - 15000 * y6 + 0.2 * y4
    })
    .ev <- et(amt = 1, cmt = 1) |>
      et(amt = 0.5, cmt = 2) |>
      et(amt = 0.2, cmt = 3) |>
      et(amt = 0.1, cmt = 4) |>
      et(amt = 0.3, cmt = 5) |>
      et(amt = 0.7, cmt = 6) |>
      et(seq(0.5, 50, length.out = 20)) |>
      et(id = 1:20)
    .pp <- c(p = 1, q = 2)
    .r <- function(blk) {
      invisible(rxSolve(.pl, .pp, .ev, method = "liblsoda", atol = 1e-10, rtol = 1e-10, lsodaSensBlock = blk))
      .g <- .peerSolve(.pe, 6L)
      .g[.g[, 2] == 0 & .g[, 1] > 0, , drop = FALSE]
    }
    .d <- .r(FALSE)
    .b <- .r(TRUE)
    expect_false(anyNA(.b))
    expect_equal(.b, .d)
  })

  test_that("a peer solved with its state names uses its own sensitivity layout", {
    # pool: 2 states, 2 sensitivity blocks; peer: 3 stiff states, 1 block (the same width, another layout)
    .pl <- rxode2({
      param(p, q)
      d/dt(x1) <- -2 * x1 + 0.5 * x2
      d/dt(x2) <- x1 - 3 * x2
      d/dt(rx__sens_x1_BY_p__) <- -2 * rx__sens_x1_BY_p__ + 0.5 * rx__sens_x2_BY_p__ + x1
      d/dt(rx__sens_x2_BY_p__) <- rx__sens_x1_BY_p__ - 3 * rx__sens_x2_BY_p__
      d/dt(rx__sens_x1_BY_q__) <- -2 * rx__sens_x1_BY_q__ + 0.5 * rx__sens_x2_BY_q__
      d/dt(rx__sens_x2_BY_q__) <- rx__sens_x1_BY_q__ - 3 * rx__sens_x2_BY_q__ + x2
    })
    .pe <- rxode2({
      param(p, q)
      d/dt(y1) <- -p * y1 + 100 * y2
      d/dt(y2) <- -1000 * y2 + 10 * y3
      d/dt(y3) <- -q * y3
      d/dt(rx__sens_y1_BY_p__) <- -p * rx__sens_y1_BY_p__ + 100 * rx__sens_y2_BY_p__ - y1
      d/dt(rx__sens_y2_BY_p__) <- -1000 * rx__sens_y2_BY_p__ + 10 * rx__sens_y3_BY_p__
      d/dt(rx__sens_y3_BY_p__) <- -q * rx__sens_y3_BY_p__
    })
    .ev <- et(amt = 1, cmt = 1) |>
      et(amt = 0.5, cmt = 2) |>
      et(seq(0.5, 20, length.out = 10)) |>
      et(id = 1:4)
    .pp <- c(p = 1, q = 2)
    .ref <- as.matrix(as.data.frame(rxSolve(.pe, .pp, .ev, method = "liblsoda", atol = 1e-10, rtol = 1e-10))[, -1])
    .r <- function(f) {
      invisible(rxSolve(.pl, .pp, .ev, method = "liblsoda", atol = 1e-10, rtol = 1e-10))
      .g <- .Call(f, rxModelVars(.pe), 6L, PACKAGE = "rxode2")
      .g[.g[, 2] == 0 & .g[, 1] > 0, -(1:2), drop = FALSE]
    }
    .own <- .r("_rxode2_rxPeerSolveStateTest")
    .dense <- .r("_rxode2_rxPeerSolveTest")
    expect_false(anyNA(.own))
    expect_equal(.own, .dense, tolerance = 1e-7)
    expect_equal(unname(.own), unname(.ref[, -1]), tolerance = 1e-6)
  })
})
