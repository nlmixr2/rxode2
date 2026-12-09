rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # nlmixr2est solves the models of one fit (inner, outer, node, Hessian) through ind_solve() with the functions of the
  # model each subject belongs to, while the globals are the model loaded last.  A narrow model solved while a WIDER
  # model was loaded last must give what a fresh session gives, for every solver family that reads a model global.
  # (indLin cannot: it reads the installed model's matrix-exponential functions and linearization descriptor, so a peer
  # solve is declined with an error.)
  .peerSolve <- function(peer, neq) {
    .Call("_rxode2_rxPeerSolveTest", rxModelVars(peer)$trans, as.integer(neq), PACKAGE = "rxode2")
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
})
