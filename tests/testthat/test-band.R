rxTest({
  .diffModel <- function(n, extra = character(0)) {
    paste(
      c(
        "d/dt(C1) = D*(C2 - C1) - kel*C1",
        sprintf("d/dt(C%d) = D*(C%d - 2*C%d + C%d)", 2:(n - 1), 1:(n - 2), 2:(n - 1), 3:n),
        sprintf("d/dt(C%d) = D*(C%d - C%d)", n, n - 1, n),
        extra
      ),
      collapse = "\n"
    )
  }
  .ev <- et(amt = 100, cmt = "C1") |>
    et(seq(0, 24, length.out = 25))
  .p <- c(D = 50, kel = 0.1)

  test_that("rxControl(band=) is validated", {
    expect_equal(rxControl()$band, "auto")
    expect_equal(rxControl(band = c(1, 2))$band, c(1L, 2L))
    expect_false(rxControl(band = FALSE)$band)
    expect_error(rxControl(band = "banded"))
    expect_error(rxControl(band = c(-1, 1)))
    expect_error(rxControl(band = 1))
  })

  test_that("band = 'auto' resolves only for large, narrow models", {
    .big <- rxode2(.diffModel(30))
    .small <- rxode2(.diffModel(10))
    .ctl <- rxControl(method = "lsoda")
    expect_equal(.rxBandResolve(.big, .ctl), c(1L, 1L, 30L))
    expect_null(.rxBandResolve(.small, .ctl))
    expect_equal(.rxBandResolve(.small, rxControl(method = "lsoda", band = TRUE)), c(1L, 1L, 10L))
    expect_null(.rxBandResolve(.big, rxControl(method = "lsoda", band = FALSE)))
    expect_equal(.rxBandResolve(.big, rxControl(band = c(2, 3))), c(2L, 3L, 30L))
    # a coupling term (here a feedback from the last state) widens the band
    .wide <- rxode2(.diffModel(30, "d/dt(e) = C1 + C30"))
    expect_equal(.rxStateBandwidth(.wide), c(30L, 1L))
    expect_null(.rxBandResolve(.wide, .ctl))
    # cvode: the band solver takes any narrower band, the Krylov solvers none
    .ctl <- rxControl(method = "cvode", cvodeLinSolver = "band")
    expect_equal(.rxBandResolve(.small, .ctl), c(1L, 1L, 10L))
    expect_null(.rxBandResolve(.big, rxControl(method = "cvode", cvodeLinSolver = "gmres")))
  })

  test_that("banded liblsoda, lsoda, bdf and cvode solves match the dense solves", {
    .m <- rxode2(.diffModel(40))
    for (.method in c("liblsoda", "lsoda", "bdf", "cvode")) {
      .dense <- rxSolve(.m, .p, .ev, method = .method, band = FALSE)
      .band <- rxSolve(.m, .p, .ev, method = .method)
      expect_equal(as.data.frame(.band), as.data.frame(.dense), tolerance = 1e-4)
      # the banded Jacobian takes ml + mu + 1 derivative calls, not one per state
      expect_lt(.band$counts$dadt, .dense$counts$dadt)
    }
    # the band is reset after the solve
    expect_equal(.Call(`_rxode2_setRxBand`, -1L, -1L, -1L), c(-1L, -1L, -1L))
  })

  test_that("a non-symmetric explicit band with several subjects matches dense liblsoda", {
    .adv <- rxode2(paste(
      c(
        "d/dt(C1) = -v*C1",
        sprintf("d/dt(C%d) = v*(C%d - C%d) + D*(C%d - C%d)", 2:30, 1:29, 2:30, c(3:30, 30), 2:30)
      ),
      collapse = "\n"
    ))
    expect_equal(.rxStateBandwidth(.adv), c(1L, 1L))
    .p2 <- data.frame(v = c(5, 20), D = c(1, 30))
    .dense <- rxSolve(.adv, .p2, .ev, band = FALSE, cores = 2)
    .band <- rxSolve(.adv, .p2, .ev, band = c(2L, 1L), cores = 2)
    expect_equal(as.data.frame(.band), as.data.frame(.dense), tolerance = 1e-4)
  })

  test_that("a banded liblsoda solve matches dense on a gridded PDE model", {
    .m <- rxode2("
      grid(x, from = 0, to = 1, n = 60)
      d/dt(C[x]) = D * d2x(C) - v * dx(C) - k * C[x]
      flux(C, x = 0) = kin
    ")
    .e <- et(seq(0, 10, by = 1))
    .pp <- c(D = 0.01, v = 0.05, k = 0.1, kin = 1)
    .dense <- rxSolve(.m, .pp, .e, band = FALSE)
    .band <- rxSolve(.m, .pp, .e)
    expect_equal(.band$C_60, .dense$C_60, tolerance = 1e-5)
    expect_equal(.band$C_1, .dense$C_1, tolerance = 1e-5)
    expect_lt(.band$counts$dadt, .dense$counts$dadt)
  })

  test_that("a peer model swapped in through ind_solve() uses its own band (#2240)", {
    # nlmixr2est's pools solve a peer model through ind_solve() while another
    # model is installed; rxSetModelBand() gives the peer its own band
    .pool <- rxode2(.diffModel(40))
    .peer <- rxode2(.diffModel(30))
    .peerSolve <- function() {
      .Call("_rxode2_rxPeerSolveTest", rxModelVars(.peer)$trans, 30L, PACKAGE = "rxode2")
    }
    for (.method in c("liblsoda", "lsoda", "cvode")) {
      expect_null(rxSetModelBand(.peer, FALSE))
      invisible(rxSolve(.pool, .p, .ev, method = .method))
      .dense <- .peerSolve()
      expect_equal(rxSetModelBand(.peer), c(1L, 1L, 30L))
      invisible(rxSolve(.pool, .p, .ev, method = .method))
      .band <- .peerSolve()
      expect_equal(.band[, 3:32], .dense[, 3:32], tolerance = 1e-4)
      expect_lt(attr(.band, "dadt"), attr(.dense, "dadt"))
    }
    expect_null(rxSetModelBand(.peer, FALSE))
  })

  test_that("a registered band applies to its model, and rxSolve(band=) overrides it", {
    .m <- rxode2(.diffModel(25))
    .self <- function() {
      .Call("_rxode2_rxPeerSolveTest", rxModelVars(.m)$trans, 25L, PACKAGE = "rxode2")
    }
    for (.method in c("liblsoda", "lsoda", "cvode")) {
      expect_null(rxSetModelBand(.m, FALSE))
      .dense <- rxSolve(.m, .p, .ev, band = FALSE, method = .method)
      .denseInd <- .self()
      # the installed model, solved outside rxSolve(), takes its registered band
      expect_equal(rxSetModelBand(.m, c(2L, 1L)), c(2L, 1L, 25L))
      .bandInd <- .self()
      expect_equal(.bandInd[, 3:27], .denseInd[, 3:27], tolerance = 1e-4)
      expect_lt(attr(.bandInd, "dadt"), attr(.denseInd, "dadt"))
      # rxSolve(band = FALSE) keeps its model dense
      expect_equal(rxSolve(.m, .p, .ev, band = FALSE, method = .method)$counts$dadt, .dense$counts$dadt)
    }
    expect_null(rxSetModelBand(.m, FALSE))
    expect_error(rxSetModelBand(.m, "banded"))
  })

  test_that("the band of a model with linCmt() counts only its ODE states", {
    .m <- rxode2(paste0("cp = linCmt(cl, v)\n", .diffModel(30, "d/dt(e) = cp - e")))
    expect_equal(length(rxModelVars(.m)$state), 32L)
    expect_equal(.rxBandResolve(.m, rxControl(method = "lsoda")), c(1L, 1L, 31L))
    .pl <- c(.p, cl = 1, v = 10)
    .dense <- rxSolve(.m, .pl, .ev, band = FALSE)
    .band <- rxSolve(.m, .pl, .ev)
    expect_equal(as.data.frame(.band), as.data.frame(.dense), tolerance = 1e-4)
    expect_lt(.band$counts$dadt, .dense$counts$dadt)
  })

  test_that("a model's band is dropped with its library", {
    .m <- rxode2(.diffModel(22))
    expect_equal(rxSetModelBand(.m, TRUE), c(1L, 1L, 22L))
    .n <- .rxBandDropDll("not_a_model.so")
    if (rxDynUnload(.m)) {
      expect_equal(.rxBandDropDll("not_a_model.so"), .n - 1L)
    }
    rxSetModelBand(.m, TRUE)
    expect_equal(.rxBandDropDll(rxDll(.m)), .n - 1L)
  })
})
