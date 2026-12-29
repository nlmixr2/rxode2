rxTest({
  # which sensitivity orders rxControl(ssMethod = "anderson") reads: from the state names of the model being solved,
  # also when that is a peer of the installed one (ind_solve_peer())
  test_that("_BY_ inside a compartment or parameter name is not a sensitivity order", {
    .state <- c(
      "x_BY_y",
      "center",
      "rx__sens_x_BY_y_BY_k__",
      "rx__sens_center_BY_p_BY_q__",
      "rx__sens_center_BY_k__",
      "rx__sens_x_BY_y_BY_k_BY_k__",
      "rx__sens_center_BY_k_BY_p_BY_q__",
      "rx__sens_center_BY_k_BY_p_BY_q_BY_k__"
    )
    expect_equal(.Call("_rxode2_rxSensDepthTest", .state, PACKAGE = "rxode2"), c(0L, 0L, 1L, 1L, 1L, 2L, 2L, 3L))
  })

  test_that("a peer model is solved with its own sensitivity orders", {
    # nlmixr2est solves models other than the installed one through ind_solve_peer()
    .pl <- rxode2("param(cl)\nd/dt(x) <- -2*x\nd/dt(u) <- -x*cl")
    .pe <- rxode2("param(cl)\nd/dt(y) <- -cl/30*y", calcSens = "cl")
    .ev <- et(amt = 100, cmt = 1, ii = 24, ss = 1) |> et(24)
    .solve <- function(m) {
      as.data.frame(rxSolve(m, c(cl = 2e-4), .ev, atol = 1e-12, rtol = 1e-12, maxSS = 300L))
    }
    .own <- .solve(.pe)
    suppressWarnings(.solve(.pl))
    .got <- .Call("_rxode2_rxPeerSolveStateTest", rxModelVars(.pe), 2L, PACKAGE = "rxode2")
    .got <- .got[.got[, 2] == 0, -(1:2), drop = FALSE]
    expect_equal(as.vector(.got), c(.own$y, .own$rx__sens_y_BY_cl__), tolerance = 1e-8)
  })

  test_that("an error in a peer solve does not leave the peer's sensitivity orders behind", {
    .pe <- rxode2("param(cl)\nd/dt(x) <- -2*x\nd/dt(u) <- -x*cl")
    .m <- rxode2("param(cl)\nd/dt(y) <- -cl/30*y", calcSens = "cl")
    .ev <- et(amt = 100, cmt = 1, ii = 24, ss = 1) |> et(24)
    .solve <- function() {
      as.data.frame(rxSolve(.m, c(cl = 2e-4), .ev, atol = 1e-12, rtol = 1e-12, maxSS = 300L))
    }
    expect_no_warning(.own <- .solve())
    on.exit(.Call("_rxTestParFail", 0L, PACKAGE = "rxode2"), add = TRUE)
    .Call("_rxTestParFail", 1L, PACKAGE = "rxode2")
    expect_error(.Call("_rxode2_rxPeerSolveStateTest", rxModelVars(.pe), 2L, PACKAGE = "rxode2"), "memory")
    .Call("_rxTestParFail", 0L, PACKAGE = "rxode2")
    expect_no_warning(.got <- .solve())
    expect_equal(.got, .own)
  })
})
