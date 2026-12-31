rxTest({
  base <- "rx__PTR__, t, 1, 1, 0, %d, %d, 1, 1, 10, 0.5, 0, 0, 0, 0"

  test_that("a narrower peer solve that drops the carry states reaches a steady state", {
    # the steady-state iteration of a peer without the carry states took the ODE branch, with no solver
    # context: R crashed (nlmixr2est's nlm family with linCmt(), a covariate and a steady-state dose)
    full <- suppressWarnings(rxode2(paste0(
      "cp=linCmtB(", sprintf(base, -1L, -1L), ")\n",
      "r0=linCmtB(", sprintf(base, -6L, 0L), ")\n",
      "rH=linCmtB(", sprintf(base, -6L, 2L), ")"
    )))
    peer <- suppressWarnings(rxode2(paste0("cp=linCmtB(", sprintf(base, -1L, -1L), ")")))
    neq <- length(rxModelVars(peer)$state)
    st <- rxModelVars(peer)$state
    for (ss in 1:2) {
      for (rate in c(0, 50)) {
        d <- data.frame(
          id = 1,
          time = c(0, 12, 13, 20),
          evid = c(1, 1, 0, 0),
          amt = c(100, 100, 0, 0),
          rate = c(0, rate, 0, 0),
          ii = c(0, 12, 0, 0),
          ss = c(0, ss, 0, 0),
          cmt = 1
        )
        want <- rxSolve(peer, d, returnType = "data.frame", addDosing = TRUE)
        rxSolve(full, d)
        got <- .Call("_rxode2_rxPeerSolveTest", rxModelVars(peer), neq, PACKAGE = "rxode2")
        # the end of the infusion is a row of the solve, not of the output
        rows <- match(want$time, got[, 1])
        expect_equal(unname(got[rows, 2 + seq_len(neq)]), unname(as.matrix(want[, st])), info = paste(ss, rate))
      }
    }
  })
})
