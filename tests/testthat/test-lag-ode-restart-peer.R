rxTest({
  # A model solved as a peer in another model's pool restarts at every record
  # when its own d/dt() reads lag(), whatever the installed model does (#2818)
  .peer <- function(m) {
    got <- .Call("_rxode2_rxPeerSolveTest", rxModelVars(m), 1L, PACKAGE = "rxode2")
    structure(got[, 3], dadt = attr(got, "dadt"))
  }
  # WT is constant from time 1, so between the records only lag(WT) steps
  d <- data.frame(id = 1, time = 0:8, evid = 0, WT = c(1, rep(30, 8)))

  test_that("a peer model follows its own histRec flag, not the installed model's (#2818)", {
    lagged <- rxode2("d/dt(eff) <- 0.2 * (lag(WT) - eff)\nlagPeer <- 1")
    plain <- rxode2("d/dt(eff) <- 0.2 * (WT - eff)\nplainPeer <- 1")
    poolLag <- rxode2("d/dt(eff) <- 0.2 * (lag(WT) - eff)\npool <- 1")
    poolPlain <- rxode2("d/dt(eff) <- 0.2 * (WT - eff)\npool <- 1")
    ref <- rxSolve(lagged, d, atol = 1e-12, rtol = 1e-12, method = "dop853")$eff
    for (meth in c("liblsoda", "lsoda", "lsode", "bdf", "cvode")) {
      for (dense in c(FALSE, TRUE)) {
        .solve <- function(m) {
          rxSolve(m, d, atol = 1e-10, rtol = 1e-10, method = meth, dense = dense)
        }
        .info <- paste(meth, dense)
        .solve(poolPlain)
        lag1 <- .peer(lagged)
        plain1 <- .peer(plain)
        .solve(poolLag)
        # the solves are the same whichever model set the pool up
        expect_equal(as.numeric(lag1), ref, tolerance = 1e-6, info = .info)
        expect_identical(.peer(lagged), lag1, info = .info)
        expect_identical(.peer(plain), plain1, info = .info)
      }
    }
  })

  test_that("a model with a lagged d/dt() registers itself while its dll is loaded", {
    # registered by R_init0_*(), dropped by R_unload_*()
    .reg <- function(m) {
      .c <- paste(capture.output(summary(rxC(m))), collapse = "\n")
      .on <- grepl("R_init0_[^{]*\\{[^}]*_rxHistRecReg\\(1\\);", .c)
      .off <- grepl("R_unload_.*_rxHistRecReg\\(0\\);", .c)
      expect_equal(.on, .off)
      .on
    }
    expect_true(.reg(rxode2("d/dt(eff) <- 0.2 * (lag(WT) - eff)\nregOn <- 1")))
    expect_false(.reg(rxode2("d/dt(eff) <- 0.2 * (WT - eff)\nregOff <- lag(WT)")))
    # an unloaded and reloaded model is registered again
    m <- rxode2("d/dt(eff) <- 0.2 * (lag(WT) - eff)\nregAgain <- 1")
    pool <- rxode2("d/dt(eff) <- 0.2 * (WT - eff)\nregPool <- 1")
    ref <- rxSolve(m, d, atol = 1e-12, rtol = 1e-12, method = "dop853")$eff
    rxDynUnload(m)
    rxDynLoad(m)
    rxSolve(pool, d, atol = 1e-10, rtol = 1e-10, method = "liblsoda")
    expect_equal(as.numeric(.peer(m)), ref, tolerance = 1e-6)
  })
})
