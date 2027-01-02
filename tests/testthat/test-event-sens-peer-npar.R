# The tables of a model's event sensitivities have its own number of parameters, not that of the model that sized the
# pool: nlmixr2est solves peers with more parameters (and fewer) than the pool model.
rxTest({
  test_that("a peer with another number of parameters than the pool model has its own tables", {
    skip_on_cran()
    .mk <- function(extra) {
      rxode2(
        paste0(
          "param(",
          paste(c("p", "wt", sprintf("x%d", seq_len(extra))), collapse = ", "),
          ")\nlinear(wt)\nalag(a) = 0.5 + p\nd/dt(a) = -a*wt/10\nd/dt(b) = a*wt/10 - b",
          # read in an output, so that the extra ones stay parameters
          if (extra > 0L) paste0("\no = ", paste0("x", seq_len(extra), collapse = " + "))
        ),
        calcSens = "p",
        calcSens2 = "p"
      )
    }
    .small <- .mk(0L)
    .big <- .mk(200L)
    expect_equal(length(rxModelVars(.big)$params), length(rxModelVars(.small)$params) + 200L)
    .ev <- data.frame(
      time = c(0, 1, 1.9, 3, 4),
      evid = c(0, 1, 0, 0, 0),
      amt = c(0, 1, 0, 0, 0),
      wt = c(1, 3, 2, 2, 5)
    )
    .par <- function(m) {
      .n <- setdiff(rxModelVars(m)$params, "wt")
      .p <- setNames(numeric(length(.n)), .n)
      .p["p"] <- 0.1
      .p
    }
    .slv <- function(m) {
      rxSolve(m, .par(m), .ev, atol = 1e-12, rtol = 1e-12, cores = 1L, returnType = "data.frame")
    }
    .st <- rxModelVars(.small)$state
    .ref <- unname(as.matrix(.slv(.small)[, .st]))
    .check <- function(pool, peer) {
      invisible(.slv(pool))
      rxEventSensLoadModel(peer)
      .got <- .Call("_rxode2_rxPeerSolveTest", rxModelVars(peer), length(.st), PACKAGE = "rxode2")
      expect_equal(.got[.got[, 2] == 0, -(1:2)], .ref, tolerance = 1e-8)
    }
    .check(.small, .big) # more parameters than the pool: wrote past the end of the table
    .check(.big, .small) # fewer: the covariate's slope was dropped
    rxSolveFree()
  })
})
