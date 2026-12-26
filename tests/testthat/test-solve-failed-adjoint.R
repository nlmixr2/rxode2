rxTest({
  test_that("an adjoint method's backward sweep runs for the subjects after a failing one", {
    # liblsodaadj and abs also solve the plain model; with the expanded one they
    # run the backward sweep that fills the sensitivities
    .mAdj <- rxode2(rxode2::.rxAdjointExpand(.fsText, names(.fsPar))$text)
    .bad <- .fsData
    .bad$RATE[.bad$ID == 1 & .bad$EVID == 1] <- -1
    for (.meth in c("liblsodaadj", "abs", "cvodesadj")) {
      .ref <- .fsSolve(.mAdj, .fsData[.fsData$ID != 1, ], .meth, 1L)$d
      .sens <- grep("^rx__sens_", names(.ref), value = TRUE)
      expect_length(.sens, 6L)
      # center depends on every parameter, so its sensitivities are not zero
      .center <- grep("^rx__sens_center_", .sens, value = TRUE)
      expect_length(.center, 3L)
      expect_true(all(colSums(abs(as.matrix(.ref[, .center]))) > 0), label = .meth)
      .s <- .fsSolve(.mAdj, .bad, .meth, 1L)$d
      expect_true(all(is.na(as.matrix(.s[.s$id == 1, c("depot", "center", .sens)]))), label = .meth)
      .rest <- .s[.s$id != 1, .sens]
      rownames(.rest) <- NULL
      expect_equal(.rest, .ref[, .sens], tolerance = 1e-12, label = .meth)
    }
  })

  test_that("an adjoint method rxSolve() cannot run is named, with the reason", {
    .d <- data.frame(ID = 1, TIME = c(0, 0, 1), EVID = c(1, 0, 0), AMT = c(1, 0, 0), CMT = "y")
    .build <- "; build it with calcSens or rxode2::.rxAdjointExpand()"
    # the stiff adjoint methods (and cvodesadj) size their factorization from
    # the expanded system, so they cannot solve a plain model forward-only
    .m <- rxode2("d/dt(y) <- -k * y")
    for (.meth in c(.rxAdjointStiffMethods, "cvodesadj")) {
      expect_identical(
        .nfSolve(.m, .d, c(k = 1), .meth),
        paste0("method='", .meth, "' cannot solve a model without the adjoint expansion", .build),
        label = .meth
      )
    }
    # the other adjoint methods solve it forward-only
    expect_true(is.list(.nfSolve(.m, .d, c(k = 1), "rk4s")))
    # sensitivity states without the expansion's Jacobian lhs
    .ms <- rxode2("d/dt(y) <- -k * y\nd/dt(rx__sens_y_BY_k__) <- -k * rx__sens_y_BY_k__ - y")
    expect_identical(
      .nfSolve(.ms, .d, c(k = 1), "rk4s"),
      paste0(
        "method='rk4s' needs the adjoint expansion's Jacobian lhs (rx__adjFX_*, rx__adjFP_*) for the model's sensitivities",
        .build
      )
    )
    # a model with no ODE state
    expect_identical(
      .nfSolve(rxode2("y <- k * t"), data.frame(ID = 1, TIME = 0:2, EVID = 0), c(k = 1), "rk4s"),
      "method='rk4s' needs a model with ODE states"
    )
  })
})
