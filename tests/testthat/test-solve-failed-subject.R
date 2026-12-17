rxTest({
  test_that("a subject that fails leaves the other subjects as they solve without it, for every method", {
    .mPlain <- rxode2(.fsText)
    .mAdj <- rxode2(rxode2::.rxAdjointExpand(.fsText, names(.fsPar))$text)
    .bad <- .fsData
    .bad$RATE[.bad$ID == 1 & .bad$EVID == 1] <- -1
    .msg <- "some ID(s) could not solve the ODEs correctly; These values are replaced with 'NA'"
    .n <- c(plain = 0L, adjoint = 0L)
    for (.meth in eval(formals(rxode2::rxSolve)$method)) {
      # vv refuses a model whose states are not coordinate-momentum pairs (#1469)
      if (.meth == "vv") {
        next
      }
      .m <- .mPlain
      .ref <- .fsSolve(.m, .fsData[.fsData$ID != 1, ], .meth, 1L)
      if (is.character(.ref) && grepl("adjoint expansion", .ref, fixed = TRUE)) {
        .m <- .mAdj
        .ref <- .fsSolve(.m, .fsData[.fsData$ID != 1, ], .meth, 1L)
      }
      expect_true(is.list(.ref), label = .meth)
      if (!is.list(.ref)) {
        next
      }
      .cols <- setdiff(names(.ref$d), c("id", "time"))
      for (.cores in c(1L, 2L)) {
        .lab <- paste(.meth, "cores", .cores)
        .s <- .fsSolve(.m, .bad, .meth, .cores)
        expect_true(is.list(.s), label = .lab)
        if (!is.list(.s)) {
          next
        }
        expect_identical(.s$w, .msg, label = .lab)
        # the failing subject's reason, once, whichever thread solved it
        expect_identical(.s$o, .fsReason(1), label = .lab)
        # every observation row is there; the failing subject's states are NA
        # (a column of parameters alone is not), the others' exactly the solve
        # without it
        expect_identical(nrow(.s$d), 12L, label = .lab)
        .one <- .s$d[.s$d$id == 1, c("depot", "center")]
        expect_true(all(is.na(as.matrix(.one))), label = .lab)
        .rest <- .s$d[.s$d$id != 1, .cols]
        rownames(.rest) <- NULL
        expect_equal(.rest, .ref$d[, .cols], tolerance = 1e-12, label = .lab)
      }
      .kind <- if (identical(.m, .mAdj)) "adjoint" else "plain"
      .n[[.kind]] <- .n[[.kind]] + 1L
    }
    # a method added to rxSolve() needs these counts raised
    expect_identical(.n, c(plain = 169L, adjoint = 10L))
  })

  test_that("each failed subject's reason names it, whichever thread solved it", {
    .d <- .fsData[rep(seq_len(5), 4), ]
    .d$ID <- rep(c(101, 102, 103, 104), each = 5)
    .d$RATE[.d$ID %in% c(102, 104) & .d$EVID == 1] <- -1
    .mOde <- rxode2(.fsText)
    .mLin <- rxode2("cp <- linCmt(ka, cl, v)")
    for (.meth in c("dop853", "liblsoda", "lsoda", "rk4", "linCmt")) {
      .m <- if (.meth == "linCmt") .mLin else .mOde
      for (.cores in c(1L, 2L)) {
        .s <- .fsSolve(.m, .d, if (.meth == "linCmt") "liblsoda" else .meth, .cores)
        expect_identical(.s$o, .fsReason(c(102, 104)), label = paste(.meth, "cores", .cores))
      }
    }
  })
})
