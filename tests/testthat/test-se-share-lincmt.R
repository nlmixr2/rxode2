rxTest({
  # .rxSeShare() and linCmtB(): a call that only reads the record's state is written once (#3076)
  .pk <- "cl~exp(tcl+eta1)\nv~exp(tv+eta2)\nq~exp(tq)\nv2~exp(tv2)\n"
  .env <- rxS(
    rxPrune(paste0(.pk, "cp~linCmtA(rx__PTR__,t,2,2,0,-1,1,cl,v,q,v2,0,0,0)\nrx_pred_=cp\nrx_r_=(cp*s)^2+a^2")),
    TRUE,
    promoteLinSens = TRUE
  )
  .ex <- function(txt) eval(str2lang(txt), .env)
  .calls <- function(x) unlist(regmatches(x, gregexpr("linCmtB\\((?:[^()]++|\\([^()]*+\\))*+\\)", x, perl = TRUE)))
  .isValue <- function(x) grepl("^linCmtB\\(([^,]*,){5}-1,-1,", x)
  # the columns of the expressions, written shared or one by one
  .solve <- function(es, sh = NULL) {
    .nm <- paste0("o", seq_along(es))
    # (rxFromSE() takes its argument unevaluated)
    .txt <- if (is.null(sh)) vapply(es, function(.e) rxFromSE(.e), "") else sh$text
    .m <- rxode2(paste(c(sh$defs, paste0(.nm, "=", .txt)), collapse = "\n"))
    .ev <- et(amt = 100, ii = 12, addl = 2) |> et(c(0.5, 1, 3, 7, 13, 20, 30))
    .p <- c(tcl = 1, tv = 3, tq = 1.5, tv2 = 3.5, eta1 = 0.1, eta2 = -0.2, s = 0.1, a = 0.3)
    as.matrix(as.data.frame(rxSolve(.m, .p, .ev))[, .nm])
  }

  test_that("a repeated linCmtB() state read becomes one temporary", {
    .es <- list(
      .ex("rx_pred_"),
      .ex("rx_r_"),
      .ex("D(rx_r_, eta1)"),
      .ex("D(rx_pred_, eta2)"),
      .ex("D(D(rx_r_, eta1), eta2)"),
      # a call inside a node that is written whole
      .ex("rxLt(rx_pred_, a) * rx_pred_")
    )
    .sh <- .rxSeShare(.es)
    .c <- .calls(c(.sh$defs, .sh$text))
    expect_false(anyDuplicated(.c) > 0L)
    expect_equal(sum(.isValue(.c)), 1L)
    expect_true(.isValue(sub("^[^~]*~", "", .sh$defs[1])))
    .ref <- .solve(.es)
    expect_true(all(is.finite(.ref)))
    expect_equal(.solve(.es, .sh), .ref, tolerance = 1e-12)
  })

  test_that("the value call comes before a second-order read in a temporary", {
    # the read is in a shared product, so its temporary is ahead of the line holding the value call
    .h <- symengine::D(.ex("D(rx_pred_, eta1)"), "eta1")
    .es <- list(.ex("rx_pred_"), log(.h^2 + 1), exp(.h))
    .sh <- .rxSeShare(.es)
    expect_true(.isValue(sub("^[^~]*~", "", .sh$defs[1])))
    expect_equal(.solve(.es, .sh), .solve(.es), tolerance = 1e-12)
    # also when the read is inside another symengine function
    .es <- list(.ex("rx_pred_"), log((gamma(.h + 3) + 1)^2 + 1), exp(gamma(.h + 3) + 1))
    .sh <- .rxSeShare(.es)
    expect_true(.isValue(sub("^[^~]*~", "", .sh$defs[1])))
    expect_equal(.solve(.es, .sh), .solve(.es), tolerance = 1e-12)
  })

  test_that(".rxAdjointGate() leaves a linCmtB() call outside the on-request block", {
    .l <- c(
      "rx_expr_s1__~linCmtB(rx__PTR__,t,2,2,0,-1,-1,1,cl,v,q,v2,0,0,0)",
      "rx_expr_s2__~a*b",
      "d/dt(x)=linCmtB(rx__PTR__,t,2,2,0,-20,0,1,cl,v,q,v2,0,0,0)",
      "d/dt(y)=rx_expr_s1__*rx_expr_s2__"
    )
    expect_equal(.rxAdjointGate(.l, "if (g > 0.5) {", "y"), c(.l[c(1, 3)], "if (g > 0.5) {", .l[c(2, 4)], "}"))
  })

  test_that("which linCmtB() calls are shared", {
    .c <- function(w1, w2, p = "cl") sprintf("linCmtB(rx__PTR__,t,2,2,0,%d,%d,1,%s,v,q,v2,0,0,0)", w1, w2, p)
    .v <- .c(-1L, -1L)
    expect_equal(.rxSeLinCmtShared(.v, 1L), character(0))
    expect_equal(.rxSeLinCmtShared(.v, 2L), .v)
    expect_equal(.rxSeLinCmtShared(c(paste0(.v, "+1"), .v), c(1L, 1L)), .v)
    # a read brings its value call, itself only when it is repeated
    expect_equal(.rxSeLinCmtShared(.c(-20L, 0L), 1L), .v)
    expect_equal(.rxSeLinCmtShared(.c(-20L, 0L), 2L), c(.v, .c(-20L, 0L)))
    # the eta-space carry's reads follow its own advance
    expect_equal(.rxSeLinCmtShared(.c(-33L, 0L), 2L), .c(-33L, 0L))
    # a state-changing call anywhere keeps every call where it is
    expect_equal(.rxSeLinCmtShared(c(.v, .c(-3L, 0L)), c(2L, 2L)), character(0))
    # a random draw next to a read does not matter
    expect_equal(.rxSeLinCmtShared(c(paste0("(", .v, "<rxnorm())"), .c(-20L, 0L)), c(1L, 1L)), .v)
    # an argument that reads the history or draws at random is not moved
    expect_equal(.rxSeLinCmtShared(.c(-1L, -1L, "rxnorm()"), 2L), character(0))
    expect_equal(.rxSeLinCmtShared(.c(-1L, -1L, "lag(cl,1)"), 2L), character(0))
  })
})
