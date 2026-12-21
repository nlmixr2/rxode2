# Second-order linCmtB() reads (which1 = -20/-21) are served inline by _rxLcBsw
# (rxode2_model_shared.h) from the record block rxode2lincmt publishes.
rxTest({
  skip_on_cran()

  test_that("inline Hessian reads are NA outside the record's block", {
    # _rxLcBsw serves -20/-21 without a call; an index past the shape must read NA,
    # never a neighboring entry (1-cmt IV: m = 1 amount, n = 2 directions)
    L <- function(w1, w2) {
      sprintf("linCmtB(rx__PTR__,t,1,1,0,%d,%d,1,cl,v,0,0,0,0,0)", w1, w2)
    }
    lines <- c(
      "cl <- exp(tcl)",
      "v <- exp(tv)",
      paste0("cp <- ", L(-1, -1)),
      paste0("a01 <- ", L(-20, 1)),
      paste0("a10 <- ", L(-20, 7)),
      paste0("c01 <- ", L(-21, 1)),
      paste0("c10 <- ", L(-21, 7)),
      paste0("c11 <- ", L(-21, 8)),
      paste0("aRow <- ", L(-20, 49)),
      paste0("aK <- ", L(-20, 14)),
      paste0("aL <- ", L(-20, 2)),
      paste0("aNeg <- ", L(-20, -1)),
      paste0("cOut <- ", L(-21, 49)),
      paste0("cK <- ", L(-21, 14)),
      paste0("cL <- ", L(-21, 2))
    )
    m <- rxode2(paste(lines, collapse = "\n"))
    expect_true(bitwAnd(rxModelVars(m)$flags[["ndiff"]], 128L) != 0L)
    ev <- et(et(amt = 100, cmt = "central"), seq(0.5, 12, by = 0.5))
    r <- as.data.frame(rxSolve(m, c(tcl = log(2), tv = log(20)), ev, addDosing = FALSE))
    expect_false(anyNA(r$c11))
    expect_true(any(r$c11 != 0))
    expect_equal(r$a01, r$a10)
    expect_equal(r$c01, r$c10)
    for (cc in c("aRow", "aK", "aL", "aNeg", "cOut", "cK", "cL")) {
      expect_true(all(is.na(r[[cc]])), info = cc)
    }
  })
})
