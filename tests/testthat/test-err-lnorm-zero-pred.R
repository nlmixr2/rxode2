rxTest({
  test_that("the log of an lnorm() prediction is flat where it is floored (nlmixr2est #2711)", {
    # what an lnorm() endpoint writes for rx_pred_
    .line <- .rxGetPredictionFTransform(NULL, list(dv = FALSE), 3)
    .s <- rxS(paste0("rx_pred_f_=a*exp(-ETA[1])\nrx_pred_=", deparse1(.line)))
    .p <- .s$rx_pred_
    .d <- symengine::D(.p, "ETA_1_")
    .d2 <- symengine::D(.d, "ETA_1_")
    .d3 <- symengine::D(.d2, "ETA_1_")
    .m <- rxode2(paste0("a = am\nETA1 = 0\nval = ", gsub("ETA\\[1\\]", "ETA1", rxFromSE(.p)),
      "\nder = ", gsub("ETA\\[1\\]", "ETA1", rxFromSE(.d)),
      "\nder2 = ", gsub("ETA\\[1\\]", "ETA1", rxFromSE(.d2)),
      "\nder3 = ", gsub("ETA\\[1\\]", "ETA1", rxFromSE(.d3))))
    .r <- rxSolve(.m, data.frame(am = c(0, 2)), data.frame(time = 0), returnType = "data.frame")
    # the floored value, to the last bit, with derivative 0; log() and -1 above it
    expect_identical(.r$val[1], log(.Machine$double.eps))
    expect_equal(.r$val[2], log(2))
    expect_equal(.r$der, c(0, -1))
    for (.n in c("der2", "der3")) {
      if (!is.null(.r[[.n]])) expect_equal(.r[[.n]], c(0, 0))
    }
    # below 0 the value is that of log() for every safeLog: the floor, NaN, NaN
    .neg <- function(safeLog) {
      suppressWarnings(rxSolve(.m, data.frame(am = c(-1, 0)), data.frame(time = 0),
        safeLog = safeLog, returnType = "data.frame"))$val
    }
    .floor <- log(.Machine$double.eps)
    expect_identical(.neg(TRUE), c(.floor, .floor))
    expect_identical(is.nan(.neg(2)), c(TRUE, FALSE))
    expect_identical(.neg(2)[2], .floor)
    expect_identical(is.nan(.neg(FALSE)), c(TRUE, FALSE))
    expect_identical(.neg(FALSE)[2], -Inf)
  })
})
