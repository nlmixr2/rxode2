# Skip a test that needs rxode2lincmt to take the subject's initial amounts of
# the linCmt() blocks (cmt(0), linCmtB(which1 = -11); rxode2lincmt#26).  An
# older rxode2lincmt carries the same 0.1.1.9000 version, so probe for the
# feature: its host harness gained the `inits` argument with it.
.skipIfNoLinCmtInits <- function() {
  .sim <- tryCatch(
    utils::getFromNamespace(".linCmtHostSim", "rxode2lincmt"),
    error = function(e) NULL
  )
  testthat::skip_if(
    is.null(.sim) || !("inits" %in% names(formals(.sim))),
    "rxode2lincmt does not take the linCmt() initial amounts (rxode2lincmt#26)"
  )
}
