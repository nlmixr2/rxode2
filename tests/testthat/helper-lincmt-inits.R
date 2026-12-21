# Skip a test that needs rxode2lincmt to take the subject's initial amounts of
# the linCmt() blocks (cmt(0), linCmtB(which1 = -11); rxode2lincmt#26).  Builds
# before it carry the same 0.1.1.9000 version, so for that version probe for the
# feature (its host harness gained the `inits` argument with it); any later
# version has it and is never skipped.
.skipIfNoLinCmtInits <- function() {
  if (utils::packageVersion("rxode2lincmt") > "0.1.1.9000") {
    return(invisible())
  }
  .sim <- tryCatch(
    utils::getFromNamespace(".linCmtHostSim", "rxode2lincmt"),
    error = function(e) NULL
  )
  testthat::skip_if(
    is.null(.sim) || !("inits" %in% names(formals(.sim))),
    "rxode2lincmt does not take the linCmt() initial amounts (rxode2lincmt#26)"
  )
}
