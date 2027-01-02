rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # the dose-tangent expansion (the shared helpers are in helper-adjoint-dose.R)
  test_that("the split expansion is applied once: a table translated again keeps its dose records", {
    .z <- .adjDoseZText(paste0(.adjDoseOral, "\nf(depot) <- expit(tF + eta.F)"), "eta.F")
    .m <- rxode2(.z$txt)
    .tr <- function(x) {
      as.data.frame(rxode2::etTrans(x, .m, addCmt = TRUE, dropUnits = TRUE, allTimeVar = TRUE, keepDosingOnly = FALSE))
    }
    .t1 <- .tr(as.data.frame(et(amt = 100, cmt = "depot") |> et(amt = 50, time = 4, cmt = "depot") |> et(c(1, 2, 6))))
    .t2 <- .tr(.t1)
    .d1 <- .t1[.t1$EVID >= 100, c("TIME", "EVID", "AMT", "CMT")]
    .d2 <- .t2[.t2$EVID >= 100, c("TIME", "EVID", "AMT", "CMT")]
    expect_gt(nrow(.d1), 2L)
    expect_equal(.d2, .d1, ignore_attr = TRUE)
  })
})
