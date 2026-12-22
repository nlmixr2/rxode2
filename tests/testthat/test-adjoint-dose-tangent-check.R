rxTest({
  # #2733: checkModeledRateDur on the adjoint's internal dose copies

  test_that("the adjoint's tangent copies of an infusion are not checked (#2733)", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .z <- .adjDoseZText(.adjDoseInfFR, c("eta.F", "eta.r"), "infusion")
    .m <- rxode2(.z$txt)
    .ev <- et(amt = 100, cmt = "cent", rate = -1) |> et(c(1, 4, 8))
    expect_no_warning(rxSolve(.m, .adjDosePFR, .ev))
    # the user's own compartment is still checked: this model has no dur()
    .ev <- et(amt = 100, cmt = "cent", rate = -2) |> et(c(1, 4, 8))
    .w <- testthat::capture_warnings(etTrans(.ev, .m))
    expect_length(.w, 1L)
    expect_match(.w, "no 'dur\\(\\)' for: 'cent' \\(1 dose\\)")
    expect_false(any(grepl("rx_as_", .w)))
  })

  test_that("the split bolus copies into tangent and contracted states are not checked (#2733)", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .m <- rxode2(.ctModel(.adjDoseInfFR, "eta.F", "bolus")$txt)
    .ev <- et(amt = 100, cmt = "cent") |> et(c(1, 4, 8))
    .w <- testthat::capture_warnings(etTrans(.ev, .m))
    expect_length(.w, 1L)
    expect_match(.w, "'cent' \\(rate\\(\\), ")
    expect_false(any(grepl("rx_as_|rx_sg_", .w)))
  })
})
