rxTest({
  # where the adjoint does not differentiate a re-read modeled dur()/rate(),
  # or has nothing to re-read, it refuses or follows the forward solve
  test_that("a lagged window's re-read is refused only when it changes its derivative", {
    skip_on_cran()
    # refused: an error, or NaN sensitivities
    .refused <- function(expr) {
      .r <- suppressWarnings(tryCatch(expr, error = function(e) NULL))
      is.null(.r) || all(is.na(.r$rx__sens_center_BY_b__))
    }
    # a lagged window is not differentiated through its re-reads: refused, as
    # the derivative read there differs
    .ml <- paste0(.rrB, "alag(depot)=lg\ndur(depot)=(D1-0.1)*exp(-(b-0.2)*t)")
    .mp <- paste0(.rrB, "alag(depot)=lg\ndur(depot)=D1")
    for (.me in c("dop853s", "liblsodaadj", "cvodesadj")) {
      expect_true(.refused(.rrAdj(.ml, c("ka", "b", "lg"), .rrEvDur, .me)), label = .me)
      # a parameter-only one reads the same derivative and still solves
      .s <- .rrAdj(.mp, c("ka", "D1", "lg"), .rrEvDur, .me)
      expect_false(anyNA(.s$rx__sens_center_BY_D1__), label = .me)
    }
  })

  test_that("adjoint still solves with durAtDoseTime/rateAtDoseTime = TRUE, and matches the forward solve", {
    skip_on_cran()
    .md <- paste0(.rrB, "dur(depot)=D1*(t >= 0)")
    .s <- .rrAdj(.md, c("ka", "cl", "D1"), .rrEvDur, durAtDoseTime = TRUE)
    for (.pn in c("ka", "cl", "D1")) {
      expect_equal(
        .s[[sprintf("rx__sens_center_BY_%s__", .pn)]],
        .rrRich(.md, .rrEvDur, .pn, durAtDoseTime = TRUE),
        tolerance = 1e-6,
        label = .pn
      )
    }
    .mr <- paste0(.rrB, "rate(depot)=R1+t")
    expect_error(.rrAdj(.mr, c("ka", "R1"), .rrEvRate, rateAtDoseTime = TRUE), NA)
  })

  test_that("a parameter-only modeled dur()/rate() follows the forward solve", {
    skip_on_cran()
    .md <- paste0(.rrB, "x=D1*2\ndur(depot)=x")
    .s <- .rrAdj(.md, c("ka", "cl", "D1"), .rrEvDur)
    expect_equal(.s, .rrAdj(.md, c("ka", "cl", "D1"), .rrEvDur, durAtDoseTime = TRUE), tolerance = 1e-10)
    for (.pn in c("ka", "cl", "D1")) {
      expect_equal(
        .s[[sprintf("rx__sens_center_BY_%s__", .pn)]],
        .rrRich(.md, .rrEvDur, .pn),
        tolerance = 1e-6,
        label = .pn
      )
    }
    .mr <- paste0(.rrB, "rate(depot)=R1")
    expect_error(.rrAdj(.mr, c("ka", "R1"), .rrEvRate, "cvodesadj"), NA)
  })
})
