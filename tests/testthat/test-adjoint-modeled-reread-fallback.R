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
    for (.me in c("dop853s", "liblsodaadj")) {
      expect_true(.refused(.rrAdj(.ml, c("ka", "b", "lg"), .rrEvDur, .me)), label = .me)
      # a parameter-only one reads the same derivative and still solves
      .s <- .rrAdj(.mp, c("ka", "D1", "lg"), .rrEvDur, .me)
      expect_false(anyNA(.s$rx__sens_center_BY_D1__), label = .me)
    }
  })

  test_that("adjoint refuses a re-read modeled dur()/rate() it does not differentiate", {
    skip_on_cran()
    .md <- paste0(.rrB, "dur(depot)=D1*(newind <= 1) + D2*(newind > 1)")
    expect_error(
      .rrAdj(.md, c("ka", "cl", "D1", "D2"), .rrEvDur, "cvodesadj"),
      "modeled dur\\(\\) that can change during an infusion"
    )
    expect_error(
      .rrAdj(paste0(.rrB, "rate(depot)=R1+t"), c("ka", "R1"), .rrEvRate, "cvodesadj"),
      "modeled rate\\(\\) that can change"
    )
    # the forward solve is not touched
    expect_error(rxSolve(rxode2(.md), .rrEvDur, params = .rrP), NA)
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

  test_that("a parameter-only modeled dur()/rate() is not refused and follows the forward solve", {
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
    # data with no modeled infusion: nothing to re-read
    expect_error(
      .rrAdj(
        paste0(.rrB, "dur(depot)=D1*(newind <= 1) + D2*(newind > 1)"),
        c("ka", "D1"),
        et(et(amt = 100, cmt = "depot", rate = 50), c(1, 3, 5)),
        "cvodesadj"
      ),
      NA
    )
  })

  test_that("a data column with one value per subject is not refused, a time-varying one is", {
    skip_on_cran()
    .md <- paste0(.rrB, "dur(depot)=D1*WT")
    .d <- as.data.frame(.rrEvDur)
    .d$WT <- 1
    expect_error(.rrAdj(.md, c("ka", "D1"), .d, "cvodesadj"), NA)
    .d$WT <- 1 + 0.1 * seq_len(nrow(.d))
    expect_error(.rrAdj(.md, c("ka", "D1"), .d, "cvodesadj"), "modeled dur\\(\\) that can change")
  })

  test_that("the reread check sees time functions, overridden defaults, case and addl repeats", {
    skip_on_cran()
    .ctl <- list(durAtDoseTime = FALSE, rateAtDoseTime = FALSE)
    .bad <- function(.m, .ev) .rxRereadBadKinds(rxode2(.m), .ev, .ctl)
    # a zero-argument time function reads the clock
    expect_identical(.bad(paste0(.rrB, "rate(depot)=R1*(1+tad0())"), .rrEvRate), "rate")
    # a time-varying data column overrides a numeric model default
    .d <- as.data.frame(.rrEvDur)
    .d$WT <- 1 + 0.1 * seq_len(nrow(.d))
    expect_identical(.bad(paste0(.rrB, "WT=1\ndur(depot)=D1*WT"), .d), "dur")
    # a missing value is filled from its neighbors, so it is not a change
    .d$WT <- 1
    .d$WT[nrow(.d)] <- NA
    expect_identical(.bad(paste0(.rrB, "dur(depot)=D1*WT"), .d), character(0))
    # upper-case event columns
    .d <- as.data.frame(.rrEvDur)
    names(.d) <- toupper(names(.d))
    expect_identical(.bad(paste0(.rrB, "dur(depot)=D1+0.1*t"), .d), "dur")
    # the addl repeats of a steady-state dose are plain doses that are re-read
    .ss <- et(amt = 100, cmt = "depot", rate = -2, ss = 1, ii = 12, addl = 1) |>
      et(c(13, 14, 16))
    expect_identical(.bad(paste0(.rrB, "dur(depot)=D1+0.1*t"), .ss), "dur")
    # a covariate an imported event table hides is still read
    .d <- as.data.frame(.rrEvDur)
    .d$WT <- 1 + 0.1 * seq_len(nrow(.d))
    expect_identical(.bad(paste0(.rrB, "dur(depot)=D1*WT"), et(.d)), "dur")
  })
})
