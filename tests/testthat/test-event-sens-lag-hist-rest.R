# Beside an alag() that moves the dose history: third order of rate()/dur(), what stops, and the memory estimate.
rxTest({
  test_that("third order of a rate() or dur() that reads another dose's moving tlast0()", {
    skip_on_cran()
    .e <- et(amt = 1, cmt = "a") |> et(amt = 100, rate = -1, time = 5, cmt = "b") |> et(c(6, 8.1, 20))
    .h <- 1e-4
    for (.k in c("rate", "dur")) {
      .e$rate[.e$rate %in% c(-1, -2)] <- if (.k == "rate") -1 else -2
      .m <- rxode2(
        paste0("alag(a) = exp(p)\n", .k, "(b) = 10 + tlast0(a)\nd/dt(a) = 0\nd/dt(b) = -0.1*b"),
        calcSens = "p",
        calcSens2 = "p",
        calcSens3 = "p"
      )
      .f <- function(p) rxSolve(.m, c(p = p), .e, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
      expect_equal(
        .f(0)$rx__sens_b_BY_p_BY_p_BY_p__,
        (.f(.h)$rx__sens_b_BY_p_BY_p__ - .f(-.h)$rx__sens_b_BY_p_BY_p__) / (2 * .h),
        tolerance = 1e-6,
        info = .k
      )
    }
  })

  test_that("an f() reading tafd0() beside an alag() that reads the dose history stops", {
    skip_on_cran()
    expect_error(
      rxode2("alag(a) = 0.5 + p*tlast0()\nf(a) = 1 + tafd0()\nd/dt(a) = 0", calcSens = "p"),
      "not supported for an alag() that reads the dose history",
      fixed = TRUE
    )
  })

  test_that("the states an alag() was read with are in the memory estimate", {
    skip_on_cran()
    .e <- et(amt = 1, ii = 1, addl = 9, cmt = "a") |> et(1:3)
    .txt <- "d/dt(a) = -k*a\nalag(a) = 0.1 + 0.1*a/(1 + a)"
    expect_gt(as.numeric(rxMemoryEstimate(as.data.frame(.e), model = rxode2(.txt, calcSens = "k"))$lagState), 0)
    expect_null(rxMemoryEstimate(as.data.frame(.e), model = rxode2(.txt))$lagState)
  })
})
