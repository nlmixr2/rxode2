rxTest({
  .scModel <- "cl <- exp(lcl + eta.cl)
v <- exp(lv + eta.v)
d/dt(central) <- -cl / v * central
cp <- central / v"

  test_that("the model sizes its subject-level values (#1726)", {
    # two candidate units (cl, v) with four leaf parameters:
    # 4 key values + 4 key flags + 2 ok flags + 2 values + 4 slots listing the keys compared
    # per call + the owner tag (the int header is in gon)
    expect_equal(unname(rxode2parse(.scModel)$flags["subjConst"]), 17L)
    withr::with_options(list(rxode2.subjConst = FALSE), {
      expect_equal(unname(rxode2parse(.scModel)$flags["subjConst"]), 0L)
    })
    expect_equal(unname(rxode2parse("d/dt(x) <- -t * x")$flags["subjConst"]), 0L)
  })

  test_that("the memory estimate counts the subject-level values (#1726)", {
    .m <- rxode2(.scModel)
    .ev <- et(amt = 100) |> et(1:4) |> et(id = 1:10)
    .est <- rxMemoryEstimate(.ev, model = .m)
    # one thread: the doubles, a 4-int header and one kind per parameter
    .np <- length(rxModelVars(.m)$params)
    expect_equal(as.numeric(.est$subjConst), 17 * 8 + (4 + .np) * 4)
    .s <- rxSolve(
      .m,
      .ev,
      params = c(lcl = log(2), lv = log(20), eta.cl = 0, eta.v = 0)
    )
    expect_equal(.s$cp[1], 100 / 20 * exp(-0.1), tolerance = 1e-4)
  })

  test_that("the per-thread slices are the end of gsolve, zero when allocated (#1726)", {
    .m <- rxode2(.scModel)
    .ev <- et(amt = 100) |> et(1:4) |> et(id = 1:10)
    .p <- c(lcl = log(2), lv = log(20), eta.cl = 0, eta.v = 0)
    for (.cores in c(1L, 2L)) {
      rxSolve(.m, .ev, params = .p, cores = .cores)
      .l <- setNames(
        .Call(`_rxode2_rxSubjConstLayout_`),
        c("n", "cores", "offset", "total", "zero")
      )
      expect_equal(.l[["n"]], 17)
      expect_equal(.l[["cores"]], .cores)
      # nothing after the slices but the per-thread adjoint arena
      expect_equal(.l[["offset"]], .l[["total"]] - 17 * .cores)
      expect_equal(.l[["zero"]], 1)
    }
    # the estimate scales with the threads
    expect_equal(
      as.numeric(rxMemoryEstimate(.ev, model = .m, cores = 4L)$subjConst),
      (17 * 8 + 4 * 4) * 4 + length(rxModelVars(.m)$params) * 4
    )
  })

  test_that("a model compiled without an enable function is not enabled (#1726)", {
    expect_identical(.Call(`_rxode2_rxSubjConstEnable_`, "notAModel"), 0L)
  })

  test_that("the subject-level slots are 114-117", {
    .n <- names(.rxode2ptrs())
    expect_gte(length(.n), 118L)
    expect_identical(
      .n[115:118],
      c(
        "rxode2rxSubjConstEnable",
        "rxode2rxSetIndCache",
        "rxode2rxSubjConstClear",
        "rxode2IndSolveThread"
      )
    )
  })
})
