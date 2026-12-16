rxTest({
  test_that("the structural sensitivity pattern covers every kept sensitivity state", {
    skip_if_not_installed("symengine")
    for (.m in list(list(.warf, .warfE), list(.tr, .trE))) {
      .s <- rxS(.m[[1]])
      .st <- rxStateOde(.s)
      .vars <- .m[[2]]
      .pat <- .rxSensPattern(.s, .st, .vars)
      expect_equal(dim(.pat), c(length(.st), length(.vars)))
      .pr <- .build(.m[[1]], .vars, TRUE)
      .kept <- .sens(.pr)
      .all <- as.vector(outer(.st, .vars, function(s, v) paste0("rx__sens_", s, "_BY_", v, "__")))
      # a kept state is in the pattern; the pattern drops the depot's clearance state
      expect_true(all(.kept %in% .all[as.vector(.pat)]))
      expect_true(any(!.pat))
    }
  })

  test_that("a pruned build never creates the structurally zero rows", {
    .pr <- .build(.warf, .warfE, TRUE)
    .full <- .build(.warf, .warfE, FALSE)
    expect_true(length(.sens(.pr)) < length(.sens(.full)))
    expect_false(any(c(.sn("depot", "eta.cl"), .sn("depot", "eta.v")) %in% .sens(.pr)))
    .cmp(.full, .pr, .warfP)
  })
})
