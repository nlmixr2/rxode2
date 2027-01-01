rxTest({
  # Telling a pruned layout from its states (.rxSensLooksPruned())

  test_that("pruned detector: contracted rx_sg_/rx_as_ copies are not compared, a real pruned state still is", {
    local_mocked_bindings(.rxLinCmt = function(mv) character(0))
    ## a Hessian sweep layout: the model states have the full second-order grid, the contracted copy
    ## only the first order
    .first <- c("a", "b", "rx_sg_a", "rx_as_b_e1")
    .sweep <- list(
      state = c(
        "a",
        "b",
        "rx_sg_a",
        "rx_as_b_e1",
        .sn(.first, "t1"),
        .sn(.first, "e1"),
        .sn(c("a", "b"), "t1", "e1"),
        .sn(c("a", "b"), "e1", "e1")
      )
    )
    expect_false(.rxSensLooksPruned(.sweep))
    ## the same layout with one real state missing a row is still a pruned layout
    .bad <- .sweep
    .bad$state <- setdiff(.bad$state, .sn("b", "t1", "e1"))
    expect_true(.rxSensLooksPruned(.bad))
    ## so is one where a copy lacks a first-order row, or only the copies keep a parameter's row
    .bad$state <- setdiff(.sweep$state, .sn("rx_sg_a", "t1"))
    expect_true(.rxSensLooksPruned(.bad))
    .bad$state <- setdiff(
      .sweep$state,
      c(.sn(c("a", "b"), "e1"), .sn(c("a", "b"), "t1", "e1"), .sn(c("a", "b"), "e1", "e1"))
    )
    expect_true(.rxSensLooksPruned(.bad))
    ## or where a copy keeps only part of a second order
    .bad$state <- c(.sweep$state, .sn("rx_sg_a", "t1", "e1"))
    expect_true(.rxSensLooksPruned(.bad))
  })

  test_that("pruned detector: the rx_sg_/rx_as_ prefix alone does not make a state a copy", {
    local_mocked_bindings(.rxLinCmt = function(mv) character(0))
    ## no state "own" here, so these are states of the model and their missing second order counts
    for (.nm in c("rx_sg_own", "rx_as_own_1")) {
      .mv <- list(state = c("a", .nm, .sn(c("a", .nm), "t1"), .sn(c("a", .nm), "e1"), .sn("a", "t1", "e1")))
      expect_true(.rxSensLooksPruned(.mv))
    }
  })
})
