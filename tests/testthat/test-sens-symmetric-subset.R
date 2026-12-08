rxTest({
  .ssTxt <- "ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v)
    d/dt(depot) = -ka*depot; d/dt(center) = ka*depot - cl/v*center; cp = center/v"
  .ssVars <- c("eta.cl", "eta.v", "tka")
  .ssSens <- function(txt, vars2, ...) {
    .s <- .rxLoadPrune(rxModelVars(rxode2(txt)), FALSE, pkTime = TRUE)
    .rxJacobian(.s, .ssVars)
    .s1 <- .rxSens(.s, .ssVars)
    list(s1 = .s1, s2 = .rxSens(.s, .ssVars, vars2, ...), n = length(rxStateOde(.s)))
  }

  test_that(".rxSens(symmetric = TRUE) over a vars2 subset stores each unordered pair once", {
    skip_if_not_installed("symengine")
    .full <- .ssSens(.ssTxt, .ssVars[1:2])
    .sym <- .ssSens(.ssTxt, .ssVars[1:2], symmetric = TRUE)
    ## n * (eta pairs p <= q + theta x eta pairs) instead of n * d * e
    expect_equal(length(.full$s2), .full$n * 3L * 2L)
    expect_equal(length(.sym$s2), .sym$n * (3L + 1L * 2L))
    ## the kept lines are the full grid's lines, unchanged
    expect_true(all(names(.sym$s2) %in% names(.full$s2)))
    expect_equal(unname(.sym$s2), unname(.full$s2[names(.sym$s2)]))
    ## eta-eta keeps p before q; the theta-eta pair is kept with theta first
    expect_false(any(grepl("_BY_eta.v_BY_eta.cl__\\)=", .sym$s2)))
    expect_true(any(grepl("^d/dt\\(rx__sens_center_BY_tka_BY_eta.cl__\\)=", .sym$s2)))
    expect_false(any(grepl("^d/dt\\(rx__sens_center_BY_eta.cl_BY_tka__\\)=", .sym$s2)))
    ## the default and vars2 == vars are unchanged
    expect_equal(length(.ssSens(.ssTxt, .ssVars, symmetric = FALSE)$s2), .full$n * 9L)
    expect_equal(length(.ssSens(.ssTxt, .ssVars, symmetric = TRUE)$s2), .full$n * 6L)
  })

  test_that(".rxSens(symmetric = TRUE) over a vars2 subset keeps the full grid for modeled F", {
    skip_if_not_installed("symengine")
    .m <- paste0(.ssTxt, "\nf(depot) <- 1/(1+exp(-tf))")
    expect_equal(
      length(.ssSens(.m, .ssVars[1:2], symmetric = TRUE)$s2),
      length(.ssSens(.m, .ssVars[1:2])$s2)
    )
  })
  .ssSens3 <- function(sym) {
    .s <- .rxLoadPrune(rxModelVars(rxode2(.ssTxt)), FALSE, pkTime = TRUE)
    .rxJacobian(.s, .ssVars)
    .rxSens(.s, .ssVars)
    .rxSens(.s, .ssVars, .ssVars[1:2], symmetric = sym)
    list(s3 = .rxSens(.s, .ssVars, .ssVars[1:2], .ssVars[1:2], symmetric = sym), n = length(rxStateOde(.s)))
  }

  test_that(".rxSens(symmetric = TRUE) with vars3 stores each unordered triple once", {
    skip_if_not_installed("symengine")
    .full <- .ssSens3(FALSE)
    .sym <- .ssSens3(TRUE)
    ## 3 x 2 x 2 rows per state become (theta x eta pairs p <= q) + (eta triples p <= q <= r)
    expect_equal(length(.full$s3), .full$n * 12L)
    expect_equal(length(.sym$s3), .sym$n * (3L + 4L))
    expect_equal(unname(.sym$s3), unname(.full$s3[names(.sym$s3)]))
    expect_false(any(grepl("_BY_eta.v_BY_eta.cl_BY_eta.v__\\)=", .sym$s3)))
    expect_true(any(grepl("^d/dt\\(rx__sens_center_BY_tka_BY_eta.cl_BY_eta.v__\\)=", .sym$s3)))
  })
})
