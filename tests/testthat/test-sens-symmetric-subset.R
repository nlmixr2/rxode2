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

  test_that(".rxSens(symmetric = TRUE) over a vars2 subset also drops pairs for modeled F", {
    skip_if_not_installed("symengine")
    .m <- paste0(.ssTxt, "\nf(depot) <- 1/(1+exp(-tf))")
    expect_lt(
      length(.ssSens(.m, .ssVars[1:2], symmetric = TRUE)$s2),
      length(.ssSens(.m, .ssVars[1:2])$s2)
    )
  })

  test_that(".rxEventSensSymLayout() reads a symmetric layout and rejects inconsistent ones", {
    .st <- c("x", "y")
    .sp <- c("a", "b")
    ## pairs (a,a), (a,b), (b,b) at ordinals 0, 1, 2; state k inner
    .m2 <- data.frame(
      state = rep(.st, 3),
      p = rep(c("a", "a", "b"), each = 2),
      q = rep(c("a", "b", "b"), each = 2),
      sensCmt = 2L * 3L + seq_len(6)
    )
    expect_equal(.rxEventSensSymLayout(list(map2 = .m2), .st, .sp), c(3L, 0L, 1L, -1L, 2L))
    ## the full grid and a pair stored at different ordinals per state are not read
    .swap <- .m2
    .swap$sensCmt[c(2, 4)] <- .swap$sensCmt[c(4, 2)]
    expect_null(.rxEventSensSymLayout(list(map2 = .swap), .st, .sp))
    .full <- rbind(.m2, data.frame(state = .st, p = "b", q = "a", sensCmt = 13:14))
    expect_null(.rxEventSensSymLayout(list(map2 = .full), .st, .sp))
  })
})
