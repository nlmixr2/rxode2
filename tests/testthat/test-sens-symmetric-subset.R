rxTest({
  .ssTxt <- "ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v)
    d/dt(depot) = -ka*depot; d/dt(center) = ka*depot - cl/v*center; cp = center/v"
  .ssVars <- c("eta.cl", "eta.v", "tka")
  .ssSens <- function(txt, vars2, ...) {
    .s <- .rxLoadPrune(rxModelVars(rxode2(txt)), FALSE, pkTime = TRUE)
    .rxJacobian(.s, .ssVars)
    .s1 <- .rxSens(.s, .ssVars, prune = FALSE)
    list(s1 = .s1, s2 = .rxSens(.s, .ssVars, vars2, ..., prune = FALSE), n = length(rxStateOde(.s)))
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

  test_that("a vars2-subset symmetric model solves like the full grid, with replace/multiply/off jumps", {
    skip_if_not_installed("symengine")
    .mod <- "
    ka <- exp(tka + eta.ka); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v)
    d/dt(depot) <- -ka*depot
    d/dt(center) <- ka*depot - cl/v*center
    cp <- center/v"
    .v <- c("tka", "eta.ka", "eta.cl", "eta.v")
    .e <- c("eta.ka", "eta.cl", "eta.v")
    .p <- c(tka = 0.4, tcl = -2, tv = 2, eta.ka = 0.05, eta.cl = 0.05, eta.v = 0.05)
    .s <- .rxLoadPrune(rxModelVars(rxode2(.mod)), FALSE, pkTime = TRUE)
    .rxJacobian(.s, .v)
    .rxSens(.s, .v, prune = FALSE)
    .rxSens(.s, .v, .e, symmetric = TRUE, prune = FALSE)
    .full <- rxode2(.mod, calcSens = .v, calcSens2 = .e)
    .keep <- vapply(strsplit(.s$..sens2, "=", fixed = TRUE), `[`, "", 1L)
    .txt <- strsplit(rxNorm(.full), "\n")[[1]]
    .isS2 <- grepl("^d/dt\\(rx__sens_.*_BY_.*_BY_.*__\\)", .txt)
    .txt <- .txt[!.isS2 | vapply(.txt, function(x) any(startsWith(x, paste0(.keep, "="))), TRUE)]
    .sym <- rxode2(paste(.txt, collapse = "\n"))
    ## 2 states x (6 eta pairs + 3 tka x eta pairs)
    expect_length(grep("_BY_.*_BY_", rxModelVars(.sym)$state), 2L * 9L)
    .tm <- c(0, 6, 1:12)
    .mk <- function(evid, cmt, amt) {
      .d <- data.frame(
        time = .tm,
        evid = c(1, evid, rep(0, 12)),
        cmt = c("depot", cmt, rep("center", 12)),
        amt = c(100, amt, rep(0, 12))
      )
      .d[order(.d$time, -.d$evid), ]
    }
    for (.d in list(.mk(0, "center", 0), .mk(5, "center", 50), .mk(6, "center", 0.5), .mk(2, "-depot", 0))) {
      .a <- rxSolve(.full, .p, .d, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
      .b <- rxSolve(.sym, .p, .d, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
      for (.c in c("cp", grep("^rx__sens_", names(.b), value = TRUE))) {
        expect_equal(.b[[.c]], .a[[.c]], tolerance = 1e-10, info = .c)
      }
    }
  })
})
