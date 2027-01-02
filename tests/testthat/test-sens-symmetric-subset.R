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

  test_that(".rxSens(symmetric = TRUE) over a vars2 subset drops mirrors for modeled F", {
    skip_if_not_installed("symengine")
    .m <- paste0(.ssTxt, "\nf(depot) <- 1/(1+exp(-tf))")
    .sym <- .ssSens(.m, .ssVars[1:2], symmetric = TRUE)
    expect_equal(length(.sym$s2), .sym$n * (3L + 1L * 2L))
    expect_lt(length(.sym$s2), length(.ssSens(.m, .ssVars[1:2])$s2))
  })
  .ssSens3 <- function(sym, txt = .ssTxt, vars = .ssVars, vars2 = .ssVars[1:2]) {
    .s <- .rxLoadPrune(rxModelVars(rxode2(txt)), FALSE, pkTime = TRUE)
    .rxJacobian(.s, vars)
    .rxSens(.s, vars, prune = FALSE)
    .s2 <- .rxSens(.s, vars, vars2, symmetric = sym, prune = FALSE)
    list(
      s2 = .s2,
      s3 = .rxSens(.s, vars, vars2, vars2, symmetric = sym, prune = FALSE),
      n = length(rxStateOde(.s))
    )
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

  test_that(".rxSens(symmetric = TRUE) with vars3 follows the second-order grid for modeled F", {
    skip_if_not_installed("symengine")
    .m <- paste0(.ssTxt, "\nf(depot) <- 1/(1+exp(-eta.cl))")
    .e <- .ssVars[1:2]
    ## vars2 == vars: the second order is symmetric, so the third order is too
    .sym <- .ssSens3(TRUE, .m, .e, .e)
    expect_equal(length(.sym$s2), .sym$n * 3L)
    expect_equal(length(.sym$s3), .sym$n * 4L)
    ## every second-order state a kept third-order line reads is kept
    .k2 <- sub("^d/dt\\((.*)\\)=.*$", "\\1", .sym$s2)
    .rd <- unique(unlist(regmatches(.sym$s3, gregexpr("rx__sens_[a-z]+_BY_[a-z.]+_BY_[a-z.]+__", .sym$s3))))
    expect_true(all(.rd %in% .k2))
    ## a proper subset filters both grids together
    .sub <- .ssSens3(TRUE, .m)
    expect_equal(length(.sub$s2), .sub$n * (3L + 1L * 2L))
    expect_equal(length(.sub$s3), .sub$n * (3L + 4L))
    .k2 <- sub("^d/dt\\((.*)\\)=.*$", "\\1", .sub$s2)
    .rd <- unique(unlist(regmatches(.sub$s3, gregexpr("rx__sens_[a-z]+_BY_[a-z.]+_BY_[a-z.]+__", .sub$s3))))
    expect_true(all(.rd %in% .k2))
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
    ## other states between the first- and the second-order block: read by compartment
    .gap <- .m2
    .gap$sensCmt <- .gap$sensCmt + 3L
    .ly <- .rxEventSensSymLayout(list(map2 = .gap), .st, .sp)
    expect_equal(.ly, list(c(3L, 0L, 1L, -1L, 2L), .gap$sensCmt - 1L))
    ## ... but not the full grid
    expect_null(.rxEventSensSymLayout(list(map2 = transform(.full, sensCmt = sensCmt + 3L)), .st, .sp))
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

  test_that("a symmetric third-order model solves like the full grid", {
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
    .rxSens(.s, .v, .e, .e, symmetric = TRUE, prune = FALSE)
    .keep <- vapply(strsplit(c(.s$..sens2, .s$..sens3), "=", fixed = TRUE), `[`, "", 1L)
    .full <- rxode2(.mod, calcSens = .v, calcSens2 = .e, calcSens3 = .e)
    .txt <- strsplit(rxNorm(.full), "\n")[[1]]
    .isS <- grepl("^d/dt\\(rx__sens_.*_BY_.*_BY_.*__\\)", .txt)
    .txt <- .txt[!.isS | vapply(.txt, function(x) any(startsWith(x, paste0(.keep, "="))), TRUE)]
    .sym <- rxode2(paste(.txt, collapse = "\n"))
    ## 2 states x (6 eta pairs + 3 tka x eta pairs + 10 eta triples + 6 tka x eta pairs)
    expect_length(grep("_BY_.*_BY_", rxModelVars(.sym)$state), 2L * 25L)
    .d <- data.frame(
      time = c(0, 1:12),
      evid = c(1, rep(0, 12)),
      cmt = c("depot", rep("center", 12)),
      amt = c(100, rep(0, 12))
    )
    .a <- rxSolve(.full, .p, .d, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    .b <- rxSolve(.sym, .p, .d, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    for (.c in c("cp", grep("^rx__sens_", names(.b), value = TRUE))) {
      expect_equal(.b[[.c]], .a[[.c]], tolerance = 1e-10, info = .c)
    }
  })
})
