rxTest({
  .sn <- function(st, ...) paste0("rx__sens_", st, "_BY_", paste(..., sep = "_BY_"), "__")
  .sens <- function(m) grep("^rx__sens_", rxModelVars(m)$state, value = TRUE)
  .build <- function(txt, e, prune) {
    withr::with_options(list(rxode2.sensPrune = prune), rxode2(txt, calcSens = e))
  }
  .txt <- "
  ka <- exp(tka + eta.ka); cl <- exp(tcl + eta.cl); v <- exp(tv)
  d/dt(depot) <- -ka*depot
  d/dt(center) <- ka*depot - cl/v*center
  cp <- center/v"

  test_that("mtime() disables pruning", {
    .m <- "
    ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv); tsw <- exp(ttsw + eta.sw)
    mtime(tswt) <- tsw
    d/dt(depot) <- -ka*depot
    d/dt(center) <- ka*depot - cl/v*center*(1 + (t >= tswt))
    cp <- center/v"
    expect_length(.sens(.build(.m, c("eta.sw", "eta.cl"), TRUE)), 4L)
  })

  test_that("pruned layouts are recognized", {
    expect_false(.rxSensLooksPruned(rxModelVars(.build(.txt, c("eta.cl", "eta.ka"), FALSE))))
    expect_true(.rxSensLooksPruned(rxModelVars(.build(.txt, c("eta.cl", "eta.ka"), TRUE))))
    ## depot keeps no sensitivity at all; center keeps all of them
    .pr <- .build(.txt, "eta.cl", TRUE)
    expect_equal(.sens(.pr), .sn("center", "eta.cl"))
    expect_false(.rxSensLooksPruned(rxModelVars(.build(.txt, "eta.cl", FALSE))))
  })

  test_that("the guard sees events in any argument position", {
    .pr <- .build(.txt, c("eta.cl", "eta.ka"), TRUE)
    .d <- data.frame(time = c(0, 2, 4), evid = c(1, 5, 0), cmt = c(1, 2, 2), amt = c(100, 1, 0))
    .p <- c(tka = 0.4, tcl = -2, tv = 2, eta.cl = 0, eta.ka = 0)
    expect_error(rxSolve(.pr, .d, params = .p), "pruned")
    expect_error(rxSolve(.pr, .p, .d), "pruned")
    expect_error(rxSolve(.pr, .d, .p), "pruned")
    .d$evid <- rxEvid(.d$evid)
    expect_error(rxSolve(.pr, .p, .d), "pruned")
    .e <- et(amt = 100, cmt = "depot") |>
      et(time = 2, amt = 1, evid = 5, cmt = "center") |>
      et(c(1, 4))
    expect_error(rxSolve(.pr, .e, .p), "pruned")
    ## classic (translated) codes and event matrices
    .d$evid <- c(1, 5, 0)
    .tr <- etTrans(.d, .pr)
    expect_error(rxSolve(.pr, .p, .tr), "pruned")
    expect_error(rxSolve(.pr, .p, data.frame(id = 1, time = .tr$TIME, evid = .tr$EVID, amt = .tr$AMT)), "pruned")
    expect_error(rxSolve(.pr, .p, as.matrix(.d)), "pruned")
    .off <- etTrans(data.frame(time = c(0, 2, 4), evid = c(1, 2, 0), cmt = c(1, -1, 2), amt = c(100, 0, 0)), .pr)
    expect_error(rxSolve(.pr, .p, .off), "pruned")
    expect_equal(.rxSensGuardEvid(c(0, 1, 101, 40201, 50201, 130, 10101, 5)), c(0L, 1L, 1L, 5L, 6L, -2L, 1L, 5L))
  })

  test_that("pruned detector: equal counts but different second-order pairs", {
    .mv <- list(
      state = c(
        "a",
        "b",
        .sn("a", c("e1", "e2")),
        .sn("b", c("e1", "e2")),
        .sn("a", c("e1", "e1", "e2"), c("e1", "e2", "e1")),
        .sn("b", c("e1", "e2", "e2"), c("e2", "e1", "e2"))
      )
    )
    local_mocked_bindings(.rxLinCmt = function(mv) character(0))
    expect_true(.rxSensLooksPruned(.mv))
    .mv$state <- c(.mv$state, "rx__carry_central__")
    expect_true(.rxSensLooksPruned(.mv))
    .full <- list(state = c("a", "b", "output", .sn(c("a", "b"), "e1"), "rx__carry_central__"))
    expect_false(.rxSensLooksPruned(.full))
  })
})
