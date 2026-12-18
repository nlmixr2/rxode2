rxTest({
  ## Which second-order states a pruned build of a model with a modeled
  ## alag/F/rate/dur or mtime() keeps (#2164), and the third-order guard.
  .s2 <- function(x) grep("^rx__sens_.*_BY_.*_BY_.*__$", x, value = TRUE)

  test_that("a pair pruned at every state keeps a row, so the jumps still address the layout", {
    skip_if_not_installed("symengine")
    .m <- "f(x) <- exp(a)\n d/dt(x) <- b"
    .p <- c(a = 0.2, b = 0.5)
    .ev <- et(amt = 1, cmt = "x") |> et(amt = 1, cmt = "x", time = 2) |> et(c(1, 3, 4))
    .pr <- rxode2(.rxSensTangent(.m, c("a", "b"))$model)
    .full <- withr::with_options(
      list(rxode2.sensPrune = FALSE, rxode2.sensSymmetric = FALSE),
      rxode2(.m, calcSens = c("a", "b"), calcSens2 = c("a", "b"))
    )
    .a <- rxSolve(.full, .p, .ev, returnType = "data.frame")
    .b <- rxSolve(.pr, .p, .ev, returnType = "data.frame")
    for (.n in .s2(names(.b))) {
      expect_equal(.b[[.n]], .a[[.n]], tolerance = 1e-8, info = .n)
    }
    expect_gt(max(abs(.b$rx__sens_x_BY_a_BY_a__)), 0)
  })

  test_that("a third order keeps the second order of a modeled-dose model dense", {
    skip_if_not_installed("symengine")
    .m <- "f(y) <- exp(a)\n d/dt(x) <- -x\n d/dt(y) <- -b*y"
    .p <- c(a = 0.2, b = 0.5)
    .ev <- et(amt = 1, cmt = "y") |> et(amt = 1, cmt = "x") |> et(c(1, 2, 4))
    .build <- function(prune) {
      withr::with_options(
        list(rxode2.sensPrune = prune),
        rxode2(.m, calcSens = c("b", "a"), calcSens2 = "a", calcSens3 = "a")
      )
    }
    .pr <- .build(TRUE)
    .full <- .build(FALSE)
    expect_identical(rxModelVars(.pr)$state, rxModelVars(.full)$state)
    .a <- rxSolve(.full, .p, .ev, returnType = "data.frame")
    .b <- rxSolve(.pr, .p, .ev, returnType = "data.frame")
    expect_equal(.b$rx__sens_y_BY_a_BY_a__, .a$rx__sens_y_BY_a_BY_a__, tolerance = 1e-8)
    ## a third order on top of a pruned second order is refused
    .s <- .rxLoadPrune(rxModelVars(rxode2(.m)), FALSE, pkTime = TRUE)
    .rxJacobian(.s, c("b", "a"))
    .rxSens(.s, c("b", "a"), prune = TRUE)
    .rxSens(.s, c("b", "a"), "a", prune = TRUE)
    expect_true(.s$..sens2Pruned)
    expect_error(.rxSens(.s, c("b", "a"), "a", "a", prune = FALSE), "second order unpruned")
    ## a dense rebuild of the second order clears it
    .rxSens(.s, c("b", "a"), "a", prune = FALSE)
    expect_false(.s$..sens2Pruned)
    expect_error(.rxSens(.s, c("b", "a"), "a", "a", prune = TRUE), NA)
    ## a second order pruning left unchanged allows a third order
    .s <- .rxLoadPrune(rxModelVars(rxode2("f(x) <- exp(a)\n d/dt(x) <- -x")), FALSE, pkTime = TRUE)
    .rxJacobian(.s, "a")
    .rxSens(.s, "a", prune = TRUE)
    .rxSens(.s, "a", "a", prune = TRUE)
    expect_false(.s$..sens2Pruned)
    expect_error(.rxSens(.s, "a", "a", "a", prune = TRUE), NA)
  })

  test_that("a second-order grid of one zero row keeps it", {
    skip_if_not_installed("symengine")
    .m <- "f(x) <- exp(a)\n d/dt(x) <- b"
    .pr <- withr::with_options(
      list(rxode2.sensPrune = TRUE),
      rxode2(.m, calcSens = "b", calcSens2 = "b")
    )
    expect_true("rx__sens_x_BY_b_BY_b__" %in% rxModelVars(.pr)$state)
  })

  test_that("a state-dependent dose parameter keeps the whole second order", {
    skip_if_not_installed("symengine")
    .m <- "ka <- exp(tka + etaKa); cl <- exp(tcl + etaCl)
    f(depot) <- 1/(1 + center/100)
    d/dt(depot) <- -ka*depot
    d/dt(center) <- ka*depot - cl*center"
    .g <- .rxSensTangent(.m, c("etaKa", "etaCl"), "tcl")
    .sym <- .rxSensTangent(.m, c("etaKa", "etaCl"), "tcl", prune = FALSE, symmetric = TRUE)
    expect_identical(length(.s2(.g$tangent)), length(.s2(.sym$tangent)))
  })
})
